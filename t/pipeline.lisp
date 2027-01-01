(defpackage #:ultralisp-test/pipeline
  (:use #:cl
        #:rove)
  (:import-from #:cl-mock)
  (:import-from #:zs3)
  (:import-from #:ultralisp/oci)
  (:import-from #:ultralisp/uploader/s3)
  (:import-from #:mito)
  (:import-from #:mito.dao)
  (:import-from #:ultralisp/db)
  (:import-from #:ultralisp/metrics)
  (:import-from #:ultralisp/rpc/core)
  (:import-from #:ultralisp/stats)
  (:import-from #:ultralisp/utils)
  (:import-from #:hamcrest/rove
                #:assert-that
                #:contains
                #:has-type)
  (:import-from #:ultralisp-test/utils
                #:get-all-dist-project-names
                #:make-project
                #:get-dist
                #:build-dists
                #:with-login
                #:get-source
                #:with-metrics
                #:with-test-db)
  (:import-from #:ultralisp/models/dist
                #:dist-state
                #:dist-equal
                #:find-dist)
  (:import-from #:ultralisp/models/project
                #:project-description
                #:add-or-turn-on-project)
  (:import-from #:ultralisp/models/source
                #:source-last-check-failed
                #:create-new-source-version)
  (:import-from #:ultralisp/pipeline/checking
                #:perform-remotely
                #:defer-updating-check-as-failed
                #:update-check-as-failed
                #:update-check-as-successful2)
  (:import-from #:ultralisp/models/check
                #:check2
                #:check->project
                #:get-check2-by-id
                #:get-error
                #:get-processed-at
                #:get-processed-in
                #:make-check)
  (:import-from #:ultralisp/models/versioned
                #:refetch
                #:object-version)
  (:import-from #:ultralisp/uploader/fake)
  (:import-from #:ultralisp/uploader/base #:make-uploader)
  (:import-from #:ultralisp/variables #:get-dist-dir))
(in-package #:ultralisp-test/pipeline)


(deftest test-recording-remote-check-failure-releases-previous-update
  ;; The fixture must be committed so both physical connections can see it.
  (let ((schema nil)
        (ultralisp/stats::*collector* nil)
        (failure-message "Simulated error after applying the worker's result")
        (worker-traceback "Failure reported by the worker"))
    (ultralisp/metrics:initialize)
    (unwind-protect
         (let ((check
                 (ultralisp/db:with-connection (:cached nil)
                   (let* ((row (first (ultralisp/db:sql-fetch-all
                                       "SELECT pg_backend_pid() AS pid")))
                          (name (format nil "test_check_failure_~D" (getf row :|pid|))))
                     (mito:execute-sql (format nil "CREATE SCHEMA ~A" name))
                     (setf schema name))
                   (mito:execute-sql (format nil "SET LOCAL search_path TO ~A" schema))
                   (dolist (class '(ultralisp/models/project:project2
                                    ultralisp/models/source:source
                                    check2))
                     (mapc #'mito:execute-sql (mito.dao:table-definition (find-class class))))
                   (let* ((project (mito:create-dao 'ultralisp/models/project:project2
                                                    :name "test/check-failure"
                                                    :description ""))
                          (source (mito:create-dao 'ultralisp/models/source:source
                                                   :project-id (mito:object-id project)
                                                   :project-version (object-version project)
                                                   :type :github
                                                   :params '(:user-or-org "test"
                                                             :project "check-failure"))))
                     (mito:create-dao 'check2
                                      :source-id (mito:object-id source)
                                      :source-version (object-version source)
                                      :type :via-cron)))))
           (cl-mock:with-mocks ()
             (cl-mock:answer ultralisp/utils:in-repl nil)
             (cl-mock:answer ultralisp/db::connect
               (let ((mito:*connection* (cl-mock:call-previous)))
                 (mito:execute-sql (format nil "SET search_path TO ~A" schema))
                 (mito:execute-sql "SET lock_timeout TO '500ms'")
                 mito:*connection*))
             (cl-mock:answer ultralisp/rpc/core::gearman-call
               (progn
                 (update-check-as-successful2 check 0.1)
                 (mito:execute-sql "UPDATE project2 SET description = 'Partial result'")
                 (ultralisp/db:with-transaction
                   (error "~A" failure-message)))
               (list nil
                     (list 'update-check-as-successful2 check 0.1)
                     (list 'defer-updating-check-as-failed check worker-traceback 0.25))
               (progn
                 (update-check-as-successful2 check 0.1)
                 (invoke-restart 'ultralisp/pipeline/checking::mark-check-as-failed))
               (list t (list 'update-check-as-successful2 check 0.5)))

             (testing "An exception rolls back applied changes before saving the failure"
               (perform-remotely check)
               (ultralisp/db:with-connection (:cached nil)
                 (let ((saved-check (get-check2-by-id (mito:object-id check))))
                   (ok (search failure-message (get-error saved-check)))
                   (ok (string= "" (project-description (check->project saved-check)))))))

             (testing "A worker failure command can update a row already changed by the check"
               (perform-remotely check)
               (ultralisp/db:with-connection (:cached nil)
                 (let ((saved-check (get-check2-by-id (mito:object-id check))))
                   (ok (string= worker-traceback (get-error saved-check)))
                   (ok (= 0.25 (get-processed-in saved-check))))))

             (testing "The manual failure restart also releases the row before saving"
               (perform-remotely check)
               (ultralisp/db:with-connection (:cached nil)
                 (let ((saved-check (get-check2-by-id (mito:object-id check))))
                   (ok (search "Mark check as failed restart" (get-error saved-check))))))

             (testing "An ordinary worker response commits a successful check"
               (perform-remotely check)
               (ultralisp/db:with-connection (:cached nil)
                 (let ((saved-check (get-check2-by-id (mito:object-id check))))
                   (ok (null (get-error saved-check)))
                   (ok (get-processed-at saved-check))
                   (ok (= 0.5 (get-processed-in saved-check))))))))
      (when schema
        (ultralisp/db:with-connection (:cached nil)
          (mito:execute-sql (format nil "DROP SCHEMA IF EXISTS ~A CASCADE" schema)))))))


(deftest test-source-update-on-successful-check
  ;; Here we simulate a situation when there is a
  ;; source which was marked as having an error on last check in the dist,
  ;; but when a new check will be successful,
  ;; a new dist version should be created.
  (block foo
    (with-test-db
      (with-login ()
        (let* ((project (make-project "40ants" "defmain"))
               (source-v0 (get-source project)))
          ;; First, we need to create a version which is enabled.
          (create-new-source-version source-v0 nil nil
                                     ;; This argument is t by default,
                                     ;; but here we use it to make a test explicits 
                                     :enable t)
          ;; And to switch dist into a READY state
          (build-dists)
        
          (let* ((dist-before (find-dist "ultralisp"))
                 (source-v1 (get-source project))
                 (check (make-check source-v1 :via-cron)))

            ;; Simulate that last check on source was failed:
            ;; (setd (source-last-check-failed source-v1)
            ;;       t)
            ;; (mito:save-dao source-v1)
          
            ;; check's implementation should match the dist ones
            (ok (eql (ultralisp/models/check:lisp-implementation check)
                     :sbcl))
            (ok (eql (ultralisp/models/check:lisp-implementation check)
                     (ultralisp/models/dist:lisp-implementation dist-before)))
            (ok (eql (dist-state dist-before)
                     :ready))
        
            ;; This is a check which will simulate an error
            (testing "Updating the check"
              (update-check-as-failed check
                                      ;; traceback
                                      "Some error"
                                      ;; processed-in
                                      0.1))
            ;; And to switch dist into a READY state again
            (build-dists)

            (ok (null (source-last-check-failed source-v1)))

            
            (let ((dist-after (find-dist "ultralisp")))
              (testing "New dist version should not be created because the check was failed"
                ;; No new dist was created because when check fails
                ;; we only mark source as having a failed check, but
                ;; not exclude it from the dist - thus not making a new version
                ;; of the dist.
                (ok (dist-equal dist-before
                                dist-after)))))

          (let* ((source-v1 (get-source project)))
            (testing "Now we simulate a situation when project's check was successful but didn't find any changes"
              (create-new-source-version source-v1 nil nil :enable t)

              (let ((source-v2 (get-source project)))
                ;; A new source version should be created:
                (ok (not (= (object-version source-v1)
                            (object-version source-v2))))

                ;; And neither this new version should be marked as failed:
                (ok (null (source-last-check-failed source-v2)))
                ;; nor an old source version (but we have to fetch updated obj from db):
                (ok (null (source-last-check-failed (refetch source-v1))))))))))))

(deftest local-upload-preserves-archive-path
  (ultralisp/utils:with-tmp-directory (tmp)
    (let ((file (merge-pathnames "project.tgz" tmp))
          (root (merge-pathnames "dist/" tmp)))
      (ensure-directories-exist file)
      (with-open-file (out file :direction :output)
        (write-string "archive" out))
      (cl-mock:with-mocks ()
        (cl-mock:answer (get-dist-dir) root)
        (funcall (make-uploader :fake :quicklisp) file "/archive/oci/abc/"))
      (ok (probe-file (merge-pathnames "archive/oci/abc/project.tgz" root))))))

(deftest oci-upload-cleans-worker-directory
  (dolist (fail '(nil t))
    (let ((name (string-downcase (symbol-name (gensym "oci-upload-"))))
          (dir nil)
          (uploaded nil)
          (zs3:*credentials* :test))
      (cl-mock:with-mocks ()
        (cl-mock:answer ultralisp/oci:registry-get
                        (let ((layer (fourth cl-mock:*arguments*)))
                          (setf dir (uiop:pathname-directory-pathname layer))
                          (let ((asd (merge-pathnames (format nil "root/~A.asd" name) dir)))
                            (ensure-directories-exist asd)
                            (with-open-file (out asd :direction :output)
                              (format out "(asdf:defsystem ~S)" name))
                            (uiop:run-program (list "tar" "-czf" (namestring layer)
                                                    "-C" (namestring dir) "root")))))
        (cl-mock:answer (ultralisp/variables:get-s3-bucket) "test")
        (cl-mock:answer zs3:put-object
                        (progn
                          (setf uploaded (probe-file (first cl-mock:*arguments*)))
                          (when fail (error "Upload failed"))))
        (flet ((run-job ()
                 (ultralisp/pipeline/checking:build-oci-archive
                  "repo" name '("base") "url" nil "/archive/oci/abc/" :s3)))
          (if fail
              (ok (handler-case (progn (run-job) nil)
                    (simple-error (e) (equal (princ-to-string e) "Upload failed")))
                  "Propagate the upload failure")
              (ok (search (format nil "~A url/" name) (first (run-job)))))))
      (ok uploaded)
      (ok (and uploaded (not (probe-file uploaded))))
      (ok (not (probe-file dir))))))
