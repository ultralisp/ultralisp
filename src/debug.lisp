(uiop:define-package #:ultralisp/debug
  (:use #:cl)
  (:import-from #:ultralisp/models/project
                #:project-sources
                #:get-project2)
  (:import-from #:ultralisp/models/check
                #:make-checks)
  (:import-from #:ultralisp/db
                #:with-transaction)
  (:import-from #:ultralisp/pipeline/checking
                #:perform-pending-checks)
  (:export #:check-project))
(in-package #:ultralisp/debug)

;; To make development more predictable, stop the cronjobs before going further:
;; (ultralisp/cron:stop)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Checking project
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defun check-project (username project-name)
  "Creates a check and performs it like ultralisp usually do."
  (ultralisp/db:with-connection ()
    (let* ((full-project-name (format nil "~A/~A" username project-name))
           (project (get-project2 full-project-name)))
      (unless project
        (error "Project ~A not found" full-project-name))
      
      (make-checks project :via-cron)
      (with-transaction
        (perform-pending-checks :force t))
      ;; return an updated object from DB
      (ultralisp/models/project:get-github-project username project-name))))

