(defpackage #:ultralisp/oci-archive
  (:use #:cl)
  (:import-from #:alexandria)
  (:import-from #:quickdist)
  (:import-from #:ultralisp/oci #:unpack-layer)
  (:export #:build-archive #:archive-name #:archive-bytes #:archive-row))
(in-package #:ultralisp/oci-archive)

;; Keep the binary payload out of Gearman result logs.
(defclass archive ()
  ((name :initarg :name :reader archive-name)
   (bytes :initarg :bytes :reader archive-bytes)
   (row :initarg :row :reader archive-row)))

(defun unpack-package (dir repo layers get)
  (ensure-directories-exist dir)
  (let ((file (merge-pathnames "layer.tar.gz" (uiop:pathname-parent-directory-pathname dir))))
    (dolist (digest layers)
      (unpack-layer (funcall get repo "blobs" digest) file dir)))
  dir)

(defun definition-searcher (tmp project packages get)
  "Let ASDF request supplied build dependencies lazily, including transitive ones."
  ;; Quickdist temporarily clears ASDF's registry. Do not redefine libraries
  ;; already running in the worker when an extension depends on them.
  (let ((loaded (asdf:already-loaded-systems))
        (paths (make-hash-table :test 'equal)))
    (lambda (system)
      (let* ((primary (asdf:primary-system-name system))
             (entry (assoc primary packages :test #'string-equal)))
        (when (and entry (not (string-equal primary project))
                   (not (member primary loaded :test #'string-equal)))
          (or (gethash primary paths)
              (destructuring-bind (name repo layers) entry
                (let* ((dir (merge-pathnames (format nil "dependencies/~A/" name) tmp))
                       (file (merge-pathnames (format nil "~A.asd" primary) dir)))
                  (unpack-package dir repo layers get)
                  (setf (gethash primary paths)
                        (or (probe-file file)
                            (error "No ~A.asd in supplied package ~A" primary repo)))))))))))

(defun build-archive (tmp repo name layers url get &optional packages)
  "Run in a disposable worker. ASDF files can execute code."
  (let* ((project (unpack-package (merge-pathnames (format nil "~A/" name) tmp)
                                  repo layers get))
         (asdf:*system-definition-search-functions*
           (cons (definition-searcher tmp name packages get)
                 asdf:*system-definition-search-functions*)))
    (let* ((systems (or (quickdist:make-systems-info project)
                        (error "No ASDF systems in ~A" repo)))
           (release (quickdist:make-archive project name (quickdist:get-system-files systems)
                                            tmp url))
           (path (quickdist:get-archive-path release))
           (*print-pretty* nil))
      (make-instance 'archive
                     :name (file-namestring path)
                     :bytes (alexandria:read-file-into-byte-vector path)
                     :row (cons (princ-to-string release)
                                (mapcar #'princ-to-string systems))))))
