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

(defun build-archive (tmp repo name layers url get)
  "Run in a disposable worker. ASDF files can execute code."
  (let ((project (merge-pathnames (format nil "~A/" name) tmp))
        (file (merge-pathnames "layer.tar.gz" tmp)))
    (ensure-directories-exist project)
    (dolist (digest layers)
      (unpack-layer (funcall get repo "blobs" digest) file project))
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
