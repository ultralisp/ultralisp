(defpackage #:ultralisp/oci-source
  (:use #:cl)
  (:import-from #:babel)
  (:import-from #:cl-ppcre)
  (:import-from #:ultralisp/oci #:refresh #:registry-get #:sha256)
  (:import-from #:ultralisp/builder #:write-quicklisp-index)
  (:import-from #:ultralisp/models/version #:make-version-number)
  (:import-from #:ultralisp/rpc/core #:submit-task)
  (:import-from #:ultralisp/uploader/base #:upload #:*uploader-type*)
  (:import-from #:ultralisp/utils #:with-tmp-directory #:remove-last-slash)
  (:import-from #:ultralisp/variables #:get-base-url)
  (:export #:configure #:poll)
  (:import-from #:ultralisp/pipeline/checking #:build-oci-archive))
(in-package #:ultralisp/oci-source)

(defvar *source* nil)
(defvar *archives* (make-hash-table :test 'equal))
(defvar *published* (make-hash-table :test 'equal))

(defun configure (url packages)
  "Enable polling of one trusted public repository. Pass NIL packages to disable."
  (setf *source* (when packages (list url packages))))

(defun make-release (repo name layers packages)
  (let* ((digest (sha256 (babel:string-to-octets (format nil "~{~A~}" layers))))
         (key (format nil "/archive/oci/~A/" (subseq digest 7)))
         (url (concatenate 'string (remove-last-slash (get-base-url)) (string-right-trim "/" key))))
    (submit-task 'build-oci-archive
                 :args (list repo name layers url packages key *uploader-type*))))

(defun publish (target rows)
  (let ((name (format nil "oci-~{~A~^-~}" (remove nil target))))
    (unless (cl-ppcre:scan "^oci-[A-Za-z0-9_.-]+\\z" name)
      (error "Invalid target ~S" target))
    (unless (equal rows (gethash name *published*))
      (with-tmp-directory (tmp)
        (write-quicklisp-index name (make-version-number) tmp rows)
        (upload tmp :quicklisp "/" :only-files (list (format nil "~A/" name)))
        (upload (merge-pathnames (format nil "~A.txt" name) tmp) :quicklisp "/"))
      (setf (gethash name *published*) rows))))

(defun poll ()
  (let ((source *source*))
    (when source
      (destructuring-bind (url packages) source
        (refresh url packages #'registry-get #'make-release #'publish *archives*)))))
