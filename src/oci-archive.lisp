(defpackage #:ultralisp/oci-archive
  (:use #:cl)
  (:import-from #:babel)
  (:import-from #:ironclad)
  (:import-from #:quickdist)
  (:import-from #:ultralisp/oci #:unpack-layer)
  (:export #:build-archive))
(in-package #:ultralisp/oci-archive)

(defun unpack-package (dir repo layers get)
  (ensure-directories-exist dir)
  (let ((file (merge-pathnames "layer.tar.gz" (uiop:pathname-parent-directory-pathname dir))))
    (dolist (digest layers)
      (funcall get repo "blobs" digest file)
      (unpack-layer file dir)
      (delete-file file)))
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

(defun make-release (tmp project name layers systems url)
  ;; Quickdist's content checksum covers the concatenated file contents.
  ;; Hash GNU tar's stdout directly rather than collecting the unpacked bytes.
  (let* ((prefix (format nil "~A-~A" name
                         (subseq (ultralisp/oci:sha256
                                  (babel:string-to-octets (format nil "~{~A~}" layers))) 7 23)))
         (file (merge-pathnames (format nil "~A.tgz" prefix) tmp))
         (tar (namestring quickdist:*gnutar*)))
    (uiop:run-program (list tar "-C" (namestring project) "." "-czf" (namestring file)
                            "--transform" (format nil "s#^.#~A#" prefix)))
    (make-instance 'quickdist:release-info
                   :project-name name
                   :project-url (format nil "~A/~A" url (file-namestring file))
                   :archive-path file
                   :file-size (with-open-file (in file :element-type '(unsigned-byte 8))
                                (file-length in))
                   :md5sum (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 file))
                   :content-sha1
                   (uiop:run-program (list tar "-xOf" (namestring file))
                                     :element-type '(unsigned-byte 8)
                                     :output (lambda (in) (ultralisp/oci:digest-octets :sha1 in)))
                   :project-prefix prefix
                   :system-files (quickdist:get-system-files systems))))

(defun build-archive (tmp repo name layers url get &optional packages)
  "Run in a disposable worker. ASDF files can execute code."
  (let* ((project (unpack-package (merge-pathnames (format nil "~A/" name) tmp)
                                  repo layers get))
         (asdf:*system-definition-search-functions*
           (cons (definition-searcher tmp name packages get)
                 asdf:*system-definition-search-functions*)))
    (let* ((systems (or (quickdist:make-systems-info project)
                        (error "No ASDF systems in ~A" repo)))
           (release (make-release tmp project name layers systems url))
           (*print-pretty* nil))
      (values (cons (princ-to-string release)
                    (mapcar #'princ-to-string systems))
              (quickdist:get-archive-path release)))))
