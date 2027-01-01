(defpackage #:ultralisp-test/oci
  (:use #:cl #:rove)
  (:import-from #:quickdist)
  (:import-from #:ultralisp/oci #:refresh #:layer-plan #:package-path)
  (:import-from #:ultralisp/oci #:unpack-layer)
  (:import-from #:ultralisp/oci-archive #:build-archive))
(in-package #:ultralisp-test/oci)

(deftest exact-tags
  (ok (equal "cl-plus-ssl" (package-path "cl+ssl")))
  (ok (signals (refresh "https://example.org/ns" '(("demo" "latest"))
                        #'error #'error #'error))))

(deftest single-manifest
  (let ((manifest (yason:parse
                   "{\"config\":{\"mediaType\":\"application/vnd.oci.empty.v1+json\"},
                     \"layers\":[{\"digest\":\"base\",\"annotations\":{
                       \"org.opencontainers.image.title\":\"my-lib-20240503-8514d8e.tar.gz\"}}]}")))
    (ok (equal '("base") (layer-plan manifest nil #'error)))))

(deftest additive-overlays
  (let ((index (yason:parse
                "{\"manifests\":[
                  {\"digest\":\"source\"},
                  {\"digest\":\"specific\",\"platform\":{\"os\":\"linux\",\"architecture\":\"amd64\",\"os.version\":\"12\"}},
                  {\"digest\":\"native\",\"platform\":{\"os\":\"linux\",\"architecture\":\"amd64\"}},
                  {\"digest\":\"impl\",\"annotations\":{\"dev.common-lisp.implementation\":\"sbcl\"}},
                  {\"digest\":\"opt\",\"annotations\":{\"dev.common-lisp.overlay.name\":\"cuda\"}}]}")))
    (flet ((fetch (digest)
             (yason:parse (format nil "{\"layers\":[{\"digest\":\"source\"},{\"digest\":\"~A\"}]}" digest))))
      (ok (equal '("source" "impl" "native" "specific")
                 (layer-plan index '("linux" "amd64" "12" "sbcl") #'fetch)))
      (ok (equal '("source" "native")
                 (layer-plan index '("linux" "amd64" nil "ccl") #'fetch)))
      (ok (equal '("source")
                 (layer-plan index '("darwin" "arm64" nil "ccl") #'fetch))))))

(deftest republished-tag
  (let ((cache (make-hash-table :test 'equal))
        (calls 0) (builds 0) (published 0) (revision #\a))
    (flet ((fetch (repo kind ref)
             (incf calls)
             (ok (equal (list repo kind ref) '("https://example.org/ns/demo" "manifests" "20240503-8514d8e")))
             (babel:string-to-octets
              (format nil "{\"config\":{},\"layers\":[{\"digest\":\"sha256:~A\"}]}"
                      (make-string 64 :initial-element revision))))
           (build (repo name layers packages)
             (ok (equal packages (list (list name repo layers))))
             (incf builds)
             layers)
           (publish (target rows)
             (declare (ignore target))
             (ok (char= revision (char (caar rows) 7)))
             (incf published)))
      (dolist (value '(#\a #\a #\b))
        (setf revision value)
        (refresh "https://example.org/ns" '(("demo" "20240503-8514d8e"))
                 #'fetch #'build #'publish cache))
      (ok (= calls 3))
      (ok (= builds 2))
      (ok (= published 6)))))

(deftest ocicl-root
  (uiop:with-temporary-file (:pathname tar :stream stream :direction :output)
    (close stream)
    (let* ((base (uiop:ensure-directory-pathname (format nil "~A-dir" tar)))
           (root "my-lib-20240503-8514d8e")
           (source (merge-pathnames (format nil "~A/my-lib.asd" root) base))
           (output (merge-pathnames "out/" base)))
      (unwind-protect
           (progn
             (ensure-directories-exist source)
             (alexandria:write-string-into-file "(asdf:defsystem \"my-lib\")" source)
             (uiop:run-program (list "tar" "-czf" (namestring tar) "-C" (namestring base) root))
             (multiple-value-bind (row path)
                 (build-archive output "repo" "my-lib" '("base")
                                "https://example.org/archive"
                                (lambda (repo kind digest file)
                                  (declare (ignore repo kind digest))
                                  (uiop:copy-file tar file)))
               (ok (search "my-lib https://example.org/archive/" (first row)))
               (ok (search "my-lib.asd" (first row)))
               (ok (search "my-lib my-lib my-lib" (second row)))
               (ok (every #'stringp row))
               (ok (probe-file path))
               (unpack-layer path (merge-pathnames "check/" base))
               (ok (probe-file (merge-pathnames "check/my-lib.asd" base)))
               (let* ((dir (merge-pathnames "check/" base))
                      (reference (quickdist:make-archive dir "my-lib" '("my-lib.asd")
                                                         base "https://example.org")))
                 (ok (search (quickdist:get-content-sha1 reference) (first row))))))
        (uiop:delete-directory-tree base :validate t :if-does-not-exist :ignore)))))

(deftest supplied-definition-dependencies
  (uiop:with-temporary-file (:pathname tar :stream stream :direction :output)
    (close stream)
    (let* ((tmp (uiop:ensure-directory-pathname (format nil "~A-dir" tar)))
           (output (merge-pathnames "build/" tmp))
           (fetched nil)
           (*features* (copy-list *features*)))
      (flet ((layer (name definition)
               (let ((path (merge-pathnames (format nil "~A/~A.asd" name name) tmp)))
                 (ensure-directories-exist path)
                 (alexandria:write-string-into-file definition path)
                 (uiop:run-program (list "tar" "-czf" (namestring tar) "-C" (namestring tmp) name))
                 (alexandria:read-file-into-byte-vector tar))))
        (unwind-protect
             (let ((consumer (layer "oci-consumer"
                                    "(asdf:defsystem \"oci-consumer\" :defsystem-depends-on (\"oci-extension\"))"))
                   (extension (layer "oci-extension"
                                     "(asdf:defsystem \"oci-extension\" :depends-on (\"oci-helper\" \"babel\")
                                        :perform (asdf:load-op (op c) (pushnew :oci-extension-loaded *features*)))"))
                   (helper (layer "oci-helper" "(asdf:defsystem \"oci-helper\")")))
               (let ((archive
                       (build-archive
                        output "consumer" "oci-consumer" '("base") "https://example.org/archive"
                        (lambda (repo kind digest file)
                          (declare (ignore kind))
                          (push (list repo digest) fetched)
                          (alexandria:write-byte-vector-into-file
                           (cond ((equal repo "consumer") consumer)
                                 ((equal repo "extension") extension)
                                 ((equal repo "helper") helper)
                                 (t (error "Unneeded package ~A" repo)))
                           file :if-exists :supersede))
                        '(("oci-extension" "extension" ("plugin"))
                          ("oci-helper" "helper" ("support"))
                          ("babel" "already-loaded" ("other-version"))
                          ("unused" "unused" ("unused"))))))
                 (ok (member :oci-extension-loaded *features*))
                 (ok (equal (reverse fetched) '(("consumer" "base") ("extension" "plugin")
                                                ("helper" "support"))))
                 (ok (not (search "oci-extension.asd" (first archive))))))
          (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore))))))
