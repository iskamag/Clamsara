;;;; Exact per-plane byte census of the bound host object model at a chosen extent.
;;;; sbcl --dynamic-space-size 8192 --no-sysinit --no-userinit \
;;;;      --script tools/objmodel-planes.lisp 64
(require :asdf)
(let* ((root (uiop:pathname-directory-pathname
              (uiop:pathname-parent-directory-pathname *load-truename*)))
       (registry `(:source-registry (:directory ,root)
                    (:tree "/home/iskam/quicklisp/local-projects/")
                    (:tree "/home/iskam/quicklisp/dists/quicklisp/software/")
                    :ignore-inherited-configuration)))
  (setf (uiop:getenv "CL_SOURCE_REGISTRY") (with-standard-io-syntax (prin1-to-string registry)))
  (asdf:initialize-source-registry registry)
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/objmodel-planes/" root) :implementation))
     :ignore-inherited-configuration)))
(asdf:load-system :clamsara/workload)
(let* ((mib (or (ignore-errors (parse-integer (first uiop:command-line-arguments))) 64))
       (runtime (clamsara:make-workload-runtime
                 :receiver (clamsara:make-workload-runtime-receiver)
                 :extent (* mib 1024 1024)))
       (model (clamsara:configuration-object-model
               (clamsara:workload-runtime-configuration runtime)))
       (total 0))
  (dolist (slot '(arena words sizes alignments descriptor-kinds descriptor-generations
                  descriptor-counts header-bits base-references stage-receipts future-stages
                  locations handles stages kinds variant-code-keys variant-code-rows))
    (let* ((a (funcall (intern (format nil "HOST-MODEL-~A" slot) :clamsara) model))
           (b (sb-ext:primitive-object-size a)))
      (incf total b)
      (format t "~&PLANE ~A len=~D type=~S bytes=~D~%" slot (length a)
              (array-element-type a) b)))
  (let* ((refs (clamsara::host-model-base-references model))
         (cons-bytes (* 16 (length refs))))
    (incf total cons-bytes)
    (format t "~&PLANE base-reference-conses len=~D bytes=~D~%" (length refs) cons-bytes))
  (format t "~&PLANE MODEL-TOTAL bytes=~D (~,1F MiB) managed=~D MiB ratio=~,2F~%"
          total (/ total 1048576.0) (* 2 mib) (/ total (* 2 mib 1048576.0)))
  (clamsara:close-workload-runtime runtime))
