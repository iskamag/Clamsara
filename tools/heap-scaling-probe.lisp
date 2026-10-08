;;;; Scaling law: host dynamic-space cost as a function of managed extent.
;;;; Constructs the ordinary default runtime at several extents, GCs, and
;;;; records retained usage, so structural (per-managed-byte) cost can be
;;;; separated from fixed and accidental cost.
;;;;
;;;; sbcl --dynamic-space-size 8192 --no-sysinit --no-userinit \
;;;;      --script tools/heap-scaling-probe.lisp
(require :asdf)
(let* ((root (uiop:pathname-directory-pathname
              (uiop:pathname-parent-directory-pathname *load-truename*)))
       (registry `(:source-registry (:directory ,root)
                    (:tree "/home/iskam/quicklisp/local-projects/")
                    (:tree "/home/iskam/quicklisp/dists/quicklisp/software/")
                    :ignore-inherited-configuration)))
  (setf (uiop:getenv "CL_SOURCE_REGISTRY")
        (with-standard-io-syntax (prin1-to-string registry)))
  (asdf:initialize-source-registry registry)
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/heap-scaling/" root)
                              :implementation))
     :ignore-inherited-configuration)))
(asdf:load-system :clamsara/workload)

(defun used () (sb-ext:gc :full t) (sb-kernel:dynamic-usage))

(defun model-bytes (model)
  (let ((total 0))
    (dolist (slot '(arena words sizes alignments descriptor-kinds
                    descriptor-generations descriptor-counts header-bits
                    base-references stage-receipts future-stages))
      (let ((a (funcall (intern (format nil "HOST-MODEL-~A" slot) :clamsara) model)))
        (incf total (sb-ext:primitive-object-size a))))
    ;; base-reference conses
    (incf total (* 16 (length (clamsara::host-model-base-references model))))
    total))

(let ((base (used)))
  (format t "~&SCALE floor=~D (~,1F MiB)~%" base (/ base 1048576.0))
  (dolist (mib '(4 8 16 32 64))
    (let* ((extent (* mib 1024 1024))
           (before (used))
           (runtime (clamsara:make-workload-runtime
                     :receiver (clamsara:make-workload-runtime-receiver)
                     :extent extent))
           (after (used))
           (configuration (clamsara:workload-runtime-configuration runtime))
           (model (clamsara:configuration-object-model configuration))
           (plan (clamsara:workload-runtime-plan runtime))
           (cost (- after before)))
      (format t "~&SCALE extent=~D MiB host-cost=~D B (~,2F MiB) ratio=~,2F~%"
              mib cost (/ cost 1048576.0) (/ cost extent))
      (format t "~&SCALE   model=~D B (~,2F MiB) trace-capacity=~D~%"
              (model-bytes model) (/ (model-bytes model) 1048576.0)
              (clamsara::%plan-trace-capacity plan))
      (clamsara:close-workload-runtime runtime))))
