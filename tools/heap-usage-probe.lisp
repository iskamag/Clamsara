;;;; Hosted construction footprint diagnostic.
;;;;
;;;; Reports dynamic-space usage around the ordinary default workload
;;;; construction, with a full GC at each boundary so load-time garbage does
;;;; not mask the retained cost. Construction backing is released by
;;;; CLOSE-WORKLOAD-RUNTIME; the final reading returns to the post-load floor.
;;;;
;;;; sbcl --no-sysinit --no-userinit --script tools/heap-usage-probe.lisp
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
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/heap-usage-probe/" root)
                              :implementation))
     :ignore-inherited-configuration)))

(defun heap-report (label)
  (sb-ext:gc :full t)
  (let ((used (sb-kernel:dynamic-usage)))
    (format t "~&HEAP-PROBE ~A dynamic-used=~D (~,1F MiB) dynamic-space=~D (~,1F MiB)~%"
            label used (/ used 1048576.0)
            (sb-ext:dynamic-space-size)
            (/ (sb-ext:dynamic-space-size) 1048576.0))
    (finish-output)))

(heap-report "before-load")
(asdf:load-system :clamsara/workload)
(heap-report "after-load-workload")

(let ((receiver (clamsara:make-workload-runtime-receiver)))
  (heap-report "before-default-construction")
  (let ((runtime (clamsara:make-workload-runtime :receiver receiver)))
    (heap-report "after-default-construction")
    (let* ((configuration (clamsara:workload-runtime-configuration runtime))
           (plan (clamsara:workload-runtime-plan runtime)))
      (format t "~&HEAP-PROBE trace-capacity=~D required-work-capacity=~D~%"
              (clamsara::%plan-trace-capacity plan)
              (clamsara::%plan-required-work-capacity plan))
      (let ((account (clamsara::%configuration-capacity-account configuration))
            (total 0))
        (loop for entry across account
              do (incf total (clamsara::%capacity-account-entry-physical-bytes entry))
                 (format t "~&HEAP-PROBE resource ~A rep=~S handle=~D physical=~D~%"
                         (clamsara::%capacity-account-entry-identity entry)
                         (clamsara::%capacity-account-entry-representation entry)
                         (length (clamsara::%capacity-account-entry-handle entry))
                         (clamsara::%capacity-account-entry-physical-bytes entry))
              finally (format t "~&HEAP-PROBE acquired account total physical=~D~%"
                              total))))
    (clamsara:close-workload-runtime runtime)
    (heap-report "after-close")))
(heap-report "end")
