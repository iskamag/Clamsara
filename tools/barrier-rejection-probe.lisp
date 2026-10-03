;;;; Fresh process, explicit source and isolated namestring output cache.
;;;; MODE=baseline loads the actual old driver, then only this new test owner.
(require :asdf)
(let* ((owned (uiop:pathname-parent-directory-pathname *load-truename*))
       (source (or (uiop:getenv "CLAMSARA_BARRIER_REJECTION_SOURCE") owned))
       (mode (or (uiop:getenv "CLAMSARA_BARRIER_REJECTION_MODE") "tests"))
       (cache (merge-pathnames (format nil "clamsara-barrier-rejection-~A-cache/" mode)
                              (uiop:temporary-directory))))
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,source) :ignore-inherited-configuration))
  (asdf:initialize-output-translations
   `(:output-translations (t ,(namestring cache)) :ignore-inherited-configuration))
  (cond
    ((string= mode "baseline")
     (asdf:load-system :clamsara/quality/barrier-final/test)
     (load (merge-pathnames "test/quality/barrier-rejection.lisp" owned))
     (uiop:symbol-call :clamsara.quality.barrier-history :run-barrier-rejection-baseline-counterexamples))
    ((string= mode "tests") (asdf:test-system :clamsara/quality/barrier-rejection/test))
    ((string= mode "allocation")
     #+sbcl (proclaim '(optimize (sb-c::instrument-consing 3)))
     (asdf:load-system :clamsara/quality/barrier-rejection/test :force :all)
     (uiop:symbol-call :clamsara.quality.barrier-history :run-barrier-rejection-allocation-rounds))
    (t (error "Unknown barrier rejection probe mode: ~S" mode))))
