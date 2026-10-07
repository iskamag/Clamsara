;;;; Exact hosted attribution; not native/transitive target admission.
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))
(let ((root (uiop:pathname-parent-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry `(:source-registry (:directory ,root) :inherit-configuration))
  (asdf:initialize-output-translations
   `(:output-translations
     (t (,(merge-pathnames ".asdf-cache/checkpoint-allocation-probe/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/runtime/checkpoint/test :force :all))
;; Actual hosted establishment is outside measurement. The first-touch probe
;; attributed 144 bytes to three generated SB-PCL cache/EMF miss functions.
;; A native supervisor must prebind closed entries, not establish runtime CLOS.
(clamsara.runtime.checkpoint-state.test:run-checkpoint-state-tests)
(clamsara.runtime.checkpoint.test:run-checkpoint-tests)
(clamsara.runtime.checkpoint-owner.test:run-checkpoint-owner-tests)
(defvar *checkpoint-positive-control* nil)
(defun checkpoint-positive-control ()
  (setf *checkpoint-positive-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'checkpoint-positive-control :stream nil)))
  (unless (and (integerp bytes) (plusp bytes)) (error "Checkpoint profiler lacks positive control"))
  (format t "~&CHECKPOINT-ALLOCATION positive-control=~D bytes~%" bytes))
(clamsara.runtime.checkpoint.test:run-checkpoint-allocation-rounds)
(clamsara.runtime.checkpoint-state.test:run-checkpoint-state-allocation-rounds)
(clamsara.runtime.checkpoint-owner.test:run-checkpoint-owner-allocation-rounds)
