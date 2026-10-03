;;;; Hosted attribution, including owner-defined ordinal lookup and permutation.
;;;; This does not establish native supervisor closure or managed callback ABI.
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))
(let ((root (uiop:pathname-parent-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,root) :inherit-configuration))
  (asdf:initialize-output-translations
   `(:output-translations
     (t (,(merge-pathnames ".asdf-cache/finalizer-index-aprof/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/quality/finalizers/test :force :all))

(defvar *finalizer-index-positive-control* nil)
(defun finalizer-index-positive-control ()
  (setf *finalizer-index-positive-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'finalizer-index-positive-control :stream nil)))
  (unless (and (integerp bytes) (plusp bytes))
    (error "Finalizer profiler has no positive control"))
  (format t "~&FINALIZER-INDEX-ALLOCATION positive-control=~D bytes~%" bytes))
(clamsara.quality.finalizer-index:run-finalizer-index-allocation-rounds)
