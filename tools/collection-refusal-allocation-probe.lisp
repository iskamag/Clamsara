;;;; Actual public COLLECT no-effect refusals; hosted evidence, not native admission.
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))
(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,root)
     (:directory "/home/iskam/src/vibe/Maclina-clamsara/")
     (:tree "/home/iskam/quicklisp/local-projects/")
     (:tree "/home/iskam/quicklisp/dists/quicklisp/software/") :ignore-inherited-configuration))
  (asdf:initialize-output-translations
   `(:output-translations
     (t (,(merge-pathnames ".asdf-cache/collection-refusal-probe/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/runtime/collection-refusals/test :force :all))
(defvar *collection-refusal-control* nil)
(defun collection-refusal-control ()
  (setf *collection-refusal-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'collection-refusal-control :stream nil)))
  (unless (plusp bytes) (error "Refusal profiler missed its allocating control"))
  (format t "~&COLLECTION-REFUSAL-APROF positive control ~D B~%" bytes))
(clamsara.runtime.collection-refusals.test:run-collection-refusal-tests)
(clamsara.runtime.collection-refusals.test:run-collection-refusal-allocation-rounds)
(format t "~&COLLECTION-REFUSAL-APROF PASS~%")
