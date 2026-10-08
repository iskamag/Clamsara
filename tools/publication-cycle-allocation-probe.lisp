;;;; Recurring hosted collection/ownership diagnostic; not native admission.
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
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/publication-cycle-probe/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/claimore/publication-cycle/test :force :all))
(defvar *publication-cycle-control* nil)
(defun publication-cycle-control ()
  (setf *publication-cycle-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'publication-cycle-control :stream nil)))
  (unless (plusp bytes) (error "Collection profiler missed its allocating control"))
  (format t "~&PUBLICATION-CYCLE-APROF positive control ~D B~%" bytes))
(clamsara.claimore.publication-cycle.test:run-publication-cycle-tests)
(clamsara.claimore.publication-cycle.test:run-publication-cycle-allocation-rounds)
(format t "~&PUBLICATION-CYCLE-APROF PASS~%")
