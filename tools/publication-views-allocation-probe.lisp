;;;; Actual recurring composed ownership; warmed hosted evidence only.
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
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/publication-views-probe/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/claimore/publication-views/test :force :all))
(defvar *publication-views-control* nil)
(defun publication-views-control ()
  (setf *publication-views-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'publication-views-control :stream nil)))
  (unless (plusp bytes) (error "Composed profiler missed its allocating control"))
  (format t "~&PUBLICATION-VIEWS-APROF positive control ~D B~%" bytes))
(clamsara.claimore.publication-views.test:run-publication-view-tests)
(clamsara.claimore.publication-views.test:run-publication-view-allocation-rounds)
(format t "~&PUBLICATION-VIEWS-APROF PASS~%")
