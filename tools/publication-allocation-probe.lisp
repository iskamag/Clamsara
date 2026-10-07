;;;; Exact recurring hosted source diagnostic; not native/first-touch admission.
;;;; sbcl --no-sysinit --no-userinit --script tools/publication-allocation-probe.lisp
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))
(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,root)
     (:directory ,"/home/iskam/src/vibe/Maclina-clamsara/")
     (:tree "/home/iskam/quicklisp/local-projects/")
     (:tree "/home/iskam/quicklisp/dists/quicklisp/software/")
     :ignore-inherited-configuration))
  ;; Use a pathname+implementation directive, never a flat FASL destination.
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/publication-probe/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/claimore/publication/test :force :all))
(defvar *publication-positive-control* nil)
(defun publication-positive-control ()
  (setf *publication-positive-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'publication-positive-control :stream nil)))
  (unless (plusp bytes) (error "Publication profiler missed the allocating control"))
  (format t "~&PUBLICATION-APROF positive control ~D B~%" bytes))
(clamsara.claimore.publication.test:run-publication-tests)
(clamsara.claimore.publication.test:run-publication-allocation-rounds)
(format t "~&PUBLICATION-APROF PASS~%")
