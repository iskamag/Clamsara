;;;; Actual hosted read/permit reuse and committed MGC capture/adoption/retirement.
;;;; Cold construction and method-cache establishment are outside attribution.
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))
(let ((root (uiop:pathname-parent-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry `(:source-registry (:directory ,root) :inherit-configuration))
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/retained-view-aprof/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/claimore/retained-view/test :force :all))
(defvar *retained-view-allocation-control* nil)
(defun retained-view-allocation-control ()
  (setf *retained-view-allocation-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'retained-view-allocation-control :stream nil)))
  (assert (plusp bytes))
  (format t "~&RETAINED-VIEW-ALLOCATION positive-control=~D bytes~%" bytes))
(clamsara.claimore.retained-view.test:run-retained-view-allocation)
