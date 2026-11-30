(defpackage #:clamsara.test-harness
  (:use #:cl)
  (:export #:*checks* #:check #:rejects #:report))
(in-package #:clamsara.test-harness)

(defvar *checks* 0)

(defmacro check (form)
  `(progn (incf *checks*) (unless ,form (error "Failed: ~S" ',form))))

(defmacro rejects (&body body)
  `(check (handler-case (progn ,@body nil) (error () t))))

(defun report (label)
  (format t "~&~A: ~D checks passed.~%" label *checks*)
  t)
