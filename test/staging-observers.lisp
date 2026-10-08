;;;; Hosted test observers have distinct MOP identities, independent of load order.
(defpackage #:clamsara.test.staging
  (:use #:cl #:clamsara)
  (:export #:staging-observer #:register-observer #:observe-copy-completed))
(in-package #:clamsara.test.staging)

(defclass staging-observer () ())
(defvar *observers* nil)
(defun register-observer (observer)
  ;; Cold test loading only. Re-loading a suite replaces its old observer.
  (check-type observer staging-observer)
  (setf *observers* (cons observer
                         (remove (class-of observer) *observers* :key #'class-of :test #'eq)))
  observer)
(defgeneric observe-copy-completed (observer model source address capacity))
(defmethod observe-copy-completed ((observer staging-observer) model source address capacity)
  (declare (ignore observer model source address capacity)) (values))
(defmethod copy-object-to-staging :after ((model t) source address capacity)
  ;; One primitive qualifier; modules contribute ordinary observer methods.
  ;; Several :AFTER (T T T T) methods would replace each other silently.
  (dolist (observer *observers*)
    (observe-copy-completed observer model source address capacity))
  (values))
