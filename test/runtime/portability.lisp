;;;; Cold MOP admission and the implementation-specific host boundary.
(defpackage #:clamsara.runtime.portability.test
  (:use #:cl)
  (:export #:run-portability-tests))
(in-package #:clamsara.runtime.portability.test)

(defclass owner () ())
(defclass other-owner () ())
(defclass reservation () ())
(defvar *calls* 0)

(defgeneric class-hook (owner reservation event))
(defmethod class-hook ((owner owner) (reservation reservation) (event (eql :store)))
  (declare (ignore owner reservation event))
  (incf *calls*) :performed)
(defmethod class-hook :after ((owner owner) (reservation reservation) event)
  (declare (ignore owner reservation event)) (incf *calls*))

(defgeneric eql-hook (owner reservation event))
(defmethod eql-hook ((owner (eql :named-owner)) reservation (event (eql :cas)))
  (declare (ignore owner reservation event)) (incf *calls*))

(defgeneric qualifier-only-hook (owner reservation event))
(defmethod qualifier-only-hook :after ((owner owner) reservation event)
  (declare (ignore owner reservation event)) (incf *calls*))

(defgeneric other-combination (owner reservation event)
  (:method-combination progn))
(defmethod other-combination progn ((owner owner) reservation event)
  (declare (ignore owner reservation event)) (incf *calls*))

(defun run-portability-tests ()
  (let ((*calls* 0) (owner (make-instance 'owner)))
    ;; The unknown reservation argument is specialized to the author's class.
    ;; Admission must neither fabricate NIL nor invoke the hook to probe it.
    (assert (clamsara::%barrier-primary-candidate-p #'class-hook owner 2 :store))
    (assert (not (clamsara::%barrier-primary-candidate-p #'class-hook owner 2 :cas)))
    (assert (not (clamsara::%barrier-primary-candidate-p
                  #'class-hook (make-instance 'other-owner) 2 :store)))
    (assert (clamsara::%barrier-primary-candidate-p #'class-hook owner nil nil))
    (assert (clamsara::%barrier-primary-candidate-p #'eql-hook :named-owner 2 :cas))
    (assert (not (clamsara::%barrier-primary-candidate-p #'eql-hook :other-owner 2 :cas)))
    (assert (not (clamsara::%barrier-primary-candidate-p #'eql-hook :named-owner 2 :store)))
    (assert (not (clamsara::%barrier-primary-candidate-p #'qualifier-only-hook owner 2 :store)))
    (assert (handler-case
                (progn (clamsara::%barrier-primary-candidate-p #'other-combination owner 2 :store) nil)
              (clamsara::runtime-rejection (condition)
                (eq :unsupported-barrier-method-combination
                    (clamsara::runtime-rejection-reason condition)))))
    (assert (zerop *calls*))
    (assert (eq :performed (class-hook owner (make-instance 'reservation) :store)))
    (assert (= 2 *calls*)))
  ;; A hosted byte bill is an explicit client capability, not a guessed size.
  #-sbcl
  (assert (handler-case (progn (clamsara::%host-object-storage (vector 1 2)) nil)
            (clamsara::construction-rejected (condition)
              (eq :unsupported-host-accounting
                  (clamsara::construction-rejection-reason condition)))))
  (dolist (domain '((0 1) (0 255) (-129 255) (0 65535)))
    (destructuring-bind (minimum maximum) domain
      (let ((plane (clamsara::%make-integer-plane 8 minimum maximum)))
        (setf (aref plane 0) minimum (aref plane 7) maximum)
        (assert (clamsara::%integer-plane-covers-p plane minimum maximum))
        (assert (= minimum (aref plane 0))) (assert (= maximum (aref plane 7)))
        (assert (not (clamsara::%integer-plane-covers-p (make-array 8) minimum maximum))))))
  (format t "~&PORTABILITY-COLD-BOUNDARY ~A ~A PASS~%"
          (lisp-implementation-type) (lisp-implementation-version))
  t)
