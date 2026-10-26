(defpackage #:clamsara.lisp-client-tests
  (:use #:cl)
  (:export #:audit #:audited-runtime #:make-host-client #:reset-audit #:audit-result #:fingerprint))
(in-package #:clamsara.lisp-client-tests)

;;; A second representation exercises the same portable library and VM. It has
;;; no Clamsara heap or collector: SBCL owns the conses and repairs their roots.
(defclass host-client (clamsara.lisp-client:client maclina.vm-cross:client)
  ((environment :initform (make-instance 'clostrum-basic:run-time-environment)
                :reader clamsara.lisp-client:environment)
   (execution :accessor execution)))
(defmethod clamsara.lisp-client:cons-value ((client host-client) a d) (cons a d))
(defmethod clamsara.lisp-client:cons-value-p ((client host-client) value) (consp value))
(defmethod clamsara.lisp-client:car-value ((client host-client) value) (car value))
(defmethod clamsara.lisp-client:cdr-value ((client host-client) value) (cdr value))
(defmethod (setf clamsara.lisp-client:car-value) (value (client host-client) pair)
  (setf (car pair) value))
(defmethod (setf clamsara.lisp-client:cdr-value) (value (client host-client) pair)
  (setf (cdr pair) value))
(defmethod clamsara.lisp-client:export-value ((client host-client) value) value)
(defmethod clamsara.lisp-client:evaluate-form ((client host-client) form)
  (maclina.vm-cross:call-with-execution
   (execution client)
   (lambda () (maclina.compile:eval form (clamsara.lisp-client:environment client) client))))
(defmethod maclina.vm-cross:listify-rest-args ((client host-client) nfixed stack argsi nargs)
  (loop with tail = nil
        for index downfrom (1- (+ argsi nargs)) to (+ argsi nfixed)
        do (setf tail (clamsara.lisp-client:cons-value client (aref stack index) tail))
        finally (return tail)))

;;; Compare observations of the running program, not just the NIL returned by
;;; some Gabriel entry points. Addresses are intentionally absent. Every cons,
;;; CAR/CDR read and write contributes its scalar value or pair kind to a digest.
;;; This is a test observer, not collector code or persistent guest roots.
(defclass audit ()
  ((events :initform 0 :accessor events)
   (digest :initform 0 :accessor digest)))
(defclass audited-runtime (audit clamsara.maclina:runtime) ())
(defclass audited-host-client (audit host-client) ())
(defun reset-audit (client) (setf (events client) 0 (digest client) 0))
(defun audit-result (client) (list (events client) (digest client)))
(defgeneric fingerprint (client value)
  (:method (client value)
    (if (clamsara.lisp-client:cons-value-p client value) 13 (sxhash value))))
(defun observe (client operation value)
  (incf (events client))
  (setf (digest client)
        (logand most-positive-fixnum
                (+ (* 65599 (digest client)) operation
                   (fingerprint client value)))))
(defmethod clamsara.lisp-client:cons-value :around ((client audit) a d)
  (observe client 1 a) (observe client 2 d) (call-next-method))
(defmethod clamsara.lisp-client:car-value :around ((client audit) pair)
  (let ((value (call-next-method))) (observe client 3 value) value))
(defmethod clamsara.lisp-client:cdr-value :around ((client audit) pair)
  (let ((value (call-next-method))) (observe client 4 value) value))
(defmethod (setf clamsara.lisp-client:car-value) :around (value (client audit) pair)
  (observe client 5 value) (call-next-method))
(defmethod (setf clamsara.lisp-client:cdr-value) :around (value (client audit) pair)
  (observe client 6 value) (call-next-method))

(defun make-host-client ()
  (let* ((client (make-instance 'audited-host-client))
         (environment (clamsara.lisp-client:environment client)))
    (setf (execution client) (maclina.vm-cross:make-execution client))
    (clamsara.lisp-client:install-environment client)
    (multiple-value-bind (read write boundp makunbound)
        (maclina.vm-cross:make-variable-access-closures client environment)
      (setf (clostrum:fdefinition client environment 'symbol-value) read
            (clostrum:fdefinition client environment '(setf symbol-value)) write
            (clostrum:fdefinition client environment 'boundp) boundp
            (clostrum:fdefinition client environment 'makunbound) makunbound))
    (clamsara.lisp-client:install-cons-library client)
    client))
