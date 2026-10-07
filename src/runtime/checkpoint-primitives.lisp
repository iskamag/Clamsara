;;;; Shared bounded predicates; no concrete owner admission.
(in-package #:clamsara)

(defun %checkpoint-natural-p (value &optional (maximum most-positive-fixnum))
  (and (typep value 'fixnum) (<= 0 value maximum)))
(defun %checkpoint-vector-p (value length)
  (and (typep value 'vector) (= (length value) length)))
(defun %checkpoint-local-reference-p (configuration value)
  (object-model-checkpoint-root-valid-p (configuration-object-model configuration) value))

(defun %checkpoint-valid-result (valid)
  (values (not (null valid)) (unless valid :restore-failed)))

(defmacro %checkpoint-with-valid-base (&body invariants)
  ;; Standard CLOS composition must not launder a malformed parent's second
  ;; value into success. No callback/condition is constructed on this path.
  (let ((valid (gensym "VALID-")) (reason (gensym "REASON-")))
    `(multiple-value-bind (,valid ,reason) (call-next-method)
       (%checkpoint-valid-result (and (eq ,valid t) (null ,reason) ,@invariants)))))
