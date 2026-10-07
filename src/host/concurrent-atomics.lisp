;;;; Actual SBCL word CAS; separate from the serialized simulator capability.
(in-package #:clamsara)

(defclass sbcl-concurrent-atomics () ())
(defclass sbcl-atomic-word ()
  ((value :initarg :value :accessor %sbcl-atomic-value)))
(defun make-sbcl-concurrent-atomics ()
  #+sbcl (make-instance 'sbcl-concurrent-atomics)
  #-sbcl (values nil :unsupported))
#+sbcl
(defmethod atomic-word-limit ((atomics sbcl-concurrent-atomics)) most-positive-fixnum)
#+sbcl
(defmethod atomic-execution-identity ((atomics sbcl-concurrent-atomics)) sb-thread:*current-thread*)
#+sbcl
(defmethod make-atomic-word ((atomics sbcl-concurrent-atomics) initial-value)
  (unless (typep initial-value '(integer 0 #.most-positive-fixnum))
    (error "Concurrent atomic word must be a nonnegative fixnum"))
  (values (make-instance 'sbcl-atomic-word :value initial-value) :complete))
#+sbcl
(defmethod atomic-load ((atomics sbcl-concurrent-atomics) (place sbcl-atomic-word) order)
  (unless (eq order :sequential) (error "This concurrent leaf admits sequential ordering only"))
  (sb-thread:barrier (:memory))
  (let ((value (%sbcl-atomic-value place))) (sb-thread:barrier (:memory)) value))
#+sbcl
(defmethod atomic-store ((atomics sbcl-concurrent-atomics) (place sbcl-atomic-word) value order)
  (unless (and (eq order :sequential) (typep value '(integer 0 #.most-positive-fixnum)))
    (error "Invalid concurrent atomic store"))
  (sb-thread:barrier (:memory))
  (setf (%sbcl-atomic-value place) value)
  (sb-thread:barrier (:memory)) value)
#+sbcl
(defmethod atomic-cas ((atomics sbcl-concurrent-atomics) (place sbcl-atomic-word) old new order)
  (unless (and (eq order :sequential) (typep old '(integer 0 #.most-positive-fixnum))
               (typep new '(integer 0 #.most-positive-fixnum)))
    (error "Invalid concurrent atomic CAS"))
  (sb-ext:compare-and-swap (slot-value place 'value) old new))
