(in-package #:clamsara)

(defclass pending-storage ()
  ((domain :type (or null protection-domain) :initform nil)))
(defgeneric pending-capacity (storage)
  (:documentation "Maximum admitted number of simultaneously pending objects."))
(defgeneric pending-covers-p (storage allocator)
  (:documentation "Return exactly T as a cold proof that STORAGE represents every current object start
of ALLOCATOR, with a scan reference valid for its model. Capacity is checked
separately against the family's complete frontier bound. Coverage and capacity
are pure, stable properties of this admitted binding."))
(defmethod pending-covers-p ((storage pending-storage) (allocator allocator)) nil)
(defgeneric reset-pending (storage)
  (:documentation "Discard all work before a new protected marking phase."))
(defgeneric push-pending (storage reference address)
  (:documentation "Enqueue REFERENCE at its known current canonical ADDRESS in
the bound namespace. The caller keeps that same object valid, unretired and
unreused until popped or reset, and proves the maximum stored-work count.
Repeated pushes of a still-pending address may coalesce; a push after POP must
schedule it again. Capacity proofs cannot assume coalescing. Order is unspecified."))
(defgeneric pop-pending (storage)
  (:documentation "Return a pending scan reference and present-p, or NIL/NIL.
A provider may reconstruct a scan-equivalent reference with REFERENCE-AT;
this work reference never replaces a client reference or its alias flavor."))

(defgeneric make-pending-storage (allocator)
  (:documentation "Cold default provider for an allocator. A family with a
smaller proven frontier may supply its own work storage explicitly."))
(defmethod make-pending-storage ((allocator allocator))
  (make-pending-stack (allocation-capacity allocator)))

(defun check-pending-role (collector storage allocators &key (minimum 0))
  "Cold role admission for STORAGE covering every listed ALLOCATOR."
  (let ((domain (collector-domain collector)))
    (unless (and (typep storage 'pending-storage)
                 (>= (pending-capacity storage) minimum)
                 (or (null (slot-value storage 'domain))
                     (eq domain (slot-value storage 'domain)))
                 (every (lambda (allocator)
                          (eq t (pending-covers-p storage allocator)))
                        allocators))
      (error "Pending storage lacks coverage, capacity, or shares another protection domain")))
  storage)

(defclass pending-stack (pending-storage)
  ((values :type vector :initarg :values)
   (count :type (and fixnum (integer 0 *)) :initform 0)))
(defun make-pending-stack (capacity)
  (unless (and (typep capacity 'fixnum) (<= 0 capacity)) (error "Invalid pending capacity"))
  (make-instance 'pending-stack :values (make-array capacity :initial-element nil)))
(defmethod pending-capacity ((stack pending-stack)) (length (slot-value stack 'values)))
(defmethod pending-covers-p ((stack pending-stack) (allocator allocator)) t)
(defmethod reset-pending ((stack pending-stack))
  ;; Discarded native scan references must stop being roots too. A normally
  ;; drained stack has count zero, so this does no capacity-wide clearing.
  (dotimes (index (slot-value stack 'count))
    (setf (aref (slot-value stack 'values) index) nil))
  (setf (slot-value stack 'count) 0))
(defmethod push-pending ((stack pending-stack) reference address)
  (declare (ignore address))
  (let ((count (slot-value stack 'count)) (values (slot-value stack 'values)))
    (declare (type fixnum count) (type vector values))
    (when (= count (pending-capacity stack)) (error "Admitted pending capacity exhausted"))
    (setf (aref values count) reference
          (slot-value stack 'count) (1+ count))))
(defmethod pop-pending ((stack pending-stack))
  (let ((count (slot-value stack 'count)) (values (slot-value stack 'values)))
    (declare (type fixnum count) (type vector values))
    (if (zerop count)
        (values nil nil)
        (let* ((index (1- count)) (reference (aref values index)))
          (setf (slot-value stack 'count) index (aref values index) nil)
          (values reference t)))))
