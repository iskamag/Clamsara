(in-package #:clamsara)

(defclass pending-storage ()
  ((domain :type (or null protection-domain) :initform nil :accessor pending-domain)))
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
  (let ((domain (collector-domain collector)))
    (unless (and (typep storage 'pending-storage)
                 (>= (pending-capacity storage) minimum)
                 (or (null (slot-value storage 'domain)) (eq domain (slot-value storage 'domain)))
                 (every (lambda (allocator) (eq t (pending-covers-p storage allocator))) allocators))
      (error "Pending storage lacks coverage, capacity, or shares another protection domain"))
    (setf (slot-value storage 'domain) domain)
    storage))

;;; Unified fixed-array LIFO work buffer (with fast SIMPLE-VECTOR path and
;;; compatibility support for rank-one non-simple VECTOR backings).
(defclass work-buffer (pending-storage)
  ((values :type vector :initarg :values)
   (count :type (and fixnum (integer 0 *)) :initform 0)))

(defclass pending-stack (work-buffer) ())

(defun make-work-buffer (capacity)
  (unless (and (typep capacity 'fixnum) (<= 0 capacity))
    (error "Invalid work buffer capacity"))
  (make-instance 'work-buffer :values (make-array capacity :initial-element nil)))

(defun make-pending-stack (capacity)
  (unless (and (typep capacity 'fixnum) (<= 0 capacity))
    (error "Invalid pending capacity"))
  (make-instance 'pending-stack :values (make-array capacity :initial-element nil)))

(defmethod pending-capacity ((buffer work-buffer))
  (let ((values (slot-value buffer 'values)))
    (if (typep values 'simple-vector)
        (length (the simple-vector values))
        (length (the vector values)))))

(defmethod pending-covers-p ((buffer work-buffer) (allocator allocator)) t)

(defmethod reset-pending ((buffer work-buffer))
  ;; Discarded native scan references must stop being roots too. A normally
  ;; drained buffer has count zero, so this does no capacity-wide clearing.
  (let ((count (slot-value buffer 'count))
        (values (slot-value buffer 'values)))
    (declare (type fixnum count))
    (if (typep values 'simple-vector)
        (let ((sv values))
          (declare (type simple-vector sv))
          (dotimes (index count) (setf (svref sv index) nil)))
        (dotimes (index count) (setf (aref values index) nil)))
    (setf (slot-value buffer 'count) 0)))

(defmethod push-pending ((buffer work-buffer) reference address)
  (declare (ignore address))
  (let ((count (slot-value buffer 'count))
        (values (slot-value buffer 'values)))
    (declare (type fixnum count))
    (if (typep values 'simple-vector)
        (let ((sv values))
          (declare (type simple-vector sv))
          (when (= count (length sv)) (error "Admitted work buffer capacity exhausted"))
          (setf (svref sv count) reference
                (slot-value buffer 'count) (1+ count)))
        (progn
          (when (= count (length values)) (error "Admitted pending capacity exhausted"))
          (setf (aref values count) reference
                (slot-value buffer 'count) (1+ count))))))

(defmethod pop-pending ((buffer work-buffer))
  (let ((count (slot-value buffer 'count))
        (values (slot-value buffer 'values)))
    (declare (type fixnum count))
    (if (zerop count)
        (values nil nil)
        (let ((index (1- count)))
          (declare (type fixnum index))
          (if (typep values 'simple-vector)
              (let* ((sv values)
                     (reference (svref sv index)))
                (declare (type simple-vector sv))
                (setf (slot-value buffer 'count) index
                      (svref sv index) nil)
                (values reference t))
              (let ((reference (aref values index)))
                (setf (slot-value buffer 'count) index
                      (aref values index) nil)
                (values reference t)))))))
