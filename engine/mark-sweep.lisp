(in-package #:clamsara)

(defclass mark-storage (collection-binding)
  ((domain :type (or null protection-domain) :initform nil)))
(defgeneric marked-p (storage address))
(defgeneric first-mark-p (storage address)
  (:documentation "Mark ADDRESS and return true only on first discovery."))
(defgeneric clear-marks (storage))
(defgeneric clear-object-mark (storage address)
  (:documentation "Clear one newborn fact before its free cell is reserved.
Handle the free/uninitialized representation without altering its free link;
subsequent client formatting must preserve the cleared fact."))
(defgeneric marks-cover-p (storage allocator))
(defgeneric birth-marks-cover-p (storage allocator)
  (:documentation "Cold proof of per-cell newborn reset and compatible client
formatting, including the free/uninitialized representation."))
(defmethod birth-marks-cover-p ((storage mark-storage) (allocator allocator)) nil)

(defclass bit-marks (mark-storage)
  ((base :type (and fixnum (integer 0 *)) :initarg :base)
   (stride :type (and fixnum (integer 1 *)) :initarg :stride)
   (bits :type simple-bit-vector :initarg :bits)))

(defgeneric make-bit-marks (allocator)
  (:documentation "Marks keyed by the allocator's actual start geometry."))
(defmethod make-bit-marks ((allocator pool-allocator))
  (make-instance 'bit-marks :base (allocator-base allocator) :stride (pool-stride allocator)
                 :bits (make-array (pool-capacity allocator) :element-type 'bit :initial-element 0)))
(defmethod make-bit-marks ((allocator bump-allocator))
  (let ((stride (allocation-quantum (allocator-model allocator))))
    (make-instance 'bit-marks :base (allocator-base allocator) :stride stride
                   :bits (make-array (/ (- (allocator-limit allocator) (allocator-base allocator)) stride)
                                     :element-type 'bit :initial-element 0))))

(defun mark-index (storage address)
  (let ((base (slot-value storage 'base)) (stride (slot-value storage 'stride)))
    (declare (type fixnum address base stride))
    ;; Keep exact alignment checks without constructing a rational quotient.
    ;; Strides need not be powers of two (e.g. a segregated 48-byte pool).
    (multiple-value-bind (index remainder) (truncate (- address base) stride)
      (unless (zerop remainder) (error "Unaligned mark address"))
      index)))
(defmethod marked-p ((storage bit-marks) address)
  (= 1 (sbit (slot-value storage 'bits) (mark-index storage address))))
(defmethod first-mark-p ((storage bit-marks) address)
  (let ((index (mark-index storage address)))
    (when (zerop (sbit (slot-value storage 'bits) index))
      (setf (sbit (slot-value storage 'bits) index) 1)
      t)))
(defmethod clear-marks ((storage bit-marks))
  ;; Keep packed storage and let the host clear words in bulk. Looking up the
  ;; same component slot for each individual bit dominates otherwise empty GC.
  (fill (slot-value storage 'bits) 0)
  nil)
(defmethod clear-object-mark ((storage bit-marks) address)
  (let ((index (mark-index storage address)))
    (when (= 1 (sbit (slot-value storage 'bits) index))
      (setf (sbit (slot-value storage 'bits) index) 0))))
(defmethod marks-cover-p ((storage bit-marks) (allocator pool-allocator))
  (and (= (slot-value storage 'base) (allocator-base allocator))
       (= (slot-value storage 'stride) (pool-stride allocator))
       (= (length (slot-value storage 'bits)) (pool-capacity allocator))))
(defmethod marks-cover-p ((storage bit-marks) (allocator bump-allocator))
  (let ((stride (allocation-quantum (allocator-model allocator))))
    (and (= (slot-value storage 'base) (allocator-base allocator))
         (= (slot-value storage 'stride) stride)
         (= (length (slot-value storage 'bits))
            (/ (- (allocator-limit allocator) (allocator-base allocator)) stride)))))
(defmethod birth-marks-cover-p ((storage bit-marks) (allocator pool-allocator))
  (marks-cover-p storage allocator))

(defun rescan-marked-region (marking allocator marks)
  (let ((cursor (allocator-base allocator)) (model (allocator-model allocator)))
    (loop
      (multiple-value-bind (reference next present) (next-allocated allocator cursor)
        (unless present (return))
        (setf cursor next)
        (when (marked-p marks (reference-address model reference))
          (scan-object marking reference)
          ;; Reuse the bounded frontier during recovery, instead of leaving
          ;; it full for the rest of the inventory pass. This is iterative:
          ;; DRAIN-PENDING never enters overflow recovery recursively.
          (drain-pending marking))))))

(defclass mark-sweep (precise-collector)
  ((allocator :type allocator :initarg :allocator :reader sweep-allocator)
   (marks :type mark-storage :initarg :marks :reader mark-storage-of)
   (pending :type pending-storage :initarg :pending :reader pending-storage-of)))

(defun make-mark-sweep (allocator &key (marks (make-bit-marks allocator))
                                     (pending (make-pending-storage allocator)))
  (let ((collector (make-instance 'mark-sweep :model (allocator-model allocator)
                                  :domain (allocator-domain allocator)
                                  :allocator allocator :marks marks :pending pending)))
    (validate-binding collector)
    collector))

(defmethod validate-binding :after ((collector mark-sweep))
  (let ((marks (mark-storage-of collector)) (pending (pending-storage-of collector))
        (domain (collector-domain collector)))
    (unless (and (eq (collector-model collector) (allocator-model (sweep-allocator collector)))
                 (member (sweep-allocator collector) (slot-value domain 'allocators))
                 (marks-cover-p marks (sweep-allocator collector))
                 (typep pending 'pending-storage)
                 (eq t (pending-covers-p pending (sweep-allocator collector)))
                 (>= (pending-capacity pending) (allocated-count (sweep-allocator collector)))
                 (or (null (slot-value marks 'domain)) (eq (slot-value marks 'domain) domain))
                 (or (null (slot-value pending 'domain)) (eq (slot-value pending 'domain) domain)))
      (error "Mark or pending storage lacks coverage or shares another protection domain"))
    ;; These two explicit mutable owners require protection. No reflected
    ;; inventory of the collector's reachable CLOS objects is involved.
    (check-collection-user (sweep-allocator collector) collector)
    (check-collection-user marks collector)
    (bind-collection-user (sweep-allocator collector) collector)
    (bind-collection-user marks collector)
    (setf (slot-value marks 'domain) domain (slot-value pending 'domain) domain)))

(defun prepare-marking (collector clear)
  ;; Allocation since cold construction can increase the live bound.
  (unless (>= (pending-capacity (pending-storage-of collector))
              (allocated-count (sweep-allocator collector)))
    (error "Pending storage cannot cover the current allocation count"))
  (when clear (clear-marks (mark-storage-of collector)))
  (reset-pending (pending-storage-of collector)))

(defmethod prepare-collection ((collector mark-sweep))
  (prepare-marking collector t))

(defmethod trace-reference ((collector mark-sweep) value)
  (let ((allocator (sweep-allocator collector)) (model (collector-model collector)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (when (and pointer (<= (allocator-base allocator) address) (< address (allocator-limit allocator))
                 (first-mark-p (mark-storage-of collector) address))
        (push-pending (pending-storage-of collector) value address))))
  value)

(defmethod next-pending-object ((collector mark-sweep))
  (pop-pending (pending-storage-of collector)))

(defgeneric reclaim-unmarked (allocator marks owner)
  (:documentation "Reclaim the unmarked population after tracing closes.
Providers may sweep individual objects or reclaim lines in one batch."))
(defmethod reclaim-unmarked ((allocator allocator) marks owner)
  (let* ((model (allocator-model allocator))
         (cursor (allocator-base allocator)))
    (loop
      (multiple-value-bind (reference next present) (next-allocated allocator cursor)
        (unless present (return))
        (setf cursor next)
        (multiple-value-bind (address pointer) (reference-address model reference)
          (declare (ignore pointer))
          (unless (marked-p marks address) (release-object allocator reference owner)))))))

(defmethod finish-collection ((collector mark-sweep))
  (reclaim-unmarked (sweep-allocator collector) (mark-storage-of collector) collector))
