(in-package #:clamsara)

(defclass mark-storage (collection-binding)
  ((domain :type (or null protection-domain) :initform nil)))
(defgeneric marked-p (storage address))
(defgeneric first-mark-p (storage address)
  (:documentation "Mark ADDRESS and return true only on first discovery."))
(defgeneric clear-marks (storage))
(defgeneric clear-marks-range (storage min-address max-address)
  (:documentation "Clear marks covering the inclusive address span [MIN-ADDRESS, MAX-ADDRESS]."))
(defmethod clear-marks-range ((storage mark-storage) min-address max-address)
  (declare (ignore min-address max-address))
  (clear-marks storage))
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
(defmethod make-bit-marks ((allocator allocator))
  (let ((stride (allocator-start-stride allocator)))
    (make-instance 'bit-marks :base (allocator-base allocator) :stride stride
                   :bits (make-array (allocator-slot-count allocator stride)
                                     :element-type 'bit :initial-element 0))))

(defun mark-index (storage address)
  (exact-stride-index address (slot-value storage 'base) (slot-value storage 'stride)))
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
(defmethod clear-marks-range ((storage bit-marks) min-address max-address)
  (let ((start (mark-index storage min-address))
        (end (1+ (mark-index storage max-address))))
    (declare (type fixnum start end))
    (fill (the simple-bit-vector (slot-value storage 'bits)) 0 :start start :end end)
    nil))
(defmethod clear-object-mark ((storage bit-marks) address)
  (let ((index (mark-index storage address)))
    (when (= 1 (sbit (slot-value storage 'bits) index))
      (setf (sbit (slot-value storage 'bits) index) 0))))
(defmethod marks-cover-p ((storage bit-marks) (allocator allocator))
  (let ((stride (allocator-start-stride allocator)))
    (and (= (slot-value storage 'base) (allocator-base allocator))
         (= (slot-value storage 'stride) stride)
         (= (length (slot-value storage 'bits)) (allocator-slot-count allocator stride)))))
(defmethod birth-marks-cover-p ((storage bit-marks) (allocator pool-allocator))
  (marks-cover-p storage allocator))

(defgeneric next-marked-object (storage allocator cursor)
  (:documentation "Return reference,address,next-cursor,present-p for the first
marked current allocation of ALLOCATOR at or after CURSOR, in allocator
inventory order. Start at (ALLOCATOR-BASE ALLOCATOR). STORAGE must cover
ALLOCATOR and protected inventory must be stable. The generic provider advances
through NEXT-ALLOCATED; a packed provider jumps to set marks without decoding
dead objects or allocating a closure."))
(defmethod next-marked-object ((storage mark-storage) (allocator allocator) cursor)
  (let ((model (allocator-model allocator)))
    (loop
      (multiple-value-bind (reference next present) (next-allocated allocator cursor)
        (unless present (return (values nil 0 next nil)))
        (setf cursor next)
        (let ((address (reference-address model reference)))
          (when (marked-p storage address)
            (return (values reference address next t))))))))
(defmethod next-marked-object ((storage bit-marks) (allocator allocator) cursor)
  (let* ((base (allocator-base allocator))
         (stride (slot-value storage 'stride))
         (bits (slot-value storage 'bits))
         (start (ceiling (- cursor base) stride)))
    (declare (type fixnum base stride cursor start) (type simple-bit-vector bits))
    (let ((index (when (< start (length bits)) (position 1 bits :start start))))
      (if index
          (let ((address (+ base (* index stride))))
            (values (reference-at (allocator-model allocator) address)
                    address (+ address stride) t))
          (values nil 0 (allocator-limit allocator) nil)))))

(defun rescan-marked-region (marking allocator marks)
  (let ((cursor (allocator-base allocator)))
    (loop
      (multiple-value-bind (reference address next present)
          (next-marked-object marks allocator cursor)
        (declare (ignore address))
        (unless present (return))
        (setf cursor next)
        (scan-object marking reference)
        ;; Reuse the bounded frontier during recovery, instead of leaving it
        ;; full for the rest of the inventory pass. This is iterative:
        ;; DRAIN-PENDING never enters overflow recovery recursively.
        (drain-pending marking)))))

(defun check-mark-storage (collector storage allocator)
  (let ((domain (collector-domain collector)))
    (unless (and (typep storage 'mark-storage)
                 (marks-cover-p storage allocator)
                 (or (null (slot-value storage 'domain)) (eq domain (slot-value storage 'domain))))
      (error "Mark storage lacks coverage or shares another protection domain"))))

(defclass mark-sweep (precise-collector)
  ((allocator :type allocator :initarg :allocator :reader sweep-allocator)
   (marks :type mark-storage :initarg :marks :reader mark-storage-of)
   (pending :type pending-storage :initarg :pending :reader pending-storage-of)))

(defun check-mark-sweep (collector)
  (let ((allocator (sweep-allocator collector)))
    (check-admitted-allocator collector allocator)
    (unless (allocator-reclaimable-p allocator)
      (error "Mark-sweep requires an allocator that can reclaim individual allocations"))
    (check-mark-storage collector (mark-storage-of collector) allocator)
    (check-pending-role collector (pending-storage-of collector) (list allocator)
                        :minimum (allocated-count allocator))))

(defun bind-mark-sweep (collector)
  (let ((domain (collector-domain collector)) (marks (mark-storage-of collector)))
    (bind-collection-users (list (sweep-allocator collector) marks) collector)
    (setf (slot-value marks 'domain) domain
          (slot-value (pending-storage-of collector) 'domain) domain)))

(defun make-mark-sweep (allocator &key (marks (make-bit-marks allocator))
                                     (pending (make-pending-storage allocator)))
  (let ((collector (make-instance 'mark-sweep :model (allocator-model allocator)
                                  :domain (allocator-domain allocator)
                                  :allocator allocator :marks marks :pending pending)))
    (validate-binding collector)
    (check-mark-sweep collector)
    (bind-mark-sweep collector)
    collector))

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
      (when (and pointer (in-allocator-p allocator address)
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
