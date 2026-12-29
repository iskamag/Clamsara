(in-package #:clamsara)

(defclass mark-storage (collection-binding)
  ((domain :type (or null protection-domain) :initform nil :accessor mark-storage-domain)))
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

;;; BIT-MARKS backed by CLAMSARA.STRATA:HOST-BIT-STRATUM with 64-bit word scanning.
(defclass bit-marks (mark-storage)
  ((base :type address :initarg :base)
   (stride :type (and fixnum (integer 1 *)) :initarg :stride)
   (stride-shift :type fixnum :initarg :stride-shift :initform -1)
   (stride-mask :type fixnum :initarg :stride-mask :initform 0)
   (stratum :type host-bit-stratum :initarg :stratum :reader mark-stratum)))

(defgeneric make-bit-marks (allocator)
  (:documentation "Marks keyed by the allocator's actual start geometry."))
(defmethod make-bit-marks ((allocator allocator))
  (let* ((stride (allocator-start-stride allocator))
         (shift (power-of-two-shift stride)))
    (make-instance 'bit-marks
                   :base (allocator-base allocator) :stride stride
                   :stride-shift shift :stride-mask (if (>= shift 0) (1- stride) 0)
                   :stratum (make-host-bit-stratum (allocator-slot-count allocator stride)))))

(defun mark-index (storage address)
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 64) address))
  (let ((shift (slot-value storage 'stride-shift))
        (base (slot-value storage 'base)))
    (declare (type fixnum shift) (type (unsigned-byte 64) base))
    (if (>= shift 0)
        (exact-shift-index address base (the (integer 0 60) shift)
                           (the fixnum (slot-value storage 'stride-mask)))
        (exact-stride-index address base (slot-value storage 'stride)))))

(defmethod marked-p ((storage bit-marks) address)
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 64) address))
  (let ((shift (slot-value storage 'stride-shift))
        (base (slot-value storage 'base)))
    (declare (type fixnum shift) (type (unsigned-byte 64) base))
    (let ((index (if (>= shift 0)
                     (exact-shift-index address base (the (integer 0 60) shift)
                                        (the fixnum (slot-value storage 'stride-mask)))
                     (exact-stride-index address base (slot-value storage 'stride)))))
      (declare (type fixnum index))
      (= 1 (host-bit-stratum-ref (slot-value storage 'stratum) index)))))

(defmethod first-mark-p ((storage bit-marks) address)
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 64) address))
  (let ((shift (slot-value storage 'stride-shift))
        (base (slot-value storage 'base)))
    (declare (type fixnum shift) (type (unsigned-byte 64) base))
    (let ((index (if (>= shift 0)
                     (exact-shift-index address base (the (integer 0 60) shift)
                                        (the fixnum (slot-value storage 'stride-mask)))
                     (exact-stride-index address base (slot-value storage 'stride)))))
      (declare (type fixnum index))
      (host-bit-stratum-test-and-set! (slot-value storage 'stratum) index))))

(defmethod clear-marks ((storage bit-marks))
  (stratum-clear (slot-value storage 'stratum))
  nil)

(defmethod clear-marks-range ((storage bit-marks) min-address max-address)
  (when (> min-address max-address)
    (return-from clear-marks-range nil))
  (let ((start (mark-index storage min-address))
        (end (1+ (mark-index storage max-address))))
    (declare (type fixnum start end))
    (stratum-clear-range (slot-value storage 'stratum) start end)
    nil))

(defmethod clear-object-mark ((storage bit-marks) address)
  (host-bit-stratum-clear-bit! (slot-value storage 'stratum) (mark-index storage address)))

(defmethod marks-cover-p ((storage bit-marks) (allocator allocator))
  (let ((stride (allocator-start-stride allocator)))
    (and (= (slot-value storage 'base) (allocator-base allocator))
         (= (slot-value storage 'stride) stride)
         (= (stratum-cell-count (slot-value storage 'stratum))
            (allocator-slot-count allocator stride)))))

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
         (shift (slot-value storage 'stride-shift))
         (mask (slot-value storage 'stride-mask))
         (st (slot-value storage 'stratum))
         (diff (if (<= cursor base) 0 (- cursor base)))
         (start (if (>= shift 0)
                    (ash (+ diff mask) (- shift))
                    (ceiling diff stride))))
    (declare (type fixnum stride shift mask diff start))
    (let ((index (host-bit-stratum-next-one st start)))
      (if index
          (let ((address (+ base (if (>= shift 0)
                                     (ash (the fixnum index) shift)
                                     (* (the fixnum index) stride)))))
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

(defclass mark-sweep (precise-collector bounded-marking)
  ((allocator :type allocator :initarg :allocator :reader sweep-allocator)
   (marks :type mark-storage :initarg :marks :reader mark-storage-of)
   ;; Alias work slot with :pending initarg & pending-storage-of reader.
   (work :initarg :pending :reader pending-storage-of)))

(defun check-mark-sweep (collector)
  (let ((allocator (sweep-allocator collector)))
    (check-admitted-allocator collector allocator)
    (unless (allocator-reclaimable-p allocator)
      (error "Mark-sweep requires an allocator that can reclaim individual allocations"))
    (check-mark-storage collector (mark-storage-of collector) allocator)
    (check-pending-role collector (pending-storage-of collector) (list allocator)
                        :minimum (if (plusp (allocated-count allocator)) 1 0))))

(defun bind-mark-sweep (collector)
  (let ((domain (collector-domain collector)) (marks (mark-storage-of collector)))
    (bind-collection-users (list (sweep-allocator collector) marks) collector)
    (setf (slot-value marks 'domain) domain
          (slot-value (pending-storage-of collector) 'domain) domain)))

(defun make-mark-sweep (allocator &key (marks (make-bit-marks allocator))
                                     (pending (make-pending-storage allocator)))
  (let ((collector (make-instance 'mark-sweep :model (allocator-model allocator)
                                  :domain (allocator-domain allocator)
                                  :allocator allocator :marks marks :work pending)))
    (validate-binding collector)
    (check-mark-sweep collector)
    (bind-mark-sweep collector)
    collector))

(defmethod collector-reserve ((collector mark-sweep) bytes &optional owner)
  (reserve (sweep-allocator collector) bytes owner))

(defun prepare-marking (collector clear)
  ;; Bounded marking requires at least 1 work slot whenever allocations exist.
  (let ((count (allocated-count (sweep-allocator collector)))
        (cap (pending-capacity (pending-storage-of collector))))
    (when (and (plusp count) (zerop cap))
      (error "Pending storage cannot cover the current allocation count")))
  (when clear (clear-marks (mark-storage-of collector)))
  (reset-marking-work collector))

(defmethod prepare-collection ((collector mark-sweep))
  (prepare-marking collector t))

(defmethod trace-reference ((collector mark-sweep) value)
  (let ((allocator (sweep-allocator collector)) (model (collector-model collector)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (when (and pointer (in-allocator-p allocator address)
                 (first-mark-p (mark-storage-of collector) address))
        (enqueue-marked collector value address))))
  value)

(defmethod rescan-marked-objects ((collector mark-sweep))
  (rescan-marked-region collector (sweep-allocator collector) (mark-storage-of collector)))

(defmethod collect-body ((collector mark-sweep) roots)
  (prepare-collection collector)
  (map-root-references roots collector)
  (finish-marking-work collector)
  (finish-collection collector))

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

(defmethod collector-contains-start-p ((collector mark-sweep) address)
  (allocator-start-p (sweep-allocator collector) address))
(defmethod collector-live-count ((collector mark-sweep))
  (allocated-count (sweep-allocator collector)))
