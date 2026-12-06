(defpackage #:clamsara.raw-metadata
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.strata-protocol)
  (:export
   #:va-bit-plane-storage #:va-byte-plane-storage
   #:metadata-space #:metadata-table-base #:metadata-table-bytes
   #:metadata-region-base #:metadata-region-limit #:metadata-granularity
   #:metadata-granularity-shift #:metadata-bit-count #:metadata-entry-count
   #:bit-plane-get #:bit-plane-set #:bit-plane-atomic-set #:bit-plane-clear
   #:bit-plane-clear-all #:bit-plane-clear-range #:bit-plane-next-set
   #:raw-bit-marks #:make-raw-bit-marks #:raw-bit-marks-required-bytes
   #:va-card-barrier #:make-va-card-barrier #:va-card-barrier-required-bytes
   #:pte-dirty-barrier #:make-pte-dirty-barrier))
(in-package #:clamsara.raw-metadata)

;;; ---------------------------------------------------------------------------
;;; MOP Logical Role x Physical Storage Metadata over 64-bit MEMORY-SPACE.
;;; Collectors talk only to logical protocols (mark-storage, dirty-object-barrier);
;;; storage mixins supply raw VA side-tables, byte planes, or hardware PTE bits.
;;; All arithmetic stays strictly within 64-bit unsigned words (zero bignums).
;;; ---------------------------------------------------------------------------

(defconstant +u64-all-ones+ #xffffffffffffffff)
(defconstant +u64-space-limit+ #x10000000000000000)

;;; Physical storage mixin 1: packed bit plane in raw MEMORY-SPACE.
(defclass va-bit-plane-storage ()
  ((space :type memory-space :initarg :space :reader metadata-space)
   (table-base :type (unsigned-byte 64) :initarg :table-base :reader metadata-table-base)
   (table-bytes :type (unsigned-byte 64) :initarg :table-bytes :reader metadata-table-bytes)
   (region-base :type (unsigned-byte 64) :initarg :region-base :reader metadata-region-base)
   (region-limit :type (integer 1 #x10000000000000000) :initarg :region-limit :reader metadata-region-limit)
   (granularity :type (and fixnum (integer 1 *)) :initarg :granularity :reader metadata-granularity)
   (granularity-shift :type (and fixnum (integer 0 *)) :initarg :granularity-shift :reader metadata-granularity-shift)
   (granularity-mask :type (and fixnum (integer 0 *)) :initarg :granularity-mask)
   (bit-count :type (unsigned-byte 64) :initarg :bit-count :reader metadata-bit-count)))

(defun check-va-plane-geometry (space table-base table-bytes region-base region-limit granularity)
  (unless (and (typep space 'memory-space)
               (typep table-base '(unsigned-byte 64))
               (typep table-bytes '(unsigned-byte 64))
               (plusp table-bytes)
               (<= (+ table-base table-bytes) +u64-space-limit+)
               (typep region-base '(unsigned-byte 64))
               (typep region-limit '(integer 1 #x10000000000000000))
               (< region-base region-limit)
               (or (<= (+ table-base table-bytes) region-base)
                   (<= region-limit table-base))
               (power-of-two-p granularity)
               (zerop (logand region-base (1- granularity)))
               (zerop (logand (- region-limit region-base) (1- granularity)))
               (zerop (logand table-base 7))
               (zerop (logand table-bytes 7)))
    (error "Invalid VA metadata plane geometry")))

(defun bit-plane-index (storage address)
  (declare (type (unsigned-byte 64) address))
  (let ((base (slot-value storage 'region-base))
        (mask (slot-value storage 'granularity-mask))
        (shift (slot-value storage 'granularity-shift)))
    (declare (type (unsigned-byte 64) base) (type fixnum mask shift))
    (unless (and (<= base address) (< address (slot-value storage 'region-limit)))
      (error "Address lies outside metadata region"))
    (let ((diff (- address base)))
      (declare (type fixnum diff))
      (unless (zerop (logand diff mask))
        (error "Unaligned address for metadata granularity"))
      (ash diff (- shift)))))

(defun u64-low-bits-mask (count)
  "Return a 64-bit mask with bits [0, COUNT) set, for 0 <= COUNT <= 63."
  (declare (type (integer 0 63) count))
  (1- (ash 1 count)))

(defun u64-high-bits-mask (lo)
  "Return a 64-bit mask with bits [LO, 63] set, for 0 <= LO <= 63. Zero bignums."
  (declare (type (integer 0 63) lo))
  (logandc2 +u64-all-ones+ (u64-low-bits-mask lo)))

(defun u64-upto-bit-mask (hi)
  "Return a 64-bit mask with bits [0, HI] set, for 0 <= HI <= 63. Zero bignums."
  (declare (type (integer 0 63) hi))
  (ash +u64-all-ones+ (- hi 63)))

(defun u64-lowest-set-bit-index (word)
  "Return bit index 0..63 of lowest set bit in nonzero 64-bit WORD. Pure unsigned 64-bit."
  (declare (type (unsigned-byte 64) word))
  (let* ((inv (logxor word +u64-all-ones+))
         (isolated (logand word (1+ inv))))
    (declare (type (unsigned-byte 64) inv isolated))
    (1- (integer-length isolated))))

(defun bit-plane-get (storage address)
  (declare (type (unsigned-byte 64) address))
  (let* ((bit (bit-plane-index storage address))
         (word-addr (+ (slot-value storage 'table-base) (ash (ash bit -6) 3)))
         (word (mem-u64 (slot-value storage 'space) word-addr)))
    (declare (type fixnum bit) (type (unsigned-byte 64) word))
    (logbitp (logand bit 63) word)))

(defun bit-plane-set (storage address)
  (declare (type (unsigned-byte 64) address))
  (let* ((bit (bit-plane-index storage address))
         (word-addr (+ (slot-value storage 'table-base) (ash (ash bit -6) 3)))
         (space (slot-value storage 'space))
         (mask (ash 1 (logand bit 63)))
         (old (mem-u64 space word-addr)))
    (declare (type fixnum bit) (type (unsigned-byte 64) mask old))
    (when (zerop (logand old mask))
      (setf (mem-u64 space word-addr) (logior old mask))
      t)))

(defun bit-plane-atomic-set (storage address)
  "Atomically set mark bit for ADDRESS on ATOMIC-MEMORY; return T iff first setter."
  (declare (type (unsigned-byte 64) address))
  (let* ((space (slot-value storage 'space))
         (bit (bit-plane-index storage address))
         (word-addr (+ (slot-value storage 'table-base) (ash (ash bit -6) 3)))
         (mask (ash 1 (logand bit 63)))
         (old (mem-atomic-or-u64 space word-addr mask :acq-rel)))
    (declare (type fixnum bit) (type (unsigned-byte 64) mask old))
    (zerop (logand old mask))))

(defun bit-plane-clear (storage address)
  (declare (type (unsigned-byte 64) address))
  (let* ((bit (bit-plane-index storage address))
         (word-addr (+ (slot-value storage 'table-base) (ash (ash bit -6) 3)))
         (space (slot-value storage 'space))
         (mask (ash 1 (logand bit 63)))
         (old (mem-u64 space word-addr)))
    (declare (type fixnum bit) (type (unsigned-byte 64) mask old))
    (unless (zerop (logand old mask))
      (setf (mem-u64 space word-addr) (logandc2 old mask)))
    nil))

(defun bit-plane-clear-all (storage)
  (let ((space (slot-value storage 'space))
        (base (slot-value storage 'table-base))
        (bytes (slot-value storage 'table-bytes)))
    (if (and (typep space 'paged-memory-capability)
             (zerop (logand base (1- (page-size space))))
             (zerop (logand bytes (1- (page-size space)))))
        (zero-pages space base bytes)
        (mem-zero space base bytes)))
  nil)

(defun bit-plane-clear-range (storage min-address max-address)
  (declare (type (unsigned-byte 64) min-address max-address))
  (unless (<= min-address max-address)
    (error "Invalid mark clear range: MIN-ADDRESS exceeds MAX-ADDRESS"))
  (let* ((start-bit (bit-plane-index storage min-address))
         (end-bit (bit-plane-index storage max-address))
         (start-word (ash start-bit -6))
         (end-word (ash end-bit -6))
         (lo (logand start-bit 63))
         (hi (logand end-bit 63))
         (first-mask (u64-high-bits-mask lo))
         (last-mask (u64-upto-bit-mask hi))
         (space (slot-value storage 'space))
         (tbase (slot-value storage 'table-base)))
    (declare (type fixnum start-bit end-bit start-word end-word)
             (type (integer 0 63) lo hi)
             (type (unsigned-byte 64) first-mask last-mask))
    (if (= start-word end-word)
        (let* ((mask (logand first-mask last-mask))
               (waddr (+ tbase (ash start-word 3)))
               (old (mem-u64 space waddr)))
          (declare (type (unsigned-byte 64) mask old))
          (setf (mem-u64 space waddr) (logandc2 old mask)))
        (let ((first-addr (+ tbase (ash start-word 3)))
              (last-addr (+ tbase (ash end-word 3))))
          (setf (mem-u64 space first-addr)
                (logandc2 (mem-u64 space first-addr) first-mask))
          (when (> (- end-word start-word) 1)
            (mem-zero space (+ first-addr 8) (ash (- end-word start-word 1) 3)))
          (setf (mem-u64 space last-addr)
                (logandc2 (mem-u64 space last-addr) last-mask)))))
  nil)

(defun bit-plane-next-set (storage start-bit)
  "Find lowest set bit index >= START-BIT in STORAGE by scanning 64-bit words."
  (declare (type fixnum start-bit))
  (let* ((total (slot-value storage 'bit-count))
         (space (slot-value storage 'space))
         (tbase (slot-value storage 'table-base))
         (clamped (max 0 start-bit)))
    (declare (type fixnum clamped))
    (when (>= clamped total) (return-from bit-plane-next-set nil))
    (let* ((word-idx (ash clamped -6))
           (total-words (ash (+ total 63) -6))
           (first-bit (logand clamped 63)))
      (declare (type fixnum word-idx total-words) (type (integer 0 63) first-bit))
      (loop for w from word-idx below total-words do
        (let ((word (mem-u64 space (+ tbase (ash w 3)))))
          (declare (type (unsigned-byte 64) word))
          (when (and (= w word-idx) (plusp first-bit))
            (setf word (logand word (u64-high-bits-mask first-bit))))
          (unless (zerop word)
            (let ((idx (+ (ash w 6) (u64-lowest-set-bit-index word))))
              (return (when (< idx total) idx)))))))))

;;; Composed MOP logical role: RAW-BIT-MARKS (mark-storage over va-bit-plane-storage).
(defclass raw-bit-marks (mark-storage va-bit-plane-storage) ())

(defun raw-bit-marks-required-bytes (allocator)
  "Exact 8-byte-aligned side-table byte size for one mark bit per ALLOCATOR start."
  (let* ((stride (allocator-start-stride allocator))
         (bits (allocator-slot-count allocator stride)))
    (ash (ash (+ bits 63) -6) 3)))

(defun make-raw-bit-marks (space table-base allocator &key table-bytes)
  "Bind packed bit marks for ALLOCATOR in raw MEMORY-SPACE starting at TABLE-BASE."
  (let* ((stride (allocator-start-stride allocator))
         (base (allocator-base allocator))
         (limit (allocator-limit allocator))
         (bits (allocator-slot-count allocator stride))
         (needed (ash (ash (+ bits 63) -6) 3))
         (bytes (or table-bytes needed)))
    (unless (>= bytes needed)
      (error "Raw mark table smaller than required bytes"))
    (check-va-plane-geometry space table-base bytes base limit stride)
    (let ((marks (make-instance 'raw-bit-marks
                                :space space :table-base table-base :table-bytes bytes
                                :region-base base :region-limit limit
                                :granularity stride
                                :granularity-shift (power-of-two-shift stride)
                                :granularity-mask (1- stride)
                                :bit-count bits)))
      (clear-marks marks)
      marks)))

(defmethod marked-p ((storage raw-bit-marks) address)
  (bit-plane-get storage address))
(defmethod first-mark-p ((storage raw-bit-marks) address)
  (bit-plane-set storage address))
(defmethod clear-marks ((storage raw-bit-marks))
  (bit-plane-clear-all storage))
(defmethod clear-marks-range ((storage raw-bit-marks) min-address max-address)
  (bit-plane-clear-range storage min-address max-address))
(defmethod clear-object-mark ((storage raw-bit-marks) address)
  (bit-plane-clear storage address))
(defmethod marks-cover-p ((storage raw-bit-marks) (allocator allocator))
  (let ((stride (allocator-start-stride allocator)))
    (and (= (metadata-region-base storage) (allocator-base allocator))
         (= (metadata-region-limit storage) (allocator-limit allocator))
         (= (metadata-granularity storage) stride)
         (= (metadata-bit-count storage) (allocator-slot-count allocator stride)))))
(defmethod moving-marks-cover-p ((storage raw-bit-marks) (allocator immix-allocator))
  (marks-cover-p storage allocator))
(defmethod birth-marks-cover-p ((storage raw-bit-marks) (allocator pool-allocator))
  (marks-cover-p storage allocator))
(defmethod next-marked-object ((storage raw-bit-marks) (allocator allocator) cursor)
  (let* ((base (allocator-base allocator))
         (shift (slot-value storage 'granularity-shift))
         (mask (slot-value storage 'granularity-mask))
         (stride (metadata-granularity storage))
         (diff (if (<= cursor base) 0 (- cursor base)))
         (start-bit (ash (+ diff mask) (- shift)))
         (idx (bit-plane-next-set storage start-bit)))
    (if idx
        (let ((address (+ base (ash idx shift))))
          (values (reference-at (allocator-model allocator) address)
                  address (+ address stride) t))
        (values nil 0 (allocator-limit allocator) nil))))

;;; Physical storage mixin 2: byte plane in raw MEMORY-SPACE (fast branchless card table).
(defclass va-byte-plane-storage ()
  ((space :type memory-space :initarg :space :reader metadata-space)
   (table-base :type (unsigned-byte 64) :initarg :table-base :reader metadata-table-base)
   (table-bytes :type (unsigned-byte 64) :initarg :table-bytes :reader metadata-table-bytes)
   (region-base :type (unsigned-byte 64) :initarg :region-base :reader metadata-region-base)
   (region-limit :type (integer 1 #x10000000000000000) :initarg :region-limit :reader metadata-region-limit)
   (granularity :type (and fixnum (integer 1 *)) :initarg :granularity :reader metadata-granularity)
   (granularity-shift :type (and fixnum (integer 0 *)) :initarg :granularity-shift :reader metadata-granularity-shift)
   (entry-count :type (unsigned-byte 64) :initarg :entry-count :reader metadata-entry-count)))

;;; Tier-1 inline card/line barrier backed by raw VA byte plane:
;;; Fast path is one unconditional byte store:
;;;   (setf (mem-u8 space (+ table-base (ash (- addr base) (- shift)))) 1)
(defclass va-card-barrier (dirty-object-barrier va-byte-plane-storage) ())

(defun va-card-barrier-required-bytes (allocator card-size)
  (let ((entries (allocator-slot-count allocator card-size)))
    (ash (ash (+ entries 7) -3) 3)))

(defun make-va-card-barrier (space table-base allocator &key (card-size 256) table-bytes)
  (let* ((base (allocator-base allocator))
         (limit (allocator-limit allocator))
         (stride (allocator-start-stride allocator))
         (entries (allocator-slot-count allocator card-size))
         (needed (va-card-barrier-required-bytes allocator card-size))
         (bytes (or table-bytes needed)))
    (unless (and (power-of-two-p card-size)
                 (>= card-size stride)
                 (>= bytes needed))
      (error "Invalid VA card barrier geometry"))
    (check-va-plane-geometry space table-base bytes base limit card-size)
    (make-instance 'va-card-barrier
                   :allocator allocator :space space
                   :table-base table-base :table-bytes bytes
                   :region-base base :region-limit limit
                   :granularity card-size :granularity-shift (power-of-two-shift card-size)
                   :entry-count entries)))

(defmethod barrier-covers-p ((barrier va-card-barrier) (allocator allocator))
  (and (eq (barrier-allocator barrier) allocator)
       (>= (metadata-granularity barrier) (allocator-start-stride allocator))
       (= (metadata-region-base barrier) (allocator-base allocator))
       (= (metadata-region-limit barrier) (allocator-limit allocator))
       (= (metadata-entry-count barrier)
          (allocator-slot-count allocator (metadata-granularity barrier)))))

(defmethod initialize-write-barrier ((barrier va-card-barrier))
  (let ((space (metadata-space barrier))
        (tbase (metadata-table-base barrier))
        (entries (metadata-entry-count barrier)))
    (dotimes (i entries)
      (setf (mem-u8 space (+ tbase i)) 1))))

(defmethod remember-store ((barrier va-card-barrier) address)
  (let ((base (metadata-region-base barrier)))
    (when (and (<= base address) (< address (metadata-region-limit barrier)))
      (let ((idx (ash (- address base) (- (slot-value barrier 'granularity-shift))))
            (space (metadata-space barrier)))
        (if (typep space 'atomic-memory)
            (mem-atomic-or-u8 space (+ (metadata-table-base barrier) idx) 1 :relaxed)
            (setf (mem-u8 space (+ (metadata-table-base barrier) idx)) 1))))))

(defmethod clear-dirty-objects ((barrier va-card-barrier))
  (let ((space (metadata-space barrier))
        (base (metadata-table-base barrier))
        (bytes (metadata-table-bytes barrier)))
    (if (and (typep space 'paged-memory-capability)
             (zerop (logand base (1- (page-size space))))
             (zerop (logand bytes (1- (page-size space)))))
        (zero-pages space base bytes)
        (mem-zero space base bytes))))

(defmethod map-dirty-objects ((barrier va-card-barrier) visitor)
  "Scan current allocations overlapping dirty cards without re-scanning shared objects."
  (let* ((allocator (barrier-allocator barrier))
         (space (metadata-space barrier))
         (tbase (metadata-table-base barrier))
         (base (metadata-region-base barrier))
         (card-size (metadata-granularity barrier))
         (card-shift (slot-value barrier 'granularity-shift))
         (entries (metadata-entry-count barrier))
         (scanned-through base))
    (dotimes (card entries)
      (when (not (zerop (mem-u8 space (+ tbase card))))
        (let ((card-start (+ base (ash card card-shift))))
          (setf scanned-through
                (map-allocator-range allocator card-start (+ card-start card-size)
                                     visitor scanned-through)))))))

;;; Physical storage mixin 3 + Tier-0 barrier: hardware PTE dirty bits (0 extra RAM!).
(defclass pte-dirty-barrier (dirty-object-barrier)
  ((space :type pte-access-bits-capability :initarg :space :reader metadata-space)
   (initial-dirty :type boolean :initform nil)))

(defun make-pte-dirty-barrier (space allocator)
  (require-capability space 'pte-access-bits-capability)
  (require-capability space 'paged-memory-capability)
  (let ((psize (page-size space)))
    (unless (and (>= psize (allocator-start-stride allocator))
                 (zerop (logand (allocator-base allocator) (1- psize)))
                 (zerop (logand (- (allocator-limit allocator) (allocator-base allocator)) (1- psize))))
      (error "PTE dirty barrier requires page-aligned allocator extent")))
  (make-instance 'pte-dirty-barrier :allocator allocator :space space))

(defmethod barrier-covers-p ((barrier pte-dirty-barrier) (allocator allocator))
  (eq (barrier-allocator barrier) allocator))
(defmethod initialize-write-barrier ((barrier pte-dirty-barrier))
  (setf (slot-value barrier 'initial-dirty) t))
(defmethod remember-store ((barrier pte-dirty-barrier) address)
  ;; Tier-0 hardware barrier: memory writes already set the PTE dirty bit.
  (declare (ignore barrier address))
  nil)
(defmethod clear-dirty-objects ((barrier pte-dirty-barrier))
  (let ((allocator (barrier-allocator barrier)))
    (setf (slot-value barrier 'initial-dirty) nil)
    (clear-range-dirty
     (metadata-space barrier)
     (allocator-base allocator)
     (- (allocator-limit allocator) (allocator-base allocator)))))
(defmethod map-dirty-objects ((barrier pte-dirty-barrier) visitor)
  (let* ((allocator (barrier-allocator barrier))
         (space (metadata-space barrier))
         (base (allocator-base allocator))
         (limit (allocator-limit allocator))
         (psize (page-size space))
         (all-dirty (slot-value barrier 'initial-dirty))
         (scanned-through base))
    (loop for page-start from base below limit by psize do
      (when (or all-dirty (page-dirty-p space page-start))
        (setf scanned-through
              (map-allocator-range allocator page-start (+ page-start psize)
                                   visitor scanned-through))))))

;;; Reflective Stratum protocol bridge for raw-metadata storage classes.
(defmethod stratum-charge ((storage va-bit-plane-storage))
  (metadata-table-bytes storage))
(defmethod stratum-charge ((storage va-byte-plane-storage))
  (metadata-table-bytes storage))
(defmethod stratum-charge ((barrier pte-dirty-barrier)) 0)

(defmethod stratum-backing-descriptor ((storage va-bit-plane-storage))
  (list :kind :spatial
        :indexer (list :kind :shift
                       :base (metadata-region-base storage)
                       :limit (metadata-region-limit storage)
                       :granule-size (metadata-granularity storage)
                       :shift (metadata-granularity-shift storage))
        :storage (list :kind :va-bit-plane
                       :space (metadata-space storage)
                       :table-base (metadata-table-base storage)
                       :table-bytes (metadata-table-bytes storage)
                       :cells (metadata-bit-count storage)
                       :shared-p (typep (metadata-space storage) 'atomic-memory))))

(defmethod stratum-backing-descriptor ((storage va-byte-plane-storage))
  (list :kind :spatial
        :indexer (list :kind :shift
                       :base (metadata-region-base storage)
                       :limit (metadata-region-limit storage)
                       :granule-size (metadata-granularity storage)
                       :shift (metadata-granularity-shift storage))
        :storage (list :kind :va-byte-plane
                       :space (metadata-space storage)
                       :table-base (metadata-table-base storage)
                       :table-bytes (metadata-table-bytes storage)
                       :cells (metadata-entry-count storage)
                       :shared-p (typep (metadata-space storage) 'atomic-memory))))

(defmethod stratum-backing-descriptor ((barrier pte-dirty-barrier))
  (let ((alloc (barrier-allocator barrier))
        (space (metadata-space barrier)))
    (list :kind :spatial
          :indexer (list :kind :shift
                         :base (allocator-base alloc)
                         :limit (allocator-limit alloc)
                         :granule-size (page-size space)
                         :shift (page-shift space))
          :storage (list :kind :hardware-pte-dirty
                         :space space
                         :base (allocator-base alloc)
                         :limit (allocator-limit alloc)
                         :page-shift (page-shift space)))))
