(defpackage #:clamsara.raw-metadata
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata)
  (:export
   #:va-bit-plane-storage #:va-byte-plane-storage
   #:metadata-space #:metadata-table-base #:metadata-table-bytes
   #:metadata-region-base #:metadata-region-limit #:metadata-granularity
   #:metadata-granularity-shift #:metadata-bit-count #:metadata-entry-count
   #:metadata-stratum #:metadata-indexer #:metadata-spatial #:metadata-shared-p
   #:bit-plane-get #:bit-plane-set #:bit-plane-atomic-set #:bit-plane-clear
   #:bit-plane-clear-all #:bit-plane-clear-range #:bit-plane-next-set
   #:raw-bit-marks #:make-raw-bit-marks #:raw-bit-marks-required-bytes
   #:va-card-barrier #:make-va-card-barrier #:va-card-barrier-required-bytes
   #:pte-dirty-barrier #:make-pte-dirty-barrier))
(in-package #:clamsara.raw-metadata)

;;; Thin Logical-Role Adapter over CLAMSARA.STRATA (VA Bit, VA Byte & PTE).

(defun %check-va-non-overlapping (table-base table-bytes region-base region-limit)
  (unless (and (typep table-base '(unsigned-byte 64))
               (typep table-bytes '(unsigned-byte 64))
               (plusp table-bytes)
               (or (<= (+ table-base table-bytes) region-base)
                   (<= region-limit table-base)))
    (error "VA metadata plane overlaps covered heap region")))

(defun %stratum-clear-lawful (stratum)
  (when (and (stratum-shared-p stratum) (eq (stratum-phase stratum) :open))
    (seal-stratum stratum))
  (stratum-clear stratum)
  nil)

;;; Shared base for Strata-backed spatial metadata adapters.
(defclass spatial-metadata-adapter ()
  ((space :type memory-space :initarg :space :reader metadata-space)
   (indexer :type shift-indexer :initarg :indexer :reader metadata-indexer)
   (stratum :type stratum :initarg :stratum :reader metadata-stratum)
   (spatial :type spatial-stratum :initarg :spatial :reader metadata-spatial)))

(defclass va-plane-storage (spatial-metadata-adapter)
  ((table-base :type (unsigned-byte 64) :initarg :table-base :reader metadata-table-base)
   (table-bytes :type (unsigned-byte 64) :initarg :table-bytes :reader metadata-table-bytes)
   (shared-p :type boolean :initarg :shared-p :reader metadata-shared-p)))

(defun metadata-region-base (s) (shift-indexer-base (metadata-indexer s)))
(defun metadata-region-limit (s) (shift-indexer-limit (metadata-indexer s)))
(defun metadata-granularity (s) (shift-indexer-granule-size (metadata-indexer s)))
(defun metadata-granularity-shift (s) (shift-indexer-shift (metadata-indexer s)))
(defun metadata-bit-count (s) (indexer-granule-count (metadata-indexer s)))
(defun metadata-entry-count (s) (indexer-granule-count (metadata-indexer s)))

(defmethod stratum-charge ((s spatial-metadata-adapter))
  (stratum-charge (metadata-spatial s)))
(defmethod stratum-backing-descriptor ((s spatial-metadata-adapter))
  (stratum-backing-descriptor (metadata-spatial s)))

;;; 1. Packed VA Bit Plane (VA-BIT-STRATUM / SHARED-VA-BIT-STRATUM + SHIFT-INDEXER)
(defclass va-bit-plane-storage (va-plane-storage) ())
(defclass raw-bit-marks (mark-storage va-bit-plane-storage) ())

(defun bit-plane-index (storage address)
  (declare (type (unsigned-byte 64) address))
  (let ((idx (metadata-indexer storage)))
    (multiple-value-bind (bit ok) (indexer-address->index idx address)
      (unless ok (error "Address lies outside metadata region"))
      (let ((diff (- address (shift-indexer-base idx))))
        (declare (type (unsigned-byte 64) diff))
        (unless (zerop (logand diff (shift-indexer-mask idx)))
          (error "Unaligned address for metadata granularity")))
      (the fixnum bit))))

(defun bit-plane-get (storage address)
  (declare (type (unsigned-byte 64) address))
  (= 1 (stratum-ref (metadata-stratum storage) (bit-plane-index storage address))))

(defun bit-plane-set (storage address)
  (declare (type (unsigned-byte 64) address))
  (let ((s (metadata-stratum storage)) (bit (bit-plane-index storage address)))
    (declare (type fixnum bit))
    (if (metadata-shared-p storage)
        (zerop (stratum-atomic-or s bit 1))
        (when (zerop (stratum-ref s bit)) (setf (stratum-ref s bit) 1) t))))

(defun bit-plane-atomic-set (storage address)
  (declare (type (unsigned-byte 64) address))
  (unless (metadata-shared-p storage)
    (require-capability (metadata-space storage) 'atomic-memory))
  (zerop (stratum-atomic-or (metadata-stratum storage) (bit-plane-index storage address) 1)))

(defun bit-plane-clear (storage address)
  (declare (type (unsigned-byte 64) address))
  (setf (stratum-ref (metadata-stratum storage) (bit-plane-index storage address)) 0)
  nil)

(defun bit-plane-clear-all (storage)
  (%stratum-clear-lawful (metadata-stratum storage)))

(defun bit-plane-clear-range (storage min-address max-address)
  (declare (type (unsigned-byte 64) min-address max-address))
  (unless (<= min-address max-address)
    (error "Invalid mark clear range: MIN-ADDRESS exceeds MAX-ADDRESS"))
  (stratum-clear-range (metadata-stratum storage)
                       (bit-plane-index storage min-address)
                       (1+ (bit-plane-index storage max-address)))
  nil)

(defun bit-plane-next-set (storage start-bit)
  (declare (type fixnum start-bit))
  (let* ((s (metadata-stratum storage))
         (clamped (max 0 start-bit))
         (total (stratum-cell-count s)))
    (declare (type fixnum clamped total))
    (when (>= clamped total) (return-from bit-plane-next-set nil))
    (if (or (not (metadata-shared-p storage))
            (member (stratum-phase s) '(:sealed :in-use)))
        (nth-value 0 (stratum-next-set-cell s clamped))
        (let ((widx (ash clamped -6)) (nwords (stratum-word-count s))
              (first-bit (logand clamped 63)))
          (declare (type fixnum widx nwords) (type (integer 0 63) first-bit))
          (loop for w of-type fixnum from widx below nwords do
            (let* ((word (stratum-word s w))
                   (shift (if (= w widx) first-bit 0))
                   (shifted (if (plusp shift) (ash word (- shift)) word)))
              (declare (type (unsigned-byte 64) word shifted) (type (integer 0 63) shift))
              (when (plusp shifted)
                (let ((idx (+ (ash w 6) shift (u64-lowest-set-bit shifted))))
                  (return (when (< idx total) idx))))))))))

(defun raw-bit-marks-required-bytes (allocator)
  (va-bit-stratum-required-bytes
   (allocator-slot-count allocator (allocator-start-stride allocator))))

(defun make-raw-bit-marks (space table-base allocator &key table-bytes)
  (let* ((stride (allocator-start-stride allocator))
         (base (allocator-base allocator)) (limit (allocator-limit allocator))
         (indexer (make-shift-indexer base limit stride))
         (bits (indexer-granule-count indexer))
         (needed (va-bit-stratum-required-bytes bits))
         (bytes (or table-bytes needed))
         (shared-p (typep space 'atomic-memory)))
    (unless (and (zerop (logand base (1- stride))) (>= bytes needed))
      (error "Invalid raw bit marks geometry"))
    (%check-va-non-overlapping table-base bytes base limit)
    (let* ((stratum (make-va-bit-stratum space table-base bits :table-bytes bytes :shared-p shared-p))
           (marks (make-instance 'raw-bit-marks
                                 :space space :table-base table-base :table-bytes bytes
                                 :indexer indexer :stratum stratum
                                 :spatial (make-spatial-stratum indexer stratum)
                                 :shared-p shared-p)))
      (clear-marks marks)
      marks)))

(defmethod marked-p ((s raw-bit-marks) address) (bit-plane-get s address))
(defmethod first-mark-p ((s raw-bit-marks) address) (bit-plane-set s address))
(defmethod clear-marks ((s raw-bit-marks)) (bit-plane-clear-all s))
(defmethod clear-marks-range ((s raw-bit-marks) lo hi) (bit-plane-clear-range s lo hi))
(defmethod clear-object-mark ((s raw-bit-marks) address) (bit-plane-clear s address))
(defmethod marks-cover-p ((s raw-bit-marks) (a allocator))
  (let ((stride (allocator-start-stride a)))
    (and (= (metadata-region-base s) (allocator-base a))
         (= (metadata-region-limit s) (allocator-limit a))
         (= (metadata-granularity s) stride)
         (= (metadata-bit-count s) (allocator-slot-count a stride)))))
(defmethod moving-marks-cover-p ((s raw-bit-marks) (a immix-allocator)) (marks-cover-p s a))
(defmethod birth-marks-cover-p ((s raw-bit-marks) (a pool-allocator)) (marks-cover-p s a))
(defmethod next-marked-object ((s raw-bit-marks) (a allocator) cursor)
  (let* ((idxr (metadata-indexer s)) (base (shift-indexer-base idxr))
         (stride (shift-indexer-granule-size idxr))
         (diff (if (<= cursor base) 0 (- cursor base)))
         (start-bit (ash (+ diff (shift-indexer-mask idxr)) (- (shift-indexer-shift idxr))))
         (found (bit-plane-next-set s start-bit)))
    (if found
        (let ((addr (indexer-index->address idxr found)))
          (values (reference-at (allocator-model a) addr) addr (+ addr stride) t))
        (values nil 0 (allocator-limit a) nil))))

;;; 2. Packed VA Byte Plane & Tier-1 Card Barrier (VA-BYTE-STRATUM)
(defclass va-byte-plane-storage (va-plane-storage) ())
(defclass va-card-barrier (dirty-object-barrier va-byte-plane-storage) ())

(defun va-card-barrier-required-bytes (allocator card-size)
  (va-byte-stratum-required-bytes (allocator-slot-count allocator card-size)))

(defun make-va-card-barrier (space table-base allocator &key (card-size 256) table-bytes)
  (let* ((base (allocator-base allocator)) (limit (allocator-limit allocator))
         (stride (allocator-start-stride allocator))
         (indexer (make-shift-indexer base limit card-size))
         (entries (indexer-granule-count indexer))
         (needed (va-byte-stratum-required-bytes entries))
         (bytes (or table-bytes needed))
         (shared-p (typep space 'atomic-memory)))
    (unless (and (>= card-size stride) (zerop (logand base (1- card-size))) (>= bytes needed))
      (error "Invalid VA card barrier geometry"))
    (%check-va-non-overlapping table-base bytes base limit)
    (let ((stratum (make-va-byte-stratum space table-base entries :table-bytes bytes :shared-p shared-p)))
      (make-instance 'va-card-barrier
                     :allocator allocator :space space :table-base table-base :table-bytes bytes
                     :indexer indexer :stratum stratum
                     :spatial (make-spatial-stratum indexer stratum) :shared-p shared-p))))

(defmethod barrier-covers-p ((b va-card-barrier) (a allocator))
  (and (eq (barrier-allocator b) a)
       (>= (metadata-granularity b) (allocator-start-stride a))
       (= (metadata-region-base b) (allocator-base a))
       (= (metadata-region-limit b) (allocator-limit a))
       (= (metadata-entry-count b) (allocator-slot-count a (metadata-granularity b)))))

(defmethod initialize-write-barrier ((b va-card-barrier))
  (let ((s (metadata-stratum b)) (n (metadata-entry-count b)) (sh (metadata-shared-p b)))
    (declare (type fixnum n))
    (dotimes (i n) (if sh (stratum-atomic-or s i 1) (setf (stratum-ref s i) 1)))))

(defmethod remember-store ((b va-card-barrier) address)
  (multiple-value-bind (idx ok) (indexer-address->index (metadata-indexer b) address)
    (when ok
      (if (metadata-shared-p b)
          (stratum-atomic-or (metadata-stratum b) idx 1)
          (setf (stratum-ref (metadata-stratum b) idx) 1)))))

(defmethod clear-dirty-objects ((b va-card-barrier))
  (%stratum-clear-lawful (metadata-stratum b)))

(defmethod map-dirty-objects ((b va-card-barrier) visitor)
  (let* ((alloc (barrier-allocator b)) (idxr (metadata-indexer b)) (s (metadata-stratum b))
         (csize (shift-indexer-granule-size idxr)) (n (indexer-granule-count idxr))
         (scanned (shift-indexer-base idxr)))
    (declare (type fixnum csize n))
    (dotimes (card n)
      (unless (zerop (stratum-ref s card))
        (let ((start (indexer-index->address idxr card)))
          (setf scanned (map-allocator-range alloc start (+ start csize) visitor scanned)))))))

;;; 3. Tier-0 Hardware PTE Dirty Barrier (PTE-DIRTY-STRATUM)
(defclass pte-dirty-barrier (dirty-object-barrier spatial-metadata-adapter)
  ((initial-dirty :type boolean :initform nil)))

(defun make-pte-dirty-barrier (space allocator)
  (require-capability space 'pte-access-bits-capability)
  (require-capability space 'paged-memory-capability)
  (let ((base (allocator-base allocator)) (limit (allocator-limit allocator)) (psize (page-size space)))
    (unless (>= psize (allocator-start-stride allocator))
      (error "PTE dirty barrier requires page size >= allocator start stride"))
    (let ((stratum (make-pte-dirty-stratum space base limit))
          (indexer (make-shift-indexer base limit psize)))
      (make-instance 'pte-dirty-barrier
                     :allocator allocator :space space :indexer indexer :stratum stratum
                     :spatial (make-spatial-stratum indexer stratum)))))

(defmethod barrier-covers-p ((b pte-dirty-barrier) (a allocator)) (eq (barrier-allocator b) a))
(defmethod initialize-write-barrier ((b pte-dirty-barrier)) (setf (slot-value b 'initial-dirty) t))
(defmethod remember-store ((b pte-dirty-barrier) address) (declare (ignore b address)) nil)
(defmethod clear-dirty-objects ((b pte-dirty-barrier))
  (setf (slot-value b 'initial-dirty) nil)
  (%stratum-clear-lawful (metadata-stratum b)))
(defmethod map-dirty-objects ((b pte-dirty-barrier) visitor)
  (let* ((alloc (barrier-allocator b)) (idxr (metadata-indexer b)) (s (metadata-stratum b))
         (psize (shift-indexer-granule-size idxr)) (pages (indexer-granule-count idxr))
         (all-dirty (slot-value b 'initial-dirty)) (scanned (shift-indexer-base idxr)))
    (declare (type fixnum psize pages))
    (dotimes (i pages)
      (when (or all-dirty (not (zerop (stratum-ref s i))))
        (let ((start (indexer-index->address idxr i)))
          (setf scanned (map-allocator-range alloc start (+ start psize) visitor scanned)))))))
