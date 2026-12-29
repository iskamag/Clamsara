(in-package #:clamsara.concurrency)

;;; Tiered Barrier Specializations, Canonical CAS Wrapper, TLABs & Claiming.

(defmethod barrier-tier ((b immix-block-barrier)) :inline)
(defmethod barrier-tier ((b immix-line-barrier)) :inline)
(defmethod barrier-tier ((b va-card-barrier)) :inline)
(defmethod barrier-tier ((b pte-dirty-barrier)) :hardware)

(defmethod barrier-fast-spec ((b pte-dirty-barrier)) '(:kind :pte-dirty-page))
(defmethod barrier-fast-spec ((b va-card-barrier))
  (list :kind :card-byte-store :space (metadata-space b) :table-base (metadata-table-base b)
        :heap-base (metadata-region-base b) :shift (metadata-granularity-shift b)))

(defgeneric barrier-cas-reference (barrier model location expected new
                                   &key order satb-buffer satb-flush read-barrier))

(defmethod barrier-cas-reference (barrier (model object-model) location expected new
                                  &key (order :acq-rel) satb-buffer satb-flush read-barrier)
  (let ((space (or (model-memory-space model)
                   (error 'clamsara-error :message "Atomic CAS requires a raw MEMORY-SPACE model"))))
    (require-capability space 'atomic-memory))
  (let ((satb-reserved nil) (satb-consumed nil)
        (wb (or barrier (and (typep model 'remembering-model) (model-write-barrier model))))
        (rb (or read-barrier (and (typep model 'remembering-model) (model-read-barrier model)))))
    (when satb-buffer
      (satb-reserve-slot satb-buffer satb-flush)
      (setf satb-reserved t))
    (unwind-protect
         (multiple-value-bind (old won)
             (clamsara::%run-cas wb rb model location expected new order)
           (when (and won satb-reserved (nth-value 1 (reference-address model old)))
             (satb-record-reserved satb-buffer old)
             (setf satb-consumed t))
           (values old won))
      (when (and satb-reserved (not satb-consumed))
        (satb-release-reservation satb-buffer)))))

;;; Mutator Context & TLAB Inline Bump Fast Path + Bounded Refill
(defclass mutator-context ()
  ((tlab-cursor :type (integer 0 #x10000000000000000) :initform 0 :accessor mutator-tlab-cursor)
   (tlab-limit :type (integer 0 #x10000000000000000) :initform 0 :accessor mutator-tlab-limit)
   (tlab-chunk-bytes :type (and fixnum (integer 16 *)) :initarg :chunk-bytes :initform 4096
                     :reader mutator-tlab-chunk-bytes)
   (tlab-allocator :type (or null allocator) :initform nil :accessor mutator-tlab-allocator)
   (barrier-buffer :type (or null satb-buffer) :initarg :barrier-buffer :initform nil
                   :accessor mutator-barrier-buffer)))

(defun make-mutator-context (&key (chunk-bytes 4096) satb-capacity)
  (unless (and (typep chunk-bytes 'fixnum) (>= chunk-bytes 16))
    (error 'clamsara-error :message "TLAB chunk size must be a fixnum >= 16"))
  (make-instance 'mutator-context :chunk-bytes chunk-bytes
                 :barrier-buffer (when satb-capacity (make-satb-buffer satb-capacity))))

(defun align-with-offset (address alignment offset)
  (declare (type (unsigned-byte 64) address) (type fixnum alignment offset))
  (let ((rem (logand (+ address offset) (1- alignment))))
    (if (zerop rem) address (+ address (- alignment rem)))))

(defun align-up-power-of-two (n alignment)
  (declare (type fixnum n alignment))
  (let ((mask (1- alignment))) (logandc2 (+ n mask) mask)))

(defun %tlab-alignment-compatible-p (stride alignment offset)
  (declare (type fixnum stride alignment offset))
  (zerop (logand offset (1- (min stride alignment)))))

(defgeneric allocator-format-tlab-gap (allocator start end)
  (:documentation "Format an unused interior TLAB alignment/tail gap if ALLOCATOR requires contiguous scans."))
(defmethod allocator-format-tlab-gap ((allocator allocator) start end)
  (declare (ignore start end)) (values))
(defmethod allocator-format-tlab-gap ((allocator bump-allocator) start end)
  (when (< start end)
    (format-tlab-filler (allocator-model allocator) start (- end start))))

(defgeneric allocator-format-tlab-tail (allocator cursor limit)
  (:documentation "Format an unrewound retired TLAB tail if ALLOCATOR requires contiguous scans."))
(defmethod allocator-format-tlab-tail ((allocator allocator) cursor limit)
  (declare (ignore cursor limit)) (values))
(defmethod allocator-format-tlab-tail ((allocator bump-allocator) cursor limit)
  (when (< limit (bump-cursor allocator))
    (format-tlab-filler (allocator-model allocator) cursor (- limit cursor))))

(defun mutator-tlab-bump (mutator bytes &optional (alignment 8) (offset 0))
  (unless (and (typep bytes 'fixnum) (plusp bytes)
               (power-of-two-p alignment) (typep offset 'fixnum) (>= offset 0))
    (error 'clamsara-error :message "Invalid TLAB allocation size, alignment, or offset"))
  (let ((alloc (mutator-tlab-allocator mutator)))
    (unless alloc (return-from mutator-tlab-bump (values nil nil)))
    (unless (eq t (allocation-request-valid-p alloc bytes))
      (error 'clamsara-error :message "Allocation request violates TLAB allocator request language"))
    (let* ((cursor (mutator-tlab-cursor mutator)) (limit (mutator-tlab-limit mutator))
           (stride (allocator-start-stride alloc))
           (start (if (and (= alignment 8) (zerop offset)) cursor
                      (align-with-offset cursor alignment offset)))
           (end (+ start bytes)))
      (unless (zerop (logand start (1- stride)))
        (error 'clamsara-error :message "TLAB aligned start violates allocator start-stride alignment"))
      (if (<= end limit)
          (progn
            (when (> start cursor) (allocator-format-tlab-gap alloc cursor start))
            (tlab-publish-object alloc start bytes)
            (setf (mutator-tlab-cursor mutator) end)
            (values start t))
          (values nil nil)))))

(defmethod mutator-route-allocator ((f cheney)) (cheney-source f))
(defmethod mutator-route-allocator ((f mark-sweep)) (sweep-allocator f))
(defmethod mutator-route-allocator ((f genimmix)) (genimmix-nursery f))
(defmethod mutator-route-allocator ((f collector-plan))
  (or (plan-nursery f) (plan-mature f)))
(defmethod distinct-major-collection-p ((f genimmix)) t)
(defmethod distinct-major-collection-p ((f collector-plan))
  (not (null (plan-nursery f))))

(defgeneric retire-tlab (family mutator))
(defmethod retire-tlab ((family collector) (mutator mutator-context))
  (let ((cursor (mutator-tlab-cursor mutator)) (limit (mutator-tlab-limit mutator))
        (alloc (mutator-tlab-allocator mutator)))
    (when (and alloc (< cursor limit))
      (retire-tlab-span alloc cursor limit)
      (allocator-format-tlab-tail alloc cursor limit))
    (setf (mutator-tlab-cursor mutator) 0 (mutator-tlab-limit mutator) 0
          (mutator-tlab-allocator mutator) nil))
  (values))

(defun lease-tlab-chunk (allocator mutator min-bytes)
  (unless (allocator-tlab-supported-p allocator)
    (error 'clamsara-error :message "Allocator does not support contiguous TLAB leasing"))
  (let* ((stride (allocator-start-stride allocator))
         (min-aligned (align-up-power-of-two min-bytes stride))
         (target (align-up-power-of-two (max min-aligned (mutator-tlab-chunk-bytes mutator)) stride)))
    (multiple-value-bind (base limit present) (lease-tlab-span allocator min-aligned target)
      (when present
        (setf (mutator-tlab-cursor mutator) base (mutator-tlab-limit mutator) limit
              (mutator-tlab-allocator mutator) allocator)
        t))))

(defgeneric refill-tlab (family mutator bytes &key alignment offset roots))
(defmethod refill-tlab ((family collector) (mutator mutator-context) bytes
                        &key (alignment 8) (offset 0) roots)
  (unless (and (typep bytes 'fixnum) (plusp bytes)
               (power-of-two-p alignment) (typep offset 'fixnum) (>= offset 0))
    (error 'clamsara-error :message "Invalid TLAB refill size, alignment, or offset"))
  (let ((alloc (mutator-route-allocator family)))
    (unless (allocator-tlab-supported-p alloc)
      (error 'clamsara-error :message "Collector route allocator does not support TLAB leasing"))
    (unless (%tlab-alignment-compatible-p (allocator-start-stride alloc) alignment offset)
      (error 'clamsara-error :message "TLAB alignment/offset is incompatible with allocator start-stride"))
    (unless (eq t (allocation-request-valid-p alloc bytes))
      (error 'heap-exhausted-error :family family :bytes bytes))
    (let ((needed (+ bytes (if (and (= alignment 8) (zerop offset)) 0 alignment))))
      (retire-tlab family mutator)
      (when (lease-tlab-chunk alloc mutator needed) (return-from refill-tlab t))
      (when roots
        (let ((domain (collector-domain family)))
          (acquire-protection domain family)
          (unwind-protect (collect family roots)
            (unless (eq (collector-phase family) :failed) (release-protection domain family))))
        (when (lease-tlab-chunk (mutator-route-allocator family) mutator needed)
          (return-from refill-tlab t))
        (when (and (major-collection-supported-p family) (distinct-major-collection-p family))
          (let ((domain (collector-domain family)))
            (acquire-protection domain family)
            (unwind-protect (collect-major family roots)
              (unless (eq (collector-phase family) :failed) (release-protection domain family))))
          (when (lease-tlab-chunk (mutator-route-allocator family) mutator needed)
            (return-from refill-tlab t))))
      (error 'heap-exhausted-error :family family :bytes bytes))))

(defun allocate-via-tlab (family mutator bytes &key (alignment 8) (offset 0) roots)
  (multiple-value-bind (start ok) (mutator-tlab-bump mutator bytes alignment offset)
    (if ok
        start
        (progn
          (refill-tlab family mutator bytes :alignment alignment :offset offset :roots roots)
          (multiple-value-bind (start2 ok2) (mutator-tlab-bump mutator bytes alignment offset)
            (unless ok2 (error 'heap-exhausted-error :family family :bytes bytes))
            start2)))))

(defgeneric trace-claim-object (marks address))
(defmethod trace-claim-object ((marks mark-storage) address)
  (if (first-mark-p marks address) :first :seen))
(defmethod trace-claim-object ((marks raw-bit-marks) address)
  (if (metadata-shared-p marks)
      (if (bit-plane-atomic-set marks address) :first :seen)
      (if (first-mark-p marks address) :first :seen)))
