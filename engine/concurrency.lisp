(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Tiered Barrier Specializations, Atomic Barrier CAS, TLABs & Raw-Bit-Marks
;;; (Pure SATB buffers, work-packet pools & termination live in concurrency-core.)
;;; ---------------------------------------------------------------------------

;;; 1. Legacy Tiered Barrier Specializations & Atomic Barrier CAS
(defmethod barrier-tier ((barrier immix-block-barrier)) :inline)
(defmethod barrier-tier ((barrier immix-line-barrier)) :inline)
(defmethod barrier-tier ((barrier va-card-barrier)) :inline)
(defmethod barrier-tier ((barrier pte-dirty-barrier)) :hardware)

(defmethod barrier-fast-spec ((barrier pte-dirty-barrier)) '(:kind :pte-dirty-page))
(defmethod barrier-fast-spec ((barrier va-card-barrier))
  (list :kind :card-byte-store
        :space (metadata-space barrier)
        :table-base (metadata-table-base barrier)
        :heap-base (metadata-region-base barrier)
        :shift (metadata-granularity-shift barrier)))

(defgeneric barrier-cas-reference (barrier model location expected new
                                   &key order satb-buffer satb-flush read-barrier)
  (:documentation "Atomic CAS on raw 64-bit reference LOCATION honoring barrier semantics.
Returns (VALUES old-word won-p). Pre-store admission/Strong-DLG publication runs before CAS so
illegal stores reject untouched and Strong DLG publishes NEW before visibility; failed CAS
NEVER triggers post-store barriers or SATB logging, and heals forwarded observed values when
READ-BARRIER is supplied."))

(defmethod barrier-cas-reference (barrier (model object-model) location expected new
                                  &key (order :acq-rel) satb-buffer satb-flush read-barrier)
  (require-access (model-domain model) nil)
  (let* ((space (or (model-memory-space model)
                    (error 'clamsara-error :message "Atomic CAS requires a raw MEMORY-SPACE model")))
         (addr (reference-location-address model location))
         (rb (or read-barrier (and (typep model 'remembering-model) (model-read-barrier model)))))
    (require-capability space 'atomic-memory)
    (loop
      (let ((token (when barrier (barrier-pre-admit barrier model location))))
        (when satb-buffer
          (satb-ensure-space satb-buffer satb-flush))
        (when barrier
          (record-reference-pre-store barrier model location expected new))
        (multiple-value-bind (final retry-p)
            (if barrier
                (barrier-transform-store-value barrier model location expected new)
                (values new nil))
          (if retry-p
              (when barrier (barrier-rollback-store barrier model location token))
              (multiple-value-bind (old won)
                  (mem-cas-u64 space addr expected final order)
                (cond
                  (won
                   (when satb-buffer
                     (multiple-value-bind (old-addr ptr) (reference-address model old)
                       (declare (ignore old-addr))
                       (when ptr (satb-record satb-buffer old satb-flush))))
                   (when barrier
                     (record-reference-post-store barrier model location old final))
                   (return (values old t)))
                  (t
                   (when barrier (barrier-rollback-store barrier model location token))
                   (return (values (cond
                                     ((typep rb 'healing-read-barrier)
                                      (heal-forwarded-slot rb model location old))
                                     (rb
                                      (barrier-post-load-heal rb model location old))
                                     (t old))
                                   nil)))))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Mutator Context & TLAB Inline Bump Fast Path + Bounded Refill
;;; ---------------------------------------------------------------------------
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
  (make-instance 'mutator-context
                 :chunk-bytes chunk-bytes
                 :barrier-buffer (when satb-capacity (make-satb-buffer satb-capacity))))

(defun align-with-offset (address alignment offset)
  "Smallest address >= ADDRESS such that (+ start offset) is aligned to ALIGNMENT."
  (declare (type (unsigned-byte 64) address) (type fixnum alignment offset))
  (let* ((mask (1- alignment))
         (rem (logand (+ address offset) mask)))
    (if (zerop rem) address (+ address (- alignment rem)))))

(defun align-up-power-of-two (n alignment)
  (declare (type fixnum n alignment))
  (let ((mask (1- alignment)))
    (logandc2 (+ n mask) mask)))

(defgeneric format-tlab-filler (model address bytes)
  (:documentation "Format unused bump-allocator TLAB gap [ADDRESS, ADDRESS+BYTES) as inert filler
so dense bump inventory walks remain contiguous without inflating ALLOCATED-COUNT."))
(defmethod format-tlab-filler ((model object-model) address bytes)
  (declare (ignore model address bytes))
  (values))

(defun mutator-tlab-bump (mutator bytes &optional (alignment 8) (offset 0))
  "O(1) inline TLAB fast-path bump honoring (start + offset) mod alignment = 0.
Returns (VALUES start T) on fast-path hit, or (VALUES NIL NIL) on TLAB miss."
  (unless (and (typep bytes 'fixnum) (plusp bytes)
               (power-of-two-p alignment)
               (typep offset 'fixnum) (>= offset 0))
    (error 'clamsara-error :message "Invalid TLAB allocation size, alignment, or offset"))
  (let ((alloc (mutator-tlab-allocator mutator)))
    (unless alloc (return-from mutator-tlab-bump (values nil nil)))
    (unless (eq t (allocation-request-valid-p alloc bytes))
      (error 'clamsara-error :message "Allocation request violates TLAB allocator request language"))
    (let* ((cursor (mutator-tlab-cursor mutator))
           (limit (mutator-tlab-limit mutator))
           (stride (allocator-start-stride alloc))
           (start (if (and (= alignment 8) (zerop offset))
                      cursor
                      (align-with-offset cursor alignment offset)))
           (end (+ start bytes)))
      (unless (zerop (logand start (1- stride)))
        (error 'clamsara-error
               :message "TLAB aligned start violates allocator start-stride alignment"))
      (if (<= end limit)
          (progn
            ;; Aligning past CURSOR on a dense bump allocator leaves an unstarted gap;
            ;; format an inert filler without calling TLAB-PUBLISH-OBJECT so fillers
            ;; never inflate ALLOCATED-COUNT or pollute ALLOCATOR-START-P.
            (when (and (> start cursor) (typep alloc 'bump-allocator))
              (format-tlab-filler (allocator-model alloc) cursor (- start cursor)))
            (tlab-publish-object alloc start bytes)
            (setf (mutator-tlab-cursor mutator) end)
            (values start t))
          (values nil nil)))))

(defmethod mutator-route-allocator ((family cheney)) (cheney-source family))
(defmethod mutator-route-allocator ((family mark-sweep)) (sweep-allocator family))
(defmethod mutator-route-allocator ((family copying-generation)) (generation-eden family))
(defmethod mutator-route-allocator ((family genimmix)) (genimmix-nursery family))

(defmethod distinct-major-collection-p ((family full-copying-generation)) t)
(defmethod distinct-major-collection-p ((family sticky-mark-sweep)) t)
(defmethod distinct-major-collection-p ((family genimmix)) t)

(defgeneric retire-tlab (family mutator)
  (:documentation "Close active TLAB before safepoint/collection so no unformatted tail remains."))
(defmethod retire-tlab ((family collector) (mutator mutator-context))
  (let ((cursor (mutator-tlab-cursor mutator))
        (limit (mutator-tlab-limit mutator))
        (alloc (mutator-tlab-allocator mutator)))
    (when (and alloc (< cursor limit))
      (retire-tlab-span alloc cursor limit)
      ;; If a dense bump allocator could not rewind (another TLAB leased beyond LIMIT),
      ;; format an inert filler without publishing it as a live object start.
      (when (and (typep alloc 'bump-allocator) (< limit (bump-cursor alloc)))
        (format-tlab-filler (allocator-model alloc) cursor (- limit cursor))))
    (setf (mutator-tlab-cursor mutator) 0
          (mutator-tlab-limit mutator) 0
          (mutator-tlab-allocator mutator) nil))
  (values))

(defun lease-tlab-chunk (allocator mutator min-bytes)
  "Try to lease a contiguous TLAB span of at least MIN-BYTES from ALLOCATOR."
  (unless (allocator-tlab-supported-p allocator)
    (error 'clamsara-error :message "Allocator does not support contiguous TLAB leasing"))
  (let* ((stride (allocator-start-stride allocator))
         (min-aligned (align-up-power-of-two min-bytes stride))
         (target (align-up-power-of-two (max min-aligned (mutator-tlab-chunk-bytes mutator)) stride)))
    (multiple-value-bind (base limit present)
        (lease-tlab-span allocator min-aligned target)
      (when present
        (setf (mutator-tlab-cursor mutator) base
              (mutator-tlab-limit mutator) limit
              (mutator-tlab-allocator mutator) allocator)
        t))))

(defgeneric refill-tlab (family mutator bytes &key alignment offset roots)
  (:documentation "Single-pass bounded refill ladder: lease -> minor GC -> major GC -> HEAP-EXHAUSTED-ERROR."))
(defmethod refill-tlab ((family collector) (mutator mutator-context) bytes
                        &key (alignment 8) (offset 0) roots)
  (unless (and (typep bytes 'fixnum) (plusp bytes)
               (power-of-two-p alignment)
               (typep offset 'fixnum) (>= offset 0))
    (error 'clamsara-error :message "Invalid TLAB refill size, alignment, or offset"))
  (let ((alloc (mutator-route-allocator family)))
    (unless (allocator-tlab-supported-p alloc)
      (error 'clamsara-error :message "Collector route allocator does not support TLAB leasing"))
    (unless (eq t (allocation-request-valid-p alloc bytes))
      (error 'heap-exhausted-error :family family :bytes bytes))
    (let ((needed (+ bytes (if (and (= alignment 8) (zerop offset)) 0 alignment))))
      (retire-tlab family mutator)
      ;; Step 1: Try direct lease from current route.
      (when (lease-tlab-chunk alloc mutator needed)
        (return-from refill-tlab t))
      ;; Step 2: Run minor/normal collection if roots were provided, then retry once.
      (when roots
        (let ((domain (collector-domain family)))
          (acquire-protection domain family)
          (unwind-protect (collect family roots)
            (unless (eq (collector-phase family) :failed)
              (release-protection domain family))))
        (when (lease-tlab-chunk (mutator-route-allocator family) mutator needed)
          (return-from refill-tlab t))
        ;; Step 3: Escalate to major collection ONLY if distinct from minor, then retry once.
        (when (and (major-collection-supported-p family)
                   (distinct-major-collection-p family))
          (let ((domain (collector-domain family)))
            (acquire-protection domain family)
            (unwind-protect (collect-major family roots)
              (unless (eq (collector-phase family) :failed)
                (release-protection domain family))))
          (when (lease-tlab-chunk (mutator-route-allocator family) mutator needed)
            (return-from refill-tlab t))))
      ;; Step 4: Signal structured Common Lisp OOM condition.
      (error 'heap-exhausted-error :family family :bytes bytes))))

(defun allocate-via-tlab (family mutator bytes &key (alignment 8) (offset 0) roots)
  "Fast-path inline TLAB allocation with automatic bounded refill escalation."
  (multiple-value-bind (start ok) (mutator-tlab-bump mutator bytes alignment offset)
    (if ok
        start
        (progn
          (refill-tlab family mutator bytes :alignment alignment :offset offset :roots roots)
          (multiple-value-bind (start2 ok2) (mutator-tlab-bump mutator bytes alignment offset)
            (unless ok2 (error 'heap-exhausted-error :family family :bytes bytes))
            start2)))))

;;; Atomic concurrent claiming specializations for MARK-STORAGE & RAW-BIT-MARKS.
(defgeneric trace-claim-object (marks address)
  (:documentation "Claim first discovery of ADDRESS; returns :FIRST or :SEEN."))
(defmethod trace-claim-object ((marks mark-storage) address)
  (if (first-mark-p marks address) :first :seen))
(defmethod trace-claim-object ((marks raw-bit-marks) address)
  (if (typep (metadata-space marks) 'atomic-memory)
      (if (bit-plane-atomic-set marks address) :first :seen)
      (if (first-mark-p marks address) :first :seen)))
