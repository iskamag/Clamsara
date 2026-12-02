(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; SATB Buffers, Atomic Barrier CAS, TLABs, Raw u64 Work Packets & Termination
;;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------------------
;;; 1. SATB / Pre-Write Mutator Barrier Buffer (raw 64-bit words, zero consing)
;;; ---------------------------------------------------------------------------
(defclass satb-buffer ()
  ((words :type (simple-array (unsigned-byte 64) (*)) :initarg :words)
   (count :type (and fixnum (integer 0 *)) :initform 0 :reader satb-buffer-count)
   (flushing :type (and fixnum (integer 0 *)) :initform 0)))

(defun make-satb-buffer (&optional (capacity 256))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "SATB buffer capacity must be a positive fixnum"))
  (make-instance 'satb-buffer
                 :words (make-array capacity :element-type '(unsigned-byte 64)
                                    :initial-element 0)))

(defun satb-buffer-capacity (buffer)
  (length (the (simple-array (unsigned-byte 64) (*)) (slot-value buffer 'words))))

(defun satb-buffer-empty-p (buffer)
  (and (zerop (slot-value buffer 'count))
       (zerop (slot-value buffer 'flushing))))

(defun satb-ensure-space (buffer &optional on-full)
  "Guarantee at least one free slot in BUFFER before a mutator commits a CAS/store."
  (let ((words (slot-value buffer 'words))
        (count (slot-value buffer 'count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count))
    (when (= count (length words))
      (unless on-full
        (error 'clamsara-error :message "SATB buffer full with no flush callback"))
      (funcall on-full buffer)
      (when (= (slot-value buffer 'count) (length words))
        (error 'clamsara-error :message "SATB flush callback did not drain buffer")))))

(defun satb-record (buffer word &optional on-full)
  "Record overwritten 64-bit WORD into BUFFER. When full, invokes ON-FULL
(which must drain BUFFER) before storing."
  (declare (type (unsigned-byte 64) word))
  (satb-ensure-space buffer on-full)
  (let ((words (slot-value buffer 'words))
        (count (slot-value buffer 'count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count))
    (setf (aref words count) word
          (slot-value buffer 'count) (1+ count))
    word))

(defun flush-satb-buffer (buffer visitor)
  "Drain all recorded 64-bit words from BUFFER into VISITOR (a function of one u64 word).
Keeps SATB-BUFFER-EMPTY-P false while flushing is in progress and preserves unvisited
entries if VISITOR signals an error."
  (let ((words (slot-value buffer 'words))
        (count (slot-value buffer 'count))
        (done 0))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count done))
    (incf (slot-value buffer 'flushing))
    (unwind-protect
         (progn
           (dotimes (i count)
             (funcall visitor (aref words i))
             (incf done))
           done)
      (let ((current (slot-value buffer 'count)))
        (declare (type fixnum current))
        (when (plusp done)
          (let ((remaining (- current done)))
            (declare (type fixnum remaining))
            (when (plusp remaining)
              (replace words words :start1 0 :end1 remaining :start2 done :end2 current))
            (setf (slot-value buffer 'count) (max 0 remaining)))))
      (decf (slot-value buffer 'flushing)))))

;;; ---------------------------------------------------------------------------
;;; 2. Legacy Tiered Barrier Specializations & Atomic Barrier CAS
;;; ---------------------------------------------------------------------------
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
         (addr (reference-location-address model location)))
    (require-capability space 'atomic-memory)
    ;; Pre-ensure SATB capacity and run pre-store admission/publication BEFORE
    ;; committing the CAS so illegal stores reject untouched and Strong DLG
    ;; publishes NEW before any other actor can observe the CAS!
    (when satb-buffer
      (satb-ensure-space satb-buffer satb-flush))
    (when barrier
      (record-reference-pre-store barrier model location expected new))
    (multiple-value-bind (old won)
        (mem-cas-u64 space addr expected new order)
      (cond
        (won
         (when satb-buffer
           (multiple-value-bind (old-addr ptr) (reference-address model old)
             (declare (ignore old-addr))
             (when ptr (satb-record satb-buffer old satb-flush))))
         (when barrier
           (record-reference-post-store barrier model location old new))
         (values old t))
        (t
         (values (if (typep read-barrier 'healing-read-barrier)
                     (heal-forwarded-word space model addr old)
                     old)
                 nil))))))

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
           (start (if (and (= alignment 8) (zerop offset))
                      cursor
                      (align-with-offset cursor alignment offset)))
           (end (+ start bytes)))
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

(defgeneric mutator-route-allocator (family)
  (:documentation "Primary allocator from which mutator TLABs lease chunks."))
(defmethod mutator-route-allocator ((family cheney)) (cheney-source family))
(defmethod mutator-route-allocator ((family mark-sweep)) (sweep-allocator family))
(defmethod mutator-route-allocator ((family copying-generation)) (generation-eden family))
(defmethod mutator-route-allocator ((family genimmix)) (genimmix-nursery family))

(defgeneric distinct-major-collection-p (family)
  (:documentation "True iff COLLECT-MAJOR-BODY performs a distinct escalation beyond COLLECT-BODY."))
(defmethod distinct-major-collection-p ((family collector)) nil)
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

;;; ---------------------------------------------------------------------------
;;; 4. Raw (unsigned-byte 64) Work-Packet Pool, Atomic Claims & Termination
;;; ---------------------------------------------------------------------------
(defclass work-packet ()
  ((words :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader work-packet-words)
   (count :type fixnum :initform 0 :accessor work-packet-count)))

(defun make-work-packet (&optional (capacity 512))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "Work packet capacity must be positive"))
  (make-instance 'work-packet
                 :words (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)))

(defun work-packet-capacity (packet)
  (length (work-packet-words packet)))

(defun work-packet-push (packet word)
  (declare (type (unsigned-byte 64) word))
  (let ((count (work-packet-count packet))
        (words (work-packet-words packet)))
    (declare (type fixnum count) (type (simple-array (unsigned-byte 64) (*)) words))
    (if (< count (length words))
        (progn (setf (aref words count) word
                     (work-packet-count packet) (1+ count))
               t)
        nil)))

(defun work-packet-pop (packet)
  (let ((count (work-packet-count packet)))
    (declare (type fixnum count))
    (if (plusp count)
        (let ((idx (1- count)))
          (declare (type fixnum idx))
          (setf (work-packet-count packet) idx)
          (values (aref (work-packet-words packet) idx) t))
        (values 0 nil))))

(defclass work-packet-pool (pending-storage)
  ((packet-capacity :type (and fixnum (integer 1 *)) :initarg :packet-capacity)
   (total-packets :type (and fixnum (integer 1 *)) :initarg :total-packets)
   (empty-stack :type simple-vector :initarg :empty-stack)
   (empty-count :type (and fixnum (integer 0 *)) :initarg :empty-count)
   (full-stack :type simple-vector :initarg :full-stack)
   (full-count :type (and fixnum (integer 0 *)) :initform 0 :reader work-packet-pool-full-count)
   (local-packet :type (or null work-packet) :initarg :local-packet)
   (total-capacity :type (and fixnum (integer 1 *)) :initarg :total-capacity)))

(defun make-work-packet-pool (&key (packet-count 16) (packet-capacity 512))
  (unless (and (typep packet-count 'fixnum) (plusp packet-count)
               (typep packet-capacity 'fixnum) (plusp packet-capacity))
    (error 'clamsara-error :message "Work packet pool requires positive packet count and capacity"))
  (let ((empty (make-array packet-count :initial-element nil))
        (full (make-array packet-count :initial-element nil)))
    (dotimes (i packet-count)
      (setf (svref empty i) (make-work-packet packet-capacity)))
    (let ((local (svref empty (1- packet-count))))
      (setf (svref empty (1- packet-count)) nil)
      (make-instance 'work-packet-pool
                     :packet-capacity packet-capacity
                     :total-packets packet-count
                     :empty-stack empty :empty-count (1- packet-count)
                     :full-stack full
                     :local-packet local
                     :total-capacity (* packet-count packet-capacity)))))

(defun claim-empty-packet (pool)
  (let ((n (slot-value pool 'empty-count)))
    (declare (type fixnum n))
    (when (plusp n)
      (let* ((idx (1- n))
             (stack (slot-value pool 'empty-stack))
             (pkt (svref stack idx)))
        (setf (svref stack idx) nil
              (slot-value pool 'empty-count) idx
              (work-packet-count pkt) 0)
        pkt))))

(defun return-empty-packet (pool packet)
  (unless (typep packet 'work-packet)
    (error 'clamsara-error :message "Expected a WORK-PACKET"))
  (let ((n (slot-value pool 'empty-count))
        (stack (slot-value pool 'empty-stack)))
    (declare (type fixnum n) (type simple-vector stack))
    (unless (< n (length stack))
      (error 'clamsara-error :message "Work packet empty stack overflow"))
    (setf (work-packet-count packet) 0
          (svref stack n) packet
          (slot-value pool 'empty-count) (1+ n)))
  (values))

(defun publish-full-packet (pool packet)
  (unless (and (typep packet 'work-packet) (plusp (work-packet-count packet)))
    (error 'clamsara-error :message "Cannot publish an empty or non-packet entry"))
  (let ((n (slot-value pool 'full-count))
        (stack (slot-value pool 'full-stack)))
    (declare (type fixnum n) (type simple-vector stack))
    (unless (< n (length stack))
      (error 'clamsara-error :message "Work packet full stack overflow"))
    (setf (svref stack n) packet
          (slot-value pool 'full-count) (1+ n)))
  (values))

(defun steal-full-packet (pool)
  (let ((n (slot-value pool 'full-count)))
    (declare (type fixnum n))
    (when (plusp n)
      (let* ((idx (1- n))
             (stack (slot-value pool 'full-stack))
             (pkt (svref stack idx)))
        (setf (svref stack idx) nil
              (slot-value pool 'full-count) idx)
        pkt))))

;;; PENDING-STORAGE protocol implementation for WORK-PACKET-POOL (raw u64 words only).
(defmethod pending-capacity ((pool work-packet-pool))
  (slot-value pool 'total-capacity))
(defmethod pending-covers-p ((pool work-packet-pool) (allocator allocator))
  ;; Cold admission proof: raw UB64 packets cover only raw MEMORY-SPACE models.
  (not (null (model-memory-space (allocator-model allocator)))))
(defmethod reset-pending ((pool work-packet-pool))
  (loop for pkt = (steal-full-packet pool) while pkt do (return-empty-packet pool pkt))
  (let ((local (slot-value pool 'local-packet)))
    (if local
        (setf (work-packet-count local) 0)
        (setf (slot-value pool 'local-packet) (claim-empty-packet pool))))
  (values))
(defmethod push-pending ((pool work-packet-pool) reference address)
  (declare (ignore address) (type (unsigned-byte 64) reference))
  (let ((local (slot-value pool 'local-packet)))
    (unless local
      (setf local (claim-empty-packet pool)
            (slot-value pool 'local-packet) local))
    (unless (and local (work-packet-push local reference))
      (when (and local (plusp (work-packet-count local)))
        (publish-full-packet pool local))
      (let ((fresh (claim-empty-packet pool)))
        (unless fresh
          (setf (slot-value pool 'local-packet) nil)
          (error 'clamsara-error :message "Work packet pool capacity exhausted"))
        (setf (slot-value pool 'local-packet) fresh)
        (work-packet-push fresh reference)))))
(defmethod pop-pending ((pool work-packet-pool))
  (let ((local (slot-value pool 'local-packet)))
    (when local
      (multiple-value-bind (word ok) (work-packet-pop local)
        (when ok (return-from pop-pending (values word t))))))
  (loop
    (let ((stolen (steal-full-packet pool)))
      (unless stolen (return (values nil nil)))
      (multiple-value-bind (word ok) (work-packet-pop stolen)
        (if ok
            (let ((old (slot-value pool 'local-packet)))
              (when old (return-empty-packet pool old))
              (setf (slot-value pool 'local-packet) stolen)
              (return (values word t)))
            (return-empty-packet pool stolen))))))

;;; Atomic concurrent claiming & producer-aware termination.
(defgeneric trace-claim-object (marks address)
  (:documentation "Claim first discovery of ADDRESS; returns :FIRST or :SEEN."))
(defmethod trace-claim-object ((marks mark-storage) address)
  (if (first-mark-p marks address) :first :seen))
(defmethod trace-claim-object ((marks raw-bit-marks) address)
  (if (typep (metadata-space marks) 'atomic-memory)
      (if (bit-plane-atomic-set marks address) :first :seen)
      (if (first-mark-p marks address) :first :seen)))

(defclass termination-coordinator ()
  ((pool :type work-packet-pool :initarg :pool :reader termination-pool)
   (active-workers :type (and fixnum (integer 0 *)) :initform 0 :reader termination-active-workers)
   (satb-buffers :type simple-vector :initarg :satb-buffers)
   (satb-count :type (and fixnum (integer 0 *)) :initform 0)))

(defun make-termination-coordinator (pool &key (max-satb-buffers 64))
  (unless (and (typep max-satb-buffers 'fixnum) (plusp max-satb-buffers))
    (error 'clamsara-error :message "Termination coordinator SATB capacity must be positive"))
  (make-instance 'termination-coordinator
                 :pool pool
                 :satb-buffers (make-array max-satb-buffers :initial-element nil)))

(defun termination-satb-buffers (coordinator)
  (let ((bufs (slot-value coordinator 'satb-buffers))
        (n (slot-value coordinator 'satb-count))
        (result nil))
    (dotimes (i n (nreverse result))
      (push (svref bufs i) result))))

(defun register-satb-buffer (coordinator buffer)
  (let ((bufs (slot-value coordinator 'satb-buffers))
        (n (slot-value coordinator 'satb-count)))
    (declare (type simple-vector bufs) (type fixnum n))
    (dotimes (i n)
      (when (eq (svref bufs i) buffer) (return-from register-satb-buffer buffer)))
    (when (= n (length bufs))
      (error 'clamsara-error :message "Termination coordinator SATB registry full"))
    (setf (svref bufs n) buffer
          (slot-value coordinator 'satb-count) (1+ n)))
  buffer)

(defun worker-enter (coordinator)
  (incf (slot-value coordinator 'active-workers)))

(defun worker-leave (coordinator)
  (when (zerop (slot-value coordinator 'active-workers))
    (error 'clamsara-error :message "Active worker count underflow"))
  (decf (slot-value coordinator 'active-workers)))

(defun work-terminated-p (coordinator)
  "Producer-aware termination: true iff no active workers, no queued packets, and all SATB buffers empty."
  (let ((pool (termination-pool coordinator)))
    (and (zerop (termination-active-workers coordinator))
         (zerop (work-packet-pool-full-count pool))
         (let ((local (slot-value pool 'local-packet)))
           (or (null local) (zerop (work-packet-count local))))
         (let ((bufs (slot-value coordinator 'satb-buffers))
               (n (slot-value coordinator 'satb-count)))
           (declare (type simple-vector bufs) (type fixnum n))
           (dotimes (i n t)
             (unless (satb-buffer-empty-p (svref bufs i))
               (return nil)))))))
