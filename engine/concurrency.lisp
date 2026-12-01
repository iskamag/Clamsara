(defpackage #:clamsara.concurrency
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.raw-metadata)
  (:export
   #:clamsara-error #:clamsara-error-message
   #:heap-exhausted-error #:heap-exhausted-family #:heap-exhausted-bytes
   #:protection-contract-error #:protection-error-domain
   #:epoch-quiescence-error #:epoch-error-domain #:epoch-error-target
   #:satb-buffer #:make-satb-buffer #:satb-buffer-count #:satb-buffer-capacity
   #:satb-buffer-empty-p #:satb-record #:flush-satb-buffer
   #:barrier-tier #:barrier-fast-spec #:read-barrier #:barrier-read
   #:healing-read-barrier #:healing-barrier-space
   #:model-memory-space #:barrier-cas-reference
   #:mutator-context #:make-mutator-context #:mutator-tlab-cursor #:mutator-tlab-limit
   #:mutator-tlab-chunk-bytes #:mutator-tlab-allocator #:mutator-barrier-buffer
   #:mutator-tlab-bump #:mutator-route-allocator #:format-tlab-filler
   #:retire-tlab #:refill-tlab #:allocate-via-tlab #:distinct-major-collection-p
   #:epoch-domain #:scoped-protection-domain #:make-scoped-protection-domain
   #:domain-active-stop-count #:domain-active-stops
   #:acquire-scoped-protection #:%acquire-scoped-protection #:%acquire-scoped-protection-4
   #:release-scoped-protection #:require-scoped-protection
   #:entity-stopped-p #:require-entity-access
   #:domain-continue-service-admitted-p #:require-continue-service
   #:current-epoch #:enter-epoch #:leave-epoch #:actor-epoch
   #:epoch-quiescent-p #:advance-and-await-epoch
   #:work-packet #:make-work-packet #:work-packet-words #:work-packet-count
   #:work-packet-capacity #:work-packet-push #:work-packet-pop
   #:work-packet-pool #:make-work-packet-pool #:work-packet-pool-full-count
   #:claim-empty-packet #:return-empty-packet #:publish-full-packet #:steal-full-packet
   #:trace-claim-object
   #:termination-coordinator #:make-termination-coordinator #:termination-pool
   #:termination-active-workers #:termination-satb-buffers
   #:register-satb-buffer #:worker-enter #:worker-leave #:work-terminated-p))
(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Concurrency, TLAB fast paths, tiered barriers, epochs, and work packets.
;;; Pure Common Lisp conditions; zero C/Go error-code tuples; 64-bit native;
;;; zero dynamic allocation on supervisor/hot paths (Mezzano supervisor safe).
;;; ---------------------------------------------------------------------------

;;; Conditions
(define-condition clamsara-error (error)
  ((message :initarg :message :initform "Clamsara contract error" :reader clamsara-error-message))
  (:report (lambda (c stream) (write-string (clamsara-error-message c) stream))))

(define-condition heap-exhausted-error (clamsara-error)
  ((family :initarg :family :reader heap-exhausted-family)
   (bytes :initarg :bytes :reader heap-exhausted-bytes))
  (:report "Heap exhausted"))

(define-condition protection-contract-error (clamsara-error)
  ((domain :initarg :domain :reader protection-error-domain)))

(define-condition epoch-quiescence-error (clamsara-error)
  ((domain :initarg :domain :reader epoch-error-domain)
   (target-epoch :initarg :target-epoch :reader epoch-error-target)))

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
;;; 2. Tiered Barriers (Tier 0 hardware, Tier 1 inline, Tier 2 slow hooks)
;;; ---------------------------------------------------------------------------
(defgeneric barrier-tier (barrier)
  (:documentation "Return :HARDWARE (Tier 0), :INLINE (Tier 1), or :SLOW-HOOK (Tier 2)."))
(defmethod barrier-tier ((barrier write-barrier)) :slow-hook)
(defmethod barrier-tier ((barrier immix-block-barrier)) :inline)
(defmethod barrier-tier ((barrier immix-line-barrier)) :inline)
(defmethod barrier-tier ((barrier va-card-barrier)) :inline)
(defmethod barrier-tier ((barrier pte-dirty-barrier)) :hardware)

(defgeneric barrier-fast-spec (barrier)
  (:documentation "Cold declarative specification for compiler inline fast-path emission."))
(defmethod barrier-fast-spec ((barrier write-barrier)) '(:kind :slow-hook))
(defmethod barrier-fast-spec ((barrier pte-dirty-barrier)) '(:kind :pte-dirty-page))
(defmethod barrier-fast-spec ((barrier va-card-barrier))
  (list :kind :card-byte-store
        :space (metadata-space barrier)
        :table-base (metadata-table-base barrier)
        :heap-base (metadata-region-base barrier)
        :shift (metadata-granularity-shift barrier)))

;;; Separate READ-BARRIER root class (not a WRITE-BARRIER).
(defclass read-barrier ()
  ((allocator :type allocator :initarg :allocator :reader barrier-allocator)))

(defgeneric barrier-read (barrier model location)
  (:documentation "Read-barrier load from LOCATION. Concurrent moving barriers heal forwarding idempotently."))
(defmethod barrier-read (barrier (model object-model) location)
  (declare (ignore barrier))
  (load-reference model location))

;;; Healing read barrier for concurrent moving collectors.
(defclass healing-read-barrier (read-barrier)
  ((space :type atomic-memory :initarg :space :reader healing-barrier-space)))

(defun heal-forwarded-word (space model addr word)
  (multiple-value-bind (target pointer) (reference-address model word)
    (declare (ignore target))
    (if pointer
        (multiple-value-bind (forwarded present) (forwarded-address model word)
          (if present
              (let ((healed (rebuild-reference model word forwarded)))
                ;; Best-effort idempotent self-healing CAS.
                (mem-cas-u64 space addr word healed :acq-rel)
                healed)
              word))
        word)))

(defmethod barrier-read ((barrier healing-read-barrier) (model object-model) location)
  (let* ((space (healing-barrier-space barrier))
         (addr (reference-location-address model location))
         (word (mem-atomic-load-u64 space addr :acquire)))
    (heal-forwarded-word space model addr word)))

(defgeneric model-memory-space (model)
  (:documentation "Return the underlying raw MEMORY-SPACE for a raw-memory OBJECT-MODEL, or NIL."))
(defmethod model-memory-space ((model object-model)) nil)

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
;;; 4. Scoped Protection Domains, Continuing Services & Reader Epochs (DLG-r)
;;;    Preallocated fixed-capacity vectors — zero dynamic consing on hot paths!
;;; ---------------------------------------------------------------------------
(defclass epoch-domain ()
  ((epoch :type (unsigned-byte 64) :initform 0 :reader current-epoch)
   (reader-actors :type simple-vector :initarg :reader-actors)
   (reader-epochs :type (simple-array (unsigned-byte 64) (*)) :initarg :reader-epochs)
   (reader-depths :type (simple-array fixnum (*)) :initarg :reader-depths)
   (reader-count :type (and fixnum (integer 0 *)) :initform 0)))

(defclass scoped-protection-domain (protection-domain epoch-domain)
  ((stop-owners :type simple-vector :initarg :stop-owners)
   (stop-scopes :type simple-vector :initarg :stop-scopes)
   (stop-continues :type simple-vector :initarg :stop-continues)
   (stop-count :type (and fixnum (integer 0 *)) :initform 0 :reader domain-active-stop-count)))

(defun make-scoped-protection-domain (&key (max-stops 16) (max-readers 64))
  (unless (and (typep max-stops 'fixnum) (plusp max-stops)
               (typep max-readers 'fixnum) (plusp max-readers))
    (error 'clamsara-error :message "Scoped domain capacities must be positive fixnums"))
  (admit-protection-domain
   (make-instance 'scoped-protection-domain
                  :stop-owners (make-array max-stops :initial-element nil)
                  :stop-scopes (make-array max-stops :initial-element nil)
                  :stop-continues (make-array max-stops :initial-element nil)
                  :reader-actors (make-array max-readers :initial-element nil)
                  :reader-epochs (make-array max-readers :element-type '(unsigned-byte 64) :initial-element 0)
                  :reader-depths (make-array max-readers :element-type 'fixnum :initial-element 0))))

(defun domain-active-stops (domain)
  "Cold inspection helper returning active (owner scope continue-set) tuples."
  (let ((owners (slot-value domain 'stop-owners))
        (scopes (slot-value domain 'stop-scopes))
        (continues (slot-value domain 'stop-continues))
        (result nil))
    (dotimes (i (length owners) (nreverse result))
      (when (svref owners i)
        (push (list (svref owners i) (svref scopes i) (svref continues i)) result)))))

(defun find-stop-slot (domain owner)
  (let ((owners (slot-value domain 'stop-owners)))
    (declare (type simple-vector owners))
    (dotimes (i (length owners) nil)
      (when (eq (svref owners i) owner)
        (return i)))))

(defun scopes-conflict-p (a b)
  (cond
    ((or (eq a :all) (eq b :all)) t)
    ((and (consp a) (eq (first a) :scope) (consp b) (eq (first b) :scope))
     (eql (second a) (second b)))
    ((and (consp a) (eq (first a) :entities) (consp b) (eq (first b) :entities))
     (let ((va (second a)) (vb (second b)))
       (dotimes (i (length va) nil)
         (let ((id (aref va i)))
           (dotimes (j (length vb))
             (when (eql id (aref vb j))
               (return-from scopes-conflict-p t)))))))
    (t t)))

(defgeneric %acquire-scoped-protection-4 (domain owner scope continue-set))
(defgeneric acquire-scoped-protection (domain owner scope &key continue-set))
(defgeneric release-scoped-protection (domain owner))

(defun %acquire-scoped-protection (domain owner scope)
  (%acquire-scoped-protection-4 domain owner scope nil))

(defmethod %acquire-scoped-protection-4 ((domain scoped-protection-domain) owner scope continue-set)
  (unless owner
    (error 'protection-contract-error :domain domain :message "Protection owner must be non-NIL"))
  (unless (or (eq scope :all)
              (and (consp scope) (eq (first scope) :scope) (consp (rest scope)) (null (cddr scope)))
              (and (consp scope) (eq (first scope) :entities) (consp (rest scope)) (null (cddr scope))
                   (vectorp (second scope))))
    (error 'protection-contract-error :domain domain :message "Invalid stop scope"))
  (let ((owners (slot-value domain 'stop-owners))
        (scopes (slot-value domain 'stop-scopes))
        (continues (slot-value domain 'stop-continues))
        (free-slot nil))
    (declare (type simple-vector owners scopes continues))
    (dotimes (i (length owners))
      (let ((active-owner (svref owners i)))
        (cond
          (active-owner
           (when (or (eq active-owner owner)
                     (scopes-conflict-p (svref scopes i) scope))
             (error 'protection-contract-error :domain domain
                    :message "Stop scope conflicts with active stop")))
          ((null free-slot)
           (setf free-slot i)))))
    (unless free-slot
      (error 'protection-contract-error :domain domain :message "Scoped protection stop table full"))
    (setf (svref owners free-slot) owner
          (svref scopes free-slot) scope
          (svref continues free-slot) continue-set)
    (incf (slot-value domain 'stop-count))
    (when (eq scope :all)
      (setf (domain-owner domain) owner))
    owner))

(defmethod acquire-scoped-protection ((domain scoped-protection-domain) owner scope
                                      &key continue-set)
  (%acquire-scoped-protection-4 domain owner scope continue-set))

(defun require-scoped-protection (domain owner)
  "Verify OWNER currently holds an active full or scoped stop on DOMAIN."
  (unless (and owner (find-stop-slot domain owner))
    (error 'protection-contract-error :domain domain
           :message "Caller does not hold an active protection stop"))
  owner)

;;; Whole-domain REQUIRE-PROTECTION inherits strict DOMAIN-PROTECTION-HELD-P
;;; (requiring an :ALL stop via DOMAIN-OWNER). Scoped operations use REQUIRE-SCOPED-PROTECTION.

(defmethod domain-access-permitted-p ((domain scoped-protection-domain) owner)
  (if (null owner)
      ;; Mutators outside a global :ALL stop may proceed; per-entity stops are
      ;; enforced via REQUIRE-ENTITY-ACCESS so unrelated Iso actors keep running!
      (null (domain-owner domain))
      (not (null (find-stop-slot domain owner)))))

(defun entity-stopped-p (domain entity-id)
  "Return T iff ENTITY-ID is currently paused by an :ALL or (:ENTITIES ...) stop."
  (let ((owners (slot-value domain 'stop-owners))
        (scopes (slot-value domain 'stop-scopes)))
    (declare (type simple-vector owners scopes))
    (dotimes (i (length owners) nil)
      (when (svref owners i)
        (let ((scope (svref scopes i)))
          (cond ((eq scope :all) (return t))
                ((and (consp scope) (eq (first scope) :entities))
                 (let ((ids (second scope)))
                   (dotimes (j (length ids))
                     (when (eql entity-id (aref ids j))
                       (return-from entity-stopped-p t)))))))))))

(defun require-entity-access (domain entity-id)
  "Verify ENTITY-ID is not currently stopped on DOMAIN."
  (when (entity-stopped-p domain entity-id)
    (error 'protection-contract-error :domain domain
           :message "Entity is currently stopped by an active protection scope"))
  entity-id)

(defmethod release-scoped-protection ((domain scoped-protection-domain) owner)
  (let ((slot (find-stop-slot domain owner)))
    (unless slot
      (error 'protection-contract-error :domain domain
             :message "Owner does not hold an active scoped stop"))
    (when (and (typep owner 'collector)
               (not (member (collector-phase owner) '(:idle :complete))))
      (error 'protection-contract-error :domain domain
             :message "Cannot release failed or active collector; use ABANDON-PROTECTION"))
    (let ((scope (svref (slot-value domain 'stop-scopes) slot)))
      (setf (svref (slot-value domain 'stop-owners) slot) nil
            (svref (slot-value domain 'stop-scopes) slot) nil
            (svref (slot-value domain 'stop-continues) slot) nil)
      (decf (slot-value domain 'stop-count))
      (when (eq scope :all)
        (setf (domain-owner domain) nil)))
    :released))

(defmethod acquire-protection ((domain scoped-protection-domain) owner)
  (%acquire-scoped-protection-4 domain owner :all nil))
(defmethod release-protection ((domain scoped-protection-domain) owner)
  (release-scoped-protection domain owner))
(defmethod abandon-protection ((domain scoped-protection-domain) (owner collector))
  (unless (eq (collector-phase owner) :failed)
    (error 'protection-contract-error :domain domain
           :message "Only a :FAILED collector may abandon protection"))
  (let ((slot (find-stop-slot domain owner)))
    (unless slot
      (error 'protection-contract-error :domain domain :message "Collector holds no active stop"))
    (let ((scope (svref (slot-value domain 'stop-scopes) slot)))
      (setf (svref (slot-value domain 'stop-owners) slot) nil
            (svref (slot-value domain 'stop-scopes) slot) nil
            (svref (slot-value domain 'stop-continues) slot) nil)
      (decf (slot-value domain 'stop-count))
      (when (eq scope :all)
        (setf (domain-owner domain) nil)))))

(defun service-in-continue-set-p (service continue-set)
  (cond ((null continue-set) nil)
        ((listp continue-set) (not (null (member service continue-set :test #'eq))))
        ((vectorp continue-set)
         (dotimes (i (length continue-set) nil)
           (when (eq (aref continue-set i) service) (return t))))
        (t nil)))

(defun domain-continue-service-admitted-p (domain service)
  "Return T iff SERVICE is permitted to progress under all currently active stops."
  (let ((owners (slot-value domain 'stop-owners))
        (continues (slot-value domain 'stop-continues)))
    (declare (type simple-vector owners continues))
    (dotimes (i (length owners) t)
      (when (and (svref owners i)
                 (not (service-in-continue-set-p service (svref continues i))))
        (return nil)))))

(defun require-continue-service (domain service)
  (unless (domain-continue-service-admitted-p domain service)
    (error 'protection-contract-error :domain domain
           :message "Service is not in the active stop continue-set"))
  service)

;;; Reader-quiescence / DLG-r epoch protocol (zero consing, supports nested enter/leave).
(defgeneric enter-epoch (domain actor))
(defgeneric leave-epoch (domain actor))
(defgeneric actor-epoch (domain actor))
(defgeneric epoch-quiescent-p (domain target-epoch))
(defgeneric advance-and-await-epoch (domain owner &key space shootdown-base shootdown-bytes))

(defun find-reader-slot (domain actor)
  (let ((actors (slot-value domain 'reader-actors))
        (depths (slot-value domain 'reader-depths)))
    (declare (type simple-vector actors) (type (simple-array fixnum (*)) depths))
    (dotimes (i (length actors) nil)
      (when (and (plusp (aref depths i)) (eq (svref actors i) actor))
        (return i)))))

(defmethod enter-epoch ((domain epoch-domain) actor)
  (unless actor
    (error 'protection-contract-error :domain domain :message "Epoch reader actor must be non-NIL"))
  (let ((actors (slot-value domain 'reader-actors))
        (epochs (slot-value domain 'reader-epochs))
        (depths (slot-value domain 'reader-depths))
        (existing (find-reader-slot domain actor)))
    (declare (type simple-vector actors)
             (type (simple-array (unsigned-byte 64) (*)) epochs)
             (type (simple-array fixnum (*)) depths))
    (if existing
        ;; Nested enter preserves earliest entered epoch so inner leave never causes
        ;; premature quiescence while the outer read-side critical section is active.
        (progn
          (incf (aref depths existing))
          (aref epochs existing))
        (let ((free-slot (dotimes (i (length depths) nil)
                           (when (zerop (aref depths i)) (return i)))))
          (unless free-slot
            (error 'protection-contract-error :domain domain :message "Epoch reader table full"))
          (let ((e (current-epoch domain)))
            (setf (svref actors free-slot) actor
                  (aref epochs free-slot) e
                  (aref depths free-slot) 1)
            (incf (slot-value domain 'reader-count))
            e)))))

(defmethod leave-epoch ((domain epoch-domain) actor)
  (let ((slot (find-reader-slot domain actor)))
    (unless slot
      (error 'protection-contract-error :domain domain :message "Actor is not inside an epoch"))
    (let* ((depths (slot-value domain 'reader-depths))
           (new-depth (1- (aref depths slot))))
      (declare (type (simple-array fixnum (*)) depths) (type fixnum new-depth))
      (setf (aref depths slot) new-depth)
      (when (zerop new-depth)
        (setf (svref (slot-value domain 'reader-actors) slot) nil)
        (decf (slot-value domain 'reader-count)))))
  (values))

(defmethod actor-epoch ((domain epoch-domain) actor)
  (let ((slot (find-reader-slot domain actor)))
    (when slot
      (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value domain 'reader-epochs)) slot))))

(defmethod epoch-quiescent-p ((domain epoch-domain) target-epoch)
  (let ((epochs (slot-value domain 'reader-epochs))
        (depths (slot-value domain 'reader-depths)))
    (declare (type (simple-array (unsigned-byte 64) (*)) epochs)
             (type (simple-array fixnum (*)) depths))
    (dotimes (i (length depths) t)
      (when (and (plusp (aref depths i)) (< (aref epochs i) target-epoch))
        (return nil)))))

(defmethod advance-and-await-epoch ((domain epoch-domain) owner
                                    &key space shootdown-base shootdown-bytes)
  (unless owner
    (error 'protection-contract-error :domain domain
           :message "Epoch advance requires a non-NIL owner"))
  (let ((target (1+ (current-epoch domain))))
    ;; Check quiescence BEFORE committing the epoch advance so a failed await
    ;; never leaves the global epoch permanently incremented.
    (unless (epoch-quiescent-p domain target)
      (error 'epoch-quiescence-error :domain domain :target-epoch target
             :message "Active readers still hold a prior epoch"))
    (when (or shootdown-base shootdown-bytes)
      (unless (and space shootdown-base shootdown-bytes)
        (error 'protection-contract-error :domain domain
               :message "TLB shootdown requires SPACE, SHOOTDOWN-BASE, and SHOOTDOWN-BYTES"))
      (require-capability space 'tlb-shootdown-capability)
      (shootdown-tlb space shootdown-base shootdown-bytes :scope :all))
    (setf (slot-value domain 'epoch) target)))

;;; ---------------------------------------------------------------------------
;;; 5. Raw (unsigned-byte 64) Work-Packet Pool, Atomic Claims & Termination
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
