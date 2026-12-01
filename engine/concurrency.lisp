(defpackage #:clamsara.concurrency
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.raw-metadata)
  (:export
   #:clamsara-error #:clamsara-error-message
   #:heap-exhausted-error #:heap-exhausted-family #:heap-exhausted-bytes
   #:protection-contract-error #:protection-error-domain
   #:epoch-quiescence-error #:epoch-error-domain #:epoch-error-target
   #:satb-buffer #:make-satb-buffer #:satb-buffer-count #:satb-buffer-capacity
   #:satb-buffer-empty-p #:satb-record #:flush-satb-buffer
   #:barrier-tier #:barrier-fast-spec #:barrier-read #:healing-read-barrier
   #:model-memory-space #:barrier-cas-reference
   #:mutator-context #:make-mutator-context #:mutator-tlab-cursor #:mutator-tlab-limit
   #:mutator-tlab-chunk-bytes #:mutator-tlab-allocator #:mutator-barrier-buffer
   #:mutator-tlab-bump #:mutator-route-allocator #:format-tlab-filler
   #:retire-tlab #:refill-tlab #:allocate-via-tlab
   #:epoch-domain #:scoped-protection-domain #:make-scoped-protection-domain
   #:domain-active-stops #:acquire-scoped-protection #:release-scoped-protection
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
;;; Pure Common Lisp conditions; zero C/Go error-code tuples; 64-bit native.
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
   (count :type (and fixnum (integer 0 *)) :initform 0 :reader satb-buffer-count)))

(defun make-satb-buffer (&optional (capacity 256))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "SATB buffer capacity must be a positive fixnum"))
  (make-instance 'satb-buffer
                 :words (make-array capacity :element-type '(unsigned-byte 64)
                                    :initial-element 0)))

(defun satb-buffer-capacity (buffer)
  (length (the (simple-array (unsigned-byte 64) (*)) (slot-value buffer 'words))))

(defun satb-buffer-empty-p (buffer)
  (zerop (slot-value buffer 'count)))

(defun satb-record (buffer word &optional on-full)
  "Record overwritten 64-bit WORD into BUFFER. When full, invokes ON-FULL
(which must drain BUFFER) before storing."
  (declare (type (unsigned-byte 64) word))
  (let ((words (slot-value buffer 'words))
        (count (slot-value buffer 'count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count))
    (when (= count (length words))
      (unless on-full
        (error 'clamsara-error :message "SATB buffer full with no flush callback"))
      (funcall on-full buffer)
      (setf count (slot-value buffer 'count))
      (when (= count (length words))
        (error 'clamsara-error :message "SATB flush callback did not drain buffer")))
    (setf (aref words count) word
          (slot-value buffer 'count) (1+ count))
    word))

(defun flush-satb-buffer (buffer visitor)
  "Drain all recorded 64-bit words from BUFFER into VISITOR (a function of one u64 word)."
  (let ((words (slot-value buffer 'words))
        (count (slot-value buffer 'count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count))
    (setf (slot-value buffer 'count) 0)
    (dotimes (i count count)
      (funcall visitor (aref words i)))))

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

(defgeneric barrier-read (barrier model location)
  (:documentation "Read-barrier load from LOCATION. Concurrent moving barriers heal forwarding idempotently."))
(defmethod barrier-read (barrier (model object-model) location)
  (declare (ignore barrier))
  (load-reference model location))

;;; Healing read barrier mixin for concurrent moving collectors.
(defclass healing-read-barrier (write-barrier)
  ((space :type clamsara.memory-protocol:atomic-memory :initarg :space :reader healing-barrier-space)))

(defmethod barrier-read ((barrier healing-read-barrier) (model object-model) location)
  (let* ((space (healing-barrier-space barrier))
         (addr (reference-location-address model location))
         (word (clamsara.memory-protocol:mem-atomic-load-u64 space addr :acquire)))
    (multiple-value-bind (target pointer) (reference-address model word)
      (declare (ignore target))
      (if pointer
          (multiple-value-bind (forwarded present) (forwarded-address model word)
            (if present
                (let ((healed (rebuild-reference model word forwarded)))
                  ;; Best-effort idempotent self-healing CAS.
                  (clamsara.memory-protocol:mem-cas-u64 space addr word healed :acq-rel)
                  healed)
                word))
          word))))

(defgeneric model-memory-space (model)
  (:documentation "Return the underlying raw MEMORY-SPACE for a raw-memory OBJECT-MODEL, or NIL."))
(defmethod model-memory-space ((model object-model)) nil)

(defgeneric barrier-cas-reference (barrier model location expected new &key order satb-buffer satb-flush)
  (:documentation "Atomic CAS on raw 64-bit reference LOCATION honoring barrier semantics.
Returns (VALUES old-word won-p). Failed CAS NEVER triggers write/SATB barriers."))

(defmethod barrier-cas-reference (barrier (model object-model) location expected new
                                  &key (order :acq-rel) satb-buffer satb-flush)
  (clamsara::require-access (model-domain model) nil)
  (let* ((space (or (model-memory-space model)
                    (error 'clamsara-error :message "Atomic CAS requires a raw MEMORY-SPACE model")))
         (addr (reference-location-address model location)))
    (require-capability space 'atomic-memory)
    (multiple-value-bind (old won)
        (mem-cas-u64 space addr expected new order)
      (when won
        (when satb-buffer
          (multiple-value-bind (old-addr ptr) (reference-address model old)
            (declare (ignore old-addr))
            (when ptr (satb-record satb-buffer old satb-flush))))
        (when barrier
          (remember-store barrier addr)))
      (values old won))))

;;; ---------------------------------------------------------------------------
;;; 3. Mutator Context & TLAB Inline Bump Fast Path + Bounded Refill
;;; ---------------------------------------------------------------------------
(defclass mutator-context ()
  ((tlab-cursor :type (unsigned-byte 64) :initform 0 :accessor mutator-tlab-cursor)
   (tlab-limit :type (unsigned-byte 64) :initform 0 :accessor mutator-tlab-limit)
   (tlab-chunk-bytes :type (and fixnum (integer 16 *)) :initarg :chunk-bytes :initform 4096
                     :reader mutator-tlab-chunk-bytes)
   (tlab-allocator :type (or null allocator) :initform nil :accessor mutator-tlab-allocator)
   (barrier-buffer :type (or null satb-buffer) :initarg :barrier-buffer :initform nil
                   :accessor mutator-barrier-buffer)))

(defun make-mutator-context (&key (chunk-bytes 4096) satb-capacity)
  (make-instance 'mutator-context
                 :chunk-bytes chunk-bytes
                 :barrier-buffer (when satb-capacity (make-satb-buffer satb-capacity))))

(defun align-with-offset (address alignment offset)
  "Smallest address >= ADDRESS such that (+ start offset) is aligned to ALIGNMENT."
  (declare (type (unsigned-byte 64) address) (type fixnum alignment offset))
  (let* ((mask (1- alignment))
         (rem (logand (+ address offset) mask)))
    (if (zerop rem) address (+ address (- alignment rem)))))

(defun mutator-tlab-bump (mutator bytes &optional (alignment 8) (offset 0))
  "O(1) inline TLAB fast-path bump honoring (start + offset) mod alignment = 0.
Returns (VALUES start T) on fast-path hit, or (VALUES NIL NIL) on TLAB miss."
  (declare (type fixnum bytes alignment offset))
  (let* ((cursor (mutator-tlab-cursor mutator))
         (limit (mutator-tlab-limit mutator))
         (start (if (and (= alignment 8) (zerop offset))
                    cursor
                    (align-with-offset cursor alignment offset)))
         (end (+ start bytes)))
    (if (<= end limit)
        (let ((alloc (mutator-tlab-allocator mutator)))
          ;; If alignment skipped bytes before START, format an inert filler so
          ;; dense bump inventory walks remain contiguous.
          (when (and alloc (> start cursor))
            (let ((gap (- start cursor)))
              (format-tlab-filler (allocator-model alloc) cursor gap)
              (when (typep alloc 'bump-allocator)
                (let ((shift (slot-value alloc 'clamsara::quantum-shift)))
                  (when (>= shift 0)
                    (setf (sbit (the simple-bit-vector (slot-value alloc 'clamsara::starts))
                                (clamsara::exact-shift-index cursor (allocator-base alloc)
                                                             shift (slot-value alloc 'clamsara::quantum-mask)))
                          1)))
                (incf (slot-value alloc 'clamsara::count)))))
          (setf (mutator-tlab-cursor mutator) end)
          ;; Publish start bit and object count for allocators maintaining them.
          (when (and alloc (typep alloc 'bump-allocator))
            (let ((shift (slot-value alloc 'clamsara::quantum-shift)))
              (when (>= shift 0)
                (setf (sbit (the simple-bit-vector (slot-value alloc 'clamsara::starts))
                            (clamsara::exact-shift-index start (allocator-base alloc)
                                                         shift (slot-value alloc 'clamsara::quantum-mask)))
                      1)))
            (incf (slot-value alloc 'clamsara::count)))
          (values start t))
        (values nil nil))))

(defgeneric mutator-route-allocator (family)
  (:documentation "Primary allocator from which mutator TLABs lease chunks."))
(defmethod mutator-route-allocator ((family cheney)) (cheney-source family))
(defmethod mutator-route-allocator ((family mark-sweep)) (sweep-allocator family))
(defmethod mutator-route-allocator ((family copying-generation)) (generation-eden family))
(defmethod mutator-route-allocator ((family genimmix)) (genimmix-nursery family))

(defgeneric format-tlab-filler (model address bytes)
  (:documentation "Format unused TLAB tail [ADDRESS, ADDRESS+BYTES) as inert filler when rollback is impossible."))
(defmethod format-tlab-filler ((model object-model) address bytes)
  (declare (ignore model address bytes))
  (values))

(defgeneric retire-tlab (family mutator)
  (:documentation "Close active TLAB before safepoint/collection so no unformatted tail remains."))
(defmethod retire-tlab ((family collector) (mutator mutator-context))
  (let ((cursor (mutator-tlab-cursor mutator))
        (limit (mutator-tlab-limit mutator))
        (alloc (mutator-tlab-allocator mutator)))
    (when (and alloc (< cursor limit))
      (let ((remaining (- limit cursor)))
        (cond
          ;; Exact top-of-bump rollback: zero wasted bytes!
          ((and (typep alloc 'bump-allocator) (= limit (bump-cursor alloc)))
           (setf (slot-value alloc 'clamsara::cursor) cursor))
          (t
           (format-tlab-filler (allocator-model alloc) cursor remaining)
           (when (typep alloc 'bump-allocator)
             (let ((shift (slot-value alloc 'clamsara::quantum-shift)))
               (when (>= shift 0)
                 (setf (sbit (the simple-bit-vector (slot-value alloc 'clamsara::starts))
                             (clamsara::exact-shift-index cursor (allocator-base alloc)
                                                          shift (slot-value alloc 'clamsara::quantum-mask)))
                       1)))
             (incf (slot-value alloc 'clamsara::count)))))))
    (setf (mutator-tlab-cursor mutator) 0
          (mutator-tlab-limit mutator) 0
          (mutator-tlab-allocator mutator) nil))
  (values))

(defun lease-tlab-chunk (allocator mutator min-bytes)
  "Try to lease a TLAB chunk of at least MIN-BYTES from ALLOCATOR."
  (let* ((chunk (max min-bytes (mutator-tlab-chunk-bytes mutator)))
         (max-req (request-maximum (allocator-requests allocator)))
         (req (min chunk max-req)))
    ;; If allocator has less than chunk remaining on a bump allocator, take remaining.
    (when (typep allocator 'bump-allocator)
      (let ((avail (- (allocator-limit allocator) (bump-cursor allocator))))
        (when (and (>= avail min-bytes) (< avail req))
          (setf req avail))))
    (when (< req min-bytes)
      (return-from lease-tlab-chunk nil))
    (multiple-value-bind (start present) (reserve allocator req)
      (when present
        ;; Clear the chunk's provisional start bit and count on bump allocators;
        ;; individual mutator-tlab-bump calls publish each actual object start.
        (when (typep allocator 'bump-allocator)
          (let ((shift (slot-value allocator 'clamsara::quantum-shift)))
            (when (>= shift 0)
              (setf (sbit (the simple-bit-vector (slot-value allocator 'clamsara::starts))
                          (clamsara::exact-shift-index start (allocator-base allocator)
                                                       shift (slot-value allocator 'clamsara::quantum-mask)))
                    0)))
          (decf (slot-value allocator 'clamsara::count)))
        (setf (mutator-tlab-cursor mutator) start
              (mutator-tlab-limit mutator) (+ start req)
              (mutator-tlab-allocator mutator) allocator)
        t))))

(defgeneric refill-tlab (family mutator bytes &key alignment offset roots)
  (:documentation "Single-pass bounded refill ladder: lease -> minor GC -> major GC -> HEAP-EXHAUSTED-ERROR."))
(defmethod refill-tlab ((family collector) (mutator mutator-context) bytes
                        &key (alignment 8) (offset 0) roots)
  (let* ((needed (+ bytes (if (and (= alignment 8) (zerop offset)) 0 alignment)))
         (alloc (mutator-route-allocator family)))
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
      ;; Step 3: Escalate to major collection if supported, then retry once.
      (when (major-collection-supported-p family)
        (let ((domain (collector-domain family)))
          (acquire-protection domain family)
          (unwind-protect (collect-major family roots)
            (unless (eq (collector-phase family) :failed)
              (release-protection domain family))))
        (when (lease-tlab-chunk (mutator-route-allocator family) mutator needed)
          (return-from refill-tlab t))))
    ;; Step 4: Signal structured Common Lisp OOM condition.
    (error 'heap-exhausted-error :family family :bytes bytes)))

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
;;; ---------------------------------------------------------------------------
(defclass active-stop ()
  ((owner :initarg :owner :reader active-stop-owner)
   (scope :initarg :scope :reader active-stop-scope)
   (continue-set :initarg :continue-set :reader active-stop-continue-set)))

(defun make-active-stop (owner scope continue-set)
  (make-instance 'active-stop :owner owner :scope scope :continue-set continue-set))

(defclass epoch-domain ()
  ((epoch :type (unsigned-byte 64) :initform 0 :reader current-epoch)
   ;; Active reader actors: actor -> entered-epoch (or NIL if outside epoch).
   (readers :type hash-table :initform (make-hash-table :test 'eq))))

(defclass scoped-protection-domain (protection-domain epoch-domain)
  ((stops :type list :initform nil :reader domain-active-stops)))

(defun make-scoped-protection-domain ()
  (clamsara::require-stock-cell (make-instance 'scoped-protection-domain) 'clamsara::owner))

(defun scopes-conflict-p (a b)
  (cond
    ((or (eq a :all) (eq b :all)) t)
    ((and (consp a) (eq (first a) :scope) (consp b) (eq (first b) :scope))
     (eql (second a) (second b)))
    ((and (consp a) (eq (first a) :entities) (consp b) (eq (first b) :entities))
     (let ((va (second a)) (vb (second b)))
       (some (lambda (id) (find id vb)) va)))
    (t t)))

(defgeneric acquire-scoped-protection (domain owner scope &key continue-set))
(defgeneric release-scoped-protection (domain owner))

(defmethod acquire-scoped-protection ((domain scoped-protection-domain) owner scope
                                      &key continue-set)
  (unless owner
    (error 'protection-contract-error :domain domain :message "Protection owner must be non-NIL"))
  (unless (or (eq scope :all)
              (and (consp scope) (eq (first scope) :scope) (= (length scope) 2))
              (and (consp scope) (eq (first scope) :entities) (= (length scope) 2)
                   (vectorp (second scope))))
    (error 'protection-contract-error :domain domain :message "Invalid stop scope"))
  (dolist (stop (slot-value domain 'stops))
    (when (or (eq (active-stop-owner stop) owner)
              (scopes-conflict-p (active-stop-scope stop) scope))
      (error 'protection-contract-error :domain domain :message "Stop scope conflicts with active stop")))
  (push (make-active-stop owner scope (copy-list continue-set)) (slot-value domain 'stops))
  (when (eq scope :all)
    (setf (domain-owner domain) owner))
  owner)

(defmethod release-scoped-protection ((domain scoped-protection-domain) owner)
  (let ((stop (find owner (slot-value domain 'stops) :key #'active-stop-owner)))
    (unless stop
      (error 'protection-contract-error :domain domain
             :message "Owner does not hold an active scoped stop"))
    (when (and (typep owner 'collector)
               (not (member (collector-phase owner) '(:idle :complete))))
      (error 'protection-contract-error :domain domain
             :message "Cannot release failed or active collector; use ABANDON-PROTECTION"))
    (setf (slot-value domain 'stops) (remove stop (slot-value domain 'stops) :test #'eq))
    (when (eq (active-stop-scope stop) :all)
      (setf (domain-owner domain) nil))
    :released))

(defmethod acquire-protection ((domain scoped-protection-domain) owner)
  (acquire-scoped-protection domain owner :all))
(defmethod release-protection ((domain scoped-protection-domain) owner)
  (release-scoped-protection domain owner))
(defmethod abandon-protection ((domain scoped-protection-domain) (owner collector))
  (unless (eq (collector-phase owner) :failed)
    (error 'protection-contract-error :domain domain
           :message "Only a :FAILED collector may abandon protection"))
  (let ((stop (find owner (slot-value domain 'stops) :key #'active-stop-owner)))
    (unless stop
      (error 'protection-contract-error :domain domain :message "Collector holds no active stop"))
    (setf (slot-value domain 'stops) (remove stop (slot-value domain 'stops) :test #'eq))
    (when (eq (active-stop-scope stop) :all)
      (setf (domain-owner domain) nil))))

(defun domain-continue-service-admitted-p (domain service)
  "Return T iff SERVICE is permitted to progress under all currently active stops."
  (every (lambda (stop) (member service (active-stop-continue-set stop) :test #'eq))
         (slot-value domain 'stops)))

(defun require-continue-service (domain service)
  (unless (domain-continue-service-admitted-p domain service)
    (error 'protection-contract-error :domain domain
           :message "Service is not in the active stop continue-set"))
  service)

;;; Reader-quiescence / DLG-r epoch protocol.
(defgeneric enter-epoch (domain actor))
(defgeneric leave-epoch (domain actor))
(defgeneric actor-epoch (domain actor))
(defgeneric epoch-quiescent-p (domain target-epoch))
(defgeneric advance-and-await-epoch (domain owner &key space shootdown-base shootdown-bytes))

(defmethod enter-epoch ((domain epoch-domain) actor)
  (let ((e (current-epoch domain)))
    (setf (gethash actor (slot-value domain 'readers)) e)
    e))

(defmethod leave-epoch ((domain epoch-domain) actor)
  (remhash actor (slot-value domain 'readers))
  (values))

(defmethod actor-epoch ((domain epoch-domain) actor)
  (gethash actor (slot-value domain 'readers)))

(defmethod epoch-quiescent-p ((domain epoch-domain) target-epoch)
  (maphash (lambda (actor entered)
             (declare (ignore actor))
             (when (< entered target-epoch)
               (return-from epoch-quiescent-p nil)))
           (slot-value domain 'readers))
  t)

(defmethod advance-and-await-epoch ((domain epoch-domain) owner
                                    &key space shootdown-base shootdown-bytes)
  (declare (ignore owner))
  (let ((target (incf (slot-value domain 'epoch))))
    (unless (epoch-quiescent-p domain target)
      (error 'epoch-quiescence-error :domain domain :target-epoch target
             :message "Active readers still hold a prior epoch"))
    (when (and space shootdown-base shootdown-bytes
               (typep space 'clamsara.memory-protocol:tlb-shootdown-capability))
      (clamsara.memory-protocol:shootdown-tlb space shootdown-base shootdown-bytes :scope :all))
    target))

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
  (setf (work-packet-count packet) 0)
  (let ((n (slot-value pool 'empty-count))
        (stack (slot-value pool 'empty-stack)))
    (declare (type fixnum n) (type simple-vector stack))
    (setf (svref stack n) packet
          (slot-value pool 'empty-count) (1+ n)))
  (values))

(defun publish-full-packet (pool packet)
  (let ((n (slot-value pool 'full-count))
        (stack (slot-value pool 'full-stack)))
    (declare (type fixnum n) (type simple-vector stack))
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

;;; PENDING-STORAGE protocol implementation for WORK-PACKET-POOL (raw u64 words).
(defmethod pending-capacity ((pool work-packet-pool))
  (slot-value pool 'total-capacity))
(defmethod pending-covers-p ((pool work-packet-pool) (allocator allocator)) t)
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
      (when local (publish-full-packet pool local))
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
  (let ((stolen (steal-full-packet pool)))
    (if stolen
        (let ((old (slot-value pool 'local-packet)))
          (when old (return-empty-packet pool old))
          (setf (slot-value pool 'local-packet) stolen)
          (work-packet-pop stolen))
        (values nil nil))))

;;; Atomic concurrent claiming & producer-aware termination.
(defgeneric trace-claim-object (marks address)
  (:documentation "Claim first discovery of ADDRESS; returns :FIRST or :SEEN."))
(defmethod trace-claim-object ((marks mark-storage) address)
  (if (first-mark-p marks address) :first :seen))
(defmethod trace-claim-object ((marks raw-bit-marks) address)
  (if (typep (metadata-space marks) 'clamsara.memory-protocol:atomic-memory)
      (if (bit-plane-atomic-set marks address) :first :seen)
      (if (first-mark-p marks address) :first :seen)))

(defclass termination-coordinator ()
  ((pool :type work-packet-pool :initarg :pool :reader termination-pool)
   (active-workers :type (and fixnum (integer 0 *)) :initform 0 :reader termination-active-workers)
   (satb-buffers :type list :initform nil :reader termination-satb-buffers)))

(defun make-termination-coordinator (pool)
  (make-instance 'termination-coordinator :pool pool))

(defun register-satb-buffer (coordinator buffer)
  (pushnew buffer (slot-value coordinator 'satb-buffers) :test #'eq)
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
         (every #'satb-buffer-empty-p (termination-satb-buffers coordinator)))))
