(in-package #:clamsara.memory-protocol)

;;; 64-bit-only machine types (48-bit and 57-bit canonical VA safe).
(deftype u8 () '(unsigned-byte 8))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype address () '(unsigned-byte 64))
(deftype memory-order () '(member :relaxed :acquire :release :acq-rel :seq-cst))
(deftype page-protection () '(member :none :ro :rw))

;;; Portable bit-geometry and lock/atomic helpers built strictly over the
;;; 2-primitive seam (CAS-U64-VECTOR, MEMORY-FENCE-PRIMITIVE) so Snowgrave
;;; closes them cleanly into every unit with zero extra external operations.
(declaim (inline power-of-two-p exact-shift-index spin-loop-hint
                 atomic-add-u64 atomic-inc-u64 atomic-dec-u64
                 spin-lock-u64 spin-unlock-u64))

(defun power-of-two-p (n)
  "Return true iff N is a positive integer power of two."
  (and (integerp n) (plusp n) (zerop (logand n (1- n)))))

(defun power-of-two-shift (n)
  "Return bit shift for a positive power-of-two fixnum N, or -1 otherwise."
  (declare (type fixnum n))
  (if (power-of-two-p n) (1- (integer-length n)) -1))

(defun exact-stride-index (address base stride)
  "Return the exact fixnum quotient of (- ADDRESS BASE) by STRIDE without rational /."
  (declare (type (integer 0 #x10000000000000000) address base) (type fixnum stride))
  (when (< address base) (error "Address below base"))
  (let ((raw-diff (- address base)))
    (when (> raw-diff most-positive-fixnum) (error "Address offset exceeds fixnum range"))
    (let ((diff raw-diff))
      (declare (type fixnum diff))
      (multiple-value-bind (index remainder) (truncate diff stride)
        (unless (zerop remainder) (error "Unaligned address"))
        index))))

(defun exact-shift-index (address base shift mask)
  "Fast power-of-two version of EXACT-STRIDE-INDEX using shift and mask."
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 64) address base)
           (type (integer 0 60) shift)
           (type fixnum mask))
  (when (< address base) (error "Address below base"))
  (let ((raw-diff (- address base)))
    (when (> raw-diff most-positive-fixnum) (error "Address offset exceeds fixnum range"))
    (let ((diff raw-diff))
      (declare (type fixnum diff))
      (unless (zerop (logand diff mask)) (error "Unaligned address"))
      (ash diff (- shift)))))

(defun spin-loop-hint ()
  "Emit a CPU pause / backoff hint inside a spin-wait loop."
  (memory-fence-primitive :pause)
  (values))

(defun atomic-add-u64 (word-vec index delta)
  "Atomically add signed or unsigned integer DELTA modulo 2^64 to WORD-VEC[INDEX].
Returns (VALUES new-value previous-value)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (*)) word-vec)
           (type fixnum index)
           (type integer delta))
  (let ((udelta (ldb (byte 64 0) delta)))
    (declare (type (unsigned-byte 64) udelta))
    (loop
      (let* ((old (aref word-vec index))
             (new (ldb (byte 64 0) (+ old udelta))))
        (declare (type (unsigned-byte 64) old new))
        (when (= (cas-u64-vector word-vec index old new) old)
          (return (values new old)))))))

(defun atomic-inc-u64 (word-vec index)
  "Atomically increment WORD-VEC[INDEX] modulo 2^64.
Returns (VALUES new-value previous-value)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (*)) word-vec)
           (type fixnum index))
  (atomic-add-u64 word-vec index 1))

(defun atomic-dec-u64 (word-vec index)
  "Atomically decrement WORD-VEC[INDEX] modulo 2^64.
Returns (VALUES new-value previous-value)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (*)) word-vec)
           (type fixnum index))
  (atomic-add-u64 word-vec index -1))

(defun spin-lock-u64 (word-vec index)
  "Acquire the 64-bit word spinlock at WORD-VEC[INDEX] (0=unlocked, 1=locked).
Mezzano supervisor IRQ-safe contract: callers executing in ring-0 / supervisor
mode MUST hold interrupts disabled before calling SPIN-LOCK-U64 (to prevent
single-CPU IRQ/preemption self-deadlock), MUST NOT allocate or invoke open CLOS
while holding the lock, and MUST maintain a strict acyclic lock order."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (*)) word-vec)
           (type fixnum index))
  (loop
    (when (and (zerop (aref word-vec index))
               (zerop (cas-u64-vector word-vec index 0 1)))
      (memory-fence-primitive :acquire)
      (return))
    (spin-loop-hint))
  (values))

(defun spin-unlock-u64 (word-vec index)
  "Release the 64-bit word spinlock at WORD-VEC[INDEX] with release ordering."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (*)) word-vec)
           (type fixnum index))
  (memory-fence-primitive :release)
  (cas-u64-vector word-vec index 1 0)
  (values))

(defmacro with-spin-lock ((lock-vec &optional (index 0)) &body body)
  "Execute BODY while holding the 64-bit word spinlock at LOCK-VEC[INDEX]."
  (let ((lvar (gensym "LOCK"))
        (ivar (gensym "INDEX")))
    `(let ((,lvar ,lock-vec)
           (,ivar ,index))
       (declare (type (simple-array (unsigned-byte 64) (*)) ,lvar)
                (type fixnum ,ivar))
       (spin-lock-u64 ,lvar ,ivar)
       (unwind-protect (progn ,@body)
         (spin-unlock-u64 ,lvar ,ivar)))))

(defmacro define-atomic-counters ((vector-reader count &key read inc add write) &body specs)
  "Define fenced atomic u64 counter readers/writers over a fixed-length
(SIMPLE-ARRAY (UNSIGNED-BYTE 64) (COUNT)) vector accessed via VECTOR-READER.
Each spec is READER-NAME or (READER-NAME &key CONST INC ADD WRITER BOOLEAN)."
  (let ((vec-type `(simple-array (unsigned-byte 64) (,count)))
        (forms nil))
    (when read
      (push `(defun ,read (object index)
               (declare (type fixnum index))
               (memory-fence-primitive :acquire)
               (aref (the ,vec-type (,vector-reader object)) index))
            forms))
    (when write
      (push `(defun ,write (object index value)
               (declare (type fixnum index) (type (unsigned-byte 64) value))
               (setf (aref (the ,vec-type (,vector-reader object)) index) value)
               (memory-fence-primitive :release)
               value)
            forms))
    (when inc
      (push `(defun ,inc (object index)
               (declare (type fixnum index))
               (atomic-inc-u64 (the ,vec-type (,vector-reader object)) index)
               (values))
            forms))
    (when add
      (push `(defun ,add (object index delta)
               (declare (type fixnum index) (type fixnum delta))
               (when (plusp delta)
                 (atomic-add-u64 (the ,vec-type (,vector-reader object)) index delta))
               (values))
            forms))
    (loop for spec in specs
          for idx from 0
          do (destructuring-bind (name &key const ((:inc inc-name)) ((:add add-name))
                                            writer boolean)
                 (if (consp spec) spec (list spec))
               (when const
                 (push `(defconstant ,const ,idx) forms))
               (push `(defun ,name (object)
                        (memory-fence-primitive :acquire)
                        ,(if boolean
                             `(plusp (aref (the ,vec-type (,vector-reader object)) ,idx))
                             `(aref (the ,vec-type (,vector-reader object)) ,idx)))
                     forms)
               (when writer
                 (push `(defun (setf ,name) (value object)
                          (setf (aref (the ,vec-type (,vector-reader object)) ,idx)
                                ,(if boolean '(if value 1 0) 'value))
                          (memory-fence-primitive :release)
                          value)
                       forms))
               (when inc-name
                 (push `(defun ,inc-name (object)
                          (atomic-inc-u64 (the ,vec-type (,vector-reader object)) ,idx)
                          (values))
                       forms))
               (when add-name
                 (push `(defun ,add-name (object delta)
                          (declare (type fixnum delta))
                          (nth-value 0 (atomic-add-u64 (the ,vec-type (,vector-reader object)) ,idx delta)))
                       forms))))
    `(progn ,@(nreverse forms))))

;;; Structured Common Lisp condition hierarchy.
;;; In Snowgrave-closed Mezzano supervisor units, cold proofs eliminate
;;; impossible contract checks and unrecoverable faults lower to a target trap.
(define-condition memory-error (error)
  ((space :initarg :space :reader memory-error-space)))

(define-condition memory-access-error (memory-error)
  ((address :initarg :address :reader memory-access-address)
   (kind :initarg :kind :reader memory-access-kind))
  (:report "Memory access error"))

(define-condition unmapped-page-fault (memory-access-error) ()
  (:report "Unmapped page fault"))

(define-condition protection-fault (memory-access-error)
  ((mode :initarg :mode :reader protection-fault-mode))
  (:report "Page protection fault"))

(define-condition unaligned-access-error (memory-access-error)
  ((alignment :initarg :alignment :reader unaligned-access-alignment))
  (:report "Unaligned memory access"))

(define-condition memory-capability-error (memory-error)
  ((capability :initarg :capability :reader memory-capability-required))
  (:report "Memory space lacks required capability"))

(define-condition memory-contract-error (memory-error)
  ((message :initarg :message :initform "Memory contract violation" :reader memory-contract-message))
  (:report (lambda (c stream) (write-string (memory-contract-message c) stream))))

(define-condition page-wired-error (memory-error)
  ((address :initarg :address :reader page-wired-address))
  (:report "Wired page cannot be decommitted, remapped, or released"))

;;; Base protocol classes.
(defclass memory-space () ())
(defclass atomic-memory (memory-space) ())

(defgeneric memory-atomic-p (space)
  (:documentation "Return true iff SPACE implements the ATOMIC-MEMORY protocol."))
(defmethod memory-atomic-p (space) (declare (ignore space)) nil)
(defmethod memory-atomic-p ((space atomic-memory)) t)

;;; Orthogonal VM / ring-0 capability mixins.
;;; Hosts, Wonderworld adapters, or simulators mix in the exact capabilities
;;; they provide; consumers prove required capabilities at cold admission.
(defclass paged-memory-capability () ())
(defclass page-protection-capability () ())
(defclass wired-memory-capability () ())
(defclass pte-access-bits-capability () ())
(defclass va-remap-capability () ())
(defclass tlb-shootdown-capability () ())

;;; Cold-time capability admission protocol.
;;; Concrete MOP primary-method verification lives in memory/admission.lisp
;;; (cold-only) so memory/protocol.lisp stays 100% Snowgrave-closable.
(defgeneric validate-component (component host)
  (:method-combination progn)
  (:documentation "Cold admission verifying COMPONENT's required capabilities on HOST."))

(defun require-capability (space capability-class)
  "Cold admission proof that SPACE provides CAPABILITY-CLASS."
  (unless (typep space capability-class)
    (error 'memory-capability-error :space space :capability capability-class))
  space)

;;; Raw 64-bit byte-addressed memory access.
(defgeneric mem-u8 (space address)
  (:documentation "Read one unsigned 8-bit byte at 64-bit virtual ADDRESS."))
(defgeneric (setf mem-u8) (value space address)
  (:documentation "Write one unsigned 8-bit byte at 64-bit virtual ADDRESS."))
(defgeneric mem-u32 (space address)
  (:documentation "Read one little-endian unsigned 32-bit word at 4-byte-aligned ADDRESS."))
(defgeneric (setf mem-u32) (value space address)
  (:documentation "Write one little-endian unsigned 32-bit word at 4-byte-aligned ADDRESS."))
(defgeneric mem-u64 (space address)
  (:documentation "Read one little-endian unsigned 64-bit word at 8-byte-aligned ADDRESS."))
(defgeneric (setf mem-u64) (value space address)
  (:documentation "Write one little-endian unsigned 64-bit word at 8-byte-aligned ADDRESS."))

(defgeneric mem-copy (space destination source bytes)
  (:documentation "Copy BYTES from non-overlapping SOURCE to DESTINATION."))
(defgeneric mem-move (space destination source bytes)
  (:documentation "Copy BYTES from SOURCE to DESTINATION, safe when intervals overlap."))
(defgeneric mem-zero (space address bytes)
  (:documentation "Zero BYTES starting at ADDRESS."))
(defgeneric address-mapped-p (space address)
  (:documentation "Return true iff ADDRESS lies within currently mapped storage of SPACE."))

;;; Ordered 64-bit atomic operations on ATOMIC-MEMORY.
(defgeneric mem-atomic-load-u64 (space address order)
  (:documentation "Atomic 64-bit load at 8-byte-aligned ADDRESS with MEMORY-ORDER."))
(defgeneric mem-atomic-store-u64 (space address value order)
  (:documentation "Atomic 64-bit store of VALUE at 8-byte-aligned ADDRESS with MEMORY-ORDER."))
(defgeneric mem-cas-u64 (space address expected new order)
  (:documentation "Atomic 64-bit compare-and-swap; returns (VALUES old-value won-p)."))
(defgeneric mem-fetch-add-u64 (space address delta order)
  (:documentation "Atomic 64-bit wrapping fetch-add; returns previous 64-bit value."))
(defgeneric mem-atomic-or-u8 (space address mask order)
  (:documentation "Atomic 8-bit bitwise OR; returns previous 8-bit value."))
(defgeneric mem-atomic-or-u64 (space address mask order)
  (:documentation "Atomic 64-bit bitwise OR; returns previous 64-bit value."))
(defgeneric mem-atomic-and-u64 (space address mask order)
  (:documentation "Atomic 64-bit bitwise AND; returns previous 64-bit value."))
(defgeneric mem-fence (space order)
  (:documentation "Memory ordering fence of MEMORY-ORDER."))

;;; Capability 1: Paged virtual memory (commit / decommit / zero-pages).
(defgeneric page-size (space)
  (:documentation "Power-of-two virtual page size in bytes (typically 4096)."))
(defgeneric page-shift (space)
  (:documentation "Bit shift of PAGE-SIZE (e.g. 12 for 4096-byte pages)."))
(defgeneric reserve-va-range (space base bytes)
  (:documentation "Reserve page-aligned virtual address range [BASE, BASE+BYTES) uncommitted."))
(defgeneric release-va-range (space base bytes)
  (:documentation "Release reserved range [BASE, BASE+BYTES). Signals PAGE-WIRED-ERROR if wired."))
(defgeneric commit-pages (space base bytes &key protection)
  (:documentation "Back reserved pages [BASE, BASE+BYTES) with zeroed physical frames."))
(defgeneric decommit-pages (space base bytes)
  (:documentation "Release physical frames for [BASE, BASE+BYTES), keeping VA reserved."))
(defgeneric zero-pages (space base bytes)
  (:documentation "Bulk-zero committed pages in [BASE, BASE+BYTES)."))

;;; Capability 2: Page protection & fault classification hooks.
(defgeneric page-protection-of (space address)
  (:documentation "Return :NONE, :RO, :RW for a mapped page, or NIL if uncommitted/unreserved."))
(defgeneric protect-pages (space base bytes mode)
  (:documentation "Set page protection MODE (:NONE, :RO, :RW) across committed [BASE, BASE+BYTES)."))
(defgeneric classify-page-fault (space address access-kind)
  (:documentation "Extensible hook (e.g. for Wonderworld / Claimore) classifying a fault."))
(defmethod classify-page-fault ((space memory-space) address access-kind)
  (declare (ignore address access-kind))
  :fault)

;;; Capability 3: Wired / non-pageable supervisor memory.
(defgeneric wire-pages (space base bytes)
  (:documentation "Pin committed pages [BASE, BASE+BYTES) resident and non-pageable."))
(defgeneric unwire-pages (space base bytes)
  (:documentation "Release wired residency pin on [BASE, BASE+BYTES)."))
(defgeneric page-wired-p (space address)
  (:documentation "Return true iff the page containing ADDRESS is currently wired."))

;;; Capability 4: Hardware PTE accessed / dirty bits.
(defgeneric page-dirty-p (space address)
  (:documentation "Return true iff the hardware/emulated PTE dirty bit is set for ADDRESS."))
(defgeneric clear-page-dirty (space address)
  (:documentation "Clear the PTE dirty bit for the page containing ADDRESS."))
(defgeneric clear-range-dirty (space base bytes)
  (:documentation "Clear PTE dirty bits across [BASE, BASE+BYTES)."))
(defgeneric page-accessed-p (space address)
  (:documentation "Return true iff the hardware/emulated PTE accessed bit is set for ADDRESS."))
(defgeneric clear-page-accessed (space address)
  (:documentation "Clear the PTE accessed bit for the page containing ADDRESS."))
(defgeneric clear-range-accessed (space base bytes)
  (:documentation "Clear PTE accessed bits across [BASE, BASE+BYTES)."))

;;; Capability 5: VA aliasing & physical frame remapping.
(defgeneric page-frame-id (space address)
  (:documentation "Return the current physical frame identity for ADDRESS, or NIL if uncommitted."))
(defgeneric map-frame-alias (space alias-base source-base bytes &key protection)
  (:documentation "Map reserved ALIAS-BASE to the same physical frames as committed SOURCE-BASE."))
(defgeneric remap-pages (space dest-base source-base bytes)
  (:documentation "Move physical frame mappings from SOURCE-BASE to reserved DEST-BASE without copying."))
(defgeneric unmap-alias (space alias-base bytes)
  (:documentation "Unmap alias pages without releasing frames still mapped elsewhere."))

;;; Capability 6: Cross-core TLB shootdown.
(defgeneric shootdown-tlb (space base bytes &key scope)
  (:documentation "Purge stale TLB entries for [BASE, BASE+BYTES) across SCOPE (coordinated with Threst)."))
(defgeneric tlb-epoch (space)
  (:documentation "Monotonic count of completed TLB shootdowns in SPACE."))

;;; ---------------------------------------------------------------------------
;;; CLOS Strategy Dispatch Over Capabilities (Zero Hot-Path TYPEP / Flags)
;;; Fallbacks specialize on T so capability mixins ALWAYS win regardless of
;;; superclass order in host classes (SIMULATED-MEMORY-SPACE, Wonderworld, Mezzano).
;;; Snowgrave statically folds every call below for the closed SPACE class.
;;; ---------------------------------------------------------------------------
(defgeneric zero-memory-range (space base bytes)
  (:documentation "Zero [BASE, BASE+BYTES) using ZERO-PAGES when paged & aligned, else MEM-ZERO."))
(defmethod zero-memory-range (space base bytes)
  (mem-zero space base bytes))
(defmethod zero-memory-range ((space paged-memory-capability) base bytes)
  (let ((pmask (1- (the fixnum (page-size space)))))
    (if (and (zerop (logand base pmask)) (zerop (logand bytes pmask)))
        (zero-pages space base bytes)
        (mem-zero space base bytes))))

(defgeneric memory-protect-range (space base bytes mode)
  (:documentation "Apply page protection MODE on [BASE, BASE+BYTES) if SPACE supports page protection; returns T if applied."))
(defmethod memory-protect-range (space base bytes mode)
  (declare (ignore space base bytes mode))
  nil)
(defmethod memory-protect-range ((space page-protection-capability) base bytes mode)
  (protect-pages space base bytes mode)
  t)

(defgeneric memory-shootdown-if-capable (space base bytes &key scope)
  (:documentation "Issue TLB shootdown on [BASE, BASE+BYTES) if SPACE supports TLB shootdown; returns T if issued."))
(defmethod memory-shootdown-if-capable (space base bytes &key (scope :all))
  (declare (ignore space base bytes scope))
  nil)
(defmethod memory-shootdown-if-capable ((space tlb-shootdown-capability) base bytes &key (scope :all))
  (shootdown-tlb space base bytes :scope scope)
  t)

(defgeneric memory-decommit-if-mapped (space base bytes)
  (:documentation "Decommit any mapped pages in [BASE, BASE+BYTES) if SPACE is paged."))
(defmethod memory-decommit-if-mapped (space base bytes)
  (declare (ignore space base bytes))
  nil)
(defmethod memory-decommit-if-mapped ((space paged-memory-capability) base bytes)
  (let ((psize (page-size space)))
    (declare (type fixnum psize))
    (loop for addr from base below (+ base bytes) by psize do
      (when (address-mapped-p space addr)
        (decommit-pages space addr psize))))
  t)

(defgeneric memory-remap-or-copy (space dst-base src-base bytes)
  (:documentation "Relocate [SRC-BASE, SRC-BASE+BYTES) to DST-BASE via zero-copy VA remap when
SPACE supports VA-REMAP-CAPABILITY and the range is page-aligned, else MEM-COPY. Returns :REMAPPED or :COPIED."))
(defmethod memory-remap-or-copy (space dst-base src-base bytes)
  (mem-copy space dst-base src-base bytes)
  :copied)
(defmethod memory-remap-or-copy ((space va-remap-capability) dst-base src-base bytes)
  (let ((pmask (1- (the fixnum (page-size space)))))
    (if (and (zerop (logand dst-base pmask))
             (zerop (logand src-base pmask))
             (zerop (logand bytes pmask)))
        (progn
          (memory-decommit-if-mapped space dst-base bytes)
          (remap-pages space dst-base src-base bytes)
          (memory-shootdown-if-capable space src-base bytes :scope :all)
          (memory-shootdown-if-capable space dst-base bytes :scope :all)
          :remapped)
        (progn
          (mem-copy space dst-base src-base bytes)
          :copied))))

(defgeneric memory-page-dirty-p (space address)
  (:documentation "Query hardware PTE dirty bit for ADDRESS if supported, else NIL."))
(defmethod memory-page-dirty-p (space address)
  (declare (ignore space address))
  nil)
(defmethod memory-page-dirty-p ((space pte-access-bits-capability) address)
  (page-dirty-p space address))

(defgeneric memory-clear-page-dirty (space address)
  (:documentation "Clear hardware PTE dirty bit for ADDRESS if supported."))
(defmethod memory-clear-page-dirty (space address)
  (declare (ignore space address))
  nil)
(defmethod memory-clear-page-dirty ((space pte-access-bits-capability) address)
  (clear-page-dirty space address)
  t)
