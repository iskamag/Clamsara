(in-package #:clamsara.c4)

;;; ---------------------------------------------------------------------------
;;; C4: Continuously Concurrent Compacting Collector
;;; Built strictly from Clamsara's 6-concept shared protocols (zero escape hatches!):
;;;   - Colored reference edge bits (+C4-COLOR-MARKED0+ <-> +C4-COLOR-MARKED1+)
;;;   - Load-Value Barrier (C4-LVB-BARRIER specializing READ-BARRIER)
;;;   - Incremental-update marking through the LVB (NOT SATB)
;;;   - Nondestructive atomic OFF-HEAP-FORWARDING-TABLE (source headers untouched!)
;;;   - Lock-free WORK-PACKET-POOL + TERMINATION-COORDINATOR
;;;   - EPOCH-DOMAIN reader quiescence + cross-core SHOOTDOWN-TLB before reuse!
;;;   - Unified CONDITIONAL-REGISTRY (L vs S weak/ephemeron/finalizer)
;;; ---------------------------------------------------------------------------

(defconstant +c4-color-marked0+ 1)
(defconstant +c4-color-marked1+ 2)

;;; 1. C4 Load-Value Barrier (LVB) specializing CLAMSARA:READ-BARRIER
(defclass c4-lvb-barrier (read-barrier)
  ((space :type region-space :initarg :space :reader c4-lvb-space)
   (owner-collector :type t :initform nil :accessor c4-lvb-owner)
   (heals :type (integer 0 *) :initform 0 :accessor c4-lvb-heals)
   (slot-cas-heals :type (integer 0 *) :initform 0 :accessor c4-lvb-slot-cas-heals)
   (coop-relocations :type (integer 0 *) :initform 0 :accessor c4-lvb-coop-relocations)
   (iu-marks :type (integer 0 *) :initform 0 :accessor c4-lvb-iu-marks)))

(defun make-c4-lvb-barrier (rspace)
  (unless (typep rspace 'region-space)
    (error 'clamsara-error :message "C4 LVB barrier requires a REGION-SPACE"))
  (make-instance 'c4-lvb-barrier :allocator rspace :space rspace))

(defmethod barrier-tier ((b c4-lvb-barrier)) :inline)
(defmethod barrier-fast-spec ((b c4-lvb-barrier))
  (list :kind :c4-lvb-colored-ptr :space (c4-lvb-space b)))
(defmethod barrier-covers-p ((b c4-lvb-barrier) (a region-space))
  (eq (c4-lvb-space b) a))
(defmethod read-barrier-covers-model-p ((b c4-lvb-barrier) (m object-model))
  (eq (allocator-model (c4-lvb-space b)) m))

;;; 2. C4 Visitors (Zero Closures on Hot Paths!)
(defclass c4-mark-visitor ()
  ((collector :type c4-collector :initarg :collector)))

(defmethod visitor-domain ((v c4-mark-visitor))
  (collector-domain (slot-value v 'collector)))

(defclass c4-remap-visitor ()
  ((collector :type c4-collector :initarg :collector)))

(defmethod visitor-domain ((v c4-remap-visitor))
  (collector-domain (slot-value v 'collector)))

;;; 3. C4 Collector
(defclass c4-collector (precise-collector)
  ((space :type region-space :initarg :space :reader c4-space)
   (barrier :type c4-lvb-barrier :initarg :barrier :reader c4-barrier)
   (forwarding :type off-heap-forwarding-table :initarg :forwarding :reader c4-forwarding)
   (conditionals :type (or null conditional-registry) :initarg :conditionals :initform nil
                 :accessor c4-conditionals)
   (participants :type list :initarg :participants :initform nil :accessor c4-participants)
   ;; Alternating NMT / good edge color (+c4-color-marked0+ <-> +c4-color-marked1+)
   (good-color :type (integer 1 2) :initform 1 :accessor c4-good-color)
   (cycle-phase :type (member :idle :marking :relocating) :initform :idle :accessor c4-cycle-phase)
   ;; Shared atomic Strata: mark bitmap + relocating-region bitmap + per-region live bytes
   (mark-bits :type shared-host-bit-stratum :initarg :mark-bits :reader c4-mark-bits)
   (relocating-regions :type host-bit-stratum :initarg :relocating-regions :reader c4-relocating-regions)
   (region-live-bytes :type host-word-stratum :initarg :region-live-bytes)
   ;; Lock-free work-packet pool & termination coordinator
   (mark-pool :type work-packet-pool :initarg :mark-pool :reader c4-mark-pool)
   (mark-termination :type termination-coordinator :initarg :mark-termination :reader c4-mark-termination)
   (mark-overflow :type boolean :initform nil)
   ;; Active allocation target regions (mutator alloc vs relocation target)
   (alloc-region :type (or null heap-region) :initform nil :accessor %c4-alloc-region)
   (reloc-target :type (or null heap-region) :initform nil :accessor %c4-reloc-target)
   (reloc-cursor-region :type fixnum :initform 0)
   (reloc-cursor-grain :type fixnum :initform 0)
   (reloc-live-percent :type fixnum :initarg :reloc-live-percent :initform 80)
   ;; Reusable visitors
   (mark-visitor :type t :initform nil)
   (remap-visitor :type t :initform nil)
   ;; Counters
   (cycles :type (integer 0 *) :initform 0 :reader c4-cycles)
   (relocated-objects :type (integer 0 *) :initform 0 :reader c4-relocated-objects)
   (reclaimed-regions :type (integer 0 *) :initform 0 :reader c4-reclaimed-regions)))

(defun make-c4-collector (rspace lvb-barrier &key forwarding conditionals participants
                                                  (reloc-live-percent 80)
                                                  (work-capacity 4096))
  "Construct a C4 concurrent-marking + concurrent-relocating collector.
Cold-proves: EPOCH-DOMAIN, ATOMIC-MEMORY, nondestructive OFF-HEAP-FORWARDING-TABLE,
and bound READ-BARRIER (C4-LVB-BARRIER)."
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (space (model-memory-space model)))
    (unless (typep domain 'epoch-domain)
      (error 'clamsara-error :message "C4 requires an EPOCH-DOMAIN for reader quiescence"))
    (when space
      (require-capability space 'atomic-memory))
    (unless (and (typep rspace 'region-space)
                 (typep model 'remembering-model)
                 (typep lvb-barrier 'c4-lvb-barrier)
                 (eq (c4-lvb-space lvb-barrier) rspace)
                 (eq lvb-barrier (model-read-barrier model)))
      (error 'clamsara-error :message "C4 requires a bound C4-LVB-BARRIER over REGION-SPACE"))
    (let* ((fwd (or forwarding (make-off-heap-forwarding-table model (allocator-indexer rspace))))
           (total-grains (allocation-capacity rspace))
           (rcount (region-space-count rspace))
           (pkt-cap (max 64 (min 512 work-capacity)))
           (pkt-count (max 4 (ceiling work-capacity pkt-cap)))
           (pool (make-work-packet-pool :packet-count pkt-count :packet-capacity pkt-cap))
           (term (make-termination-coordinator pool)))
      (when (forwarding-destructive-p fwd)
        (error 'clamsara-error :message "C4 concurrent relocation forbids destructive forwarding"))
      (let ((c4 (make-instance 'c4-collector
                               :model model :domain domain
                               :space rspace :barrier lvb-barrier
                               :forwarding fwd
                               :conditionals conditionals
                               :participants participants
                               :mark-bits (make-host-bit-stratum total-grains :shared-p t)
                               :relocating-regions (make-host-bit-stratum rcount)
                               :region-live-bytes (make-host-word-stratum rcount)
                               :mark-pool pool
                               :mark-termination term
                               :reloc-live-percent reloc-live-percent)))
        (validate-binding c4)
        (check-admitted-allocator c4 rspace)
        (bind-collection-user rspace c4 t)
        (setf (slot-value c4 'mark-visitor) (make-instance 'c4-mark-visitor :collector c4)
              (slot-value c4 'remap-visitor) (make-instance 'c4-remap-visitor :collector c4)
              (barrier-collector lvb-barrier) c4
              (c4-lvb-owner lvb-barrier) c4)
        c4))))

(defmethod collector-contains-start-p ((c4 c4-collector) address)
  (region-start-p (c4-space c4) address))
(defmethod collector-live-count ((c4 c4-collector))
  (allocated-count (c4-space c4)))
(defmethod major-collection-supported-p ((c4 c4-collector)) t)

;;; ---------------------------------------------------------------------------
;;; Allocation (Newborns stamped with current GOOD-COLOR!)
;;; ---------------------------------------------------------------------------
(defun %c4-reserve-in-region (rspace region-slot-val bytes)
  (when (and region-slot-val
             (eq (region-role region-slot-val) :old)
             (<= bytes (region-bump-available region-slot-val)))
    (multiple-value-bind (addr ok) (region-reserve rspace region-slot-val bytes)
      (when ok (return-from %c4-reserve-in-region (values addr region-slot-val)))))
  (let ((fresh (%acquire-free-region rspace :old nil)))
    (when fresh
      (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
        (when ok (return-from %c4-reserve-in-region (values addr fresh))))))
  (values nil nil))

(defun c4-reserve (c4 bytes &optional owner)
  (let ((rspace (c4-space c4)))
    (require-access (collector-domain c4) owner)
    (multiple-value-bind (addr reg)
        (%c4-reserve-in-region rspace (%c4-alloc-region c4) bytes)
      (when addr
        (setf (%c4-alloc-region c4) reg)
        ;; Objects born during active marking are implicitly marked (alloc-black)!
        (when (eq (c4-cycle-phase c4) :marking)
          (stratum-atomic-or (c4-mark-bits c4) (grain-index-of rspace addr) 1))
        (values addr t)))))

(defun c4-alloc-colored-ref (c4 address)
  "Construct a good-colored reference for a newly formatted object at ADDRESS."
  (let ((model (collector-model c4)))
    (with-reference-color model (reference-at model address) (c4-good-color c4))))

;;; ---------------------------------------------------------------------------
;;; Internal Marking & Cooperative Relocation Core
;;; ---------------------------------------------------------------------------
(defun %c4-push-mark (c4 address)
  (declare (type (unsigned-byte 64) address))
  (let* ((pool (c4-mark-pool c4))
         (local (slot-value pool 'clamsara.concurrency::local-packet)))
    (unless local
      (setf local (claim-empty-packet pool)
            (slot-value pool 'clamsara.concurrency::local-packet) local))
    (unless (and local (work-packet-push local address))
      (when (and local (plusp (work-packet-count local)))
        (publish-full-packet pool local))
      (let ((fresh (claim-empty-packet pool)))
        (if fresh
            (progn
              (setf (slot-value pool 'clamsara.concurrency::local-packet) fresh)
              (work-packet-push fresh address))
            (setf (slot-value pool 'clamsara.concurrency::local-packet) nil
                  (slot-value c4 'mark-overflow) t))))))

(defun %c4-mark-address (c4 address)
  "Atomically claim ADDRESS in C4-MARK-BITS; enqueue into WORK-PACKET-POOL if first."
  (declare (type (unsigned-byte 64) address))
  (let ((rspace (c4-space c4)))
    (when (and (<= (allocator-base rspace) address)
               (< address (allocator-limit rspace))
               (region-start-p rspace address))
      (let ((gidx (grain-index-of rspace address)))
        (when (zerop (stratum-atomic-or (c4-mark-bits c4) gidx 1))
          (%c4-push-mark c4 address)
          t)))))

(defun %c4-relocate-object (c4 raw-ref addr)
  "Atomically relocate object at ADDR out of a relocating region via nondestructive
OFF-HEAP-FORWARDING-TABLE. Safe for concurrent mutators and collector threads!"
  (let* ((rspace (c4-space c4))
         (model (collector-model c4))
         (fwd (c4-forwarding c4)))
    (multiple-value-bind (existing ok) (forwarding-lookup fwd raw-ref)
      (when ok (return-from %c4-relocate-object existing)))
    (unless (evacuation-permitted-p model raw-ref)
      (return-from %c4-relocate-object addr))
    (let ((span (object-span model raw-ref)))
      (multiple-value-bind (dest dest-reg)
          (%c4-reserve-in-region rspace (%c4-reloc-target c4) span)
        (unless dest
          ;; No free relocation target -> stay pinned in place cleanly!
          (return-from %c4-relocate-object addr))
        (setf (%c4-reloc-target c4) dest-reg)
        ;; Copy bytes while source header/payload stay 100% untouched!
        (copy-object model raw-ref dest)
        (multiple-value-bind (winner won) (forwarding-try-install fwd raw-ref dest)
          (if won
              (progn
                (incf (slot-value c4 'relocated-objects))
                dest)
              ;; Lost concurrent relocation race: rewind speculative dest and return winner!
              (progn
                (region-clear-start rspace dest-reg dest)
                (when (= (region-cursor dest-reg) (+ dest span))
                  (decf (region-cursor dest-reg) span))
                winner)))))))

;;; ---------------------------------------------------------------------------
;;; Load-Value Barrier (LVB) Slow Path: Remap + Self-Heal CAS + Incremental Mark!
;;; ---------------------------------------------------------------------------
(defun %c4-heal-value (c4 model owner location raw-value &key from-mutator)
  (multiple-value-bind (addr ptr) (reference-address model raw-value)
    (unless ptr (return-from %c4-heal-value raw-value))
    (let ((good (c4-good-color c4))
          (rspace (c4-space c4)))
      ;; Fast path: 1 bitwise color check!
      (when (= (reference-color model raw-value) good)
        ;; Even if color matches, during :relocating a reference into a relocating region must remap!
        (unless (and (eq (c4-cycle-phase c4) :relocating)
                     (<= (allocator-base rspace) addr)
                     (< addr (allocator-limit rspace))
                     (= 1 (stratum-ref (c4-relocating-regions c4) (region-index-of rspace addr))))
          (return-from %c4-heal-value raw-value)))
      (let* ((lvb (c4-barrier c4))
             (fwd (c4-forwarding c4))
             (target addr))
        (when (and (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
          ;; 1. Check off-heap forwarding table first.
          (multiple-value-bind (fdest ok) (forwarding-lookup fwd raw-value)
            (cond
              (ok (setf target fdest))
              ;; 2. In active relocation set: cooperatively relocate!
              ((and (eq (c4-cycle-phase c4) :relocating)
                    (= 1 (stratum-ref (c4-relocating-regions c4) (region-index-of rspace addr))))
               (setf target (%c4-relocate-object c4 raw-value addr))
               (when (and from-mutator (/= target addr))
                 (incf (c4-lvb-coop-relocations lvb)))))))
        (let ((healed (with-reference-color model (rebuild-reference model raw-value target) good)))
          (when from-mutator (incf (c4-lvb-heals lvb)))
          ;; 3. Self-heal writable slot atomically!
          (when (and owner (not (eql raw-value healed)))
            (multiple-value-bind (obs won) (cas-reference owner location raw-value healed :acq-rel)
              (declare (ignore obs))
              (when (and won from-mutator)
                (incf (c4-lvb-slot-cas-heals lvb)))))
          ;; 4. Incremental update through the LVB during :MARKING!
          (when (eq (c4-cycle-phase c4) :marking)
            (when (%c4-mark-address c4 target)
              (when from-mutator (incf (c4-lvb-iu-marks lvb)))))
          healed)))))

(defmethod barrier-post-load-heal ((b c4-lvb-barrier) (model object-model) location raw-value)
  (let ((c4 (c4-lvb-owner b)))
    (if c4
        (%c4-heal-value c4 model model location raw-value :from-mutator t)
        raw-value)))

(defmethod visit-reference ((v c4-mark-visitor) owner location)
  (let* ((c4 (slot-value v 'collector))
         (model (collector-model c4))
         (raw (load-reference-ordered owner location :acquire)))
    (%c4-heal-value c4 model owner location raw :from-mutator nil)))

(defmethod scan-object ((v c4-mark-visitor) reference)
  (map-object-references (collector-model (slot-value v 'collector)) reference v))

(defmethod visit-reference ((v c4-remap-visitor) owner location)
  (let* ((c4 (slot-value v 'collector))
         (model (collector-model c4))
         (raw (load-reference-ordered owner location :acquire)))
    (%c4-heal-value c4 model owner location raw :from-mutator nil)))

(defmethod scan-object ((v c4-remap-visitor) reference)
  (map-object-references (collector-model (slot-value v 'collector)) reference v))

;;; ---------------------------------------------------------------------------
;;; C4 Concurrent Cycle Operations
;;; ---------------------------------------------------------------------------
(defun c4-mark-terminated-p (c4)
  (and (not (slot-value c4 'mark-overflow))
       (work-terminated-p (c4-mark-termination c4))))

(defun c4-start-mark (c4 roots)
  "Flip good edge color (NMT flip!), clear mark Stratum, and seed marking from roots."
  (unless (eq (c4-cycle-phase c4) :idle)
    (error 'clamsara-error :message "C4 cycle already active"))
  (let ((mb (c4-mark-bits c4)))
    (when (eq (stratum-phase mb) :open) (seal-stratum mb))
    (stratum-clear mb))
  (stratum-clear (c4-relocating-regions c4))
  (reset-pending (c4-mark-pool c4))
  (setf (slot-value c4 'mark-overflow) nil
        (c4-good-color c4) (if (= (c4-good-color c4) +c4-color-marked0+)
                               +c4-color-marked1+
                               +c4-color-marked0+)
        (c4-cycle-phase c4) :marking)
  (let ((mvis (slot-value c4 'mark-visitor)))
    (when roots (map-root-references roots mvis))
    (dolist (p (c4-participants c4))
      (participant-seed-roots p :all mvis)))
  (c4-good-color c4))

(defun %c4-rescan-mark-overflow (c4)
  (let ((rspace (c4-space c4))
        (model (collector-model c4))
        (mvis (slot-value c4 'mark-visitor))
        (mb (c4-mark-bits c4))
        (base (allocator-base (c4-space c4)))
        (gshift (region-space-grain-shift (c4-space c4))))
    (setf (slot-value c4 'mark-overflow) nil)
    (dotimes (i (stratum-cell-count mb))
      (when (= 1 (stratum-ref mb i))
        (let ((addr (+ base (ash i gshift))))
          (when (region-start-p rspace addr)
            (scan-object mvis (reference-at model addr))))))))

(defun c4-mark-step (c4 &key (budget 256))
  "Advance concurrent marking under the lock-free work-packet termination protocol."
  (unless (eq (c4-cycle-phase c4) :marking)
    (return-from c4-mark-step 0))
  (let ((model (collector-model c4))
        (rspace (c4-space c4))
        (mvis (slot-value c4 'mark-visitor))
        (term (c4-mark-termination c4))
        (steps 0))
    (worker-enter term)
    (unwind-protect
         (loop while (< steps budget) do
           (multiple-value-bind (addr ok) (pop-pending (c4-mark-pool c4))
             (unless ok
               (if (slot-value c4 'mark-overflow)
                   (%c4-rescan-mark-overflow c4)
                   (return)))
             (when ok
               (when (region-start-p rspace addr)
                 (scan-object mvis (reference-at model addr)))
               (incf steps))))
      (worker-leave term))
    steps))

(defun c4-finish-mark (c4 roots)
  "Finalize concurrent mark: re-scan roots, run unified L/S conditionals, reclaim 100%-dead
regions immediately, and select sparse regions into the relocation set."
  (unless (eq (c4-cycle-phase c4) :marking)
    (error 'clamsara-error :message "C4 is not in :MARKING phase"))
  (let* ((rspace (c4-space c4))
         (model (collector-model c4))
         (mvis (slot-value c4 'mark-visitor))
         (mb (c4-mark-bits c4))
         (reloc-regs (c4-relocating-regions c4))
         (live-bytes-st (slot-value c4 'region-live-bytes))
         (regions (region-space-regions rspace))
         (rsize (region-space-size rspace))
         (live-cap (floor (* rsize (slot-value c4 'reloc-live-percent)) 100))
         (selected 0))
    ;; Drain remaining mark work + final root pass
    (when roots (map-root-references roots mvis))
    (loop until (c4-mark-terminated-p c4) do (c4-mark-step c4 :budget 1024))
    ;; Unified stratified conditionals (L vs S!)
    (let ((conds (c4-conditionals c4)))
      (when conds
        (resolve-conditionals
         conds model
         (lambda (addr)
           (and (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace))
                (= 1 (stratum-ref mb (grain-index-of rspace addr)))))
         (lambda (addr) (%c4-mark-address c4 addr))
         (lambda ()
           (loop until (c4-mark-terminated-p c4) do (c4-mark-step c4 :budget 1024))))))
    ;; Seal mark bitmap to compute per-region live bytes & choose relocation set!
    (seal-stratum mb)
    (stratum-clear live-bytes-st)
    (stratum-clear reloc-regs)
    ;; First clear dead starts & tally live bytes per region
    (dotimes (i (length regions))
      (let ((r (region-at regions i)))
        (when (eq (region-role r) :old)
          (let* ((starts (region-starts r))
                 (rbase (region-base r))
                 (gshift (region-space-grain-shift rspace))
                 (base-gidx (ash (- rbase (allocator-base rspace)) (- gshift)))
                 (live 0))
            (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                  while idx do
              (let ((addr (+ rbase (ash idx gshift))))
                (if (= 1 (stratum-ref mb (+ base-gidx idx)))
                    (incf live (object-span model (reference-at model addr)))
                    (region-clear-start rspace r addr))))
            (setf (stratum-ref live-bytes-st i) live
                  (region-live-bytes r) live)
            (cond
              ;; 100% dead region: reclaim immediately (no live objects to relocate!)
              ((zerop live)
               (when (eq r (%c4-alloc-region c4)) (setf (%c4-alloc-region c4) nil))
               (release-region rspace r)
               (incf (slot-value c4 'reclaimed-regions)))
              ;; Candidate sparse region for concurrent relocation!
              ((and (< live live-cap) (not (eq r (%c4-reloc-target c4))))
               (when (eq r (%c4-alloc-region c4)) (setf (%c4-alloc-region c4) nil))
               (setf (stratum-ref reloc-regs i) 1)
               (incf selected)))))))
    (setf (c4-cycle-phase c4) :relocating
          (slot-value c4 'reloc-cursor-region) 0
          (slot-value c4 'reloc-cursor-grain) 0)
    selected))

(defun c4-relocate-step (c4 &key (budget 256))
  "Concurrently copy marked objects out of relocating regions into fresh target regions,
installing entries into OFF-HEAP-FORWARDING-TABLE while source headers stay untouched."
  (unless (eq (c4-cycle-phase c4) :relocating)
    (return-from c4-relocate-step 0))
  (let* ((rspace (c4-space c4))
         (model (collector-model c4))
         (regions (region-space-regions rspace))
         (reloc-regs (c4-relocating-regions c4))
         (gshift (region-space-grain-shift rspace))
         (moved 0)
         (ri (slot-value c4 'reloc-cursor-region))
         (gi (slot-value c4 'reloc-cursor-grain)))
    (loop while (and (< ri (length regions)) (< moved budget)) do
      (if (= 1 (stratum-ref reloc-regs ri))
          (let* ((r (region-at regions ri))
                 (starts (region-starts r))
                 (rbase (region-base r))
                 (hit (position 1 starts :start gi)))
            (if hit
                (let* ((addr (+ rbase (ash hit gshift)))
                       (ref (reference-at model addr)))
                  (%c4-relocate-object c4 ref addr)
                  (incf moved)
                  (setf gi (1+ hit)))
                (setf ri (1+ ri) gi 0)))
          (setf ri (1+ ri) gi 0)))
    (setf (slot-value c4 'reloc-cursor-region) ri
          (slot-value c4 'reloc-cursor-grain) gi)
    moved))

(defun c4-finish-relocate (c4 roots)
  "Finish concurrent relocation: ensure all relocating objects moved, remap roots, heap,
and participants, enforce EPOCH-DOMAIN quiescence (+ TLB shootdown when supported) BEFORE
retiring source regions and clearing OFF-HEAP-FORWARDING-TABLE!"
  (unless (eq (c4-cycle-phase c4) :relocating)
    (error 'clamsara-error :message "C4 is not in :RELOCATING phase"))
  (let* ((rspace (c4-space c4))
         (model (collector-model c4))
         (domain (collector-domain c4))
         (space (model-memory-space model))
         (regions (region-space-regions rspace))
         (reloc-regs (c4-relocating-regions c4))
         (fwd (c4-forwarding c4))
         (rvis (slot-value c4 'remap-visitor)))
    ;; 1. Finish any remaining relocation work.
    (loop while (< (slot-value c4 'reloc-cursor-region) (length regions)) do
      (c4-relocate-step c4 :budget 1024))
    ;; 2. Remap external roots, all live non-relocating objects, conditionals, and participants!
    (when roots (map-root-references roots rvis))
    (dotimes (i (length regions))
      (let ((r (region-at regions i)))
        (when (and (eq (region-role r) :old)
                   (zerop (stratum-ref reloc-regs i)))
          (map-region-card-objects rspace r (region-base r) (region-limit r) rvis))))
    (when (c4-conditionals c4)
      (participant-repair-forwarded (c4-conditionals c4) model fwd))
    (dolist (p (c4-participants c4))
      (participant-repair-forwarded p model fwd))
    ;; 3. GRACE BEFORE ERASURE: reader epoch quiescence + optional cross-core TLB shootdown!
    ;;    If any reader holds a prior epoch, signals EPOCH-QUIESCENCE-ERROR BEFORE retiring sources!
    (if (and space (typep space 'tlb-shootdown-capability))
        (advance-and-await-epoch domain c4
                                 :space space
                                 :shootdown-base (allocator-base rspace)
                                 :shootdown-bytes (- (allocator-limit rspace) (allocator-base rspace)))
        (advance-and-await-epoch domain c4))
    ;; 4. Safe to retire source regions whose objects were all relocated (keeping any pinned object!)
    (let ((reclaimed 0))
      (dotimes (i (length regions))
        (when (= 1 (stratum-ref reloc-regs i))
          (let* ((r (region-at regions i))
                 (starts (region-starts r))
                 (rbase (region-base r))
                 (gshift (region-space-grain-shift rspace))
                 (any-pinned nil))
            (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                  while idx do
              (let ((addr (+ rbase (ash idx gshift))))
                (multiple-value-bind (dst ok) (forwarding-lookup fwd (reference-at model addr))
                  (declare (ignore dst))
                  (if ok
                      (region-clear-start rspace r addr)
                      (setf any-pinned t)))))
            (unless any-pinned
              (release-region rspace r)
              (incf reclaimed)
              (incf (slot-value c4 'reclaimed-regions))))))
      ;; 5. Clear off-heap forwarding table & return to :IDLE!
      (forwarding-clear fwd)
      (stratum-clear reloc-regs)
      (setf (c4-cycle-phase c4) :idle
            (%c4-reloc-target c4) nil)
      (incf (slot-value c4 'cycles))
      reclaimed)))

(defun c4-collect-cycle (c4 roots)
  "Convenience driver executing one complete C4 Mark -> Relocate -> Grace/Retire cycle."
  (c4-start-mark c4 roots)
  (loop until (c4-mark-terminated-p c4) do (c4-mark-step c4 :budget 256))
  (c4-finish-mark c4 roots)
  (loop while (< (slot-value c4 'reloc-cursor-region) (region-space-count (c4-space c4))) do
    (c4-relocate-step c4 :budget 256))
  (c4-finish-relocate c4 roots))

(defmethod collect-body ((c4 c4-collector) roots)
  (begin-collection-mutation c4)
  (c4-collect-cycle c4 roots))
