(in-package #:clamsara.g1)

;;; ---------------------------------------------------------------------------
;;; Garbage-First (G1) Region-Based Generational + SATB Concurrent Collector
;;;   - Equal-size power-of-two regions via CLAMSARA.REGIONS:REGION-SPACE
;;;   - Direct humongous multi-region allocation (> region-size / 2) + eager reclaim
;;;   - Dual write barrier: pre-write SATB (active only during mark) + post-write
;;;     1-instruction XOR cross-region filter feeding per-region 2-tier RSets
;;;   - Incremental/concurrent SATB marking (Initial-Mark -> Mark-Step -> Remark/Cleanup)
;;;     safely interleaved with Young evacuation pauses
;;;   - Pause-bounded Young & Mixed CSet evacuation with evacuation-failure pinning
;;;   - Full-GC fallback (precise mark + compaction / in-place retention + RSet rebuild)
;;; ---------------------------------------------------------------------------

;;; 1. G1 Composed Dual Write Barrier:
;;;    - G1-SATB-PRE-BARRIER        (Pre-store SATB snapshot + CAS rollback)
;;;    - G1-CARD-REFINEMENT-BARRIER (Post-store XOR filter -> dirty-card Stratum + refinement queue)
;;;    - G1-BARRIER                 (Static CLOS mixin composition, zero runtime dolist!)
(defun %g1-lock (words)
  (declare (type (simple-array (unsigned-byte 64) (1)) words))
  (loop
    (when (and (zerop (aref words 0))
               (= 0 (cas-u64-vector words 0 0 1)))
      (memory-fence-primitive :acquire)
      (return))))

(defun %g1-unlock (words)
  (declare (type (simple-array (unsigned-byte 64) (1)) words))
  (memory-fence-primitive :release)
  (cas-u64-vector words 0 1 0)
  (values))

(defclass g1-satb-pre-barrier (write-barrier)
  ((space :type region-space :initarg :space :reader g1-barrier-space)
   (marking-active :type boolean :initform nil :accessor g1-barrier-marking-active-p)
   (satb-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :satb-lock
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (satb-words :type (simple-array (unsigned-byte 64) (*)) :initarg :satb-words)
   (satb-count :type fixnum :initform 0 :accessor g1-barrier-satb-count)
   (owner-collector :type t :initform nil :accessor g1-barrier-owner)))

(defclass g1-card-refinement-barrier (write-barrier)
  ((space :type region-space :initarg :space :reader g1-barrier-space)
   (dirty-cards :type shared-host-byte-stratum :initarg :dirty-cards :reader g1-barrier-dirty-cards)
   (queue-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :queue-lock
               :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (dirty-queue :type (simple-array (unsigned-byte 32) (*)) :initarg :dirty-queue)
   (dirty-queue-count :type fixnum :initform 0 :accessor g1-barrier-dirty-queue-count)
   (cards-refined :type (integer 0 *) :initform 0 :accessor g1-barrier-cards-refined)
   (owner-collector :type t :initform nil :accessor g1-barrier-owner)))

(defclass g1-barrier (g1-satb-pre-barrier g1-card-refinement-barrier) ())

(defun make-g1-barrier (rspace &key (satb-capacity 1024) (card-buffer-capacity 64))
  (unless (and (typep rspace 'region-space)
               (typep satb-capacity 'fixnum) (plusp satb-capacity)
               (typep card-buffer-capacity 'fixnum) (plusp card-buffer-capacity))
    (error "G1 barrier requires a region-space and positive SATB/card-buffer capacities"))
  (let ((total-cards (* (region-space-count rspace) (region-space-cards-per-region rspace))))
    (make-instance 'g1-barrier
                   :allocator rspace
                   :space rspace
                   :satb-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                   :satb-words (make-array satb-capacity :element-type '(unsigned-byte 64)
                                           :initial-element 0)
                   :dirty-cards (make-host-byte-stratum total-cards :shared-p t)
                   :queue-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                   :dirty-queue (make-array card-buffer-capacity :element-type '(unsigned-byte 32)
                                            :initial-element 0))))

(defmethod barrier-tier ((barrier g1-barrier)) :inline)
(defmethod barrier-fast-spec ((barrier g1-barrier))
  (let* ((rspace (g1-barrier-space barrier))
         (base (allocator-base rspace))
         (limit (allocator-limit rspace))
         (rsize (region-space-size rspace))
         (csize (region-space-card-size rspace)))
    (list :kind :g1-satb-pre-plus-card-refinement
          :space rspace
          :region-invert-mask (region-space-invert-mask rspace)
          :card-shift (region-space-card-shift rspace)
          :region-indexer-desc (list :kind :shift :base base :limit limit
                                     :granule-size rsize
                                     :shift (region-space-shift rspace)
                                     :invert-mask (region-space-invert-mask rspace))
          :card-indexer-desc (list :kind :shift :base base :limit limit
                                   :granule-size csize
                                   :shift (region-space-card-shift rspace)
                                   :invert-mask (lognot (1- csize)))
          :satb-active-p (g1-barrier-marking-active-p barrier)
          :needs-old-value-p (barrier-needs-old-value-p barrier)
          :card-stratum (stratum-backing-descriptor (g1-barrier-dirty-cards barrier)))))
(defmethod barrier-covers-p ((barrier g1-satb-pre-barrier) (allocator region-space))
  (eq (g1-barrier-space barrier) allocator))
(defmethod barrier-covers-model-p ((barrier g1-satb-pre-barrier) (model object-model))
  (eq (allocator-model (g1-barrier-space barrier)) model))
(defmethod barrier-covers-p ((barrier g1-card-refinement-barrier) (allocator region-space))
  (eq (g1-barrier-space barrier) allocator))
(defmethod barrier-covers-model-p ((barrier g1-card-refinement-barrier) (model object-model))
  (eq (allocator-model (g1-barrier-space barrier)) model))
(defmethod barrier-needs-old-value-p ((barrier g1-satb-pre-barrier))
  (g1-barrier-marking-active-p barrier))
(defmethod initialize-write-barrier ((barrier g1-card-refinement-barrier))
  ;; Seed RSets for any cross-region pointers already present before binding.
  (let ((rspace (g1-barrier-space barrier)))
    (g1-rebuild-rsets-for-space rspace)))

(defun g1-satb-push (barrier address)
  (declare (type (unsigned-byte 64) address))
  (let ((words (slot-value barrier 'satb-words))
        (lock (slot-value barrier 'satb-lock))
        (drained nil))
    (declare (type (simple-array (unsigned-byte 64) (*)) words))
    (loop
      (%g1-lock lock)
      (let ((count (g1-barrier-satb-count barrier)))
        (declare (type fixnum count))
        (if (< count (length words))
            (progn
              (setf (aref words count) address
                    (g1-barrier-satb-count barrier) (1+ count))
              (%g1-unlock lock)
              (return (1+ count)))
            (progn
              (%g1-unlock lock)
              (when drained
                (error 'clamsara-error :message "G1 SATB buffer remains full after drain"))
              (let ((owner (g1-barrier-owner barrier)))
                (unless owner
                  (error 'clamsara-error :message "G1 SATB buffer overflow without a bound collector owner"))
                (g1-drain-satb-into-mark-work owner)
                (setf drained t))))))))

(defmethod barrier-pre-admit ((barrier g1-satb-pre-barrier) (model object-model) location)
  (declare (ignore model location))
  ;; Pre-chi reservation: ensure SATB space before mutator commits a store/CAS.
  (when (g1-barrier-marking-active-p barrier)
    (let ((words (slot-value barrier 'satb-words)))
      (when (= (g1-barrier-satb-count barrier) (length words))
        (let ((owner (g1-barrier-owner barrier)))
          (when owner (g1-drain-satb-into-mark-work owner))))))
  nil)

(defmethod record-reference-post-store :before ((barrier g1-satb-pre-barrier) (model object-model)
                                                location old-value new-value)
  "Thread-safe SATB snapshot: OLD-VALUE was loaded BEFORE chi (via BARRIER-NEEDS-OLD-VALUE-P or
atomic CAS win); enqueueing it on commit guarantees failed CAS never logs or clobbers siblings!"
  (declare (ignore location new-value))
  (when (g1-barrier-marking-active-p barrier)
    (let ((rspace (g1-barrier-space barrier)))
      (multiple-value-bind (old-addr old-ptr) (reference-address model old-value)
        (when (and old-ptr
                   (<= (allocator-base rspace) old-addr)
                   (< old-addr (allocator-limit rspace)))
          (let ((old-region (region-of rspace old-addr)))
            (when (and (< old-addr (region-tams old-region))
                       (not (next-mark-bit-p rspace old-addr)))
              (g1-satb-push barrier old-addr))))))))

(defun g1-record-cross-region-edge (rspace src-addr dst-addr)
  (declare (type (unsigned-byte 64) src-addr dst-addr))
  (when (and (<= (allocator-base rspace) src-addr) (< src-addr (allocator-limit rspace))
             (<= (allocator-base rspace) dst-addr) (< dst-addr (allocator-limit rspace))
             (not (same-region-p rspace src-addr dst-addr)))
    (let* ((src-region (region-of rspace src-addr))
           (dst-region (region-of rspace dst-addr))
           (src-role (region-role src-region))
           (dst-role (region-role dst-region)))
      (unless (or (eq src-role :eden)
                  (eq src-role :survivor)
                  (eq src-role :free)
                  (eq dst-role :free)
                  ;; Purely-private young :LOCAL -> young :LOCAL edges are always collected
                  ;; together in the next actor-local young pause; skip RSet insertion!
                  (and (eq src-role :local)
                       (not (region-local-old-p src-region))
                       (eq dst-role :local)
                       (not (region-local-old-p dst-region))
                       (zerop (region-public-count dst-region))))
        ;; Normalize humongous continuation targets to their head region without SETQ-widening.
        (let ((target-region
                (if (eq dst-role :humongous-cont)
                    (let ((regions (region-space-regions rspace)))
                      (loop for idx of-type fixnum from (1- (region-index dst-region)) downto 0 do
                        (let ((cand (region-at regions idx)))
                          (unless (eq (region-role cand) :humongous-cont)
                            (return cand)))))
                    dst-region)))
          (region-rset-add-card rspace (the heap-region target-region)
                                (card-index-of rspace src-addr)))))))

(defun g1-enqueue-dirty-card (barrier card-index)
  "Thread-safe mark of CARD-INDEX in the card Stratum and enqueue for concurrent refinement."
  (declare (type fixnum card-index))
  (let ((cards (g1-barrier-dirty-cards barrier))
        (q (slot-value barrier 'dirty-queue))
        (lock (slot-value barrier 'queue-lock)))
    (declare (type (simple-array (unsigned-byte 32) (*)) q))
    (when (zerop (stratum-atomic-or cards card-index 1))
      (loop
        (%g1-lock lock)
        (let ((c (g1-barrier-dirty-queue-count barrier)))
          (declare (type fixnum c))
          (if (< c (length q))
              (progn
                (setf (aref q c) card-index
                      (g1-barrier-dirty-queue-count barrier) (1+ c))
                (%g1-unlock lock)
                (return))
              (progn
                (%g1-unlock lock)
                (let* ((owner (g1-barrier-owner barrier))
                       (rspace (g1-barrier-space barrier))
                       (card-addr (+ (allocator-base rspace)
                                     (ash card-index (region-space-card-shift rspace))))
                       (src-reg (region-of rspace card-addr)))
                  (if owner
                      ;; If overflowing inside an actor's :LOCAL region, refine only that actor's
                      ;; cards first so concurrent actors under scoped stops are never touched!
                      (let ((did (if (eq (region-role src-reg) :local)
                                     (g1-refine-actor-cards owner (region-owner-actor src-reg))
                                     0)))
                        (when (zerop did)
                          (g1-refine-cards owner)))
                      (g1-refine-barrier-cards barrier nil))))))))))

(defun g1-refine-barrier-cards (barrier builder &optional (budget most-positive-fixnum))
  "Thread-safe drain of up to BUDGET dirty cards from BARRIER's refinement queue into target region RSets.
Never scans a :LOCAL region whose owning actor currently holds a scoped stop!"
  (declare (type fixnum budget))
  (let* ((rspace (g1-barrier-space barrier))
         (domain (allocator-domain rspace))
         (scoped-p (typep domain 'scoped-protection-domain))
         (cards (g1-barrier-dirty-cards barrier))
         (q (slot-value barrier 'dirty-queue))
         (lock (slot-value barrier 'queue-lock))
         (b (or builder (make-instance 'g1-rset-builder :rspace rspace :model (allocator-model rspace))))
         (base (allocator-base rspace))
         (cshift (region-space-card-shift rspace))
         (csize (region-space-card-size rspace))
         (refined 0))
    (declare (type (simple-array (unsigned-byte 32) (*)) q) (type fixnum refined))
    (loop while (< refined budget) do
      (let ((card-idx 0) (have nil))
        (declare (type fixnum card-idx))
        (%g1-lock lock)
        (let ((c (g1-barrier-dirty-queue-count barrier)))
          (declare (type fixnum c))
          ;; Pop the top card that does NOT belong to a currently stopped actor's :LOCAL region.
          (loop for pos of-type fixnum from (1- c) downto 0 do
            (let* ((cand (aref q pos))
                   (cstart (+ base (ash cand cshift)))
                   (sreg (region-of rspace cstart)))
              (unless (and scoped-p
                           (eq (region-role sreg) :local)
                           (entity-stopped-p domain (region-owner-actor sreg)))
                (let ((last (1- c)))
                  (unless (= pos last)
                    (setf (aref q pos) (aref q last)))
                  (setf (g1-barrier-dirty-queue-count barrier) last
                        card-idx cand
                        have t)
                  (return))))))
        (%g1-unlock lock)
        (unless have (return refined))
        (let* ((card-start (+ base (ash card-idx cshift)))
               (src-region (region-of rspace card-start))
               (src-role (region-role src-region)))
          (setf (stratum-ref cards card-idx) 0)
          ;; Keep :HUMONGOUS-CONT so stores into tail regions of multi-region humongous objects
          ;; refine into target RSets (MAP-REGION-CARD-OBJECTS resolves back to :HUMONGOUS-START)!
          (unless (or (region-in-cset-p src-region)
                      (member src-role '(:free :eden :survivor)))
            (map-region-card-objects rspace src-region card-start (+ card-start csize) b))
          (incf refined)
          (incf (g1-barrier-cards-refined barrier)))))
    refined))

(defun g1-refine-cards (family &key (budget most-positive-fixnum))
  "Concurrently refine dirty cards from FAMILY's card buffer into target 2-tier RSets."
  (g1-refine-barrier-cards (g1-barrier-of family) (slot-value family 'rset-builder) budget))

(defun g1-refine-actor-cards (family actor-id)
  "Thread-safe refinement of dirty cards belonging strictly to ACTOR-ID's non-CSet :LOCAL regions
(and discard of stale dirty cards in ACTOR-ID's CSet regions) while leaving shared and foreign-actor
cards untouched in the refinement queue. Zero allocation."
  (let* ((barrier (g1-barrier-of family))
         (rspace (g1-barrier-space barrier))
         (cards (g1-barrier-dirty-cards barrier))
         (q (slot-value barrier 'dirty-queue))
         (lock (slot-value barrier 'queue-lock))
         (b (slot-value family 'rset-builder))
         (base (allocator-base rspace))
         (cshift (region-space-card-shift rspace))
         (csize (region-space-card-size rspace))
         (refined 0))
    (declare (type (simple-array (unsigned-byte 32) (*)) q)
             (type fixnum refined cshift csize))
    (%g1-lock lock)
    (unwind-protect
         (let ((c (g1-barrier-dirty-queue-count barrier))
               (write-idx 0))
           (declare (type fixnum c write-idx))
           (dotimes (i c)
             (let* ((card-idx (aref q i))
                    (card-start (+ base (ash card-idx cshift)))
                    (src-region (region-of rspace card-start))
                    (src-role (region-role src-region)))
               (if (and (eq src-role :local) (eql (region-owner-actor src-region) actor-id))
                   (progn
                     (setf (stratum-ref cards card-idx) 0)
                     (unless (region-in-cset-p src-region)
                       (map-region-card-objects rspace src-region card-start (+ card-start csize) b)
                       (incf refined)
                       (incf (g1-barrier-cards-refined barrier))))
                   (progn
                     (unless (= write-idx i)
                       (setf (aref q write-idx) card-idx))
                     (incf write-idx)))))
           (setf (g1-barrier-dirty-queue-count barrier) write-idx))
      (%g1-unlock lock))
    refined))

(defmethod record-reference-post-store ((barrier g1-card-refinement-barrier) (model object-model)
                                        location old-value new-value)
  "Post-write cross-region XOR filter -> dirty-card Stratum + refinement queue."
  (declare (ignore old-value))
  (let ((rspace (g1-barrier-space barrier)))
    (multiple-value-bind (dst-addr dst-ptr) (reference-address model new-value)
      (when (and dst-ptr
                 (<= (allocator-base rspace) dst-addr)
                 (< dst-addr (allocator-limit rspace)))
        (let ((src-addr (reference-location-address model location)))
          (when (and (<= (allocator-base rspace) src-addr)
                     (< src-addr (allocator-limit rspace))
                     (not (same-region-p rspace src-addr dst-addr)))
            (let* ((src-region (region-of rspace src-addr))
                   (dst-region (region-of rspace dst-addr))
                   (src-role (region-role src-region))
                   (dst-role (region-role dst-region)))
              (unless (or (eq src-role :eden)
                          (eq src-role :survivor)
                          (eq src-role :free)
                          (eq dst-role :free)
                          (and (eq src-role :local)
                               (not (region-local-old-p src-region))
                               (eq dst-role :local)
                               (not (region-local-old-p dst-region))
                               (zerop (region-public-count dst-region))))
                (g1-enqueue-dirty-card barrier (card-index-of rspace src-addr)))))))))
  (values))

;;; 2. Helper visitors (zero closures on hot paths!)
(defclass g1-rset-builder ()
  ((rspace :type region-space :initarg :rspace)
   (model :type object-model :initarg :model)))

(defmethod visit-reference ((visitor g1-rset-builder) owner location)
  (let* ((model (slot-value visitor 'model))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when ptr
        (g1-record-cross-region-edge (slot-value visitor 'rspace)
                                     (reference-location-address model location)
                                     dst-addr)))
    val))

(defmethod scan-object ((visitor g1-rset-builder) reference)
  (map-object-references (slot-value visitor 'model) reference visitor))

(defun g1-rebuild-rsets-for-space (rspace &optional builder)
  (let ((regions (region-space-regions rspace))
        (b (or builder (make-instance 'g1-rset-builder :rspace rspace :model (allocator-model rspace)))))
    (dotimes (i (length regions))
      (region-rset-clear (region-at regions i)))
    (dotimes (i (length regions))
      (let ((r (region-at regions i)))
        (unless (member (region-role r) '(:free :eden :survivor :humongous-cont))
          (map-region-card-objects rspace r (region-base r) (region-limit r) b))))))

(defclass g1-mark-visitor ()
  ((family :type g1-collector :initarg :family)
   (full-p :type boolean :initform nil :accessor mark-visitor-full-p)))

(defmethod visitor-domain ((v g1-mark-visitor))
  (collector-domain (slot-value v 'family)))

(defmethod visit-reference ((v g1-mark-visitor) owner location)
  (let* ((family (slot-value v 'family))
         (model (collector-model family))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when ptr
        (if (mark-visitor-full-p v)
            (g1-full-mark-address family addr)
            (g1-concurrent-mark-address family addr))))
    val))

(defmethod scan-object ((v g1-mark-visitor) reference)
  (map-object-references (collector-model (slot-value v 'family)) reference v))

;;; 3. G1 Collector Family
(defclass g1-collector (precise-collector)
  ((space :type region-space :initarg :space :reader g1-space)
   (barrier :type g1-barrier :initarg :barrier :reader g1-barrier-of)
   (conditionals :type (or null conditional-registry) :initarg :conditionals :initform nil
                 :accessor g1-conditionals)
   ;; Active allocation targets
   (current-eden :type (or null heap-region) :initform nil :accessor g1-current-eden)
   (current-survivor :type (or null heap-region) :initform nil :accessor g1-current-survivor)
   (current-old :type (or null heap-region) :initform nil :accessor g1-current-old)
   ;; Tuning policy knobs
   (max-eden-regions :type fixnum :initarg :max-eden-regions :initform 2)
   (tenuring-threshold :type fixnum :initarg :tenuring-threshold :initform 2)
   (ihop-percent :type fixnum :initarg :ihop-percent :initform 45)
   (mixed-cset-max :type fixnum :initarg :mixed-cset-max :initform 4)
   (mixed-live-percent :type fixnum :initarg :mixed-live-percent :initform 85)
   (pause-budget-bytes :type fixnum :initarg :pause-budget-bytes :initform 0)
   ;; Multi-phase concurrent marking state (orthogonal to STW collector-phase!)
   (marking-state :type (member :idle :marking) :initform :idle :accessor g1-marking-state)
   (initial-mark-requested :type boolean :initform nil)
   (mixed-pending :type boolean :initform nil :accessor g1-mixed-pending-p)
   ;; Lock-free ABA-safe work-packet pool & termination coordinator for concurrent marking
   (mark-pool :type work-packet-pool :initarg :mark-pool :reader g1-mark-pool)
   (mark-termination :type termination-coordinator :initarg :mark-termination :reader g1-mark-termination)
   (mark-work-overflow :type boolean :initform nil)
   ;; Raw u64 evacuation scan queue (copied destinations awaiting field scan)
   (evac-work :type (simple-array (unsigned-byte 64) (*)) :initarg :evac-work)
   (evac-work-count :type fixnum :initform 0)
   (evac-work-overflow :type boolean :initform nil)
   ;; Evacuation-failure survival bitmap (1 bit per grain, cleared only when evac fails)
   (evac-failed-bits :type simple-bit-vector :initarg :evac-failed-bits)
   (evac-failed-any :type boolean :initform nil)
   ;; Humongous root-reference tracking for sound eager humongous reclamation
   (humongous-referenced :type simple-bit-vector :initarg :humongous-referenced)
   ;; Reusable scratch buffer for zero-consing Mixed CSet sort & Full GC compaction.
   (cset-scratch :type simple-vector :initarg :cset-scratch)
   ;; Reusable visitors (zero allocation per pause!)
   (mark-visitor :type t :initform nil)
   (rset-builder :type t :initform nil)
   ;; Pause-local scanning context (nil when scanning external roots, else source region)
   (scanning-region :type (or null heap-region) :initform nil)
   (remark-reclaimed :type (integer 0 *) :initform 0)
   ;; Instrumentation counters (unbounded non-negative integers per slot-types contract)
   (young-pauses :type (integer 0 *) :initform 0 :reader g1-young-pauses)
   (mixed-pauses :type (integer 0 *) :initform 0 :reader g1-mixed-pauses)
   (full-collections :type (integer 0 *) :initform 0 :reader g1-full-collections)
   (mark-cycles :type (integer 0 *) :initform 0 :reader g1-mark-cycles)
   (humongous-reclaimed :type (integer 0 *) :initform 0 :reader g1-humongous-reclaimed)
   (evac-failures :type (integer 0 *) :initform 0 :reader g1-evac-failures)))

(defun make-g1-collector (rspace barrier &key (max-eden-regions 2)
                                              (tenuring-threshold 2)
                                              (ihop-percent 45)
                                              (mixed-cset-max 4)
                                              (mixed-live-percent 85)
                                              (pause-budget-bytes 0)
                                              (work-capacity 4096)
                                              conditionals
                                              (class 'g1-collector))
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (pkt-cap (max 64 (min 512 work-capacity)))
         (pkt-count (max 4 (ceiling work-capacity pkt-cap)))
         (mark-pool (make-work-packet-pool :packet-count pkt-count :packet-capacity pkt-cap))
         (mark-term (make-termination-coordinator mark-pool))
         (family (make-instance class
                                :model model :domain domain
                                :space rspace :barrier barrier
                                :conditionals conditionals
                                :max-eden-regions max-eden-regions
                                :tenuring-threshold tenuring-threshold
                                :ihop-percent ihop-percent
                                :mixed-cset-max mixed-cset-max
                                :mixed-live-percent mixed-live-percent
                                :pause-budget-bytes pause-budget-bytes
                                :mark-pool mark-pool
                                :mark-termination mark-term
                                :evac-work (make-array work-capacity :element-type '(unsigned-byte 64)
                                                       :initial-element 0)
                                :evac-failed-bits (make-array (allocation-capacity rspace)
                                                              :element-type 'bit :initial-element 0)
                                :humongous-referenced (make-array (region-space-count rspace)
                                                                  :element-type 'bit :initial-element 0)
                                :cset-scratch (make-array (region-space-count rspace)
                                                          :initial-element nil))))
    (validate-binding family)
    (check-admitted-allocator family rspace)
    (unless (and (typep rspace 'region-space)
                 (typep model 'remembering-model)
                 (typep barrier 'g1-barrier)
                 (eq (g1-barrier-space barrier) rspace)
                 (eq barrier (model-write-barrier model))
                 (or (null (g1-barrier-owner barrier))
                     (eq family (g1-barrier-owner barrier)))
                 (or (null (barrier-collector barrier))
                     (eq family (barrier-collector barrier))))
      (error "Incompatible or unbound G1 region-space, remembering-model, or g1-barrier"))
    (bind-collection-user rspace family t)
    (setf (region-space-tlab-eden-cap rspace) max-eden-regions
          (slot-value family 'mark-visitor) (make-instance 'g1-mark-visitor :family family)
          (slot-value family 'rset-builder) (make-instance 'g1-rset-builder :rspace rspace :model model)
          (barrier-collector barrier) family
          (g1-barrier-owner barrier) family)
    family))

(defmethod mutator-route-allocator ((family g1-collector))
  (g1-space family))

(defmethod collector-contains-start-p ((family g1-collector) address)
  (region-start-p (g1-space family) address))
(defmethod collector-live-count ((family g1-collector))
  (allocated-count (g1-space family)))
(defmethod major-collection-supported-p ((family g1-collector)) t)
(defmethod distinct-major-collection-p ((family g1-collector)) t)

;;; 4. Allocation in G1 (Eden + Direct Humongous)
(defun g1-eden-count (rspace)
  (let ((regions (region-space-regions rspace)) (n 0))
    (declare (type simple-vector regions) (type fixnum n))
    (dotimes (i (length regions) n)
      (when (eq (region-role (region-at regions i)) :eden)
        (incf n)))))

(defun %g1-reserve (family bytes owner)
  "Fixed-arity G1 allocation: objects > humongous-threshold allocate contiguous humongous
regions directly; smaller objects bump-allocate in Eden. Returns (VALUES addr T) or (NIL NIL)."
  (let* ((rspace (g1-space family))
         (domain (collector-domain family))
         (gmask (region-space-grain-mask rspace)))
    (require-access domain owner)
    (unless (and (typep bytes 'fixnum) (plusp bytes) (zerop (logand bytes gmask)))
      (error "Invalid G1 allocation extent"))
    (if (> bytes (region-space-humongous-threshold rspace))
        ;; Direct humongous allocation (tams = base, so implicitly live if mark active).
        (multiple-value-bind (head addr) (%acquire-humongous-regions rspace bytes nil)
          (if head (values addr t) (values nil nil)))
        ;; Ordinary Eden allocation.
        (let ((eden (g1-current-eden family)))
          (when (and eden (<= bytes (region-bump-available eden)))
            (return-from %g1-reserve (region-reserve rspace eden bytes)))
          ;; Need a fresh Eden region if budget permits.
          (when (< (g1-eden-count rspace) (slot-value family 'max-eden-regions))
            (let ((fresh (%acquire-free-region rspace :eden nil)))
              (when fresh
                (setf (g1-current-eden family) fresh)
                (return-from %g1-reserve (region-reserve rspace fresh bytes)))))
          (values nil nil)))))

(defun g1-reserve (family bytes &optional owner)
  "Reserve BYTES in G1: objects > humongous-threshold allocate contiguous humongous
regions directly; smaller objects bump-allocate in Eden. Returns (VALUES addr T) or (NIL NIL)."
  (%g1-reserve family bytes owner))

(defun %g1-reserve-old (family bytes owner)
  "Fixed-arity direct :OLD (or humongous) allocation for long-lived shared metadata
(e.g. interned symbols/packages), avoiding spurious :EDEN RSet coarsening."
  (let* ((rspace (g1-space family))
         (domain (collector-domain family))
         (gmask (region-space-grain-mask rspace)))
    (require-access domain owner)
    (unless (and (typep bytes 'fixnum) (plusp bytes) (zerop (logand bytes gmask)))
      (error "Invalid G1 old allocation extent"))
    (if (> bytes (region-space-humongous-threshold rspace))
        (multiple-value-bind (head addr) (%acquire-humongous-regions rspace bytes nil)
          (if head (values addr t) (values nil nil)))
        (let ((old (g1-current-old family)))
          (when (and old (not (region-in-cset-p old)) (<= bytes (region-bump-available old)))
            (multiple-value-bind (addr ok) (region-reserve rspace old bytes)
              (when ok
                (incf (region-live-bytes old) bytes)
                (return-from %g1-reserve-old (values addr t)))))
          (let ((fresh (%acquire-free-region rspace :old nil)))
            (when fresh
              (setf (g1-current-old family) fresh)
              (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                (when ok
                  (incf (region-live-bytes fresh) bytes)
                  (return-from %g1-reserve-old (values addr t))))))
          (values nil nil)))))

(defun g1-reserve-old (family bytes &optional owner)
  (%g1-reserve-old family bytes owner))

;;; 5. Work Packet & Evacuation Stack Helpers
(defun g1-mark-push (family address)
  (declare (type (unsigned-byte 64) address))
  (let* ((pool (g1-mark-pool family))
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
                  (slot-value family 'mark-work-overflow) t))))))

(defun g1-mark-pop (family)
  (multiple-value-bind (word ok) (pop-pending (g1-mark-pool family))
    (if ok (values word t) (values 0 nil))))

(defun g1-mark-remaining (family)
  (let* ((pool (g1-mark-pool family))
         (local (slot-value pool 'clamsara.concurrency::local-packet))
         (local-n (if local (work-packet-count local) 0))
         (full-n (work-packet-pool-full-count pool)))
    (+ local-n (* full-n (slot-value pool 'clamsara.concurrency::packet-capacity)))))

(defun g1-mark-terminated-p (family)
  "Lock-free producer-aware concurrent mark termination check."
  (and (not (slot-value family 'mark-work-overflow))
       (zerop (g1-barrier-satb-count (g1-barrier-of family)))
       (work-terminated-p (g1-mark-termination family))))

(defun g1-concurrent-mark-worker-step (family &key (budget 256))
  "Execute one concurrent marker worker quantum under the lock-free termination protocol."
  (unless (eq (g1-marking-state family) :marking)
    (return-from g1-concurrent-mark-worker-step 0))
  (let ((term (g1-mark-termination family)))
    (worker-enter term)
    (unwind-protect
         (g1-mark-step family :budget budget)
      (worker-leave term))))

(defun g1-evac-push (family address)
  (declare (type (unsigned-byte 64) address))
  (let ((work (slot-value family 'evac-work))
        (count (slot-value family 'evac-work-count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum count))
    (if (< count (length work))
        (setf (aref work count) address
              (slot-value family 'evac-work-count) (1+ count))
        (setf (slot-value family 'evac-work-overflow) t))))

(defun g1-evac-pop (family)
  (let ((count (slot-value family 'evac-work-count)))
    (declare (type fixnum count))
    (if (plusp count)
        (let ((idx (1- count)))
          (setf (slot-value family 'evac-work-count) idx)
          (values (aref (slot-value family 'evac-work) idx) t))
        (values 0 nil))))

;;; 6. Concurrent SATB Marking Engine (Initial-Mark -> Mark-Step -> Remark/Cleanup)
(defun g1-concurrent-mark-address (family address)
  (declare (type (unsigned-byte 64) address))
  (let ((rspace (g1-space family)))
    (when (and (<= (allocator-base rspace) address) (< address (allocator-limit rspace)))
      (let* ((region (region-of rspace address))
             (role (region-role region)))
        (when (and (or (eq role :old) (eq role :humongous-start))
                   (< address (region-tams region))
                   (region-start-p rspace address)
                   (set-next-mark-bit rspace address))
          (let ((span (object-span (collector-model family)
                                   (reference-at (collector-model family) address))))
            (incf (region-marked-bytes region) span))
          (g1-mark-push family address))))))

(defun g1-full-mark-address (family address)
  (declare (type (unsigned-byte 64) address))
  (let ((rspace (g1-space family)))
    (when (and (<= (allocator-base rspace) address) (< address (allocator-limit rspace)))
      (let ((region (region-of rspace address)))
        (when (and (not (eq (region-role region) :free))
                   (not (eq (region-role region) :humongous-cont))
                   (region-start-p rspace address)
                   (set-next-mark-bit rspace address))
          (let ((span (object-span (collector-model family)
                                   (reference-at (collector-model family) address))))
            (incf (region-marked-bytes region) span))
          (g1-mark-push family address))))))

(defun g1-drain-satb-into-mark-work (family)
  (let* ((barrier (g1-barrier-of family))
         (words (slot-value barrier 'satb-words))
         (lock (slot-value barrier 'satb-lock)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words))
    (loop
      (let ((addr 0) (have nil))
        (declare (type (unsigned-byte 64) addr))
        (%g1-lock lock)
        (let ((count (g1-barrier-satb-count barrier)))
          (declare (type fixnum count))
          (when (plusp count)
            (let ((idx (1- count)))
              (setf addr (aref words idx)
                    (g1-barrier-satb-count barrier) idx
                    have t))))
        (%g1-unlock lock)
        (unless have (return))
        (g1-concurrent-mark-address family addr)))))

(defun g1-old-occupancy-percent (rspace)
  (let ((regions (region-space-regions rspace)) (used 0))
    (declare (type simple-vector regions) (type fixnum used))
    (dotimes (i (length regions))
      (let ((role (region-role (region-at regions i))))
        (when (or (eq role :old) (eq role :humongous-start) (eq role :humongous-cont))
          (incf used))))
    (floor (* used 100) (length regions))))

(defun g1-begin-mark-snapshot (family roots)
  "Snapshot TAMS on all :OLD and :HUMONGOUS-START regions, enable SATB, and seed mark work."
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (barrier (g1-barrier-of family))
         (mvis (slot-value family 'mark-visitor)))
    (clear-next-marks rspace)
    (reset-pending (g1-mark-pool family))
    (setf (slot-value family 'mark-work-overflow) nil
          (g1-barrier-satb-count barrier) 0)
    (dotimes (i (length regions))
      (let* ((r (region-at regions i))
             (role (region-role r)))
        (setf (region-marked-bytes r) 0)
        (if (or (eq role :old) (eq role :humongous-start))
            (setf (region-tams r) (region-cursor r))
            (setf (region-tams r) (region-base r)))))
    (setf (g1-barrier-marking-active-p barrier) t
          (g1-marking-state family) :marking
          (mark-visitor-full-p mvis) nil)
    ;; Seed from roots + all surviving young/local objects that may reference pre-TAMS old objects.
    (when roots (map-root-references roots mvis))
    (dotimes (i (length regions))
      (let ((r (region-at regions i)))
        (when (or (eq (region-role r) :survivor) (eq (region-role r) :eden) (eq (region-role r) :local))
          (map-region-card-objects rspace r (region-base r) (region-limit r) mvis))))))

(defun g1-start-concurrent-mark (family roots)
  "Start an incremental SATB concurrent mark cycle (piggybacked on a Young pause
through the standard COLLECT lifecycle boundary)."
  (require-protection (collector-domain family) family)
  (when (eq (g1-marking-state family) :idle)
    (setf (slot-value family 'initial-mark-requested) t)
    (unwind-protect
         (collect family roots)
      (setf (slot-value family 'initial-mark-requested) nil)))
  (g1-marking-state family))

(defun g1-rescan-mark-overflow (family full-p)
  (let* ((rspace (g1-space family))
         (model (collector-model family))
         (mvis (slot-value family 'mark-visitor))
         (bits (region-space-next-marks rspace))
         (base (allocator-base rspace))
         (gshift (region-space-grain-shift rspace)))
    (setf (mark-visitor-full-p mvis) full-p
          (slot-value family 'mark-work-overflow) nil)
    (loop for idx = (position 1 bits) then (position 1 bits :start (1+ idx))
          while idx do
      (let ((addr (+ base (ash idx gshift))))
        (when (region-start-p rspace addr)
          (scan-object mvis (reference-at model addr)))))))

(defun g1-mark-step (family &key (budget 256))
  "Advance active SATB concurrent marking by up to BUDGET objects.
Safe to interleave with mutator execution and Young pauses. Returns remaining work count."
  (unless (eq (g1-marking-state family) :marking)
    (return-from g1-mark-step 0))
  (let ((model (collector-model family))
        (mvis (slot-value family 'mark-visitor))
        (steps 0))
    (declare (type fixnum steps budget))
    (setf (mark-visitor-full-p mvis) nil)
    (g1-drain-satb-into-mark-work family)
    (loop while (< steps budget) do
      (multiple-value-bind (addr ok) (g1-mark-pop family)
        (unless ok
          (if (slot-value family 'mark-work-overflow)
              (g1-rescan-mark-overflow family nil)
              (return)))
        (when ok
          (when (region-start-p (g1-space family) addr)
            (scan-object mvis (reference-at model addr)))
          (incf steps))))
    (if (slot-value family 'mark-work-overflow)
        (max 1 (g1-mark-remaining family))
        (g1-mark-remaining family))))

(defun g1-remark-body (family roots)
  (g1-refine-cards family)
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (model (collector-model family))
         (barrier (g1-barrier-of family))
         (mvis (slot-value family 'mark-visitor))
         (reclaimed 0))
    (setf (mark-visitor-full-p mvis) nil
          (slot-value family 'remark-reclaimed) 0)
    ;; Re-scan roots + all SATB entries + any young/local regions to close SATB graph.
    (map-root-references roots mvis)
    (let ((conds (g1-conditionals family)))
      (when conds
        (let* ((conds (the conditional-registry conds))
               (pt (conditional-pending-targets conds))
               (ps (conditional-pending-support conds))
               (pn (conditional-pending-count conds))
               (ft (conditional-fin-targets conds))
               (fs (conditional-fin-support conds))
               (fa (conditional-fin-active conds))
               (fn (conditional-fin-count conds)))
          (declare (type (simple-array (unsigned-byte 64) (*)) pt ps ft fs)
                   (type simple-bit-vector fa) (type fixnum pn fn))
          (dotimes (i pn)
            (multiple-value-bind (addr ptr) (reference-address model (aref pt i))
              (when ptr (g1-concurrent-mark-address family addr)))
            (multiple-value-bind (saddr sptr) (reference-address model (aref ps i))
              (when sptr (g1-concurrent-mark-address family saddr))))
          (dotimes (i fn)
            (when (= 1 (sbit fa i))
              (multiple-value-bind (addr ptr) (reference-address model (aref ft i))
                (when ptr (g1-concurrent-mark-address family addr)))
              (multiple-value-bind (saddr sptr) (reference-address model (aref fs i))
                (when sptr (g1-concurrent-mark-address family saddr))))))))
    (dotimes (i (length regions))
      (let ((r (svref regions i)))
        (when (or (eq (region-role r) :eden) (eq (region-role r) :survivor) (eq (region-role r) :local))
          (map-region-card-objects rspace r (region-base r) (region-limit r) mvis))))
    (loop
      (g1-drain-satb-into-mark-work family)
      (loop
        (multiple-value-bind (addr ok) (g1-mark-pop family)
          (unless ok (return))
          (when (region-start-p rspace addr)
            (scan-object mvis (reference-at model addr)))))
      (if (slot-value family 'mark-work-overflow)
          (g1-rescan-mark-overflow family nil)
          (when (zerop (g1-barrier-satb-count barrier))
            (return))))
    ;; Ephemeron fixed-point for concurrent mark before Cleanup reclaims completely dead regions.
    (let ((conds (g1-conditionals family)))
      (when conds
        (let* ((conds (the conditional-registry conds))
               (ek (conditional-eph-keys conds))
               (ev (conditional-eph-vals conds))
               (ea (conditional-eph-active conds))
               (en (conditional-eph-count conds)))
          (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                   (type simple-bit-vector ea) (type fixnum en))
          (loop
            (let ((marked-any nil))
              (dotimes (i en)
                (when (= 1 (sbit ea i))
                  (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
                    (when (or (not kptr)
                              (and (<= (allocator-base rspace) kaddr) (< kaddr (allocator-limit rspace))
                                   (let ((kr (region-of rspace kaddr)))
                                     (or (>= kaddr (region-tams kr)) (next-mark-bit-p rspace kaddr)))))
                      (multiple-value-bind (vaddr vptr) (reference-address model (aref ev i))
                        (when (and vptr (<= (allocator-base rspace) vaddr) (< vaddr (allocator-limit rspace))
                                   (< vaddr (region-tams (region-of rspace vaddr)))
                                   (not (next-mark-bit-p rspace vaddr)))
                          (g1-concurrent-mark-address family vaddr)
                          (setf marked-any t)))))))
              (unless marked-any (return))
              (loop
                (loop
                  (multiple-value-bind (addr ok) (g1-mark-pop family)
                    (unless ok (return))
                    (when (region-start-p rspace addr)
                      (scan-object mvis (reference-at model addr)))))
                (if (slot-value family 'mark-work-overflow)
                    (g1-rescan-mark-overflow family nil)
                    (return))))))))
    ;; Finalize mark cycle under collection-mutation lifecycle: turn off SATB, swap bitmaps, Cleanup!
    (begin-collection-mutation family)
    (setf (g1-barrier-marking-active-p barrier) nil
          (g1-marking-state family) :idle)
    (swap-region-mark-bitmaps rspace)
    (incf (slot-value family 'mark-cycles))
    (let ((mixed-candidates nil)
          (rsize (region-space-size rspace))
          (live-cap (floor (* (region-space-size rspace) (slot-value family 'mixed-live-percent)) 100)))
      (dotimes (i (length regions))
        (let* ((r (svref regions i))
               (role (region-role r)))
          (when (or (eq role :old) (eq role :humongous-start))
            (let* ((above-tams (- (region-cursor r) (region-tams r)))
                   (total-live (+ (region-marked-bytes r) (max 0 above-tams))))
              (setf (region-prev-tams r) (region-tams r)
                    (region-live-bytes r) total-live)
              (cond
                ;; Completely dead region (zero marked + zero allocated above TAMS): reclaim now!
                ((and (zerop total-live) (not (eq r (g1-current-old family))))
                 (when (eq role :humongous-start)
                   (incf (slot-value family 'humongous-reclaimed)))
                 (release-region rspace r)
                 (incf reclaimed))
                ((and (eq role :old)
                      (not (eq r (g1-current-old family)))
                      (< total-live live-cap)
                      (< total-live rsize))
                 (setf mixed-candidates t)))))))
      (when (plusp reclaimed)
        (g1-clear-freed-region-conditionals family))
      (setf (g1-mixed-pending-p family) mixed-candidates
            (slot-value family 'remark-reclaimed) reclaimed))))

(defun g1-remark (family roots)
  "STW Remark + Cleanup: drain SATB buffers, close mark graph, swap mark bitmaps,
reclaim dead old/humongous regions, and arm Mixed evacuation if garbage exists."
  (require-protection (collector-domain family) family)
  (unless (eq (g1-marking-state family) :marking)
    (return-from g1-remark 0))
  (run-collection family roots #'g1-remark-body)
  (slot-value family 'remark-reclaimed))

;;; 7. Young & Mixed Evacuation Pause (CSet Selection + Evacuation Failure Pinning)
(defun g1-alloc-evac-target (family bytes to-old-p)
  "Reserve evacuation target in Survivor or Old region. Returns (VALUES addr region) or (NIL NIL)."
  (let ((rspace (g1-space family)))
    (if to-old-p
        (let ((old (g1-current-old family)))
          (when old
            (let ((old (the heap-region old)))
              (when (and (not (region-in-cset-p old)) (<= bytes (region-bump-available old)))
                (multiple-value-bind (addr ok) (region-reserve rspace old bytes)
                  (when ok
                    (incf (region-live-bytes old) bytes)
                    (return-from g1-alloc-evac-target (values addr old)))))))
          (let ((fresh (%acquire-free-region rspace :old nil)))
            (when fresh
              (let ((fresh (the heap-region fresh)))
                (setf (g1-current-old family) fresh)
                (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                  (when ok
                    (incf (region-live-bytes fresh) bytes)
                    (return-from g1-alloc-evac-target (values addr fresh))))))))
        (progn
          (let ((surv (g1-current-survivor family)))
            (when surv
              (let ((surv (the heap-region surv)))
                (when (and (not (region-in-cset-p surv)) (<= bytes (region-bump-available surv)))
                  (multiple-value-bind (addr ok) (region-reserve rspace surv bytes)
                    (when ok (return-from g1-alloc-evac-target (values addr surv)))))))
            (let ((fresh (%acquire-free-region rspace :survivor nil)))
              (when fresh
                (let ((fresh (the heap-region fresh)))
                  (setf (g1-current-survivor family) fresh)
                  (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                    (when ok (return-from g1-alloc-evac-target (values addr fresh))))))))
          ;; Survivor failed -> fall back to promoting to Old!
          (return-from g1-alloc-evac-target (g1-alloc-evac-target family bytes t))))
    (values nil nil)))

(defun g1-select-cset (family allow-mixed)
  "Select CSet: all :EDEN + :SURVIVOR regions, plus highest-garbage :OLD regions when ALLOW-MIXED."
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (scratch (slot-value family 'cset-scratch))
         (cand-count 0)
         (cset-count 0)
         (mixed-count 0)
         (live-cap (floor (* (region-space-size rspace) (slot-value family 'mixed-live-percent)) 100))
         (budget (slot-value family 'pause-budget-bytes))
         (planned-bytes 0))
    (declare (type simple-vector regions scratch) (type fixnum cand-count cset-count mixed-count))
    (setf (g1-current-eden family) nil
          (g1-current-survivor family) nil)
    (dotimes (i (length regions))
      (let* ((r (region-at regions i))
             (role (region-role r)))
        (setf (region-in-cset-p r) nil
              (region-evac-failed-p r) nil)
        (cond
          ((or (eq role :eden) (eq role :survivor))
           (setf (region-in-cset-p r) t)
           (incf cset-count)
           (incf planned-bytes (- (region-cursor r) (region-base r))))
          ((and allow-mixed
                (eq role :old)
                (not (eq r (g1-current-old family)))
                (< (region-live-bytes r) live-cap))
           (setf (svref scratch cand-count) r)
           (incf cand-count)))))
    (when allow-mixed
      ;; Zero-consing in-place insertion sort maximizing reclaimable/effort (exact integer cross-mul)!
      (let ((rsize (region-space-size rspace)))
        (flet ((region-better-p (a b)
                 (let* ((recl-a (max 0 (- rsize (region-live-bytes a))))
                        (recl-b (max 0 (- rsize (region-live-bytes b))))
                        (rset-a (if (region-rset-coarse-p a) (region-space-count rspace)
                                    (slot-value a 'clamsara.regions::rset-sparse-count)))
                        (rset-b (if (region-rset-coarse-p b) (region-space-count rspace)
                                    (slot-value b 'clamsara.regions::rset-sparse-count)))
                        (eff-a (max 1 (+ (region-live-bytes a) (ash rset-a 6))))
                        (eff-b (max 1 (+ (region-live-bytes b) (ash rset-b 6)))))
                   (> (* recl-a eff-b) (* recl-b eff-a)))))
          (loop for i from 1 below cand-count do
            (let* ((key (region-at scratch i))
                   (j (1- i)))
              (loop while (and (>= j 0) (region-better-p key (region-at scratch j))) do
                (setf (svref scratch (1+ j)) (svref scratch j))
                (decf j))
              (setf (svref scratch (1+ j)) key)))))
      (let ((max-old (slot-value family 'mixed-cset-max)))
        (dotimes (i cand-count)
          (when (>= mixed-count max-old) (return))
          (let ((r (region-at scratch i)))
            (when (and (plusp budget) (plusp mixed-count)
                       (> (+ planned-bytes (region-live-bytes r)) budget))
              (return))
            (setf (region-in-cset-p r) t)
            (incf mixed-count)
            (incf cset-count)
            (incf planned-bytes (region-live-bytes r)))))
      ;; Clear scratch references and disarm mixed-pending once no candidates remain.
      (dotimes (i cand-count)
        (setf (svref scratch i) nil))
      (when (<= cand-count mixed-count)
        (setf (g1-mixed-pending-p family) nil)))
    (values cset-count mixed-count)))

(defmethod trace-reference ((family g1-collector) value)
  (let* ((model (collector-model family))
         (rspace (g1-space family)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (unless (and pointer
                   (<= (allocator-base rspace) address)
                   (< address (allocator-limit rspace)))
        (return-from trace-reference value))
      (let* ((region (region-of rspace address))
             (role (region-role region)))
        ;; Record humongous reference for sound eager humongous reclamation.
        (when (eq role :humongous-start)
          (setf (sbit (slot-value family 'humongous-referenced) (region-index region)) 1))
        ;; If SATB marking is active and we see a pre-TAMS old/humongous object, enqueue it.
        (when (and (eq (g1-marking-state family) :marking)
                   (not (region-in-cset-p region))
                   (or (eq role :old) (eq role :humongous-start))
                   (< address (region-tams region)))
          (g1-concurrent-mark-address family address))
        ;; Outside CSet -> keep stationary.
        (unless (region-in-cset-p region)
          (return-from trace-reference value))
        ;; Validate that CSet reference points to an actual allocated start!
        (unless (region-start-p rspace address)
          (error 'clamsara-error :message "Invalid non-start reference inside G1 collection set"))
        ;; Inside CSet: already forwarded?
        (multiple-value-bind (target forwarded) (forwarded-address model value)
          (when forwarded
            (return-from trace-reference (rebuild-reference model value target))))
        ;; Already pinned by evacuation failure in this pause?
        (let ((gidx (grain-index-of rspace address)))
          (when (and (slot-value family 'evac-failed-any)
                     (= 1 (sbit (slot-value family 'evac-failed-bits) gidx)))
            (return-from trace-reference value))
          ;; Try evacuating if permitted.
          (let* ((span (object-span model value))
                 (to-old (or (eq role :old)
                             (and (eq role :survivor)
                                  (>= (1+ (region-age region))
                                      (slot-value family 'tenuring-threshold))))))
            (if (evacuation-permitted-p model value)
                (multiple-value-bind (dest dest-region) (g1-alloc-evac-target family span to-old)
                  (if dest
                      (let ((dest-region (the heap-region dest-region)))
                        (begin-collection-mutation family)
                        (copy-object model value dest)
                        (multiple-value-bind (winner won)
                            (try-install-forwarding model value dest)
                          (if won
                              (progn
                                (when (and (eq (region-role dest-region) :survivor)
                                           (eq role :survivor))
                                  (setf (region-age dest-region)
                                        (max (region-age dest-region) (1+ (region-age region)))))
                                (when (and (eq (region-role dest-region) :survivor)
                                           (eq role :eden))
                                  (setf (region-age dest-region) (max (region-age dest-region) 1)))
                                (g1-evac-push family dest)
                                (rebuild-reference model value dest))
                              ;; Lost evacuation race: undo speculative destination reservation!
                              (progn
                                (region-clear-start rspace dest-region dest)
                                (when (eq (region-role dest-region) :old)
                                  (decf (region-live-bytes dest-region) span))
                                (when (= (region-cursor dest-region) (+ dest span))
                                  (decf (region-cursor dest-region) span))
                                (rebuild-reference model value winner)))))
                      ;; Evacuation failure: pin in place cleanly!
                      (progn
                        (begin-collection-mutation family)
                        (setf (region-evac-failed-p region) t
                              (slot-value family 'evac-failed-any) t
                              (sbit (slot-value family 'evac-failed-bits) gidx) 1)
                        (incf (slot-value family 'evac-failures))
                        (g1-evac-push family address)
                        value)))
                ;; Explicitly pinned object in CSet: retain in place cleanly!
                (progn
                  (begin-collection-mutation family)
                  (setf (region-evac-failed-p region) t
                        (slot-value family 'evac-failed-any) t
                        (sbit (slot-value family 'evac-failed-bits) gidx) 1)
                  (g1-evac-push family address)
                  value))))))))

(defmethod visit-reference ((family g1-collector) owner location)
  (let* ((old (load-reference owner location))
         (new (trace-reference family old)))
    (unless (eql old new)
      (begin-collection-mutation family)
      (store-reference owner location new))
    ;; Maintain G1 cross-region RSet for repaired edges stored inside heap objects!
    (let ((src-region (slot-value family 'scanning-region)))
      (when src-region
        (let ((model (collector-model family)))
          (multiple-value-bind (dst-addr ptr) (reference-address model new)
            (when ptr
              (g1-record-cross-region-edge (g1-space family)
                                           (reference-location-address model location)
                                           dst-addr))))))
    new))

(defmethod scan-object ((family g1-collector) reference)
  (let* ((model (collector-model family))
         (rspace (g1-space family))
         (prev (slot-value family 'scanning-region)))
    (multiple-value-bind (addr ptr) (reference-address model reference)
      (setf (slot-value family 'scanning-region)
            (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
              (region-of rspace addr))))
    (multiple-value-prog1 (map-object-references model reference family)
      (setf (slot-value family 'scanning-region) prev))))

(defun g1-scan-evac-failed-region (family region)
  "Scan ONLY pinned evacuation-failed objects in REGION (never forwarded tombstones or dead starts)."
  (let* ((rspace (g1-space family))
         (model (collector-model family))
         (failed-bits (slot-value family 'evac-failed-bits))
         (rbase (region-base region))
         (gshift (region-space-grain-shift rspace))
         (start-gidx (ash (- rbase (allocator-base rspace)) (- gshift)))
         (end-gidx (ash (- (region-limit region) (allocator-base rspace)) (- gshift))))
    (declare (type simple-bit-vector failed-bits) (type fixnum gshift start-gidx end-gidx))
    (loop for gidx = (position 1 failed-bits :start start-gidx :end end-gidx)
            then (position 1 failed-bits :start (1+ gidx) :end end-gidx)
          while gidx do
      (let ((addr (+ rbase (ash (- gidx start-gidx) gshift))))
        (scan-object family (reference-at model addr))))))

(defun g1-drain-evac-work (family)
  (let ((model (collector-model family))
        (rspace (g1-space family)))
    (loop
      (loop
        (multiple-value-bind (addr ok) (g1-evac-pop family)
          (unless ok (return))
          (scan-object family (reference-at model addr))))
      (unless (slot-value family 'evac-work-overflow)
        (return))
      ;; Overflow safety: scan all non-CSet survivor/old targets and ONLY evac-failed
      ;; pinned objects in failed CSet regions, then repeat until fully drained.
      (setf (slot-value family 'evac-work-overflow) nil)
      (let ((regions (region-space-regions rspace)))
        (dotimes (i (length regions))
          (let ((r (region-at regions i)))
            (cond
              ((and (not (region-in-cset-p r))
                    (or (eq (region-role r) :survivor) (eq (region-role r) :old)))
               (map-region-card-objects rspace r (region-base r) (region-limit r) family))
              ((region-evac-failed-p r)
               (g1-scan-evac-failed-region family r)))))))))

(defun g1-finalize-evac-failed-region (family region)
  "Retain only evacuation-failed pinned objects in REGION, convert to :OLD, clear dead starts."
  (let* ((rspace (g1-space family))
         (starts (region-starts region))
         (failed-bits (slot-value family 'evac-failed-bits))
         (rbase (region-base region))
         (gshift (region-space-grain-shift rspace))
         (base-gidx (ash (- rbase (allocator-base rspace)) (- gshift)))
         (model (collector-model family))
         (live-bytes 0))
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (let ((gidx (+ base-gidx idx))
            (addr (+ rbase (ash idx gshift))))
        (if (= 1 (sbit failed-bits gidx))
            (progn
              (setf (sbit failed-bits gidx) 0)
              (incf live-bytes (object-span model (reference-at model addr))))
            (region-clear-start rspace region addr))))
    (setf (region-role region) :old
          (region-in-cset-p region) nil
          (region-evac-failed-p region) nil
          (region-live-bytes region) live-bytes
          (region-tams region) (region-base region))
    ;; Rebuild outgoing RSets from retained pinned objects.
    (map-region-card-objects rspace region (region-base region) (region-limit region)
                             (slot-value family 'rset-builder))))

(defun g1-clear-freed-region-conditionals (family)
  "Clear any weak cell or ephemeron pointing into a :FREE region after region reclamation."
  (let ((conds (g1-conditionals family)))
    (when conds
      (let* ((conds (the conditional-registry conds))
             (rspace (g1-space family))
             (model (collector-model family))
             (nw (conditional-nil-word conds))
             (wt (conditional-weak-targets conds))
             (wa (conditional-weak-active conds))
             (wn (conditional-weak-count conds))
             (ek (conditional-eph-keys conds))
             (ev (conditional-eph-vals conds))
             (ea (conditional-eph-active conds))
             (en (conditional-eph-count conds)))
        (declare (type (simple-array (unsigned-byte 64) (*)) wt ek ev)
                 (type simple-bit-vector wa ea) (type fixnum wn en))
        (dotimes (i wn)
          (when (= 1 (sbit wa i))
            (multiple-value-bind (addr ptr) (reference-address model (aref wt i))
              (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace))
                         (eq (region-role (region-of rspace addr)) :free))
                (setf (sbit wa i) 0 (aref wt i) nw)))))
        (dotimes (i en)
          (when (= 1 (sbit ea i))
            (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
              (when (and kptr (<= (allocator-base rspace) kaddr) (< kaddr (allocator-limit rspace))
                         (eq (region-role (region-of rspace kaddr)) :free))
                (setf (sbit ea i) 0 (aref ek i) nw (aref ev i) nw))))))))
  (values))

(defun g1-word-alive-in-pause-p (family rspace model ebits word)
  "True iff WORD survived the current G1 CSet evacuation (non-heap, outside CSet, forwarded,
or pinned in EVAC-FAILED-BITS)."
  (multiple-value-bind (addr ptr) (reference-address model word)
    (unless (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
      (return-from g1-word-alive-in-pause-p t))
    (let ((r (region-of rspace addr)))
      (unless (region-in-cset-p r)
        (return-from g1-word-alive-in-pause-p t))
      (multiple-value-bind (target fwd) (forwarded-address model word)
        (declare (ignore target))
        (when fwd (return-from g1-word-alive-in-pause-p t)))
      (and (slot-value family 'evac-failed-any)
           (= 1 (sbit ebits (grain-index-of rspace addr)))))))

(defun g1-eager-reclaim-humongous (family)
  "Reclaim unreachable, RSet-empty humongous objects right at the end of a Young/Mixed pause."
  (unless (eq (g1-marking-state family) :idle)
    (return-from g1-eager-reclaim-humongous 0))
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (model (collector-model family))
         (href (slot-value family 'humongous-referenced))
         (reclaimed 0))
    ;; Keep humongous regions referenced by pending finalizers, active finalizers, or live ephemeron values!
    (let ((conds (g1-conditionals family)))
      (when conds
        (let* ((conds (the conditional-registry conds))
               (pt (conditional-pending-targets conds)) (pn (conditional-pending-count conds))
               (ft (conditional-fin-targets conds)) (fa (conditional-fin-active conds)) (fn (conditional-fin-count conds))
               (ev (conditional-eph-vals conds)) (ea (conditional-eph-active conds)) (en (conditional-eph-count conds)))
          (declare (type (simple-array (unsigned-byte 64) (*)) pt ft ev)
                   (type simple-bit-vector fa ea) (type fixnum pn fn en))
          (dotimes (i pn)
            (multiple-value-bind (addr ptr) (reference-address model (aref pt i))
              (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
                (let ((r (region-of rspace addr)))
                  (when (eq (region-role r) :humongous-start) (setf (sbit href (region-index r)) 1))))))
          (dotimes (i fn)
            (when (= 1 (sbit fa i))
              (multiple-value-bind (addr ptr) (reference-address model (aref ft i))
                (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
                  (let ((r (region-of rspace addr)))
                    (when (eq (region-role r) :humongous-start) (setf (sbit href (region-index r)) 1)))))))
          (dotimes (i en)
            (when (= 1 (sbit ea i))
              (multiple-value-bind (addr ptr) (reference-address model (aref ev i))
                (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
                  (let ((r (region-of rspace addr)))
                    (when (eq (region-role r) :humongous-start) (setf (sbit href (region-index r)) 1))))))))))
    (dotimes (i (length regions))
      (let ((r (region-at regions i)))
        (when (and (eq (region-role r) :humongous-start)
                   (zerop (sbit href i))
                   (region-rset-empty-p r))
          (release-region rspace r)
          (incf (slot-value family 'humongous-reclaimed))
          (incf reclaimed))))
    (when (plusp reclaimed)
      (g1-clear-freed-region-conditionals family))
    reclaimed))

(defun %g1-evacuate-pause (family roots initial-mark)
  ;; Drain any deferred dirty cards into target RSets before selecting/scanning CSet!
  (g1-refine-cards family)
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (allow-mixed (and (not initial-mark)
                           (eq (g1-marking-state family) :idle)
                           (g1-mixed-pending-p family))))
    (setf (slot-value family 'evac-work-count) 0
          (slot-value family 'evac-work-overflow) nil
          (slot-value family 'evac-failed-any) nil
          (slot-value family 'scanning-region) nil)
    (fill (slot-value family 'humongous-referenced) 0)
    (multiple-value-bind (cset-count mixed-count) (g1-select-cset family allow-mixed)
      (when (zerop cset-count)
        ;; Even if no Eden/Survivor/Old CSet regions exist, scan roots to populate
        ;; humongous-referenced, eagerly reclaim dead humongous objects, and check IHOP!
        (map-root-references roots family)
        (begin-collection-mutation family)
        (g1-eager-reclaim-humongous family)
        (when (and (eq (g1-marking-state family) :idle)
                   (or initial-mark
                       (>= (g1-old-occupancy-percent rspace) (slot-value family 'ihop-percent))))
          (g1-begin-mark-snapshot family roots))
        (return-from %g1-evacuate-pause (values)))
      ;; 1. Scan external roots.
      (map-root-references roots family)
      ;; 2. Scan incoming RSets of every CSet region (non-CSet sources only).
      (dotimes (i (length regions))
        (let ((r (region-at regions i)))
          (when (region-in-cset-p r)
            (map-region-rset-objects rspace r family))))
      ;; 3. Drain copied destinations transitively.
      (g1-drain-evac-work family)
      ;; 3b. Stratified conditional resolution (matching RESOLVE-CONDITIONALS L vs S):
      ;;     1. Pending finalizers (targets + support) & active fin-support as strong roots.
      ;;     2. Ephemeron fixed-point (Phase A -> L).
      ;;     3. :WEAK-BEFORE-FINALIZER weak clearing against L.
      ;;     4. CSet finalizer resurrection (preserving support) -> drain -> ephemeron fixed-point (S).
      ;;     5. :WEAK-AFTER-FINALIZER weak clearing & dead ephemeron clearing against S.
      ;;     6. Forwarding repair across all conditional tables.
      (let ((conds (g1-conditionals family)))
        (when conds
          (let ((conds (the conditional-registry conds))
                (model (collector-model family))
                (ebits (slot-value family 'evac-failed-bits))
                (nw (conditional-nil-word (the conditional-registry conds))))
            (declare (type simple-bit-vector ebits))
            ;; 1. Keep pending finalizers (targets + support) & active fin-support alive & evacuated.
            (let ((pt (conditional-pending-targets conds))
                  (ps (conditional-pending-support conds))
                  (pn (conditional-pending-count conds)))
              (declare (type (simple-array (unsigned-byte 64) (*)) pt ps) (type fixnum pn))
              (dotimes (i pn)
                (setf (aref pt i) (trace-reference family (aref pt i))
                      (aref ps i) (trace-reference family (aref ps i)))))
            (let ((fs (conditional-fin-support conds))
                  (fa (conditional-fin-active conds))
                  (fn (conditional-fin-count conds)))
              (declare (type (simple-array (unsigned-byte 64) (*)) fs)
                       (type simple-bit-vector fa) (type fixnum fn))
              (dotimes (i fn)
                (when (= 1 (sbit fa i))
                  (setf (aref fs i) (trace-reference family (aref fs i))))))
            (g1-drain-evac-work family)
            ;; 2. Ephemeron fixed-point (Phase A -> L).
            (let ((ek (conditional-eph-keys conds))
                  (ev (conditional-eph-vals conds))
                  (ea (conditional-eph-active conds))
                  (en (conditional-eph-count conds)))
              (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                       (type simple-bit-vector ea) (type fixnum en))
              (loop
                (let ((traced-any nil))
                  (dotimes (i en)
                    (when (and (= 1 (sbit ea i))
                               (g1-word-alive-in-pause-p family rspace model ebits (aref ek i))
                               (not (g1-word-alive-in-pause-p family rspace model ebits (aref ev i))))
                      (setf (aref ev i) (trace-reference family (aref ev i))
                            traced-any t)))
                  (unless traced-any (return))
                  (g1-drain-evac-work family))))
            ;; 3. Policy :WEAK-BEFORE-FINALIZER clears dead weaks against L now.
            (when (eq (conditional-weak-policy conds) :weak-before-finalizer)
              (let ((wt (conditional-weak-targets conds))
                    (wa (conditional-weak-active conds))
                    (wn (conditional-weak-count conds)))
                (declare (type (simple-array (unsigned-byte 64) (*)) wt)
                         (type simple-bit-vector wa) (type fixnum wn))
                (dotimes (i wn)
                  (when (and (= 1 (sbit wa i))
                             (not (g1-word-alive-in-pause-p family rspace model ebits (aref wt i))))
                    (setf (sbit wa i) 0 (aref wt i) nw)))))
            ;; 4. Resurrect unreachable CSet finalizer targets (preserving support) & re-close ephemerons -> S!
            (let ((ft (conditional-fin-targets conds))
                  (fg (conditional-fin-tags conds))
                  (fs (conditional-fin-support conds))
                  (fa (conditional-fin-active conds))
                  (fn (conditional-fin-count conds))
                  (resurrected nil))
              (declare (type (simple-array (unsigned-byte 64) (*)) ft fg fs)
                       (type simple-bit-vector fa) (type fixnum fn))
              (dotimes (i fn)
                (when (and (= 1 (sbit fa i))
                           (not (g1-word-alive-in-pause-p family rspace model ebits (aref ft i))))
                  (let ((moved (trace-reference family (aref ft i)))
                        (sw (aref fs i)))
                    (setf (sbit fa i) 0 (aref ft i) nw (aref fs i) nw)
                    (queue-pending-finalizer conds moved (aref fg i) sw)
                    (setf resurrected t))))
              (when resurrected
                (g1-drain-evac-work family)
                (let ((ek (conditional-eph-keys conds))
                      (ev (conditional-eph-vals conds))
                      (ea (conditional-eph-active conds))
                      (en (conditional-eph-count conds)))
                  (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                           (type simple-bit-vector ea) (type fixnum en))
                  (loop
                    (let ((traced-any nil))
                      (dotimes (i en)
                        (when (and (= 1 (sbit ea i))
                                   (g1-word-alive-in-pause-p family rspace model ebits (aref ek i))
                                   (not (g1-word-alive-in-pause-p family rspace model ebits (aref ev i))))
                          (setf (aref ev i) (trace-reference family (aref ev i))
                                traced-any t)))
                      (unless traced-any (return))
                      (g1-drain-evac-work family))))))
            ;; 5. Policy :WEAK-AFTER-FINALIZER clears dead weaks against S; clear dead ephemerons against S.
            (when (eq (conditional-weak-policy conds) :weak-after-finalizer)
              (let ((wt (conditional-weak-targets conds))
                    (wa (conditional-weak-active conds))
                    (wn (conditional-weak-count conds)))
                (declare (type (simple-array (unsigned-byte 64) (*)) wt)
                         (type simple-bit-vector wa) (type fixnum wn))
                (dotimes (i wn)
                  (when (and (= 1 (sbit wa i))
                             (not (g1-word-alive-in-pause-p family rspace model ebits (aref wt i))))
                    (setf (sbit wa i) 0 (aref wt i) nw)))))
            (let ((ek (conditional-eph-keys conds))
                  (ev (conditional-eph-vals conds))
                  (ea (conditional-eph-active conds))
                  (en (conditional-eph-count conds)))
              (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                       (type simple-bit-vector ea) (type fixnum en))
              (dotimes (i en)
                (when (and (= 1 (sbit ea i))
                           (not (g1-word-alive-in-pause-p family rspace model ebits (aref ek i))))
                  (setf (sbit ea i) 0 (aref ek i) nw (aref ev i) nw))))
            ;; 6. Repair all forwarded words across weak/ephemeron/finalizer/pending tables.
            (conditionals-repair-forwarded conds model))))
      ;; 4. Retire emptied CSet regions (or finalize evac-failed pinned regions).
      (begin-collection-mutation family)
      (dotimes (i (length regions))
        (let ((r (region-at regions i)))
          (when (region-in-cset-p r)
            (if (region-evac-failed-p r)
                (g1-finalize-evac-failed-region family r)
                (release-region rspace r)))))
      ;; Clear any stale failed-bits if evac-failed-any was set.
      (when (slot-value family 'evac-failed-any)
        (fill (slot-value family 'evac-failed-bits) 0)
        (setf (slot-value family 'evac-failed-any) nil))
      ;; 5. Eagerly reclaim unreferenced humongous regions.
      (g1-eager-reclaim-humongous family)
      ;; 6. Bookkeeping & IHOP Initial-Mark trigger.
      (if (plusp mixed-count)
          (incf (slot-value family 'mixed-pauses))
          (incf (slot-value family 'young-pauses)))
      (when (and (eq (g1-marking-state family) :idle)
                 (or initial-mark
                     (>= (g1-old-occupancy-percent rspace) (slot-value family 'ihop-percent))))
        (g1-begin-mark-snapshot family roots)))))

(defun g1-evacuate-pause (family roots &key initial-mark)
  (%g1-evacuate-pause family roots initial-mark))

;;; 8. Standard CLAMSARA Collector Entry Points (COLLECT = Young/Mixed, COLLECT-MAJOR = Full GC)
(defmethod collect-body ((family g1-collector) roots)
  (let ((im (slot-value family 'initial-mark-requested)))
    (setf (slot-value family 'initial-mark-requested) nil)
    (%g1-evacuate-pause family roots im)))

(defgeneric g1-full-gc-region-survived (family region)
  (:documentation "Finalize a non-empty non-humongous region surviving Full GC mark+sweep.
Default G1 promotes surviving regions to :OLD; Iso+G1 specializes this to preserve
purely private :LOCAL actor regions."))

(defmethod g1-full-gc-region-survived ((family g1-collector) region)
  (setf (region-role region) :old
        (region-live-bytes region) (region-marked-bytes region)))

(defmethod collect-major-body ((family g1-collector) roots)
  "Full STW G1 collection: precise full mark, reclaim dead humongous/empty regions,
compact live objects into fresh :OLD regions when space permits, and rebuild all RSets."
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (model (collector-model family))
         (barrier (g1-barrier-of family))
         (mvis (slot-value family 'mark-visitor))
         (scratch (slot-value family 'cset-scratch)))
    (declare (type simple-vector regions scratch))
    ;; Abort any in-progress concurrent mark cleanly and discard stale dirty cards (Full GC rebuilds RSets).
    (setf (g1-barrier-marking-active-p barrier) nil
          (g1-barrier-satb-count barrier) 0
          (g1-barrier-dirty-queue-count barrier) 0
          (g1-marking-state family) :idle
          (g1-mixed-pending-p family) nil
          (g1-current-eden family) nil
          (g1-current-survivor family) nil
          (g1-current-old family) nil
          (slot-value family 'mark-work-overflow) nil)
    (let ((dc (g1-barrier-dirty-cards barrier)))
      (when (eq (stratum-phase dc) :open) (seal-stratum dc))
      (stratum-clear dc))
    (reset-pending (g1-mark-pool family))
    (clear-next-marks rspace)
    (dotimes (i (length regions))
      (setf (region-marked-bytes (svref regions i)) 0
            (region-in-cset-p (svref regions i)) nil
            (region-evac-failed-p (svref regions i)) nil))
    ;; 1. Complete precise full mark over ALL regions.
    (setf (mark-visitor-full-p mvis) t)
    (map-root-references roots mvis)
    (let ((conds (g1-conditionals family)))
      ;; Seed pending finalizers (targets + support) & active fin-support as strong roots!
      (when conds
        (let* ((conds (the conditional-registry conds))
               (pt (conditional-pending-targets conds))
               (ps (conditional-pending-support conds))
               (pn (conditional-pending-count conds))
               (fs (conditional-fin-support conds))
               (fa (conditional-fin-active conds))
               (fn (conditional-fin-count conds)))
          (declare (type (simple-array (unsigned-byte 64) (*)) pt ps fs)
                   (type simple-bit-vector fa) (type fixnum pn fn))
          (dotimes (i pn)
            (multiple-value-bind (addr ptr) (reference-address model (aref pt i))
              (when ptr (g1-full-mark-address family addr)))
            (multiple-value-bind (saddr sptr) (reference-address model (aref ps i))
              (when sptr (g1-full-mark-address family saddr))))
          (dotimes (i fn)
            (when (= 1 (sbit fa i))
              (multiple-value-bind (saddr sptr) (reference-address model (aref fs i))
                (when sptr (g1-full-mark-address family saddr))))))))
    (loop
      (loop
        (multiple-value-bind (addr ok) (g1-mark-pop family)
          (unless ok (return))
          (when (region-start-p rspace addr)
            (scan-object mvis (reference-at model addr)))))
      (if (slot-value family 'mark-work-overflow)
          (g1-rescan-mark-overflow family t)
          (return)))
    ;; 1b. Stratified conditional liveness (L vs S weak policy + post-resurrection ephemerons)!
    (let ((conds (g1-conditionals family)))
      (when conds
        (let* ((conds (the conditional-registry conds))
               (nw (conditional-nil-word conds))
               (ek (conditional-eph-keys conds))
               (ev (conditional-eph-vals conds))
               (ea (conditional-eph-active conds))
               (en (conditional-eph-count conds)))
          (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                   (type simple-bit-vector ea) (type fixnum en))
          ;; Phase A: Hayes 1997 exact ephemeron fixed-point -> L!
          (loop
            (let ((marked-any nil))
              (dotimes (i en)
                (when (= 1 (sbit ea i))
                  (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
                    (when (or (not kptr)
                              (and (<= (allocator-base rspace) kaddr) (< kaddr (allocator-limit rspace))
                                   (next-mark-bit-p rspace kaddr)))
                      (multiple-value-bind (vaddr vptr) (reference-address model (aref ev i))
                        (when (and vptr (<= (allocator-base rspace) vaddr) (< vaddr (allocator-limit rspace))
                                   (not (next-mark-bit-p rspace vaddr)))
                          (g1-full-mark-address family vaddr)
                          (setf marked-any t)))))))
              (unless marked-any (return))
              (loop
                (loop
                  (multiple-value-bind (addr ok) (g1-mark-pop family)
                    (unless ok (return))
                    (when (region-start-p rspace addr)
                      (scan-object mvis (reference-at model addr)))))
                (if (slot-value family 'mark-work-overflow)
                    (g1-rescan-mark-overflow family t)
                    (return)))))
          ;; Policy :WEAK-BEFORE-FINALIZER clears dead weaks against L now.
          (when (eq (conditional-weak-policy conds) :weak-before-finalizer)
            (let ((wt (conditional-weak-targets conds))
                  (wa (conditional-weak-active conds))
                  (wn (conditional-weak-count conds)))
              (declare (type (simple-array (unsigned-byte 64) (*)) wt)
                       (type simple-bit-vector wa) (type fixnum wn))
              (dotimes (i wn)
                (when (= 1 (sbit wa i))
                  (multiple-value-bind (addr ptr) (reference-address model (aref wt i))
                    (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace))
                               (not (next-mark-bit-p rspace addr)))
                      (setf (sbit wa i) 0 (aref wt i) nw)))))))
          ;; Phase B: Resurrect unreachable finalizers (preserving support) & re-close ephemerons -> S!
          (let ((ft (conditional-fin-targets conds))
                (fg (conditional-fin-tags conds))
                (fs (conditional-fin-support conds))
                (fa (conditional-fin-active conds))
                (fn (conditional-fin-count conds))
                (resurrected nil))
            (declare (type (simple-array (unsigned-byte 64) (*)) ft fg fs)
                     (type simple-bit-vector fa) (type fixnum fn))
            (dotimes (i fn)
              (when (= 1 (sbit fa i))
                (multiple-value-bind (faddr fptr) (reference-address model (aref ft i))
                  (when (and fptr (<= (allocator-base rspace) faddr) (< faddr (allocator-limit rspace))
                             (not (next-mark-bit-p rspace faddr)))
                    (let ((tw (aref ft i)) (sw (aref fs i)))
                      (setf (sbit fa i) 0 (aref ft i) nw (aref fs i) nw)
                      (queue-pending-finalizer conds tw (aref fg i) sw)
                      (g1-full-mark-address family faddr)
                      (setf resurrected t))))))
            (when resurrected
              (loop
                (loop
                  (multiple-value-bind (addr ok) (g1-mark-pop family)
                    (unless ok (return))
                    (when (region-start-p rspace addr)
                      (scan-object mvis (reference-at model addr)))))
                (if (slot-value family 'mark-work-overflow)
                    (g1-rescan-mark-overflow family t)
                    (return)))
              (loop
                (let ((marked-any nil))
                  (dotimes (i en)
                    (when (= 1 (sbit ea i))
                      (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
                        (when (or (not kptr)
                                  (and (<= (allocator-base rspace) kaddr) (< kaddr (allocator-limit rspace))
                                       (next-mark-bit-p rspace kaddr)))
                          (multiple-value-bind (vaddr vptr) (reference-address model (aref ev i))
                            (when (and vptr (<= (allocator-base rspace) vaddr) (< vaddr (allocator-limit rspace))
                                       (not (next-mark-bit-p rspace vaddr)))
                              (g1-full-mark-address family vaddr)
                              (setf marked-any t)))))))
                  (unless marked-any (return))
                  (loop
                    (loop
                      (multiple-value-bind (addr ok) (g1-mark-pop family)
                        (unless ok (return))
                        (when (region-start-p rspace addr)
                          (scan-object mvis (reference-at model addr)))))
                    (if (slot-value family 'mark-work-overflow)
                        (g1-rescan-mark-overflow family t)
                        (return)))))))
          ;; Policy :WEAK-AFTER-FINALIZER clears dead weaks against S; clear dead ephemerons against S!
          (when (eq (conditional-weak-policy conds) :weak-after-finalizer)
            (let ((wt (conditional-weak-targets conds))
                  (wa (conditional-weak-active conds))
                  (wn (conditional-weak-count conds)))
              (declare (type (simple-array (unsigned-byte 64) (*)) wt)
                       (type simple-bit-vector wa) (type fixnum wn))
              (dotimes (i wn)
                (when (= 1 (sbit wa i))
                  (multiple-value-bind (addr ptr) (reference-address model (aref wt i))
                    (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace))
                               (not (next-mark-bit-p rspace addr)))
                      (setf (sbit wa i) 0 (aref wt i) nw)))))))
          (dotimes (i en)
            (when (= 1 (sbit ea i))
              (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
                (when (and kptr (<= (allocator-base rspace) kaddr) (< kaddr (allocator-limit rspace))
                           (not (next-mark-bit-p rspace kaddr)))
                  (setf (sbit ea i) 0 (aref ek i) nw (aref ev i) nw))))))))
    (begin-collection-mutation family)
    ;; 2. Sweep dead starts and release completely empty & dead humongous regions!
    (let ((gshift (region-space-grain-shift rspace)))
      (dotimes (i (length regions))
        (let* ((r (svref regions i))
               (role (region-role r)))
          (cond
            ((or (eq role :free) (eq role :humongous-cont)) nil)
            ((eq role :humongous-start)
             (if (next-mark-bit-p rspace (region-base r))
                 (setf (region-live-bytes r) (region-marked-bytes r))
                 (progn
                   (incf (slot-value family 'humongous-reclaimed))
                   (release-region rspace r))))
            (t
             ;; Sweep dead starts in-place first; if 0 survive, free region immediately!
             (let ((starts (region-starts r))
                   (rbase (region-base r)))
               (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                     while idx do
                 (let ((addr (+ rbase (ash idx gshift))))
                   (unless (next-mark-bit-p rspace addr)
                     (region-clear-start rspace r addr)))))
             (if (zerop (region-allocated-objects r))
                 (release-region rspace r)
                 (g1-full-gc-region-survived family r)))))))
    ;; 3. If free regions exist, compact sparse :OLD regions (zero consing via cset-scratch)!
    (when (plusp (region-space-free-count rspace))
      (let ((compact-count 0))
        (declare (type fixnum compact-count))
        (dotimes (i (length regions))
          (let ((r (svref regions i)))
            (when (and (eq (region-role r) :old)
                       (< (region-live-bytes r) (region-space-size rspace)))
              (setf (svref scratch compact-count) r)
              (incf compact-count))))
        (when (plusp compact-count)
          (setf (slot-value family 'evac-work-count) 0
                (slot-value family 'evac-work-overflow) nil
                (slot-value family 'evac-failed-any) nil
                (slot-value family 'scanning-region) nil)
          (dotimes (i compact-count)
            (setf (region-in-cset-p (svref scratch i)) t))
          ;; Full-heap scan + ALL live conditional roots (pending, pending-support, fin-support,
          ;; and live ephemeron values!) to evacuate and repair every edge before releasing regions!
          (map-root-references roots family)
          (let ((conds (g1-conditionals family)))
            (when conds
              (let* ((conds (the conditional-registry conds))
                     (pt (conditional-pending-targets conds))
                     (ps (conditional-pending-support conds))
                     (pn (conditional-pending-count conds))
                     (fs (conditional-fin-support conds))
                     (fa (conditional-fin-active conds))
                     (fn (conditional-fin-count conds))
                     (ev (conditional-eph-vals conds))
                     (ea (conditional-eph-active conds))
                     (en (conditional-eph-count conds)))
                (declare (type (simple-array (unsigned-byte 64) (*)) pt ps fs ev)
                         (type simple-bit-vector fa ea) (type fixnum pn fn en))
                (dotimes (i pn)
                  (setf (aref pt i) (trace-reference family (aref pt i))
                        (aref ps i) (trace-reference family (aref ps i))))
                (dotimes (i fn)
                  (when (= 1 (sbit fa i))
                    (setf (aref fs i) (trace-reference family (aref fs i)))))
                (dotimes (i en)
                  (when (= 1 (sbit ea i))
                    (setf (aref ev i) (trace-reference family (aref ev i))))))))
          (dotimes (i (length regions))
            (let ((r (svref regions i)))
              (unless (or (region-in-cset-p r) (eq (region-role r) :free) (eq (region-role r) :humongous-cont))
                (map-region-card-objects rspace r (region-base r) (region-limit r) family))))
          (g1-drain-evac-work family)
          (let ((conds (g1-conditionals family)))
            (when conds
              (conditionals-repair-forwarded (the conditional-registry conds) model)))
          (dotimes (i compact-count)
            (let ((r (svref scratch i)))
              (setf (svref scratch i) nil)
              (if (region-evac-failed-p r)
                  (g1-finalize-evac-failed-region family r)
                  (release-region rspace r))))
          (when (slot-value family 'evac-failed-any)
            (fill (slot-value family 'evac-failed-bits) 0)
            (setf (slot-value family 'evac-failed-any) nil)))))
    ;; 4. Clear stale mark bitmaps and rebuild all RSets using preallocated builder!
    (clear-prev-marks rspace)
    (clear-next-marks rspace)
    (g1-rebuild-rsets-for-space rspace (slot-value family 'rset-builder))
    (incf (slot-value family 'full-collections))))

(defun g1-rebuild-rsets (family)
  (g1-rebuild-rsets-for-space (g1-space family) (slot-value family 'rset-builder)))

(defun g1-rebuild-region-rsets (family region)
  (map-region-card-objects (g1-space family) region (region-base region) (region-limit region)
                           (slot-value family 'rset-builder)))
