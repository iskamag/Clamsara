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

;;; 1. G1 Dual Write Barrier (Pre-Write SATB + Post-Write Cross-Region RSet)
(defclass g1-barrier (write-barrier)
  ((space :type region-space :initarg :space :reader g1-barrier-space)
   (marking-active :type boolean :initform nil :accessor g1-barrier-marking-active-p)
   (satb-words :type (simple-array (unsigned-byte 64) (*)) :initarg :satb-words)
   (satb-count :type fixnum :initform 0 :accessor g1-barrier-satb-count)
   (owner-collector :type t :initform nil :accessor g1-barrier-owner)))

(defun make-g1-barrier (rspace &key (satb-capacity 1024))
  (unless (and (typep rspace 'region-space) (typep satb-capacity 'fixnum) (plusp satb-capacity))
    (error "G1 barrier requires a region-space and positive SATB capacity"))
  (make-instance 'g1-barrier
                 :allocator rspace
                 :space rspace
                 :satb-words (make-array satb-capacity :element-type '(unsigned-byte 64)
                                         :initial-element 0)))

(defmethod barrier-covers-p ((barrier g1-barrier) (allocator region-space))
  (eq (g1-barrier-space barrier) allocator))
(defmethod barrier-covers-model-p ((barrier g1-barrier) (model object-model))
  (eq (allocator-model (g1-barrier-space barrier)) model))
(defmethod barrier-needs-old-value-p ((barrier g1-barrier))
  (g1-barrier-marking-active-p barrier))
(defmethod initialize-write-barrier ((barrier g1-barrier))
  ;; Seed RSets for any cross-region pointers already present before binding.
  (let ((rspace (g1-barrier-space barrier)))
    (g1-rebuild-rsets-for-space rspace)))

(defun g1-satb-push (barrier address)
  (declare (type (unsigned-byte 64) address))
  (let ((words (slot-value barrier 'satb-words))
        (count (g1-barrier-satb-count barrier)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count))
    (when (= count (length words))
      (let ((owner (g1-barrier-owner barrier)))
        (when owner
          (g1-drain-satb-into-mark-work owner)))
      (setf count (g1-barrier-satb-count barrier)))
    (when (< count (length words))
      (setf (aref words count) address
            (g1-barrier-satb-count barrier) (1+ count)))))

(defun g1-record-cross-region-edge (rspace src-addr dst-addr)
  (declare (type (unsigned-byte 64) src-addr dst-addr))
  (when (and (<= (allocator-base rspace) src-addr) (< src-addr (allocator-limit rspace))
             (<= (allocator-base rspace) dst-addr) (< dst-addr (allocator-limit rspace))
             (not (same-region-p rspace src-addr dst-addr)))
    (let ((src-region (region-of rspace src-addr))
          (dst-region (region-of rspace dst-addr)))
      (unless (or (eq (region-role src-region) :eden)
                  (eq (region-role src-region) :free)
                  (eq (region-role dst-region) :free))
        ;; Normalize humongous continuation targets to their head region.
        (when (eq (region-role dst-region) :humongous-cont)
          (let ((regions (region-space-regions rspace)))
            (loop while (eq (region-role dst-region) :humongous-cont) do
              (setf dst-region (svref regions (1- (region-index dst-region)))))))
        (region-rset-add-card rspace dst-region (card-index-of rspace src-addr))))))

(defmethod record-reference-store ((barrier g1-barrier) (model object-model)
                                   location old-value new-value)
  (let ((rspace (g1-barrier-space barrier)))
    ;; Pre-write SATB: log overwritten pointer below its region's TAMS while marking is active.
    (when (g1-barrier-marking-active-p barrier)
      (multiple-value-bind (old-addr old-ptr) (reference-address model old-value)
        (when (and old-ptr
                   (<= (allocator-base rspace) old-addr)
                   (< old-addr (allocator-limit rspace)))
          (let ((old-region (region-of rspace old-addr)))
            (when (and (< old-addr (region-tams old-region))
                       (not (next-mark-bit-p rspace old-addr)))
              (g1-satb-push barrier old-addr))))))
    ;; Post-write cross-region RSet filter.
    (multiple-value-bind (dst-addr dst-ptr) (reference-address model new-value)
      (when dst-ptr
        (let ((src-addr (reference-location-address model location)))
          (g1-record-cross-region-edge rspace src-addr dst-addr))))))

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

(defun g1-rebuild-rsets-for-space (rspace)
  (let ((regions (region-space-regions rspace))
        (builder (make-instance 'g1-rset-builder :rspace rspace :model (allocator-model rspace))))
    (dotimes (i (length regions))
      (region-rset-clear (svref regions i)))
    (dotimes (i (length regions))
      (let ((r (svref regions i)))
        (unless (member (region-role r) '(:free :eden :humongous-cont))
          (map-region-card-objects rspace r (region-base r) (region-limit r) builder))))))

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
   (mixed-pending :type boolean :initform nil :accessor g1-mixed-pending-p)
   ;; Raw u64 work stack for marking + overflow flag (rescan next-marks if exceeded)
   (mark-work :type (simple-array (unsigned-byte 64) (*)) :initarg :mark-work)
   (mark-work-count :type fixnum :initform 0)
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
   ;; Reusable visitors (zero allocation per pause!)
   (mark-visitor :type t :initform nil)
   (rset-builder :type t :initform nil)
   ;; Pause-local scanning context (nil when scanning external roots, else source region)
   (scanning-region :type (or null heap-region) :initform nil)
   ;; Instrumentation counters
   (young-pauses :type fixnum :initform 0 :reader g1-young-pauses)
   (mixed-pauses :type fixnum :initform 0 :reader g1-mixed-pauses)
   (full-collections :type fixnum :initform 0 :reader g1-full-collections)
   (mark-cycles :type fixnum :initform 0 :reader g1-mark-cycles)
   (humongous-reclaimed :type fixnum :initform 0 :reader g1-humongous-reclaimed)
   (evac-failures :type fixnum :initform 0 :reader g1-evac-failures)))

(defun make-g1-collector (rspace barrier &key (max-eden-regions 2)
                                              (tenuring-threshold 2)
                                              (ihop-percent 45)
                                              (mixed-cset-max 4)
                                              (mixed-live-percent 85)
                                              (pause-budget-bytes 0)
                                              (work-capacity 4096)
                                              (class 'g1-collector))
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (family (make-instance class
                                :model model :domain domain
                                :space rspace :barrier barrier
                                :max-eden-regions max-eden-regions
                                :tenuring-threshold tenuring-threshold
                                :ihop-percent ihop-percent
                                :mixed-cset-max mixed-cset-max
                                :mixed-live-percent mixed-live-percent
                                :pause-budget-bytes pause-budget-bytes
                                :mark-work (make-array work-capacity :element-type '(unsigned-byte 64)
                                                       :initial-element 0)
                                :evac-work (make-array work-capacity :element-type '(unsigned-byte 64)
                                                       :initial-element 0)
                                :evac-failed-bits (make-array (allocation-capacity rspace)
                                                              :element-type 'bit :initial-element 0)
                                :humongous-referenced (make-array (region-space-count rspace)
                                                                  :element-type 'bit :initial-element 0))))
    (validate-binding family)
    (unless (and (typep rspace 'region-space)
                 (typep model 'remembering-model)
                 (typep barrier 'g1-barrier)
                 (eq (g1-barrier-space barrier) rspace))
      (error "Incompatible G1 region-space, remembering-model, or g1-barrier"))
    (setf (slot-value family 'mark-visitor) (make-instance 'g1-mark-visitor :family family)
          (slot-value family 'rset-builder) (make-instance 'g1-rset-builder :rspace rspace :model model)
          (g1-barrier-owner barrier) family)
    family))

(defmethod collector-contains-start-p ((family g1-collector) address)
  (region-start-p (g1-space family) address))
(defmethod collector-live-count ((family g1-collector))
  (allocated-count (g1-space family)))
(defmethod major-collection-supported-p ((family g1-collector)) t)

;;; 4. Allocation in G1 (Eden + Direct Humongous)
(defun g1-eden-count (rspace)
  (let ((regions (region-space-regions rspace)) (n 0))
    (declare (type simple-vector regions) (type fixnum n))
    (dotimes (i (length regions) n)
      (when (eq (region-role (svref regions i)) :eden)
        (incf n)))))

(defun g1-reserve (family bytes &optional owner)
  "Reserve BYTES in G1: objects > humongous-threshold allocate contiguous humongous
regions directly; smaller objects bump-allocate in Eden. Returns (VALUES addr T) or (NIL NIL)."
  (let* ((rspace (g1-space family))
         (domain (collector-domain family))
         (gmask (region-space-grain-mask rspace)))
    (require-access domain owner)
    (unless (and (typep bytes 'fixnum) (plusp bytes) (zerop (logand bytes gmask)))
      (error "Invalid G1 allocation extent"))
    (if (> bytes (region-space-humongous-threshold rspace))
        ;; Direct humongous allocation (tams = base, so implicitly live if mark active).
        (multiple-value-bind (head addr) (acquire-humongous-regions rspace bytes)
          (if head (values addr t) (values nil nil)))
        ;; Ordinary Eden allocation.
        (let ((eden (g1-current-eden family)))
          (when (and eden (<= bytes (region-bump-available eden)))
            (return-from g1-reserve (region-reserve rspace eden bytes)))
          ;; Need a fresh Eden region if budget permits.
          (when (< (g1-eden-count rspace) (slot-value family 'max-eden-regions))
            (let ((fresh (acquire-free-region rspace :eden)))
              (when fresh
                (setf (g1-current-eden family) fresh)
                (return-from g1-reserve (region-reserve rspace fresh bytes)))))
          (values nil nil)))))

;;; 5. Work Stack Helpers (Mark & Evacuation)
(defun g1-mark-push (family address)
  (declare (type (unsigned-byte 64) address))
  (let ((work (slot-value family 'mark-work))
        (count (slot-value family 'mark-work-count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum count))
    (if (< count (length work))
        (setf (aref work count) address
              (slot-value family 'mark-work-count) (1+ count))
        (setf (slot-value family 'mark-work-overflow) t))))

(defun g1-mark-pop (family)
  (let ((count (slot-value family 'mark-work-count)))
    (declare (type fixnum count))
    (if (plusp count)
        (let ((idx (1- count)))
          (setf (slot-value family 'mark-work-count) idx)
          (values (aref (slot-value family 'mark-work) idx) t))
        (values 0 nil))))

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
         (count (g1-barrier-satb-count barrier)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum count))
    (setf (g1-barrier-satb-count barrier) 0)
    (dotimes (i count)
      (g1-concurrent-mark-address family (aref words i)))))

(defun g1-old-occupancy-percent (rspace)
  (let ((regions (region-space-regions rspace)) (used 0))
    (declare (type simple-vector regions) (type fixnum used))
    (dotimes (i (length regions))
      (let ((role (region-role (svref regions i))))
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
    (setf (slot-value family 'mark-work-count) 0
          (slot-value family 'mark-work-overflow) nil
          (g1-barrier-satb-count barrier) 0)
    (dotimes (i (length regions))
      (let* ((r (svref regions i))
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
      (let ((r (svref regions i)))
        (when (or (eq (region-role r) :survivor) (eq (region-role r) :eden) (eq (region-role r) :local))
          (map-region-card-objects rspace r (region-base r) (region-limit r) mvis))))))

(defun g1-start-concurrent-mark (family roots)
  "Start an incremental SATB concurrent mark cycle (piggybacked on a Young pause)."
  (require-protection (collector-domain family) family)
  (when (eq (g1-marking-state family) :idle)
    (g1-evacuate-pause family roots :initial-mark t))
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
        (max 1 (slot-value family 'mark-work-count))
        (slot-value family 'mark-work-count))))

(defun g1-remark (family roots)
  "STW Remark + Cleanup: drain SATB buffers, close mark graph, swap mark bitmaps,
reclaim dead old/humongous regions, and arm Mixed evacuation if garbage exists."
  (require-protection (collector-domain family) family)
  (unless (eq (g1-marking-state family) :marking)
    (return-from g1-remark 0))
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (model (collector-model family))
         (barrier (g1-barrier-of family))
         (mvis (slot-value family 'mark-visitor))
         (reclaimed 0))
    (setf (mark-visitor-full-p mvis) nil)
    ;; Re-scan roots + all SATB entries + any young/local regions to close SATB graph.
    (map-root-references roots mvis)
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
    ;; Finalize mark cycle: turn off SATB, swap prev <-> next mark bitmaps, Cleanup!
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
      (setf (g1-mixed-pending-p family) mixed-candidates))
    reclaimed))

;;; 7. Young & Mixed Evacuation Pause (CSet Selection + Evacuation Failure Pinning)
(defun g1-alloc-evac-target (family bytes to-old-p)
  "Reserve evacuation target in Survivor or Old region. Returns (VALUES addr region) or (NIL NIL)."
  (let ((rspace (g1-space family)))
    (if to-old-p
        (let ((old (g1-current-old family)))
          (when (and old (not (region-in-cset-p old)) (<= bytes (region-bump-available old)))
            (multiple-value-bind (addr ok) (region-reserve rspace old bytes)
              (when ok (return-from g1-alloc-evac-target (values addr old)))))
          (let ((fresh (acquire-free-region rspace :old)))
            (when fresh
              (setf (g1-current-old family) fresh)
              (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                (when ok (return-from g1-alloc-evac-target (values addr fresh)))))))
        (progn
          (let ((surv (g1-current-survivor family)))
            (when (and surv (not (region-in-cset-p surv)) (<= bytes (region-bump-available surv)))
              (multiple-value-bind (addr ok) (region-reserve rspace surv bytes)
                (when ok (return-from g1-alloc-evac-target (values addr surv)))))
            (let ((fresh (acquire-free-region rspace :survivor)))
              (when fresh
                (setf (g1-current-survivor family) fresh)
                (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                  (when ok (return-from g1-alloc-evac-target (values addr fresh)))))))
          ;; Survivor failed -> fall back to promoting to Old!
          (return-from g1-alloc-evac-target (g1-alloc-evac-target family bytes t))))
    (values nil nil)))

(defun g1-select-cset (family allow-mixed)
  "Select CSet: all :EDEN + :SURVIVOR regions, plus highest-garbage :OLD regions when ALLOW-MIXED."
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (old-cands nil)
         (cset-count 0)
         (mixed-count 0)
         (live-cap (floor (* (region-space-size rspace) (slot-value family 'mixed-live-percent)) 100))
         (budget (slot-value family 'pause-budget-bytes))
         (planned-bytes 0))
    (setf (g1-current-eden family) nil
          (g1-current-survivor family) nil)
    (dotimes (i (length regions))
      (let* ((r (svref regions i))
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
           (push r old-cands)))))
    (when (and allow-mixed old-cands)
      ;; Garbage-First ordering: lowest live-bytes first!
      (setf old-cands (sort old-cands #'< :key #'region-live-bytes))
      (let ((max-old (slot-value family 'mixed-cset-max)))
        (dolist (r old-cands)
          (when (>= mixed-count max-old) (return))
          (when (and (plusp budget) (plusp mixed-count)
                     (> (+ planned-bytes (region-live-bytes r)) budget))
            (return))
          (setf (region-in-cset-p r) t)
          (incf mixed-count)
          (incf cset-count)
          (incf planned-bytes (region-live-bytes r))))
      ;; Clear mixed-pending once no more qualifying old regions remain after this pause.
      (when (<= (length old-cands) mixed-count)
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
                      (progn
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
                              (rebuild-reference model value winner))))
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

(defun g1-drain-evac-work (family)
  (let ((model (collector-model family))
        (rspace (g1-space family)))
    (loop
      (multiple-value-bind (addr ok) (g1-evac-pop family)
        (unless ok (return))
        (scan-object family (reference-at model addr))))
    ;; Overflow safety: if evac-work ever overflowed, scan all fresh survivor/old/failed regions.
    (when (slot-value family 'evac-work-overflow)
      (setf (slot-value family 'evac-work-overflow) nil)
      (let ((regions (region-space-regions rspace)))
        (dotimes (i (length regions))
          (let ((r (svref regions i)))
            (when (or (and (not (region-in-cset-p r))
                           (or (eq (region-role r) :survivor) (eq (region-role r) :old)))
                      (region-evac-failed-p r))
              (map-region-card-objects rspace r (region-base r) (region-limit r) family))))
        (when (plusp (slot-value family 'evac-work-count))
          (g1-drain-evac-work family))))))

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

(defun g1-eager-reclaim-humongous (family)
  "Reclaim unreachable, RSet-empty humongous objects right at the end of a Young/Mixed pause."
  (unless (eq (g1-marking-state family) :idle)
    (return-from g1-eager-reclaim-humongous 0))
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (href (slot-value family 'humongous-referenced))
         (reclaimed 0))
    (dotimes (i (length regions) reclaimed)
      (let ((r (svref regions i)))
        (when (and (eq (region-role r) :humongous-start)
                   (zerop (sbit href i))
                   (region-rset-empty-p r))
          (release-region rspace r)
          (incf (slot-value family 'humongous-reclaimed))
          (incf reclaimed))))))

(defun g1-evacuate-pause (family roots &key initial-mark)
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
        ;; Even if no Eden/Survivor/Old CSet regions exist, still reclaim dead humongous
        ;; or trigger Initial-Mark if requested!
        (when (and initial-mark (eq (g1-marking-state family) :idle))
          (g1-begin-mark-snapshot family roots))
        (return-from g1-evacuate-pause (values)))
      ;; 1. Scan external roots.
      (map-root-references roots family)
      ;; 2. Scan incoming RSets of every CSet region (non-CSet sources only).
      (dotimes (i (length regions))
        (let ((r (svref regions i)))
          (when (region-in-cset-p r)
            (map-region-rset-objects rspace r family))))
      ;; 3. Drain copied destinations transitively.
      (g1-drain-evac-work family)
      ;; 4. Retire emptied CSet regions (or finalize evac-failed pinned regions).
      (begin-collection-mutation family)
      (dotimes (i (length regions))
        (let ((r (svref regions i)))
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

;;; 8. Standard CLAMSARA Collector Entry Points (COLLECT = Young/Mixed, COLLECT-MAJOR = Full GC)
(defmethod collect-body ((family g1-collector) roots)
  (g1-evacuate-pause family roots))

(defmethod collect-major-body ((family g1-collector) roots)
  "Full STW G1 collection: precise full mark, reclaim dead humongous/empty regions,
compact live objects into fresh :OLD regions when space permits, and rebuild all RSets."
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (model (collector-model family))
         (barrier (g1-barrier-of family))
         (mvis (slot-value family 'mark-visitor)))
    ;; Abort any in-progress concurrent mark cleanly.
    (setf (g1-barrier-marking-active-p barrier) nil
          (g1-barrier-satb-count barrier) 0
          (g1-marking-state family) :idle
          (g1-mixed-pending-p family) nil
          (g1-current-eden family) nil
          (g1-current-survivor family) nil
          (g1-current-old family) nil
          (slot-value family 'mark-work-count) 0
          (slot-value family 'mark-work-overflow) nil)
    (clear-next-marks rspace)
    (dotimes (i (length regions))
      (setf (region-marked-bytes (svref regions i)) 0
            (region-in-cset-p (svref regions i)) nil
            (region-evac-failed-p (svref regions i)) nil))
    ;; 1. Complete precise full mark over ALL regions.
    (setf (mark-visitor-full-p mvis) t)
    (map-root-references roots mvis)
    (loop
      (loop
        (multiple-value-bind (addr ok) (g1-mark-pop family)
          (unless ok (return))
          (when (region-start-p rspace addr)
            (scan-object mvis (reference-at model addr)))))
      (if (slot-value family 'mark-work-overflow)
          (g1-rescan-mark-overflow family t)
          (return)))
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
                 (setf (region-role r) :old
                       (region-live-bytes r) (region-marked-bytes r))))))))
    ;; 3. If free regions exist, compact sparse :OLD regions to eliminate fragmentation!
    (when (plusp (region-space-free-count rspace))
      (let ((to-compact nil))
        (dotimes (i (length regions))
          (let ((r (svref regions i)))
            (when (and (eq (region-role r) :old)
                       (< (region-live-bytes r) (region-space-size rspace)))
              (push r to-compact))))
        (when to-compact
          (setf (slot-value family 'evac-work-count) 0
                (slot-value family 'evac-work-overflow) nil
                (slot-value family 'evac-failed-any) nil
                (slot-value family 'scanning-region) nil)
          (dolist (r to-compact) (setf (region-in-cset-p r) t))
          ;; Full-heap scan to repair every incoming edge to compacted regions!
          (map-root-references roots family)
          (dotimes (i (length regions))
            (let ((r (svref regions i)))
              (unless (or (region-in-cset-p r) (eq (region-role r) :free) (eq (region-role r) :humongous-cont))
                (map-region-card-objects rspace r (region-base r) (region-limit r) family))))
          (g1-drain-evac-work family)
          (dolist (r to-compact)
            (if (region-evac-failed-p r)
                (g1-finalize-evac-failed-region family r)
                (release-region rspace r)))
          (when (slot-value family 'evac-failed-any)
            (fill (slot-value family 'evac-failed-bits) 0)
            (setf (slot-value family 'evac-failed-any) nil)))))
    ;; 4. Rebuild all RSets cleanly from scratch and finalize mark bitmaps.
    (swap-region-mark-bitmaps rspace)
    (clear-next-marks rspace)
    (g1-rebuild-rsets-for-space rspace)
    (incf (slot-value family 'full-collections))))

(defun g1-rebuild-rsets (family)
  (g1-rebuild-rsets-for-space (g1-space family)))

(defun g1-rebuild-region-rsets (family region)
  (map-region-card-objects (g1-space family) region (region-base region) (region-limit region)
                           (slot-value family 'rset-builder)))
