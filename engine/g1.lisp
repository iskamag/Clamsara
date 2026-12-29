(in-package #:clamsara.g1)

;;; ---------------------------------------------------------------------------
;;; Real Canonical G1 Collector (Zero Spin-Locks, <= 10 Slots Each, 0.0 B Hot)
;;;   - Deferred dirty-card queue + concurrent lock-free refinement
;;;   - Canonical :EDEN / :SURVIVOR / :OLD / :HUMONGOUS-START / :HUMONGOUS-CONT / :FREE
;;;   - Parallel SATB concurrent marking with atomic per-region live-bytes
;;;   - Garbage-First cost-ordered CSet selection & incremental mixed pauses
;;;   - Eager humongous reclamation during young & mixed pauses
;;; ---------------------------------------------------------------------------

;;; 1. G1 Pre-Write SATB + Post-Write Deferred Dirty-Card Queue Barrier (8 Effective Slots)
(defclass g1-barrier (write-barrier)
  ((space       :type region-space :initarg :space :reader g1-barrier-space)
   (dirty-cards :type shared-host-bit-stratum :initarg :dirty-cards :reader g1-barrier-dirty-cards)
   (dirty-queue :type work-packet-pool :initarg :dirty-queue :reader g1-barrier-dirty-queue)
   (coord       :type concurrent-mark-coordinator :initarg :coord :reader %g1b-coord)
   (stats       :type (simple-array (unsigned-byte 64) (2))
                :initform (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
                :reader %g1b-stats)))

(defun g1-barrier-satb (barrier) (mark-coord-satb (%g1b-coord barrier)))

(defun make-g1-barrier (rspace coord)
  (let* ((ncards (indexer-granule-count (region-space-card-indexer rspace)))
         (pkt-cap (max 64 (min 256 ncards))))
    (make-instance 'g1-barrier
                   :allocator rspace :space rspace :coord coord
                   :dirty-cards (make-host-bit-stratum ncards :shared-p t)
                   :dirty-queue (make-work-packet-pool :packet-count 32 :packet-capacity pkt-cap))))

(defmethod barrier-covers-p ((b g1-barrier) (a region-space))
  (eq (g1-barrier-space b) a))
(defmethod barrier-needs-old-value-p ((b g1-barrier)) t)

(defmethod record-reference-pre-store ((b g1-barrier) (model object-model) location old-value new-value)
  (declare (ignore location new-value))
  (let ((coord (%g1b-coord b)))
    (when (mark-coord-active-p coord)
      (multiple-value-bind (addr ptr) (reference-address model old-value)
        (when (and ptr (in-allocator-p (g1-barrier-space b) addr))
          (let ((satb (mark-coord-satb coord)))
            (when satb
              (flet ((on-satb-full (buf)
                       (flet ((push-w (w) (mark-coord-push coord w)))
                         (declare (dynamic-extent #'push-w))
                         (flush-satb-buffer buf #'push-w))))
                (declare (dynamic-extent #'on-satb-full))
                (satb-record satb addr #'on-satb-full)))))))))

(defmethod record-reference-post-store ((b g1-barrier) (model object-model) location old-value new-value)
  "Canonical G1 deferred post-write barrier: NEVER eagerly populates RSets!
Filters cross-region stores, atomically marks dirty card, and enqueues into the
lock-free dirty-card queue for concurrent refinement."
  (declare (ignore old-value))
  (let* ((space (g1-barrier-space b))
         (src-addr (reference-location-address model location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
      (when (and ptr (in-allocator-p space src-addr) (in-allocator-p space dst-addr))
        (let ((src-reg (region-of space src-addr))
              (dst-reg (region-of space dst-addr)))
          (unless (eq src-reg dst-reg)
            (multiple-value-bind (cidx ok) (indexer-address->index (region-space-card-indexer space) src-addr)
              (when ok
                (memory-fence-primitive :memory)
                (when (stratum-test-and-set! (g1-barrier-dirty-cards b) cidx)
                  (pool-push-word-shared (g1-barrier-dirty-queue b)
                                         (the (unsigned-byte 64) cidx)))))))))))

(defun %g1-refine-one-card (space model cards cidx-indexer csize ci)
  (declare (type fixnum csize ci))
  ;; Clear dirty card BEFORE scanning so any concurrent mutator store after clear
  ;; sees 0 -> 1 and re-enqueues the card (Dekker linearizability!).
  (stratum-cas cards ci 1 0)
  (memory-fence-primitive :memory)
  (let* ((cbase (indexer-index->address cidx-indexer ci))
         (cend (+ cbase csize))
         (src-reg (region-of space cbase))
         (role (region-role src-reg)))
    (unless (or (eq role :free) (eq role :humongous-cont))
      (flet ((visit-obj (obj)
               (flet ((visit-loc (loc)
                        (let ((v (load-reference model loc)))
                          (multiple-value-bind (da ptr) (reference-address model v)
                            (when (and ptr (in-allocator-p space da))
                              (let ((dst-reg (region-of space da)))
                                (unless (eq src-reg dst-reg)
                                  (region-rset-add space dst-reg
                                                   (reference-location-address model loc)))))))))
                 (declare (dynamic-extent #'visit-loc))
                 (map-object-references model obj #'visit-loc))))
        (declare (dynamic-extent #'visit-obj))
        (map-allocator-range space cbase cend #'visit-obj)))))

(defun g1-refine-step (barrier &key (budget 64))
  "Lock-free concurrent refinement step: pop up to BUDGET dirty card indices from
BARRIER's dirty-card queue, clear each dirty bit before scanning, and populate
cross-region RSets. Returns count of cards refined."
  (declare (type fixnum budget))
  (let* ((space (g1-barrier-space barrier))
         (model (allocator-model space))
         (cards (g1-barrier-dirty-cards barrier))
         (queue (g1-barrier-dirty-queue barrier))
         (cidx (region-space-card-indexer space))
         (csize (region-space-card-size space))
         (done 0)
         (in-pkt nil))
    (declare (type fixnum csize done) (type (or null work-packet) in-pkt))
    (unwind-protect
         (progn
           (loop while (< done budget) do
             (multiple-value-bind (w next-in ok) (pool-pop-word-with-packet queue in-pkt)
               (declare (type (or null work-packet) next-in))
               (setf in-pkt next-in)
               (unless ok
                 (pool-flush-local-packet queue)
                 (multiple-value-bind (w2 n2 ok2) (pool-pop-word-with-packet queue in-pkt)
                   (declare (type (or null work-packet) n2))
                   (setf in-pkt n2)
                   (if ok2 (setf w w2 ok t) (return))))
               (%g1-refine-one-card space model cards cidx csize (the fixnum w))
               (incf done)))
           ;; Overflow fallback: if dirty-queue overflowed, scan dirty-cards directly up to budget
           (when (and (< done budget) (pool-overflow-p queue))
             (pool-clear-overflow queue)
             (let ((pos 0))
               (declare (type fixnum pos))
               (loop while (< done budget) do
                 (let ((hit (stratum-next-set cards pos)))
                   (unless hit (return))
                   (let ((ci (the fixnum hit)))
                     (%g1-refine-one-card space model cards cidx csize ci)
                     (incf done)
                     (setf pos (1+ ci)))))))
           done)
      (when in-pkt (pool-flush-packet queue in-pkt)))))

(defun g1-refine-dirty-cards (barrier)
  "Drain all queued and marked dirty cards into cross-region RSets. Returns total cards refined."
  (let ((total 0))
    (declare (type fixnum total))
    (loop
      (let ((n (g1-refine-step barrier :budget 256)))
        (incf total n)
        (when (zerop n) (return))))
    ;; Final sweep of any remaining dirty card bits (covers overflow/concurrent handoff)
    (let* ((space (g1-barrier-space barrier))
           (model (allocator-model space))
           (cards (g1-barrier-dirty-cards barrier))
           (cidx (region-space-card-indexer space))
           (csize (region-space-card-size space))
           (pos 0))
      (declare (type fixnum csize pos))
      (loop
        (let ((hit (stratum-next-set cards pos)))
          (unless hit (return total))
          (let ((ci (the fixnum hit)))
            (%g1-refine-one-card space model cards cidx csize ci)
            (incf total)
            (setf pos (1+ ci))))))))

;;; Polymorphic barrier refinement hook (handles both direct G1-BARRIER and BARRIER-PIPELINE!)
(defgeneric %refine-plan-barriers (barrier))
(defmethod %refine-plan-barriers (barrier) (declare (ignore barrier)) 0)
(defmethod %refine-plan-barriers ((barrier g1-barrier)) (g1-refine-dirty-cards barrier))
(defmethod %refine-plan-barriers ((pipe barrier-pipeline))
  (let ((stages (barrier-pipeline-stages pipe))
        (total 0))
    (declare (type simple-vector stages) (type fixnum total))
    (dotimes (i (length stages) total)
      (incf total (the fixnum (%refine-plan-barriers (svref stages i)))))))

;;; 2. G1 Policy Component (7 Slots, Zero Locks! Lives in COLLECTOR-PLAN's POLICY Slot)
(defconstant +g1-no-region+ #xffffffff)

(defclass g1-policy ()
  ((evac-failed        :type host-bit-stratum :initarg :evac-failed :reader g1-policy-evac-failed)
   (humongous-ref      :type host-bit-stratum :initarg :humongous-ref :reader %g1p-humongous-ref)
   (evac-work          :type work-buffer :initarg :evac-work :reader %g1p-evac-work)
   (tenuring-threshold :type fixnum :initarg :tenuring-threshold :initform 2
                       :reader g1-policy-tenuring-threshold)
   (mixed-live-percent :type fixnum :initarg :mixed-live-percent :initform 80
                       :reader %g1p-mixed-live-percent)
   ;; state[0] = active-young region index (+g1-no-region+ = none);
   ;; state[1] = eager-humongous-reclaimed counter
   (state              :type (simple-array (unsigned-byte 64) (2)) :initarg :state :reader %g1p-state)
   (cset-scratch       :type (simple-array (unsigned-byte 32) (*)) :initarg :cset-scratch
                       :reader %g1p-cset-scratch)))

(defun %make-g1-policy-state ()
  (let ((st (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)))
    (setf (aref st 0) +g1-no-region+)
    st))

(defun g1-eager-humongous-reclaimed (policy)
  (the fixnum (aref (%g1p-state policy) 1)))

(defun make-g1-policy (rspace &key (tenuring-threshold 2) (mixed-live-percent 80)
                                   (class 'g1-policy))
  (let ((rcount (region-space-count rspace)))
    (make-instance class
                   :evac-failed (make-host-bit-stratum rcount)
                   :humongous-ref (make-host-bit-stratum rcount)
                   :evac-work (make-work-buffer (max 256 (allocation-capacity rspace)))
                   :tenuring-threshold tenuring-threshold
                   :mixed-live-percent mixed-live-percent
                   :state (%make-g1-policy-state)
                   :cset-scratch (make-array (max 1 rcount) :element-type '(unsigned-byte 32)
                                             :initial-element 0))))

(defun g1-make-collector-plan (rspace &key (tenuring-threshold 2) (mixed-live-percent 80)
                                           forwarding conditionals (bind-barrier t)
                                           family)
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (coord (make-concurrent-mark-coordinator))
         (barrier (make-g1-barrier rspace coord))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (policy (make-g1-policy rspace :tenuring-threshold tenuring-threshold
                                        :mixed-live-percent mixed-live-percent))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature rspace :barriers barrier :coordination coord
                              :forwarding fwd :conditionals conditionals :policy policy)))
    (validate-binding plan)
    (check-admitted-allocator plan rspace)
    (setf (barrier-collector barrier) plan)
    (when (and bind-barrier (typep model 'remembering-model) (null (model-write-barrier model)))
      (bind-write-barrier model barrier))
    plan))

;;; ---------------------------------------------------------------------------
;;; Lock-Free Allocation Helpers (Canonical :EDEN / :OLD / :HUMONGOUS)
;;; ---------------------------------------------------------------------------
(defun g1-reserve (plan bytes &optional owner-actor)
  "Lock-free reservation in canonical :EDEN (or :HUMONGOUS for > half-region)."
  (declare (type fixnum bytes))
  (let* ((space (plan-mature plan))
         (pol (plan-policy plan))
         (st (%g1p-state pol))
         (regs (region-space-regions space))
         (rcount (length regs)))
    (declare (type (simple-array (unsigned-byte 64) (2)) st)
             (type simple-vector regs) (type fixnum rcount))
    (when (> bytes (region-space-humongous-threshold space))
      (let ((hr (region-acquire-humongous space bytes :owner-actor owner-actor)))
        (return-from g1-reserve (if hr (values (region-base hr) t) (values nil nil)))))
    (loop
      (let ((yidx (aref st 0)))
        (when (< yidx rcount)
          (let ((yr (region-at regs (the fixnum yidx))))
            (when (and (eq (region-role yr) :eden)
                       (eql (region-owner-actor yr) owner-actor)
                       (not (region-in-cset-p yr)))
              (multiple-value-bind (addr ok) (region-reserve space yr bytes)
                (when ok (return-from g1-reserve (values addr t)))))))
        ;; Keep at least 1 free to-space reserve region when an eden region already exists
        ;; so refill triggers G1 young evacuation before hitting forced evac-failure!
        (when (and (<= (region-space-free-count space) 1)
                   (< yidx rcount))
          (return-from g1-reserve (values nil nil)))
        (let ((fresh (region-acquire-free space :role :eden :owner-actor owner-actor)))
          (unless fresh (return-from g1-reserve (values nil nil)))
          (cas-u64-vector st 0 yidx (the (unsigned-byte 64) (region-index fresh)))
          (multiple-value-bind (addr ok) (region-reserve space fresh bytes)
            (when ok (return-from g1-reserve (values addr t)))))))))

(defun g1-reserve-shared (plan bytes &optional owner-actor)
  (declare (type fixnum bytes))
  (region-reserve-object (plan-mature plan) bytes :role :old :owner-actor owner-actor))

;;; ---------------------------------------------------------------------------
;;; Parallel Lock-Free Concurrent SATB Marking
;;; ---------------------------------------------------------------------------
(defun %g1-mark-address (space coord addr)
  (declare (type (unsigned-byte 64) addr))
  (when (region-start-p space addr)
    (when (region-mark-next-set space addr)
      (mark-coord-push coord addr)
      t)))

(defun %g1-mark-object-word (space coord word)
  (let ((model (allocator-model space)))
    (multiple-value-bind (addr ptr) (reference-address model word)
      (when ptr (%g1-mark-address space coord addr)))))

(defun g1-start-concurrent-mark (plan roots &key published-roots)
  (let* ((space (plan-mature plan))
         (coord (plan-coordination plan)))
    (region-clear-next-marks space)
    (do-regions (r space)
      (setf (region-tams r) (region-cursor r)
            (region-live-bytes r) 0))
    (mark-coord-start coord)
    (when roots
      (map-root-references roots
        (lambda (owner loc)
          (%g1-mark-object-word space coord (load-reference owner loc)))))
    (when published-roots
      (participant-seed-roots published-roots nil
        (lambda (owner loc)
          (%g1-mark-address space coord (load-reference owner loc)))))
    t))

(defun g1-concurrent-mark-step (plan &key (budget 64))
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (coord (plan-coordination plan)))
    (flet ((mark-satb (addr) (%g1-mark-address space coord addr))
           (visit-word (addr push-fn)
             (when (region-start-p space addr)
               (let* ((r (region-of space addr))
                      (obj (reference-at model addr))
                      (span (object-span model obj)))
                 (region-atomic-add-live-bytes r span)
                 (flet ((visit-loc (loc)
                          (let ((child (load-reference model loc)))
                            (multiple-value-bind (ca cptr) (reference-address model child)
                              (when (and cptr (region-start-p space ca)
                                         (region-mark-next-set space ca))
                                (funcall push-fn ca))))))
                   (declare (dynamic-extent #'visit-loc))
                   (map-object-references model obj #'visit-loc))))))
      (declare (dynamic-extent #'mark-satb #'visit-word))
      (mark-coord-drain-satb coord #'mark-satb)
      (mark-coord-drain-step coord #'visit-word :budget budget))))

(defun g1-remark (plan roots &key published-roots)
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (coord (plan-coordination plan))
         (conds (plan-conditionals plan)))
    (when roots
      (map-root-references roots
        (lambda (owner loc)
          (%g1-mark-object-word space coord (load-reference owner loc)))))
    (when published-roots
      (participant-seed-roots published-roots nil
        (lambda (owner loc)
          (%g1-mark-address space coord (load-reference owner loc)))))
    (flet ((drain-all ()
             (loop
               (let ((satb-n (mark-coord-drain-satb coord
                               (lambda (addr) (%g1-mark-address space coord addr))))
                     (step-n (g1-concurrent-mark-step plan :budget 256)))
                 (when (and (zerop satb-n) (zerop step-n))
                   (if (pool-overflow-p (mark-coord-pool coord))
                       (progn
                         (pool-clear-overflow (mark-coord-pool coord))
                         (do-regions (r space)
                           (unless (or (eq (region-role r) :free) (eq (region-role r) :humongous-cont))
                             (region-map-starts space r
                               (lambda (obj)
                                 (when (region-mark-next-p space (reference-address model obj))
                                   (map-object-references model obj
                                     (lambda (loc)
                                       (%g1-mark-object-word space coord (load-reference model loc))))))))))
                       (return)))))))
      (drain-all)
      (when conds
        (resolve-conditionals conds model
          (lambda (addr) (region-mark-next-p space addr))
          (lambda (addr) (%g1-mark-address space coord addr))
          #'drain-all)))
    (mark-coord-stop coord)
    (region-flip-marks space)
    t))

(defun g1-cleanup (plan)
  "Reclaim completely unmarked old & humongous regions after remark."
  (let ((space (plan-mature plan))
        (reclaimed 0))
    (do-regions (r space reclaimed)
      (when (and (member (region-role r) '(:old :humongous-start))
                 (zerop (region-live-bytes r))
                 (zerop (let ((any 0))
                          (region-map-starts space r
                            (lambda (obj)
                              (when (region-mark-prev-p space (reference-address (collector-model plan) obj))
                                (incf any))))
                          any)))
        (region-release space r)
        (incf reclaimed)))))

;;; ---------------------------------------------------------------------------
;;; Canonical Garbage-First Cost Model & Incremental CSet Selection (0.0 B)
;;; ---------------------------------------------------------------------------
(defun g1-region-reclaimable-bytes (space region)
  "Return estimated reclaimable garbage bytes in REGION."
  (declare (ignore space))
  (let ((used (the fixnum (- (region-cursor region) (region-base region))))
        (live (region-live-bytes region)))
    (declare (type fixnum used live))
    (if (region-young-role-p (region-role region))
        used
        (max 0 (- used live)))))

(defun g1-region-estimated-cost (space region)
  "Canonical G1 per-region pause cost estimate: fixed overhead + RSet scan + live copy cost."
  (let* ((rset (region-rset region))
         (rset-units (if (rset-coarse-p rset)
                         (* (rset-count rset)
                            (ash (region-space-size space) (- (region-space-card-shift space))))
                         (rset-count rset)))
         (copy-bytes (if (region-young-role-p (region-role region))
                         (the fixnum (- (region-cursor region) (region-base region)))
                         (region-live-bytes region))))
    (declare (type fixnum rset-units copy-bytes))
    (+ 64 (* 16 rset-units) copy-bytes)))

(defun g1-clear-cset-flags (space)
  (do-regions (r space) (setf (region-in-cset-p r) nil)))

(defun g1-select-cset (plan &key (include-young t) (include-old nil)
                                 pause-budget max-old-regions (min-reclaim-percent 5))
  "Canonical Garbage-First CSet selection: selects young regions (if INCLUDE-YOUNG) and
sorts candidate old regions strictly descending by pure integer efficiency ratio
RECLAIMABLE-BYTES / ESTIMATED-COST within PAUSE-BUDGET and MAX-OLD-REGIONS.
Returns (VALUES selected-count total-estimated-cost). Zero heap consing."
  (let* ((space (plan-mature plan))
         (pol (plan-policy plan))
         (regs (region-space-regions space))
         (scratch (%g1p-cset-scratch pol))
         (selected-count 0)
         (total-cost 0)
         (cand-count 0))
    (declare (type simple-vector regs)
             (type (simple-array (unsigned-byte 32) (*)) scratch)
             (type fixnum selected-count total-cost cand-count))
    (g1-clear-cset-flags space)
    ;; 1. Young regions (:eden / :young / :survivor)
    (when include-young
      (do-regions (r space)
        (when (and (null (region-owner-actor r))
                   (region-young-role-p (region-role r)))
          (setf (region-in-cset-p r) t)
          (incf selected-count)
          (incf total-cost (g1-region-estimated-cost space r)))))
    ;; 2. Old candidate regions sorted by Garbage-First efficiency ratio
    (when include-old
      (do-regions (r space)
        (when (and (null (region-owner-actor r))
                   (eq (region-role r) :old))
          (let* ((used (the fixnum (- (region-cursor r) (region-base r))))
                 (recl (g1-region-reclaimable-bytes space r)))
            (declare (type fixnum used recl))
            (when (and (plusp recl)
                       (>= (* recl 100) (* (max 1 used) (the fixnum min-reclaim-percent))))
              (setf (aref scratch cand-count) (region-index r))
              (incf cand-count)))))
      ;; Insertion sort candidates descending by recl_a * cost_b > recl_b * cost_a
      (loop for i of-type fixnum from 1 below cand-count do
        (let* ((key (aref scratch i))
               (kr (region-at regs key))
               (k-recl (g1-region-reclaimable-bytes space kr))
               (k-cost (max 1 (g1-region-estimated-cost space kr)))
               (j (1- i)))
          (declare (type fixnum key k-recl k-cost j))
          (loop while (>= j 0) do
            (let* ((cur (aref scratch j))
                   (cr (region-at regs cur))
                   (c-recl (g1-region-reclaimable-bytes space cr))
                   (c-cost (max 1 (g1-region-estimated-cost space cr)))
                   (lhs (* k-recl c-cost))
                   (rhs (* c-recl k-cost)))
              (if (or (> lhs rhs)
                      (and (= lhs rhs)
                           (or (> k-recl c-recl)
                               (and (= k-recl c-recl) (< k-cost c-cost)))))
                  (progn
                    (setf (aref scratch (1+ j)) cur)
                    (decf j))
                  (return))))
          (setf (aref scratch (1+ j)) key)))
      ;; Greedily add highest-efficiency old regions within pause-budget & max-old-regions
      (let ((old-added 0))
        (declare (type fixnum old-added))
        (dotimes (i cand-count)
          (when (and max-old-regions (>= old-added (the fixnum max-old-regions)))
            (return))
          (let* ((r (region-at regs (aref scratch i)))
                 (rcost (g1-region-estimated-cost space r)))
            (when (or (null pause-budget)
                      (<= (+ total-cost rcost) (the fixnum pause-budget)))
              (setf (region-in-cset-p r) t)
              (incf selected-count)
              (incf old-added)
              (incf total-cost rcost))))))
    (values selected-count total-cost)))

;;; ---------------------------------------------------------------------------
;;; G1 Evacuation Engine (Shared by Young, Mixed, Full, and Concurrent Iso!)
;;; ---------------------------------------------------------------------------
(defun %humongous-head-index (space region)
  (let ((role (region-role region)))
    (cond
      ((eq role :humongous-start) (region-index region))
      ((eq role :humongous-cont)
       (let ((regs (region-space-regions space)))
         (loop for idx of-type fixnum from (1- (region-index region)) downto 0 do
           (when (eq (region-role (region-at regs idx)) :humongous-start)
             (return-from %humongous-head-index idx)))
         -1))
      (t -1))))

(defun g1-evacuate-cset (plan roots &key (allow-promote t) extra-root-fn published-roots
                                         (seed-published-roots-p t)
                                         cset-bits work evac-failed cset-owner
                                         (use-collection-phase t)
                                         (eager-humongous-p t))
  "Evacuate all regions in the collection set (either private CSET-BITS for lock-free
concurrent Iso actors, or global REGION-IN-CSET-P for G1 pauses). Refines dirty cards
first, updates roots, published roots, RSets, conditionals, handles evacuation failure,
and eagerly reclaims unreferenced humongous regions with empty RSets."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pol (plan-policy plan))
         (fwd (collector-forwarding plan))
         (conds (plan-conditionals plan))
         (evac-failed (or evac-failed (g1-policy-evac-failed pol)))
         (hum-ref (when (and eager-humongous-p (null cset-owner)) (%g1p-humongous-ref pol)))
         (work (or work (%g1p-evac-work pol)))
         (evac-collector (if use-collection-phase plan nil))
         (evac-count 0)
         (evac-seen nil))
    ;; Drain deferred dirty cards before reading RSets!
    (%refine-plan-barriers (plan-barriers plan))
    (stratum-clear evac-failed)
    (when hum-ref (stratum-clear hum-ref))
    (reset-pending work)
    (flet ((in-my-cset-p (r)
             (if cset-bits
                 (= 1 (stratum-ref cset-bits (region-index r)))
                 (region-in-cset-p r))))
      (declare (inline in-my-cset-p))
      (flet ((do-evac ()
               (labels ((evac-ref (val)
                          (multiple-value-bind (addr ptr) (reference-address model val)
                            (unless (and ptr (in-allocator-p space addr)) (return-from evac-ref val))
                            (let ((src-reg (region-of space addr)))
                              ;; Track live humongous references for eager humongous reclaim
                              (when hum-ref
                                (let ((hidx (%humongous-head-index space src-reg)))
                                  (when (>= hidx 0)
                                    (setf (stratum-ref hum-ref hidx) 1))))
                              (unless (in-my-cset-p src-reg) (return-from evac-ref val))
                              (multiple-value-bind (target present) (forwarding-lookup fwd val)
                                (when present (return-from evac-ref (rebuild-reference model val target))))
                              (unless (evacuation-permitted-p model val)
                                (setf (stratum-ref evac-failed (region-index src-reg)) 1)
                                (unless (member addr evac-seen :test #'=)
                                  (push addr evac-seen)
                                  (push-pending work val addr))
                                (return-from evac-ref val))
                              (let* ((span (object-span model val))
                                     (age (1+ (region-age src-reg)))
                                     (dst-role (if (and allow-promote
                                                        (or (eq (region-role src-reg) :old)
                                                            (>= age (g1-policy-tenuring-threshold pol))))
                                                   :old :survivor))
                                     (dst-owner (if (eq dst-role :old) nil (region-owner-actor src-reg))))
                                (multiple-value-bind (dst ok)
                                    (region-reserve-object space span :role dst-role
                                                                      :owner-actor dst-owner
                                                                      :exclude-bits cset-bits)
                                  (unless ok
                                    (when (and allow-promote (eq dst-role :survivor))
                                      (multiple-value-bind (d2 ok2)
                                          (region-reserve-object space span :role :old
                                                                            :owner-actor nil
                                                                            :exclude-bits cset-bits)
                                        (setf dst d2 ok ok2))))
                                  (if ok
                                      (let ((moved (evacuate-object model val dst evac-collector fwd))
                                            (dst-reg (region-of space dst)))
                                        (when (and (eq dst-role :survivor) (< (region-age dst-reg) age))
                                          (setf (region-age dst-reg) age))
                                        (when (region-public-p space addr)
                                          (region-set-public space dst))
                                        (push-pending work moved dst)
                                        (incf evac-count)
                                        moved)
                                      (progn
                                        (setf (stratum-ref evac-failed (region-index src-reg)) 1)
                                        (unless (member addr evac-seen :test #'=)
                                          (push addr evac-seen)
                                          (push-pending work val addr))
                                        val)))))))
                        (repair-loc (owner loc)
                          (let* ((old (load-reference owner loc))
                                 (new (evac-ref old)))
                            (unless (eql old new)
                              (when use-collection-phase (begin-collection-mutation plan))
                              (store-reference owner loc new))
                            new)))
                 ;; 1. External roots & published roots
                 (when roots (map-root-references roots (lambda (owner loc) (repair-loc owner loc))))
                 (when extra-root-fn (funcall extra-root-fn (lambda (owner loc) (repair-loc owner loc))))
                 (when (and published-roots seed-published-roots-p)
                   (flet ((seed-pub (owner loc)
                            (let* ((a (load-reference owner loc))
                                   (moved (evac-ref (reference-at model a))))
                              (store-reference owner loc (reference-address model moved)))))
                     (declare (dynamic-extent #'seed-pub))
                     (participant-seed-roots published-roots nil #'seed-pub)))
                 ;; 2. Incoming RSet cards from non-CSet regions into CSet regions
                 (do-regions (r space)
                   (when (in-my-cset-p r)
                     (region-map-rset-cards space r
                       (lambda (cbase cend)
                         (let ((src-reg (region-of space cbase)))
                           (unless (or (in-my-cset-p src-reg)
                                       (eq (region-role src-reg) :free)
                                       (eq (region-role src-reg) :humongous-cont))
                             (map-allocator-range space cbase cend
                               (lambda (obj)
                                 (map-object-references model obj
                                   (lambda (loc)
                                     (let ((new (repair-loc model loc)))
                                       (multiple-value-bind (na ptr) (reference-address model new)
                                         (when (and ptr (in-allocator-p space na))
                                           (let ((dr (region-of space na)))
                                             (unless (or (eq src-reg dr) (eq dr r))
                                               (region-rset-add space dr (reference-location-address model loc)))))))))))))))))
                 ;; 3. Drain evacuated objects & rebuild outgoing RSets
                 (flet ((drain ()
                          (loop
                            (multiple-value-bind (obj ok) (pop-pending work)
                              (unless ok (return))
                              (let ((src-reg (region-of space (reference-address model obj))))
                                (map-object-references model obj
                                  (lambda (loc)
                                    (let ((new (repair-loc model loc)))
                                      (multiple-value-bind (na ptr) (reference-address model new)
                                        (when (and ptr (in-allocator-p space na))
                                          (let ((dr (region-of space na)))
                                            (unless (or (eq src-reg dr)
                                                        (and (in-my-cset-p dr)
                                                             (zerop (stratum-ref evac-failed (region-index dr)))))
                                              (region-rset-add space dr (reference-location-address model loc))))))))))))))
                   (drain)
                   ;; 4. Conditionals (weak/ephemeron/finalizer) — only for global pauses
                   (when (and conds (null cset-owner))
                     (resolve-conditionals conds model
                       (lambda (addr)
                         (or (not (in-allocator-p space addr))
                             (let ((r (region-of space addr)))
                               (or (not (in-my-cset-p r))
                                   (nth-value 1 (forwarding-lookup fwd (reference-at model addr)))
                                   (= 1 (stratum-ref evac-failed (region-index r)))))))
                       (lambda (addr) (evac-ref (reference-at model addr)))
                       #'drain)
                     (conditionals-repair-forwarded conds model fwd)))
                 ;; 5. Release evacuated CSet regions (unless evac-failed) + Eager Humongous Reclaim
                 (when use-collection-phase (begin-collection-mutation plan))
                 (let ((freed 0))
                   (do-regions (r space)
                     (when (in-my-cset-p r)
                       (unless cset-bits (setf (region-in-cset-p r) nil))
                       (if (= 1 (stratum-ref evac-failed (region-index r)))
                           (let ((starts (region-starts r))
                                 (rbase (region-base r))
                                 (gshift (region-space-grain-shift space)))
                             (flet ((scrub-idx (idx)
                                      (let ((addr (+ rbase (ash idx gshift))))
                                        (when (nth-value 1 (forwarding-lookup fwd (reference-at model addr)))
                                          (setf (stratum-ref starts idx) 0)
                                          (when (plusp (region-allocated-objects r))
                                            (decf (region-allocated-objects r)))
                                          (adjust-allocated-count space -1)))))
                               (declare (dynamic-extent #'scrub-idx))
                               (stratum-map-set-range starts 0 (stratum-cell-count starts) #'scrub-idx))
                             (when (region-young-role-p (region-role r))
                               (setf (region-role r) :old)))
                           (progn
                             (when (and (null cset-owner)
                                        (= (aref (%g1p-state pol) 0) (region-index r)))
                               (cas-u64-vector (%g1p-state pol) 0 (region-index r) +g1-no-region+))
                             (region-release space r)
                             (incf freed)))))
                   ;; Eager Humongous Reclamation (unreferenced :humongous-start with empty RSet)
                   (when (and hum-ref (not (mark-coord-active-p (plan-coordination plan))))
                     (do-regions (r space)
                       (when (and (eq (region-role r) :humongous-start)
                                  (null (region-owner-actor r))
                                  (zerop (stratum-ref hum-ref (region-index r)))
                                  (rset-empty-p (region-rset r)))
                         (region-release space r)
                         (atomic-inc-u64 (%g1p-state pol) 1)
                         (incf freed))))
                   (when published-roots
                     (participant-repair-forwarded published-roots model fwd)
                     (flet ((keep-pub-p (addr)
                              (and (in-allocator-p space addr)
                                   (let ((r (region-of space addr)))
                                     (and (not (eq (region-role r) :free))
                                          (not (null (region-owner-actor r)))
                                          (not (region-public-p space addr)))))))
                       (declare (dynamic-extent #'keep-pub-p))
                       (participant-retire-dead published-roots #'keep-pub-p)))
                   (unless cset-owner
                     (forwarding-clear fwd))
                   (values freed evac-count)))))
        (declare (dynamic-extent #'do-evac))
        (if use-collection-phase
            (call-in-collection-phase plan #'do-evac)
            (do-evac))))))

(defun g1-collect-young (plan roots)
  (let ((pol (plan-policy plan)))
    (setf (aref (%g1p-state pol) 0) +g1-no-region+)
    (g1-select-cset plan :include-young t :include-old nil)
    (multiple-value-bind (freed evac) (g1-evacuate-cset plan roots)
      (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-minors+)
      (clamsara::%stat-add (plan-stats plan) clamsara::+cstat-evacuated+ evac)
      (values freed evac))))

(defun g1-collect-mixed (plan roots &key pause-budget max-old-regions (min-reclaim-percent 5))
  (let ((pol (plan-policy plan)))
    (setf (aref (%g1p-state pol) 0) +g1-no-region+)
    (g1-select-cset plan :include-young t :include-old t
                         :pause-budget pause-budget
                         :max-old-regions max-old-regions
                         :min-reclaim-percent min-reclaim-percent)
    (multiple-value-bind (freed evac) (g1-evacuate-cset plan roots)
      (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-minors+)
      (clamsara::%stat-add (plan-stats plan) clamsara::+cstat-evacuated+ evac)
      (values freed evac))))

(defun g1-collect-full (plan roots &key published-roots)
  "Full mark + reclaim + compact across all regions."
  (g1-start-concurrent-mark plan roots)
  (g1-remark plan roots)
  (g1-cleanup plan)
  (let ((space (plan-mature plan))
        (pol (plan-policy plan)))
    (do-regions (r space)
      (when (and (region-young-role-p (region-role r))
                 (zerop (region-live-bytes r))
                 (zerop (let ((any 0))
                          (region-map-starts space r
                            (lambda (obj)
                              (when (region-mark-prev-p space (reference-address (collector-model plan) obj))
                                (incf any))))
                          any)))
        (when (= (aref (%g1p-state pol) 0) (region-index r))
          (setf (aref (%g1p-state pol) 0) +g1-no-region+))
        (region-release space r)))
    (setf (aref (%g1p-state pol) 0) +g1-no-region+)
    (g1-clear-cset-flags space)
    (when (plusp (region-space-free-count space))
      (do-regions (r space)
        (when (and (or (region-young-role-p (region-role r)) (eq (region-role r) :old))
                   (< (region-live-bytes r) (region-space-size space)))
          (setf (region-in-cset-p r) t)))
      (g1-evacuate-cset plan roots :published-roots published-roots :seed-published-roots-p nil))
    (when published-roots
      (flet ((keep-pub-p (addr)
               (and (in-allocator-p space addr)
                    (let ((r (region-of space addr)))
                      (and (not (eq (region-role r) :free))
                           (not (null (region-owner-actor r)))
                           (not (region-public-p space addr)))))))
        (declare (dynamic-extent #'keep-pub-p))
        (participant-retire-dead published-roots #'keep-pub-p)))
    (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-majors+)
    (values)))

;;; ---------------------------------------------------------------------------
;;; Pure CLOS Policy Double-Dispatch for G1-POLICY (Zero TYPEP!)
;;; ---------------------------------------------------------------------------
(defmethod policy-reserve ((pol g1-policy) plan bytes owner)
  (declare (ignore pol))
  (g1-reserve plan bytes owner))
(defmethod policy-reserve-shared ((pol g1-policy) plan bytes owner)
  (declare (ignore pol))
  (g1-reserve-shared plan bytes owner))
(defmethod policy-collect-minor ((pol g1-policy) plan roots &key owner)
  (declare (ignore pol owner))
  (g1-collect-young plan roots))
(defmethod policy-collect-major ((pol g1-policy) plan roots)
  (declare (ignore pol))
  (g1-collect-full plan roots))
