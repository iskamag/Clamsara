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

;;; 2. G1 Collector (Direct COLLECTOR-PLAN Subclass — Zero Policy Trampolines!)
(defconstant +g1-no-region+ #xffffffff)

(defclass g1-collector (collector-plan)
  ((evac-failed        :type host-bit-stratum :initarg :evac-failed :reader g1-evac-failed)
   (evac-pinned        :type host-bit-stratum :initarg :evac-pinned :reader %g1-evac-pinned)
   (humongous-ref      :type host-bit-stratum :initarg :humongous-ref :reader %g1p-humongous-ref)
   (evac-work          :type work-buffer :initarg :evac-work :reader %g1p-evac-work)
   (tenuring-threshold :type fixnum :initarg :tenuring-threshold :initform 2
                       :reader g1-tenuring-threshold)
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

(defun g1-eager-humongous-reclaimed (plan)
  (the fixnum (aref (%g1p-state plan) 1)))

(defun g1-collector-initargs (rspace &key (tenuring-threshold 2) (mixed-live-percent 80))
  (let ((rcount (region-space-count rspace))
        (cap (allocation-capacity rspace)))
    (list :evac-failed (make-host-bit-stratum rcount)
          :evac-pinned (make-host-bit-stratum cap)
          :humongous-ref (make-host-bit-stratum rcount)
          :evac-work (make-work-buffer (max 256 cap))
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
         (plan (apply #'make-instance 'g1-collector
                      :family family :model model :domain domain
                      :mature rspace :barriers barrier :coordination coord
                      :forwarding fwd :conditionals conditionals
                      (g1-collector-initargs rspace
                                             :tenuring-threshold tenuring-threshold
                                             :mixed-live-percent mixed-live-percent))))
    (validate-binding plan)
    (check-admitted-allocator plan rspace)
    (barrier-attach-plan barrier plan)
    (when bind-barrier (bind-barriers-if-supported model barrier nil))
    plan))

;;; ---------------------------------------------------------------------------
;;; Lock-Free Allocation Helpers (Canonical :EDEN / :OLD / :HUMONGOUS)
;;; ---------------------------------------------------------------------------
(defun g1-reserve (plan bytes &optional owner-actor)
  "Lock-free reservation in canonical :EDEN (or :HUMONGOUS for > half-region)."
  (declare (type fixnum bytes))
  (let* ((space (plan-mature plan))
         (st (%g1p-state plan))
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
         (regs (region-space-regions space))
         (scratch (%g1p-cset-scratch plan))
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

;;; ---------------------------------------------------------------------------
;;; Composable Region Evacuation Phases (Zero Consing, CLOS-Extensible!)
;;; ---------------------------------------------------------------------------
(defgeneric %cset-contains-p (cset region))
(defmethod %cset-contains-p ((cset null) (r heap-region))
  (declare (ignore cset))
  (region-in-cset-p r))
(defmethod %cset-contains-p ((cset host-bit-stratum) (r heap-region))
  (= 1 (stratum-ref cset (region-index r))))

(defgeneric %g1-seed-extra-roots (plan cset seed-published-p evac-fn))
(defmethod %g1-seed-extra-roots ((plan g1-collector) cset seed-published-p evac-fn)
  (declare (ignore plan cset seed-published-p evac-fn))
  (values))

(defgeneric %g1-after-cset-reclaim (plan))
(defmethod %g1-after-cset-reclaim ((plan g1-collector))
  (declare (ignore plan))
  (values))

(defun %g1-record-evac-failure (space src-reg addr val evac-failed pinned work)
  (setf (stratum-ref evac-failed (region-index src-reg)) 1)
  (let ((gidx (ash (the fixnum (- addr (allocator-base space)))
                   (- (region-space-grain-shift space)))))
    (when (stratum-test-and-set! pinned gidx)
      (push-pending work val addr)))
  val)

(defun %g1-evacuate-ref (plan space model fwd cset work evac-failed pinned hum-ref
                         allow-promote evac-collector val)
  "Evacuate one reference VAL if it targets CSET. Returns (VALUES new-val moved-p)."
  (multiple-value-bind (addr ptr) (reference-address model val)
    (unless (and ptr (in-allocator-p space addr))
      (return-from %g1-evacuate-ref (values val nil)))
    (let ((src-reg (region-of space addr)))
      (when hum-ref
        (let ((hidx (%humongous-head-index space src-reg)))
          (when (>= hidx 0) (setf (stratum-ref hum-ref hidx) 1))))
      (unless (%cset-contains-p cset src-reg)
        (return-from %g1-evacuate-ref (values val nil)))
      (multiple-value-bind (target present) (forwarding-lookup fwd val)
        (when present
          (return-from %g1-evacuate-ref (values (rebuild-reference model val target) nil))))
      (unless (evacuation-permitted-p model val)
        (return-from %g1-evacuate-ref
          (values (%g1-record-evac-failure space src-reg addr val evac-failed pinned work) nil)))
      (let* ((span (object-span model val))
             (age (1+ (region-age src-reg)))
             (dst-role (if (and allow-promote
                                (or (eq (region-role src-reg) :old)
                                    (>= age (g1-tenuring-threshold plan))))
                           :old :survivor))
             (dst-owner (if (eq dst-role :old) nil (region-owner-actor src-reg))))
        (multiple-value-bind (dst ok)
            (region-reserve-object space span :role dst-role :owner-actor dst-owner
                                              :exclude-bits cset)
          (when (and (not ok) allow-promote (eq dst-role :survivor))
            (multiple-value-setq (dst ok)
              (region-reserve-object space span :role :old :owner-actor nil :exclude-bits cset)))
          (if ok
              (let ((moved (evacuate-object model val dst evac-collector fwd))
                    (dst-reg (region-of space dst)))
                (when (and (eq dst-role :survivor) (< (region-age dst-reg) age))
                  (setf (region-age dst-reg) age))
                (when (region-public-p space addr)
                  (region-set-public space dst))
                (push-pending work moved dst)
                (values moved t))
              (values (%g1-record-evac-failure space src-reg addr val evac-failed pinned work)
                      nil)))))))

(defun %g1-scan-cset-rsets (space model cset repair-fn)
  "Scan incoming RSet cards from non-CSet regions into every region in CSET."
  (do-regions (r space)
    (when (%cset-contains-p cset r)
      (region-map-rset-cards space r
        (lambda (cbase cend)
          (let ((src-reg (region-of space cbase)))
            (unless (or (%cset-contains-p cset src-reg)
                        (eq (region-role src-reg) :free)
                        (eq (region-role src-reg) :humongous-cont))
              (map-allocator-range space cbase cend
                (lambda (obj)
                  (map-object-references model obj
                    (lambda (loc)
                      (let ((new (funcall repair-fn model loc)))
                        (multiple-value-bind (na ptr) (reference-address model new)
                          (when (and ptr (in-allocator-p space na))
                            (let ((dr (region-of space na)))
                              (unless (or (eq src-reg dr) (eq dr r))
                                (region-rset-add space dr (reference-location-address model loc))))))))))))))))))

(defun %g1-drain-evac-work (space model work cset evac-failed repair-fn)
  "Drain evacuated objects from WORK and maintain outgoing cross-region RSets."
  (loop
    (multiple-value-bind (obj ok) (pop-pending work)
      (unless ok (return))
      (let ((src-reg (region-of space (reference-address model obj))))
        (map-object-references model obj
          (lambda (loc)
            (let ((new (funcall repair-fn model loc)))
              (multiple-value-bind (na ptr) (reference-address model new)
                (when (and ptr (in-allocator-p space na))
                  (let ((dr (region-of space na)))
                    (unless (or (eq src-reg dr)
                                (and (%cset-contains-p cset dr)
                                     (zerop (stratum-ref evac-failed (region-index dr)))))
                      (region-rset-add space dr (reference-location-address model loc)))))))))))))

(defun %g1-scrub-evac-failed-region (space model fwd r)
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
      (setf (region-role r) :old))))

(defun %g1-reclaim-cset (plan space model fwd cset evac-failed hum-ref cset-owner)
  (let ((freed 0))
    (do-regions (r space)
      (when (%cset-contains-p cset r)
        (unless cset (setf (region-in-cset-p r) nil))
        (if (= 1 (stratum-ref evac-failed (region-index r)))
            (%g1-scrub-evac-failed-region space model fwd r)
            (progn
              (when (and (null cset-owner)
                         (= (aref (%g1p-state plan) 0) (region-index r)))
                (cas-u64-vector (%g1p-state plan) 0 (region-index r) +g1-no-region+))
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
          (atomic-inc-u64 (%g1p-state plan) 1)
          (incf freed))))
    (%g1-after-cset-reclaim plan)
    (unless cset-owner (forwarding-clear fwd))
    freed))

(defun g1-evacuate-cset (plan roots &key (allow-promote t) extra-root-fn
                                         (seed-published-roots-p t)
                                         cset-bits work evac-failed evac-pinned cset-owner
                                         (use-collection-phase t)
                                         (eager-humongous-p t))
  "Evacuate all regions in CSET (global REGION-IN-CSET-P or private CSET-BITS)."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (fwd (collector-forwarding plan))
         (conds (plan-conditionals plan))
         (evac-failed (or evac-failed (g1-evac-failed plan)))
         (pinned (or evac-pinned (%g1-evac-pinned plan)))
         (hum-ref (when (and eager-humongous-p (null cset-owner)) (%g1p-humongous-ref plan)))
         (work (or work (%g1p-evac-work plan)))
         (evac-collector (if use-collection-phase plan nil))
         (evac-count 0))
    (%refine-plan-barriers (plan-barriers plan))
    (stratum-clear evac-failed)
    (when hum-ref (stratum-clear hum-ref))
    (reset-pending work)
    (flet ((do-evac ()
             (labels ((evac-one (ref)
                        (multiple-value-bind (new moved)
                            (%g1-evacuate-ref plan space model fwd cset-bits work evac-failed
                                              pinned hum-ref allow-promote evac-collector ref)
                          (when moved (incf evac-count))
                          new))
                      (repair-loc (owner loc)
                        (let* ((old (load-reference owner loc))
                               (new (evac-one old)))
                          (unless (eql old new)
                            (when use-collection-phase (begin-collection-mutation plan))
                            (store-reference owner loc new))
                          new)))
               (declare (dynamic-extent #'evac-one #'repair-loc))
               (when roots (map-root-references roots #'repair-loc))
               (when extra-root-fn (funcall extra-root-fn #'repair-loc))
               (%g1-seed-extra-roots plan cset-bits seed-published-roots-p #'evac-one)
               (%g1-scan-cset-rsets space model cset-bits #'repair-loc)
               (flet ((drain ()
                        (%g1-drain-evac-work space model work cset-bits evac-failed #'repair-loc)))
                 (declare (dynamic-extent #'drain))
                 (drain)
                 (when (and conds (null cset-owner))
                   (resolve-conditionals conds model
                     (lambda (addr)
                       (or (not (in-allocator-p space addr))
                           (let ((r (region-of space addr)))
                             (or (not (%cset-contains-p cset-bits r))
                                 (nth-value 1 (forwarding-lookup fwd (reference-at model addr)))
                                 (= 1 (stratum-ref evac-failed (region-index r)))))))
                     (lambda (addr) (evac-one (reference-at model addr)))
                     #'drain)
                   (conditionals-repair-forwarded conds model fwd)))
               (when use-collection-phase (begin-collection-mutation plan))
               (let ((freed (%g1-reclaim-cset plan space model fwd cset-bits evac-failed hum-ref cset-owner)))
                 (when (stratum-next-set evac-failed 0)
                   (stratum-clear pinned))
                 (values freed evac-count)))))
      (declare (dynamic-extent #'do-evac))
      (if use-collection-phase
          (call-in-collection-phase plan #'do-evac)
          (do-evac)))))

(defun g1-collect-young (plan roots)
  (setf (aref (%g1p-state plan) 0) +g1-no-region+)
  (g1-select-cset plan :include-young t :include-old nil)
  (multiple-value-bind (freed evac) (g1-evacuate-cset plan roots)
    (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-minors+)
    (clamsara::%stat-add (plan-stats plan) clamsara::+cstat-evacuated+ evac)
    (values freed evac)))

(defun g1-collect-mixed (plan roots &key pause-budget max-old-regions (min-reclaim-percent 5))
  (setf (aref (%g1p-state plan) 0) +g1-no-region+)
  (g1-select-cset plan :include-young t :include-old t
                       :pause-budget pause-budget
                       :max-old-regions max-old-regions
                       :min-reclaim-percent min-reclaim-percent)
  (multiple-value-bind (freed evac) (g1-evacuate-cset plan roots)
    (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-minors+)
    (clamsara::%stat-add (plan-stats plan) clamsara::+cstat-evacuated+ evac)
    (values freed evac)))

(defun g1-collect-full (plan roots)
  "Full mark + reclaim + compact across all regions."
  (g1-start-concurrent-mark plan roots)
  (g1-remark plan roots)
  (g1-cleanup plan)
  (let ((space (plan-mature plan)))
    (do-regions (r space)
      (when (and (region-young-role-p (region-role r))
                 (zerop (region-live-bytes r))
                 (zerop (let ((any 0))
                          (region-map-starts space r
                            (lambda (obj)
                              (when (region-mark-prev-p space (reference-address (collector-model plan) obj))
                                (incf any))))
                          any)))
        (when (= (aref (%g1p-state plan) 0) (region-index r))
          (setf (aref (%g1p-state plan) 0) +g1-no-region+))
        (region-release space r)))
    (setf (aref (%g1p-state plan) 0) +g1-no-region+)
    (g1-clear-cset-flags space)
    (if (plusp (region-space-free-count space))
        (progn
          (do-regions (r space)
            (when (and (or (region-young-role-p (region-role r)) (eq (region-role r) :old))
                       (< (region-live-bytes r) (region-space-size space)))
              (setf (region-in-cset-p r) t)))
          (g1-evacuate-cset plan roots :seed-published-roots-p nil))
        (%g1-after-cset-reclaim plan))
    (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-majors+)
    (values)))

;;; Direct CLOS Collector Protocol on G1-COLLECTOR
(defmethod collector-reserve ((plan g1-collector) bytes &optional owner)
  (g1-reserve plan bytes owner))
(defmethod collector-reserve-shared ((plan g1-collector) bytes &optional owner)
  (g1-reserve-shared plan bytes owner))
(defmethod collect-body ((plan g1-collector) roots)
  (g1-collect-young plan roots))
(defmethod collect-major-body ((plan g1-collector) roots)
  (g1-collect-full plan roots))
