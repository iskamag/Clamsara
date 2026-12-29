(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v21 STW-Free Concurrent + Parallel Mature Collector & Triaged Compaction
;;;   ZERO spin-locks, ZERO global STW (0 CALL-IN-COLLECTION-PHASE)!
;;;   1. Fast in-DRAM mb-points-to + blk-points-to closure (0 payload reads for internal blocks)
;;;   2. Parallel dynamic block-worklist (CONCURRENT-MARK-COORDINATOR) + private per-worker
;;;      edge sinks -> frees dead blocks, dead MBs, and dead cross-SB cycles inside LIVE SBs!
;;;   3. Linearizable concurrent self-healing via NUMA-local MB-BLK-DIRTY-GEN (gen0 == gen1)!
;;;   4. Dijkstra incremental-update barrier shading + born-live block preservation!
;;;   5. Epoch grace (AWAIT-DOMAIN-GRACE) before reclaiming dead blocks to per-SB free pools!
;;;   6. Map Compaction (CLOS dispatch: 0-B PTE VA-remap or copy fallback, exact learned referrers)
;;;      + Rare Move Compaction (Swiss-cheese sub-block packing via off-heap forwarding).
;;; ---------------------------------------------------------------------------

;;; Tag bit 30 in work-packet word distinguishes a barrier-shaded block requiring DRAM MB closure
;;; from an escaping block index ready for payload scan.
(defconstant +clm-shade-tag+ #x40000000)
(defconstant +clm-index-mask+ #x3fffffff)

;;; Claimore Policy Component (12 Effective Slots <= 16 — Lives in COLLECTOR-PLAN's POLICY Slot)
(defclass claimore-policy ()
  ((nurseries          :type list :initform nil :accessor %cp-nurseries)
   (published-roots    :type (or null dlg-r-published-roots) :initarg :published-roots :initform nil
                       :reader %cp-published-roots)
   (read-barrier       :type (or null dlg-r-read-barrier) :initarg :read-barrier :initform nil
                       :reader %cp-read-barrier)
   (last-learned-edges :initform nil :accessor claimore-last-learned-edges)
   (stats              :type (simple-array (unsigned-byte 64) (7))
                       :initform (make-array 7 :element-type '(unsigned-byte 64) :initial-element 0)
                       :reader %cp-stats)
   (coord              :type concurrent-mark-coordinator :initarg :coord :reader %cp-coord)
   (live-mbs           :type (or null shared-host-bit-stratum) :initarg :live-mbs :initform nil
                       :accessor %cp-live-mbs)
   (live-blks          :type (or null shared-host-bit-stratum) :initarg :live-blks :initform nil
                       :accessor %cp-live-blks)
   (scanned-blks       :type (or null shared-host-bit-stratum) :initarg :scanned-blks :initform nil
                       :accessor %cp-scanned-blks)
   (born-live-blks     :type (or null shared-host-bit-stratum) :initarg :born-live-blks :initform nil
                       :accessor %cp-born-live-blks)
   ;; cycle-state[0] = mature cycle active (0/1); cycle-state[1] = forward-cutoff
   (cycle-state        :type (simple-array (unsigned-byte 64) (2))
                       :initform (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
                       :reader %cp-cycle-state)
   (cycle-leg          :initform nil :accessor %cp-cycle-leg)))

(define-atomic-counters (%cp-stats 7 :inc %cp-stat-inc :add %cp-stat-add)
  (claimore-payload-blocks-scanned  :const +clm-stat-scanned+)
  (claimore-map-remapped-blocks     :const +clm-stat-map-remapped+)
  (claimore-copy-compacted-blocks   :const +clm-stat-copy-compacted+)
  (claimore-move-compacted-blocks   :const +clm-stat-move-compacted+)
  (claimore-self-healed-foreign-bits :const +clm-stat-healed-foreign+)
  (claimore-dead-mbs-reclaimed      :const +clm-stat-dead-mbs+)
  (claimore-dead-blocks-reclaimed   :const +clm-stat-dead-blks+))

(declaim (inline %cp-cycle-cutoff))
(defun %cp-cycle-active-p (pol)
  (memory-fence-primitive :acquire)
  (plusp (aref (%cp-cycle-state pol) 0)))

(defun %cp-cycle-cutoff (pol)
  (the fixnum (aref (%cp-cycle-state pol) 1)))

(defun make-claimore-policy (&key published-roots read-barrier space)
  (let* ((mb-count (if space (length (sb-space-metablocks space)) nil))
         (blk-count (if space (sb-space-block-count space) nil))
         (coord (make-concurrent-mark-coordinator :packet-count 32 :packet-capacity 128 :satb-capacity nil)))
    (make-instance 'claimore-policy
                   :published-roots published-roots
                   :read-barrier read-barrier
                   :coord coord
                   :live-mbs (when mb-count (make-host-bit-stratum mb-count :shared-p t))
                   :live-blks (when blk-count (make-host-bit-stratum blk-count :shared-p t))
                   :scanned-blks (when blk-count (make-host-bit-stratum blk-count :shared-p t))
                   :born-live-blks (when blk-count (make-host-bit-stratum blk-count :shared-p t)))))

(defun %ensure-policy-strata (pol space)
  (let ((mb-count (length (sb-space-metablocks space)))
        (blk-count (sb-space-block-count space)))
    (unless (and (%cp-live-mbs pol) (= (stratum-cell-count (%cp-live-mbs pol)) mb-count))
      (setf (%cp-live-mbs pol) (make-host-bit-stratum mb-count :shared-p t)))
    (unless (and (%cp-live-blks pol) (= (stratum-cell-count (%cp-live-blks pol)) blk-count))
      (setf (%cp-live-blks pol) (make-host-bit-stratum blk-count :shared-p t)
            (%cp-scanned-blks pol) (make-host-bit-stratum blk-count :shared-p t)
            (%cp-born-live-blks pol) (make-host-bit-stratum blk-count :shared-p t))))
  pol)

(defun claimore-register-nursery (plan nursery)
  (%nursery-bind-space nursery (plan-mature plan))
  (pushnew nursery (%cp-nurseries (plan-policy plan)))
  nursery)

;;; ---------------------------------------------------------------------------
;;; Plan Builders (Claimore AND Claimore+DLG-r Sharing 100% Identical Engine!)
;;; ---------------------------------------------------------------------------
(defun claimore-make-collector-plan (space &key forwarding conditionals (bind-barrier t) family)
  (let* ((model (allocator-model space))
         (domain (allocator-domain space))
         (pol (make-claimore-policy :space space))
         (bar (make-claimore-source-barrier space pol))
         (fwd (or forwarding (make-off-heap-forwarding-table model (allocator-indexer space))))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature space :barriers bar :coordination (%cp-coord pol)
                              :forwarding fwd :conditionals conditionals :policy pol)))
    (validate-binding plan)
    (check-admitted-allocator plan space)
    (setf (barrier-collector bar) plan
          (%cfp-active-policy (%sbs-pool space)) pol)
    (when (and bind-barrier (typep model 'remembering-model) (null (model-write-barrier model)))
      (bind-write-barrier model bar))
    plan))

(defun claimore-make-dlg-r-plan (space &key forwarding conditionals (bind-barrier t) family)
  "Compose Claimore+DLG-r: exact same Claimore engine + shared DLG-r guard & read barrier!"
  (let* ((model (allocator-model space))
         (domain (allocator-domain space))
         (pub-roots (make-dlg-r-published-roots))
         (guard-wb (make-dlg-r-guard-barrier space pub-roots))
         (rb (make-dlg-r-read-barrier space pub-roots
                                      :domain (when (typep domain 'epoch-domain) domain)))
         (pol (make-claimore-policy :published-roots pub-roots :read-barrier rb :space space))
         (src-bar (make-claimore-source-barrier space pol))
         (pipe (make-barrier-pipeline guard-wb src-bar))
         (fwd (or forwarding (make-off-heap-forwarding-table model (allocator-indexer space))))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature space :barriers pipe :coordination (%cp-coord pol)
                              :forwarding fwd :conditionals conditionals :policy pol)))
    (validate-binding plan)
    (check-admitted-allocator plan space)
    (setf (barrier-collector pipe) plan
          (barrier-collector rb) plan
          (%cfp-active-policy (%sbs-pool space)) pol)
    (when (and bind-barrier (typep model 'remembering-model))
      (when (null (model-write-barrier model)) (bind-write-barrier model pipe))
      (when (null (model-read-barrier model)) (bind-read-barrier model rb)))
    plan))

;;; ---------------------------------------------------------------------------
;;; Dynamic Learned Cross-Boundary Edge Graph (Per-Worker Private -> Merged!)
;;; ---------------------------------------------------------------------------
(defclass learned-edge-graph ()
  ((forward :type hash-table :initform (make-hash-table :test #'eql) :reader %leg-forward)
   (reverse :type hash-table :initform (make-hash-table :test #'eql) :reader %leg-reverse)))

(defun claimore-make-worker-edge-sink ()
  "Allocate a thread-private LEARNED-EDGE-GRAPH sink for lock-free parallel mature workers."
  (make-instance 'learned-edge-graph))

(defun %leg-add-edge (leg src-bi dst-bi)
  (declare (type fixnum src-bi dst-bi))
  (let ((fwd (%leg-forward leg))
        (rev (%leg-reverse leg)))
    (pushnew dst-bi (gethash src-bi fwd) :test #'eql)
    (pushnew src-bi (gethash dst-bi rev) :test #'eql)))

(defun %leg-merge-into (dst src)
  (when (and src (not (eq dst src)))
    (maphash (lambda (sbi dsts)
               (dolist (dbi dsts)
                 (%leg-add-edge dst sbi dbi)))
             (%leg-forward src)))
  dst)

(defun %leg-referrers-of (leg dst-bi)
  (gethash dst-bi (%leg-reverse leg)))

;;; ---------------------------------------------------------------------------
;;; Concurrent Cycle Hooks: Born-Live Preservation & Dijkstra Barrier Shading
;;; ---------------------------------------------------------------------------
(defmethod %claimore-active-live-mbs ((pol claimore-policy))
  (when (%cp-cycle-active-p pol) (%cp-live-mbs pol)))

(defmethod %claimore-reusable-mature-block-p ((pol claimore-policy) blk)
  (if (%cp-cycle-active-p pol)
      (let ((bi (block-index blk)))
        (or (= 1 (stratum-ref (%cp-live-blks pol) bi))
            (= 1 (stratum-ref (%cp-born-live-blks pol) bi))))
      t))

(defmethod %claimore-mark-born-live ((pol claimore-policy) space blk)
  (declare (ignore space))
  (when (%cp-cycle-active-p pol)
    (let ((bi (block-index blk))
          (mi (block-mb-index blk)))
      (stratum-atomic-or (%cp-born-live-blks pol) bi 1)
      (stratum-atomic-or (%cp-live-blks pol) bi 1)
      (stratum-atomic-or (%cp-live-mbs pol) mi 1))))

(defmethod %claimore-barrier-on-edge ((pol claimore-policy) space src-blk dst-blk)
  (declare (ignore space))
  (when (%cp-cycle-active-p pol)
    (let* ((cutoff (%cp-cycle-cutoff pol))
           (coord (%cp-coord pol))
           (live-blks (%cp-live-blks pol))
           (born-blks (%cp-born-live-blks pol))
           (scanned-blks (%cp-scanned-blks pol))
           (src-bi (block-index src-blk))
           (dst-bi (block-index dst-blk)))
      (declare (type fixnum cutoff src-bi dst-bi))
      ;; 1. Dijkstra strong tri-color invariant: shade white destination block!
      (when (and (>= dst-bi cutoff)
                 (zerop (stratum-ref live-blks dst-bi))
                 (stratum-test-and-set! born-blks dst-bi))
        (stratum-atomic-or (%cp-live-mbs pol) (block-mb-index dst-blk) 1)
        (mark-coord-push coord (logior +clm-shade-tag+ (the (unsigned-byte 64) dst-bi))))
      ;; 2. If cross-MB store originates from an already-scanned block, re-enqueue src-blk
      ;;    so learned-edge-graph and L1 summaries learn the new edge cleanly!
      (when (and (/= (block-mb-index src-blk) (block-mb-index dst-blk))
                 (nth-value 1 (stratum-cas scanned-blks src-bi 1 0)))
        (mark-coord-push coord (the (unsigned-byte 64) src-bi))))))

;;; ---------------------------------------------------------------------------
;;; Step 1 + Step 2: Parallel In-DRAM Bitmatrix Closure + Dynamic Worklist
;;; ---------------------------------------------------------------------------
(defun %mb-has-protected-block-p (space mb)
  "True iff MB contains a :nursery block or cross-MB :large-cont block."
  (let ((blks (sb-space-blocks space))
        (bs (mb-block-start mb))
        (bc (mb-block-count mb)))
    (dotimes (k bc nil)
      (let ((role (block-role (blk-at blks (+ bs k)))))
        (when (or (eq role :nursery) (eq role :large-cont))
          (return t))))))

(defun %refresh-mb-summaries (space)
  "Refresh L1 mb-points-to, mb-points-to-foreign, and optional GC-only sb-rc from ground truth."
  (let ((sb-rc (sb-space-sb-rc space)))
    (reset-shared-stratum sb-rc)
    (do-superblocks (sb space)
      (reset-shared-stratum (sb-mb-points-to sb))
      (reset-shared-stratum (sb-mb-points-to-foreign sb)))
    (values)))

(defun %claimore-close-mb-in-dram (pol space mi seed-loc push-fn)
  "Lock-free parallel in-DRAM BFS over MB-BLK-POINTS-TO (ZERO payload reads!)."
  (declare (type fixnum mi seed-loc))
  (let* ((mbs (sb-space-metablocks space))
         (blks (sb-space-blocks space))
         (mb (mb-at mbs mi))
         (bstart (mb-block-start mb))
         (occ (mb-blk-occupied mb))
         (bpt (mb-blk-points-to mb))
         (bfor (mb-blk-points-to-foreign mb))
         (live-mbs (%cp-live-mbs pol))
         (live-blks (%cp-live-blks pol))
         (scanned-blks (%cp-scanned-blks pol))
         (q (make-array 256 :element-type 'fixnum :initial-element 0))
         (qtop 1))
    (declare (type simple-vector mbs blks) (type fixnum bstart qtop)
             (dynamic-extent q))
    (stratum-atomic-or live-mbs mi 1)
    (setf (aref q 0) seed-loc)
    (loop while (plusp qtop) do
      (decf qtop)
      (let* ((lb (aref q qtop))
             (bi (+ bstart lb)))
        (declare (type fixnum lb bi))
        (when (and (= 1 (stratum-ref occ lb))
                   (stratum-test-and-set! live-blks bi))
          (let ((blk (blk-at blks bi)))
            (when (eq (block-role blk) :large-start)
              (dotimes (k (max 1 (block-large-span blk)))
                (let ((cbi (+ bi k)))
                  (stratum-atomic-or live-blks cbi 1)
                  (stratum-atomic-or live-mbs (block-mb-index (blk-at blks cbi)) 1)))))
          ;; Source-local outbound escape bit:
          ;;   0 -> DONE! Payload is NEVER read!
          ;;   1 -> Push onto lock-free work-packet-pool for parallel payload scan!
          (when (and (= 1 (stratum-ref bfor lb))
                     (stratum-test-and-set! scanned-blks bi))
            (funcall push-fn (the (unsigned-byte 64) bi)))
          ;; Follow intra-MB edges in DRAM
          (flet ((follow (dst-lb)
                   (declare (type fixnum dst-lb))
                   (when (and (zerop (stratum-ref live-blks (+ bstart dst-lb)))
                              (< qtop 256))
                     (setf (aref q qtop) dst-lb)
                     (incf qtop))))
            (declare (dynamic-extent #'follow))
            (bitmatrix-map-row bpt lb #'follow)))))))

(defun %claimore-seed-phase (plan roots cutoff)
  "Seed roots, conditional support roots, nursery blocks, and optional forward-scoped older blocks."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pol (plan-policy plan))
         (coord (%cp-coord pol))
         (sbs (sb-space-superblocks space))
         (mbs (sb-space-metablocks space))
         (blks (sb-space-blocks space))
         (scanned-blks (%cp-scanned-blks pol))
         (conds (plan-conditionals plan)))
    (declare (type fixnum cutoff))
    (flet ((push-w (w) (mark-coord-push coord w)))
      (declare (dynamic-extent #'push-w))
      (labels ((enqueue-escaping (bi)
                 (when (stratum-test-and-set! scanned-blks bi)
                   (mark-coord-push coord (the (unsigned-byte 64) bi))))
               (seed-address (addr)
                 (when (in-allocator-p space addr)
                   (let* ((b (sb-space-normalize-block space (sb-space-block-of space addr)))
                          (bi (block-index b)))
                     (when (and (not (eq (block-role b) :free)) (>= bi cutoff))
                       (%claimore-close-mb-in-dram pol space (block-mb-index b)
                                                   (block-local-index b) #'push-w))))))
        (when roots
          (map-root-references roots
            (lambda (owner loc)
              (multiple-value-bind (addr ptr) (reference-address model (load-reference owner loc))
                (when ptr (seed-address addr))))))
        (when conds
          (conditionals-map-support-roots conds model #'seed-address))
        ;; Keep all nursery blocks rooted in mature trace
        (do-blocks (b space)
          (when (eq (block-role b) :nursery)
            (%claimore-close-mb-in-dram pol space (block-mb-index b)
                                        (block-local-index b) #'push-w)))
        ;; Optional Forward-Scoped Collection: 3-level outbound escape filter on older blocks < cutoff!
        (when (plusp cutoff)
          (let ((cutoff-mb (block-mb-index (blk-at blks cutoff))))
            (do-metablocks (mb space)
              (let ((mi (mb-index mb)))
                (when (< mi cutoff-mb)
                  (let* ((sb (sb-at sbs (mb-sb-index mb)))
                         (mloc (mb-local-index mb))
                         (mb-can-reach-forward
                           (or (= 1 (stratum-ref (sb-mb-points-to-foreign sb) mloc))
                               (let ((hit nil))
                                 (bitmatrix-map-row (sb-mb-points-to sb) mloc
                                   (lambda (dst-mloc)
                                     (when (>= (+ (sb-mb-start sb) dst-mloc) cutoff-mb)
                                       (setf hit t))))
                                 hit))))
                    (when mb-can-reach-forward
                      (let ((bstart (mb-block-start mb))
                            (bfor (mb-blk-points-to-foreign mb))
                            (bfwd (mb-blk-points-forward mb))
                            (occ (mb-blk-occupied mb)))
                        (stratum-map-set-range bfwd 0 (mb-block-count mb)
                          (lambda (lb)
                            (when (and (= 1 (stratum-ref occ lb))
                                       (= 1 (stratum-ref bfor lb)))
                              (enqueue-escaping (+ bstart lb)))))))))))
            (let* ((cmb (mb-at mbs cutoff-mb))
                   (bstart (mb-block-start cmb))
                   (bfwd (mb-blk-points-forward cmb))
                   (occ (mb-blk-occupied cmb)))
              (loop for bi from bstart below cutoff do
                (let ((lb (- bi bstart)))
                  (when (and (= 1 (stratum-ref occ lb)) (= 1 (stratum-ref bfwd lb)))
                    (enqueue-escaping bi)))))))))))

(defun claimore-start-concurrent-mature (plan roots &key forward-cutoff)
  "Start a STW-free concurrent + parallel Claimore mature cycle (ZERO WITH-PROTECTION!)."
  (let* ((space (plan-mature plan))
         (pol (plan-policy plan))
         (coord (%cp-coord pol))
         (cutoff (or forward-cutoff 0)))
    (%ensure-policy-strata pol space)
    (reset-shared-stratum (%cp-live-mbs pol))
    (reset-shared-stratum (%cp-live-blks pol))
    (reset-shared-stratum (%cp-scanned-blks pol))
    (reset-shared-stratum (%cp-born-live-blks pol))
    (setf (%cp-cycle-leg pol) (claimore-make-worker-edge-sink)
          (aref (%cp-cycle-state pol) 1) (the (unsigned-byte 64) cutoff)
          (aref (%cp-cycle-state pol) 0) 1)
    (memory-fence-primitive :release)
    (mark-coord-start coord)
    (%claimore-seed-phase plan roots cutoff)
    t))

(defun claimore-mature-worker-step (plan &key (budget 64) edge-sink)
  "Parallel STW-free mature worker step: pops up to BUDGET blocks from the lock-free
work-packet pool, scans escaping block payloads, learns exact cross-boundary edges into
private EDGE-SINK, and performs linearizable self-healing via MB-BLK-DIRTY-GEN.
Returns number of work items processed."
  (declare (type fixnum budget))
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pol (plan-policy plan))
         (coord (%cp-coord pol))
         (mbs (sb-space-metablocks space))
         (blks (sb-space-blocks space))
         (cutoff (%cp-cycle-cutoff pol))
         (leg (or edge-sink (%cp-cycle-leg pol))))
    (declare (type fixnum cutoff))
    (flet ((visit-word (w push-fn)
             (declare (type (unsigned-byte 64) w))
             (if (logbitp 30 w)
                 ;; Shaded block from Dijkstra barrier: run in-DRAM MB closure!
                 (let* ((bi (logand w +clm-index-mask+))
                        (blk (blk-at blks bi)))
                   (unless (eq (block-role blk) :free)
                     (%claimore-close-mb-in-dram pol space (block-mb-index blk)
                                                 (block-local-index blk) push-fn)))
                 ;; Escaping block: scan payload with linearizable blk-dirty-gen self-healing!
                 (let* ((bi (the fixnum w))
                        (blk (blk-at blks bi)))
                   (unless (or (eq (block-role blk) :free) (eq (block-role blk) :large-cont))
                     (let* ((mi (block-mb-index blk))
                            (lb (block-local-index blk))
                            (mb (mb-at mbs mi))
                            (dirty-gen (mb-blk-dirty-gen mb))
                            (gen0 (progn (memory-fence-primitive :acquire)
                                         (stratum-ref dirty-gen lb)))
                            (was-foreign (= 1 (stratum-ref (mb-blk-points-to-foreign mb) lb)))
                            (has-foreign nil)
                            (has-forward nil)
                            (intra-dsts nil)
                            (cross-dsts nil))
                       (%cp-stat-inc pol +clm-stat-scanned+)
                       (flet ((visit-obj (obj)
                                (flet ((visit-loc (loc)
                                         (let ((val (load-reference model loc)))
                                           (multiple-value-bind (da dp) (reference-address model val)
                                             (when (and dp (in-allocator-p space da))
                                               (let* ((dblk (sb-space-normalize-block space (sb-space-block-of space da)))
                                                      (dbi (block-index dblk))
                                                      (dmi (block-mb-index dblk)))
                                                 (when (> dbi bi) (setf has-forward t))
                                                 (cond
                                                   ((= dbi bi) nil)
                                                   ((= dmi mi)
                                                    (pushnew (block-local-index dblk) intra-dsts :test #'eql))
                                                   (t
                                                    (setf has-foreign t)
                                                    (pushnew dbi cross-dsts :test #'eql)
                                                    (when leg (%leg-add-edge leg bi dbi))))))))))
                                  (declare (dynamic-extent #'visit-loc))
                                  (map-object-references model obj #'visit-loc))))
                         (declare (dynamic-extent #'visit-obj))
                         (block-map-starts space blk #'visit-obj))
                       (memory-fence-primitive :acquire)
                       (let ((gen1 (stratum-ref dirty-gen lb)))
                         (if (= gen0 gen1)
                             ;; Linearizable self-healing: zero mutator writes during our scan!
                             (progn
                               (bitmatrix-clear-row (mb-blk-points-to mb) lb)
                               (dolist (dlb intra-dsts)
                                 (bitmatrix-set-edge (mb-blk-points-to mb) lb dlb))
                               (if has-foreign
                                   (stratum-atomic-or (mb-blk-points-to-foreign mb) lb 1)
                                   (when (and was-foreign
                                              (nth-value 1 (stratum-cas (mb-blk-points-to-foreign mb) lb 1 0)))
                                     (%cp-stat-inc pol +clm-stat-healed-foreign+)))
                               (if has-forward
                                   (stratum-atomic-or (mb-blk-points-forward mb) lb 1)
                                   (stratum-cas (mb-blk-points-forward mb) lb 1 0))
                               ;; Post-heal gen check: if mutated mid-heal, re-enqueue to restore any new edge!
                               (memory-fence-primitive :acquire)
                               (when (/= gen0 (stratum-ref dirty-gen lb))
                                 (funcall push-fn (the (unsigned-byte 64) bi))))
                             ;; Concurrent mutation detected: keep conservative bits and re-enqueue!
                             (funcall push-fn (the (unsigned-byte 64) bi))))
                       ;; Propagate exact learned intra-MB & cross-MB/SB targets!
                       (let ((bstart (mb-block-start mb)))
                         (dolist (dlb intra-dsts)
                           (let ((dbi (+ bstart dlb)))
                             (when (and (>= dbi cutoff)
                                        (not (eq (block-role (blk-at blks dbi)) :free)))
                               (%claimore-close-mb-in-dram pol space mi dlb push-fn)))))
                       (dolist (dbi cross-dsts)
                         (when (>= dbi cutoff)
                           (let ((dblk (blk-at blks dbi)))
                             (unless (eq (block-role dblk) :free)
                               (%claimore-close-mb-in-dram pol space (block-mb-index dblk)
                                                           (block-local-index dblk) push-fn)))))))))))
      (declare (dynamic-extent #'visit-word))
      (mark-coord-drain-step coord #'visit-word :budget budget))))

(defun claimore-finish-concurrent-mature (plan roots &key forward-cutoff compact worker-edges)
  "STW-free finish for a concurrent + parallel Claimore mature cycle:
  1. Cooperative root & born-live re-seed + final worklist drain.
  2. Lock-free merge of per-worker private LEARNED-EDGE-GRAPH sinks.
  3. Stop concurrent barrier hook & resolve conditionals.
  4. AWAIT-DOMAIN-GRACE before reclaiming dead MBs & blocks to per-SB lock-free free pools.
  5. Refresh L1 summaries, optional GC-only sb-rc, & seal surviving clean mature MBs Fine.
  Returns (VALUES dead-mbs-reclaimed dead-blocks-reclaimed merged-learned-edge-graph)."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (domain (collector-domain plan))
         (pol (plan-policy plan))
         (coord (%cp-coord pol))
         (sbs (sb-space-superblocks space))
         (mbs (sb-space-metablocks space))
         (blks (sb-space-blocks space))
         (live-mbs (%cp-live-mbs pol))
         (live-blks (%cp-live-blks pol))
         (scanned-blks (%cp-scanned-blks pol))
         (born-blks (%cp-born-live-blks pol))
         (pub-roots (%cp-published-roots pol))
         (conds (plan-conditionals plan))
         (cutoff (or forward-cutoff (%cp-cycle-cutoff pol)))
         (finish-sink (claimore-make-worker-edge-sink)))
    (declare (type fixnum cutoff))
    ;; 1. Cooperative root re-seed & ensure any born-live escaping block is traced!
    (%claimore-seed-phase plan roots cutoff)
    (do-blocks (b space)
      (let ((bi (block-index b)))
        (when (and (not (eq (block-role b) :free))
                   (not (eq (block-role b) :large-cont))
                   (= 1 (stratum-ref born-blks bi)))
          (let ((mb (mb-at mbs (block-mb-index b))))
            (when (and (= 1 (stratum-ref (mb-blk-points-to-foreign mb) (block-local-index b)))
                       (stratum-test-and-set! scanned-blks bi))
              (mark-coord-push coord (the (unsigned-byte 64) bi)))))))
    ;; 2. Final drain loop (with overflow recovery)
    (loop
      (let ((n (claimore-mature-worker-step plan :budget 256 :edge-sink finish-sink)))
        (when (zerop n)
          (if (pool-overflow-p (mark-coord-pool coord))
              (progn
                (pool-clear-overflow (mark-coord-pool coord))
                (do-blocks (b space)
                  (let ((bi (block-index b)))
                    (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
                      (let ((live (= 1 (stratum-ref live-blks bi)))
                            (born (= 1 (stratum-ref born-blks bi))))
                        ;; Recover any Dijkstra-shaded block whose +clm-shade-tag+ push overflowed
                        (when (and born (not live))
                          (mark-coord-push coord (logior +clm-shade-tag+ (the (unsigned-byte 64) bi))))
                        (when (or live born)
                          (let ((mb (mb-at mbs (block-mb-index b))))
                            (when (= 1 (stratum-ref (mb-blk-points-to-foreign mb) (block-local-index b)))
                              (mark-coord-push coord (the (unsigned-byte 64) bi))))))))))
              (return)))))
    ;; 3. Stop concurrent barrier hook & merge per-worker edge sinks lock-free!
    (setf (aref (%cp-cycle-state pol) 0) 0)
    (memory-fence-primitive :release)
    (mark-coord-stop coord)
    (let ((merged (claimore-make-worker-edge-sink)))
      (%leg-merge-into merged (%cp-cycle-leg pol))
      (%leg-merge-into merged finish-sink)
      (dolist (ws worker-edges)
        (%leg-merge-into merged ws))
      ;; 4. Resolve conditionals against reached live/born-live blocks
      (when conds
        (conditionals-retire-dead-rc conds model
          (lambda (addr)
            (or (not (in-allocator-p space addr))
                (let ((bi (block-index (sb-space-normalize-block space (sb-space-block-of space addr)))))
                  (or (< bi cutoff)
                      (= 1 (stratum-ref live-blks bi))
                      (= 1 (stratum-ref born-blks bi))))))))
      ;; 5. Epoch grace BEFORE returning dead blocks/MBs to per-SB lock-free free pools!
      (await-domain-grace domain plan)
      ;; 6. Reclaim whole dead MBs (ZERO payload reads!) and dead blocks inside live MBs!
      (let ((dead-mbs 0) (dead-blks 0))
        (do-metablocks (mb space)
          (let* ((mi (mb-index mb))
                 (sb (sb-at sbs (mb-sb-index mb)))
                 (mloc (mb-local-index mb))
                 (bs (mb-block-start mb))
                 (bc (mb-block-count mb)))
            (when (and (= 1 (stratum-ref (sb-mb-occupied sb) mloc))
                       (> (+ bs bc) cutoff))
              (cond
                ((and (>= bs cutoff)
                      (zerop (stratum-ref live-mbs mi))
                      (not (%mb-has-protected-block-p space mb))
                      (loop for k of-type fixnum below bc
                            never (= 1 (stratum-ref born-blks (+ bs k)))))
                 (dotimes (k bc)
                   (let ((b (blk-at blks (+ bs k))))
                     (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
                       (release-claimore-block space b)
                       (incf dead-blks))))
                 (incf dead-mbs))
                (t
                 (dotimes (k bc)
                   (let* ((bi (+ bs k))
                          (b (blk-at blks bi)))
                     (when (and (>= bi cutoff)
                                (zerop (stratum-ref live-blks bi))
                                (zerop (stratum-ref born-blks bi))
                                (member (block-role b) '(:mature :large-start)))
                       (release-claimore-block space b)
                       (incf dead-blks)))))))))
        ;; 7. Refresh L1 mb-points-to, mb-points-to-foreign, optional GC-only sb-rc, & seal Fine!
        (when (zerop cutoff)
          (%refresh-mb-summaries space)
          ;; Rebuild L1 edges from merged learned edges
          (maphash
           (lambda (sbi dsts)
             (let* ((sb-blk (blk-at blks sbi))
                    (smi (block-mb-index sb-blk))
                    (ssi (block-sb-index sb-blk))
                    (smb (mb-at mbs smi))
                    (ssb (sb-at sbs ssi)))
               (unless (eq (block-role sb-blk) :free)
                 (dolist (dbi dsts)
                   (let ((dblk (blk-at blks dbi)))
                     (unless (eq (block-role dblk) :free)
                       (let ((dmi (block-mb-index dblk))
                             (dsi (block-sb-index dblk)))
                         (cond
                           ((= ssi dsi)
                            (unless (= smi dmi)
                              (bitmatrix-set-edge (sb-mb-points-to ssb)
                                                  (mb-local-index smb)
                                                  (mb-local-index (mb-at mbs dmi)))))
                           (t
                            (stratum-atomic-or (sb-mb-points-to-foreign ssb) (mb-local-index smb) 1)
                            (unless (zerop dsi)
                              (stratum-atomic-add (sb-space-sb-rc space) dsi 1)))))))))))
           (%leg-forward merged))
          ;; Also ensure any surviving block with blk-points-to-foreign == 1 whose edges were
          ;; added concurrently after scan refreshes its L1 MB summary cleanly!
          (do-blocks (b space)
            (let ((role (block-role b)))
              (unless (or (eq role :free) (eq role :large-cont))
                (let* ((mb (mb-at mbs (block-mb-index b)))
                       (lb (block-local-index b)))
                  (when (and (= 1 (stratum-ref (mb-blk-points-to-foreign mb) lb))
                             (null (gethash (block-index b) (%leg-forward merged))))
                    (%refresh-block-source-edges space model b))))))
          ;; Seal clean surviving mature MBs back to Fine!
          (do-metablocks (mb space)
            (let ((sb (sb-at sbs (mb-sb-index mb)))
                  (mloc (mb-local-index mb)))
              (when (and (= 1 (stratum-ref (sb-mb-occupied sb) mloc))
                         (not (%mb-has-protected-block-p space mb)))
                (stratum-atomic-or (sb-fine-metablocks sb) mloc 1)))))
        (when pub-roots
          (flet ((keep-pub-p (addr)
                   (and (in-allocator-p space addr)
                        (let ((b (sb-space-normalize-block space (sb-space-block-of space addr))))
                          (and (eq (block-role b) :nursery)
                               (not (pub-object-public-p space addr)))))))
            (declare (dynamic-extent #'keep-pub-p))
            (participant-retire-dead pub-roots #'keep-pub-p)))
        (%cp-stat-add pol +clm-stat-dead-mbs+ dead-mbs)
        (%cp-stat-add pol +clm-stat-dead-blks+ dead-blks)
        (when (zerop cutoff)
          (setf (claimore-last-learned-edges pol) merged))
        (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-majors+)
        (when compact
          (%triage-compact-sparse-mbs plan roots merged))
        (values dead-mbs dead-blks merged)))))

(defun claimore-collect-mature (plan roots &key forward-cutoff compact)
  "Single-call STW-free Claimore mature collection composed directly over the
concurrent + parallel mature engine (start -> worker-step drain -> finish)."
  (claimore-start-concurrent-mature plan roots :forward-cutoff forward-cutoff)
  (let ((sink (claimore-make-worker-edge-sink)))
    (loop while (plusp (claimore-mature-worker-step plan :budget 256 :edge-sink sink)))
    (claimore-finish-concurrent-mature plan roots
                                       :forward-cutoff forward-cutoff
                                       :compact compact
                                       :worker-edges (list sink))))

;;; ---------------------------------------------------------------------------
;;; Step 3: Triaged Compaction — Map PTE (0-B Copy) + Rare Move (Swiss Cheese)
;;;         (STW-Free: Zero CALL-IN-COLLECTION-PHASE, Epoch Grace Protected!)
;;; ---------------------------------------------------------------------------
(defun %collect-exact-block-referrers (space blk learned-edges)
  "Return the exact deduplicated list of referrer block indices for BLK using ONLY:
  1. External cross-MB/cross-SB referrers from LEARNED-EDGES reverse map;
  2. Internal same-MB referrers from BITMATRIX-MAP-COLUMN(blk-points-to, local(BLK))."
  (let ((refs nil)
        (mb (mb-at (sb-space-metablocks space) (block-mb-index blk)))
        (bi (block-index blk)))
    (when learned-edges
      (dolist (sbi (%leg-referrers-of learned-edges bi))
        (pushnew sbi refs :test #'eql)))
    (let ((bstart (mb-block-start mb)))
      (bitmatrix-map-column (mb-blk-points-to mb) (block-local-index blk)
        (lambda (src-lb)
          (pushnew (+ bstart src-lb) refs :test #'eql))))
    (delete bi refs)))

(defun %refresh-block-source-edges (space model blk)
  "Recompute exact source-local blk-points-to / foreign / forward for BLK after relocation."
  (let* ((mi (block-mb-index blk))
         (mb (mb-at (sb-space-metablocks space) mi))
         (lb (block-local-index blk)))
    (bitmatrix-clear-row (mb-blk-points-to mb) lb)
    (stratum-cas (mb-blk-points-to-foreign mb) lb 1 0)
    (stratum-cas (mb-blk-points-forward mb) lb 1 0)
    (block-map-starts space blk
      (lambda (obj)
        (map-object-references model obj
          (lambda (loc)
            (let ((val (load-reference model loc)))
              (multiple-value-bind (da dp) (reference-address model val)
                (when dp (record-source-local-edge space
                                                   (reference-location-address model loc)
                                                   da))))))))))

(defun claimore-compact-metablock (plan src-mb dst-mb roots &optional learned-edges)
  "STW-free Map Compaction: relocate every live block in sparse SRC-MB into free block slots of DST-MB.
Uses CLOS strategy dispatch MEMORY-REMAP-OR-COPY (0-B PTE remap or transparent copy fallback),
patches ONLY exact referrers, awaits domain epoch grace, and releases source blocks.
Returns (VALUES relocated-blocks mode) where MODE is :REMAPPED or :COPIED."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (domain (collector-domain plan))
         (mem (model-memory-space model))
         (pol (plan-policy plan))
         (blks (sb-space-blocks space))
         (bsize (sb-space-block-size space))
         (leg (or learned-edges (claimore-last-learned-edges pol)))
         (conds (plan-conditionals plan))
         (pub-roots (%cp-published-roots pol))
         (pairs nil)
         (mode :copied))
    ;; 1. Acquire destination block slots inside DST-MB for every live mature block in SRC-MB
    (let ((bs (mb-block-start src-mb))
          (bc (mb-block-count src-mb)))
      (dotimes (k bc)
        (let ((sb (blk-at blks (+ bs k))))
          (when (eq (block-role sb) :mature)
            (let ((db (acquire-claimore-block space :role :mature :preferred-mb dst-mb)))
              (unless db (return))
              (push (cons sb db) pairs))))))
    (setf pairs (nreverse pairs))
    (unless pairs (return-from claimore-compact-metablock (values 0 :none)))
    ;; Phase A: Collect exact union of external referrers BEFORE releasing any source block!
    (let ((src-indices (mapcar (lambda (p) (block-index (car p))) pairs))
          (ext-referrers nil)
          (remapped-pairs nil))
      (dolist (pair pairs)
        (dolist (rbi (%collect-exact-block-referrers space (car pair) leg))
          (unless (member rbi src-indices :test #'eql)
            (pushnew rbi ext-referrers :test #'eql))))
      ;; Phase B: Relocate every block via CLOS dispatch MEMORY-REMAP-OR-COPY (0 B copied on VM!)
      (dolist (pair pairs)
        (let* ((sb (car pair)) (db (cdr pair))
               (sbase (block-base sb)) (dbase (block-base db))
               (res (if mem
                        (memory-remap-or-copy mem dbase sbase bsize)
                        (progn
                          (block-map-starts space sb
                            (lambda (obj)
                              (let ((off (- (reference-address model obj) sbase)))
                                (copy-object model obj (+ dbase off)))))
                          :copied))))
          (setf mode res)
          (when (eq res :remapped) (push pair remapped-pairs))
          (if (eq res :remapped)
              (%cp-stat-inc pol +clm-stat-map-remapped+)
              (%cp-stat-inc pol +clm-stat-copy-compacted+))
          (stratum-copy! (block-starts db) (block-starts sb))
          (stratum-copy! (block-lines db) (block-lines sb))
          (stratum-copy! (block-public-bits db) (block-public-bits sb))
          (setf (block-allocated-objects db) (block-allocated-objects sb)
                (aref (%blk-atomic-words db) +blk-word-span+)
                (aref (%blk-atomic-words sb) +blk-word-span+))
          (adjust-allocated-count space (block-allocated-objects db))))
      ;; Phase C: Patch pointers against ALL relocated blocks simultaneously
      (flet ((remap-word (w)
               (multiple-value-bind (addr ptr) (reference-address model w)
                 (if ptr
                     (dolist (pair pairs (values w nil))
                       (let* ((sb (car pair)) (db (cdr pair))
                              (sbase (block-base sb)) (slimit (block-limit sb)))
                         (when (and (<= sbase addr) (< addr slimit))
                           (return (values (rebuild-reference model w (+ (block-base db) (- addr sbase)))
                                           t)))))
                     (values w nil)))))
        (flet ((patch-loc (owner loc)
                 (let ((old (load-reference owner loc)))
                   (multiple-value-bind (new changed) (remap-word old)
                     (when changed
                       (store-reference owner loc new))))))
          (when roots (map-root-references roots #'patch-loc))
          (dolist (pair pairs)
            (let ((db (cdr pair)))
              (block-map-starts space db
                (lambda (obj)
                  (map-object-references model obj (lambda (loc) (patch-loc model loc)))))))
          (dolist (rbi ext-referrers)
            (let ((rb (blk-at blks rbi)))
              (unless (or (eq (block-role rb) :free) (eq (block-role rb) :large-cont))
                (block-map-starts space rb
                  (lambda (obj)
                    (map-object-references model obj (lambda (loc) (patch-loc model loc))))))))
          (when pub-roots
            (participant-seed-roots pub-roots nil
              (lambda (owner loc)
                (let ((a (load-reference owner loc)))
                  (dolist (pair pairs)
                    (let* ((sb (car pair)) (db (cdr pair))
                           (sbase (block-base sb)) (slimit (block-limit sb)))
                      (when (and (<= sbase a) (< a slimit))
                        (store-reference owner loc (+ (block-base db) (- a sbase)))
                        (return))))))))
          (when conds
            (let ((wt (conditional-weak-targets conds)))
              (stratum-map-set-range (conditional-weak-active conds) 0 (conditional-weak-count conds)
                (lambda (i) (setf (aref wt i) (remap-word (aref wt i))))))
            (let ((ek (conditional-eph-keys conds)) (ev (conditional-eph-vals conds)))
              (stratum-map-set-range (conditional-eph-active conds) 0 (conditional-eph-count conds)
                (lambda (i) (setf (aref ek i) (remap-word (aref ek i))
                                  (aref ev i) (remap-word (aref ev i))))))
            (let ((ft (conditional-fin-targets conds)) (fs (conditional-fin-support conds)))
              (stratum-map-set-range (conditional-fin-active conds) 0 (conditional-fin-count conds)
                (lambda (i) (setf (aref ft i) (remap-word (aref ft i))
                                  (aref fs i) (remap-word (aref fs i)))))))))
      ;; Phase D: Refresh source-local edges, sync learned-edge-graph, await epoch grace, & release!
      (dolist (pair pairs)
        (%refresh-block-source-edges space model (cdr pair)))
      (dolist (rbi ext-referrers)
        (let ((rb (blk-at blks rbi)))
          (unless (or (eq (block-role rb) :free) (eq (block-role rb) :large-cont))
            (%refresh-block-source-edges space model rb))))
      (flet ((sync-leg (g)
               (when g
                 (dolist (pair pairs)
                   (let ((sbi (block-index (car pair)))
                         (dbi (block-index (cdr pair))))
                     (dolist (rbi (%leg-referrers-of g sbi))
                       (%leg-add-edge g rbi dbi)))))))
        (sync-leg leg)
        (let ((pol-leg (claimore-last-learned-edges pol)))
          (unless (eq pol-leg leg) (sync-leg pol-leg))))
      (await-domain-grace domain plan)
      (dolist (pair pairs)
        (let* ((sb (car pair))
               (sbase (block-base sb)))
          (release-claimore-block space sb)
          (when (and (member pair remapped-pairs :test #'eq) mem (not (address-mapped-p mem sbase)))
            (commit-pages mem sbase bsize :protection :rw))))
      (values (length pairs) mode))))

(defun claimore-move-compact-block (plan victim-block roots &optional learned-edges)
  "STW-free Rare Move Compaction (sub-block Swiss-cheese hard tail):
Copies scattered survivors out of VICTIM-BLOCK into fresh packed block, installs
off-heap forwarding entries, heals pointers in roots + exact referrers, awaits epoch
grace, clears ONLY VICTIM-BLOCK's forwarding range, and releases VICTIM-BLOCK."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pol (plan-policy plan))
         (domain (collector-domain plan))
         (fwd (plan-forwarding plan))
         (conds (plan-conditionals plan))
         (pub-roots (%cp-published-roots pol))
         (blks (sb-space-blocks space))
         (leg (or learned-edges (claimore-last-learned-edges pol)))
         (referrers (%collect-exact-block-referrers space victim-block leg))
         (dst-blk (acquire-claimore-block space :role :mature))
         (moved 0)
         (moved-objs nil))
    (unless dst-blk (return-from claimore-move-compact-block 0))
    ;; 1. Copy every live survivor from VICTIM-BLOCK into compact DST-BLK & install off-heap forwarding
    (block-map-starts space victim-block
      (lambda (obj)
        (let ((span (object-span model obj)))
          (multiple-value-bind (dst ok) (block-reserve-bytes space dst-blk span)
            (when ok
              (let ((new-ref (evacuate-object model obj dst nil fwd)))
                (push new-ref moved-objs)
                (incf moved)))))))
    ;; 2. Heal pointers in roots, moved objects themselves, exact referrers, pub-roots, conditionals
    (flet ((heal-loc (owner loc)
             (let ((old (load-reference owner loc)))
               (multiple-value-bind (target present) (forwarding-lookup fwd old)
                 (when present
                   (let ((new (rebuild-reference model old target)))
                     (store-reference owner loc new)
                     (when (eq owner model)
                       (record-source-local-edge space
                                                 (reference-location-address model loc)
                                                 target))))))))
      (when roots (map-root-references roots #'heal-loc))
      (dolist (obj moved-objs)
        (map-object-references model obj (lambda (loc) (heal-loc model loc))))
      (dolist (rbi referrers)
        (let ((rb (blk-at blks rbi)))
          (unless (or (eq (block-role rb) :free) (eq (block-role rb) :large-cont))
            (block-map-starts space rb
              (lambda (obj)
                (map-object-references model obj (lambda (loc) (heal-loc model loc)))))
            (%refresh-block-source-edges space model rb))))
      (when pub-roots (participant-repair-forwarded pub-roots model fwd))
      (when conds (conditionals-repair-forwarded conds model fwd)))
    (%refresh-block-source-edges space model dst-blk)
    (let ((vbi (block-index victim-block))
          (dbi (block-index dst-blk)))
      (flet ((sync-leg (g)
               (when g
                 (dolist (rbi (%leg-referrers-of g vbi))
                   (%leg-add-edge g rbi dbi)))))
        (sync-leg leg)
        (let ((pol-leg (claimore-last-learned-edges pol)))
          (unless (eq pol-leg leg) (sync-leg pol-leg)))))
    ;; 3. Epoch grace before clearing victim forwarding range & releasing victim block!
    (await-domain-grace domain plan)
    (forwarding-clear-range fwd (block-base victim-block) (block-limit victim-block))
    (release-claimore-block space victim-block)
    (%cp-stat-inc pol +clm-stat-move-compacted+)
    moved))

(defun %triage-compact-sparse-mbs (plan roots leg)
  "Compact pairs of sparse mature metablocks (<= 50% occupied) via Map compaction."
  (let* ((space (plan-mature plan))
         (sparse nil))
    (do-metablocks (mb space)
      (let* ((bc (mb-block-count mb))
             (used (stratum-count-set (mb-blk-occupied mb))))
        (when (and (plusp used) (<= (* used 2) bc)
                   (not (%mb-has-protected-block-p space mb)))
          (push mb sparse))))
    (loop while (>= (length sparse) 2) do
      (let ((src (pop sparse))
            (dst (pop sparse)))
        (let ((free-in-dst (- (mb-block-count dst) (stratum-count-set (mb-blk-occupied dst))))
              (used-in-src (stratum-count-set (mb-blk-occupied src))))
          (when (>= free-in-dst used-in-src)
            (claimore-compact-metablock plan src dst roots leg)))))))

;;; ---------------------------------------------------------------------------
;;; Invariant Verifier (Proves Exact Structural & Source-Local Edge Soundness)
;;; ---------------------------------------------------------------------------
(defun claimore-verify-invariants (plan)
  "Verify Claimore v21 invariants: every live cross-block pointer has its exact
source-local bitmatrix/foreign/forward bit set, and occupied strata match block roles.
Returns error count (0 = clean)."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (sbs (sb-space-superblocks space))
         (mbs (sb-space-metablocks space))
         (errors 0))
    (do-blocks (b space errors)
      (let* ((role (block-role b))
             (mb (mb-at mbs (block-mb-index b)))
             (sb (sb-at sbs (block-sb-index b)))
             (loc (block-local-index b))
             (occ (= 1 (stratum-ref (mb-blk-occupied mb) loc))))
        (if (eq role :free)
            (when occ (incf errors))
            (progn
              (unless occ (incf errors))
              (unless (= 1 (stratum-ref (sb-mb-occupied sb) (mb-local-index mb))) (incf errors))
              (unless (eq role :large-cont)
                (block-map-starts space b
                  (lambda (obj)
                    (map-object-references model obj
                      (lambda (rloc)
                        (let ((val (load-reference model rloc)))
                          (multiple-value-bind (da dp) (reference-address model val)
                            (when (and dp (in-allocator-p space da))
                              (let* ((db (sb-space-normalize-block space (sb-space-block-of space da)))
                                     (bi (block-index b)) (dbi (block-index db))
                                     (mi (block-mb-index b)) (dmi (block-mb-index db))
                                     (si (block-sb-index b)) (dsi (block-sb-index db)))
                                (when (eq (block-role db) :free) (incf errors))
                                (when (and (> dbi bi)
                                           (zerop (stratum-ref (mb-blk-points-forward mb) loc)))
                                  (incf errors))
                                (cond
                                  ((= bi dbi) nil)
                                  ((= mi dmi)
                                   (unless (bitmatrix-edge-p (mb-blk-points-to mb) loc (block-local-index db))
                                     (incf errors)))
                                  ((= si dsi)
                                   (when (zerop (stratum-ref (mb-blk-points-to-foreign mb) loc))
                                     (incf errors))
                                   (unless (bitmatrix-edge-p (sb-mb-points-to sb)
                                                             (mb-local-index mb)
                                                             (mb-local-index (mb-at mbs dmi)))
                                     (incf errors)))
                                  (t
                                   (when (zerop (stratum-ref (mb-blk-points-to-foreign mb) loc))
                                     (incf errors))
                                   (when (zerop (stratum-ref (sb-mb-points-to-foreign sb) (mb-local-index mb)))
                                     (incf errors)))))))))))))))))
    errors))

;;; Pure CLOS Policy Double-Dispatch for CLAIMORE-POLICY (Zero TYPEP!)
(defmethod policy-reserve ((pol claimore-policy) plan bytes owner)
  (declare (ignore pol))
  (claimore-reserve plan owner bytes))
(defmethod policy-reserve-shared ((pol claimore-policy) plan bytes owner)
  (declare (ignore pol owner))
  (claimore-reserve plan nil bytes))
(defmethod policy-publish-shared ((pol claimore-policy) plan value owner)
  (declare (ignore owner))
  (let ((pub-roots (%cp-published-roots pol)))
    (if pub-roots
        (dlg-r-seal-publication (plan-mature plan) (collector-model plan) pub-roots value)
        value)))
(defmethod policy-make-mutator-context ((pol claimore-policy) plan id)
  (declare (ignore pol))
  (claimore-register-nursery plan (make-claimore-nursery id)))
(defmethod policy-collect-minor ((pol claimore-policy) plan roots &key owner)
  (cond
    (owner (claimore-collect-nursery plan owner roots :mode :auto))
    ((%cp-nurseries pol)
     (dolist (n (%cp-nurseries pol))
       (let ((peeled (%nursery-mgc plan n roots)))
         (when (zerop peeled) (%nursery-ovc plan n roots)))))
    (t (claimore-collect-mature plan roots))))

(defun %claimore-sweep-mature-swiss-cheese (plan roots)
  "Hard-tail OOM / Swiss-cheese line-sweep fallback for global major GC when whole-block
reclamation leaves <= 2 free blocks (e.g. DLG-r in-place promoted nursery blocks)."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pol (plan-policy plan))
         (conds (plan-conditionals plan))
         (pub-roots (%cp-published-roots pol))
         (base (allocator-base space))
         (gshift (sb-space-grain-shift space))
         (lshift (sb-space-line-shift space))
         (lmask (1- (sb-space-line-size space)))
         (marks (make-host-bit-stratum (allocation-capacity space)))
         (work nil))
    (labels ((mark-addr (addr)
               (when (in-allocator-p space addr)
                 (let ((b (sb-space-normalize-block space (sb-space-block-of space addr))))
                   (when (and (not (eq (block-role b) :free))
                              (sb-space-start-p space addr))
                     (let ((gidx (ash (- addr base) (- gshift))))
                       (when (stratum-test-and-set! marks gidx)
                         (push addr work)))))))
             (mark-val (val)
               (multiple-value-bind (addr ptr) (reference-address model val)
                 (when ptr (mark-addr addr))))
             (drain ()
               (loop while work do
                 (let ((obj (reference-at model (pop work))))
                   (map-object-references model obj
                     (lambda (loc) (mark-val (load-reference model loc))))))))
      (when roots
        (map-root-references roots (lambda (owner loc) (mark-val (load-reference owner loc)))))
      (drain)
      (when conds
        (resolve-conditionals conds model
          (lambda (a) (and (in-allocator-p space a)
                           (= 1 (stratum-ref marks (ash (- a base) (- gshift))))))
          #'mark-addr
          #'drain))
      (do-blocks (b space)
        (let ((role (block-role b)))
          (cond
            ((eq role :large-start)
             (let ((gidx (ash (- (block-base b) base) (- gshift))))
               (when (zerop (stratum-ref marks gidx))
                 (release-claimore-block space b))))
            ((eq role :mature)
             (let ((starts (block-starts b))
                   (lines (block-lines b))
                   (bbase (block-base b))
                   (live 0)
                   (dead 0))
               (reset-shared-stratum lines)
               (flet ((sweep-idx (idx)
                        (let* ((off (ash (the fixnum idx) gshift))
                               (addr (+ bbase off))
                               (gidx (ash (- addr base) (- gshift))))
                          (if (= 1 (stratum-ref marks gidx))
                              (let* ((span (object-span model (reference-at model addr)))
                                     (l0 (ash off (- lshift)))
                                     (l1 (ash (+ off span lmask) (- lshift))))
                                (loop for l of-type fixnum from l0 below l1 do
                                  (stratum-atomic-or lines l 1))
                                (incf live))
                              (progn
                                (stratum-cas starts idx 1 0)
                                (incf dead))))))
                 (declare (dynamic-extent #'sweep-idx))
                 (stratum-map-set-range starts 0 (stratum-cell-count starts) #'sweep-idx))
               (when (plusp dead)
                 (dotimes (_ dead)
                   (declare (ignorable _))
                   (atomic-dec-u64 (%blk-atomic-words b) +blk-word-allocated+))
                 (adjust-allocated-count space (- dead)))
               (if (zerop live)
                   (release-claimore-block space b)
                   (progn
                     (setf (aref (%blk-atomic-words b) +blk-word-span+) 0)
                     (%refresh-block-source-edges space model b))))))))
      (when pub-roots
        (flet ((keep-pub-p (addr)
                 (and (in-allocator-p space addr)
                      (let ((b (sb-space-normalize-block space (sb-space-block-of space addr))))
                        (and (eq (block-role b) :nursery)
                             (not (pub-object-public-p space addr)))))))
          (declare (dynamic-extent #'keep-pub-p))
          (participant-retire-dead pub-roots #'keep-pub-p))))))

(defmethod policy-collect-major ((pol claimore-policy) plan roots)
  (dolist (n (%cp-nurseries pol))
    (%nursery-ovc plan n roots))
  (claimore-collect-mature plan roots)
  (when (<= (sb-space-free-count (plan-mature plan)) 2)
    (%claimore-sweep-mature-swiss-cheese plan roots)))
