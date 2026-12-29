(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v21 Real Concurrent Mature Collector + Triaged Compaction (Gate 6)
;;;   1. Fast in-DRAM mb-points-to + blk-points-to closure (0 payload reads for internal blocks)
;;;   2. Dynamic block-worklist & learned-cross-edges ("learn the truth" on escaping blocks)
;;;      -> frees dead blocks, dead MBs, and dead cross-SB cycles inside LIVE superblocks!
;;;      -> self-heals stale blk-points-to-foreign / blk-points-to / blk-points-forward bits!
;;;   3. Optional forward-scoped collection via blk-points-forward 3-level escape filter!
;;;   4. Normal non-moving intra-block mark-sweep + Fine sealing.
;;;   5. Map Compaction (CLOS dispatch: 0-B PTE VA-remap or copy fallback, exact learned referrers)
;;;      + Rare Move Compaction (Swiss-cheese sub-block packing via off-heap forwarding).
;;; ---------------------------------------------------------------------------

;;; Claimore Policy Component (10 Slots — Lives in COLLECTOR-PLAN's POLICY Slot)
(defclass claimore-policy ()
  ((nurseries          :type list :initform nil :accessor %cp-nurseries)
   (published-roots    :type (or null dlg-r-published-roots) :initarg :published-roots :initform nil
                       :reader %cp-published-roots)
   (read-barrier       :type (or null dlg-r-read-barrier) :initarg :read-barrier :initform nil
                       :reader %cp-read-barrier)
   (last-learned-edges :initform nil :accessor claimore-last-learned-edges)
   (stats              :type (simple-array (unsigned-byte 64) (7))
                       :initform (make-array 7 :element-type '(unsigned-byte 64) :initial-element 0)
                       :reader %cp-stats)))

(define-atomic-counters (%cp-stats 7 :inc %cp-stat-inc :add %cp-stat-add)
  (claimore-payload-blocks-scanned  :const +clm-stat-scanned+)
  (claimore-map-remapped-blocks     :const +clm-stat-map-remapped+)
  (claimore-copy-compacted-blocks   :const +clm-stat-copy-compacted+)
  (claimore-move-compacted-blocks   :const +clm-stat-move-compacted+)
  (claimore-self-healed-foreign-bits :const +clm-stat-healed-foreign+)
  (claimore-dead-mbs-reclaimed      :const +clm-stat-dead-mbs+)
  (claimore-dead-blocks-reclaimed   :const +clm-stat-dead-blks+))

(defun make-claimore-policy (&key published-roots read-barrier)
  (make-instance 'claimore-policy
                 :published-roots published-roots
                 :read-barrier read-barrier))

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
         (bar (make-claimore-source-barrier space))
         (fwd (or forwarding (make-off-heap-forwarding-table model (allocator-indexer space))))
         (pol (make-claimore-policy))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature space :barriers bar :forwarding fwd
                              :conditionals conditionals :policy pol)))
    (validate-binding plan)
    (check-admitted-allocator plan space)
    (setf (barrier-collector bar) plan)
    (when (and bind-barrier (typep model 'remembering-model) (null (model-write-barrier model)))
      (bind-write-barrier model bar))
    plan))

(defun claimore-make-dlg-r-plan (space &key forwarding conditionals (bind-barrier t) family)
  "Compose Claimore+DLG-r: exact same Claimore engine + shared DLG-r guard & read barrier!"
  (let* ((model (allocator-model space))
         (domain (allocator-domain space))
         (src-bar (make-claimore-source-barrier space))
         (pub-roots (make-dlg-r-published-roots))
         (guard-wb (make-dlg-r-guard-barrier space pub-roots))
         (rb (make-dlg-r-read-barrier space pub-roots
                                      :domain (when (typep domain 'epoch-domain) domain)))
         (pipe (make-barrier-pipeline guard-wb src-bar))
         (fwd (or forwarding (make-off-heap-forwarding-table model (allocator-indexer space))))
         (pol (make-claimore-policy :published-roots pub-roots :read-barrier rb))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature space :barriers pipe :forwarding fwd
                              :conditionals conditionals :policy pol)))
    (validate-binding plan)
    (check-admitted-allocator plan space)
    (setf (barrier-collector pipe) plan (barrier-collector rb) plan)
    (when (and bind-barrier (typep model 'remembering-model))
      (when (null (model-write-barrier model)) (bind-write-barrier model pipe))
      (when (null (model-read-barrier model)) (bind-read-barrier model rb)))
    plan))

;;; ---------------------------------------------------------------------------
;;; Dynamic Learned Cross-Boundary Edge Graph (Concurrent GC Analysis State)
;;; ---------------------------------------------------------------------------
(defclass learned-edge-graph ()
  ((forward :type hash-table :initform (make-hash-table :test #'eql) :reader %leg-forward)
   (reverse :type hash-table :initform (make-hash-table :test #'eql) :reader %leg-reverse)))

(defun %leg-add-edge (leg src-bi dst-bi)
  (declare (type fixnum src-bi dst-bi))
  (let ((fwd (%leg-forward leg))
        (rev (%leg-reverse leg)))
    (pushnew dst-bi (gethash src-bi fwd) :test #'eql)
    (pushnew src-bi (gethash dst-bi rev) :test #'eql)))

(defun %leg-referrers-of (leg dst-bi)
  (gethash dst-bi (%leg-reverse leg)))

;;; ---------------------------------------------------------------------------
;;; Step 1 + Step 2: Fast In-DRAM Bitmatrix Closure + Dynamic Payload Worklist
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

(defun %sweep-dirty-block-non-moving (space model blk live-objs-ht)
  "Normal non-moving intra-block sweep: clears unmarked starts & dead lines without moving survivors."
  (let ((starts (block-starts blk))
        (lines (block-lines blk))
        (bbase (block-base blk))
        (gshift (sb-space-grain-shift space))
        (lshift (sb-space-line-shift space))
        (lmask (1- (sb-space-line-size space)))
        (reclaimed 0))
    (stratum-clear lines)
    (stratum-map-set-range starts 0 (stratum-cell-count starts)
      (lambda (gidx)
        (let* ((off (ash gidx gshift))
               (addr (+ bbase off)))
          (if (gethash addr live-objs-ht)
              (let* ((span (object-span model (reference-at model addr)))
                     (l0 (ash off (- lshift)))
                     (l1 (ash (+ off span lmask) (- lshift))))
                (stratum-fill-range lines l0 l1 1))
              (progn
                (setf (stratum-ref starts gidx) 0)
                (decf (block-allocated-objects blk))
                (adjust-allocated-count space -1)
                (incf reclaimed))))))
    (setf (block-cursor blk) (block-base blk)
          (%blk-hole-limit blk) (block-base blk))
    reclaimed))

(defun %refresh-mb-summaries (space)
  "Refresh L1 mb-points-to, mb-points-to-foreign, and optional GC-only sb-rc from ground truth."
  (let ((sb-rc (sb-space-sb-rc space)))
    ;; Reset optional GC-only sb-rc (NEVER touched by write barrier!)
    (reset-shared-stratum sb-rc)
    (do-superblocks (sb space)
      (reset-shared-stratum (sb-mb-points-to sb))
      (reset-shared-stratum (sb-mb-points-to-foreign sb)))
    (values)))

(defun claimore-collect-mature (plan roots &key forward-cutoff compact)
  "Real Claimore v21 concurrent mature GC:
  1. Fast in-DRAM blk-points-to closure (0 payload reads for non-escaping blocks!).
  2. Dynamic block-worklist pops ONLY reached escaping blocks to learn exact cross-MB/cross-SB
     edges and self-heal stale foreign/forward/points-to bits.
  3. Frees whole dead MBs (including dead cross-SB cycles inside LIVE superblocks!) and dead
     blocks inside live MBs with 0 payload reads of dead blocks!
  4. Optional :FORWARD-CUTOFF block-index runs 3-level outbound escape filter (points-forward)
     to collect only suffix [FORWARD-CUTOFF .. end) without scanning older non-forward blocks!
  Returns (VALUES dead-mbs-reclaimed dead-blocks-reclaimed learned-edge-graph)."
  (call-in-collection-phase plan
    (lambda ()
      (let* ((space (plan-mature plan))
             (model (collector-model plan))
             (pol (plan-policy plan))
             (sbs (sb-space-superblocks space))
             (mbs (sb-space-metablocks space))
             (blks (sb-space-blocks space))
             (mb-count (length mbs))
             (blk-count (length blks))
             (live-mbs (make-host-bit-stratum mb-count))
             (live-blks (make-host-bit-stratum blk-count))
             (scanned-blks (make-host-bit-stratum blk-count))
             (worklist nil)
             (leg (make-instance 'learned-edge-graph))
             (pub-roots (%cp-published-roots pol))
             (conds (plan-conditionals plan))
             (cutoff (or forward-cutoff 0)))
    (declare (type fixnum mb-count blk-count cutoff))
    (labels ((in-scope-p (bi) (>= (the fixnum bi) cutoff))
             (enqueue-escaping (bi)
               (when (zerop (stratum-ref scanned-blks bi))
                 (setf (stratum-ref scanned-blks bi) 1)
                 (push bi worklist)))
             (close-mb-in-dram (mi seed-loc)
               ;; ZERO payload reads! Pure in-DRAM BFS over mb-blk-points-to!
               (setf (stratum-ref live-mbs mi) 1)
               (let* ((mb (mb-at mbs mi))
                      (bstart (mb-block-start mb))
                      (occ (mb-blk-occupied mb))
                      (bpt (mb-blk-points-to mb))
                      (bfor (mb-blk-points-to-foreign mb))
                      (q (list seed-loc)))
                 (loop while q do
                   (let* ((lb (pop q))
                          (bi (+ bstart lb)))
                     (when (and (= 1 (stratum-ref occ lb))
                                (zerop (stratum-ref live-blks bi)))
                       (setf (stratum-ref live-blks bi) 1)
                       ;; If this block has a multi-block large span, mark its continuation blocks live too
                       (let ((blk (blk-at blks bi)))
                         (when (eq (block-role blk) :large-start)
                           (dotimes (k (max 1 (block-large-span blk)))
                             (let ((cbi (+ bi k)))
                               (setf (stratum-ref live-blks cbi) 1
                                     (stratum-ref live-mbs (block-mb-index (blk-at blks cbi))) 1)))))
                       ;; Check source-local outbound escape bit:
                       ;;   0 -> DONE! Payload is NEVER read!
                       ;;   1 -> Push onto dynamic block-worklist to learn exact cross-boundary targets!
                       (when (= 1 (stratum-ref bfor lb))
                         (enqueue-escaping bi))
                       ;; Follow intra-MB edges in DRAM
                       (bitmatrix-map-row bpt lb
                         (lambda (dst-lb)
                           (when (zerop (stratum-ref live-blks (+ bstart dst-lb)))
                             (push dst-lb q)))))))))
             (seed-address (addr)
               (when (in-allocator-p space addr)
                 (let* ((b (sb-space-normalize-block space (sb-space-block-of space addr)))
                        (bi (block-index b)))
                   (when (and (not (eq (block-role b) :free)) (in-scope-p bi))
                     (close-mb-in-dram (block-mb-index b) (block-local-index b)))))))
      ;; 1. Seed from roots and conditional support roots (all :nursery blocks are rooted below;
      ;; DLG-r published-roots do NOT pin dead mature blocks during global mature GC!)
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
          (close-mb-in-dram (block-mb-index b) (block-local-index b))))
      ;; 2. Optional Forward-Scoped Collection: 3-level outbound escape filter on older blocks < cutoff!
      (when (plusp cutoff)
        (let ((cutoff-mb (block-mb-index (blk-at blks cutoff))))
          (do-metablocks (mb space)
            (let ((mi (mb-index mb)))
              (when (< mi cutoff-mb)
                (let* ((sb (sb-at sbs (mb-sb-index mb)))
                       (mloc (mb-local-index mb))
                       ;; L1 filter: does this MB have ANY outbound cross-SB or forward cross-MB edge?
                       (mb-can-reach-forward
                         (or (= 1 (stratum-ref (sb-mb-points-to-foreign sb) mloc))
                             (let ((hit nil))
                               (bitmatrix-map-row (sb-mb-points-to sb) mloc
                                 (lambda (dst-mloc)
                                   (when (>= (+ (sb-mb-start sb) dst-mloc) cutoff-mb)
                                     (setf hit t))))
                               hit))))
                  (when mb-can-reach-forward
                    ;; L2 + L3 filter: ONLY older blocks with blk-points-to-foreign == 1 AND blk-points-forward == 1!
                    (let ((bstart (mb-block-start mb))
                          (bfor (mb-blk-points-to-foreign mb))
                          (bfwd (mb-blk-points-forward mb))
                          (occ (mb-blk-occupied mb)))
                      (stratum-map-set-range bfwd 0 (mb-block-count mb)
                        (lambda (lb)
                          (when (and (= 1 (stratum-ref occ lb))
                                     (= 1 (stratum-ref bfor lb)))
                            (enqueue-escaping (+ bstart lb)))))))))))
          ;; Also check blocks in the cutoff MB itself that sit below cutoff
          (let* ((cmb (mb-at mbs cutoff-mb))
                 (bstart (mb-block-start cmb))
                 (bfwd (mb-blk-points-forward cmb))
                 (occ (mb-blk-occupied cmb)))
            (loop for bi from bstart below cutoff do
              (let ((lb (- bi bstart)))
                (when (and (= 1 (stratum-ref occ lb)) (= 1 (stratum-ref bfwd lb)))
                  (enqueue-escaping bi)))))))
      ;; 3. Drain dynamic block-worklist: scan ONLY escaping block payloads & self-heal stale bits!
      (loop while worklist do
        (let* ((bi (pop worklist))
               (blk (blk-at blks bi))
               (mi (block-mb-index blk))
               (lb (block-local-index blk))
               (mb (mb-at mbs mi))
               (was-foreign (= 1 (stratum-ref (mb-blk-points-to-foreign mb) lb)))
               (has-foreign nil)
               (has-forward nil)
               (intra-dsts nil)
               (cross-dsts nil))
          (unless (or (eq (block-role blk) :free) (eq (block-role blk) :large-cont))
            (%cp-stat-inc pol +clm-stat-scanned+)
            (block-map-starts space blk
              (lambda (obj)
                (map-object-references model obj
                  (lambda (loc)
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
                               (%leg-add-edge leg bi dbi)))))))))))
            ;; Self-heal source-local metadata from exact ground truth!
            (bitmatrix-clear-row (mb-blk-points-to mb) lb)
            (dolist (dlb intra-dsts)
              (bitmatrix-set-edge (mb-blk-points-to mb) lb dlb))
            (setf (stratum-ref (mb-blk-points-to-foreign mb) lb) (if has-foreign 1 0)
                  (stratum-ref (mb-blk-points-forward mb) lb) (if has-forward 1 0))
            (when (and was-foreign (not has-foreign))
              (%cp-stat-inc pol +clm-stat-healed-foreign+))
            ;; Propagate exact learned intra-MB (for mid-MB forward-cutoff!) & cross-MB/SB targets!
            (let ((bstart (mb-block-start mb)))
              (dolist (dlb intra-dsts)
                (let ((dbi (+ bstart dlb)))
                  (when (in-scope-p dbi)
                    (unless (eq (block-role (blk-at blks dbi)) :free)
                      (close-mb-in-dram mi dlb))))))
            (dolist (dbi cross-dsts)
              (when (in-scope-p dbi)
                (let ((dblk (blk-at blks dbi)))
                  (unless (eq (block-role dblk) :free)
                    (close-mb-in-dram (block-mb-index dblk) (block-local-index dblk)))))))))
      ;; 4. Resolve conditionals against reached live blocks
      (when conds
        (conditionals-retire-dead-rc conds model
          (lambda (addr)
            (or (not (in-allocator-p space addr))
                (let ((bi (block-index (sb-space-normalize-block space (sb-space-block-of space addr)))))
                  (or (not (in-scope-p bi)) (= 1 (stratum-ref live-blks bi))))))))
      ;; 5. Reclaim whole dead Metablocks (ZERO payload reads!) and dead blocks inside live MBs!
      (begin-collection-mutation plan)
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
                ;; Whole dead metablock (only when entire MB is >= cutoff!)
                ((and (>= bs cutoff)
                      (zerop (stratum-ref live-mbs mi))
                      (not (%mb-has-protected-block-p space mb)))
                 (dotimes (k bc)
                   (let ((b (blk-at blks (+ bs k))))
                     (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
                       (release-claimore-block space b)
                       (incf dead-blks))))
                 (incf dead-mbs))
                ;; Live metablock: free unreached individual blocks inside it with 0 payload reads!
                (t
                 (dotimes (k bc)
                   (let* ((bi (+ bs k))
                          (b (blk-at blks bi)))
                     (when (and (in-scope-p bi)
                                (zerop (stratum-ref live-blks bi))
                                (member (block-role b) '(:mature :large-start)))
                       (release-claimore-block space b)
                       (incf dead-blks)))))))))
        ;; 6. Refresh L1 mb-points-to, mb-points-to-foreign, optional GC-only sb-rc, & seal surviving MBs Fine!
        (when (zerop cutoff)
          (%refresh-mb-summaries space)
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
                            ;; Optional GC-only sb-rc updated strictly in GC, never in write barrier!
                            (unless (zerop dsi)
                              (stratum-atomic-add (sb-space-sb-rc space) dsi 1)))))))))))
           (%leg-forward leg))
          ;; Seal clean surviving mature MBs back to Fine!
          (do-metablocks (mb space)
            (let ((sb (sb-at sbs (mb-sb-index mb)))
                  (mloc (mb-local-index mb)))
              (when (and (= 1 (stratum-ref (sb-mb-occupied sb) mloc))
                         (not (%mb-has-protected-block-p space mb)))
                (setf (stratum-ref (sb-fine-metablocks sb) mloc) 1)))))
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
          (setf (claimore-last-learned-edges pol) leg))
        (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-majors+)
        ;; Optional triaged Map compaction if requested
        (when compact
          (%triage-compact-sparse-mbs plan roots leg))
        (values dead-mbs dead-blks leg)))))))

;;; ---------------------------------------------------------------------------
;;; Step 3: Triaged Compaction — Map PTE (0-B Copy) + Rare Move (Swiss Cheese)
;;; ---------------------------------------------------------------------------
(defun %patch-range-pointers (model owner-or-blk-fn src-base src-limit dst-base space)
  "Rewrite every pointer in [SRC-BASE, SRC-LIMIT) by delta (- DST-BASE SRC-BASE)
and refresh source-local edges for patched heap slots."
  (let ((delta (- dst-base src-base)))
    (funcall owner-or-blk-fn
      (lambda (owner loc)
        (let ((old (load-reference owner loc)))
          (multiple-value-bind (addr ptr) (reference-address model old)
            (when (and ptr (<= src-base addr) (< addr src-limit))
              (let* ((new-addr (+ addr delta))
                     (new (rebuild-reference model old new-addr)))
                (store-reference owner loc new)
                (when (eq owner model)
                  (record-source-local-edge space
                                            (reference-location-address model loc)
                                            new-addr))))))))))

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
    (setf (stratum-ref (mb-blk-points-to-foreign mb) lb) 0
          (stratum-ref (mb-blk-points-forward mb) lb) 0)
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
  "Map Compaction: relocate every live block in sparse SRC-MB into free block slots of DST-MB.
Uses CLOS strategy dispatch MEMORY-REMAP-OR-COPY:
  - On VA-REMAP-CAPABILITY + TLB-SHOOTDOWN-CAPABILITY: zero object bytes copied!
  - On FLAT-MEMORY-SPACE: transparent copy fallback (ZERO hot-path typep/flags!).
Patches pointers ONLY inside exact referrers (LEARNED-EDGES + blk-points-to transpose + roots).
Returns (VALUES relocated-blocks mode) where MODE is :REMAPPED or :COPIED."
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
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
    (call-in-collection-phase plan
      (lambda ()
        (begin-collection-mutation plan)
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
                    (block-cursor db) (+ dbase (- (block-cursor sb) sbase))
                    (%blk-hole-limit db) (+ dbase (- (%blk-hole-limit sb) sbase)))
              (adjust-allocated-count space (block-allocated-objects db))))
          ;; Phase C: Patch pointers against ALL relocated blocks simultaneously
          ;; (handles intra-MB edges, cycles among sibling blocks, roots, exact external referrers, pub-roots, conds!)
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
          ;; Phase D: Refresh source-local edges, update learned-edge-graph for back-to-back compactions,
          ;; and release all source blocks (re-committing zeroed VA pages if remapped).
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
          (dolist (pair pairs)
            (let* ((sb (car pair))
                   (sbase (block-base sb)))
              (release-claimore-block space sb)
              (when (and (member pair remapped-pairs :test #'eq) mem (not (address-mapped-p mem sbase)))
                (commit-pages mem sbase bsize :protection :rw))))
          (values (length pairs) mode))))))

(defun claimore-move-compact-block (plan victim-block roots &optional learned-edges)
  "Rare Move Compaction (sub-block Swiss-cheese hard tail):
Copies scattered survivors out of VICTIM-BLOCK into fresh packed block(s), installs
off-heap forwarding entries, heals pointers in roots + exact referrers, awaits epoch
grace, and releases VICTIM-BLOCK. Returns number of moved objects."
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
    (call-in-collection-phase plan
      (lambda ()
        (begin-collection-mutation plan)
    ;; 1. Copy every live survivor from VICTIM-BLOCK into compact DST-BLK & install off-heap forwarding
    (block-map-starts space victim-block
      (lambda (obj)
        (let ((span (object-span model obj)))
          (multiple-value-bind (dst ok) (block-reserve-bytes space dst-blk span)
            (when ok
              (let ((new-ref (evacuate-object model obj dst plan fwd)))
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
    ;; 3. Epoch grace before releasing victim block & clearing forwarding table (pure CLOS dispatch!)
    (await-domain-grace domain plan)
    (release-claimore-block space victim-block)
    (forwarding-clear fwd)
    (%cp-stat-inc pol +clm-stat-move-compacted+)
    moved))))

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
     ;; Already inside global WITH-PROTECTION (collect): run nursery passes directly without nested stop!
     (dolist (n (%cp-nurseries pol))
       (let ((peeled (%nursery-mgc plan n roots)))
         (when (zerop peeled) (%nursery-ovc plan n roots)))))
    (t (claimore-collect-mature plan roots))))
(defun %claimore-sweep-mature-swiss-cheese (plan roots)
  "Hard-tail OOM / Swiss-cheese line-sweep fallback for global major GC when whole-block
reclamation leaves <= 2 free blocks (e.g. DLG-r in-place promoted nursery blocks).
Reclaims dead objects inside surviving :mature blocks into reusable line holes, releases
newly-empty blocks, and refreshes exact source-local Strata edges."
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
      ;; Sweep dead objects out of :mature & :large-start blocks and rebuild exact line maps!
      (begin-collection-mutation plan)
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
               (stratum-clear lines)
               (flet ((sweep-idx (idx)
                        (let* ((off (ash (the fixnum idx) gshift))
                               (addr (+ bbase off))
                               (gidx (ash (- addr base) (- gshift))))
                          (if (= 1 (stratum-ref marks gidx))
                              (let* ((span (object-span model (reference-at model addr)))
                                     (l0 (ash off (- lshift)))
                                     (l1 (ash (+ off span lmask) (- lshift))))
                                (stratum-fill-range lines l0 l1 1)
                                (incf live))
                              (progn
                                (setf (stratum-ref starts idx) 0)
                                (incf dead))))))
                 (declare (dynamic-extent #'sweep-idx))
                 (stratum-map-set-range starts 0 (stratum-cell-count starts) #'sweep-idx))
               (when (plusp dead)
                 (decf (block-allocated-objects b) dead)
                 (adjust-allocated-count space (- dead)))
               (if (zerop live)
                   (release-claimore-block space b)
                   (progn
                     (setf (block-cursor b) bbase
                           (%blk-hole-limit b) bbase)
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
  (when (<= (stratum-count-set (%cfp-in-stack (%sbs-pool (plan-mature plan)))) 2)
    (%claimore-sweep-mature-swiss-cheese plan roots)))
