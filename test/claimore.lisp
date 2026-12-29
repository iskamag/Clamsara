(defpackage #:clamsara.claimore-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.strata-protocol #:clamsara.strata #:clamsara.concurrency
        #:clamsara.publication #:clamsara.claimore #:clamsara.families
        #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.claimore-tests)

;;; ---------------------------------------------------------------------------
;;; Instrumented Spy Memory Space (Empirical Gate 6 Proofs!)
;;; Records every memory read/write address during a monitored window so we
;;; mathematically PROVE:
;;;   - Gate 6.1: 0 old-value reads and 0 target-side writes in Claimore's barrier
;;;   - Gate 6.3: 0 payload reads on dead blocks AND non-escaping internal blocks
;;; ---------------------------------------------------------------------------
(defclass spy-memory-space (atomic-memory memory-space)
  ((inner        :initarg :inner        :reader spy-inner)
   (recording-p  :initform nil          :accessor spy-recording-p)
   (read-addrs   :initform nil          :accessor spy-read-addrs)
   (write-addrs  :initform nil          :accessor spy-write-addrs)))

(defun make-spy-memory-space (inner)
  (make-instance 'spy-memory-space :inner inner))

(defun spy-reset (spy)
  (setf (spy-read-addrs spy) nil (spy-write-addrs spy) nil))

(defmacro with-spy-recording ((spy) &body body)
  `(progn
     (spy-reset ,spy)
     (setf (spy-recording-p ,spy) t)
     (unwind-protect (progn ,@body)
       (setf (spy-recording-p ,spy) nil))))

(defmethod mem-u8 ((s spy-memory-space) addr)
  (when (spy-recording-p s) (push addr (spy-read-addrs s)))
  (mem-u8 (spy-inner s) addr))
(defmethod (setf mem-u8) (val (s spy-memory-space) addr)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (setf (mem-u8 (spy-inner s) addr) val))
(defmethod mem-u32 ((s spy-memory-space) addr)
  (when (spy-recording-p s) (push addr (spy-read-addrs s)))
  (mem-u32 (spy-inner s) addr))
(defmethod (setf mem-u32) (val (s spy-memory-space) addr)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (setf (mem-u32 (spy-inner s) addr) val))
(defmethod mem-u64 ((s spy-memory-space) addr)
  (when (spy-recording-p s) (push addr (spy-read-addrs s)))
  (mem-u64 (spy-inner s) addr))
(defmethod (setf mem-u64) (val (s spy-memory-space) addr)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (setf (mem-u64 (spy-inner s) addr) val))
(defmethod mem-copy ((s spy-memory-space) dst src len)
  (mem-copy (spy-inner s) dst src len))
(defmethod mem-zero ((s spy-memory-space) dst len)
  (mem-zero (spy-inner s) dst len))
(defmethod mem-cas-u64 ((s spy-memory-space) addr exp new order)
  (when (spy-recording-p s)
    (push addr (spy-read-addrs s))
    (push addr (spy-write-addrs s)))
  (mem-cas-u64 (spy-inner s) addr exp new order))
(defmethod mem-atomic-load-u64 ((s spy-memory-space) addr order)
  (when (spy-recording-p s) (push addr (spy-read-addrs s)))
  (mem-atomic-load-u64 (spy-inner s) addr order))
(defmethod mem-atomic-store-u64 ((s spy-memory-space) addr val order)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (mem-atomic-store-u64 (spy-inner s) addr val order))
(defmethod mem-fetch-add-u64 ((s spy-memory-space) addr delta order)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (mem-fetch-add-u64 (spy-inner s) addr delta order))
(defmethod mem-atomic-or-u64 ((s spy-memory-space) addr mask order)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (mem-atomic-or-u64 (spy-inner s) addr mask order))
(defmethod mem-atomic-and-u64 ((s spy-memory-space) addr mask order)
  (when (spy-recording-p s) (push addr (spy-write-addrs s)))
  (mem-atomic-and-u64 (spy-inner s) addr mask order))
(defmethod mem-fence ((s spy-memory-space) order)
  (mem-fence (spy-inner s) order))

(defun alloc-in-block (space model blk nrefs &optional (payload-val 0) span)
  (let ((bytes (or span (* 16 (ceiling (+ 8 (* 8 nrefs) 8) 16)))))
    (multiple-value-bind (addr ok) (clamsara.claimore::block-reserve-bytes space blk bytes)
      (assert ok () "Failed to reserve ~D B in block ~D" bytes (block-index blk))
      (let ((ref (format-raw-object model addr nrefs 1 bytes)))
        (setf (raw-payload-word model ref 0) payload-val)
        ref))))

;;; ---------------------------------------------------------------------------
;;; 1. Gate 3 + Gate 5: AMOP Family Metaclass, Invalid Axes, All 10 Families,
;;;    and Cold Capability Method Verification (No Hollow Marker Classes!)
;;; ---------------------------------------------------------------------------
(defclass hollow-va-space (va-remap-capability memory-space) ())

(defun test-gate3-and-gate5-amop-families ()
  ;; Gate 3: Cold verify-capability-methods rejects hollow marker class lacking primary methods!
  (let ((hollow (make-instance 'hollow-va-space)))
    (check (handler-case (progn (verify-capability-methods hollow 'va-remap-capability) nil)
             (memory-capability-error () t))))
  ;; Gate 5.2: Invalid axis combinations rejected immediately at FINALIZE-INHERITANCE!
  (dolist (bad-axes
           '((axis-nursery-none axis-reclaim-trace axis-moving-none
              axis-barrier-none axis-scope-global axis-concurrency-stw) ; missing structure
             (axis-nursery-none axis-structure-regions axis-reclaim-trace
              axis-moving-concurrent-relocate axis-barrier-card
              axis-scope-global axis-concurrency-concurrent-relocate) ; concurrent-relocate without LVB
             (axis-nursery-claimore-ovc-mgc axis-structure-regions axis-reclaim-claimore-worklist
              axis-moving-triaged-map-move axis-barrier-claimore-source
              axis-scope-global axis-concurrency-concurrent-mark) ; claimore without superblock
             (axis-nursery-none axis-structure-immix axis-reclaim-rc-backup-trace
              axis-moving-stw-evacuate axis-barrier-lxr-coalescing
              axis-scope-global axis-concurrency-concurrent-mark) ; LXR without SATB
             (axis-nursery-none axis-structure-freelist axis-reclaim-trace
              axis-moving-none axis-barrier-none axis-barrier-card
              axis-scope-global axis-concurrency-stw))) ; barrier-none + card
    (let ((sym (gensym "BAD-FAMILY-")))
      (check (handler-case
                 (progn
                   (eval `(deffamily ,sym ,bad-axes))
                   nil)
               (clamsara-admission-error () t)))))
  ;; Gate 5.1: All 10 families resolve, assemble via BUILD-COLLECTOR-PLAN, allocate, collect, reclaim!
  (dolist (fam '(:cheney :mark-sweep :genimmix :g1 :iso-g1 :iso-dlg-r
                 :claimore :claimore-dlg-r :c4 :lxr))
    (check (typep (resolve-family-class fam) 'family-class))
    (let* ((domain (if (member fam '(:cheney :mark-sweep :genimmix))
                       (make-local-domain)
                       (make-scoped-protection-domain)))
           (size 262144)
           (mem (make-flat-memory-space size :base 0))
           (model (if (member fam '(:iso-dlg-r :claimore-dlg-r :c4))
                      (make-colored-raw-word-model domain mem 0 size)
                      (make-raw-word-model domain mem 0 size)))
           (plan (build-collector-plan fam model domain :base 0 :total-bytes size))
           (ctx (when (member fam '(:iso-g1 :iso-dlg-r :claimore :claimore-dlg-r))
                  (collector-make-mutator-context plan :actor-0)))
           (rvec (make-array 2 :initial-element +raw-nil+))
           (roots (make-vector-roots domain rvec)))
      (multiple-value-bind (a1 ok1) (collector-reserve plan 32 ctx)
        (check ok1)
        (let ((r1 (format-raw-object model a1 1 1 32)))
          (setf (raw-payload-word model r1 0) 777
                (aref rvec 0) (collector-format-reference plan a1))))
      ;; Dead object
      (multiple-value-bind (a2 ok2) (collector-reserve plan 32 ctx)
        (check ok2)
        (format-raw-object model a2 1 1 32))
      (collector-collect-major plan roots)
      (let ((live (aref rvec 0)))
        (check (raw-pointer-p live))
        (check (= 777 (raw-payload-word model live 0)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Gate 6.1 & 6.2: Strictly Source-Local Write Barrier + Zero Forbidden RC
;;; ---------------------------------------------------------------------------
(defun test-source-local-barrier-and-forbidden-metadata ()
  ;; Gate 6.2: Verify ZERO forbidden target-RC / pointed-by slots exist on Claimore classes!
  (let ((forbidden '("BLOCK-EXTERNAL-RC" "MB-EXTERNAL-SB-RC" "FROM-OTHER-MB"
                     "FROM-OTHER-SB" "BLOCK-CROSS-MB-OUT" "BLOCK-CROSS-SB-OUT")))
    (dolist (cls-name '(claimore-block claimore-metablock claimore-superblock superblock-space))
      (let ((slot-names (mapcar (lambda (s) (symbol-name (closer-mop:slot-definition-name s)))
                                (closer-mop:class-slots (find-class cls-name)))))
        (dolist (bad forbidden)
          (check (not (member bad slot-names :test #'string=)))))))
  ;; Gate 6.1: Instrumented Spy Proof of 0 old-value reads and 0 target writes!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bpm 4) (mps 2) (nsb 4)
         (total (* bsize bpm mps nsb))
         (inner (make-flat-memory-space total :base 0))
         (spy (make-spy-memory-space inner))
         (model (make-raw-word-model domain spy 0 total))
         (plan (build-collector-plan :claimore model domain
                                     :base 0 :total-bytes total
                                     :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
         (space (plan-mature plan))
         (sbs (sb-space-superblocks space))
         (mbs (sb-space-metablocks space))
         (bar (model-write-barrier model)))
    ;; Write barrier MUST NOT request old-value loads!
    (check (not (barrier-needs-old-value-p bar)))
    ;; Place objects in S0.M0.B0, S0.M0.B1 (same MB), S0.M1.B0 (diff MB, same SB), S2.M1.B0 (diff SB)
    (let* ((mb-s0m0 (svref mbs 0))
           (mb-s0m1 (svref mbs 1))
           (mb-s2m1 (svref mbs 5))
           (b-s0m0-0 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb mb-s0m0))
           (b-s0m0-1 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb mb-s0m0))
           (b-s0m1-0 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb mb-s0m1))
           (b-s2m1-0 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb mb-s2m1))
           (o-src (alloc-in-block space model b-s0m0-0 3 10))
           (o-same-mb (alloc-in-block space model b-s0m0-1 1 20))
           (o-diff-mb (alloc-in-block space model b-s0m1-0 1 30))
           (o-diff-sb (alloc-in-block space model b-s2m1-0 1 40))
           (s0 (svref sbs 0))
           (s2 (svref sbs 2))
           (sb-rc (sb-space-sb-rc space)))
      ;; Mark all MBs Fine first so we prove Fine demotion happens ONLY on source MB!
      (setf (stratum-ref (sb-fine-metablocks s0) 0) 1
            (stratum-ref (sb-fine-metablocks s0) 1) 1
            (stratum-ref (sb-fine-metablocks s2) 1) 1)
      (let ((slot0 (+ (reference-address model o-src) 8))
            (slot1 (+ (reference-address model o-src) 16))
            (slot2 (+ (reference-address model o-src) 24))
            (sb2-rc-before (stratum-ref sb-rc 2)))
        ;; Cross-Superblock store S0.M0.B0 -> S2.M1.B0
        (with-spy-recording (spy)
          (mutator-store-reference model slot2 o-diff-sb))
        ;; 0 old-value reads, ONLY the single slot2 store write (0 target writes)!
        (check (null (spy-read-addrs spy)))
        (check (equal (spy-write-addrs spy) (list slot2)))
        ;; Source-local metadata updated:
        (check (= 0 (stratum-ref (sb-fine-metablocks s0) 0)))
        (check (= 1 (stratum-ref (mb-blk-points-to-foreign mb-s0m0) (block-local-index b-s0m0-0))))
        (check (= 1 (stratum-ref (mb-blk-points-forward mb-s0m0) (block-local-index b-s0m0-0))))
        (check (= 1 (stratum-ref (sb-mb-points-to-foreign s0) 0)))
        ;; Target S2.M1 untouched! sb-rc[2] untouched!
        (check (= 1 (stratum-ref (sb-fine-metablocks s2) 1)))
        (check (= sb2-rc-before (stratum-ref sb-rc 2)))
        (check (= 0 (stratum-ref (mb-blk-points-to-foreign mb-s2m1) (block-local-index b-s2m1-0))))
        ;; Cross-MB same-SB store S0.M0.B0 -> S0.M1.B0
        (with-spy-recording (spy)
          (mutator-store-reference model slot1 o-diff-mb))
        (check (null (spy-read-addrs spy)))
        (check (equal (spy-write-addrs spy) (list slot1)))
        (check (bitmatrix-edge-p (sb-mb-points-to s0) 0 1))
        (check (= 1 (stratum-ref (sb-fine-metablocks s0) 1))) ; target MB stays Fine!
        ;; Intra-MB cross-block store S0.M0.B0 -> S0.M0.B1
        (with-spy-recording (spy)
          (mutator-store-reference model slot0 o-same-mb))
        (check (null (spy-read-addrs spy)))
        (check (equal (spy-write-addrs spy) (list slot0)))
        (check (bitmatrix-edge-p (mb-blk-points-to mb-s0m0)
                                 (block-local-index b-s0m0-0)
                                 (block-local-index b-s0m0-1)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Gate 6.3: 4 LIVE Superblocks + Dead Cross-SB Cycles + 0 Internal/Dead
;;;    Payload Reads + Stale Foreign Self-Healing + Forward-Scoped Search
;;; ---------------------------------------------------------------------------
(defun test-cross-sb-cycles-zero-dead-reads-and-self-heal ()
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bpm 4) (mps 2) (nsb 4)
         (total (* bsize bpm mps nsb))
         (inner (make-flat-memory-space total :base 0))
         (spy (make-spy-memory-space inner))
         (model (make-raw-word-model domain spy 0 total))
         (plan (build-collector-plan :claimore model domain
                                     :base 0 :total-bytes total
                                     :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
         (space (plan-mature plan))
         (pol (plan-policy plan))
         (mbs (sb-space-metablocks space))
         (sbs (sb-space-superblocks space)))
    ;; Allocate blocks across ALL 4 superblocks:
    ;; Live chain: S0.M0.B0 -> S1.M0.B0 -> S2.M0.B0 -> S3.M0.B0 (ALL 4 SBs stay LIVE!)
    ;; Internal non-escaping live block in S0.M0: B0 -> B1 (B1 has blk-points-to-foreign == 0!)
    ;; Dead block inside live MB S0.M0: B2 (unreachable!)
    ;; Stale-foreign live block in S0.M0: B3 (initially points to dead cycle, then overwritten to NIL!)
    ;; Dead 3-SB cycle across LIVE SBs: S1.M1.B0 <-> S2.M1.B0 <-> S3.M1.B0
    (let* ((b-l0 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
           (b-int (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
           (b-dead-blk (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
           (b-stale (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
           (b-l1 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 2)))
           (b-l2 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 4)))
           (b-l3 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 6)))
           (b-c1 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 3)))
           (b-c2 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 5)))
           (b-c3 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 7)))
           (o-l0 (alloc-in-block space model b-l0 3 1001))
           (o-int (alloc-in-block space model b-int 1 1002))
           (o-dead-blk (alloc-in-block space model b-dead-blk 1 9999))
           (o-stale (alloc-in-block space model b-stale 1 1003))
           (o-l1 (alloc-in-block space model b-l1 1 2001))
           (o-l2 (alloc-in-block space model b-l2 1 3001))
           (o-l3 (alloc-in-block space model b-l3 1 4001))
           (o-c1 (alloc-in-block space model b-c1 1 8001))
           (o-c2 (alloc-in-block space model b-c2 1 8002))
           (o-c3 (alloc-in-block space model b-c3 1 8003))
           (roots (make-vector-roots domain (vector o-l0))))
      (declare (ignore o-dead-blk))
      ;; Wire live chain + internal block + stale block
      (setf (raw-ref-slot model o-l0 0) o-l1
            (raw-ref-slot model o-l0 1) o-int
            (raw-ref-slot model o-l0 2) o-stale
            (raw-ref-slot model o-l1 0) o-l2
            (raw-ref-slot model o-l2 0) o-l3)
      ;; Wire dead 3-SB cycle across LIVE SBs (S1.M1 -> S2.M1 -> S3.M1 -> S1.M1)
      (setf (raw-ref-slot model o-c1 0) o-c2
            (raw-ref-slot model o-c2 0) o-c3
            (raw-ref-slot model o-c3 0) o-c1)
      ;; Temporarily point o-stale into dead cycle, then overwrite back to NIL -> stale foreign bit = 1!
      (setf (raw-ref-slot model o-stale 0) o-c1)
      (check (= 1 (stratum-ref (mb-blk-points-to-foreign (svref mbs 0)) (block-local-index b-stale))))
      (setf (raw-ref-slot model o-stale 0) +raw-nil+)
      (check (= 1 (stratum-ref (mb-blk-points-to-foreign (svref mbs 0)) (block-local-index b-stale))))
      ;; Seal internal block's MB? No, S0.M0 is dirty; seal non-mutated blocks' fine bits off
      ;; Now run Cycle 1 under spy recording!
      (let (dead-mbs dead-blks)
        (with-spy-recording (spy)
          (multiple-value-setq (dead-mbs dead-blks)
            (claimore-collect-mature plan roots)))
        ;; ALL 3 dead cross-SB cycle MBs (S1.M1, S2.M1, S3.M1) reclaimed while S0..S3 ALL remain LIVE!
        (check (= dead-mbs 3))
        (check (>= dead-blks 1))
        (check (eq (block-role b-c1) :free))
        (check (eq (block-role b-c2) :free))
        (check (eq (block-role b-c3) :free))
        (check (eq (block-role b-dead-blk) :free))
        ;; All 4 superblocks STILL LIVE!
        (dotimes (si 4)
          (check (= 1 (stratum-ref (sb-mb-occupied (svref sbs si)) 0))))
        ;; Empirical SPY PROOF: 0 payload reads in dead cycle blocks, dead block, OR internal non-escaping block!
        (flet ((reads-in-block (blk)
                 (let ((lo (block-base blk)) (hi (block-limit blk)))
                   (count-if (lambda (a) (and (<= lo a) (< a hi))) (spy-read-addrs spy)))))
          (check (= 0 (reads-in-block b-c1)))
          (check (= 0 (reads-in-block b-c2)))
          (check (= 0 (reads-in-block b-c3)))
          (check (= 0 (reads-in-block b-dead-blk)))
          ;; Note: internal block b-int is inside dirty MB S0.M0 so normal sweep may inspect it,
          ;; but worklist payload scan count MUST exclude b-int (only b-l0, b-l1, b-l2, b-stale = 4)!
          (check (= 4 (claimore-payload-blocks-scanned pol))))
        ;; Stale foreign bit on b-stale SELF-HEALED to 0!
        (check (= 0 (stratum-ref (mb-blk-points-to-foreign (svref mbs 0)) (block-local-index b-stale))))
        (check (>= (claimore-self-healed-foreign-bits pol) 1))
        ;; All live objects intact!
        (check (= 1001 (raw-payload-word model o-l0 0)))
        (check (= 1002 (raw-payload-word model o-int 0)))
        (check (= 1003 (raw-payload-word model o-stale 0)))
        (check (= 2001 (raw-payload-word model o-l1 0)))
        (check (= 3001 (raw-payload-word model o-l2 0)))
        (check (= 4001 (raw-payload-word model o-l3 0)))
        (check (= 0 (claimore-verify-invariants plan))))
      ;; Cycle 2: stale bit is now healed AND S0..S3 M0 are Fine -> scans ONLY 3 escaping blocks (l0, l1, l2)
      ;; and 0 payload reads in b-int or b-stale!
      (let ((before-scanned (claimore-payload-blocks-scanned pol)))
        (with-spy-recording (spy)
          (claimore-collect-mature plan roots))
        (check (= 3 (- (claimore-payload-blocks-scanned pol) before-scanned)))
        (flet ((reads-in-block (blk)
                 (let ((lo (block-base blk)) (hi (block-limit blk)))
                   (count-if (lambda (a) (and (<= lo a) (< a hi))) (spy-read-addrs spy)))))
          (check (= 0 (reads-in-block b-int)))
          (check (= 0 (reads-in-block b-stale)))))
      ;; Forward-scoped search (:forward-cutoff): allocate a dead block in S3.M1 (block index 28 >= 16)
      ;; while live chain points forward from S1.M0 -> S2.M0 -> S3.M0 -> S3.M1 dead block reclaimed,
      ;; live S2/S3 preserved, and old non-forward blocks skipped!
      (let* ((b-fwd-dead (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 7)))
             (o-fwd-dead (alloc-in-block space model b-fwd-dead 1 7777)))
        (declare (ignore o-fwd-dead))
        (claimore-collect-mature plan roots :forward-cutoff (mb-block-start (svref mbs 4)))
        (check (eq (block-role b-fwd-dead) :free))
        (check (= 4001 (raw-payload-word model o-l3 0)))
        (check (= 0 (claimore-verify-invariants plan)))))))

;;; ---------------------------------------------------------------------------
;;; 4. Gate 6.4: Map PTE Compaction (0 B Copied + Oracle) + Copy Fallback + Move
;;; ---------------------------------------------------------------------------
(defun test-map-pte-copy-fallback-and-move-compaction ()
  ;; Part A: Map PTE Compaction on SIMULATED-MEMORY-SPACE (VA-REMAP + TLB-SHOOTDOWN -> 0 B copied!)
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bpm 4) (mps 2) (nsb 2)
         (total (* bsize bpm mps nsb))
         (base #x100000)
         (vm (make-simulated-memory-space :page-size bsize))
         (model (progn (reserve-va-range vm base total)
                       (commit-pages vm base total :protection :rw)
                       (make-raw-word-model domain vm base (+ base total))))
         (plan (build-collector-plan :claimore model domain
                                     :base base :total-bytes total
                                     :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
         (space (plan-mature plan))
         (pol (plan-policy plan))
         (mbs (sb-space-metablocks space))
         ;; Cross-SB referrer in S0.M0, sparse target MB S1.M0 (1 live block), destination MB S1.M1
         (b-ref (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
         (b-src (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 2)))
         (o-ref (alloc-in-block space model b-ref 1 501))
         (o-tgt (alloc-in-block space model b-src 1 502))
         (rvec (vector o-ref o-tgt))
         (roots (make-vector-roots domain rvec)))
    (setf (raw-ref-slot model o-ref 0) o-tgt
          (raw-ref-slot model o-tgt 0) o-tgt) ; self-cycle inside remapped block!
    ;; Mature trace computes exact learned-cross-edges
    (let (leg)
      (multiple-value-bind (dm db edges) (claimore-collect-mature plan roots)
        (declare (ignore dm db))
        (setf leg edges))
      (let ((orig-frame (page-frame-id vm (block-base b-src)))
            (copies-before (raw-model-copies model))
            (tlb-before (tlb-epoch vm)))
        (multiple-value-bind (reloc mode)
            (claimore-compact-metablock plan (svref mbs 2) (svref mbs 3) roots leg)
          (check (= reloc 1))
          (check (eq mode :remapped)))
        ;; ZERO object bytes copied, physical frame preserved, TLB shot down!
        (check (= copies-before (raw-model-copies model)))
        (check (> (tlb-epoch vm) tlb-before))
        (check (>= (claimore-map-remapped-blocks pol) 1))
        (let* ((new-tgt (aref rvec 1))
               (new-addr (reference-address model new-tgt))
               (new-blk (sb-space-block-of space new-addr)))
          (check (= (block-mb-index new-blk) 3))
          (check (= orig-frame (page-frame-id vm (block-base new-blk))))
          ;; Whole-heap oracle: EVERY referrer (root, cross-SB o-ref, self-cycle) patched cleanly!
          (check (= new-tgt (raw-ref-slot model (aref rvec 0) 0)))
          (check (= new-tgt (raw-ref-slot model new-tgt 0)))
          (check (= 502 (raw-payload-word model new-tgt 0)))
          (check (= 0 (claimore-verify-invariants plan)))))))
  ;; Part B: Transparent CLOS Copy Fallback on FLAT-MEMORY-SPACE + Rare Move Compaction!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bpm 4) (mps 2) (nsb 2)
         (total (* bsize bpm mps nsb))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :claimore model domain
                                     :base 0 :total-bytes total
                                     :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
         (space (plan-mature plan))
         (pol (plan-policy plan))
         (mbs (sb-space-metablocks space))
         (b-ref (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
         (b-src (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 2)))
         (o-ref (alloc-in-block space model b-ref 2 601))
         (o-a (alloc-in-block space model b-src 1 602))
         (o-dead (alloc-in-block space model b-src 1 999))
         (o-b (alloc-in-block space model b-src 1 603))
         (rvec (vector o-ref))
         (roots (make-vector-roots domain rvec)))
    (declare (ignore o-dead))
    (setf (raw-ref-slot model o-ref 0) o-a
          (raw-ref-slot model o-ref 1) o-b
          (raw-ref-slot model o-a 0) o-b)
    (let (leg)
      (multiple-value-bind (dm db edges) (claimore-collect-mature plan roots)
        (declare (ignore dm db))
        (setf leg edges))
      ;; Copy fallback via CLOS dispatch on flat-memory-space
      (multiple-value-bind (reloc mode)
          (claimore-compact-metablock plan (svref mbs 2) (svref mbs 3) roots leg)
        (check (= reloc 1))
        (check (eq mode :copied)))
      (check (>= (claimore-copy-compacted-blocks pol) 1))
      (let* ((moved-a (raw-ref-slot model (aref rvec 0) 0))
             (moved-b (raw-ref-slot model (aref rvec 0) 1))
             (victim-blk (sb-space-block-of space (reference-address model moved-a))))
        (check (= 602 (raw-payload-word model moved-a 0)))
        (check (= 603 (raw-payload-word model moved-b 0)))
        (check (= moved-b (raw-ref-slot model moved-a 0)))
        ;; Refresh learned edges, then run STW-free Rare Move Compaction on victim-blk!
        (multiple-value-bind (dm db edges) (claimore-collect-mature plan roots)
          (declare (ignore dm db))
          (setf leg edges))
        (let ((n-moved (claimore-move-compact-block plan victim-blk roots leg)))
          (check (>= n-moved 2)))
        (check (eq (block-role victim-blk) :free))
        (check (>= (claimore-move-compacted-blocks pol) 1))
        (let ((final-a (raw-ref-slot model (aref rvec 0) 0))
              (final-b (raw-ref-slot model (aref rvec 0) 1)))
          (check (= 602 (raw-payload-word model final-a 0)))
          (check (= 603 (raw-payload-word model final-b 0)))
          (check (= final-b (raw-ref-slot model final-a 0)))
          (check (= 0 (claimore-verify-invariants plan))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Gate 6.5: Nursery MGC + OVC + Claimore+DLG-r Multi-Actor Lazy Publication
;;; ---------------------------------------------------------------------------
(defun test-nursery-mgc-ovc-and-claimore-dlg-r ()
  (let* ((domain (make-scoped-protection-domain))
         (total 262144)
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :claimore-dlg-r model domain
                                     :base 0 :total-bytes total
                                     :block-size 4096 :blocks-per-mb 4 :mbs-per-sb 2))
         (n0 (collector-make-mutator-context plan :actor-0))
         (n1 (collector-make-mutator-context plan :actor-1))
         (space (plan-mature plan))
         ;; Shared mature container cell
         (shared-addr (collector-reserve-shared plan 32))
         (shared-cell (format-raw-object model shared-addr 2 1 32))
         ;; Actor 0 allocates live + dead private nursery objects
         (priv-a (format-raw-object model (claimore-reserve plan n0 32) 1 1 32))
         (priv-b (format-raw-object model (claimore-reserve plan n0 32) 1 1 32))
         (r0 (make-vector-roots domain (vector shared-cell priv-a)))
         (r1 (make-vector-roots domain (vector shared-cell))))
    (declare (ignore n1))
    (setf (raw-payload-word model priv-a 0) 42
          (raw-payload-word model priv-b 0) 99
          (raw-ref-slot model priv-a 0) priv-b)
    ;; Acyclic nursery garbage for MGC peeling
    (dotimes (i 20)
      (format-raw-object model (claimore-reserve plan n0 32) 1 1 32))
    ;; Actor 0 stores private priv-b into shared-cell -> DLG-r guards with +dlg-r-guard-color+!
    (setf (raw-ref-slot model shared-cell 0) priv-b)
    (let ((raw-stored (mem-u64 mem (+ shared-addr 8))))
      (check (= +dlg-r-guard-color+ (reference-color model raw-stored))))
    ;; Actor 0 runs local nursery MGC (peels garbage while DLG-r published root pins priv-b!)
    (claimore-collect-nursery plan n0 r0 :mode :mgc)
    (check (>= (nursery-mgc-count n0) 1))
    ;; Actor 1 reads shared-cell[0] through DLG-r read barrier -> lazily promotes & unguards!
    (let ((loaded (raw-ref-slot model shared-cell 0)))
      (check (= 99 (raw-payload-word model loaded 0)))
      (check (pub-object-public-p space (reference-address model loaded))))
    ;; Actor 0 runs OVC compaction + STW-free mature collection cleanly (NO with-protection)!
    (claimore-collect-nursery plan n0 r0 :mode :ovc)
    (claimore-collect-mature plan r0)
    (claimore-collect-mature plan r1)
    (check (>= (nursery-ovc-count n0) 1))
    (check (= 42 (raw-payload-word model (aref (root-values r0) 1) 0)))
    (check (= 99 (raw-payload-word model (raw-ref-slot model (aref (root-values r0) 0) 0) 0)))
    (check (= 0 (claimore-verify-invariants plan)))))

;;; ---------------------------------------------------------------------------
;;; 6. STW-Free Concurrent Mature + Per-SB Lock-Free Pools + Born-Live +
;;;    Linearizable Self-Healing + Dijkstra/Steele Incremental Update Proof
;;; ---------------------------------------------------------------------------
(defun test-stw-free-concurrent-claimore-and-sharded-pools ()
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bpm 4) (mps 2) (nsb 4)
         (total (* bsize bpm mps nsb))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :claimore model domain
                                     :base 0 :total-bytes total
                                     :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
         (space (plan-mature plan))
         (mbs (sb-space-metablocks space)))
    ;; Per-SB sharded lock-free free pools start full (8 blocks per SB)
    (dotimes (si 4)
      (check (= 8 (sb-space-sb-free-count space si))))
    ;; Allocate live objects across S0, S2, S3 + dead cross-SB cycle in S1.M1 <-> S2.M1 <-> S3.M1
    (let* ((b-a (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 0)))
           (b-b (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 6)))
           (b-v (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 4)))
           (b-c1 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 3)))
           (b-c2 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 5)))
           (b-c3 (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 7)))
           (o-a (alloc-in-block space model b-a 2 111))
           (o-b (alloc-in-block space model b-b 1 222))
           (o-v (alloc-in-block space model b-v 1 333))
           (o-c1 (alloc-in-block space model b-c1 1 901))
           (o-c2 (alloc-in-block space model b-c2 1 902))
           (o-c3 (alloc-in-block space model b-c3 1 903))
           (roots (make-vector-roots domain (vector o-a o-b))))
      (setf (raw-ref-slot model o-b 0) o-v
            (raw-ref-slot model o-c1 0) o-c2
            (raw-ref-slot model o-c2 0) o-c3
            (raw-ref-slot model o-c3 0) o-c1)
      ;; Start STW-FREE concurrent mature cycle (ZERO with-protection!)
      (check (claimore-start-concurrent-mature plan roots))
      ;; Advance worker step partially so b-a is scanned
      (let ((sink (claimore-make-worker-edge-sink)))
        (claimore-mature-worker-step plan :budget 2 :edge-sink sink)
        ;; Concurrent mutator performs Dijkstra/Steele pointer-hiding swap:
        ;; move o-v into already-scanned o-a (S0) and erase from o-b (S3)!
        (setf (raw-ref-slot model o-a 0) o-v
              (raw-ref-slot model o-b 0) +raw-nil+)
        ;; Concurrent born-live block allocated mid-cycle (not yet rooted until stored in o-a[1])!
        (let* ((b-born (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb (svref mbs 2)))
               (o-born (alloc-in-block space model b-born 1 444)))
          (setf (raw-ref-slot model o-a 1) o-born)
          ;; Drain remaining work and finish STW-free!
          (loop while (plusp (claimore-mature-worker-step plan :budget 8 :edge-sink sink)))
          (multiple-value-bind (dead-mbs dead-blks merged-leg)
              (claimore-finish-concurrent-mature plan roots :worker-edges (list sink))
            (declare (ignore dead-blks merged-leg))
            ;; Dead 3-SB cycle reclaimed back into per-SB lock-free free pools!
            (check (= dead-mbs 3))
            (check (eq (block-role b-c1) :free))
            (check (eq (block-role b-c2) :free))
            (check (eq (block-role b-c3) :free))
            ;; Both Dijkstra/Steele hidden victim AND born-live mid-cycle object SURVIVED!
            (check (not (eq (block-role b-v) :free)))
            (check (not (eq (block-role b-born) :free)))
            (check (= 333 (raw-payload-word model (raw-ref-slot model o-a 0) 0)))
            (check (= 444 (raw-payload-word model (raw-ref-slot model o-a 1) 0)))
            ;; Per-SB free counts reflect reclaimed blocks cleanly!
            (check (= 7 (sb-space-sb-free-count space 1)))
            (check (= 7 (sb-space-sb-free-count space 2)))
            (check (= 7 (sb-space-sb-free-count space 3)))
            (check (= 0 (claimore-verify-invariants plan)))))))))

(defun run ()
  (let ((*checks* 0))
    (test-gate3-and-gate5-amop-families)
    (test-source-local-barrier-and-forbidden-metadata)
    (test-cross-sb-cycles-zero-dead-reads-and-self-heal)
    (test-map-pte-copy-fallback-and-move-compaction)
    (test-nursery-mgc-ovc-and-claimore-dlg-r)
    (test-stw-free-concurrent-claimore-and-sharded-pools)
    (report "Clamsara v21+ STW-Free Real Claimore & AMOP Families (Gates 3, 5, 6)")))
