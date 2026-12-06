(defpackage #:clamsara.lxr-tests
  (:use #:cl #:clamsara #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.raw-word-model
        #:clamsara.lxr #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.lxr-tests)

(defun lxr-alloc-node (lxr ref-words payload-words)
  (let* ((model (collector-model lxr))
         (nrefs (length ref-words))
         (npay (length payload-words))
         (span (* (ceiling (max 16 (ash (+ 1 nrefs npay) 3)) 16) 16))
         (addr (or (lxr-reserve lxr span) (error "LXR test OOM")))
         (ref (format-raw-object model addr nrefs npay span)))
    (dotimes (i nrefs)
      (mutator-store-reference model (+ addr 8 (ash i 3)) (elt ref-words i)))
    (dotimes (i npay)
      (setf (raw-payload-word model ref i) (elt payload-words i)))
    ref))

(defun rc-pause (lxr roots)
  (let ((d (collector-domain lxr)))
    (acquire-protection d lxr)
    (unwind-protect (lxr-collect-rc lxr roots)
      (release-protection d lxr))))

(defun major-trace (lxr roots)
  (let ((d (collector-domain lxr)))
    (acquire-protection d lxr)
    (unwind-protect (collect-major lxr roots)
      (release-protection d lxr))))

(defun test-lxr-coalescing-immediate-rc-and-zero-newborn-barrier ()
  "Verify newborn logged=1 skips barrier, 50 mutations coalesce to 1 snapshot, and acyclic garbage reclaims via RC!"
  (let* ((domain (make-local-domain))
         (total 65536)
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096))
         (barrier (make-lxr-coalescing-barrier immix))
         (lxr (progn (bind-write-barrier model barrier)
                     (make-lxr-collector immix barrier)))
         (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    ;; Verify object-coalescing barrier contract: needs-source-object = T, needs-old-value = NIL!
    (check (barrier-needs-source-object-p barrier))
    (check (not (barrier-needs-old-value-p barrier)))
    ;; Allocate 30 dead newborn objects + 1 rooted chain (root -> a -> b -> c)
    (let* ((c (lxr-alloc-node lxr (vector +raw-nil+) (vector #x1003)))
           (b (lxr-alloc-node lxr (vector c) (vector #x1002)))
           (a (lxr-alloc-node lxr (vector b) (vector #x1001))))
      (setf (aref (root-values roots) 0) a)
      (dotimes (i 30) (lxr-alloc-node lxr (vector +raw-nil+) (vector i)))
      ;; All newborn init stores were skipped (logged-bit = 1 on birth -> 0 snapshots!)
      (check (= 0 (lxr-barrier-snapshots barrier)))
      (check (plusp (lxr-barrier-coalesced-skips barrier)))
      ;; 1st RC pause: immediately reclaims all 30 dead newborns, preserves a->b->c with exact RCs!
      (rc-pause lxr roots)
      (check (= 3 (collector-live-count lxr)))
      (check (= 30 (lxr-rc-reclaimed lxr)))
      (check (= 0 (lxr-object-rc lxr a))) ; root-pinned only (heap RC = 0!)
      (check (= 1 (lxr-object-rc lxr b)))
      (check (= 1 (lxr-object-rc lxr c)))
      ;; Mutate mature object `a` 50 times in the same epoch -> COALESCES into exactly 1 snapshot!
      (let ((d (lxr-alloc-node lxr (vector +raw-nil+) (vector #x1004))))
        (dotimes (i 50)
          (setf (raw-ref-slot model a 0) (if (evenp i) d b)))
        ;; Final value of a[0] is b (since i=49 is odd); snapshots rose by EXACTLY 1!
        (check (= 1 (lxr-barrier-snapshots barrier)))
        (rc-pause lxr roots)
        ;; `d` died cleanly; a->b->c all survived with exact RCs!
        (check (= 3 (collector-live-count lxr)))
        (check (= 1 (lxr-object-rc lxr b)))
        (check (= 1 (lxr-object-rc lxr c))))
      ;; Drop root[0] -> cascading RC immediately reclaims a -> b -> c (0 live, zero tracing!)
      (setf (aref (root-values roots) 0) +raw-nil+)
      (rc-pause lxr roots)
      (check (= 0 (collector-live-count lxr)))
      (check (= 0 (lxr-backup-traces lxr))))))

(defun test-lxr-stuck-rc-cycles-satb-backup-and-conditionals ()
  "Verify 2-bit RC saturation (+RC-STUCK+), cycle retention under RC, reclamation & RC-unsticking
via SATB backup trace sharing the SAME coalescing barrier, plus L/S conditionals!"
  (let* ((domain (make-local-domain))
         (total 65536)
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096))
         (barrier (make-lxr-coalescing-barrier immix))
         (conds (make-conditional-registry :nil-word +raw-nil+ :weak-policy :weak-before-finalizer))
         (lxr (progn (bind-write-barrier model barrier)
                     (make-lxr-collector immix barrier :conditionals conds)))
         (roots (make-vector-roots domain (make-array 12 :initial-element +raw-nil+))))
    ;; 1. Unreachable 2-cycle (x <-> y) + 2. Stuck-RC target (3 holders -> target, saturating RC to 3!)
    (let* ((x (lxr-alloc-node lxr (vector +raw-nil+) (vector #xc1c1)))
           (y (lxr-alloc-node lxr (vector x) (vector #xc1c2)))
           (stuck (lxr-alloc-node lxr (vector +raw-nil+) (vector #x570c)))
           (h1 (lxr-alloc-node lxr (vector stuck) (vector 1)))
           (h2 (lxr-alloc-node lxr (vector stuck) (vector 2)))
           (h3 (lxr-alloc-node lxr (vector stuck) (vector 3)))
           (keep (lxr-alloc-node lxr (vector +raw-nil+) (vector #xbeef)))
           (satb-saved (lxr-alloc-node lxr (vector +raw-nil+) (vector #x5a7b)))
           (dying-fin (lxr-alloc-node lxr (vector +raw-nil+) (vector #xf1a1))))
      (setf (raw-ref-slot model x 0) y
            (raw-ref-slot model keep 0) satb-saved)
      (setf (aref (root-values roots) 0) h1
            (aref (root-values roots) 1) h2
            (aref (root-values roots) 2) h3
            (aref (root-values roots) 3) keep)
      (let ((w-fin (register-weak-cell conds dying-fin)))
        (register-finalizer conds dying-fin 88)
        ;; 1st RC pause: establishes exact 2-bit RCs; stuck hits +RC-STUCK+ (3)!
        (rc-pause lxr roots)
        (check (= +rc-stuck+ (lxr-object-rc lxr stuck)))
        (check (= 1 (lxr-object-rc lxr x)))
        (check (= 1 (lxr-object-rc lxr y)))
        ;; Drop h2 and h3 so true RC of `stuck` is now 1 — STILL stays +RC-STUCK+ under pure RC!
        (setf (aref (root-values roots) 1) +raw-nil+
              (aref (root-values roots) 2) +raw-nil+)
        (rc-pause lxr roots)
        (check (= +rc-stuck+ (lxr-object-rc lxr stuck)))
        ;; Unreachable cycle x<->y is still retained under pure RC (sound!).
        (check (collector-contains-start-p lxr (reference-address model x)))
        ;; Active finalizer target `dying-fin` was NOT prematurely freed by RC!
        (check (collector-contains-start-p lxr (reference-address model dying-fin)))
        (check (= #xf1a1 (raw-payload-word model dying-fin 0)))
        ;; Now run Concurrent SATB Backup Trace interleaved with mutator overwriting keep[0]!
        (lxr-start-backup-trace lxr roots)
        ;; Mutator overwrites keep[0] (satb-saved -> +raw-nil+) during backup trace!
        ;; LXR's coalescing barrier snapshots satb-saved into SATB so it survives this trace!
        (setf (raw-ref-slot model keep 0) +raw-nil+)
        (lxr-trace-step lxr :budget 64)
        (acquire-protection domain lxr)
        (unwind-protect (lxr-finish-backup-trace lxr roots)
          (release-protection domain lxr))
        ;; Cycle x<->y RECLAIMED!
        (check (not (collector-contains-start-p lxr (reference-address model x))))
        (check (not (collector-contains-start-p lxr (reference-address model y))))
        (check (>= (lxr-cycle-reclaimed lxr) 2))
        ;; `stuck` was UNSTUCK back down to exact RC = 1 (only h1 points to it now)!
        (check (= 1 (lxr-object-rc lxr stuck)))
        ;; SATB preserved `satb-saved` through the concurrent overwrite!
        (check (collector-contains-start-p lxr (reference-address model satb-saved)))
        ;; Weak-before-finalizer (L): weak cell to dying-fin cleared while finalizer GENUINELY resurrected it!
        (check (= +raw-nil+ (weak-cell-value conds w-fin)))
        (check (= 1 (pending-finalizer-count conds)))
        (check (collector-contains-start-p lxr (reference-address model dying-fin)))
        (check (= #xf1a1 (raw-payload-word model dying-fin 0)))
        ;; Drop h1 -> now that `stuck` is unstuck (RC=1), next pure RC pause frees BOTH h1 and stuck!
        (setf (aref (root-values roots) 0) +raw-nil+)
        (rc-pause lxr roots)
        (check (not (collector-contains-start-p lxr (reference-address model stuck))))))))

(defun test-lxr-adversarial-regressions ()
  "Regression tests for LXR soundness counterexamples:
  1. RC pins active fin-targets, fin-support, pending-support, and live eph-vals, AND clears
     weak cells & ephemerons whose target/key was reclaimed by RC!
  2. Pre-logged object (logged-bit=1 BEFORE backup trace) overwritten during backup trace
     STILL preserves its overwritten target via T0 snapshot!
  3. Tiny satb-buffer + tiny work-capacity forcing BOTH SATB overflow AND trace-overflow rescan!"
  ;; 1. RC conditional pinning & dead weak/ephemeron clearing
  (let* ((domain (make-local-domain))
         (total 65536)
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096))
         (barrier (make-lxr-coalescing-barrier immix))
         (conds (make-conditional-registry :nil-word +raw-nil+))
         (lxr (progn (bind-write-barrier model barrier)
                     (make-lxr-collector immix barrier :conditionals conds)))
         (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    (let* ((dead-weak (lxr-alloc-node lxr (vector +raw-nil+) (vector #xdead1)))
           (dead-key (lxr-alloc-node lxr (vector +raw-nil+) (vector #xdead2)))
           (dead-val (lxr-alloc-node lxr (vector +raw-nil+) (vector #xdead3)))
           (live-key (lxr-alloc-node lxr (vector +raw-nil+) (vector #x1101)))
           (live-val (lxr-alloc-node lxr (vector +raw-nil+) (vector #x1102)))
           (fin-tgt (lxr-alloc-node lxr (vector +raw-nil+) (vector #xf1a01)))
           (fin-sup (lxr-alloc-node lxr (vector +raw-nil+) (vector #xf1a02))))
      (setf (aref (root-values roots) 0) live-key)
      (let ((w-dead (register-weak-cell conds dead-weak))
            (e-dead (register-ephemeron conds dead-key dead-val))
            (e-live (register-ephemeron conds live-key live-val)))
        (register-finalizer conds fin-tgt 66 fin-sup)
        ;; RC pause reclaims dead-weak & dead-key, clears w-dead & e-dead, and PINS live-val, fin-tgt, fin-sup!
        (rc-pause lxr roots)
        (check (= +raw-nil+ (weak-cell-value conds w-dead)))
        (multiple-value-bind (dk dv dact) (ephemeron-entry conds e-dead)
          (declare (ignore dk dv))
          (check (not dact)))
        (check (collector-contains-start-p lxr (reference-address model live-val)))
        (check (collector-contains-start-p lxr (reference-address model fin-tgt)))
        (check (collector-contains-start-p lxr (reference-address model fin-sup)))
        ;; Next RC pause reclaims now-unpinned dead-val!
        (rc-pause lxr roots)
        (check (not (collector-contains-start-p lxr (reference-address model dead-val))))
        ;; Backup trace resurrects fin-tgt WITH pending-support fin-sup AND preserves e-live!
        (major-trace lxr roots)
        (multiple-value-bind (lk lv lact) (ephemeron-entry conds e-live)
          (check (and lact (= lk live-key) (= lv live-val))))
        (multiple-value-bind (pt tag ok ps) (pop-pending-finalizer conds)
          (check (and ok (= tag 66) (= pt fin-tgt) (= ps fin-sup)))))))
  ;; 2. Pre-logged object (logged-bit=1 BEFORE backup trace) overwritten during backup trace!
  (let* ((domain (make-local-domain))
         (total 65536)
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096))
         (barrier (make-lxr-coalescing-barrier immix))
         (lxr (progn (bind-write-barrier model barrier)
                     (make-lxr-collector immix barrier)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (let* ((target (lxr-alloc-node lxr (vector +raw-nil+) (vector #x5afe01)))
           (holder (lxr-alloc-node lxr (vector +raw-nil+) (vector #x5afe02))))
      (setf (aref (root-values roots) 0) holder
            (aref (root-values roots) 1) target)
      ;; RC pause clears logged-bits -> holder & target become mature unlogged (logged-bit=0).
      (rc-pause lxr roots)
      ;; Mutate holder BEFORE backup trace starts -> sets logged-bit(holder)=1 and pushes to mod-buffer!
      (setf (raw-ref-slot model holder 0) target
            (aref (root-values roots) 1) +raw-nil+)
      ;; Start backup trace WHILE holder ALREADY has logged-bit=1 (and target is ONLY reachable via holder[0]!)
      (lxr-start-backup-trace lxr roots)
      ;; Overwrite holder[0] = nil during backup trace (barrier takes coalesced-skip because logged-bit=1!)
      (setf (raw-ref-slot model holder 0) +raw-nil+)
      (acquire-protection domain lxr)
      (unwind-protect (lxr-finish-backup-trace lxr roots) (release-protection domain lxr))
      ;; T0 snapshot of mod-buffer MUST have preserved target!
      (check (collector-contains-start-p lxr (reference-address model target)))
      (check (= #x5afe01 (raw-payload-word model target 0)))))
  ;; 3. SATB buffer overflow + WORK-PACKET-POOL trace-overflow rescan!
  (let* ((domain (make-local-domain))
         (total 65536)
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096))
         ;; Tiny buffer-capacity=2 (satb-buffer length 8) + tiny work-capacity=4 -> forces overflow!
         (barrier (make-lxr-coalescing-barrier immix :buffer-capacity 64))
         (lxr (progn (bind-write-barrier model barrier)
                     (make-lxr-collector immix barrier :buffer-capacity 512 :work-capacity 4)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    ;; Build a 300-node deep live chain exceeding the 4*64=256 work-packet-pool capacity!
    (let ((head +raw-nil+))
      (dotimes (i 300)
        (setf head (lxr-alloc-node lxr (vector head) (vector (+ #x3000 i)))))
      (setf (aref (root-values roots) 0) head)
      ;; Shrink satb-buffer to 2 slots to also force SATB overflow during backup trace!
      (rc-pause lxr roots)
      (setf (slot-value barrier 'clamsara.lxr::satb-buffer)
            (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
      (let* ((extra1 (lxr-alloc-node lxr (vector +raw-nil+) (vector #xe1)))
             (extra2 (lxr-alloc-node lxr (vector +raw-nil+) (vector #xe2)))
             (extra3 (lxr-alloc-node lxr (vector +raw-nil+) (vector #xe3)))
             (box (lxr-alloc-node lxr (vector extra1 extra2 extra3) (vector #xb0))))
        (setf (aref (root-values roots) 1) box)
        (rc-pause lxr roots)
        (lxr-start-backup-trace lxr roots)
        ;; Mutating box snapshots 3 refs into a 2-slot satb-buffer -> 3rd ref overflows to direct mark!
        (setf (raw-ref-slot model box 0) +raw-nil+
              (raw-ref-slot model box 1) +raw-nil+
              (raw-ref-slot model box 2) +raw-nil+)
        (acquire-protection domain lxr)
        (unwind-protect (lxr-finish-backup-trace lxr roots) (release-protection domain lxr))
        ;; All 3 SATB-saved objects AND all 300 chain nodes MUST survive intact!
        (check (collector-contains-start-p lxr (reference-address model extra1)))
        (check (collector-contains-start-p lxr (reference-address model extra2)))
        (check (collector-contains-start-p lxr (reference-address model extra3)))
        (let ((cur (aref (root-values roots) 0)) (cnt 0))
          (loop while (/= cur +raw-nil+) do
            (check (= (+ #x3000 (- 299 cnt)) (raw-payload-word model cur 0)))
            (setf cur (raw-ref-slot model cur 0))
            (incf cnt))
          (check (= 300 cnt)))))))

(defun run ()
  (let ((*checks* 0))
    (test-lxr-coalescing-immediate-rc-and-zero-newborn-barrier)
    (test-lxr-stuck-rc-cycles-satb-backup-and-conditionals)
    (test-lxr-adversarial-regressions)
    (report "Clamsara LXR (2-Bit Saturating Coalescing RC + Immix + SATB Backup Trace)")))
