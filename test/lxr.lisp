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

(defun run ()
  (let ((*checks* 0))
    (test-lxr-coalescing-immediate-rc-and-zero-newborn-barrier)
    (test-lxr-stuck-rc-cycles-satb-backup-and-conditionals)
    (report "Clamsara LXR (2-Bit Saturating Coalescing RC + Immix + SATB Backup Trace)")))
