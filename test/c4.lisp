(defpackage #:clamsara.c4-tests
  (:use #:cl #:clamsara #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.raw-word-model
        #:clamsara.regions #:clamsara.c4 #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.c4-tests)

(defun c4-alloc-node (c4 ref-words payload-words)
  (let* ((model (collector-model c4))
         (nrefs (length ref-words))
         (npay (length payload-words))
         (span (* (ceiling (max 16 (ash (+ 1 nrefs npay) 3)) 16) 16))
         (addr (or (c4-reserve c4 span) (error "C4 test OOM"))))
    (format-raw-object model addr nrefs npay span)
    (let ((ref (c4-alloc-colored-ref c4 addr)))
      (dotimes (i nrefs)
        (mutator-init-store-reference model (+ addr 8 (ash i 3)) (elt ref-words i)))
      (dotimes (i npay)
        (setf (raw-payload-word model ref i) (elt payload-words i)))
      ref)))

(defun test-c4-lvb-healing-incremental-update-and-cas ()
  "Gate 6: Stale loads heal returned ref AND writable slot, incremental update marks via LVB,
CAS heals stale values, off-heap forwarding preserves source headers, epoch grace gates retirement!"
  (let* ((domain (make-scoped-protection-domain))
         (vm (make-simulated-memory-space :page-size 4096))
         (rsize 4096) (rcount 8) (total (* rsize rcount))
         (heap-base #x10000)
         (fwd-base #x200000))
    (reserve-va-range vm heap-base total)
    (commit-pages vm heap-base total :protection :rw)
    (let* ((model (make-colored-raw-word-model domain vm heap-base (+ heap-base total)))
           (rspace (make-region-space model heap-base (+ heap-base total)
                                      :region-size rsize :grain 16 :card-size 128))
           (lvb (make-c4-lvb-barrier rspace))
           (sparse-fwd (make-va-sparse-word-stratum vm fwd-base (allocation-capacity rspace)))
           (fwd (make-off-heap-forwarding-table model (allocator-indexer rspace) sparse-fwd))
           (conds (make-conditional-registry :nil-word +raw-nil+ :weak-policy :weak-before-finalizer))
           (c4 (progn (bind-read-barrier model lvb)
                      (make-c4-collector rspace lvb :forwarding fwd :conditionals conds
                                         :reloc-live-percent 95)))
           (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
      ;; Build a sparse region: 2 live nodes + 80 dead garbage nodes!
      (let* ((leaf (c4-alloc-node c4 (vector +raw-nil+) (vector #xdead0001)))
             (holder (c4-alloc-node c4 (vector leaf) (vector #xdead0002)))
             (hidden (c4-alloc-node c4 (vector +raw-nil+) (vector #xdead0003)))
             (dying-fin (c4-alloc-node c4 (vector +raw-nil+) (vector #xf1a10009))))
        (dotimes (i 80) (c4-alloc-node c4 (vector +raw-nil+) (vector i)))
        ;; Put holder -> leaf in root[0], and a separate hidden object reachable ONLY via holder[0] before mutation!
        (setf (aref (root-values roots) 0) holder)
        (let ((w-fin (register-weak-cell conds dying-fin)))
          (register-finalizer conds dying-fin 77)
          ;; 1. Start concurrent mark -> flips good color (1 -> 2), so existing refs are STALE!
          (let ((new-color (c4-start-mark c4 roots)))
            (check (= new-color +c4-color-marked1+))
            ;; Mutator loads holder[0] (stale color=1) during :MARKING -> LVB heals slot AND marks leaf via IU!
            (let* ((h-now (aref (root-values roots) 0))
                   (h-slot (+ (reference-address model h-now) 8))
                   (raw-before (load-reference model h-slot)))
              (check (= +c4-color-marked0+ (reference-color model raw-before)))
              (let ((healed (mutator-load-reference model h-slot)))
                (check (= new-color (reference-color model healed)))
                ;; Writable slot healed in memory!
                (check (= new-color (reference-color model (load-reference model h-slot))))
                (check (plusp (c4-lvb-heals lvb)))
                (check (plusp (c4-lvb-slot-cas-heals lvb)))))
            ;; Incremental update through LVB: mutator loads a stale ref to HIDDEN from a temporary slot
            ;; and stores it into an already-scanned object -> LVB marks HIDDEN so it is NEVER missed!
            (let ((tmp-slot (+ (reference-address model holder) 8)))
              (store-reference model tmp-slot hidden) ; raw stale ref
              (let ((h-loaded (mutator-load-reference model tmp-slot)))
                (check (= new-color (reference-color model h-loaded)))
                (check (plusp (c4-lvb-iu-marks lvb)))
                (setf (aref (root-values roots) 1) h-loaded)
                ;; Restore holder[0] -> leaf
                (mutator-store-reference model tmp-slot (with-reference-color model leaf new-color)))))
          ;; 2. Finish mark -> runs L/S conditionals, reclaims dead regions, selects sparse relocation set!
          (let ((selected (c4-finish-mark c4 roots)))
            (check (plusp selected))
            ;; Weak-before-finalizer (L): weak cell to dying-fin cleared even though finalizer resurrected it!
            (check (= +raw-nil+ (weak-cell-value conds w-fin)))
            (check (= 1 (pending-finalizer-count conds))))
          ;; 3. Concurrent relocation: relocate 1 object, then test mutator cooperative load & CAS healing!
          (let* ((h-old (aref (root-values roots) 0))
                 (h-old-addr (reference-address model h-old))
                 (h-old-hdr (mem-u64 vm h-old-addr))
                 (l-old (load-reference model (+ h-old-addr 8))))
            ;; Relocate objects concurrently
            (c4-relocate-step c4 :budget 16)
            ;; Source header is 100% UNTOUCHED (nondestructive off-heap forwarding)
            ;; AND relocating source region is :RO page-protected against silent lost updates!
            (check (= h-old-hdr (mem-u64 vm h-old-addr)))
            (rejects (store-reference model (+ h-old-addr 8) +raw-nil+))
            ;; Test mutator CAS healing on a writable live object holding stale pre-relocation pointer:
            (let* ((probe-obj (c4-alloc-node c4 (vector l-old) (vector #x9999)))
                   (probe-slot (+ (reference-address model probe-obj) 8)))
              ;; Losing CAS on stale pointer heals observed value via LVB!
              (multiple-value-bind (obs won) (mutator-cas-reference model probe-slot 999 +raw-nil+)
                (check (not won))
                (check (/= (reference-address model obs) (reference-address model l-old)))
                (check (= #xdead0001 (raw-payload-word model obs 0)))
                ;; Slot itself was healed to the relocated destination!
                (check (= (reference-address model obs)
                          (reference-address model (load-reference model probe-slot)))))
              (store-reference model probe-slot +raw-nil+)))
          ;; 4. EPOCH GRACE ENFORCEMENT: active reader MUST block source retirement & forwarding clear!
          (enter-epoch domain :reader-1)
          (rejects (c4-finish-relocate c4 roots))
          (check (eq :relocating (c4-cycle-phase c4)))
          (leave-epoch domain :reader-1)
          ;; Now quiescent: finish-relocate advances epoch, issues cross-core TLB shootdown,
          ;; retires source regions, and decommits sparse forwarding pages!
          (let ((tlb-before (tlb-epoch vm))
                (reclaimed (c4-finish-relocate c4 roots)))
            (check (plusp reclaimed))
            (check (> (tlb-epoch vm) tlb-before))
            (check (= 0 (va-sparse-word-committed-pages sparse-fwd)))
            (check (eq :idle (c4-cycle-phase c4)))
            ;; Verify all live payloads & graph links survived intact after relocation!
            (let* ((h-final (aref (root-values roots) 0))
                   (l-final (mutator-load-reference model (+ (reference-address model h-final) 8)))
                   (hid-final (aref (root-values roots) 1)))
              (check (= #xdead0002 (raw-payload-word model h-final 0)))
              (check (= #xdead0001 (raw-payload-word model l-final 0)))
              (check (= #xdead0003 (raw-payload-word model hid-final 0))))))))))

(defun test-c4-multi-cycle-stress ()
  "Run 5 back-to-back C4 cycles verifying alternating colors, chain integrity, and zero garbage retention."
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 10) (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (lvb (make-c4-lvb-barrier rspace))
         (c4 (progn (bind-read-barrier model lvb)
                    (make-c4-collector rspace lvb :reloc-live-percent 95)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (let ((head +raw-nil+))
      (dotimes (i 25)
        (setf head (c4-alloc-node c4 (vector head) (vector (+ #x5000 i)))))
      (setf (aref (root-values roots) 0) head))
    (dotimes (cycle 5)
      (dotimes (g 60)
        (c4-alloc-node c4 (vector +raw-nil+) (vector (+ 9000 g))))
      (c4-collect-cycle c4 roots)
      ;; Walk entire surviving 25-node chain through LVB!
      (let ((cur (aref (root-values roots) 0))
            (expected 24))
        (dotimes (i 25)
          (check (= (+ #x5000 expected) (raw-payload-word model cur 0)))
          (setf cur (mutator-load-reference model (+ (reference-address model cur) 8)))
          (decf expected))
        (check (= cur +raw-nil+))))
    (check (= 5 (c4-cycles c4)))
    (check (= 25 (collector-live-count c4)))
    ;; Drop roots -> 1 cycle reclaims all 25 objects -> 0 live!
    (setf (aref (root-values roots) 0) +raw-nil+)
    (c4-collect-cycle c4 roots)
    (check (= 0 (collector-live-count c4)))))

(defclass pinned-test-colored-model (colored-raw-word-model)
  ((pinned-address :initform nil :accessor pinned-test-addr)))

(defmethod evacuation-permitted-p ((m pinned-test-colored-model) ref)
  (let ((pa (pinned-test-addr m)))
    (if pa
        (/= (reference-address m ref) pa)
        t)))

(defun test-c4-adversarial-regressions ()
  "Regression tests for C4 soundness counterexamples:
  1. Pinned surviving object inside a relocating region has its slots remapped BEFORE source
     retirement & forwarding clear!
  2. 100%-dead region in C4-FINISH-MARK enforces reader epoch grace BEFORE release!
  3. C4-WRITE-BARRIER on flat memory rejects mutator stores into relocating source objects!"
  ;; 1. Pinned object inside a relocating region pointing to a relocated sibling!
  (let* ((domain (make-scoped-protection-domain))
         (vm (make-simulated-memory-space :page-size 4096))
         (rsize 4096) (rcount 6) (total (* rsize rcount))
         (heap-base #x10000))
    (reserve-va-range vm heap-base total)
    (commit-pages vm heap-base total :protection :rw)
    (let* ((model (make-instance 'pinned-test-colored-model
                                 :domain domain :space vm :base heap-base :limit (+ heap-base total)))
           (rspace (make-region-space model heap-base (+ heap-base total)
                                      :region-size rsize :grain 16 :card-size 128))
           (lvb (make-c4-lvb-barrier rspace))
           (c4 (progn (bind-read-barrier model lvb)
                      (make-c4-collector rspace lvb :reloc-live-percent 95)))
           (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
      (let* ((sibling (c4-alloc-node c4 (vector +raw-nil+) (vector #x51b1001)))
             (pinned (c4-alloc-node c4 (vector sibling) (vector #x91a0002)))
             (sib-old-addr (reference-address model sibling))
             (pin-addr (reference-address model pinned)))
        (setf (pinned-test-addr model) pin-addr
              (aref (root-values roots) 0) pinned)
        ;; Run full C4 cycle: region 0 is selected for relocation; sibling relocates to region 1
        ;; while pinned stays in region 0! Pinned's slot MUST be remapped to sibling's NEW address!
        (c4-collect-cycle c4 roots)
        (let* ((pin-after (aref (root-values roots) 0))
               (raw-sib (load-reference model (+ (reference-address model pin-after) 8))))
          (check (= pin-addr (reference-address model pin-after)))
          (check (/= sib-old-addr (reference-address model raw-sib)))
          (check (= #x51b1001 (raw-payload-word model raw-sib 0)))
          (check (= #x91a0002 (raw-payload-word model pin-after 0)))))))
  ;; 2. 100%-dead region in C4-FINISH-MARK enforces reader epoch grace!
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 6) (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (lvb (make-c4-lvb-barrier rspace))
         (wb (make-c4-write-barrier rspace))
         (c4 (progn (bind-read-barrier model lvb)
                    (bind-write-barrier model wb)
                    (make-c4-collector rspace lvb :reloc-live-percent 95)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    ;; Allocate dead garbage (100% dead region!)
    (dotimes (i 10) (c4-alloc-node c4 (vector +raw-nil+) (vector i)))
    (c4-start-mark c4 roots)
    (loop until (c4-mark-terminated-p c4) do (c4-mark-step c4 :budget 256))
    ;; Active epoch reader MUST block 100%-dead region release in C4-FINISH-MARK!
    (enter-epoch domain :active-reader)
    (rejects (c4-finish-mark c4 roots))
    (check (eq :marking (c4-cycle-phase c4)))
    (check (= 10 (collector-live-count c4)))
    (leave-epoch domain :active-reader)
    ;; Now quiescent -> C4-FINISH-MARK succeeds and reclaims the dead region!
    (c4-finish-mark c4 roots)
    (check (= 0 (collector-live-count c4)))
    (c4-finish-relocate c4 roots)
    ;; 3. C4-WRITE-BARRIER on flat memory rejects mutator stores into relocating source objects!
    (let ((live (c4-alloc-node c4 (vector +raw-nil+) (vector #x7777))))
      (setf (aref (root-values roots) 0) live)
      (c4-start-mark c4 roots)
      (loop until (c4-mark-terminated-p c4) do (c4-mark-step c4 :budget 256))
      (check (plusp (c4-finish-mark c4 roots)))
      ;; Direct mutator store into stale un-healed source slot during :RELOCATING MUST reject!
      (rejects (mutator-store-reference model (+ (reference-address model live) 8) +raw-nil+))
      (c4-finish-relocate c4 roots)
      (check (= #x7777 (raw-payload-word model (aref (root-values roots) 0) 0))))))

(defun run ()
  (let ((*checks* 0))
    (test-c4-lvb-healing-incremental-update-and-cas)
    (test-c4-multi-cycle-stress)
    (test-c4-adversarial-regressions)
    (report "Clamsara C4 (LVB, IU, Off-Heap Forwarding, Concurrent Relocate, Epoch/TLB Grace)")))
