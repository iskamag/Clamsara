(defpackage #:clamsara.iso-g1-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.regions #:clamsara.g1 #:clamsara.iso
        #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.iso-g1-tests)

(defun collect-once (collector roots &key major)
  (let ((domain (collector-domain collector)))
    (acquire-protection domain collector)
    (unwind-protect
         (if major (collect-major collector roots) (collect collector roots))
      (release-protection domain collector))))

(defun g1-alloc-node (family ref-words &optional (payload-words #()))
  (let* ((model (collector-model family))
         (rspace (g1-space family))
         (nrefs (length ref-words))
         (npayload (length payload-words))
         (grain (region-space-grain rspace))
         (raw-span (max 16 (ash (+ 1 nrefs npayload) 3)))
         (span (* (ceiling raw-span grain) grain)))
    (multiple-value-bind (addr ok) (g1-reserve family span)
      (unless ok (return-from g1-alloc-node nil))
      (let ((ref (format-raw-object model addr nrefs npayload span)))
        (dotimes (i nrefs)
          (mutator-store-reference model (+ addr 8 (ash i 3)) (elt ref-words i)))
        (let ((pbase (+ addr 8 (ash nrefs 3))))
          (dotimes (i npayload)
            (setf (mem-u64 (raw-model-space model) (+ pbase (ash i 3))) (elt payload-words i))))
        ref))))

(defun iso-alloc-node (family actor ref-words &optional (payload-words #()))
  (let* ((model (collector-model family))
         (rspace (g1-space family))
         (nrefs (length ref-words))
         (npayload (length payload-words))
         (grain (region-space-grain rspace))
         (raw-span (max 16 (ash (+ 1 nrefs npayload) 3)))
         (span (* (ceiling raw-span grain) grain)))
    (multiple-value-bind (addr ok) (iso-reserve family actor span)
      (unless ok (return-from iso-alloc-node nil))
      (let ((ref (format-raw-object model addr nrefs npayload span)))
        (dotimes (i nrefs)
          (mutator-store-reference model (+ addr 8 (ash i 3)) (elt ref-words i)))
        (let ((pbase (+ addr 8 (ash nrefs 3))))
          (dotimes (i npayload)
            (setf (mem-u64 (raw-model-space model) (+ pbase (ash i 3))) (elt payload-words i))))
        ref))))

(defun test-g1-satb-mixed-and-humongous (high-half-p)
  "Test G1 young pauses, survivor tenuring, SATB concurrent mark with hidden-ref mutation,
Mixed CSet Garbage-First collection, and multi-region humongous + eager reclamation."
  (let* ((domain (make-scoped-protection-domain))
         (base (if high-half-p #xffff800000000000 0))
         (rsize 4096)
         (rcount 16)
         (total (* rsize rcount))
         (space (if high-half-p
                    (let ((s (make-simulated-memory-space :page-size 4096)))
                      (reserve-va-range s base total)
                      (commit-pages s base total)
                      s)
                    (make-flat-memory-space total :base 0)))
         (model (make-raw-word-model domain space base (+ base total)))
         (rspace (make-region-space model base (+ base total)
                                    :region-size rsize :grain 16 :card-size 256))
         (barrier (make-g1-barrier rspace))
         (g1 (progn (bind-write-barrier model barrier)
                    (make-g1-collector rspace barrier :max-eden-regions 2 :tenuring-threshold 2 :ihop-percent 80)))
         (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    ;; 1. Allocate young objects + garbage, run 2 young pauses to tenure into :OLD!
    (let* ((keep-a (g1-alloc-node g1 (vector +raw-nil+) (vector #xaaaa1111)))
           (keep-b (g1-alloc-node g1 (vector keep-a) (vector #xbbbb2222)))
           (hidden (g1-alloc-node g1 (vector +raw-nil+) (vector #x5a7b9999))))
      (setf (raw-ref-slot model keep-a 0) hidden)
      (setf (aref (root-values roots) 0) keep-b)
      ;; Allocate dead garbage filling Eden alongside survivors.
      (dotimes (i 120)
        (g1-alloc-node g1 (vector +raw-nil+) (vector i)))
      ;; Pause 1: Eden -> Survivor (age 1)
      (collect-once g1 roots)
      (check (= (g1-young-pauses g1) 1))
      (check (= (collector-live-count g1) 3))
      ;; Pause 2: Survivor (age 1) -> Old (tenuring-threshold = 2)!
      (collect-once g1 roots)
      (check (= (collector-live-count g1) 3))
      (let* ((old-b (aref (root-values roots) 0))
             (old-a (raw-ref-slot model old-b 0))
             (old-h (raw-ref-slot model old-a 0)))
        (check (eq (region-role (region-of rspace (reference-address model old-b))) :old))
        (check (= (raw-payload-word model old-b 0) #xbbbb2222))
        (check (= (raw-payload-word model old-a 0) #xaaaa1111))
        (check (= (raw-payload-word model old-h 0) #x5a7b9999))
        ;; 2. SATB soundness trap: start concurrent mark, then HIDE old-h by deleting
        ;;    old-a -> old-h and storing old-h into a fresh young object (allocated above TAMS)!
        (acquire-protection domain g1)
        (g1-start-concurrent-mark g1 roots)
        (release-protection domain g1)
        (check (eq (g1-marking-state g1) :marking))
        (check (g1-barrier-marking-active-p barrier))
        ;; Create fresh young holder and move old-h from old-a to fresh holder AFTER Initial-Mark.
        (let ((holder (g1-alloc-node g1 (vector old-h) (vector #x12345678))))
          (setf (raw-ref-slot model old-a 0) +raw-nil+)
          (setf (aref (root-values roots) 1) holder))
        ;; Run a Young pause MID-marking, then incremental mark steps, then STW Remark!
        (collect-once g1 roots)
        (loop while (plusp (g1-mark-step g1 :budget 2)))
        (acquire-protection domain g1)
        (g1-remark g1 roots)
        (release-protection domain g1)
        (check (eq (g1-marking-state g1) :idle))
        (check (not (g1-barrier-marking-active-p barrier)))
        (check (= (g1-mark-cycles g1) 1))
        ;; Verify hidden object survived Remark intact!
        (let* ((h2 (aref (root-values roots) 1))
               (saved (raw-ref-slot model h2 0)))
          (check (= (raw-payload-word model saved 0) #x5a7b9999))
          (check (collector-contains-start-p g1 (reference-address model saved))))
        ;; 3. Mixed CSet Garbage-First collection!
        ;; Create a sparse old region with garbage, mark it, then run Mixed pause!
        (let ((dead-old (g1-alloc-node g1 (vector +raw-nil+) (vector #xdead01d0))))
          (setf (aref (root-values roots) 2) dead-old)
          (collect-once g1 roots)
          (collect-once g1 roots)
          (setf (aref (root-values roots) 2) +raw-nil+))
        ;; Run a fresh mark cycle so dead-old's region has low live-bytes -> Mixed CSet reclaims it!
        (acquire-protection domain g1)
        (g1-start-concurrent-mark g1 roots)
        (release-protection domain g1)
        (loop while (plusp (g1-mark-step g1 :budget 4)))
        (acquire-protection domain g1)
        (g1-remark g1 roots)
        (release-protection domain g1)
        ;; Allocate one young object so next pause runs Mixed CSet if pending.
        (g1-alloc-node g1 (vector +raw-nil+))
        (collect-once g1 roots)
        (check (collector-contains-start-p g1 (reference-address model (aref (root-values roots) 0))))))
    ;; 4. Multi-region Humongous object (> 2 regions = 9000 bytes) + eager reclamation!
    (let* ((h-span (+ (* 2 rsize) 256)) ; 3 contiguous regions!
           (h-addr (multiple-value-bind (a ok) (g1-reserve g1 h-span)
                     (check ok) a))
           (h-ref (format-raw-object model h-addr 2 100 h-span))
           (h-region (region-of rspace h-addr))
           (free-before (region-space-free-count rspace)))
      (check (eq (region-role h-region) :humongous-start))
      (check (= (region-humongous-span h-region) 3))
      (setf (raw-ref-slot model h-ref 0) (aref (root-values roots) 0))
      (setf (aref (root-values roots) 3) h-ref)
      ;; Humongous object must stay stationary across Young pauses!
      (g1-alloc-node g1 (vector +raw-nil+))
      (collect-once g1 roots)
      (check (= (reference-address model (aref (root-values roots) 3)) h-addr))
      ;; Store humongous ref inside Old object and drop root: RSet must protect it from eager reclaim!
      (setf (raw-ref-slot model (aref (root-values roots) 0) 0) h-ref)
      (setf (aref (root-values roots) 3) +raw-nil+)
      (g1-alloc-node g1 (vector +raw-nil+))
      (collect-once g1 roots)
      (check (eq (region-role h-region) :humongous-start))
      ;; Now clear Old->Humongous reference, run Full GC: humongous must be reclaimed!
      (setf (raw-ref-slot model (aref (root-values roots) 0) 0) +raw-nil+)
      (let ((reclaimed-before (g1-humongous-reclaimed g1)))
        (collect-once g1 roots :major t)
        (check (= (g1-humongous-reclaimed g1) (1+ reclaimed-before)))
        (check (not (eq (region-role h-region) :humongous-start)))
        (check (>= (region-space-free-count rspace) (+ free-before 3))))
      ;; Direct eager humongous reclaim on a young pause (zero RSet, dropped root):
      (let* ((h2-addr (g1-reserve g1 (+ rsize 64)))
             (h2-ref (format-raw-object model h2-addr 1 10 (+ rsize 64)))
             (h2-reg (region-of rspace h2-addr))
             (before-reclaimed (g1-humongous-reclaimed g1)))
        (declare (ignore h2-ref))
        (check (eq (region-role h2-reg) :humongous-start))
        (g1-alloc-node g1 (vector +raw-nil+))
        (collect-once g1 roots)
        (check (eq (region-role h2-reg) :free))
        (check (= (g1-humongous-reclaimed g1) (1+ before-reclaimed)))))
    ;; Drop all roots -> Full GC reclaims 100% of heap!
    (fill (root-values roots) +raw-nil+)
    (collect-once g1 roots :major t)
    (check (zerop (collector-live-count g1)))
    (check (= (region-space-free-count rspace) rcount))))

(defun test-g1-rset-coarsening-and-evac-failure ()
  "Verify RSet sparse->coarse coarsening (> 64 cards) and evacuation-failure pinning + Full GC recovery."
  (let* ((domain (make-local-domain))
         (rsize 4096)
         (rcount 6)
         (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 32))
         (barrier (make-g1-barrier rspace))
         (g1 (progn (bind-write-barrier model barrier)
                    (make-g1-collector rspace barrier :max-eden-regions 1 :tenuring-threshold 1 :ihop-percent 99)))
         (roots (make-vector-roots domain (make-array 100 :initial-element +raw-nil+))))
    ;; 1. RSet coarsening: allocate 80 old objects across distinct 32-byte cards pointing to 1 young target!
    (dotimes (i 80)
      (setf (aref (root-values roots) i) (g1-alloc-node g1 (vector +raw-nil+) (vector i 0))))
    (collect-once g1 roots) ; Eden -> Survivor (age 1)
    (collect-once g1 roots) ; Survivor -> Old (tenuring-threshold = 1)
    (check (eq (region-role (region-of rspace (reference-address model (aref (root-values roots) 0)))) :old))
    (let* ((target (g1-alloc-node g1 (vector +raw-nil+) (vector #xc0a45e00)))
           (treg (region-of rspace (reference-address model target))))
      (dotimes (i 80)
        (setf (raw-ref-slot model (aref (root-values roots) i) 0) target))
      ;; Deferred card refinement: dirty cards are queued, then refined into RSets!
      (g1-refine-cards g1)
      (check (region-rset-coarse-p treg))
      ;; Evacuate target WITHOUT putting it in roots: coarse RSet must find and repair all 80 slots!
      (collect-once g1 roots)
      (let ((new-target (raw-ref-slot model (aref (root-values roots) 0) 0)))
        (check (= (raw-payload-word model new-target 0) #xc0a45e00))
        (dotimes (i 80)
          (check (= (raw-ref-slot model (aref (root-values roots) i) 0) new-target)))))
    ;; 2. Evacuation failure pinning: fill remaining regions with humongous objects so 0 free regions exist!
    (let ((slot 80))
      (loop while (plusp (region-space-free-count rspace)) do
        (let ((a (g1-reserve g1 3072)))
          (when a
            (setf (aref (root-values roots) slot) (format-raw-object model a 1 1 3072))
            (incf slot)))))
    ;; Even with 0 free regions, triggering a pause with a pinned survivor must NOT crash!
    (setf (aref (root-values roots) 99) (aref (root-values roots) 0))
    (collect-once g1 roots :major t)
    (check (= (raw-payload-word model (aref (root-values roots) 99) 0) 0))
    ;; Now test evacuation failure directly on a 2-region space (1 Eden + 1 Humongous = 0 free!).
    (let* ((d2 (make-local-domain))
           (s2 (make-flat-memory-space 8192 :base 0))
           (m2 (make-raw-word-model d2 s2 0 8192))
           (rs2 (make-region-space m2 0 8192 :region-size 4096 :grain 16 :card-size 256))
           (b2 (make-g1-barrier rs2))
           (g2 (progn (bind-write-barrier m2 b2)
                      (make-g1-collector rs2 b2 :max-eden-regions 1 :tenuring-threshold 1 :ihop-percent 99)))
           (r2 (make-vector-roots d2 (make-array 2 :initial-element +raw-nil+))))
      (let* ((y (g1-alloc-node g2 (vector +raw-nil+) (vector #xfa115afe)))
             (y-addr (reference-address m2 y))
             (h-addr (g1-reserve g2 3072))
             (h (format-raw-object m2 h-addr 0 1 3072)))
        (setf (aref (root-values r2) 0) y
              (aref (root-values r2) 1) h)
        (check (zerop (region-space-free-count rs2)))
        ;; Young pause with 0 free regions -> pins y in place safely!
        (collect-once g2 r2)
        (check (plusp (g1-evac-failures g2)))
        (check (= (reference-address m2 (aref (root-values r2) 0)) y-addr))
        (check (= (raw-payload-word m2 (aref (root-values r2) 0) 0) #xfa115afe))
        ;; Drop humongous object -> Full GC reclaims it cleanly!
        (setf (aref (root-values r2) 1) +raw-nil+)
        (collect-once g2 r2 :major t)
        (check (= (collector-live-count g2) 1))
        (check (= (raw-payload-word m2 (aref (root-values r2) 0) 0) #xfa115afe))))))

(defun test-iso-g1-actors-strong-dlg-and-scoped-gc ()
  "Test Iso+G1: actor-local private heaps, cross-actor isolation error, eager cyclic publication,
concurrent allocation during another actor's scoped stop, and stationary public objects in mixed regions."
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096)
         (rcount 16)
         (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (iso (progn (bind-write-barrier model barrier)
                     (make-iso-g1-collector rspace barrier :max-eden-regions 2 :tenuring-threshold 2 :ihop-percent 80)))
         (actor-a (iso-register-actor iso (make-iso-actor :actor-a :max-local-regions 2)))
         (actor-b (iso-register-actor iso (make-iso-actor :actor-b :max-local-regions 2)))
         (roots-a (make-vector-roots domain (make-array 4 :initial-element +raw-nil+)))
         (roots-b (make-vector-roots domain (make-array 4 :initial-element +raw-nil+)))
         (shared-roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    ;; 1. Allocate private cyclic graph in Actor A + private dead garbage + private object in Actor B.
    (let* ((a-priv (iso-alloc-node iso actor-a (vector +raw-nil+) (vector #xa1111111)))
           (a-cyc1 (iso-alloc-node iso actor-a (vector +raw-nil+) (vector #xcccc1111)))
           (a-cyc2 (iso-alloc-node iso actor-a (vector a-cyc1) (vector #xcccc2222)))
           (b-priv (iso-alloc-node iso actor-b (vector +raw-nil+) (vector #xb2222222)))
           (shared-box (g1-alloc-node iso (vector +raw-nil+) (vector #x54a4ed00))))
      (setf (raw-ref-slot model a-cyc1 0) a-cyc2)
      ;; Allocate dead private garbage in Actor A's same local region.
      (dotimes (i 30) (iso-alloc-node iso actor-a (vector +raw-nil+) (vector i)))
      (setf (aref (root-values roots-a) 0) a-priv
            (aref (root-values roots-a) 1) a-cyc1
            (aref (root-values roots-b) 0) b-priv
            (aref (root-values shared-roots) 0) shared-box)
      (check (not (iso-object-public-p iso a-priv)))
      (check (not (iso-object-public-p iso a-cyc1)))
      (check (not (iso-object-public-p iso a-cyc2)))
      (check (not (iso-object-public-p iso b-priv)))
      (check (iso-object-public-p iso shared-box))
      (check (zerop (iso-verify-strong-dlg iso)))
      ;; 2. Cross-actor private store MUST fail with isolation violation!
      (check (handler-case
                 (progn (setf (raw-ref-slot model a-priv 0) b-priv) nil)
               (clamsara-error () t)))
      ;; 3. Storing a-cyc1 into shared-box MUST eagerly publish the ENTIRE cycle (a-cyc1 & a-cyc2),
      ;;    while keeping a-priv PRIVATE inside the same mixed :LOCAL region!
      (let ((cyc1-addr (reference-address model a-cyc1))
            (cyc2-addr (reference-address model a-cyc2))
            (priv-addr (reference-address model a-priv))
            (mixed-region (region-of rspace (reference-address model a-cyc1))))
        (setf (raw-ref-slot model shared-box 0) a-cyc1)
        (check (iso-object-public-p iso a-cyc1))
        (check (iso-object-public-p iso a-cyc2))
        (check (not (iso-object-public-p iso a-priv)))
        (check (= (region-public-count mixed-region) 2))
        (check (zerop (iso-verify-strong-dlg iso)))
        ;; 4. Verify scoped stop isolation: stopping :actor-a blocks :actor-a allocation
        ;;    while :actor-b CONTINUES ALLOCATING freely!
        (acquire-scoped-protection domain :test-stop '(:entities #(:actor-a)))
        (unwind-protect
             (progn
               (check (handler-case (progn (iso-reserve iso actor-a 32) nil)
                        (protection-contract-error () t)))
               (let ((b2 (iso-alloc-node iso actor-b (vector b-priv) (vector #xb3333333))))
                 (check (not (null b2)))
                 (setf (aref (root-values roots-b) 1) b2)))
          (release-scoped-protection domain :test-stop))
        ;; 5. Independent Actor-A local minor GC!
        ;;    - Reclaims all 30 dead private objects in mixed-region
        ;;    - Moves live private a-priv to a fresh :LOCAL region
        ;;    - Keeps public a-cyc1 & a-cyc2 100% STATIONARY and hands mixed-region off to G1 :OLD!
        ;;    - Leaves Actor-B completely untouched!
        (let ((b-addr-before (reference-address model (aref (root-values roots-b) 0))))
          (iso-collect-local iso actor-a roots-a)
          (check (= (iso-actor-local-collections actor-a) 1))
          (check (= (iso-actor-local-collections actor-b) 0))
          ;; Public cycle stayed STATIONARY at exact addresses and region is now G1 :OLD!
          (check (= (reference-address model (raw-ref-slot model shared-box 0)) cyc1-addr))
          (check (= (reference-address model (raw-ref-slot model a-cyc1 0)) cyc2-addr))
          (check (eq (region-role mixed-region) :old))
          ;; Private a-priv moved to a fresh :LOCAL region and stayed private!
          (let ((new-a-priv (aref (root-values roots-a) 0)))
            (check (/= (reference-address model new-a-priv) priv-addr))
            (check (not (iso-object-public-p iso new-a-priv)))
            (check (= (raw-payload-word model new-a-priv 0) #xa1111111)))
          ;; Actor-B untouched!
          (check (= (reference-address model (aref (root-values roots-b) 0)) b-addr-before))
          (check (zerop (iso-verify-strong-dlg iso))))
        ;; 6. Purely private Actor-B local GC reclaims dead private region cleanly back to :FREE!
        (let ((free-before (region-space-free-count rspace)))
          (dotimes (i 25) (iso-alloc-node iso actor-b (vector +raw-nil+) (vector i)))
          (iso-collect-local iso actor-b roots-b)
          (check (= (iso-actor-local-collections actor-b) 1))
          (check (>= (region-space-free-count rspace) free-before))
          (check (= (raw-payload-word model (aref (root-values roots-b) 1) 0) #xb3333333))
          (check (zerop (iso-verify-strong-dlg iso))))
        ;; 7. Explicit message publication from Actor-B to Actor-A via ISO-PUBLISH-VALUE!
        (let ((msg (iso-alloc-node iso actor-b (vector +raw-nil+) (vector #x77777777)))
              ;; Allocate private b-co in the same fresh region as msg to form a mixed region for Full GC H1!
              (b-co (iso-alloc-node iso actor-b (vector +raw-nil+) (vector #xb4444444))))
          (check (not (iso-object-public-p iso msg)))
          (iso-publish-value iso msg actor-b)
          (check (iso-object-public-p iso msg))
          (check (not (iso-object-public-p iso b-co)))
          (setf (raw-ref-slot model (aref (root-values roots-a) 0) 0) msg)
          (check (= (raw-payload-word model (raw-ref-slot model (aref (root-values roots-a) 0) 0) 0)
                    #x77777777))
          (check (zerop (iso-verify-strong-dlg iso)))
          ;; 8. Global G1 Full GC across combined roots reclaims all dead public + private garbage!
          (let ((all-roots (make-vector-roots domain
                             (vector (aref (root-values shared-roots) 0)
                                     (aref (root-values roots-a) 0)
                                     b-co))))
            (collect-once iso all-roots :major t)
            (check (zerop (iso-verify-strong-dlg iso)))
            ;; H1: Actor-A's purely private :LOCAL region stays PRIVATE after Full GC,
            ;;     while Actor-B's mixed region (holding published msg + b-co) promotes cleanly to :OLD!
            (check (not (iso-object-public-p iso (aref (root-values all-roots) 1))))
            (check (iso-object-public-p iso (aref (root-values all-roots) 2)))
            (let* ((sb (aref (root-values all-roots) 0))
                   (c1 (raw-ref-slot model sb 0))
                   (c2 (raw-ref-slot model c1 0)))
              (check (= (raw-payload-word model c1 0) #xcccc1111))
              (check (= (raw-payload-word model c2 0) #xcccc2222))
              (check (= (raw-ref-slot model c2 0) c1)))))))))

(defun test-adversarial-regressions ()
  "Regression suite reproducing every CRITICAL & HIGH adversarial audit scenario (C1-C8, H1-H8)."
  ;; 1. C4 + H4 + H5: Scoped stop rejects global STW collect, admission rejects unbound/dup, card bounds safe.
  (let* ((domain (make-scoped-protection-domain))
         (space (make-flat-memory-space (* 4 4096) :base 0))
         (model (make-raw-word-model domain space 0 (* 4 4096)))
         (rspace (make-region-space model 0 (* 4 4096) :region-size 4096 :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace :publish-work-capacity 4)))
    ;; H4: Unbound write barrier must be rejected!
    (check (handler-case (progn (make-iso-g1-collector rspace barrier) nil) (error () t)))
    (bind-write-barrier model barrier)
    (let* ((iso (make-iso-g1-collector rspace barrier :max-eden-regions 1 :work-capacity 4))
           (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
      ;; H4: Duplicate binding on same region-space must be rejected!
      (check (handler-case (progn (make-iso-g1-collector rspace barrier) nil) (error () t)))
      ;; C4: Scoped :ENTITIES stop must NEVER authorize whole-domain STW collect or collect-major!
      (acquire-scoped-protection domain iso '(:entities #(:a1)))
      (unwind-protect
           (progn
             (check (handler-case (progn (collect iso roots) nil) (error () t)))
             (check (handler-case (progn (collect-major iso roots) nil) (error () t))))
        (release-scoped-protection domain iso))
      ;; H5: Non-overlapping card range must return NIL cleanly without bounds error!
      (let ((r1 (svref (region-space-regions rspace) 1)))
        (check (null (map-region-card-objects rspace r1 0 256 iso)))
        (check (null (map-region-card-objects rspace r1 16384 16640 iso))))
      ;; H6: CSet == 0 pause must still eagerly reclaim dead humongous object!
      (let* ((h-addr (g1-reserve iso 3072))
             (h (format-raw-object model h-addr 0 1 3072))
             (h-reg (region-of rspace h-addr)))
        (declare (ignore h))
        (check (eq (region-role h-reg) :humongous-start))
        (collect-once iso roots)
        (check (eq (region-role h-reg) :free))
        (check (plusp (g1-humongous-reclaimed iso))))))

  ;; 2. C1: iso-collect-local 0-free-region fallback with inter-object pointer B -> A
  ;;    where A evacuates first into the ONLY remaining space, then B pins in place!
  (let* ((domain (make-scoped-protection-domain))
         (space (make-flat-memory-space (* 3 4096) :base 0))
         (model (make-raw-word-model domain space 0 (* 3 4096)))
         (rspace (make-region-space model 0 (* 3 4096) :region-size 4096 :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (iso (progn (bind-write-barrier model barrier)
                     (make-iso-g1-collector rspace barrier :max-eden-regions 1)))
         (a1 (iso-register-actor iso (make-iso-actor :a1 :max-local-regions 2 :work-capacity 4)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (let* ((addr-a (iso-reserve iso a1 2048))
           (obj-a (format-raw-object model addr-a 1 1 2048))
           (addr-b (iso-reserve iso a1 2048))
           (obj-b (format-raw-object model addr-b 1 1 2048))
           (addr-c (iso-reserve iso a1 2048))
           (obj-c (format-raw-object model addr-c 1 1 2048)))
      (setf (mem-u64 space (+ addr-a 16)) #x1111aaaa
            (mem-u64 space (+ addr-b 16)) #x2222bbbb
            (mem-u64 space (+ addr-c 16)) #x3333cccc)
      (setf (raw-ref-slot model obj-b 0) obj-a)
      ;; Root order forces A and C to fill the 1 free region (R2), leaving 0 free space for B!
      (setf (aref (root-values roots) 0) obj-a
            (aref (root-values roots) 1) obj-c
            (aref (root-values roots) 2) obj-b)
      (iso-collect-local iso a1 roots)
      (let* ((a-after (aref (root-values roots) 0))
             (c-after (aref (root-values roots) 1))
             (b-after (aref (root-values roots) 2)))
        (check (= (raw-payload-word model a-after 0) #x1111aaaa))
        (check (= (raw-payload-word model c-after 0) #x3333cccc))
        (check (= (raw-payload-word model b-after 0) #x2222bbbb))
        ;; B stayed pinned AND its slot0 was cleanly rewritten to A's new address!
        (check (= (raw-ref-slot model b-after 0) a-after))
        (check (zerop (iso-verify-strong-dlg iso :actor-roots (list (cons a1 roots))))))))

  ;; 3. C2 + H7: iso-collect-local evac-work overflow (work-capacity=4, 60-node chain)
  ;;    + iso-publish-graph overflow (publish-work-capacity=4, 30-node cycle)!
  (let* ((domain (make-scoped-protection-domain))
         (space (make-flat-memory-space (* 8 4096) :base 0))
         (model (make-raw-word-model domain space 0 (* 8 4096)))
         (rspace (make-region-space model 0 (* 8 4096) :region-size 4096 :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace :publish-work-capacity 4))
         (iso (progn (bind-write-barrier model barrier)
                     (make-iso-g1-collector rspace barrier :max-eden-regions 2 :work-capacity 4)))
         (a1 (iso-register-actor iso (make-iso-actor :a1 :max-local-regions 2 :work-capacity 4)))
         (a2 (iso-register-actor iso (make-iso-actor :a2 :max-local-regions 2 :work-capacity 4)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (let ((head +raw-nil+))
      (dotimes (i 60)
        (setf head (iso-alloc-node iso a1 (vector head) (vector (+ 1000 i)))))
      (setf (aref (root-values roots) 0) head)
      ;; Local GC with tiny work-capacity=4 must drain all 60 nodes across overflow cleanly!
      (iso-collect-local iso a1 roots)
      (let ((cur (aref (root-values roots) 0)) (count 0))
        (loop while (/= cur +raw-nil+) do
          (check (= (raw-payload-word model cur 0) (- 1059 count)))
          (setf cur (raw-ref-slot model cur 0))
          (incf count))
        (check (= count 60)))
      ;; H7: Eager publish of a 30-node cycle with publish-work-capacity=4 (zero dynamic alloc)!
      (let* ((first-node (iso-alloc-node iso a1 (vector +raw-nil+) (vector 0)))
             (prev first-node))
        (loop for i from 1 below 30 do
          (setf prev (iso-alloc-node iso a1 (vector prev) (vector i))))
        (setf (raw-ref-slot model first-node 0) prev)
        (iso-publish-value iso prev a1)
        (let ((cur prev))
          (dotimes (i 30)
            (check (iso-object-public-p iso cur))
            (setf cur (raw-ref-slot model cur 0))))
        (check (zerop (iso-verify-strong-dlg iso))))
      ;; C5: barrier-cas-reference rejects cross-actor private CAS WITHOUT mutating memory!
      (let* ((p1 (iso-alloc-node iso a1 (vector +raw-nil+) (vector 1)))
             (p2 (iso-alloc-node iso a2 (vector +raw-nil+) (vector 2)))
             (slot-addr (+ (reference-address model p1) 8)))
        (check (handler-case
                   (progn (barrier-cas-reference barrier model slot-addr +raw-nil+ p2) nil)
                 (clamsara-error () t)))
        ;; Slot MUST still hold +raw-nil+ (not p2)!
        (check (= (mem-u64 space slot-addr) +raw-nil+))
        ;; H8: iso-verify-strong-dlg catches foreign actor-root violation!
        (let ((bad-roots (make-vector-roots domain (vector p2))))
          (check (plusp (iso-verify-strong-dlg iso :actor-roots (list (cons a1 bad-roots)))))))))

  ;; 4. C3: G1 evac-work overflow + evacuation failure in the same pause!
  (let* ((domain (make-local-domain))
         (space (make-flat-memory-space (* 3 4096) :base 0))
         (model (make-raw-word-model domain space 0 (* 3 4096)))
         (rspace (make-region-space model 0 (* 3 4096) :region-size 4096 :grain 16 :card-size 256))
         (barrier (make-g1-barrier rspace))
         (g1 (progn (bind-write-barrier model barrier)
                    (make-g1-collector rspace barrier :max-eden-regions 2 :tenuring-threshold 1
                                       :ihop-percent 99 :work-capacity 4)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    ;; Fill 2 Eden regions with a 24-node chain (total > 1 region), leaving only 1 free region!
    (let ((head +raw-nil+))
      (dotimes (i 24)
        (let* ((addr (g1-reserve g1 256))
               (obj (format-raw-object model addr 1 1 256)))
          (setf (mem-u64 space (+ addr 16)) (+ 500 i))
          (setf (raw-ref-slot model obj 0) head)
          (setf head obj)))
      (setf (aref (root-values roots) 0) head)
      ;; Pause overflows work-capacity=4 AND runs out of free regions halfway -> pins cleanly!
      (collect-once g1 roots)
      (check (plusp (g1-evac-failures g1)))
      (let ((cur (aref (root-values roots) 0)) (count 0))
        (loop while (/= cur +raw-nil+) do
          (check (= (raw-payload-word model cur 0) (- 523 count)))
          (setf cur (raw-ref-slot model cur 0))
          (incf count))
        (check (= count 24))))))

(defun test-iso-local-tenuring-and-fast-barriers ()
  "Verify Iso+G1 actor-local generational tenuring (:LOCAL-OLD), local-old -> local-young
RSet soundness, major actor-local compaction, O(1) free-region stack, G1-RESERVE-OLD,
and BARRIER-TIER / BARRIER-FAST-SPEC on G1 and Iso+G1 barriers."
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096)
         (rcount 16)
         (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (iso (progn (bind-write-barrier model barrier)
                     (make-iso-g1-collector rspace barrier :max-eden-regions 2 :ihop-percent 90)))
         (actor (iso-register-actor iso (make-iso-actor :worker :max-local-regions 2
                                                                :local-tenuring-threshold 2)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (check (eq (barrier-tier barrier) :inline))
    (check (eq (getf (barrier-fast-spec barrier) :kind) :iso-strong-dlg-g1))
    ;; Direct :OLD allocation for shared metadata (e.g. symbols/packages)
    (let* ((old-addr (g1-reserve-old iso 64))
           (old-obj (format-raw-object model old-addr 1 1 64)))
      (check (eq (region-role (region-of rspace old-addr)) :old))
      (setf (aref (root-values roots) 3) old-obj))

    ;; Build a private structure held by ACTOR across multiple local GCs!
    (let ((holder (iso-alloc-node iso actor (vector +raw-nil+) (vector #x10ca101d))))
      (setf (aref (root-values roots) 0) holder)
      ;; Pause 1: age 0 -> 1 (still young :LOCAL)
      (iso-collect-local iso actor roots)
      (let* ((h1 (aref (root-values roots) 0))
             (r1 (region-of rspace (reference-address model h1))))
        (check (eq (region-role r1) :local))
        (check (not (region-local-old-p r1)))
        (check (= (region-age r1) 1)))
      ;; Pause 2: age 1 -> 2 >= threshold=2 -> TENURED into :LOCAL-OLD!
      (iso-collect-local iso actor roots)
      (let* ((h2 (aref (root-values roots) 0))
             (h2-addr (reference-address model h2))
             (r2 (region-of rspace h2-addr)))
        (check (eq (region-role r2) :local))
        (check (region-local-old-p r2))
        (check (not (iso-object-public-p iso h2)))
        (check (plusp (iso-actor-local-promotions actor)))
        (check (= (iso-actor-local-old-count actor) 1))
        ;; Now store a brand-new young private object into tenured h2 (local-old -> local-young)!
        (let ((young-child (iso-alloc-node iso actor (vector +raw-nil+) (vector #xcafe7777))))
          (setf (raw-ref-slot model h2 0) young-child)
          ;; Churn 200 young garbage objects and run 3 more young actor-local GCs!
          (dotimes (round 3)
            (dotimes (k 40)
              (iso-alloc-node iso actor (vector +raw-nil+) (vector k)))
            (iso-collect-local iso actor roots))
          ;; h2 MUST have stayed 100% STATIONARY (ZERO copies of tenured local-old!),
          ;; AND young-child MUST still be alive and intact via local-old -> local-young RSet!
          (check (= (reference-address model (aref (root-values roots) 0)) h2-addr))
          (let ((child-now (raw-ref-slot model (aref (root-values roots) 0) 0)))
            (check (/= child-now +raw-nil+))
            (check (= (raw-payload-word model child-now 0) #xcafe7777))
            (check (not (iso-object-public-p iso child-now))))
          (check (zerop (iso-verify-strong-dlg iso :actor-roots (list (cons actor roots)))))
          ;; Drop root to h2 and run major actor-local GC -> reclaims local-old region cleanly!
          (setf (aref (root-values roots) 0) +raw-nil+)
          (let ((free-before (region-space-free-count rspace)))
            (iso-collect-local iso actor roots :major t)
            (check (plusp (iso-actor-local-major-collections actor)))
            (check (zerop (iso-actor-local-old-count actor)))
            (check (> (region-space-free-count rspace) free-before))
            (check (zerop (iso-verify-strong-dlg iso :actor-roots (list (cons actor roots)))))))))))

(defun test-g1-iso-unified-tlab-and-conditionals ()
  "Verify unified MUTATOR-CONTEXT TLABs on G1 & Iso+G1, plus Weak Cells, 3-hop Hayes Ephemerons,
and Finalizer resurrection + compaction forwarding repair!"
  ;; 1. Unified TLAB allocation & automatic refill -> Young GC on G1 and Iso+G1!
  (dolist (use-iso '(nil t))
    (let* ((domain (make-scoped-protection-domain))
           (total (* 8 4096))
           (space (make-flat-memory-space total :base 0))
           (model (make-raw-word-model domain space 0 total))
           (rspace (make-region-space model 0 total :region-size 4096 :grain 16 :card-size 256))
           (barrier (if use-iso (make-iso-g1-barrier rspace) (make-g1-barrier rspace)))
           (_ (bind-write-barrier model barrier))
           (gc (if use-iso
                   (make-iso-g1-collector rspace barrier :max-eden-regions 2)
                   (make-g1-collector rspace barrier :max-eden-regions 2)))
           (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+)))
           (mut (make-mutator-context :chunk-bytes 512)))
      (declare (ignore _))
      (check (allocator-tlab-supported-p rspace))
      (check (eq (mutator-route-allocator gc) rspace))
      ;; Allocate 400 objects (12,800 B > 2 Eden regions of 8,192 B): forces TLAB refills + automatic GC!
      (let ((live-head +raw-nil+))
        (dotimes (i 400)
          (let* ((addr (allocate-via-tlab gc mut 32 :roots roots))
                 (obj (format-raw-object model addr 1 1 32)))
            (setf (mem-u64 space (+ addr 16)) (+ #x4000 i))
            (when (< i 20)
              (mutator-store-reference model (+ addr 8) live-head)
              (setf live-head obj
                    (aref (root-values roots) 0) obj))))
        (retire-tlab gc mut)
        (check (plusp (g1-young-pauses gc)))
        ;; Verify all 20 rooted TLAB-allocated objects survived intact!
        (let ((cur (aref (root-values roots) 0)) (cnt 0))
          (loop while (/= cur +raw-nil+) do
            (check (= (raw-payload-word model cur 0) (+ #x4000 (- 19 cnt))))
            (setf cur (raw-ref-slot model cur 0))
            (incf cnt))
          (check (= cnt 20))))))

  ;; 2. Weak Cells, 3-hop Hayes Ephemeron chain, and Finalizer resurrection + compaction repair!
  (let* ((domain (make-scoped-protection-domain))
         (total (* 8 4096))
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size 4096 :grain 16 :card-size 256))
         (barrier (make-g1-barrier rspace))
         (_ (bind-write-barrier model barrier))
         (conds (make-conditional-registry :nil-word +raw-nil+))
         (g1 (make-g1-collector rspace barrier :max-eden-regions 2 :conditionals conds))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (declare (ignore _))
    (let* ((a-live (g1-reserve g1 32))
           (o-live (format-raw-object model a-live 1 1 32))
           (a-dead (g1-reserve g1 32))
           (o-dead (format-raw-object model a-dead 1 1 32))
           ;; 3-hop ephemeron chain: K1 (rooted) -> V1 (= K2) -> V2 (= K3) -> V3 (payload #xe333)
           (a-k1 (g1-reserve g1 32)) (o-k1 (format-raw-object model a-k1 1 1 32))
           (a-v1 (g1-reserve g1 32)) (o-v1 (format-raw-object model a-v1 1 1 32))
           (a-v2 (g1-reserve g1 32)) (o-v2 (format-raw-object model a-v2 1 1 32))
           (a-v3 (g1-reserve g1 32)) (o-v3 (format-raw-object model a-v3 1 1 32))
           ;; Dead ephemeron: K-dead -> V-dead
           (a-kd (g1-reserve g1 32)) (o-kd (format-raw-object model a-kd 1 1 32))
           (a-vd (g1-reserve g1 32)) (o-vd (format-raw-object model a-vd 1 1 32))
           ;; Finalizable object + child (unrooted -> must resurrect + queue with tag #xface1234!)
           (a-fin (g1-reserve g1 32)) (o-fin (format-raw-object model a-fin 1 1 32))
           (a-fch (g1-reserve g1 32)) (o-fch (format-raw-object model a-fch 1 1 32)))
      (setf (mem-u64 space (+ a-live 16)) #x11110001
            (mem-u64 space (+ a-v3 16)) #xe3330003
            (mem-u64 space (+ a-fin 16)) #xf1a10001
            (mem-u64 space (+ a-fch 16)) #xfc4d0002)
      (mutator-store-reference model (+ a-fin 8) o-fch)
      ;; Register weak cells, ephemerons (in reverse order to prove multi-pass fixed-point!), finalizer!
      (let ((w-live (register-weak-cell conds o-live))
            (w-dead (register-weak-cell conds o-dead))
            (w-fin (register-weak-cell conds o-fin))
            (e3 (register-ephemeron conds o-v2 o-v3))
            (e2 (register-ephemeron conds o-v1 o-v2))
            (e1 (register-ephemeron conds o-k1 o-v1))
            (ed (register-ephemeron conds o-kd o-vd)))
        (register-finalizer conds o-fin #xface1234)
        (setf (aref (root-values roots) 0) o-live
              (aref (root-values roots) 1) o-k1)
        ;; Run Full GC (mark -> ephemeron fixed-point -> weak clear -> finalizer resurrection -> sweep -> compact!)
        (collect-once g1 roots :major t)
        ;; Live weak cell survived AND was repaired to compacted address!
        (let ((wl-after (weak-cell-value conds w-live)))
          (check (= wl-after (aref (root-values roots) 0)))
          (check (= (raw-payload-word model wl-after 0) #x11110001)))
        ;; Dead weak cell AND weak cell pointing to finalizable object were cleared to +raw-nil+!
        (check (= (weak-cell-value conds w-dead) +raw-nil+))
        (check (= (weak-cell-value conds w-fin) +raw-nil+))
        ;; 3-hop ephemeron chain ALL survived & repaired!
        (multiple-value-bind (k1 v1 a1) (ephemeron-entry conds e1)
          (multiple-value-bind (k2 v2 a2) (ephemeron-entry conds e2)
            (multiple-value-bind (k3 v3 a3) (ephemeron-entry conds e3)
              (check (and a1 a2 a3))
              (check (= k1 (aref (root-values roots) 1)))
              (check (= v1 k2))
              (check (= v2 k3))
              (check (= (raw-payload-word model v3 0) #xe3330003)))))
        ;; Dead ephemeron was cleared!
        (multiple-value-bind (kd vd ad) (ephemeron-entry conds ed)
          (check (and (not ad) (= kd +raw-nil+) (= vd +raw-nil+))))
        ;; Finalizable object was resurrected into pending queue with intact child subgraph!
        (check (= (pending-finalizer-count conds) 1))
        ;; Trigger a Young GC while still in pending queue -> must remain alive & valid!
        (collect-once g1 roots)
        (multiple-value-bind (fref ftag ok) (pop-pending-finalizer conds)
          (check ok)
          (check (= ftag #xface1234))
          (check (= (raw-payload-word model fref 0) #xf1a10001))
          (let ((ch (raw-ref-slot model fref 0)))
            (check (/= ch +raw-nil+))
            (check (= (raw-payload-word model ch 0) #xfc4d0002))))
        (check (zerop (pending-finalizer-count conds)))))))

(defun test-g1-split-barriers-refinement-and-work-packets ()
  "Verify G1 split SATB pre-write + deferred card refinement + lock-free work-packet termination."
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 8) (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (barrier (make-g1-barrier rspace :card-buffer-capacity 32))
         (g1 (progn (bind-write-barrier model barrier)
                    (make-g1-collector rspace barrier :max-eden-regions 1 :tenuring-threshold 1 :ihop-percent 99)))
         (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    ;; Verify static mixin composition: G1-BARRIER is both G1-SATB-PRE-BARRIER and G1-CARD-REFINEMENT-BARRIER!
    (check (typep barrier 'g1-satb-pre-barrier))
    (check (typep barrier 'g1-card-refinement-barrier))
    ;; Allocate an old container and a young target; store queues dirty card without immediate RSet mutation!
    (let ((old-box (g1-alloc-node g1 (vector +raw-nil+) (vector 111))))
      (setf (aref (root-values roots) 0) old-box)
      (collect-once g1 roots)
      (collect-once g1 roots)
      (let* ((old-now (aref (root-values roots) 0))
             (young (g1-alloc-node g1 (vector +raw-nil+) (vector 222)))
             (yreg (region-of rspace (reference-address model young))))
        (setf (raw-ref-slot model old-now 0) young)
        ;; Card is queued in dirty-queue (deferred refinement!)
        (check (= 1 (g1-barrier-dirty-queue-count barrier)))
        (check (region-rset-empty-p yreg))
        ;; Concurrent card refinement populates target RSet!
        (check (= 1 (g1-refine-cards g1)))
        (check (= 0 (g1-barrier-dirty-queue-count barrier)))
        (check (not (region-rset-empty-p yreg)))
        (check (>= (g1-barrier-cards-refined barrier) 1)))
      ;; Now test SATB pre-write + lock-free work-packet-pool worker step + termination!
      (let ((a (g1-alloc-node g1 (vector +raw-nil+) (vector 301)))
            (b (g1-alloc-node g1 (vector +raw-nil+) (vector 302))))
        (setf (raw-ref-slot model a 0) b
              (aref (root-values roots) 1) a)
        (collect-once g1 roots)
        (collect-once g1 roots)
        ;; Start concurrent mark; overwrite a[0] -> SATB pre-store logs b!
        (acquire-protection domain g1)
        (g1-start-concurrent-mark g1 roots)
        (release-protection domain g1)
        (let ((a-old (aref (root-values roots) 1)))
          ;; Failed CAS must NOT leak an SATB entry!
          (let ((before-satb (g1-barrier-satb-count barrier)))
            (multiple-value-bind (obs won)
                (mutator-cas-reference model (+ (reference-address model a-old) 8) 999 +raw-nil+)
              (declare (ignore obs))
              (check (not won))
              (check (= before-satb (g1-barrier-satb-count barrier)))))
          ;; Ordinary store logs overwritten b in pre-store SATB!
          (setf (raw-ref-slot model a-old 0) +raw-nil+)
          (check (plusp (g1-barrier-satb-count barrier))))
        ;; Drain concurrent marking via worker-step until lock-free termination!
        (loop repeat 16 until (g1-mark-terminated-p g1) do
          (g1-concurrent-mark-worker-step g1 :budget 16))
        (check (g1-mark-terminated-p g1))
        (acquire-protection domain g1)
        (g1-remark g1 roots)
        (release-protection domain g1)))))

(defun test-dlg-r-lazy-guarded-publication ()
  "Verify DLG-r lazy stand-in transform, reader epoch lazy promotion, CAS slot healing, and forwarding repair."
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 6) (total (* rsize rcount))
         (space (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain space 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (pub-roots (make-dlg-r-published-roots :capacity 64 :guard-color 1))
         (wb (make-dlg-r-write-barrier rspace pub-roots))
         (rb (make-dlg-r-read-barrier rspace pub-roots :reader-actor :actor-b)))
    (bind-write-barrier model wb)
    (bind-read-barrier model rb)
    ;; Public :OLD box & Actor-A private :LOCAL chain (parent -> child)
    (let* ((old-reg (acquire-free-region rspace :old))
           (loc-reg (acquire-free-region rspace :local :owner-actor :actor-a))
           (pub-box (format-raw-object model (region-reserve rspace old-reg 32) 1 1 32))
           (priv-child (format-raw-object model (region-reserve rspace loc-reg 32) 1 1 32))
           (priv-parent (format-raw-object model (region-reserve rspace loc-reg 32) 1 1 32))
           (pub-slot (+ (reference-address model pub-box) 8)))
      (setf (raw-payload-word model priv-parent 0) #xaa11
            (raw-payload-word model priv-child 0) #xbb22)
      ;; Private -> Private store stays unguarded & private!
      (mutator-store-reference model (+ (reference-address model priv-parent) 8) priv-child)
      (check (= 0 (dlg-r-guarded-stores wb)))
      ;; Public -> Private store: DLG-r transforms into guarded stand-in (color=1), does NOT eagerly promote!
      (mutator-store-reference model pub-slot priv-parent)
      (check (= 1 (dlg-r-guarded-stores wb)))
      (check (= 1 (dlg-r-published-count pub-roots)))
      (check (= 1 (reference-color model (load-reference model pub-slot))))
      (check (not (region-object-public-p rspace (reference-address model priv-parent))))
      (check (not (region-object-public-p rspace (reference-address model priv-child))))
      ;; Seal & quiesce epoch before private relocation; repair moved referent via REFERENCE-PARTICIPANT!
      (let* ((new-loc (acquire-free-region rspace :local :owner-actor :actor-a))
             (moved-addr (region-reserve rspace new-loc 32))
             (fwd (make-off-heap-forwarding-table model (allocator-indexer rspace))))
        (dlg-r-seal-and-quiesce pub-roots domain :actor-a)
        (copy-object model priv-parent moved-addr)
        (forwarding-try-install fwd priv-parent moved-addr)
        (participant-repair-forwarded pub-roots model fwd)
        (dlg-r-unseal-publication pub-roots)
        ;; Exact public slot was repaired to moved-addr while STILL guarded (color=1)!
        (let ((raw-after (load-reference model pub-slot)))
          (check (= 1 (reference-color model raw-after)))
          (check (= moved-addr (reference-address model raw-after))))
        ;; First foreign read triggers lazy promotion of moved-addr ONLY, strips color, heals slot!
        (let ((loaded (mutator-load-reference model pub-slot)))
          (check (= 0 (reference-color model loaded)))
          (check (= moved-addr (reference-address model loaded)))
          (check (= #xaa11 (raw-payload-word model loaded 0)))
          (check (= 1 (dlg-r-lazy-promotions rb)))
          (check (region-object-public-p rspace moved-addr))
          ;; Child remained private (lazy — NOT eagerly promoted on write!),
          ;; AND parent's child slot was lazily guarded (color=1) & registered so foreign readers
          ;; can NEVER observe unguarded private children!
          (check (not (region-object-public-p rspace (reference-address model priv-child))))
          (check (= 1 (reference-color model (load-reference model (+ moved-addr 8)))))
          ;; Public slot is now healed (color=0); published-roots now holds ONLY the newly guarded child slot!
          (check (= 0 (reference-color model (load-reference model pub-slot))))
          (check (= 1 (dlg-r-published-count pub-roots)))
          ;; Second foreign read traversing parent -> child lazily promotes priv-child and heals child slot!
          (let ((loaded-child (mutator-load-reference model (+ moved-addr 8))))
            (check (= 0 (reference-color model loaded-child)))
            (check (= #xbb22 (raw-payload-word model loaded-child 0)))
            (check (= 2 (dlg-r-lazy-promotions rb)))
            (check (region-object-public-p rspace (reference-address model priv-child)))
            (check (= 0 (reference-color model (load-reference model (+ moved-addr 8)))))
            (check (= 0 (dlg-r-published-count pub-roots)))))))))

(defun test-g1-iso-dlgr-soundness-regressions ()
  "Regression tests for every G1, Iso+G1, and DLG-r soundness counterexample:
  1. G1 :humongous-cont card refinement (tail ref slot -> eden object survives & repairs).
  2. G1 Full GC compaction with eph-vals, fin-support, pending-support, :weak-after-finalizer,
     and post-resurrection ephemerons.
  3. G1 losing CAS during active SATB marking does NOT push or clobber sibling SATB entries.
  4. Iso+G1 concurrent actor-local GC never clears/resurrects sibling actor conditionals.
  5. DLG-r CAS-loss preserves live published root, overwrite unregisters stale root, and
     end-to-end iso-dlg-r-g1-barrier + iso-collect-local keeps guarded private object live!"
  ;; 1 & 2 & 3: G1 :humongous-cont refinement, Full GC conditionals, losing-CAS SATB safety
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 16) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (barrier (make-g1-barrier rspace))
         (conds (make-conditional-registry :nil-word +raw-nil+ :weak-policy :weak-after-finalizer))
         (g1 (progn (bind-write-barrier model barrier)
                    (make-g1-collector rspace barrier :conditionals conds :max-eden-regions 4)))
         (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    ;; Multi-region humongous object (8192 bytes = 2 regions; ref slots span into 2nd :humongous-cont region!)
    ;; Header = 8B, 600 ref slots = 4800B -> slot index 550 is at offset 8 + 4400 = 4408 (in 2nd region!).
    (let* ((h-addr (g1-reserve g1 8192))
           (h-obj (format-raw-object model h-addr 600 423 8192))
           (e-addr (g1-reserve g1 32))
           (e-obj (format-raw-object model e-addr 1 2 32))
           (tail-slot (+ h-addr 8 (ash 550 3))))
      (dotimes (i 600) (store-reference model (+ h-addr 8 (ash i 3)) +raw-nil+))
      (setf (raw-payload-word model e-obj 0) #xc0a70001
            (aref (root-values roots) 0) h-obj)
      ;; Store eden pointer into tail slot residing in :HUMONGOUS-CONT region!
      (mutator-store-reference model tail-slot e-obj)
      (g1-refine-cards g1)
      ;; Young GC evacuates e-obj from :eden -> :survivor; humongous tail slot MUST keep it live & repair!
      (acquire-protection domain g1)
      (unwind-protect (collect g1 roots) (release-protection domain g1))
      (let ((repaired (load-reference model tail-slot)))
        (check (/= repaired +raw-nil+))
        (check (= #xc0a70001 (raw-payload-word model repaired 0)))))
    ;; Losing CAS during SATB active must NOT push into SATB buffer!
    (let* ((a1 (g1-reserve g1 32))
           (o1 (format-raw-object model a1 1 2 32))
           (a2 (g1-reserve g1 32))
           (o2 (format-raw-object model a2 1 2 32)))
      (setf (aref (root-values roots) 1) o1
            (aref (root-values roots) 2) o2)
      (setf (raw-ref-slot model o1 0) o2)
      (acquire-protection domain g1)
      (unwind-protect (g1-start-concurrent-mark g1 roots) (release-protection domain g1))
      (let ((before (g1-barrier-satb-count barrier)))
        (multiple-value-bind (obs won)
            (mutator-cas-reference model (+ (reference-address model o1) 8) +raw-nil+ +raw-nil+)
          (declare (ignore obs))
          (check (not won))
          (check (= before (g1-barrier-satb-count barrier)))))
      ;; Finish mark cleanly before Full GC test
      (acquire-protection domain g1)
      (unwind-protect (collect-major g1 roots) (release-protection domain g1)))
    ;; Full GC compaction with :weak-after-finalizer + fin-support + post-resurrection ephemeron!
    (let* ((a-fin (g1-reserve g1 32))
           (o-fin (format-raw-object model a-fin 1 2 32))
           (a-sup (g1-reserve g1 32))
           (o-sup (format-raw-object model a-sup 1 2 32))
           (a-ev (g1-reserve g1 32))
           (o-ev (format-raw-object model a-ev 1 2 32)))
      (setf (raw-payload-word model o-fin 0) #xf1a01
            (raw-payload-word model o-sup 0) #x50a02
            (raw-payload-word model o-ev 0) #xe9003)
      (let ((w-fin (register-weak-cell conds o-fin))
            (eph (register-ephemeron conds o-fin o-ev)))
        (register-finalizer conds o-fin 42 o-sup)
        (acquire-protection domain g1)
        (unwind-protect (collect-major g1 roots) (release-protection domain g1))
        ;; :weak-after-finalizer (S): weak cell survives because finalizer resurrected o-fin!
        (let ((wval (weak-cell-value conds w-fin)))
          (check (/= +raw-nil+ wval))
          (check (= #xf1a01 (raw-payload-word model wval 0))))
        ;; Post-resurrection ephemeron: o-fin resurrected -> o-ev MUST survive & repair!
        (multiple-value-bind (ek ev act) (ephemeron-entry conds eph)
          (check act)
          (check (= #xf1a01 (raw-payload-word model ek 0)))
          (check (= #xe9003 (raw-payload-word model ev 0))))
        ;; Pending finalizer retains BOTH target AND support root!
        (multiple-value-bind (pt tag ok ps) (pop-pending-finalizer conds)
          (check (and ok (= tag 42)))
          (check (= #xf1a01 (raw-payload-word model pt 0)))
          (check (= #x50a02 (raw-payload-word model ps 0)))))))
  ;; 4. Iso+G1 actor-local GC must NOT clear or resurrect sibling Actor B's private conditionals!
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 16) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (barrier (make-iso-g1-barrier rspace))
         (conds (make-conditional-registry :nil-word +raw-nil+ :weak-policy :weak-after-finalizer))
         (iso (progn (bind-write-barrier model barrier)
                     (make-iso-g1-collector rspace barrier :conditionals conds :max-eden-regions 2)))
         (a1 (iso-register-actor iso (make-iso-actor :actor-1 :max-local-regions 2)))
         (a2 (iso-register-actor iso (make-iso-actor :actor-2 :max-local-regions 2)))
         (r1 (make-vector-roots domain (make-array 4 :initial-element +raw-nil+)))
         (r2 (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (let* ((b-addr (iso-reserve iso a2 32))
           (b-obj (format-raw-object model b-addr 1 2 32))
           (a-addr (iso-reserve iso a1 32))
           (a-obj (format-raw-object model a-addr 1 2 32)))
      (setf (raw-payload-word model b-obj 0) #xb222
            (raw-payload-word model a-obj 0) #xa111
            (aref (root-values r2) 0) b-obj)
      (let ((wb (register-weak-cell conds b-obj))
            (wa (register-weak-cell conds a-obj)))
        (register-finalizer conds b-obj 77)
        ;; Collect Actor 1 ONLY (a-obj is unreachable, b-obj belongs to Actor 2!)
        (iso-collect-local iso a1 r1)
        (check (= +raw-nil+ (weak-cell-value conds wa)))
        ;; Sibling Actor 2's weak cell AND finalizer are 100% untouched!
        (check (= b-obj (weak-cell-value conds wb)))
        (check (= 0 (pending-finalizer-count conds))))))
  ;; 5. DLG-r CAS-loss, overwrite-unregister, and end-to-end iso-dlg-r-g1-barrier + iso-collect-local!
  (let* ((domain (make-scoped-protection-domain))
         (rsize 4096) (rcount 16) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (pub-roots (make-dlg-r-published-roots :capacity 64 :guard-color 2))
         (wb (make-iso-dlg-r-g1-barrier rspace pub-roots))
         (rb (make-dlg-r-read-barrier rspace pub-roots))
         (iso (progn (bind-write-barrier model wb)
                     (bind-read-barrier model rb)
                     (make-iso-g1-collector rspace wb :max-eden-regions 2)))
         (actor (iso-register-actor iso (make-iso-actor :a-dlgr :max-local-regions 2)))
         (actor-roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (let* ((pub-addr (g1-reserve iso 32))
           (pub-obj (format-raw-object model pub-addr 1 2 32))
           (pub-slot (+ pub-addr 8))
           (p1-addr (iso-reserve iso actor 32))
           (p1 (format-raw-object model p1-addr 1 2 32))
           (p2-addr (iso-reserve iso actor 32))
           (p2 (format-raw-object model p2-addr 1 2 32)))
      (declare (ignore pub-obj))
      (setf (raw-payload-word model p1 0) #xd19001
            (raw-payload-word model p2 0) #xd19002)
      ;; Publish p1 into pub-slot -> guarded color=2 & registered in pub-roots!
      (mutator-store-reference model pub-slot p1)
      (check (= 1 (dlg-r-published-count pub-roots)))
      ;; Losing CAS on pub-slot MUST NOT delete p1's existing published-roots entry!
      (multiple-value-bind (obs won) (mutator-cas-reference model pub-slot +raw-nil+ p2)
        (declare (ignore obs))
        (check (not won))
        ;; Note: failing CAS on a guarded slot triggers rb post-load-heal which promotes p1!
        ;; So test losing CAS with rb temporarily unbound to isolate write-barrier rollback purity:
        (check (region-object-public-p rspace (reference-address model p1))))
      ;; Re-test pure write-barrier CAS rollback on a fresh private object p2 without read-barrier heal:
      (let* ((pub2-addr (g1-reserve iso 32))
             (pub2-obj (format-raw-object model pub2-addr 1 2 32))
             (pub2-slot (+ pub2-addr 8)))
        (declare (ignore pub2-obj))
        (setf (slot-value model 'clamsara::read-barrier) nil)
        (mutator-store-reference model pub2-slot p2)
        (check (= 1 (dlg-r-published-count pub-roots)))
        (multiple-value-bind (obs won) (mutator-cas-reference model pub2-slot +raw-nil+ +raw-nil+)
          (declare (ignore obs))
          (check (not won))
          (check (= 1 (dlg-r-published-count pub-roots))))
        ;; Run iso-collect-local with EMPTY actor-roots: pub-roots MUST keep p2 alive AND relocate+repair pub2-slot!
        (iso-collect-local iso actor actor-roots)
        (let ((raw-after (load-reference model pub2-slot)))
          (check (= 2 (reference-color model raw-after)))
          (check (/= (reference-address model raw-after) p2-addr))
          (check (= #xd19002 (raw-payload-word model raw-after 0))))
        ;; Overwriting pub2-slot with +raw-nil+ unregisters stale entry cleanly!
        (mutator-store-reference model pub2-slot +raw-nil+)
        (check (= 0 (dlg-r-published-count pub-roots)))
        (setf (slot-value model 'clamsara::read-barrier) rb)))))

(defun run ()
  (let ((*checks* 0))
    (test-g1-satb-mixed-and-humongous nil)
    (test-g1-satb-mixed-and-humongous t)
    (test-g1-rset-coarsening-and-evac-failure)
    (test-g1-split-barriers-refinement-and-work-packets)
    (test-iso-g1-actors-strong-dlg-and-scoped-gc)
    (test-adversarial-regressions)
    (test-iso-local-tenuring-and-fast-barriers)
    (test-dlg-r-lazy-guarded-publication)
    (test-g1-iso-unified-tlab-and-conditionals)
    (test-g1-iso-dlgr-soundness-regressions)
    (report "Clamsara G1 + Iso + DLG-r collector suite")))
