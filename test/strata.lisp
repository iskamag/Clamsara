(defpackage #:clamsara.strata-tests
  (:use #:cl #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.memory-protocol #:clamsara.memory-sim #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.strata-tests)

(defun collect-set-cells (s)
  (let ((acc nil))
    (stratum-map-set-cells s (lambda (i) (push i acc)))
    (sort acc #'<)))

(defun test-indexers ()
  ;; 1. Shift indexer (power-of-two)
  (let ((idx (make-shift-indexer #x10000 #x30000 4096)))
    (check (= 32 (indexer-granule-count idx)))
    (check (= 4096 (indexer-granule-size idx)))
    (check (indexer-contains-p idx #x10000))
    (check (not (indexer-contains-p idx #x30000)))
    (multiple-value-bind (g ok) (indexer-address->index idx #x12345)
      (check ok)
      (check (= 2 g)))
    (check (= #x12000 (indexer-index->address idx 2)))
    (check (same-granule-p idx #x12000 #x12fff))
    (check (not (same-granule-p idx #x12fff #x13000))))
  ;; 2. Stride indexer (non-power-of-two 24B cells!)
  (let ((idx (make-stride-indexer 1000 (+ 1000 (* 24 100)) 24)))
    (check (= 100 (indexer-granule-count idx)))
    (check (= 24 (indexer-granule-size idx)))
    (multiple-value-bind (g ok) (indexer-address->index idx (+ 1000 (* 24 37) 8))
      (check ok)
      (check (= 37 g)))
    (check (= (+ 1000 (* 24 37)) (indexer-index->address idx 37))))
  ;; 3. Segmented discontiguous VA indexer (heterogeneous granule sizes: ZGC / Mezzano!)
  (let ((idx (make-segmented-indexer '((#x100000 #x120000 4096)    ; 32 granules of 4KB
                                       (#x800000 #x880000 32768))))) ; 16 granules of 32KB
    (check (= 48 (indexer-granule-count idx)))
    (check (null (indexer-granule-size idx))) ; heterogeneous!
    (check (not (indexer-contains-p idx #x500000)))
    (multiple-value-bind (g ok) (indexer-address->index idx #x102008)
      (check ok)
      (check (= 2 g)))
    (multiple-value-bind (g ok) (indexer-address->index idx #x810010)
      (check ok)
      (check (= 34 g)))
    (check (= #x810000 (indexer-index->address idx 34)))
    (check (same-granule-p idx #x810000 #x817fff))
    (check (not (same-granule-p idx #x817fff #x818000)))
    (rejects (make-segmented-indexer '((#x1000 #x3000 4096) (#x2000 #x4000 4096))))))

(defun test-same-consumer-across-index-views ()
  "Gate: identical consumer code visits exact same set cells across dense, radix, count, and active!"
  (let* ((dense (make-host-bit-stratum 300))
         (radix (make-radix-summary-stratum (make-host-bit-stratum 300)))
         (count (make-count-summary-stratum (make-host-bit-stratum 300)))
         (active (make-bounded-active-stratum (make-host-bit-stratum 300) :capacity 32))
         (all (list dense radix count active))
         (targets '(0 1 63 64 127 128 255 299)))
    (dolist (s all)
      (dolist (i targets) (setf (stratum-ref s i) 1))
      ;; Clear a few cells — cleared cells must NEVER be reported set!
      (setf (stratum-ref s 63) 0
            (stratum-ref s 255) 0)
      (seal-stratum s)
      (begin-stratum-use s)
      (check (equal (collect-set-cells s) '(0 1 64 127 128 299)))
      (check (plusp (stratum-charge s)))
      (retire-stratum s)
      (stratum-clear s)
      (check (equal (collect-set-cells s) nil)))
    ;; Summary views must charge strictly MORE than bare dense backing
    (check (> (stratum-charge radix) (stratum-charge dense)))
    (check (> (stratum-charge count) (stratum-charge dense)))
    (check (> (stratum-charge active) (stratum-charge dense)))
    ;; Range count check on count-summary-stratum
    (setf (stratum-ref count 10) 1
          (stratum-ref count 20) 1
          (stratum-ref count 250) 1)
    (check (= 3 (count-summary-total count)))
    (check (= 2 (count-summary-subtree-count count 0 100)))
    (check (= 1 (count-summary-subtree-count count 200 300)))))

(defun test-concurrency-and-phase-laws ()
  ;; Shared active index MUST be rejected at construction
  (let ((shared (make-host-bit-stratum 128 :shared-p t)))
    (rejects (make-bounded-active-stratum shared))
    ;; Shared iteration rejected while :OPEN
    (setf (stratum-ref shared 5) 1)
    (rejects (collect-set-cells shared))
    ;; Shared clear rejected while :OPEN
    (rejects (stratum-clear shared))
    ;; Atomic OR returns previous bit
    (check (= 1 (stratum-atomic-or shared 5 1)))
    (check (= 0 (stratum-atomic-or shared 9 1)))
    ;; Atomic CAS on shared bit
    (multiple-value-bind (obs won) (stratum-cas shared 9 1 0)
      (check (and won (= obs 1))))
    (multiple-value-bind (obs won) (stratum-cas shared 9 1 0)
      (check (and (not won) (= obs 0))))
    ;; Seal -> writes rejected, iteration succeeds
    (seal-stratum shared)
    (rejects (setf (stratum-ref shared 10) 1))
    (check (equal (collect-set-cells shared) '(5)))
    ;; Retire -> clear succeeds and reopens
    (retire-stratum shared)
    (stratum-clear shared)
    (check (eq :open (stratum-phase shared)))
    ;; Fail -> unreadable
    (fail-stratum shared)
    (rejects (stratum-ref shared 0))))

(defun test-saturating-rc ()
  "LXR 2-bit saturating RC: {0, 1, 2, 3=STUCK}, 3 +/- k = 3, 0 - 1 = 0."
  (let ((rc (make-host-saturating-rc-stratum 100)))
    (check (= 32 (stratum-charge rc))) ; ceil(100/32) = 4 words * 8 bytes = 32 bytes!
    (check (= 0 (stratum-atomic-add rc 17 1)))
    (check (= 1 (stratum-ref rc 17)))
    (check (= 1 (stratum-atomic-add rc 17 1)))
    (check (= 2 (stratum-ref rc 17)))
    (check (= 2 (stratum-atomic-add rc 17 1)))
    (check (= +rc-stuck+ (stratum-ref rc 17)))
    ;; Stuck is absorbing for BOTH +1 and -1!
    (check (= +rc-stuck+ (stratum-atomic-add rc 17 1)))
    (check (= +rc-stuck+ (stratum-atomic-add rc 17 -1)))
    (check (= +rc-stuck+ (stratum-ref rc 17)))
    ;; Non-stuck decrements down to 0 and floors at 0
    (stratum-atomic-add rc 40 2)
    (check (= 2 (stratum-atomic-add rc 40 -1)))
    (check (= 1 (stratum-atomic-add rc 40 -1)))
    (check (= 0 (stratum-atomic-add rc 40 -1)))
    (check (= 0 (stratum-ref rc 40)))
    ;; Exact CAS can still reset a stuck cell during cycle backup trace
    (multiple-value-bind (old won) (stratum-cas rc 17 +rc-stuck+ 0)
      (check (and won (= old +rc-stuck+))))
    (check (= 0 (stratum-ref rc 17)))))

(defun test-va-sparse-and-pte ()
  ;; Raw VA bit/byte/word + demand-paged sparse word + Tier-0 PTE dirty over simulated VM!
  (let* ((vm (make-simulated-memory-space :page-size 4096))
         (heap-base #x100000)
         (heap-bytes (* 8 4096))
         (bit-base #x200000)
         (sparse-base #x400000))
    (reserve-va-range vm heap-base heap-bytes)
    (commit-pages vm heap-base heap-bytes :protection :rw)
    (reserve-va-range vm bit-base 4096)
    (commit-pages vm bit-base 4096 :protection :rw)
    ;; VA bit stratum with atomic OR
    (let ((vb (make-va-bit-stratum vm bit-base 512 :table-bytes 4096 :shared-p t)))
      (check (= 4096 (stratum-charge vb)))
      (check (= 0 (stratum-atomic-or vb 130 1)))
      (check (= 1 (stratum-atomic-or vb 130 1)))
      (seal-stratum vb)
      (check (equal (collect-set-cells vb) '(130)))
      (retire-stratum vb)
      (stratum-clear vb))
    ;; Demand-paged sparse VA word stratum (0 committed pages until first write!)
    (let ((sp (make-va-sparse-word-stratum vm sparse-base 4096)))
      (check (= 0 (va-sparse-word-committed-pages sp)))
      (check (= 0 (stratum-ref sp 2000))) ; reading uncommitted returns 0 without committing!
      (check (= 0 (va-sparse-word-committed-pages sp)))
      (multiple-value-bind (obs won) (stratum-cas sp 2000 0 #xdeadbeef)
        (check (and won (= obs 0))))
      (check (= 1 (va-sparse-word-committed-pages sp)))
      (check (= #xdeadbeef (stratum-ref sp 2000)))
      (check (>= (stratum-charge sp) 4096))
      (seal-stratum sp)
      (check (equal (collect-set-cells sp) '(2000)))
      (retire-stratum sp)
      (stratum-clear sp)
      (check (= 0 (va-sparse-word-committed-pages sp))))
    ;; Tier-0 hardware PTE dirty stratum (0 extra bytes!)
    (let* ((pte (make-pte-dirty-stratum vm heap-base (+ heap-base heap-bytes)))
           (sp-pte (make-spatial-stratum (make-shift-indexer heap-base (+ heap-base heap-bytes) 4096)
                                         pte)))
      (check (= 0 (stratum-charge pte)))
      (check (not (stratum-exact-p pte)))
      (seal-stratum pte)
      (stratum-clear pte)
      (setf (mem-u64 vm (+ heap-base (* 3 4096) 16)) 42)
      (check (= 1 (spatial-ref sp-pte (+ heap-base (* 3 4096)))))
      (check (= 0 (spatial-ref sp-pte (+ heap-base (* 2 4096)))))
      (seal-stratum pte)
      (check (equal (collect-set-cells pte) '(3))))))

(defun test-bitmatrix-slicing-peeling-and-rset ()
  ;; 2D bitmatrix slicing + combine! + general peeling + diagonal-as-storage
  (let* ((m (make-bitmatrix-stratum 16 16))
         (init (make-host-bit-stratum 16))
         (roots (make-host-bit-stratum 16))
         (out (make-host-bit-stratum 16))
         (scratch (make-host-bit-stratum 16))
         (view (make-stratum-slice-view m)))
    ;; Graph: 0 -> 1 -> 2, cycle 5 <-> 6 (unrooted), diagonal bit set on 5
    (setf (stratum-edge-ref m 0 1) 1
          (stratum-edge-ref m 1 2) 1
          (stratum-edge-ref m 5 6) 1
          (stratum-edge-ref m 6 5) 1)
    (bitmatrix-set-diagonal-bit m 5 1)
    (check (= 1 (bitmatrix-diagonal-bit m 5)))
    (setf (stratum-ref roots 0) 1
          (stratum-ref init 0) 1
          (stratum-ref init 1) 1
          (stratum-ref init 2) 1
          (stratum-ref init 5) 1
          (stratum-ref init 6) 1)
    ;; Slicing row 0 and combining via generic STRATUM-COMBINE!
    (let ((row0 (stratum-slice m 0 view))
          (tmp (make-host-bit-stratum 16)))
      (stratum-combine! tmp row0 :ior)
      (check (equal (collect-set-cells tmp) '(1))))
    ;; General fixed-point descending peel
    (bitmatrix-peel-live-set! m init roots out scratch :slice-view view)
    ;; 0,1,2 live; 5<->6 cycle actually retains itself in descending peel from init={0,1,2,5,6}!
    ;; Now peel from init={0} (ascending closure / zero initial): only {0,1,2} live, 5&6 dead!
    (stratum-clear init)
    (bitmatrix-peel-live-set! m init roots out scratch :slice-view view)
    (check (equal (collect-set-cells out) '(0 1 2)))
    ;; Diagonal preservation
    (bitmatrix-clear-edges-preserving-diagonal m)
    (check (= 1 (bitmatrix-diagonal-bit m 5)))
    (check (= 0 (stratum-edge-ref m 0 1))))
  ;; Projection (:IOR and :SUM) + double-buffered pair + versioned Fine seals
  (let ((fine (make-host-bit-stratum 64))
        (coarse-ior (make-host-bit-stratum 8))
        (coarse-sum (make-host-byte-stratum 8)))
    (dolist (i '(0 3 7 16)) (setf (stratum-ref fine i) 1))
    (stratum-project! fine coarse-ior 8 :ior)
    (stratum-project! fine coarse-sum 8 :sum)
    (check (equal (collect-set-cells coarse-ior) '(0 2)))
    (check (= 3 (stratum-ref coarse-sum 0)))
    (check (= 1 (stratum-ref coarse-sum 2))))
  (let ((pair (make-double-buffered-stratum-pair (make-host-bit-stratum 32 :shared-p t)
                                                 (make-host-bit-stratum 32 :shared-p t))))
    (setf (stratum-ref pair 4) 1)
    (flip-stratum pair)
    ;; Old front is now sealed in back; new front is clean & open!
    (check (= 0 (stratum-ref pair 4)))
    (check (equal (collect-set-cells (pair-back pair)) '(4)))
    (retire-stratum (pair-back pair))
    (flip-stratum pair)
    (check (eq :open (stratum-phase (pair-front pair)))))
  (let ((fine (make-versioned-seal-stratum 8)))
    (check (not (stratum-fine-p fine 2)))
    (stratum-seal-version! fine 2)
    (check (stratum-fine-p fine 2))
    (stratum-mark-dirty fine 2)
    (check (not (stratum-fine-p fine 2))))
  ;; Two-tier RSet overflow -> coarsening
  (let ((rset (make-two-tier-rset-stratum 8 16 :sparse-capacity 4)))
    (check (not (stratum-exact-p rset)))
    (rset-add-card rset 1)
    (rset-add-card rset 2)
    (rset-add-card rset 1) ; dedup
    (check (= 2 (rset-sparse-count rset)))
    (check (not (rset-coarse-p rset)))
    (rset-add-card rset 3)
    (rset-add-card rset 4)
    (rset-add-card rset 20) ; 5th distinct card -> overflows to coarse region bitmap (regions 0 and 1)!
    (check (rset-coarse-p rset))
    (check (rset-contains-card-p rset 0))  ; region 0 coarsened!
    (check (rset-contains-card-p rset 31)) ; region 1 coarsened!
    (check (not (rset-contains-card-p rset 32))))) ; region 2 still clean!

(defun run ()
  (let ((*checks* 0))
    (test-indexers)
    (test-same-consumer-across-index-views)
    (test-concurrency-and-phase-laws)
    (test-saturating-rc)
    (test-va-sparse-and-pte)
    (test-bitmatrix-slicing-peeling-and-rset)
    (report "Clamsara SICL-shaped Strata & Indexers")))
