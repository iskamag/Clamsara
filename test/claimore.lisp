(defpackage #:clamsara.claimore-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.claimore #:clamsara.raw-word-model
        #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.claimore-tests)

(defun collect-once (collector roots &key major)
  (let ((domain (collector-domain collector)))
    (acquire-protection domain collector)
    (unwind-protect
         (if major (collect-major collector roots) (collect collector roots))
      (release-protection domain collector))))

(defun claimore-alloc-node (family nursery ref-words &optional (payload-words #()))
  (let* ((model (collector-model family))
         (space (claimore-space-of family))
         (nrefs (length ref-words))
         (npayload (length payload-words))
         (grain (claimore-space-grain space))
         (raw-span (max 16 (ash (+ 1 nrefs npayload) 3)))
         (span (* (ceiling raw-span grain) grain)))
    (multiple-value-bind (addr ok) (claimore-reserve family nursery span)
      (unless ok (return-from claimore-alloc-node nil))
      (let ((ref (format-raw-object model addr nrefs npayload span)))
        (dotimes (i nrefs)
          (mutator-store-reference model (+ addr 8 (ash i 3)) (elt ref-words i)))
        (let ((pbase (+ addr 8 (ash nrefs 3))))
          (dotimes (i npayload)
            (setf (mem-u64 (raw-model-space model) (+ pbase (ash i 3))) (elt payload-words i))))
        ref))))

(defun test-bitmatrix-diagonal-peeling ()
  "Verify exact 256x256 bitmatrix diagonal-as-storage masking & descending fixed-point peel (peel.h)."
  (let ((bm (make-bitmatrix-256))
        (init (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
        (roots (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
        (out (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
        (scratch (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)))
    ;; Nodes 0..3: live chain from root 0 -> 1 -> 2 -> 3
    (bm-set-edge bm 0 1) (bm-set-edge bm 1 2) (bm-set-edge bm 2 3)
    ;; Nodes 10..12: dead chain 10 -> 11 -> 12 with diagonal-as-storage bits = 1 (self-loop must NOT save!)
    (bm-set-edge bm 10 11) (bm-set-edge bm 11 12)
    (bm-set-diagonal-bit bm 10 1) (bm-set-diagonal-bit bm 11 1) (bm-set-diagonal-bit bm 12 1)
    ;; Nodes 200, 201: dead 2-cycle across high word 3 (greatest fixed point keeps 2-cycle until OVC/Full)
    (bm-set-edge bm 200 201) (bm-set-edge bm 201 200)
    (bm-set-diagonal-bit bm 200 1) (bm-set-diagonal-bit bm 201 1)
    ;; Mark all 9 nodes occupied in INIT; only node 0 is a root!
    (dolist (n '(0 1 2 3 10 11 12 200 201))
      (setf (aref init (ash n -6)) (logior (aref init (ash n -6)) (ash 1 (logand n 63)))))
    (setf (aref roots 0) 1)
    (multiple-value-bind (res passes) (bm-peel-live-set bm init roots out scratch)
      (declare (ignore res))
      (check (<= 1 passes 10))
      ;; Live chain 0..3 survives!
      (dolist (n '(0 1 2 3))
        (check (logbitp (logand n 63) (aref out (ash n -6)))))
      ;; Dead chain 10..12 peeled completely to 0 despite diagonal bits = 1!
      (dolist (n '(10 11 12))
        (check (not (logbitp (logand n 63) (aref out (ash n -6)))))
        (check (= 1 (bm-diagonal-bit bm n)))) ; diagonal metadata preserved intact!
      ;; Dead 2-cycle 200 <-> 201 retained by descending peel (exact GFP semantics)
      (check (logbitp (logand 200 63) (aref out 3)))
      (check (logbitp (logand 201 63) (aref out 3))))
    ;; Now verify ascending frontier closure (bm-reach-live-set): reclaims BOTH dead chain AND 2-cycle!
    (multiple-value-bind (res passes) (bm-reach-live-set bm init roots out scratch)
      (declare (ignore res))
      (check (<= 1 passes 6))
      (dolist (n '(0 1 2 3))
        (check (logbitp (logand n 63) (aref out (ash n -6)))))
      (dolist (n '(10 11 12 200 201))
        (check (not (logbitp (logand n 63) (aref out (ash n -6)))))))))

(defun test-claimore-end-to-end (high-half-p)
  "Test Claimore v2 on flat & high-half 64-bit VAs: nurseries, Fine certificates, cross-MB 64-bit RC,
MGC intra-block & MB peeling, OVC cycle-breaking compaction, large multi-block objects, and Full GC."
  (let* ((domain (make-scoped-protection-domain))
         (base (if high-half-p #xffff800000000000 0))
         (bsize 4096)
         (bcount 16) ; 4 metablocks of 4 blocks each!
         (total (* bsize bcount))
         (mem (if high-half-p
                  (let ((s (make-simulated-memory-space :page-size 4096)))
                    (reserve-va-range s base total)
                    (commit-pages s base total)
                    s)
                  (make-flat-memory-space total :base 0)))
         (model (make-raw-word-model domain mem base (+ base total)))
         (space (make-claimore-space model base (+ base total)
                                     :block-size bsize :grain 16 :blocks-per-mb 4))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 4)))
         (n2 (claimore-register-nursery clm (make-claimore-nursery :t2 :max-nursery-blocks 4)))
         (roots1 (make-vector-roots domain (make-array 8 :initial-element +raw-nil+)))
         (roots2 (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    (declare (ignore _))
    ;; 1. Allocate live chain + dead DAG in Nursery 1 -> MGC peels dead objects cleanly!
    (let* ((live-leaf (claimore-alloc-node clm n1 (vector +raw-nil+) (vector #x1111)))
           (live-root (claimore-alloc-node clm n1 (vector live-leaf) (vector #x2222)))
           (dead-leaf (claimore-alloc-node clm n1 (vector +raw-nil+) (vector #xdead1)))
           (dead-top (claimore-alloc-node clm n1 (vector dead-leaf) (vector #xdead2)))
           (b1 (claimore-block-of space (reference-address model live-root))))
      (declare (ignore dead-top))
      (setf (aref (root-values roots1) 0) live-root)
      (check (not (block-fine-valid-p b1)))
      ;; Zero-scan MGC: peels dead-top & dead-leaf with ZERO object scans!
      (let ((scans-before (raw-model-scans model)))
        (multiple-value-bind (pblocks pobjs) (claimore-collect-nursery clm n1 roots1 :mode :mgc)
          (declare (ignore pblocks))
          (check (= pobjs 2))
          (check (= (raw-model-scans model) scans-before)) ; 0 object scans during MGC!
          (check (= (collector-live-count clm) 2))
          (check (zerop (claimore-verify-invariants clm :check-exact-rc t))))))

    ;; 2. Scoped stop isolation: stopping :t1 blocks :t1 while :t2 allocates freely!
    (acquire-scoped-protection domain :stop-t1 '(:entities #(:t1)))
    (unwind-protect
         (progn
           (check (handler-case (progn (claimore-reserve clm n1 32) nil)
                    (protection-contract-error () t)))
           (let ((o2 (claimore-alloc-node clm n2 (vector +raw-nil+) (vector #x7272))))
             (check (not (null o2)))
             (setf (aref (root-values roots2) 0) o2)))
      (release-scoped-protection domain :stop-t1))

    ;; 3. Cross-metablock 64-bit external RC: force blocks into MB 0 and MB 1 (blocks-per-mb = 4)!
    ;;    Allocate 4 mature blocks to advance into MB 1 (blocks 4..7).
    (let ((mb0-obj (aref (root-values roots1) 0))
          (mb1-obj nil))
      (dotimes (i 5)
        (let* ((a (claimore-reserve clm nil 2048))
               (o (format-raw-object model a 1 1 2048)))
          (setf (mem-u64 mem (+ a 16)) (+ 900 i))
          (when (= (block-mb-index (claimore-block-of space a)) 1)
            (setf mb1-obj o (aref (root-values roots1) 1) o))))
      (check (not (null mb1-obj)))
      (let ((mb0-b (claimore-block-of space (reference-address model mb0-obj)))
            (mb1-b (claimore-block-of space (reference-address model mb1-obj))))
        (check (/= (block-mb-index mb0-b) (block-mb-index mb1-b)))
        (check (zerop (block-external-rc mb1-b)))
        ;; Cross-MB store increments mb1-b external-rc to 1!
        (setf (raw-ref-slot model (raw-ref-slot model mb0-obj 0) 0) mb1-obj)
        (check (= (block-external-rc mb1-b) 1))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))
        ;; Overwriting to NIL decrements mb1-b external-rc back to 0!
        (setf (raw-ref-slot model (raw-ref-slot model mb0-obj 0) 0) +raw-nil+)
        (check (zerop (block-external-rc mb1-b)))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

    ;; 4. Tier-2 OVC breaks dead 2-cycles inside Nursery 1 & compacts live objects!
    (let* ((c1 (claimore-alloc-node clm n1 (vector +raw-nil+) (vector #xc1)))
           (c2 (claimore-alloc-node clm n1 (vector c1) (vector #xc2))))
      (setf (raw-ref-slot model c1 0) c2)
      ;; MGC alone retains dead 2-cycle (GFP), then OVC breaks & reclaims it cleanly!
      (claimore-collect-nursery clm n1 roots1 :mode :ovc)
      (check (plusp (nursery-ovc-collections n1)))
      (let ((r0 (aref (root-values roots1) 0)))
        (check (= (raw-payload-word model r0 0) #x2222))
        (check (= (raw-payload-word model (raw-ref-slot model r0 0) 0) #x1111)))
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t))))

    ;; 5. Multi-block large object (2.5 blocks = 10240 B -> 3 contiguous blocks) + Full GC!
    (let* ((l-addr (claimore-reserve clm n1 10240))
           (l-obj (format-raw-object model l-addr 1 1 10240))
           (l-blk (claimore-block-of space l-addr)))
      (setf (mem-u64 mem (+ l-addr 16)) #x1a49e001)
      (setf (aref (root-values roots1) 2) l-obj)
      (check (eq (block-role l-blk) :large-start))
      (let ((all-roots (make-vector-roots domain
                         (vector (aref (root-values roots1) 0)
                                 (aref (root-values roots1) 1)
                                 (aref (root-values roots1) 2)
                                 (aref (root-values roots2) 0)))))
        (collect-once clm all-roots)
        (check (= (raw-payload-word model (aref (root-values all-roots) 2) 0) #x1a49e001))
        ;; Drop large object + all other roots -> Full GC reclaims 100% of heap!
        (fill (root-values all-roots) +raw-nil+)
        (collect-once clm all-roots :major t)
        (check (zerop (collector-live-count clm)))
        (check (= (claimore-space-free-count space) bcount))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))))

(defun test-claimore-adversarial-regressions ()
  ;; 1. H1.4: 200-node dead chain inside 1 block peels cleanly to 0 in a single MGC pause!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 8192) (bcount 8) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 4))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 4)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (declare (ignore _))
    (let ((prev +raw-nil+))
      (dotimes (i 200)
        (let ((node (claimore-alloc-node clm n1 (vector prev) (vector i))))
          (setf prev node)))
      ;; Keep 1 live root on line 0-adjacent (separate line) so block isn't MB-peeled; force intra-block peel!
      (let ((anchor (claimore-alloc-node clm n1 (vector +raw-nil+) (vector #xbeef))))
        (setf (aref (root-values roots) 0) anchor))
      (claimore-collect-nursery clm n1 roots :mode :mgc)
      ;; All 200 dead chain nodes peeled in 1 MGC pause; only anchor (1 object) survives!
      (check (= (collector-live-count clm) 1))
      (check (= (raw-payload-word model (aref (root-values roots) 0) 0) #xbeef))
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

  ;; 2. C1.2: Multi-MB nursery OVC with pre-existing dirty non-CSet nursery block (no RC double-count!)
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bcount 12) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         ;; 2 blocks per MB -> 6 metablocks!
         (space (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 2))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 8)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (declare (ignore _))
    ;; Allocate blocks spanning MB 0, MB 1, MB 2 all owned by n1!
    (let ((b0-obj nil) (b1-obj nil) (b2-obj nil))
      (dotimes (i 10)
        (let* ((a (claimore-reserve clm n1 2048 :allow-grow t))
               (o (format-raw-object model a 1 1 2048))
               (mb (block-mb-index (claimore-block-of space a))))
          (setf (mem-u64 mem (+ a 16)) (+ #x100 i))
          (cond ((and (= mb 0) (null b0-obj)) (setf b0-obj o))
                ((and (= mb 1) (null b1-obj)) (setf b1-obj o))
                ((and (= mb 2) (null b2-obj)) (setf b2-obj o)))))
      (check (and b0-obj b1-obj b2-obj))
      ;; B0 (MB 0, in CSet) -> B1 (MB 1, external-rc=1 -> excluded from CSet & dirty!) -> B2 (MB 2, external-rc=1)
      (setf (raw-ref-slot model b0-obj 0) b1-obj
            (raw-ref-slot model b1-obj 0) b2-obj
            (aref (root-values roots) 0) b0-obj)
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))
      ;; Run nursery OVC: B0 moves, B1 stays non-CSet dirty; B2's external-rc MUST stay exact 1 (never 2)!
      (claimore-collect-nursery clm n1 roots :mode :ovc)
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))
      (let* ((r0 (aref (root-values roots) 0))
             (r1 (raw-ref-slot model r0 0))
             (r2 (raw-ref-slot model r1 0)))
        (check (= (block-external-rc (claimore-block-of space (reference-address model r2))) 1)))))

  ;; 3. C1.1: OVC under 0 free blocks (evacuation failure!) pins live parent & scans its children safely!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bcount 2) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 2))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 2)))
         (roots (make-vector-roots domain (make-array 2 :initial-element +raw-nil+))))
    (declare (ignore _))
    ;; Fill BOTH blocks of the 2-block heap so 0 free blocks remain during OVC!
    (let* ((a1 (claimore-reserve clm n1 2048 :allow-grow t))
           (child (format-raw-object model a1 1 1 2048))
           (a2 (claimore-reserve clm n1 2048 :allow-grow t))
           (dead (format-raw-object model a2 1 1 2048))
           (a3 (claimore-reserve clm n1 2048 :allow-grow t))
           (parent (format-raw-object model a3 1 1 2048)))
      (declare (ignore dead))
      (setf (mem-u64 mem (+ a1 16)) #x7777
            (mem-u64 mem (+ a3 16)) #x8888
            (raw-ref-slot model parent 0) child
            (aref (root-values roots) 0) parent)
      (check (zerop (claimore-space-free-count space)))
      ;; OVC runs with 0 free blocks: parent & child fail evac and stay pinned in place; dead is swept!
      (claimore-collect-nursery clm n1 roots :mode :ovc)
      (check (= (collector-live-count clm) 2))
      (let* ((p (aref (root-values roots) 0))
             (c (raw-ref-slot model p 0)))
        (check (= (raw-payload-word model p 0) #x8888))
        (check (= (raw-payload-word model c 0) #x7777)))
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

  ;; 4. H1.6: :large-start intra-MB edge cleared -> global MGC COLLECT refreshes & reclaims target block!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bcount 8) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 8))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (roots (make-vector-roots domain (make-array 2 :initial-element +raw-nil+))))
    (declare (ignore _))
    (let* ((la (claimore-reserve clm nil 4096))
           (lobj (format-raw-object model la 1 1 4096))
           (ma (claimore-reserve clm nil 64))
           (mobj (format-raw-object model ma 1 1 64)))
      (setf (aref (root-values roots) 0) lobj
            (raw-ref-slot model lobj 0) mobj)
      (collect-once clm roots)
      (check (= (collector-live-count clm) 2))
      ;; Clear large object's intra-MB ref to mobj -> global MGC must refresh :large-start and peel mobj's block!
      (setf (raw-ref-slot model lobj 0) +raw-nil+)
      (collect-once clm roots)
      (check (= (collector-live-count clm) 1))
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t))))))

(defun test-claimore-generational-mature-and-barriers ()
  "Verify real Claimore v2 generational promotion (Nursery -> Mature), 3-level hierarchy
(Blocks -> Metablocks -> Superblocks + 64-bit SB external-rc), Fine certification & write-barrier
demotion, Mature MGC superblock peeling, Mature OVC compaction, and Claimore read barrier healing."
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096)
         (bcount 16) ; 4 blocks/MB * 2 MBs/SB = 2 Superblocks (8 blocks each)!
         (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16
                                     :blocks-per-mb 4 :mbs-per-sb 2))
         (barrier (make-claimore-barrier space))
         (rbarrier (make-claimore-read-barrier space mem))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier :tenuring-threshold 2))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 4)))
         (roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    (declare (ignore _))
    (check (eq (barrier-tier barrier) :inline))
    (check (eq (barrier-tier rbarrier) :inline))
    (check (eq (barrier-allocator rbarrier) space))

    ;; 1. Generational Nursery -> Mature promotion after tenuring-threshold=2 OVC survivals!
    (let ((o1 (claimore-alloc-node clm n1 (vector +raw-nil+) (vector #xaa01))))
      (setf (aref (root-values roots) 0) o1)
      (check (eq (block-role (claimore-block-of space (reference-address model o1))) :nursery))
      ;; Survival #1: stays in nursery with age = 1
      (claimore-collect-nursery clm n1 roots :mode :ovc)
      (let* ((p1 (aref (root-values roots) 0))
             (b1 (claimore-block-of space (reference-address model p1))))
        (check (eq (block-role b1) :nursery))
        (check (= (block-age b1) 1)))
      ;; Survival #2: age hits tenuring-threshold=2 -> PROMOTED TO :MATURE!
      (claimore-collect-nursery clm n1 roots :mode :ovc)
      (let* ((p2 (aref (root-values roots) 0))
             (b2 (claimore-block-of space (reference-address model p2))))
        (check (eq (block-role b2) :mature))
        (check (= (raw-payload-word model p2 0) #xaa01))
        (check (plusp (claimore-promoted-objects clm)))))
    (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))

    ;; 2. Fine certification on surviving :MATURE blocks + immediate write-barrier Fine demotion!
    (acquire-protection domain clm)
    (unwind-protect
         (claimore-collect-mature clm roots)
      (release-protection domain clm))
    (let* ((mobj (aref (root-values roots) 0))
           (mblk (claimore-block-of space (reference-address model mobj))))
      (check (block-fine-valid-p mblk))
      (let ((skips-before (claimore-fine-skips clm)))
        (acquire-protection domain clm)
        (unwind-protect (claimore-collect-mature clm roots) (release-protection domain clm))
        (check (> (claimore-fine-skips clm) skips-before)))
      ;; Write barrier store into Fine block IMMEDIATELY demotes Fine -> Mature!
      (let ((dem-before (claimore-fine-demotions clm)))
        (mutator-store-reference model (+ (reference-address model mobj) 8) mobj)
        (check (not (block-fine-valid-p mblk)))
        (check (= (claimore-fine-demotions clm) (1+ dem-before)))))

    ;; 3. 3-level Superblock external-rc + Level-3 Superblock MGC metablock peeling!
    ;;    Fill mature blocks across SB 0 (MB 0, MB 1) and SB 1 (MB 2, MB 3)!
    (let ((sb0-obj (aref (root-values roots) 0))
          (sb1-obj nil))
      (dotimes (i 12)
        (let* ((a (claimore-reserve clm nil 4096))
               (o (when a (format-raw-object model a 1 1 4096))))
          (when o
            (setf (mem-u64 mem (+ a 16)) (+ #x5b00 i))
            (when (= (block-sb-index (claimore-block-of space a)) 1)
              (setf sb1-obj o)))))
      (check (not (null sb1-obj)))
      (let ((sb1 (svref (claimore-space-superblocks space) 1)))
        ;; Cross-SB store SB0 -> SB1 increments SB1's 64-bit external-rc!
        (mutator-store-reference model (+ (reference-address model sb0-obj) 8) sb1-obj)
        (check (= (sb-external-rc sb1) 1))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))
        ;; Overwrite SB0 -> NIL drops SB1 external-rc to 0 -> Level-3 Superblock peel reclaims SB1 MBs!
        (mutator-store-reference model (+ (reference-address model sb0-obj) 8) +raw-nil+)
        (check (zerop (sb-external-rc sb1)))
        (acquire-protection domain clm)
        (unwind-protect
             (multiple-value-bind (pmbs pblks) (claimore-collect-mature clm roots :compact t)
               (declare (ignore pblks))
               (check (plusp pmbs))
               (check (plusp (claimore-mbs-peeled clm))))
          (release-protection domain clm))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

    ;; 4. Claimore Read Barrier forwarding healing + cross-MB RC consistency!
    (let* ((holder (aref (root-values roots) 0))
           (src-a (claimore-reserve clm nil 64))
           (src-o (format-raw-object model src-a 1 1 64))
           (dst-a (claimore-reserve clm nil 64))
           (dst-o (format-raw-object model dst-a 1 1 64))
           (slot (+ (reference-address model holder) 8)))
      (setf (mem-u64 mem (+ dst-a 16)) #x9ea1cafe)
      (mutator-store-reference model slot src-o)
      (try-install-forwarding model src-o dst-a)
      (let ((healed (barrier-read rbarrier model slot)))
        (check (= healed dst-o))
        (check (= (mem-u64 mem slot) dst-o))
        (check (= (raw-payload-word model healed 0) #x9ea1cafe))
        (check (plusp (claimore-read-barrier-heals rbarrier)))))))

(defun test-claimore-v2-recycling-geometry-and-vm ()
  "Verify Claimore v2 real-workload fixes:
  1. Immix-style line-hole bump recycling (zero OVC fallback when isolated nursery lines peel).
  2. Multi-line spanning objects survive line-hole recycling without tail corruption.
  3. Pooled nursery bitmatrices (NIL on mature/free/large blocks, bounded <=2% matrix geometry).
  4. sb-points-to sticky-edge refresh when an inter-MB edge inside a superblock is overwritten.
  5. Escaped nursery block automatic O(1) promotion in :AUTO nursery MGC.
  6. Real VM-capability zero-copy mature block relocation via REMAP-PAGES + SHOOTDOWN-TLB."
  ;; 1 & 2: Line-hole recycling + spanning multi-line object survival with ZERO OVC fallbacks!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bcount 8) (total (* bsize bcount)) ; 256 lines * 16 B/line
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 8))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 1)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (declare (ignore _))
    ;; Allocate a 128-byte spanning object (spans 8 lines!) kept alive in roots[0],
    ;; then fill the rest of the single nursery block with unreachable garbage!
    (let* ((span-addr (claimore-reserve clm n1 128))
           (span-obj (format-raw-object model span-addr 1 14 128)))
      (setf (mem-u64 mem (+ span-addr 16)) #x1122334455667788
            (mem-u64 mem (+ span-addr 120)) #xfeedfacecafebeef
            (aref (root-values roots) 0) span-obj)
      (loop
        (multiple-value-bind (a ok) (claimore-reserve clm n1 32)
          (unless ok (return))
          (format-raw-object model a 1 2 32)))
      ;; Run :AUTO nursery collect -> MGC must peel dead lines and recycle holes WITHOUT OVC!
      (let ((ovc-before (claimore-ovc-pauses clm)))
        (claimore-collect-nursery clm n1 roots :mode :auto)
        (check (= (claimore-ovc-pauses clm) ovc-before))
        (check (plusp (claimore-lines-recycled clm))))
      ;; Re-fill the recycled holes in the SAME block -> must succeed AND NEVER clobber span-obj's tail!
      (let ((recycled-allocs 0))
        (dotimes (k 80)
          (multiple-value-bind (a ok) (claimore-reserve clm n1 32)
            (when ok
              (incf recycled-allocs)
              (format-raw-object model a 1 2 32)
              (setf (mem-u64 mem (+ a 16)) #xdeadbeefdeadbeef))))
        (check (>= recycled-allocs 80))
        ;; Verify spanning object head AND tail words are 100% intact!
        (check (= (mem-u64 mem (+ span-addr 16)) #x1122334455667788))
        (check (= (mem-u64 mem (+ span-addr 120)) #xfeedfacecafebeef))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t))))))

  ;; 3 & 4: Pooled matrix geometry + sb-points-to sticky-edge refresh!
  (let* ((domain (make-scoped-protection-domain))
         (bsize 4096) (bcount 16) (total (* bsize bcount)) ; 4 blocks/MB * 2 MBs/SB = 2 SBs
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16
                                     :blocks-per-mb 4 :mbs-per-sb 2 :nursery-matrix-pool 4))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (n1 (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 4)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (declare (ignore _))
    ;; Matrix budget stays bounded by pool (4 nursery + 4 MB + 2 SB = 10 matrices * 8192 = 81920 B),
    ;; NOT 16 per-block matrices + MB + SB!
    (check (= (claimore-space-matrix-bytes space) (* (+ 4 4 2) 8192)))
    ;; Allocate a mature object in MB 0 (block 0) and a mature object in MB 1 (block 4), same SB 0!
    (let* ((a0 (claimore-reserve clm nil 4096))
           (o0 (format-raw-object model a0 1 1 4096))
           (mb1-obj nil))
      (setf (aref (root-values roots) 0) o0)
      (check (null (block-points-to (claimore-block-of space a0))))
      (dotimes (i 5)
        (let* ((a (claimore-reserve clm nil 4096))
               (o (format-raw-object model a 1 1 4096)))
          (when (= (block-mb-index (claimore-block-of space a)) 1)
            (setf mb1-obj o))))
      (check (not (null mb1-obj)))
      ;; Create MB0 -> MB1 edge inside SB0, verify sb-points-to bit (0,1) is set!
      (mutator-store-reference model (+ (reference-address model o0) 8) mb1-obj)
      (let ((sb0 (svref (claimore-space-superblocks space) 0)))
        (check (bm-edge-p (sb-points-to sb0) 0 1))
        ;; Delete MB0 -> MB1 edge!
        (mutator-store-reference model (+ (reference-address model o0) 8) +raw-nil+)
        ;; Mature MGC MUST refresh MB0's sb-points-to row and peel MB1!
        (acquire-protection domain clm)
        (unwind-protect
             (multiple-value-bind (pmbs pblks) (claimore-collect-mature clm roots)
               (declare (ignore pblks))
               (check (plusp pmbs))
               (check (not (bm-edge-p (sb-points-to sb0) 0 1))))
          (release-protection domain clm))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

    ;; 5: Escaped nursery block automatic O(1) promotion in :AUTO nursery MGC!
    (let* ((m-holder (aref (root-values roots) 0))
           (n-obj (claimore-alloc-node clm n1 (vector +raw-nil+) (vector #x9988)))
           (n-blk (claimore-block-of space (reference-address model n-obj))))
      (check (eq (block-role n-blk) :nursery))
      (check (= (nursery-owned-count n1) 1))
      ;; Store nursery object into mature holder -> marks n-blk escaped!
      (mutator-store-reference model (+ (reference-address model m-holder) 8) n-obj)
      (check (block-escaped-p n-blk))
      ;; :AUTO nursery collect MUST O(1)-promote escaped n-blk to :MATURE and release its matrix!
      (claimore-collect-nursery clm n1 roots :mode :auto)
      (check (eq (block-role n-blk) :mature))
      (check (null (block-points-to n-blk)))
      (check (zerop (nursery-owned-count n1)))
      (check (plusp (claimore-promoted-objects clm)))
      (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

  ;; 6: Real VM-capability zero-copy mature block relocation (REMAP-PAGES + SHOOTDOWN-TLB)!
  (let* ((domain (make-scoped-protection-domain))
         (high-base #x0001000000000000)
         (bsize 4096) (bcount 8) (total (* bsize bcount))
         (mem (make-simulated-memory-space :page-size 4096))
         (_ (progn (reserve-va-range mem high-base total)
                   (commit-pages mem high-base total :protection :rw)))
         (model (make-raw-word-model domain mem high-base (+ high-base total)))
         (space (make-claimore-space model high-base (+ high-base total) :block-size bsize :grain 16 :blocks-per-mb 8))
         (barrier (make-claimore-barrier space))
         (_2 (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier)))
    (declare (ignore _ _2))
    (let* ((a (claimore-reserve clm nil 64))
           (src-blk (claimore-block-of space a))
           (dst-blk (svref (claimore-space-blocks space) 5))
           (tlb-before (tlb-epoch mem)))
      (format-raw-object model a 1 4 64)
      (setf (mem-u64 mem (+ a 16)) #x1337c0debeefcafe
            (mem-u64 mem (+ a 24)) #x42424242abcdef01)
      (check (eq (block-role src-blk) :mature))
      (check (eq (block-role dst-blk) :free))
      (acquire-protection domain clm)
      (unwind-protect
           (claimore-remap-mature-block clm src-blk dst-blk)
        (release-protection domain clm))
      (let* ((new-addr (+ (block-base dst-blk) (- a (block-base src-blk))))
             (new-obj (reference-at model new-addr)))
        (check (eq (block-role src-blk) :free))
        (check (eq (block-role dst-blk) :mature))
        (check (> (tlb-epoch mem) tlb-before))
        (check (claimore-block-start-p space new-addr))
        (check (= (mem-u64 mem (+ new-addr 16)) #x1337c0debeefcafe))
        (check (= (mem-u64 mem (+ new-addr 24)) #x42424242abcdef01))
        (check (= (raw-payload-word model new-obj 0) #x1337c0debeefcafe))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))))

(defun run ()
  (let ((*checks* 0))
    (test-bitmatrix-diagonal-peeling)
    (test-claimore-end-to-end nil)
    (test-claimore-end-to-end t)
    (test-claimore-adversarial-regressions)
    (test-claimore-generational-mature-and-barriers)
    (test-claimore-v2-recycling-geometry-and-vm)
    (report "Clamsara Claimore v2 (3-level hierarchy, Mature/Fine, Barriers, MGC+OVC, Recycling, VM)")))
