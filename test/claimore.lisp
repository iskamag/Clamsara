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
      (check (logbitp (logand 201 63) (aref out 3))))))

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
      (multiple-value-bind (pblocks pobjs) (claimore-collect-nursery clm n1 roots1 :mode :mgc)
        (declare (ignore pblocks))
        (check (= pobjs 2)) ; dead-top & dead-leaf peeled inside block!
        (check (= (collector-live-count clm) 2))
        (check (zerop (claimore-verify-invariants clm :check-exact-rc t))))
      ;; Re-seal and verify Fine certificate skip on second MGC when block is clean!
      (claimore-collect-nursery clm n1 roots1 :mode :mgc) ; seals b1
      (let ((skips-before (claimore-fine-skips clm)))
        (claimore-collect-nursery clm n1 roots1 :mode :mgc)
        (check (> (claimore-fine-skips clm) skips-before)))
      ;; Mutating an object in b1 MUST immediately invalidate its Fine certificate!
      (setf (raw-ref-slot model live-leaf 0) +raw-nil+)
      (check (not (block-fine-valid-p b1))))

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

(defun run ()
  (let ((*checks* 0))
    (test-bitmatrix-diagonal-peeling)
    (test-claimore-end-to-end nil)
    (test-claimore-end-to-end t)
    (report "Clamsara Claimore v2 (exact bitmatrices, 64-bit RC, Fine, MGC+OVC)")))
