;;; Non-degenerate closed-unit entry capsules for all 7 modern Clamsara v21
;;; composable collectors (G1, Iso+G1, Iso+DLG-r, Real Claimore v21,
;;; Claimore+DLG-r, C4, LXR). Uses pure downward closures, zero visitor
;;; singletons, and closed heap-chain verifiers that execute inside poisoned
;;; selectors at 0 dynamic dispatch and 0 host bytes.
(defpackage #:clamsara.closed-collectors-entry
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.strata-protocol
        #:clamsara.strata #:clamsara.concurrency #:clamsara.regions
        #:clamsara.publication #:clamsara.g1 #:clamsara.iso
        #:clamsara.claimore #:clamsara.c4 #:clamsara.lxr
        #:clamsara.raw-word-model #:clamsara.memory-sim)
  (:export
   #:collector-bench-state
   #:state-plan #:state-roots #:state-aux #:state-extra
   #:verify-raw-chain
   #:mutator-barrier-burst
   ;; G1
   #:make-g1-case #:prepare-g1-case #:run-g1-young #:run-g1-mark-cycle #:verify-g1-case
   ;; Iso+G1 (Strong DLG)
   #:make-iso-g1-case #:prepare-iso-g1-case #:run-iso-g1-local #:verify-iso-g1-case
   ;; Iso+DLG-r (Lazy Guarded Publication + Read Barrier)
   #:make-iso-dlgr-case #:prepare-iso-dlgr-case #:run-iso-dlgr-local #:verify-iso-dlgr-case
   ;; Real Claimore v21 (MGC Peel + OVC)
   #:make-claimore-case #:prepare-claimore-case #:run-claimore-mgc #:run-claimore-ovc #:verify-claimore-case
   ;; Claimore+DLG-r (ELS27 Mezzano Target)
   #:make-claimore-dlgr-case #:prepare-claimore-dlgr-case #:run-claimore-dlgr-mgc #:verify-claimore-dlgr-case
   ;; C4 (Colored LVB Self-Healing + Concurrent Relocation)
   #:make-c4-case #:prepare-c4-case #:run-c4-cycle #:verify-c4-case
   ;; LXR (2-bit Coalescing Deferred RC + SATB Cycle Backup Trace)
   #:make-lxr-case #:prepare-lxr-case #:run-lxr-rc #:run-lxr-backup #:verify-lxr-case))
(in-package #:clamsara.closed-collectors-entry)

;;; Minimal 5-slot capsule holding a v21 collector-plan, root vector, and optional actor/nursery/anchor.
(defclass collector-bench-state ()
  ((plan  :type collector-plan :initarg :plan :reader state-plan)
   (roots :type vector-roots :initarg :roots :reader state-roots)
   (aux   :initarg :aux :initform nil :reader state-aux)
   (extra :initarg :extra :initform nil :reader state-extra)
   (count :type fixnum :initarg :count :initform 0 :accessor state-count)))

;;; ---------------------------------------------------------------------------
;;; Shared Closed Chain Allocator, Verifier & Mutator Barrier Fast-Path Burst
;;; ---------------------------------------------------------------------------
(defun %alloc-raw-node (model mem addr next-ref tag-val)
  (declare (type (unsigned-byte 64) addr next-ref tag-val))
  (let ((ref (format-raw-object model addr 1 2 32)))
    (setf (mem-u64 mem (+ addr 16)) tag-val)
    (mutator-store-reference model (+ addr 8) next-ref)
    ref))

(defun verify-raw-chain (state root-slot expected-len tag-base)
  "Walk and verify a linked chain of EXPECTED-LEN objects starting at ROOTS[ROOT-SLOT]
using MUTATOR-LOAD-REFERENCE (exercising active read barriers inside poisoned selectors)."
  (declare (type fixnum root-slot expected-len) (type (unsigned-byte 64) tag-base))
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (cur (aref rvec root-slot))
         (seen 0))
    (declare (type fixnum seen))
    (loop while (not (eql cur +raw-nil+)) do
      (multiple-value-bind (addr ptr) (reference-address model cur)
        (unless ptr (error "Non-pointer in raw chain at step ~D" seen))
        (let ((expected-tag (+ tag-base (the fixnum (- expected-len 1 seen))))
              (actual-tag (mem-u64 mem (+ addr 16))))
          (unless (= actual-tag expected-tag)
            (error "Chain payload mismatch at step ~D: got ~D expected ~D"
                   seen actual-tag expected-tag)))
        (setf cur (mutator-load-reference model (+ addr 8)))
        (incf seen)))
    (unless (= seen expected-len)
      (error "Chain length mismatch: got ~D expected ~D" seen expected-len))
    seen))

(defun mutator-barrier-burst (state rounds)
  "Exercise mutator read+write barrier fast paths in-place on live root[0] for ROUNDS."
  (declare (type fixnum rounds))
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (rvec (root-values (state-roots state)))
         (head (aref rvec 0))
         (checksum 0))
    (declare (type fixnum checksum))
    (multiple-value-bind (addr ptr) (reference-address model head)
      (when ptr
        (dotimes (i rounds)
          (let ((nxt (mutator-load-reference model (+ addr 8))))
            (mutator-store-reference model (+ addr 8) nxt)
            (incf checksum (logand (the fixnum (ldb (byte 16 0) nxt)) 255))))))
    checksum))

;;; ---------------------------------------------------------------------------
;;; 1. G1: Multi-region old->young cards/RSets + young evac + SATB mark/cleanup
;;; ---------------------------------------------------------------------------
(defun make-g1-case ()
  (let* ((domain (make-local-domain))
         (total (* 16 16384))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size 16384 :card-size 512 :grain 16))
         (plan (g1-make-collector-plan rspace))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :count 24)))

(defun prepare-g1-case (state)
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (g1-collect-full plan (state-roots state))
    ;; Allocate an OLD anchor pointing into a YOUNG live chain (triggers old->young card/RSet!).
    (let ((old-addr (or (g1-reserve-shared plan 32) (error "G1 old OOM")))
          (head +raw-nil+))
      (let ((old-ref (%alloc-raw-node model mem old-addr +raw-nil+ #x9000)))
        (dotimes (i n)
          (let ((a (or (g1-reserve plan 32) (error "G1 young OOM"))))
            (setf head (%alloc-raw-node model mem a head (+ #x1000 i)))))
        ;; Cross-region old->young write barrier!
        (mutator-store-reference model (+ old-addr 8) head)
        ;; Also allocate unreachable young + old garbage to verify real reclamation.
        (let ((dhead +raw-nil+))
          (dotimes (i 32)
            (let ((a (or (g1-reserve plan 32) (error "G1 young dead OOM"))))
              (setf dhead (%alloc-raw-node model mem a dhead (+ #x2000 i))))))
        (setf (aref rvec 0) head
              (aref rvec 1) old-ref))))
  (collector-live-count (state-plan state)))

(defun run-g1-young (state)
  (let ((plan (state-plan state))
        (roots (state-roots state)))
    (g1-refine-dirty-cards (plan-barriers plan))
    (g1-collect-young plan roots)
    (collector-live-count plan)))

(defun run-g1-mark-cycle (state)
  (let ((plan (state-plan state))
        (roots (state-roots state)))
    (g1-start-concurrent-mark plan roots)
    (loop while (plusp (g1-concurrent-mark-step plan :budget 64)))
    (g1-remark plan roots)
    (g1-cleanup plan)
    (collector-live-count plan)))

(defun verify-g1-case (state)
  (verify-raw-chain state 0 (state-count state) #x1000))

;;; ---------------------------------------------------------------------------
;;; 2. Iso+G1 (Strong DLG): Actor-isolated regions + eager publication + local GC
;;; ---------------------------------------------------------------------------
(defun make-iso-g1-case ()
  (let* ((domain (make-scoped-protection-domain))
         (total (* 16 16384))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size 16384 :card-size 512 :grain 16))
         (plan (iso-make-g1-plan rspace))
         (actor (iso-register-actor plan (make-iso-actor :actor-0)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :aux actor :count 16)))

(defun prepare-iso-g1-case (state)
  (let* ((plan (state-plan state))
         (actor (state-aux state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (g1-collect-full plan (state-roots state))
    ;; Shared public container + private actor live chain + private actor dead chain.
    (let* ((pub-addr (or (iso-reserve-shared plan 32) (error "Iso shared OOM")))
           (pub-ref (%alloc-raw-node model mem pub-addr +raw-nil+ #x8000))
           (head +raw-nil+))
      (dotimes (i n)
        (let ((a (or (iso-reserve plan actor 32) (error "Iso actor OOM"))))
          (setf head (%alloc-raw-node model mem a head (+ #x1000 i)))))
      ;; Strong-DLG eager publication of tail node into shared container!
      (mutator-store-reference model (+ pub-addr 8) head)
      ;; Unreachable private actor garbage for local actor GC to reclaim!
      (dotimes (i 24)
        (let ((a (or (iso-reserve plan actor 32) (error "Iso dead OOM"))))
          (%alloc-raw-node model mem a +raw-nil+ (+ #x2000 i))))
      (setf (aref rvec 0) head
            (aref rvec 1) pub-ref)))
  (collector-live-count (state-plan state)))

(defun run-iso-g1-local (state)
  (iso-collect-actor (state-plan state) (state-aux state) (state-roots state))
  (collector-live-count (state-plan state)))

(defun verify-iso-g1-case (state)
  (verify-raw-chain state 0 (state-count state) #x1000))

;;; ---------------------------------------------------------------------------
;;; 3. Iso+DLG-r: Lazy Guarded Stand-In Publication + Read Barrier + Local GC
;;; ---------------------------------------------------------------------------
(defun make-iso-dlgr-case ()
  (let* ((domain (make-scoped-protection-domain))
         (total (* 16 16384))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size 16384 :card-size 512 :grain 16))
         (plan (iso-make-dlg-r-plan rspace))
         (actor (iso-register-actor plan (make-iso-actor :actor-dlgr)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :aux actor :count 16)))

(defun prepare-iso-dlgr-case (state)
  (let* ((plan (state-plan state))
         (actor (state-aux state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (g1-collect-full plan (state-roots state))
    (let* ((pub-addr (or (iso-reserve-shared plan 32) (error "DLG-r shared OOM")))
           (pub-ref (%alloc-raw-node model mem pub-addr +raw-nil+ #x8100))
           (head +raw-nil+))
      (dotimes (i n)
        (let ((a (or (iso-reserve plan actor 32) (error "DLG-r actor OOM"))))
          (setf head (%alloc-raw-node model mem a head (+ #x1000 i)))))
      ;; REAL DLG-r lazy guarded stand-in publication into shared container!
      (mutator-store-reference model (+ pub-addr 8) head)
      ;; Verify DLG-r registered a published root!
      (unless (plusp (dlg-r-roots-count (iso-policy-published-roots (plan-policy plan))))
        (error "Iso+DLG-r did not register published root"))
      ;; Unreachable private actor garbage for local GC!
      (dotimes (i 24)
        (let ((a (or (iso-reserve plan actor 32) (error "DLG-r dead OOM"))))
          (%alloc-raw-node model mem a +raw-nil+ (+ #x2000 i))))
      (setf (aref rvec 0) head
            (aref rvec 1) pub-ref)))
  (dlg-r-roots-count (iso-policy-published-roots (plan-policy (state-plan state)))))

(defun run-iso-dlgr-local (state)
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (pub-ref (aref (root-values (state-roots state)) 1)))
    ;; Exercise DLG-r read barrier trap on guarded published reference!
    (multiple-value-bind (paddr ptr) (reference-address model pub-ref)
      (when ptr (mutator-load-reference model (+ paddr 8))))
    (iso-collect-actor plan (state-aux state) (state-roots state))
    (collector-live-count plan)))

(defun verify-iso-dlgr-case (state)
  (verify-raw-chain state 0 (state-count state) #x1000))

;;; ---------------------------------------------------------------------------
;;; 4. Real Claimore v21: Multi-block Nursery MGC Peel + OVC Compaction
;;; ---------------------------------------------------------------------------
(defun make-claimore-case ()
  (let* ((domain (make-scoped-protection-domain))
         (bsize 32768)
         (total (* 16 bsize))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-superblock-space model 0 total :block-size bsize :grain 16
                                       :blocks-per-mb 4 :mbs-per-sb 2))
         (plan (claimore-make-collector-plan space))
         (nursery (claimore-register-nursery plan (make-claimore-nursery :nursery-0 :max-blocks 6)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :aux nursery :count 24)))

(defun prepare-claimore-case (state)
  (let* ((plan (state-plan state))
         (nursery (state-aux state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (claimore-collect-nursery plan nursery (state-roots state) :mode :ovc)
    (let ((head +raw-nil+))
      (dotimes (i n)
        (let ((a (or (claimore-reserve plan nursery 32) (error "Claimore live OOM"))))
          (setf head (%alloc-raw-node model mem a head (+ #x1000 i)))))
      (setf (aref rvec 0) head))
    ;; Dead nursery chain across lines so MGC genuinely peels objects (used-after < used-before)!
    (let ((dhead +raw-nil+))
      (dotimes (i 64)
        (let ((a (or (claimore-reserve plan nursery 32) (error "Claimore dead OOM"))))
          (setf dhead (%alloc-raw-node model mem a dhead (+ #x2000 i)))))))
  (collector-live-count (state-plan state)))

(defun run-claimore-mgc (state)
  (claimore-collect-nursery (state-plan state) (state-aux state) (state-roots state) :mode :mgc)
  (collector-live-count (state-plan state)))

(defun run-claimore-ovc (state)
  (claimore-collect-nursery (state-plan state) (state-aux state) (state-roots state) :mode :ovc)
  (collector-live-count (state-plan state)))

(defun verify-claimore-case (state)
  (unless (zerop (claimore-verify-invariants (state-plan state)))
    (error "Claimore invariant violation"))
  (verify-raw-chain state 0 (state-count state) #x1000))

;;; ---------------------------------------------------------------------------
;;; 5. Claimore+DLG-r (ELS27 Mezzano Target): Claimore + Guarded DLG-r
;;; ---------------------------------------------------------------------------
(defun make-claimore-dlgr-case ()
  (let* ((domain (make-scoped-protection-domain))
         (bsize 32768)
         (total (* 16 bsize))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-superblock-space model 0 total :block-size bsize :grain 16
                                       :blocks-per-mb 4 :mbs-per-sb 2))
         (plan (claimore-make-dlg-r-plan space))
         (nursery (claimore-register-nursery plan (make-claimore-nursery :clm-dlgr :max-blocks 6)))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :aux nursery :count 16)))

(defun prepare-claimore-dlgr-case (state)
  (let* ((plan (state-plan state))
         (nursery (state-aux state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (claimore-collect-nursery plan nursery (state-roots state) :mode :ovc)
    (let* ((pub-addr (or (claimore-reserve plan nil 32) (error "Claimore+DLG-r mature OOM")))
           (pub-ref (%alloc-raw-node model mem pub-addr +raw-nil+ #x8200))
           (head +raw-nil+))
      (dotimes (i n)
        (let ((a (or (claimore-reserve plan nursery 32) (error "Claimore+DLG-r nursery OOM"))))
          (setf head (%alloc-raw-node model mem a head (+ #x1000 i)))))
      ;; Guarded DLG-r publication from nursery into mature shared container!
      (mutator-store-reference model (+ pub-addr 8) head)
      ;; Dead nursery objects for MGC to peel while keeping published chain alive!
      (dotimes (i 48)
        (let ((a (or (claimore-reserve plan nursery 32) (error "Claimore+DLG-r dead OOM"))))
          (%alloc-raw-node model mem a +raw-nil+ (+ #x2000 i))))
      (setf (aref rvec 0) head
            (aref rvec 1) pub-ref)))
  (collector-live-count (state-plan state)))

(defun run-claimore-dlgr-mgc (state)
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (pub-ref (aref (root-values (state-roots state)) 1)))
    (multiple-value-bind (paddr ptr) (reference-address model pub-ref)
      (when ptr (mutator-load-reference model (+ paddr 8))))
    (claimore-collect-nursery plan (state-aux state) (state-roots state) :mode :mgc)
    (collector-live-count plan)))

(defun verify-claimore-dlgr-case (state)
  (unless (zerop (claimore-verify-invariants (state-plan state)))
    (error "Claimore+DLG-r invariant violation"))
  (verify-raw-chain state 0 (state-count state) #x1000))

;;; ---------------------------------------------------------------------------
;;; 6. C4: Colored Pointers + LVB Self-Healing + Concurrent Relocation
;;; ---------------------------------------------------------------------------
(defun make-c4-case ()
  (let* ((domain (make-scoped-protection-domain))
         (total (* 16 16384))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size 16384 :card-size 512 :grain 16))
         (plan (c4-make-collector-plan rspace))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :count 24)))

(defun prepare-c4-case (state)
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (c4-collect-cycle plan (state-roots state))
    (let ((head +raw-nil+))
      (dotimes (i n)
        (let* ((a (or (c4-reserve plan 32) (error "C4 live OOM")))
               (raw (%alloc-raw-node model mem a head (+ #x1000 i))))
          (setf head (c4-alloc-colored-ref plan (reference-address model raw)))))
      (setf (aref rvec 0) head))
    ;; Dead objects to reclaim via concurrent cycle!
    (dotimes (i 32)
      (let ((a (or (c4-reserve plan 32) (error "C4 dead OOM"))))
        (%alloc-raw-node model mem a +raw-nil+ (+ #x2000 i)))))
  (collector-live-count (state-plan state)))

(defun run-c4-cycle (state)
  (let* ((plan (state-plan state))
         (roots (state-roots state)))
    (c4-collect-cycle plan roots)
    ;; Trigger LVB load self-healing across chain after color flip!
    (verify-raw-chain state 0 (state-count state) #x1000)))

(defun verify-c4-case (state)
  (verify-raw-chain state 0 (state-count state) #x1000))

;;; ---------------------------------------------------------------------------
;;; 7. LXR: 2-Bit Coalescing Deferred RC + SATB Cycle-Reclaiming Backup Trace
;;; ---------------------------------------------------------------------------
(defun make-lxr-case ()
  (let* ((domain (make-local-domain))
         (total (* 16 8192))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (immix (make-immix-allocator model 0 total :block-size 8192 :line-size 256
                                      :grain 16 :track-line-counts t))
         (plan (lxr-make-collector-plan immix))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'collector-bench-state :plan plan :roots roots :count 20)))

(defun %lxr-run-backup (plan roots)
  (let ((domain (collector-domain plan)))
    (acquire-protection domain plan)
    (unwind-protect
         (lxr-collect-backup-trace plan roots)
      (release-protection domain plan))))

(defun %lxr-run-rc (plan roots)
  (let ((domain (collector-domain plan)))
    (acquire-protection domain plan)
    (unwind-protect
         (lxr-collect-rc plan roots)
      (release-protection domain plan))))

(defun prepare-lxr-case (state)
  (let* ((plan (state-plan state))
         (model (collector-model plan))
         (mem (model-memory-space model))
         (rvec (root-values (state-roots state)))
         (n (state-count state)))
    (fill rvec +raw-nil+)
    (%lxr-run-backup plan (state-roots state))
    ;; Live chain
    (let ((head +raw-nil+))
      (dotimes (i n)
        (let ((a (or (lxr-reserve plan 32) (error "LXR live OOM"))))
          (setf head (%alloc-raw-node model mem a head (+ #x1000 i)))))
      (setf (aref rvec 0) head))
    ;; Acyclic dead chain (for coalescing RC pause!)
    (let ((dhead +raw-nil+))
      (dotimes (i 24)
        (let ((a (or (lxr-reserve plan 32) (error "LXR dead OOM"))))
          (setf dhead (%alloc-raw-node model mem a dhead (+ #x2000 i))))))
    ;; Unreachable 2-node cycle (for SATB backup trace!)
    (let* ((ca (or (lxr-reserve plan 32) (error "LXR cycle A OOM")))
           (cb (or (lxr-reserve plan 32) (error "LXR cycle B OOM")))
           (ra (%alloc-raw-node model mem ca +raw-nil+ #x3000))
           (rb (%alloc-raw-node model mem cb ra #x3001)))
      (mutator-store-reference model (+ ca 8) rb)))
  (collector-live-count (state-plan state)))

(defun run-lxr-rc (state)
  (%lxr-run-rc (state-plan state) (state-roots state)))

(defun run-lxr-backup (state)
  (%lxr-run-backup (state-plan state) (state-roots state)))

(defun verify-lxr-case (state)
  (verify-raw-chain state 0 (state-count state) #x1000))
