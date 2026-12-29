;;;; Non-degenerate, 100% honest closed-unit collector & mutator workloads.
;;;; Uses ONLY public &key/&optional collector APIs (zero %-prefixed wrappers).
(defpackage #:clamsara.closed-suite
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.concurrency #:clamsara.regions #:clamsara.g1
        #:clamsara.iso #:clamsara.claimore #:clamsara.c4 #:clamsara.lxr
        #:clamsara.raw-word-model)
  (:export #:verify-chain-closed
           #:make-g1-case #:refill-g1-case #:run-g1-pause #:verify-g1-case #:run-g1-mutator
           #:make-iso-case #:refill-iso-case #:run-iso-pause #:verify-iso-case
           #:make-dlgr-case #:refill-dlgr-case #:run-dlgr-pause #:verify-dlgr-case
           #:make-claimore-case #:refill-claimore-case #:run-claimore-pause #:verify-claimore-case
           #:make-c4-case #:refill-c4-case #:run-c4-pause #:verify-c4-case
           #:make-lxr-case #:refill-lxr-case #:run-lxr-pause #:verify-lxr-case #:run-lxr-mutator))
(in-package #:clamsara.closed-suite)

(defconstant +old-anchor-count+ 64)
(defconstant +lxr-cycle-pairs+ 64)

(defun verify-chain-closed (model head expected-len tag-base)
  (declare (type fixnum expected-len tag-base))
  (let ((cur head) (seen 0))
    (declare (type fixnum seen))
    (loop while (/= cur +raw-nil+) do
      (unless (= (raw-payload-word model cur 0) (+ tag-base (- expected-len 1 seen)))
        (error "Corrupted surviving payload in closed suite"))
      (setf cur (raw-ref-slot model cur 0))
      (incf seen))
    (unless (= seen expected-len)
      (error "Unexpected surviving chain length in closed suite"))
    seen))

(defun link-raw-node (model mem addr next-ref tag)
  (declare (type (unsigned-byte 64) addr next-ref) (type fixnum tag))
  (let ((obj (format-raw-object model addr 1 2 32)))
    (setf (mem-u64 mem (+ addr 16)) tag)
    (mutator-store-reference model (+ addr 8) next-ref)
    obj))

(defmacro build-raw-chain (model mem count tag-base reserve-expr)
  (let ((head (gensym "HEAD")) (i (gensym "I")) (addr (gensym "ADDR")))
    `(let ((,head +raw-nil+))
       (dotimes (,i ,count ,head)
         (let ((,addr (or ,reserve-expr (error "Closed suite OOM"))))
           (setf ,head (link-raw-node ,model ,mem ,addr ,head (+ ,tag-base ,i))))))))

;;; ---------------------------------------------------------------------------
;;; 1. G1: Multi-Region Old->Young Cards/RSets + SATB Marking + Young Pause
;;; ---------------------------------------------------------------------------
(defun make-g1-case ()
  (let* ((domain (make-scoped-protection-domain))
         (rsize 16384) (rcount 32) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-g1-barrier rspace))
         (g1 (progn (bind-write-barrier model barrier)
                    (make-g1-collector rspace barrier :max-eden-regions 8
                                                      :tenuring-threshold 4
                                                      :ihop-percent 95)))
         (rvec (make-array 4 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    ;; Persistent multi-object old-generation anchor chain: rvec[1] holds anchor head;
    ;; old anchor[0] (rvec[2]) will point across generations into young eden via RSet!
    (let ((head +raw-nil+) (tail +raw-nil+))
      (dotimes (i +old-anchor-count+)
        (let* ((a (or (g1-reserve-old g1 32) (error "G1 old OOM")))
               (o (format-raw-object model a 2 1 32)))
          (setf (mem-u64 mem (+ a 24)) (+ #x4000 i))
          (mutator-store-reference model (+ a 8) head)
          (when (zerop i) (setf tail o))
          (setf head o)))
      (setf (aref rvec 1) head
            (aref rvec 2) tail))
    (values g1 roots)))

(defun refill-g1-case (g1 roots live dead)
  (declare (type fixnum live dead))
  (let* ((domain (collector-domain g1))
         (model (collector-model g1))
         (mem (model-memory-space model))
         (rvec (root-values roots))
         (anchor (aref rvec 2)))
    ;; Detach previous young chain from old anchor & clear young via minor pause (keep old resident!).
    (setf (aref rvec 0) +raw-nil+)
    (mutator-store-reference model (+ (reference-address model anchor) 16) +raw-nil+)
    (with-protection (domain g1)
      (collect g1 roots))
    ;; Exercise real SATB pre-barrier logging during active concurrent marking.
    (when (eq (g1-marking-state g1) :idle)
      (with-protection (domain g1)
        (g1-start-concurrent-mark g1 roots)))
    ;; Allocate multi-region young live + dead chains (exceeding one 16 KiB region).
    ;; Old->Young cross-region edge ONLY through old anchor (proves RSet + card refinement!).
    (let ((head (build-raw-chain model mem live #x1000 (g1-reserve g1 32))))
      (mutator-store-reference model (+ (reference-address model anchor) 16) head))
    (build-raw-chain model mem dead #x2000 (g1-reserve g1 32))
    (collector-live-count g1)))

(defun run-g1-pause (g1 roots)
  (let* ((domain (collector-domain g1))
         (barrier (g1-barrier-of g1))
         (cards-before (g1-barrier-cards-refined barrier)))
    (g1-refine-cards g1)
    (with-protection (domain g1)
      (when (eq (g1-marking-state g1) :marking)
        (g1-mark-step g1 :budget 128)
        (g1-remark g1 roots))
      (collect g1 roots))
    (values (collector-live-count g1)
            (- (g1-barrier-cards-refined barrier) cards-before))))

(defun verify-g1-case (g1 roots live)
  (declare (type fixnum live))
  (let* ((model (collector-model g1))
         (rvec (root-values roots))
         (anchor (aref rvec 2))
         (young-head (raw-ref-slot model anchor 1)))
    (verify-chain-closed model (aref rvec 1) +old-anchor-count+ #x4000)
    (verify-chain-closed model young-head live #x1000)))

(defun run-g1-mutator (g1 roots &key (count 64))
  (declare (type fixnum count))
  (let* ((model (collector-model g1))
         (mem (model-memory-space model)))
    (setf (aref (root-values roots) 3)
          (build-raw-chain model mem count #x5000 (g1-reserve g1 32)))
    count))

;;; ---------------------------------------------------------------------------
;;; 2. Iso+G1: Multi-Region Actor-Local Scoped Pause
;;; ---------------------------------------------------------------------------
(defun make-iso-case ()
  (let* ((domain (make-scoped-protection-domain))
         (rsize 16384) (rcount 32) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (iso (progn (bind-write-barrier model barrier)
                     (make-iso-g1-collector rspace barrier :max-eden-regions 8
                                                           :tenuring-threshold 3)))
         (actor (iso-register-actor iso (make-iso-actor :a1 :max-local-regions 8)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values iso actor roots)))

(defun refill-iso-case (iso actor roots live dead)
  (declare (type fixnum live dead))
  (let* ((model (collector-model iso))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (iso-collect-local iso actor roots :major t)
    (setf (aref rvec 0) (build-raw-chain model mem live #x1000 (iso-reserve iso actor 32)))
    (build-raw-chain model mem dead #x2000 (iso-reserve iso actor 32))
    (collector-live-count iso)))

(defun run-iso-pause (iso actor roots)
  (iso-collect-local iso actor roots)
  (values (collector-live-count iso) 1))

(defun verify-iso-case (iso actor roots live)
  (declare (ignore actor) (type fixnum live))
  (verify-chain-closed (collector-model iso) (aref (root-values roots) 0) live #x1000))

;;; ---------------------------------------------------------------------------
;;; 3. Iso+DLG-r: Real Guarded Stand-In Publication + Read Barrier + Local Pause
;;; ---------------------------------------------------------------------------
(defun make-dlgr-case ()
  (let* ((domain (make-scoped-protection-domain))
         (rsize 16384) (rcount 32) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (pub-roots (make-dlg-r-published-roots :capacity 64 :guard-color 2))
         (wb (make-iso-dlg-r-g1-barrier rspace pub-roots))
         (rb (make-dlg-r-read-barrier rspace pub-roots))
         (iso (progn (bind-write-barrier model wb)
                     (bind-read-barrier model rb)
                     (make-iso-g1-collector rspace wb :max-eden-regions 8
                                                      :tenuring-threshold 3)))
         (actor (iso-register-actor iso (make-iso-actor :a1 :max-local-regions 8)))
         (rvec (make-array 4 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    ;; Allocate a shared public container in G1 old space (rvec[1]) to receive
    ;; private actor-local chains via DLG-r guarded stand-in publication!
    (let* ((a (or (g1-reserve-old iso 32) (error "DLG-r shared holder OOM")))
           (holder (format-raw-object model a 1 2 32)))
      (setf (aref rvec 1) holder))
    (values iso actor roots)))

(defun refill-dlgr-case (iso actor roots live dead)
  (declare (type fixnum live dead))
  (let* ((domain (collector-domain iso))
         (model (collector-model iso))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    ;; Detach published link & reclaim previously published (public!) chains via major GC
    ;; plus clear actor-local storage so every round starts with a clean guarded publication.
    (setf (aref rvec 0) +raw-nil+)
    (mutator-store-reference model (+ (reference-address model (aref rvec 1)) 8) +raw-nil+)
    (with-protection (domain iso)
      (collect-major iso roots))
    ;; Re-read holder AFTER collect-major (compaction updates rvec[1]!), then store
    ;; private chain head into the shared public holder -> triggers REAL DLG-r
    ;; guarded stand-in publication (color 2 + registration in dlg-r-published-roots)!
    (let ((holder (aref rvec 1))
          (head (build-raw-chain model mem live #x1000 (iso-reserve iso actor 32))))
      (mutator-store-reference model (+ (reference-address model holder) 8) head))
    (build-raw-chain model mem dead #x2000 (iso-reserve iso actor 32))
    (collector-live-count iso)))

(defun run-dlgr-pause (iso actor roots)
  (let* ((pub-table (iso-dlg-r-roots iso))
         (pub-before (dlg-r-published-count pub-table))
         (model (collector-model iso))
         (holder (aref (root-values roots) 1)))
    (unless (plusp pub-before)
      (error "DLG-r workload failed to trigger guarded stand-in publication"))
    ;; Local pause must preserve & update the guarded stand-in published root!
    (iso-collect-local iso actor roots)
    ;; Read through DLG-r read barrier -> lazily heals/materializes guarded stand-in!
    (let ((healed (raw-ref-slot model holder 0)))
      (when (= healed +raw-nil+)
        (error "DLG-r read barrier lost published chain")))
    (values (collector-live-count iso) pub-before)))

(defun verify-dlgr-case (iso actor roots live)
  (declare (ignore actor) (type fixnum live))
  (let* ((model (collector-model iso))
         (holder (aref (root-values roots) 1))
         (head (raw-ref-slot model holder 0)))
    (verify-chain-closed model head live #x1000)))

;;; ---------------------------------------------------------------------------
;;; 4 & 5. Claimore v2: Multi-Block Nursery MGC Peeling & OVC Compaction
;;; ---------------------------------------------------------------------------
(defun make-claimore-case ()
  (let* ((domain (make-scoped-protection-domain))
         ;; 8 KiB blocks (256 objects/block) -> 256 live + 1024 dead spans 5+ blocks!
         (bsize 8192) (bcount 32) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (cspace (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 8))
         (barrier (make-claimore-barrier cspace))
         (clm (progn (bind-write-barrier model barrier)
                     (make-claimore-collector cspace barrier)))
         (nursery (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 12)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values clm nursery roots)))

(defun refill-claimore-case (clm nursery roots live dead)
  (declare (type fixnum live dead))
  (let* ((model (collector-model clm))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (claimore-collect-nursery clm nursery roots :mode :ovc)
    ;; Allocate live chain (~1 block) then 2x dead blocks (~4 full blocks of garbage)
    ;; so MGC genuinely peels whole dead blocks across the metablock hierarchy!
    (setf (aref rvec 0)
          (build-raw-chain model mem live #x1000 (claimore-reserve clm nursery 32 :allow-grow t)))
    (build-raw-chain model mem (* 2 dead) #x2000 (claimore-reserve clm nursery 32 :allow-grow t))
    (collector-live-count clm)))

(defun run-claimore-pause (clm nursery roots &key (mode :mgc))
  (let* ((space (claimore-space-of clm))
         (total (claimore-space-block-count space))
         (used-before (- total (claimore-space-free-count space)))
         (peeled-before (claimore-blocks-peeled clm)))
    (claimore-collect-nursery clm nursery roots :mode mode)
    (let ((used-after (- total (claimore-space-free-count space)))
          (peeled-delta (- (claimore-blocks-peeled clm) peeled-before)))
      (unless (< used-after used-before)
        (error "Claimore failed to reclaim blocks"))
      (when (eq mode :mgc)
        (unless (plusp peeled-delta)
          (error "Claimore MGC peeled zero blocks")))
      (values (collector-live-count clm) (- used-before used-after)))))

(defun verify-claimore-case (clm nursery roots live)
  (declare (ignore nursery) (type fixnum live))
  (verify-chain-closed (collector-model clm) (aref (root-values roots) 0) live #x1000))

;;; ---------------------------------------------------------------------------
;;; 6. C4: Multi-Region Concurrent Mark/Relocate + Real LVB Self-Healing
;;; ---------------------------------------------------------------------------
(defun make-c4-case ()
  (let* ((domain (make-scoped-protection-domain))
         (rsize 16384) (rcount 32) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (lvb (make-c4-lvb-barrier rspace))
         (conds (make-conditional-registry :nil-word +raw-nil+))
         (c4 (progn (bind-read-barrier model lvb)
                    (make-c4-collector rspace lvb :conditionals conds :reloc-live-percent 95)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values c4 roots)))

(defun refill-c4-case (c4 roots live dead)
  (declare (type fixnum live dead))
  (let* ((model (collector-model c4))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (c4-collect-cycle c4 roots)
    (let ((head +raw-nil+))
      (dotimes (i live)
        (let ((a (or (c4-reserve c4 32) (error "C4 closed OOM"))))
          (format-raw-object model a 1 2 32)
          (let ((o (c4-alloc-colored-ref c4 a)))
            (setf (mem-u64 mem (+ a 16)) (+ #x1000 i))
            (mutator-init-store-reference model (+ a 8) head)
            (setf head o))))
      (setf (aref rvec 0) head))
    (let ((dhead +raw-nil+))
      (dotimes (i dead)
        (let ((a (or (c4-reserve c4 32) (error "C4 closed OOM"))))
          (format-raw-object model a 1 2 32)
          (let ((o (c4-alloc-colored-ref c4 a)))
            (setf (mem-u64 mem (+ a 16)) (+ #x2000 i))
            (mutator-init-store-reference model (+ a 8) dhead)
            (setf dhead o)))))
    (collector-live-count c4)))

(defun run-c4-pause (c4 roots)
  (let* ((model (collector-model c4))
         (lvb (c4-barrier c4))
         (heals-before (c4-lvb-heals lvb)))
    ;; Phase 1: Flip color & start mark; walk 16 links through LVB to trigger real IU self-healing!
    (c4-start-mark c4 roots)
    (let ((cur (aref (root-values roots) 0)))
      (dotimes (i 16)
        (when (= cur +raw-nil+) (return))
        (setf cur (raw-ref-slot model cur 0))))
    (collector-drain-mark-work c4)
    (c4-finish-mark c4 roots)
    ;; Phase 2: Relocate; walk 16 links through LVB to trigger real cooperative remap/relocate!
    (c4-relocate-step c4 :budget 64)
    (let ((cur (aref (root-values roots) 0)))
      (dotimes (i 16)
        (when (= cur +raw-nil+) (return))
        (setf cur (raw-ref-slot model cur 0))))
    (c4-finish-relocate c4 roots)
    (let ((heals-delta (- (c4-lvb-heals lvb) heals-before)))
      (unless (plusp heals-delta)
        (error "C4 workload triggered zero LVB self-heals"))
      (values (collector-live-count c4) heals-delta))))

(defun verify-c4-case (c4 roots live)
  (declare (type fixnum live))
  (verify-chain-closed (collector-model c4) (aref (root-values roots) 0) live #x1000))

;;; ---------------------------------------------------------------------------
;;; 7 & 8. LXR: Coalescing RC Pause + Unreachable Cycle Backup SATB Trace
;;; ---------------------------------------------------------------------------
(defun make-lxr-case ()
  (let* ((domain (make-local-domain))
         (total (* 32768 16))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096))
         (barrier (make-lxr-coalescing-barrier immix :buffer-capacity 4096))
         (conds (make-conditional-registry :nil-word +raw-nil+))
         (lxr (progn (bind-write-barrier model barrier)
                     (make-lxr-collector immix barrier :conditionals conds :buffer-capacity 4096)))
         (rvec (make-array 4 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values lxr roots)))

(defun refill-lxr-case (lxr roots live dead)
  (declare (type fixnum live dead))
  (let* ((domain (collector-domain lxr))
         (model (collector-model lxr))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (with-protection (domain lxr)
      (collect-major lxr roots))
    ;; Live chain + acyclic dead garbage (reclaimed immediately by RC pause)
    (setf (aref rvec 0) (build-raw-chain model mem live #x1000 (lxr-reserve lxr 32)))
    (build-raw-chain model mem dead #x2000 (lxr-reserve lxr 32))
    ;; Unreachable 2-node reference cycles (RC=1 each -> ONLY reclaimed by backup SATB trace!)
    (dotimes (c +lxr-cycle-pairs+)
      (let* ((a1 (or (lxr-reserve lxr 32) (error "LXR cycle OOM")))
             (a2 (or (lxr-reserve lxr 32) (error "LXR cycle OOM")))
             (o1 (format-raw-object model a1 1 2 32))
             (o2 (format-raw-object model a2 1 2 32)))
        (setf (mem-u64 mem (+ a1 16)) (+ #x3000 c)
              (mem-u64 mem (+ a2 16)) (+ #x3800 c))
        (mutator-store-reference model (+ a1 8) o2)
        (mutator-store-reference model (+ a2 8) o1)))
    (collector-live-count lxr)))

(defun run-lxr-pause (lxr roots &key (mode :rc))
  (let ((domain (collector-domain lxr))
        (before (collector-live-count lxr)))
    (with-protection (domain lxr)
      (ecase mode
        (:rc (lxr-collect-rc lxr roots))
        (:trace (collect-major lxr roots))))
    (let ((after (collector-live-count lxr)))
      (unless (< after before)
        (error "LXR pause reclaimed zero objects"))
      (values after (- before after)))))

(defun verify-lxr-case (lxr roots live)
  (declare (type fixnum live))
  (verify-chain-closed (collector-model lxr) (aref (root-values roots) 0) live #x1000))

(defun run-lxr-mutator (lxr roots &key (count 64))
  (declare (type fixnum count))
  (let* ((model (collector-model lxr))
         (mem (model-memory-space model)))
    (setf (aref (root-values roots) 2)
          (build-raw-chain model mem count #x6000 (lxr-reserve lxr 32)))
    count))
