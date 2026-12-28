(defpackage #:clamsara.lowering-tests
  (:use #:cl #:clamsara #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.lowering #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.raw-word-model #:clamsara.raw-metadata #:clamsara.concurrency
        #:clamsara.regions #:clamsara.g1 #:clamsara.iso
        #:clamsara.claimore #:clamsara.c4 #:clamsara.lxr
        #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.lowering-tests)

(defun %reset-shared-stratum (st)
  (when (stratum-shared-p st)
    (when (eq (stratum-phase st) :open) (seal-stratum st))
    (retire-stratum st))
  (stratum-clear st))

(defun %package-symbol-count (pkg)
  (let ((n 0))
    (do-symbols (s pkg n) (when (eq (symbol-package s) pkg) (incf n)))))

(defun %slot-addr (obj &optional (idx 0)) (+ (logandc2 obj 7) 8 (ash idx 3)))

;;; ---------------------------------------------------------------------------
;;; 1. Core Substrate Evaporation, GVN Fusion, Stratum CAS, Hygiene & Scaling
;;; ---------------------------------------------------------------------------
(defun test-pte-evaporation-to-zero-ops ()
  "Tier-0 PTE dirty writes evaporate to 0 ops; clear-0 preserves clear-page-dirty."
  (let* ((vm (make-simulated-memory-space :page-size 4096))
         (base #x10000) (limit #x20000))
    (reserve-va-range vm base (- limit base))
    (commit-pages vm base (- limit base) :protection :rw)
    (let* ((pte (make-pte-dirty-stratum vm base limit))
           (sp (make-spatial-stratum (make-shift-indexer base limit 4096) pte))
           (g1 (make-ir-graph :pte-write '(addr)))
           (g0 (make-ir-graph :pte-clear '(addr))))
      (ir-stratum-set g1 (stratum-backing-descriptor sp) (ir-param g1 'addr) (ir-const g1 1))
      (let ((opt1 (run-lowering-pipeline g1)))
        (check (null (remove :param (ir-graph-live-nodes opt1) :key #'ir-node-op))))
      (ir-stratum-set g0 (stratum-backing-descriptor sp) (ir-param g0 'addr) (ir-const g0 0))
      (let* ((opt0 (run-lowering-pipeline g0))
             (l0 (compile-ir-function opt0)))
        (check (find :pte-dirty-set (ir-graph-live-nodes opt0) :key #'ir-node-op))
        (setf (mem-u64 vm (+ base 4096)) #x1234)
        (check (= 1 (spatial-ref sp (+ base 4096))))
        (funcall l0 (+ base 4096))
        (check (= 0 (spatial-ref sp (+ base 4096))))))))

(defun test-va-card-write-and-gvn-fusion ()
  "VA card write evaporation + multi-barrier GVN fusion & unused speculative old-load elision."
  (let* ((mem (make-flat-memory-space 65536 :base 0))
         (idx (make-shift-indexer 0 32768 256))
         (cards (make-va-byte-stratum mem 32768 (indexer-granule-count idx) :shared-p t))
         (spatial (make-spatial-stratum idx cards))
         (g (make-ir-graph :va-card-write '(addr))))
    (ir-set-result g (ir-stratum-atomic-or g (stratum-backing-descriptor spatial)
                                           (ir-param g 'addr) (ir-const g 1)))
    (let ((opt (run-lowering-pipeline g)))
      (check (not (find :stratum-atomic-or (ir-graph-live-nodes opt) :key #'ir-node-op)))
      (check (find :mem-atomic-or-u8 (ir-graph-live-nodes opt) :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (a) (spatial-atomic-or spatial a 1))
              (compile-ir-function opt)
              '((0) (255) (256) (4096) (32752))
              :snapshot-fn (lambda () (loop for i below 128 collect (mem-u8 mem (+ 32768 i))))
              :reset-fn (lambda () (mem-zero mem 32768 128))))))
  ;; Multi-barrier GVN fusion + negative :invert-mask normalization + old-load elision
  (let* ((reg-idx (make-shift-indexer 0 65536 4096))
         (card-idx (make-shift-indexer 0 65536 256))
         (hcards (make-host-byte-stratum (indexer-granule-count card-idx)))
         (sp-cards (make-spatial-stratum card-idx hcards))
         (neg-desc (list :kind :shift :base 0 :limit 65536 :invert-mask (lognot 4095)))
         (g (make-ir-graph :fused-wb '(model loc src-addr dst-addr)))
         (pm (ir-param g 'model)) (pl (ir-param g 'loc))
         (ps (ir-param g 'src-addr)) (pd (ir-param g 'dst-addr))
         (old (ir-old-load g pm pl))
         (same-a (ir-same-granule-p g (indexer-descriptor reg-idx) ps pd))
         (same-b (ir-same-granule-p g neg-desc ps pd)))
    (declare (ignore old))
    (ir-guard-effect g (ir-const g nil) :never-called (list ps))
    (ir-guard-effect g (ir-op g :not (list same-a)) :hook-a (list ps pd))
    (ir-guard-effect g (ir-op g :not (list same-b)) :hook-b (list ps pd))
    (ir-stratum-set g (stratum-backing-descriptor sp-cards) ps (ir-const g 1))
    (let* ((opt (run-lowering-pipeline g))
           (live (ir-graph-live-nodes opt))
           (events nil))
      (check (not (find :old-load live :key #'ir-node-op)))
      (check (= 2 (count :when-guard live :key #'ir-node-op)))
      (check (= 1 (count :logxor live :key #'ir-node-op)))
      (check (= 1 (count :not live :key #'ir-node-op)))
      (check (verify-lowering-equivalence
              (lambda (m l s d)
                (declare (ignore m l))
                (unless (same-granule-p reg-idx s d)
                  (push (list :a s d) events) (push (list :b s d) events))
                (setf (spatial-ref sp-cards s) 1) (values))
              (compile-ir-function opt :hooks (list (cons :hook-a (lambda (s d) (push (list :a s d) events)))
                                                    (cons :hook-b (lambda (s d) (push (list :b s d) events)))))
              '((nil nil 100 200) (nil nil 100 5000) (nil nil 8192 16384))
              :snapshot-fn (lambda () (list (copy-list events)
                                            (loop for i below 256 when (plusp (stratum-ref hcards i)) collect i)))
              :reset-fn (lambda () (setf events nil) (stratum-clear hcards)))))))

(defun test-all-backings-cas-and-hygiene ()
  "Differential checks across all backings + IR-STRATUM-CAS + zero symbol pollution + O(N) scaling."
  (let* ((vm (make-simulated-memory-space :page-size 4096))
         (base #x10000) (limit #x20000) (meta #x100000) (sparse #x400000)
         (idx (make-shift-indexer base limit 256)) (n (indexer-granule-count idx))
         (pkg (find-package '#:clamsara.lowering))
         (syms-before (%package-symbol-count pkg)))
    (reserve-va-range vm base (- limit base))
    (commit-pages vm base (- limit base) :protection :rw)
    (reserve-va-range vm meta (* 4 4096))
    (commit-pages vm meta (* 4 4096) :protection :rw)
    ;; Out-of-bounds same-granule-p with negative :invert-mask
    (let* ((g (make-ir-graph :sg-bounds '(a b)))
           (neg-desc (list :kind :shift :base base :limit limit :invert-mask (lognot 255))))
      (ir-set-result g (ir-same-granule-p g neg-desc (ir-param g 'a) (ir-param g 'b)))
      (check (verify-lowering-equivalence
              (lambda (a b) (same-granule-p idx a b))
              (compile-ir-function (run-lowering-pipeline g))
              '((#x10000 #x100ff) (#x100ff #x10100) (#x00000 #x00004) (#x20000 #x20004) (#x90000 #x90008)))))
    ;; Private, shared, RC2 & CAS backings
    (let ((cases '((#x10000) (#x10100) (#x14300) (#x1ff00))))
      (dolist (st (list (make-host-byte-stratum n) (make-host-bit-stratum n) (make-host-word-stratum n)))
        (let* ((sp (make-spatial-stratum idx st)) (desc (stratum-backing-descriptor sp))
               (g (make-ir-graph :priv '(addr))) (pa (ir-param g 'addr)))
          (ir-stratum-set g desc pa (ir-const g 1))
          (ir-set-result g (ir-stratum-ref g desc pa))
          (check (verify-lowering-equivalence
                  (lambda (a) (setf (spatial-ref sp a) 1) (spatial-ref sp a))
                  (compile-ir-function (run-lowering-pipeline g)) cases
                  :snapshot-fn (lambda () (loop for i below 32 collect (stratum-ref st i)))
                  :reset-fn (lambda () (stratum-clear st))))))
      (dolist (st (list (make-host-byte-stratum n :shared-p t) (make-host-bit-stratum n :shared-p t)
                        (make-host-word-stratum n :shared-p t)
                        (make-va-bit-stratum vm meta n :table-bytes 4096 :shared-p t)
                        (make-va-word-stratum vm (+ meta 4096) n :shared-p t)
                        (make-va-sparse-word-stratum vm sparse n)))
        (let* ((sp (make-spatial-stratum idx st)) (desc (stratum-backing-descriptor sp))
               (g (make-ir-graph :shared '(addr))) (pa (ir-param g 'addr))
               (prev (ir-stratum-atomic-or g desc pa (ir-const g 1))))
          (ir-set-result g (ir-op g :add (list prev (ir-stratum-ref g desc pa))))
          (check (verify-lowering-equivalence
                  (lambda (a) (+ (spatial-atomic-or sp a 1) (spatial-ref sp a)))
                  (compile-ir-function (run-lowering-pipeline g)) cases
                  :snapshot-fn (lambda () (loop for i below 32 collect (stratum-ref st i)))
                  :reset-fn (lambda () (%reset-shared-stratum st))))))
      ;; IR-STRATUM-CAS differential check (exact 2-value return + state on shared/private byte & word!)
      (dolist (st (list (make-host-byte-stratum n :shared-p t)
                        (make-host-byte-stratum n :shared-p nil)
                        (make-host-word-stratum n :shared-p t)
                        (make-va-byte-stratum vm (+ meta 8192) n :shared-p t)))
        (let* ((sp (make-spatial-stratum idx st)) (desc (stratum-backing-descriptor sp))
               (g (make-ir-graph :cas '(addr exp new))))
          (ir-set-result g (ir-stratum-cas g desc (ir-param g 'addr) (ir-param g 'exp) (ir-param g 'new)))
          (let ((l0 (compile-ir-function (run-lowering-pipeline g)))
                (l1 (lambda (a e nv) (spatial-cas sp a e nv))))
            ;; Multi-step state sequence: 0->1 succeeds, 0->2 fails (cur=1), 1->2 succeeds!
            (check (verify-lowering-equivalence
                    (lambda (a)
                      (list (multiple-value-list (funcall l1 a 0 1))
                            (multiple-value-list (funcall l1 a 0 2))
                            (multiple-value-list (funcall l1 a 1 2))))
                    (lambda (a)
                      (list (multiple-value-list (funcall l0 a 0 1))
                            (multiple-value-list (funcall l0 a 0 2))
                            (multiple-value-list (funcall l0 a 1 2))))
                    '((#x10000) (#x10300))
                    :snapshot-fn (lambda () (loop for i below 8 collect (stratum-ref st i)))
                    :reset-fn (lambda () (%reset-shared-stratum st)))))))
      ;; Host saturating RC 2-bit
      (let* ((rc (make-host-saturating-rc-stratum n)) (sp (make-spatial-stratum idx rc))
             (desc (stratum-backing-descriptor sp))
             (g (make-ir-graph :rc2 '(addr val))))
        (ir-stratum-set g desc (ir-param g 'addr) (ir-param g 'val))
        (ir-set-result g (ir-stratum-ref g desc (ir-param g 'addr)))
        (check (verify-lowering-equivalence
                (lambda (a v) (setf (spatial-ref sp a) v) (spatial-ref sp a))
                (compile-ir-function (run-lowering-pipeline g))
                '((#x10000 0) (#x10100 2) (#x10200 5))
                :reset-fn (lambda () (%reset-shared-stratum rc))))))
    ;; Package hygiene (P2-6): ZERO new symbols interned into CLAMSARA.LOWERING!
    (check (= syms-before (%package-symbol-count pkg)))
    ;; O(N) scaling + O(1) ir-find-node on a 200-node chain
    (let* ((g (make-ir-graph :chain '(x))) (cur (ir-param g 'x)) (c1 (ir-const g 1)))
      (dotimes (i 200) (setf cur (ir-op g :add (list cur c1))))
      (ir-set-result g cur)
      (check (eq (ir-node-op (ir-find-node g cur)) :add))
      (check (= 205 (funcall (compile-ir-function (run-lowering-pipeline g)) 5))))))

;;; ---------------------------------------------------------------------------
;;; 2. Open CLOS Extensibility Proof (P1-3)
;;; ---------------------------------------------------------------------------
(defmethod build-barrier-ir ((kind (eql :custom-test-barrier)) spec)
  (let* ((g (make-ir-graph kind '(x)))
         (px (ir-param g 'x)))
    (ir-set-result g (ir-op g :add (list px (ir-const g (getf spec :delta)))))
    g))

(defun test-open-clos-extensibility ()
  (let* ((opt (lower-barrier-fast-spec '(:kind :custom-test-barrier :delta 41)))
         (fn (compile-ir-function opt)))
    (check (= 42 (funcall fn 1)))))

;;; ---------------------------------------------------------------------------
;;; 3. Real Collector Barriers: VA-Card, PTE-Dirty, Default :SLOW-HOOK
;;; ---------------------------------------------------------------------------
(defun %make-domain () (make-scoped-protection-domain))

(defun test-real-va-card-and-pte-and-slow-hook ()
  ;; 3a. Real VA-CARD-BARRIER (:card-byte-store)
  (let* ((mem (make-flat-memory-space 65536 :base 0))
         (dom (%make-domain))
         (model (make-raw-word-model dom mem 0 32768))
         (bump (make-bump-allocator model 0 32768))
         (card-base 32768)
         (vb (make-va-card-barrier mem card-base bump :card-size 256)))
    (bind-write-barrier model vb)
    (let* ((o1 (allocate-raw-object bump (vector +raw-nil+)))
           (o2 (progn (reserve bump 512) (allocate-raw-object bump (vector +raw-nil+))))
           (spec (barrier-fast-spec vb))
           (opt (lower-barrier-fast-spec spec))
           (live (ir-graph-live-nodes opt))
           (l0 (compile-ir-function opt)))
      (check (eq (getf spec :kind) :card-byte-store))
      (check (not (find :old-load live :key #'ir-node-op)))
      (check (find :raw-store live :key #'ir-node-op))
      (check (find :mem-atomic-or-u8 live :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (m loc val) (mutator-store-reference m loc val))
              l0
              (list (list model (%slot-addr o1) o2)
                    (list model (%slot-addr o2) o1)
                    (list model (%slot-addr o1) +raw-nil+))
              :snapshot-fn (lambda ()
                             (list (mem-u64 mem (%slot-addr o1)) (mem-u64 mem (%slot-addr o2))
                                   (loop for i below 16 collect (mem-u8 mem (+ card-base i)))))
              :reset-fn (lambda ()
                          (setf (mem-u64 mem (%slot-addr o1)) +raw-nil+
                                (mem-u64 mem (%slot-addr o2)) +raw-nil+)
                          (clear-dirty-objects vb))))))
  ;; 3b. Real PTE-DIRTY-BARRIER (:pte-dirty-page)
  (let* ((vm (make-simulated-memory-space :page-size 4096))
         (base #x10000) (limit #x20000)
         (dom (%make-domain)))
    (reserve-va-range vm base (- limit base))
    (commit-pages vm base (- limit base) :protection :rw)
    (let* ((model (make-raw-word-model dom vm base limit))
           (bump (make-bump-allocator model base limit))
           (pb (make-pte-dirty-barrier vm bump)))
      (bind-write-barrier model pb)
      (let* ((o1 (allocate-raw-object bump (vector +raw-nil+)))
             (o2 (progn (reserve bump 4096) (allocate-raw-object bump (vector +raw-nil+))))
             (spec (barrier-fast-spec pb))
             (opt (lower-barrier-fast-spec spec))
             (non-params (remove :param (ir-graph-live-nodes opt) :key #'ir-node-op))
             (l0 (compile-ir-function opt)))
        (check (eq (getf spec :kind) :pte-dirty-page))
        ;; Pure Tier-0: ONLY :raw-store remains! Zero software barrier instructions!
        (check (= 1 (length non-params)))
        (check (eq :raw-store (ir-node-op (first non-params))))
        (check (verify-lowering-equivalence
                (lambda (m loc val) (mutator-store-reference m loc val))
                l0
                (list (list model (%slot-addr o1) o2) (list model (%slot-addr o2) o1))
                :snapshot-fn (lambda ()
                               (list (mem-u64 vm (%slot-addr o1)) (mem-u64 vm (%slot-addr o2))
                                     (page-dirty-p vm base) (page-dirty-p vm (+ base 4096))))
                :reset-fn (lambda ()
                            (setf (mem-u64 vm (%slot-addr o1)) +raw-nil+
                                  (mem-u64 vm (%slot-addr o2)) +raw-nil+)
                            (clear-dirty-objects pb)))))))
  ;; 3c. Default WRITE-BARRIER (:slow-hook)
  (let* ((mem (make-flat-memory-space 4096 :base 0))
         (dom (%make-domain))
         (model (make-raw-word-model dom mem 0 4096))
         (bump (make-bump-allocator model 0 4096))
         (wb (make-instance 'write-barrier :allocator bump))
         (spec (barrier-fast-spec wb))
         (opt (lower-barrier-fast-spec spec))
         (live (ir-graph-live-nodes opt))
         (log nil)
         (l0 (compile-ir-function
              opt :hooks (list (cons :pre-store (lambda (m l o n) (declare (ignore m)) (push (list :pre l o n) log)))
                               (cons :post-store (lambda (m l o n) (declare (ignore m)) (push (list :post l o n) log))))))
         (o1 (allocate-raw-object bump (vector +raw-nil+))))
    (check (eq (getf spec :kind) :slow-hook))
    (check (find :old-load live :key #'ir-node-op))
    (check (find :raw-store live :key #'ir-node-op))
    (check (verify-lowering-equivalence
            (lambda (m l n)
              (let ((o (load-reference m l)))
                (push (list :pre l o n) log)
                (let ((r (store-reference m l n)))
                  (push (list :post l o n) log) r)))
            l0
            (list (list model (%slot-addr o1) o1))
            :snapshot-fn (lambda () (list (copy-list log) (mem-u64 mem (%slot-addr o1))))
            :reset-fn (lambda () (setf log nil (mem-u64 mem (%slot-addr o1)) +raw-nil+))))))

;;; ---------------------------------------------------------------------------
;;; 4. Real LXR 3-State Coalescing Barrier (:lxr-object-coalescing)
;;; ---------------------------------------------------------------------------
(defun test-real-lxr-barrier ()
  "Real LXR-COALESCING-BARRIER with 3-state SHARED-HOST-BYTE-STRATUM differential check."
  (let* ((mem (make-flat-memory-space (* 2 65536) :base 0))
         (dom (%make-domain))
         (model (make-raw-word-model dom mem 0 (* 2 65536)))
         (immix (make-immix-allocator model 0 (* 2 65536) :block-size 16384 :line-size 256 :grain 16))
         (lb (make-lxr-coalescing-barrier immix)))
    (bind-write-barrier model lb)
    (let* ((o1 (allocate-raw-object immix (vector +raw-nil+ +raw-nil+)))
           (o2 (allocate-raw-object immix (vector +raw-nil+ +raw-nil+)))
           (spec (barrier-fast-spec lb))
           (opt (lower-barrier-fast-spec spec))
           (live (ir-graph-live-nodes opt))
           (slow-calls 0)
           (logged (slot-value lb 'clamsara.lxr::logged-bits))
           (l0 (compile-ir-function
                opt :hooks (list (cons :lxr-snapshot
                                       (lambda (m obj-addr)
                                         (incf slow-calls)
                                         (record-reference-pre-store-with-source
                                          lb m (reference-at m obj-addr) 0 0 0)))))))
      (check (eq (getf spec :kind) :lxr-object-coalescing))
      (check (not (find :old-load live :key #'ir-node-op)))
      (check (find :array-u64-byte-read live :key #'ir-node-op))
      (check (find :raw-store live :key #'ir-node-op))
      (flet ((reset-lxr ()
               (setf slow-calls 0
                     (mem-u64 mem (%slot-addr o1 0)) +raw-nil+
                     (mem-u64 mem (%slot-addr o1 1)) +raw-nil+
                     (mem-u64 mem (%slot-addr o2 0)) +raw-nil+
                     (slot-value lb 'clamsara.lxr::mod-count) 0
                     (slot-value lb 'clamsara.lxr::dec-count) 0
                     (aref (slot-value lb 'clamsara.lxr::stats) 0) 0
                     (aref (slot-value lb 'clamsara.lxr::stats) 1) 0)
               (%reset-shared-stratum logged))
             (snap-lxr ()
               (list (mem-u64 mem (%slot-addr o1 0)) (mem-u64 mem (%slot-addr o1 1))
                     (mem-u64 mem (%slot-addr o2 0))
                     (lxr-barrier-snapshots lb)
                     (stratum-ref logged (indexer-address->index (allocator-indexer immix) (logandc2 o1 7)))
                     (stratum-ref logged (indexer-address->index (allocator-indexer immix) (logandc2 o2 7))))))
        ;; Multi-store sequence: 1st store on o1 logs (state 0->2), 2nd store on o1 coalesces (0 slow calls!),
        ;; 3rd store on o2 logs o2!
        (check (verify-lowering-equivalence
                (lambda ()
                  (list (mutator-store-field model o1 8 o2)
                        (mutator-store-field model o1 16 o2)
                        (mutator-store-field model o2 8 o1)))
                (lambda ()
                  (list (funcall l0 model (%slot-addr o1 0) (logandc2 o1 7) o2)
                        (funcall l0 model (%slot-addr o1 1) (logandc2 o1 7) o2)
                        (funcall l0 model (%slot-addr o2 0) (logandc2 o2 7) o1)))
                '(())
                :snapshot-fn #'snap-lxr :reset-fn #'reset-lxr))
        ;; Verify fast path coalesced the 2nd store on o1: ONLY 2 slow calls (o1 + o2), NOT 3!
        (check (= 2 slow-calls))))))

;;; ---------------------------------------------------------------------------
;;; 5. Real C4 LVB (:c4-lvb-colored-ptr) & Write Guard (:c4-relocate-write-guard)
;;; ---------------------------------------------------------------------------
(defun test-real-c4-barriers ()
  "Real C4-LVB-BARRIER (1-check fast path + self-heal) & C4-WRITE-BARRIER differential check."
  (let* ((mem (make-flat-memory-space (* 8 4096) :base 0))
         (dom (make-scoped-protection-domain))
         (model (make-colored-raw-word-model dom mem 0 (* 8 4096)))
         (rspace (make-region-space model 0 (* 8 4096) :region-size 4096 :card-size 256 :grain 16))
         (lvb (make-c4-lvb-barrier rspace))
         (cwb (make-c4-write-barrier rspace)))
    (bind-read-barrier model lvb)
    (bind-write-barrier model cwb)
    (let* ((c4 (make-c4-collector rspace lvb))
           (a1 (progn (setf (barrier-collector cwb) c4) (c4-reserve c4 32)))
           (a2 (c4-reserve c4 32))
           (o1 (format-raw-object model a1 2)) (o2 (format-raw-object model a2 1))
           (good (c4-good-color c4))
           (bad (if (= good +c4-color-marked0+) +c4-color-marked1+ +c4-color-marked0+))
           (good-ref (with-reference-color model o2 good))
           (bad-ref (with-reference-color model o2 bad))
           (lvb-spec (barrier-fast-spec lvb))
           (lvb-opt (lower-barrier-fast-spec lvb-spec))
           (heal-calls 0)
           (l0-read (compile-ir-function
                     lvb-opt :hooks (list (cons :c4-lvb-heal
                                                (lambda (m loc raw)
                                                  (declare (ignore raw))
                                                  (incf heal-calls)
                                                  (mutator-load-reference m loc))))))
           (wb-spec (barrier-fast-spec cwb))
           (wb-opt (lower-barrier-fast-spec wb-spec))
           (l0-write (compile-ir-function
                      wb-opt :hooks (list (cons :c4-write-guard
                                                (lambda (m loc) (barrier-pre-admit cwb m loc)))))))
      (check (eq (getf lvb-spec :kind) :c4-lvb-colored-ptr))
      (check (find :ref-color (ir-graph-live-nodes lvb-opt) :key #'ir-node-op))
      (check (find :if-hook (ir-graph-live-nodes lvb-opt) :key #'ir-node-op))
      ;; Fast path: immediate + good-colored pointer => 0 heal calls!
      (setf (mem-u64 mem (%slot-addr o1 0)) +raw-nil+
            (mem-u64 mem (%slot-addr o1 1)) good-ref)
      (check (verify-lowering-equivalence
              (lambda (m loc) (mutator-load-reference m loc)) l0-read
              (list (list model (%slot-addr o1 0)) (list model (%slot-addr o1 1)))
              :snapshot-fn (lambda () (list (mem-u64 mem (%slot-addr o1 0))
                                            (mem-u64 mem (%slot-addr o1 1))))))
      (check (= 0 heal-calls))
      ;; Slow path: bad-colored pointer heals to good color!
      (check (verify-lowering-equivalence
              (lambda (m loc) (mutator-load-reference m loc)) l0-read
              (list (list model (%slot-addr o1 1)))
              :snapshot-fn (lambda () (mem-u64 mem (%slot-addr o1 1)))
              :reset-fn (lambda () (setf (mem-u64 mem (%slot-addr o1 1)) bad-ref))))
      (check (= 1 heal-calls))
      ;; C4 write guard (:c4-relocate-write-guard)
      (check (eq (getf wb-spec :kind) :c4-relocate-write-guard))
      (check (not (find :old-load (ir-graph-live-nodes wb-opt) :key #'ir-node-op)))
      (check (find :raw-store (ir-graph-live-nodes wb-opt) :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (m loc val) (mutator-store-reference m loc val)) l0-write
              (list (list model (%slot-addr o1 0) good-ref))
              :snapshot-fn (lambda () (mem-u64 mem (%slot-addr o1 0)))
              :reset-fn (lambda () (setf (mem-u64 mem (%slot-addr o1 0)) +raw-nil+)))))))

;;; ---------------------------------------------------------------------------
;;; 6. Real Claimore v2 Write & Read Barriers
;;; ---------------------------------------------------------------------------
(defun test-real-claimore-barriers ()
  "Real CLAIMORE-BARRIER & CLAIMORE-READ-BARRIER differential checks."
  (let* ((mem (make-flat-memory-space (* 16 4096) :base 0))
         (dom (make-scoped-protection-domain))
         (model (make-raw-word-model dom mem 0 (* 16 4096)))
         (cspace (make-claimore-space model 0 (* 16 4096) :block-size 4096 :grain 16))
         (cwb (make-claimore-barrier cspace))
         (crb (make-claimore-read-barrier cspace mem)))
    (bind-write-barrier model cwb)
    (bind-read-barrier model crb)
    (let* ((clm (make-claimore-collector cspace cwb))
           (nurs (claimore-register-nursery clm :n0))
           (a1 (claimore-reserve clm nurs 32)) (a2 (claimore-reserve clm nurs 32))
           (o1 (format-raw-object model a1 2)) (o2 (format-raw-object model a2 1))
           (wb-spec (barrier-fast-spec cwb)) (wb-opt (lower-barrier-fast-spec wb-spec))
           (rb-spec (barrier-fast-spec crb)) (rb-opt (lower-barrier-fast-spec rb-spec))
           (l0-wb (compile-ir-function
                   wb-opt :hooks (list (cons :claimore-pre-store
                                             (lambda (m l o n) (record-reference-pre-store cwb m l o n)))
                                       (cons :claimore-post-store
                                             (lambda (m l o n sb same)
                                               (declare (ignore sb same))
                                               (record-reference-post-store cwb m l o n))))))
           (heal-calls 0)
           (l0-rb (compile-ir-function
                   rb-opt :hooks (list (cons :claimore-heal
                                             (lambda (m l raw)
                                               (declare (ignore raw))
                                               (incf heal-calls)
                                               (mutator-load-reference m l)))))))
      ;; Claimore write barrier preserves :old-load (needed for RC decrement!) & emits chi
      (check (eq (getf wb-spec :kind) :claimore-points-to-3level-rc))
      (check (find :old-load (ir-graph-live-nodes wb-opt) :key #'ir-node-op))
      (check (find :raw-store (ir-graph-live-nodes wb-opt) :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (m l v) (mutator-store-reference m l v)) l0-wb
              (list (list model (%slot-addr o1 0) o2) (list model (%slot-addr o1 0) +raw-nil+))
              :snapshot-fn (lambda () (list (mem-u64 mem (%slot-addr o1 0))
                                            (stratum-ref (claimore-space-block-rc cspace) 0)))
              :reset-fn (lambda () (setf (mem-u64 mem (%slot-addr o1 0)) +raw-nil+))))
      ;; Claimore read barrier: immediate skips heal hook (0 calls), pointer heals forwarded target!
      (check (eq (getf rb-spec :kind) :claimore-healing-read-barrier))
      (setf (mem-u64 mem (%slot-addr o1 1)) +raw-nil+)
      (check (verify-lowering-equivalence
              (lambda (m l) (mutator-load-reference m l)) l0-rb
              (list (list model (%slot-addr o1 1)))))
      (check (= 0 heal-calls))
      ;; Forward o2 -> a3 and verify CAS-heal matches Level-1!
      (let* ((a3 (claimore-reserve clm nurs 32))
             (o3 (format-raw-object model a3 1)))
        (try-install-forwarding model o2 (logandc2 o3 7))
        (check (verify-lowering-equivalence
                (lambda (m l) (mutator-load-reference m l)) l0-rb
                (list (list model (%slot-addr o1 1)))
                :snapshot-fn (lambda () (mem-u64 mem (%slot-addr o1 1)))
                :reset-fn (lambda () (setf (mem-u64 mem (%slot-addr o1 1)) o2))))
        (check (= 1 heal-calls))))))

;;; ---------------------------------------------------------------------------
;;; 7. Real G1, Iso Strong DLG+G1, and DLG-r+G1 Barriers
;;; ---------------------------------------------------------------------------
(defun test-real-g1-iso-and-dlgr-barriers ()
  "Real G1-BARRIER, ISO-G1-BARRIER (Strong DLG preserved!), and ISO-DLG-R-G1-BARRIER checks."
  ;; 7a. Real G1-BARRIER (SATB off -> old-load elided; SATB on -> old-load kept; dirty-cards evaporated!)
  (let* ((mem (make-flat-memory-space (* 8 4096) :base 0))
         (dom (%make-domain))
         (model (make-raw-word-model dom mem 0 (* 8 4096)))
         (rspace (make-region-space model 0 (* 8 4096) :region-size 4096 :card-size 256 :grain 16))
         (gb (make-g1-barrier rspace))
         (r0 (acquire-free-region rspace :old))
         (r1 (acquire-free-region rspace :old))
         (a0 (region-reserve rspace r0 32)) (a0b (region-reserve rspace r0 32))
         (a1 (region-reserve rspace r1 32))
         (o0 (format-raw-object model a0 2)) (o0b (format-raw-object model a0b 1))
         (o1 (format-raw-object model a1 1)))
    (bind-write-barrier model gb)
    ;; SATB OFF
    (let* ((spec-off (barrier-fast-spec gb))
           (opt-off (lower-barrier-fast-spec spec-off))
           (live-off (ir-graph-live-nodes opt-off))
           (card-calls 0)
           (l0-off (compile-ir-function
                    opt-off :hooks (list (cons :card-dirty
                                               (lambda (m l n cidx)
                                                 (declare (ignore cidx))
                                                 (incf card-calls)
                                                 (record-reference-post-store gb m l 0 n)))))))
      (check (not (find :old-load live-off :key #'ir-node-op)))
      (check (find :raw-store live-off :key #'ir-node-op))
      (check (find :array-u64-byte-read live-off :key #'ir-node-op))
      (flet ((reset-g1 ()
               (setf card-calls 0
                     (mem-u64 mem (%slot-addr o0 0)) +raw-nil+
                     (mem-u64 mem (%slot-addr o0 1)) +raw-nil+
                     (g1-barrier-dirty-queue-count gb) 0)
               (%reset-shared-stratum (g1-barrier-dirty-cards gb)))
             (snap-g1 ()
               (list (mem-u64 mem (%slot-addr o0 0)) (mem-u64 mem (%slot-addr o0 1))
                     (g1-barrier-dirty-queue-count gb)
                     (stratum-ref (g1-barrier-dirty-cards gb) (card-index-of rspace (%slot-addr o0 0))))))
        ;; Sequence: same-region (0 card calls), immediate nil (0), cross-region (1 call -> card=1),
        ;; repeat cross-region on same already-dirty card (0 calls via evaporated byte-read fast path!)
        (check (verify-lowering-equivalence
                (lambda ()
                  (list (mutator-store-reference model (%slot-addr o0 0) o0b)
                        (mutator-store-reference model (%slot-addr o0 1) +raw-nil+)
                        (mutator-store-reference model (%slot-addr o0 0) o1)
                        (mutator-store-reference model (%slot-addr o0 1) o1)))
                (lambda ()
                  (list (funcall l0-off model (%slot-addr o0 0) o0b)
                        (funcall l0-off model (%slot-addr o0 1) +raw-nil+)
                        (funcall l0-off model (%slot-addr o0 0) o1)
                        (funcall l0-off model (%slot-addr o0 1) o1)))
                '(()) :snapshot-fn #'snap-g1 :reset-fn #'reset-g1))
        (check (= 1 card-calls))))
    ;; SATB ON -> :old-load MUST be preserved!
    (setf (g1-barrier-marking-active-p gb) t
          (region-tams r0) (region-limit r0))
    (let* ((spec-on (barrier-fast-spec gb))
           (opt-on (lower-barrier-fast-spec spec-on))
           (l0-on (compile-ir-function
                   opt-on :hooks (list (cons :satb-enqueue
                                             (lambda (m l o)
                                               (declare (ignore l))
                                               (multiple-value-bind (oa op) (reference-address m o)
                                                 (when (and op (< oa (region-tams (region-of rspace oa))))
                                                   (satb-record (g1-barrier-satb-buffer gb) oa)))))
                                       (cons :card-dirty
                                             (lambda (m l n c) (declare (ignore c))
                                               (g1-log-cross-region-card gb m l n)))))))
      (check (find :old-load (ir-graph-live-nodes opt-on) :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (m l v) (mutator-store-reference m l v)) l0-on
              (list (list model (%slot-addr o0 0) o1))
              :snapshot-fn (lambda () (list (mem-u64 mem (%slot-addr o0 0)) (g1-barrier-satb-count gb)))
              :reset-fn (lambda ()
                          (setf (mem-u64 mem (%slot-addr o0 0)) o0b
                                (g1-barrier-dirty-queue-count gb) 0)
                          (flush-satb-buffer (g1-barrier-satb-buffer gb) (lambda (w) (declare (ignore w))))
                          (%reset-shared-stratum (g1-barrier-dirty-cards gb)))))))
  ;; 7b. Real ISO-G1-BARRIER (:iso-strong-dlg-g1 — Strong DLG publication preserved pre-chi!)
  (let* ((mem (make-flat-memory-space (* 8 4096) :base 0))
         (dom (make-scoped-protection-domain))
         (model (make-raw-word-model dom mem 0 (* 8 4096)))
         (rspace (make-region-space model 0 (* 8 4096) :region-size 4096 :card-size 256 :grain 16))
         (ib (make-iso-g1-barrier rspace))
         (r-pub (acquire-free-region rspace :old))
         (r-loc (acquire-free-region rspace :local :owner-actor :a1))
         (ap (region-reserve rspace r-pub 32)) (al (region-reserve rspace r-loc 32))
         (opub (format-raw-object model ap 1)) (oloc (format-raw-object model al 1)))
    (bind-write-barrier model ib)
    (let* ((spec (barrier-fast-spec ib))
           (opt (lower-barrier-fast-spec spec))
           (live (ir-graph-live-nodes opt))
           (l0 (compile-ir-function
                opt :hooks (list (cons :iso-strong-dlg-publish
                                       (lambda (m l v) (record-reference-pre-store ib m l +raw-nil+ v)))
                                 (cons :card-dirty
                                       (lambda (m l v c) (declare (ignore c))
                                         (record-reference-post-store ib m l +raw-nil+ v)))))))
      (check (eq (getf spec :kind) :iso-strong-dlg-g1))
      (check (find :iso-strong-dlg-publish live :key (lambda (n) (getf (ir-node-attrs n) :hook))))
      (check (find :raw-store live :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (m l v) (mutator-store-reference m l v)) l0
              (list (list model (%slot-addr opub) oloc))
              :snapshot-fn (lambda () (list (mem-u64 mem (%slot-addr opub))
                                            (region-object-public-p rspace al)
                                            (g1-barrier-dirty-queue-count ib)))
              :reset-fn (lambda ()
                          (setf (mem-u64 mem (%slot-addr opub)) +raw-nil+
                                (g1-barrier-dirty-queue-count ib) 0)
                          (region-clear-public-bits r-loc)
                          (%reset-shared-stratum (g1-barrier-dirty-cards ib)))))))
  ;; 7c. Real ISO-DLG-R-G1-BARRIER (:iso-dlg-r-g1 — lazy guarded stand-in publication!)
  (let* ((mem (make-flat-memory-space (* 8 4096) :base 0))
         (dom (make-scoped-protection-domain))
         (model (make-colored-raw-word-model dom mem 0 (* 8 4096)))
         (rspace (make-region-space model 0 (* 8 4096) :region-size 4096 :card-size 256 :grain 16))
         (roots (make-dlg-r-published-roots :capacity 64 :guard-color 1))
         (db (make-iso-dlg-r-g1-barrier rspace roots))
         (r-pub (acquire-free-region rspace :old))
         (r-loc (acquire-free-region rspace :local :owner-actor :a1))
         (ap (region-reserve rspace r-pub 32)) (al (region-reserve rspace r-loc 32))
         (opub (format-raw-object model ap 1)) (oloc (format-raw-object model al 1)))
    (bind-write-barrier model db)
    (let* ((spec (barrier-fast-spec db))
           (opt (lower-barrier-fast-spec spec))
           (l0 (compile-ir-function
                opt :hooks (list (cons :dlg-r-pre-admit (lambda (m l) (barrier-pre-admit db m l)))
                                 (cons :dlg-r-transform
                                       (lambda (m l v) (values (barrier-transform-store-value db m l +raw-nil+ v))))
                                 (cons :card-dirty
                                       (lambda (m l v c) (declare (ignore m l v c)) nil))
                                 (cons :dlg-r-post-store
                                       (lambda (m l v tok)
                                         (declare (ignore tok))
                                         (record-reference-post-store db m l +raw-nil+ v)))))))
      (check (eq (getf spec :kind) :iso-dlg-r-g1))
      (check (find :raw-store (ir-graph-live-nodes opt) :key #'ir-node-op))
      (check (verify-lowering-equivalence
              (lambda (m l v) (mutator-store-reference m l v)) l0
              (list (list model (%slot-addr opub) oloc))
              :snapshot-fn (lambda () (list (mem-u64 mem (%slot-addr opub))
                                            (reference-color model (mem-u64 mem (%slot-addr opub)))
                                            (dlg-r-published-count roots)
                                            (aref (slot-value roots 'clamsara.iso::pub-words) 0)))
              :reset-fn (lambda ()
                          (setf (mem-u64 mem (%slot-addr opub)) +raw-nil+
                                (g1-barrier-dirty-queue-count db) 0)
                          (dlg-r-unregister-location roots (%slot-addr opub))
                          (%reset-shared-stratum (g1-barrier-dirty-cards db))))))))

(defun run ()
  (let ((*checks* 0))
    (test-pte-evaporation-to-zero-ops)
    (test-va-card-write-and-gvn-fusion)
    (test-all-backings-cas-and-hygiene)
    (test-open-clos-extensibility)
    (test-real-va-card-and-pte-and-slow-hook)
    (test-real-lxr-barrier)
    (test-real-c4-barriers)
    (test-real-g1-iso-and-dlgr-barriers)
    (report "Clamsara Reflective Lowering & Real-Collector Differential Validation")))
