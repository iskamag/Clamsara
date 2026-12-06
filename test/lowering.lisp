(defpackage #:clamsara.lowering-tests
  (:use #:cl #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.lowering #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.lowering-tests)

(defun test-pte-evaporation-to-zero-ops ()
  "Tier-0 PTE dirty stratum writes evaporate completely to 0 instructions!"
  (let* ((vm (make-simulated-memory-space :page-size 4096))
         (base #x10000)
         (limit #x20000))
    (reserve-va-range vm base (- limit base))
    (commit-pages vm base (- limit base) :protection :rw)
    (let* ((pte (make-pte-dirty-stratum vm base limit))
           (idx (make-shift-indexer base limit 4096))
           (spatial (make-spatial-stratum idx pte))
           (g (make-ir-graph :pte-card-write '(addr)))
           (p-addr (ir-param g 'addr))
           (c-one (ir-const g 1)))
      (ir-stratum-set g (stratum-backing-descriptor spatial) p-addr c-one)
      (multiple-value-bind (opt log) (run-lowering-pipeline g)
        (declare (ignore log))
        ;; Only the :param node remains live! Every indexing & write node vanished!
        (let ((non-params (remove :param (ir-graph-live-nodes opt) :key #'ir-node-op)))
          (check (null non-params)))))))

(defun test-va-card-write-differential ()
  "Level-0 lowered VA card-table write matches Level-1 spatial-stratum bit-for-bit!"
  (let* ((mem (make-flat-memory-space 65536 :base 0))
         (heap-base 0)
         (heap-limit 32768)
         (card-base 32768)
         (idx (make-shift-indexer heap-base heap-limit 256))
         (cards (make-va-byte-stratum mem card-base (indexer-granule-count idx) :shared-p t))
         (spatial (make-spatial-stratum idx cards))
         (g (make-ir-graph :va-card-write '(addr)))
         (p-addr (ir-param g 'addr))
         (c-one (ir-const g 1))
         (res (ir-stratum-atomic-or g (stratum-backing-descriptor spatial) p-addr c-one)))
    (ir-set-result g res)
    (multiple-value-bind (opt log) (run-lowering-pipeline g)
      (declare (ignore log))
      ;; Verify evaporated to raw :mem-atomic-or-u8 (no :stratum-atomic-or or :indexer-index left!)
      (check (not (find :stratum-atomic-or (ir-graph-live-nodes opt) :key #'ir-node-op)))
      (check (not (find :indexer-index (ir-graph-live-nodes opt) :key #'ir-node-op)))
      (check (find :mem-atomic-or-u8 (ir-graph-live-nodes opt) :key #'ir-node-op))
      (let* ((l0 (compile-ir-function opt))
             (l1 (lambda (addr) (spatial-atomic-or spatial addr 1)))
             (cases (list (list 0) (list 255) (list 256) (list 4096) (list 32752)))
             (snapshot (lambda ()
                         (loop for i below 128 collect (mem-u8 mem (+ card-base i)))))
             (reset (lambda () (mem-zero mem card-base 128))))
        (check (verify-lowering-equivalence l1 l0 cases
                                            :snapshot-fn snapshot :reset-fn reset))))))

(defun test-gvn-barrier-fusion-and-old-load-elision ()
  "Composing two barrier rules that share same-granule-p + region-index fuses via GVN
and elides unused speculative :old-load!"
  (let* ((region-idx (make-shift-indexer 0 65536 4096))
         (card-idx (make-shift-indexer 0 65536 256))
         (cards (make-host-byte-stratum (indexer-granule-count card-idx)))
         (spatial-cards (make-spatial-stratum card-idx cards))
         (g (make-ir-graph :fused-write-barrier '(model loc src-addr dst-addr)))
         (p-model (ir-param g 'model))
         (p-loc (ir-param g 'loc))
         (p-src (ir-param g 'src-addr))
         (p-dst (ir-param g 'dst-addr))
         ;; Speculative old-load: nobody consumes it -> MUST be elided!
         (old-id (ir-old-load g p-model p-loc))
         ;; Barrier A checks same-granule-p(src, dst) and computes card index
         (same-a (ir-same-granule-p g (indexer-descriptor region-idx) p-src p-dst))
         (diff-a (ir-op g :not (list same-a)))
         ;; Barrier B redundantly checks same-granule-p(src, dst) -> GVN MUST merge!
         (same-b (ir-same-granule-p g (indexer-descriptor region-idx) p-src p-dst))
         (diff-b (ir-op g :not (list same-b)))
         (c-one (ir-const g 1))
         ;; False guard -> MUST be elided completely!
         (c-nil (ir-const g nil)))
    (declare (ignore old-id))
    (ir-guard-effect g c-nil :never-called (list p-src))
    (ir-guard-effect g diff-a :hook-a (list p-src p-dst))
    (ir-guard-effect g diff-b :hook-b (list p-src p-dst))
    (ir-stratum-set g (stratum-backing-descriptor spatial-cards) p-src c-one)
    (multiple-value-bind (opt log) (run-lowering-pipeline g)
      (declare (ignore log))
      (let ((live (ir-graph-live-nodes opt)))
        ;; Unused speculative old-load vanished!
        (check (not (find :old-load live :key #'ir-node-op)))
        ;; Constant-NIL guard vanished!
        (check (= 2 (count :when-guard live :key #'ir-node-op)))
        ;; GVN collapsed the duplicate :logxor and :not across barriers A & B to 1 each!
        (check (= 1 (count :logxor live :key #'ir-node-op)))
        (check (= 1 (count :not live :key #'ir-node-op)))
        ;; Verify differential execution of fused Level-0 vs un-fused Level-1!
        (let* ((events nil)
               (hooks (list (cons :hook-a (lambda (s d) (push (list :a s d) events)))
                            (cons :hook-b (lambda (s d) (push (list :b s d) events)))))
               (l0 (compile-ir-function opt :hooks hooks))
               (l1 (lambda (m l s d)
                     (declare (ignore m l))
                     (unless (same-granule-p region-idx s d)
                       (push (list :a s d) events)
                       (push (list :b s d) events))
                     (setf (spatial-ref spatial-cards s) 1)
                     (values)))
               (cases '((nil nil 100 200)       ; same 4KB region -> hooks skipped, card 0 dirtied
                        (nil nil 100 5000)      ; cross region -> both hooks fired, card 0 dirtied
                        (nil nil 8192 16384)))  ; cross region -> card 32 dirtied
               (snap (lambda ()
                       (list (copy-list events)
                             (loop for i below 256 when (plusp (stratum-ref cards i)) collect i))))
               (reset (lambda ()
                        (setf events nil)
                        (stratum-clear cards))))
          (check (verify-lowering-equivalence l1 l0 cases :snapshot-fn snap :reset-fn reset)))))))

(defun run ()
  (let ((*checks* 0))
    (test-pte-evaporation-to-zero-ops)
    (test-va-card-write-differential)
    (test-gvn-barrier-fusion-and-old-load-elision)
    (report "Clamsara Reflective Lowering & Differential Validation")))
