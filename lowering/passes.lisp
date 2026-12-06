(in-package #:clamsara.lowering)

;;; ---------------------------------------------------------------------------
;;; CLOS Lowering Passes:
;;;   1. STRATUM-EVAPORATION-PASS  -- Expands Indexers & Strata from Level-1
;;;      descriptors into raw shifts, loads/stores, or :NOP (Tier-0 PTE!).
;;;   2. GVN-CSE-PASS              -- Deduplicates pure nodes across fused
;;;      barriers (single ref-address / loc-address / region-shift / XOR!).
;;;   3. DEAD-OP-ELISION-PASS      -- Removes :NOP, false guards, unused
;;;      speculative :OLD-LOAD, and dead pure computations while respecting chi.
;;; ---------------------------------------------------------------------------

(defclass lowering-pass () ())

(defgeneric run-lowering-pass (pass graph)
  (:documentation "Transform GRAPH in place or copy, returning (VALUES new-graph stats-plist)."))

(defun %replace-input-id (nodes old-id new-id)
  (dolist (n nodes)
    (setf (ir-node-inputs n)
          (mapcar (lambda (inp) (if (eql inp old-id) new-id inp))
                  (ir-node-inputs n)))))

(defun %insert-nodes-before (graph target-node new-nodes)
  "Insert NEW-NODES immediately before TARGET-NODE in GRAPH's node list."
  (let ((nodes (ir-graph-nodes graph)))
    (if (eq (first nodes) target-node)
        (setf (ir-graph-nodes graph) (append new-nodes nodes))
        (let ((prev (loop for cell on nodes
                          when (eq (second cell) target-node)
                          return cell)))
          (unless prev (error "Target IR node not found in graph"))
          (setf (cdr prev) (append new-nodes (cdr prev)))))))

(defun %alloc-node (graph op inputs &key attrs reads writes chi-p)
  (let ((id (ir-graph-next-id graph)))
    (incf (ir-graph-next-id graph))
    (make-ir-node :id id :op op :inputs inputs :attrs attrs
                  :reads reads :writes writes :chi-p (not (null chi-p)))))

(defun %const-value (graph id)
  (let ((n (ir-find-node graph id)))
    (if (and n (eq (ir-node-op n) :const))
        (values (getf (ir-node-attrs n) :value) t)
        (values nil nil))))

;;; ---------------------------------------------------------------------------
;;; Pass 1: Stratum & Indexer Evaporation
;;; ---------------------------------------------------------------------------
(defclass stratum-evaporation-pass (lowering-pass) ())

(defun %evaporate-indexer-index (graph node desc addr-id)
  (case (getf desc :kind)
    (:shift
     (let* ((base (getf desc :base))
            (shift (getf desc :shift))
            (n-base (%alloc-node graph :const nil :attrs (list :value base)))
            (n-diff (%alloc-node graph :sub (list addr-id (ir-node-id n-base))))
            (n-sh (%alloc-node graph :const nil :attrs (list :value (- shift)))))
       (%insert-nodes-before graph node (list n-base n-diff n-sh))
       (setf (ir-node-op node) :ash
             (ir-node-inputs node) (list (ir-node-id n-diff) (ir-node-id n-sh))
             (ir-node-attrs node) nil)
       t))
    (:stride
     (let* ((base (getf desc :base))
            (stride (getf desc :stride))
            (n-base (%alloc-node graph :const nil :attrs (list :value base)))
            (n-diff (%alloc-node graph :sub (list addr-id (ir-node-id n-base))))
            (n-st (%alloc-node graph :const nil :attrs (list :value stride))))
       (%insert-nodes-before graph node (list n-base n-diff n-st))
       (setf (ir-node-op node) :truncate
             (ir-node-inputs node) (list (ir-node-id n-diff) (ir-node-id n-st))
             (ir-node-attrs node) nil)
       t))
    (otherwise
     (when (getf desc :indexer)
       (setf (ir-node-op node) :indexer-index-call
             (ir-node-attrs node) (list :indexer (getf desc :indexer)))
       t))))

(defun %evaporate-same-granule (graph node desc a-id b-id)
  (cond
    ((eq (getf desc :kind) :shift)
     (let* ((base (getf desc :base))
            (limit (getf desc :limit))
            (inv (getf desc :invert-mask))
            (n-base (%alloc-node graph :const nil :attrs (list :value base)))
            (n-limit (%alloc-node graph :const nil :attrs (list :value limit)))
            (n-a-ge (%alloc-node graph :le (list (ir-node-id n-base) a-id)))
            (n-a-lt (%alloc-node graph :lt (list a-id (ir-node-id n-limit))))
            (n-b-ge (%alloc-node graph :le (list (ir-node-id n-base) b-id)))
            (n-b-lt (%alloc-node graph :lt (list b-id (ir-node-id n-limit))))
            (n-da (%alloc-node graph :sub (list a-id (ir-node-id n-base))))
            (n-db (%alloc-node graph :sub (list b-id (ir-node-id n-base))))
            (n-xor (%alloc-node graph :logxor (list (ir-node-id n-da) (ir-node-id n-db))))
            (n-inv (%alloc-node graph :const nil :attrs (list :value inv)))
            (n-and (%alloc-node graph :logand (list (ir-node-id n-xor) (ir-node-id n-inv))))
            (n-zero (%alloc-node graph :zerop (list (ir-node-id n-and)))))
       (%insert-nodes-before graph node
                             (list n-base n-limit n-a-ge n-a-lt n-b-ge n-b-lt
                                   n-da n-db n-xor n-inv n-and n-zero))
       (setf (ir-node-op node) :and
             (ir-node-inputs node) (list (ir-node-id n-a-ge) (ir-node-id n-a-lt)
                                         (ir-node-id n-b-ge) (ir-node-id n-b-lt)
                                         (ir-node-id n-zero))
             (ir-node-attrs node) nil)
       t))
    ((getf desc :indexer)
     (setf (ir-node-op node) :same-granule-call
           (ir-node-attrs node) (list :indexer (getf desc :indexer)))
     t)
    (t nil)))

(defun %evaporate-stratum-op (graph node)
  (let* ((op (ir-node-op node))
         (desc (getf (ir-node-attrs node) :descriptor))
         (kind (getf desc :kind)))
    ;; Spatial wrapper: insert indexer-index then replace descriptor with inner storage!
    (when (eq kind :spatial)
      (let* ((idx-desc (getf desc :indexer))
             (st-desc (getf desc :storage))
             (addr-id (first (ir-node-inputs node)))
             (n-idx (%alloc-node graph :indexer-index (list addr-id)
                                 :attrs (list :descriptor idx-desc))))
        (%insert-nodes-before graph node (list n-idx))
        (setf (first (ir-node-inputs node)) (ir-node-id n-idx)
              (ir-node-attrs node) (list :descriptor st-desc))
        (%evaporate-indexer-index graph n-idx idx-desc addr-id)
        (setf desc st-desc
              kind (getf desc :kind))))
    (cond
      ;; Tier-0 hardware PTE dirty write: setting non-zero evaporates completely (0 instructions!);
      ;; clearing 0 or dynamic value invokes clear-page-dirty when 0.
      ((and (eq kind :hardware-pte-dirty) (eq op :stratum-set))
       (let ((key-id (first (ir-node-inputs node)))
             (val-id (second (ir-node-inputs node))))
         (multiple-value-bind (cval ok) (%const-value graph val-id)
           (if (and ok (integerp cval) (not (zerop cval)))
               (setf (ir-node-op node) :const
                     (ir-node-inputs node) nil
                     (ir-node-attrs node) (list :value 1 :evaporated :hardware-pte-dirty)
                     (ir-node-reads node) nil
                     (ir-node-writes node) nil)
               (let* ((n-sh (%alloc-node graph :const nil :attrs (list :value (getf desc :page-shift))))
                      (n-off (%alloc-node graph :ash (list key-id (ir-node-id n-sh))))
                      (n-base (%alloc-node graph :const nil :attrs (list :value (getf desc :base))))
                      (n-addr (%alloc-node graph :add (list (ir-node-id n-base) (ir-node-id n-off)))))
                 (%insert-nodes-before graph node (list n-sh n-off n-base n-addr))
                 (setf (ir-node-op node) :pte-dirty-set
                       (ir-node-inputs node) (list (ir-node-id n-addr) val-id)
                       (ir-node-attrs node) (list :space (getf desc :space))))))
         t))
      ;; Tier-0 hardware PTE dirty read / atomic-or -> direct page-dirty-p (elided if result unused!)
      ((and (eq kind :hardware-pte-dirty) (member op '(:stratum-ref :stratum-atomic-or)))
       (let* ((key-id (first (ir-node-inputs node)))
              (n-sh (%alloc-node graph :const nil :attrs (list :value (getf desc :page-shift))))
              (n-off (%alloc-node graph :ash (list key-id (ir-node-id n-sh))))
              (n-base (%alloc-node graph :const nil :attrs (list :value (getf desc :base))))
              (n-addr (%alloc-node graph :add (list (ir-node-id n-base) (ir-node-id n-off)))))
         (%insert-nodes-before graph node (list n-sh n-off n-base n-addr))
         (setf (ir-node-op node) :pte-dirty-p
               (ir-node-inputs node) (list (ir-node-id n-addr))
               (ir-node-attrs node) (list :space (getf desc :space))
               (ir-node-writes node) nil)
         t))
      ;; VA Byte Plane
      ((and (eq kind :va-byte-plane) (member op '(:stratum-set :stratum-atomic-or)))
       (let* ((key-id (first (ir-node-inputs node)))
              (val-id (second (ir-node-inputs node)))
              (n-tbase (%alloc-node graph :const nil :attrs (list :value (getf desc :table-base))))
              (n-addr (%alloc-node graph :add (list (ir-node-id n-tbase) key-id))))
         (%insert-nodes-before graph node (list n-tbase n-addr))
         (setf (ir-node-op node) (cond
                                   ((eq op :stratum-atomic-or) :mem-atomic-or-u8)
                                   ((getf desc :shared-p) :mem-atomic-u8-write)
                                   (t :mem-u8-write))
               (ir-node-inputs node) (list (ir-node-id n-addr) val-id)
               (ir-node-attrs node) (list :space (getf desc :space)))
         t))
      ((and (eq kind :va-byte-plane) (eq op :stratum-ref))
       (let* ((key-id (first (ir-node-inputs node)))
              (n-tbase (%alloc-node graph :const nil :attrs (list :value (getf desc :table-base))))
              (n-addr (%alloc-node graph :add (list (ir-node-id n-tbase) key-id))))
         (%insert-nodes-before graph node (list n-tbase n-addr))
         (setf (ir-node-op node) :mem-u8-read
               (ir-node-inputs node) (list (ir-node-id n-addr))
               (ir-node-attrs node) (list :space (getf desc :space)))
         t))
      ;; Host Byte Array (private)
      ((and (eq kind :host-byte-array) (eq op :stratum-set))
       (setf (ir-node-op node) :array-u8-write
             (ir-node-attrs node) (list :array (getf desc :bytes)))
       t)
      ((and (eq kind :host-byte-array) (eq op :stratum-atomic-or))
       (setf (ir-node-op node) :array-u8-or
             (ir-node-attrs node) (list :array (getf desc :bytes)))
       t)
      ((and (eq kind :host-byte-array) (eq op :stratum-ref))
       (setf (ir-node-op node) :array-u8-read
             (ir-node-attrs node) (list :array (getf desc :bytes)))
       t)
      ;; Shared Host Byte Stratum (packed u64 words with lock-free CAS!)
      ((and (eq kind :shared-host-byte-words) (eq op :stratum-ref))
       (setf (ir-node-op node) :array-u64-byte-read
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ((and (eq kind :shared-host-byte-words) (eq op :stratum-set))
       (setf (ir-node-op node) :array-u64-byte-write
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ((and (eq kind :shared-host-byte-words) (eq op :stratum-atomic-or))
       (setf (ir-node-op node) :array-u64-byte-atomic-or
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ;; Host Bit Array (direct u64 word bit test / set / atomic-or!)
      ((and (eq kind :host-bit-array) (eq op :stratum-ref))
       (let* ((key-id (first (ir-node-inputs node)))
              (n-m6 (%alloc-node graph :const nil :attrs (list :value -6)))
              (n-widx (%alloc-node graph :ash (list key-id (ir-node-id n-m6))))
              (n-63 (%alloc-node graph :const nil :attrs (list :value 63)))
              (n-bit (%alloc-node graph :logand (list key-id (ir-node-id n-63))))
              (n-word (%alloc-node graph :array-u64-read (list (ir-node-id n-widx))
                                   :attrs (list :array (getf desc :words))
                                   :reads (ir-node-reads node))))
         (%insert-nodes-before graph node (list n-m6 n-widx n-63 n-bit n-word))
         (setf (ir-node-op node) :bit-extract
               (ir-node-inputs node) (list (ir-node-id n-bit) (ir-node-id n-word))
               (ir-node-attrs node) nil
               (ir-node-reads node) nil)
         t))
      ((and (eq kind :host-bit-array) (member op '(:stratum-set :stratum-atomic-or)))
       (let* ((key-id (first (ir-node-inputs node)))
              (val-id (second (ir-node-inputs node)))
              (n-m6 (%alloc-node graph :const nil :attrs (list :value -6)))
              (n-widx (%alloc-node graph :ash (list key-id (ir-node-id n-m6))))
              (n-63 (%alloc-node graph :const nil :attrs (list :value 63)))
              (n-bit (%alloc-node graph :logand (list key-id (ir-node-id n-63)))))
         (%insert-nodes-before graph node (list n-m6 n-widx n-63 n-bit))
         (setf (ir-node-op node) (if (eq op :stratum-atomic-or)
                                     :array-u64-bit-atomic-or
                                     :array-u64-bit-set)
               (ir-node-inputs node) (list (ir-node-id n-widx) (ir-node-id n-bit) val-id)
               (ir-node-attrs node) (list :array (getf desc :words)
                                          :shared-p (getf desc :shared-p)))
         t))
      ;; VA Bit Plane (ref / set / atomic-or returning exact previous bit 0/1!)
      ((and (eq kind :va-bit-plane) (eq op :stratum-ref))
       (let* ((key-id (first (ir-node-inputs node)))
              (n-m6 (%alloc-node graph :const nil :attrs (list :value -6)))
              (n-widx (%alloc-node graph :ash (list key-id (ir-node-id n-m6))))
              (n-3 (%alloc-node graph :const nil :attrs (list :value 3)))
              (n-woff (%alloc-node graph :ash (list (ir-node-id n-widx) (ir-node-id n-3))))
              (n-tbase (%alloc-node graph :const nil :attrs (list :value (getf desc :table-base))))
              (n-waddr (%alloc-node graph :add (list (ir-node-id n-tbase) (ir-node-id n-woff))))
              (n-63 (%alloc-node graph :const nil :attrs (list :value 63)))
              (n-bit (%alloc-node graph :logand (list key-id (ir-node-id n-63))))
              (n-word (%alloc-node graph :mem-u64-read (list (ir-node-id n-waddr))
                                   :attrs (list :space (getf desc :space)
                                                :shared-p (getf desc :shared-p))
                                   :reads (ir-node-reads node))))
         (%insert-nodes-before graph node
                               (list n-m6 n-widx n-3 n-woff n-tbase n-waddr n-63 n-bit n-word))
         (setf (ir-node-op node) :bit-extract
               (ir-node-inputs node) (list (ir-node-id n-bit) (ir-node-id n-word))
               (ir-node-attrs node) nil
               (ir-node-reads node) nil)
         t))
      ((and (eq kind :va-bit-plane) (member op '(:stratum-set :stratum-atomic-or)))
       (let* ((key-id (first (ir-node-inputs node)))
              (val-id (second (ir-node-inputs node)))
              (n-m6 (%alloc-node graph :const nil :attrs (list :value -6)))
              (n-widx (%alloc-node graph :ash (list key-id (ir-node-id n-m6))))
              (n-3 (%alloc-node graph :const nil :attrs (list :value 3)))
              (n-woff (%alloc-node graph :ash (list (ir-node-id n-widx) (ir-node-id n-3))))
              (n-tbase (%alloc-node graph :const nil :attrs (list :value (getf desc :table-base))))
              (n-waddr (%alloc-node graph :add (list (ir-node-id n-tbase) (ir-node-id n-woff))))
              (n-63 (%alloc-node graph :const nil :attrs (list :value 63)))
              (n-bit (%alloc-node graph :logand (list key-id (ir-node-id n-63)))))
         (%insert-nodes-before graph node
                               (list n-m6 n-widx n-3 n-woff n-tbase n-waddr n-63 n-bit))
         (setf (ir-node-op node) (if (eq op :stratum-atomic-or)
                                     :mem-u64-bit-atomic-or
                                     :mem-u64-bit-set)
               (ir-node-inputs node) (list (ir-node-id n-waddr) (ir-node-id n-bit) val-id)
               (ir-node-attrs node) (list :space (getf desc :space)
                                          :shared-p (getf desc :shared-p)))
         t))
      ;; Host Word Array
      ((and (eq kind :host-word-array) (eq op :stratum-ref))
       (setf (ir-node-op node) :array-u64-read
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ((and (eq kind :host-word-array) (eq op :stratum-set))
       (setf (ir-node-op node) :array-u64-write
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ((and (eq kind :host-word-array) (eq op :stratum-atomic-or))
       (setf (ir-node-op node) :array-u64-atomic-or
             (ir-node-attrs node) (list :array (getf desc :words)
                                        :shared-p (getf desc :shared-p)))
       t)
      ;; VA Word Plane
      ((and (eq kind :va-word-plane) (member op '(:stratum-ref :stratum-set :stratum-atomic-or)))
       (let* ((key-id (first (ir-node-inputs node)))
              (n-3 (%alloc-node graph :const nil :attrs (list :value 3)))
              (n-off (%alloc-node graph :ash (list key-id (ir-node-id n-3))))
              (n-tbase (%alloc-node graph :const nil :attrs (list :value (getf desc :table-base))))
              (n-addr (%alloc-node graph :add (list (ir-node-id n-tbase) (ir-node-id n-off)))))
         (%insert-nodes-before graph node (list n-3 n-off n-tbase n-addr))
         (setf (ir-node-op node) (ecase op
                                   (:stratum-ref :mem-u64-read)
                                   (:stratum-set :mem-u64-write)
                                   (:stratum-atomic-or :mem-atomic-or-u64))
               (ir-node-inputs node) (if (eq op :stratum-ref)
                                         (list (ir-node-id n-addr))
                                         (list (ir-node-id n-addr) (second (ir-node-inputs node))))
               (ir-node-attrs node) (list :space (getf desc :space)
                                          :shared-p (getf desc :shared-p)))
         t))
      ;; Host 2-bit Saturating RC Array
      ((and (eq kind :host-saturating-rc-2bit) (eq op :stratum-ref))
       (setf (ir-node-op node) :array-rc2-read
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ((and (eq kind :host-saturating-rc-2bit) (eq op :stratum-set))
       (setf (ir-node-op node) :array-rc2-write
             (ir-node-attrs node) (list :array (getf desc :words)))
       t)
      ;; Generic Stratum Fallback (va-sparse-word, bitmatrix, opaque)
      ((getf desc :stratum)
       (setf (ir-node-op node) (ecase op
                                 (:stratum-ref :stratum-ref-call)
                                 (:stratum-set :stratum-set-call)
                                 (:stratum-atomic-or :stratum-atomic-or-call))
             (ir-node-attrs node) (list :stratum (getf desc :stratum)))
       t)
      (t nil))))

(defmethod run-lowering-pass ((pass stratum-evaporation-pass) graph)
  (let ((g (copy-ir-graph graph))
        (evaporated 0))
    ;; Snapshot current node list since lowering inserts helper nodes before each node
    (dolist (node (copy-list (ir-graph-nodes g)))
      (unless (ir-node-dead-p node)
        (let ((changed
                (case (ir-node-op node)
                  (:indexer-index
                   (%evaporate-indexer-index g node (getf (ir-node-attrs node) :descriptor)
                                             (first (ir-node-inputs node))))
                  (:same-granule-p
                   (%evaporate-same-granule g node (getf (ir-node-attrs node) :descriptor)
                                            (first (ir-node-inputs node))
                                            (second (ir-node-inputs node))))
                  ((:stratum-ref :stratum-set :stratum-atomic-or)
                   (%evaporate-stratum-op g node))
                  (otherwise nil))))
          (when changed (incf evaporated)))))
    (values g (list :pass 'stratum-evaporation-pass :evaporated evaporated))))

;;; ---------------------------------------------------------------------------
;;; Pass 2: GVN / CSE Fusion (Deduplicates Pure Address / Region / Guard Math)
;;; ---------------------------------------------------------------------------
(defclass gvn-cse-pass (lowering-pass) ())

(defun %node-pure-p (node)
  (and (null (ir-node-writes node))
       (null (ir-node-reads node))
       (not (ir-node-chi-p node))
       (not (eq (ir-node-op node) :param))
       (not (eq (ir-node-op node) :nop))))

(defun %gvn-key (node)
  (list (ir-node-op node) (ir-node-inputs node) (ir-node-attrs node)))

(defmethod run-lowering-pass ((pass gvn-cse-pass) graph)
  (let ((g (copy-ir-graph graph))
        (table (make-hash-table :test 'equal)) ; Cold compile-time pass only!
        (eliminated 0))
    (dolist (node (ir-graph-nodes g))
      (when (and (not (ir-node-dead-p node)) (%node-pure-p node))
        (let* ((key (%gvn-key node))
               (existing (gethash key table)))
          (if existing
              (progn
                (%replace-input-id (ir-graph-nodes g) (ir-node-id node) existing)
                (when (eql (ir-graph-result-id g) (ir-node-id node))
                  (setf (ir-graph-result-id g) existing))
                (setf (ir-node-dead-p node) t)
                (incf eliminated))
              (setf (gethash key table) (ir-node-id node))))))
    (values g (list :pass 'gvn-cse-pass :eliminated eliminated))))

;;; ---------------------------------------------------------------------------
;;; Pass 3: Dead-Op Elision (Nops, False Guards, Unused Speculative Old-Loads)
;;; ---------------------------------------------------------------------------
(defclass dead-op-elision-pass (lowering-pass) ())

(defmethod run-lowering-pass ((pass dead-op-elision-pass) graph)
  (let ((g (copy-ir-graph graph))
        (elided 0))
    ;; First: turn constant-NIL :when-guard and :nop dead
    (dolist (node (ir-graph-nodes g))
      (unless (ir-node-dead-p node)
        (cond
          ((eq (ir-node-op node) :nop)
           (setf (ir-node-dead-p node) t)
           (incf elided))
          ((eq (ir-node-op node) :when-guard)
           (multiple-value-bind (cval ok) (%const-value g (first (ir-node-inputs node)))
             (when (and ok (null cval))
               (setf (ir-node-dead-p node) t)
               (incf elided)))))))
    ;; Backward liveness mark from result + all live effectful / chi nodes
    (let ((used (make-hash-table :test 'eql))
          (work nil))
      (labels ((mark-id (id)
                 (when (and (integerp id) (not (gethash id used)))
                   (setf (gethash id used) t)
                   (push id work))))
        (when (ir-graph-result-id g) (mark-id (ir-graph-result-id g)))
        (dolist (n (ir-graph-nodes g))
          (when (and (not (ir-node-dead-p n))
                     (or (ir-node-writes n)
                         (ir-node-chi-p n)
                         (eq (ir-node-op n) :param)
                         ;; Keep non-speculative reads that might have observable traps;
                         ;; speculative :old-load is elided unless consumed!
                         (and (ir-node-reads n)
                              (not (getf (ir-node-attrs n) :speculative-old-load))
                              (not (member (ir-node-op n)
                                           '(:mem-u8-read :mem-u64-read
                                             :array-u8-read :array-u64-read
                                             :array-u64-byte-read :array-rc2-read
                                             :stratum-ref :stratum-ref-call
                                             :pte-dirty-p))))))
            (mark-id (ir-node-id n))))
        (loop while work do
          (let* ((id (pop work))
                 (n (ir-find-node g id)))
            (when (and n (not (ir-node-dead-p n)))
              (dolist (inp (ir-node-inputs n))
                (mark-id inp))))))
      (dolist (n (ir-graph-nodes g))
        (when (and (not (ir-node-dead-p n))
                   (not (gethash (ir-node-id n) used)))
          (setf (ir-node-dead-p n) t)
          (incf elided))))
    (values g (list :pass 'dead-op-elision-pass :elided elided))))

(defun default-lowering-passes ()
  (list (make-instance 'stratum-evaporation-pass)
        (make-instance 'gvn-cse-pass)
        (make-instance 'dead-op-elision-pass)
        (make-instance 'gvn-cse-pass)
        (make-instance 'dead-op-elision-pass)))

(defun run-lowering-pipeline (graph &optional (passes (default-lowering-passes)))
  (let ((current graph)
        (log nil))
    (dolist (pass passes (values current (nreverse log)))
      (multiple-value-bind (next stats) (run-lowering-pass pass current)
        (setf current next)
        (push stats log)))))
