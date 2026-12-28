(in-package #:clamsara.lowering)

;;; Open CLOS O(N) Lowering Passes:
;;;   1. STRATUM-EVAPORATION-PASS  -- Open EVAPORATE-INDEXER-NODE / EVAPORATE-STRATUM-NODE
;;;   2. GVN-CSE-PASS              -- Single-pass O(N) pure-node deduplication
;;;   3. DEAD-OP-ELISION-PASS      -- O(N) liveness, false-guard & unused old-load elision

(defclass lowering-pass () ())
(defgeneric run-lowering-pass (pass graph)
  (:documentation "Transform GRAPH, returning (VALUES new-graph stats-plist)."))

(defun %const-value (graph id)
  (let ((n (ir-find-node graph id)))
    (if (and n (eq (ir-node-op n) :const)) (values (getf (ir-node-attrs n) :value) t) (values nil nil))))

(defun %rewrite (node op inputs attrs &key (reads nil reads-p) (writes nil writes-p))
  (setf (ir-node-op node) op (ir-node-inputs node) inputs (ir-node-attrs node) attrs)
  (when reads-p (setf (ir-node-reads node) reads))
  (when writes-p (setf (ir-node-writes node) writes))
  t)

(defun %shift-granule-mask (desc)
  "Normalize positive granule mask (granule-size - 1) from :MASK, :GRANULE-SIZE, :SHIFT, or :INVERT-MASK."
  (or (getf desc :mask)
      (let ((g (getf desc :granule-size))) (when g (1- g)))
      (let ((s (getf desc :shift))) (when s (1- (ash 1 s))))
      (let ((inv (getf desc :invert-mask))) (when inv (logand #xffffffffffffffff (lognot inv))))))

;;; Pass 1: Open CLOS Indexer & Stratum Evaporation
(defclass stratum-evaporation-pass (lowering-pass) ())
(defgeneric evaporate-indexer-node (kind op graph node desc emit))
(defgeneric evaporate-stratum-node (kind op graph node desc emit))

(defmethod evaporate-indexer-node (kind op graph node desc emit)
  (declare (ignore kind graph emit))
  (let ((idx (getf desc :indexer)))
    (when idx
      (%rewrite node (ecase op (:indexer-index :indexer-index-call)
                            (:indexer-contains-p :indexer-contains-call)
                            (:same-granule-p :same-granule-call))
                (ir-node-inputs node) (list :indexer idx)))))

(defun %emit-bounds (emit base limit addr)
  (if (and base limit)
      (let ((cb (funcall emit :const nil :attrs (list :value base)))
            (cl (funcall emit :const nil :attrs (list :value limit))))
        (values (funcall emit :le (list cb addr)) (funcall emit :lt (list addr cl)) cb))
      (values nil nil nil)))

(defun %emit-contains (emit node base limit addr)
  (multiple-value-bind (ge lt) (%emit-bounds emit base limit addr)
    (if ge (%rewrite node :and (list ge lt) nil) (%rewrite node :const nil '(:value t)))))

(defmethod evaporate-indexer-node ((kind (eql :shift)) op graph node desc emit)
  (declare (ignore graph))
  (let ((base (getf desc :base)) (limit (getf desc :limit)) (ins (ir-node-inputs node)))
    (ecase op
      (:indexer-index
       (let* ((diff (funcall emit :sub (list (first ins) (funcall emit :const nil :attrs (list :value base)))))
              (csh (funcall emit :const nil :attrs (list :value (- (getf desc :shift))))))
         (%rewrite node :ash (list diff csh) nil)))
      (:indexer-contains-p (%emit-contains emit node base limit (first ins)))
      (:same-granule-p
       (let ((a (first ins)) (b (second ins)))
         (multiple-value-bind (age alt cb) (%emit-bounds emit base limit a)
           (multiple-value-bind (bge blt) (%emit-bounds emit base limit b)
             (let* ((bid (or cb (funcall emit :const nil :attrs (list :value base))))
                    (xr (funcall emit :logxor (list (funcall emit :sub (list a bid))
                                                    (funcall emit :sub (list b bid)))))
                    (hi (funcall emit :logandc2 (list xr (funcall emit :const nil :attrs
                                                                  (list :value (%shift-granule-mask desc))))))
                    (zp (funcall emit :zerop (list hi))))
               (if age (%rewrite node :and (list age alt bge blt zp) nil) (%rewrite node :zerop (list hi) nil))))))))))

(defmethod evaporate-indexer-node ((kind (eql :stride)) op graph node desc emit)
  (declare (ignore graph))
  (let ((base (getf desc :base)) (limit (getf desc :limit)) (ins (ir-node-inputs node)))
    (ecase op
      (:indexer-index
       (let* ((diff (funcall emit :sub (list (first ins) (funcall emit :const nil :attrs (list :value base)))))
              (cst (funcall emit :const nil :attrs (list :value (getf desc :stride)))))
         (%rewrite node :truncate (list diff cst) nil)))
      (:indexer-contains-p (%emit-contains emit node base limit (first ins)))
      (:same-granule-p (call-next-method)))))

(defmethod evaporate-stratum-node (kind op graph node desc emit)
  (declare (ignore kind graph emit))
  (let ((st (getf desc :stratum)))
    (when st
      (%rewrite node (ecase op (:stratum-ref :stratum-ref-call) (:stratum-set :stratum-set-call)
                            (:stratum-atomic-or :stratum-atomic-or-call) (:stratum-cas :stratum-cas-call))
                (ir-node-inputs node) (list :stratum st)))))

(defmethod evaporate-stratum-node ((kind (eql :spatial)) op graph node desc emit)
  (let* ((idx-desc (getf desc :indexer))
         (st-desc (or (getf desc :storage) (getf desc :backing)))
         (n-idx (%register-node graph :indexer-index (list (first (ir-node-inputs node)))
                                :attrs (list :descriptor idx-desc))))
    (evaporate-indexer-node (getf idx-desc :kind) :indexer-index graph n-idx idx-desc emit)
    (funcall emit :__push-existing n-idx)
    (setf (first (ir-node-inputs node)) (ir-node-id n-idx) (ir-node-attrs node) (list :descriptor st-desc))
    (evaporate-stratum-node (getf st-desc :kind) op graph node st-desc emit)))

(defun %emit-shifted-addr (emit base shift key)
  (let ((off (if (zerop shift) key
                 (funcall emit :ash (list key (funcall emit :const nil :attrs (list :value shift)))))))
    (funcall emit :add (list (funcall emit :const nil :attrs (list :value base)) off))))

(defun %evap-bit-plane (op node emit table-base read-op set-op or-op attrs)
  (let* ((ins (ir-node-inputs node)) (key (first ins))
         (widx (funcall emit :ash (list key (funcall emit :const nil :attrs '(:value -6)))))
         (loc (if table-base (%emit-shifted-addr emit table-base 3 widx) widx))
         (bit (funcall emit :logand (list key (funcall emit :const nil :attrs '(:value 63))))))
    (if (eq op :stratum-ref)
        (%rewrite node :bit-extract
                  (list bit (funcall emit read-op (list loc) :attrs attrs :reads (ir-node-reads node)))
                  nil :reads nil)
        (%rewrite node (if (eq op :stratum-atomic-or) or-op set-op) (list loc bit (second ins)) attrs))))

(defun %evap-va-plane (op node desc emit shift ref-op set-op or-op cas-op)
  (let* ((ins (ir-node-inputs node))
         (addr (%emit-shifted-addr emit (getf desc :table-base) shift (first ins))))
    (%rewrite node (ecase op (:stratum-ref ref-op) (:stratum-set set-op)
                          (:stratum-atomic-or or-op) (:stratum-cas cas-op))
              (cons addr (rest ins)) (list :space (getf desc :space) :shared-p (getf desc :shared-p)))))

(defun %evap-array (op node desc slot-key ref-op set-op or-op cas-op &optional pass-shared-p)
  (%rewrite node (ecase op (:stratum-ref ref-op) (:stratum-set set-op)
                        (:stratum-atomic-or or-op) (:stratum-cas cas-op))
            (ir-node-inputs node)
            (if pass-shared-p (list :array (getf desc slot-key) :shared-p (getf desc :shared-p))
                (list :array (getf desc slot-key)))))

(defmethod evaporate-stratum-node ((kind (eql :hardware-pte-dirty)) op graph node desc emit)
  (let ((key (first (ir-node-inputs node))) (val (second (ir-node-inputs node))))
    (if (eq op :stratum-set)
        (multiple-value-bind (cval ok) (%const-value graph val)
          (if (and ok (integerp cval) (not (zerop cval)))
              (%rewrite node :const nil '(:value 1 :evaporated :hardware-pte-dirty) :reads nil :writes nil)
              (%rewrite node :pte-dirty-set
                        (list (%emit-shifted-addr emit (getf desc :base) (getf desc :page-shift) key) val)
                        (list :space (getf desc :space)))))
        (%rewrite node :pte-dirty-p
                  (list (%emit-shifted-addr emit (getf desc :base) (getf desc :page-shift) key))
                  (list :space (getf desc :space)) :writes nil))))

(defmethod evaporate-stratum-node ((kind (eql :va-byte-plane)) op graph node desc emit)
  (declare (ignore graph))
  (%evap-va-plane op node desc emit 0 :mem-u8-read
                  (if (getf desc :shared-p) :mem-atomic-u8-write :mem-u8-write)
                  :mem-atomic-or-u8 :mem-u8-cas))
(defmethod evaporate-stratum-node ((kind (eql :va-word-plane)) op graph node desc emit)
  (declare (ignore graph))
  (%evap-va-plane op node desc emit 3 :mem-u64-read :mem-u64-write :mem-atomic-or-u64 :mem-cas-u64))
(defmethod evaporate-stratum-node ((kind (eql :host-byte-array)) op g node desc e)
  (declare (ignore g e)) (%evap-array op node desc :bytes :array-u8-read :array-u8-write :array-u8-or :array-u8-cas))
(defmethod evaporate-stratum-node ((kind (eql :shared-host-byte-words)) op g node desc e)
  (declare (ignore g e))
  (%evap-array op node desc :words :array-u64-byte-read :array-u64-byte-write
               :array-u64-byte-atomic-or :array-u64-byte-cas))
(defmethod evaporate-stratum-node ((kind (eql :host-word-array)) op g node desc e)
  (declare (ignore g e))
  (%evap-array op node desc :words :array-u64-read :array-u64-write :array-u64-atomic-or :array-u64-cas t))
(defmethod evaporate-stratum-node ((kind (eql :host-saturating-rc-2bit)) op g node desc e)
  (declare (ignore g e)) (%evap-array op node desc :words :array-rc2-read :array-rc2-write nil nil))
(defmethod evaporate-stratum-node ((kind (eql :host-bit-array)) op g node desc emit)
  (declare (ignore g))
  (%evap-bit-plane op node emit nil :array-u64-read :array-u64-bit-set :array-u64-bit-atomic-or
                   (list :array (getf desc :words) :shared-p (getf desc :shared-p))))
(defmethod evaporate-stratum-node ((kind (eql :va-bit-plane)) op g node desc emit)
  (declare (ignore g))
  (%evap-bit-plane op node emit (getf desc :table-base) :mem-u64-read :mem-u64-bit-set :mem-u64-bit-atomic-or
                   (list :space (getf desc :space) :shared-p (getf desc :shared-p))))

(defmethod run-lowering-pass ((pass stratum-evaporation-pass) graph)
  (let ((g (copy-ir-graph graph)) (out nil) (evaporated 0))
    (flet ((emit (op inputs &key attrs reads writes chi-p)
             (if (eq op :__push-existing)
                 (progn (push inputs out) (ir-node-id inputs))
                 (let ((n (%register-node g op inputs :attrs attrs
                                          :reads reads :writes writes :chi-p chi-p)))
                   (push n out) (ir-node-id n)))))
      (dolist (node (ir-graph-nodes g))
        (unless (ir-node-dead-p node)
          (let* ((op (ir-node-op node)) (desc (getf (ir-node-attrs node) :descriptor))
                 (changed (case op
                            ((:indexer-index :indexer-contains-p :same-granule-p)
                             (evaporate-indexer-node (getf desc :kind) op g node desc #'emit))
                            ((:stratum-ref :stratum-set :stratum-atomic-or :stratum-cas)
                             (evaporate-stratum-node (getf desc :kind) op g node desc #'emit)))))
            (when changed (incf evaporated))))
        (push node out)))
    (%graph-set-nodes g (nreverse out))
    (values g (list :pass 'stratum-evaporation-pass :evaporated evaporated))))

;;; Pass 2: O(N) Single-Pass GVN / CSE Fusion
(defclass gvn-cse-pass (lowering-pass) ())

(defun %node-pure-p (node)
  (and (null (ir-node-writes node)) (null (ir-node-reads node))
       (not (ir-node-chi-p node)) (not (member (ir-node-op node) '(:param :nop)))))

(defmethod run-lowering-pass ((pass gvn-cse-pass) graph)
  (let* ((g (copy-ir-graph graph)) (remap (make-array (ir-graph-next-id g) :initial-element nil))
         (table (make-hash-table :test 'equal)) (eliminated 0))
    (flet ((canon (id) (if (and (integerp id) (aref remap id)) (aref remap id) id)))
      (dolist (node (ir-graph-nodes g))
        (unless (ir-node-dead-p node)
          (setf (ir-node-inputs node) (mapcar #'canon (ir-node-inputs node)))
          (when (%node-pure-p node)
            (let* ((key (list (ir-node-op node) (ir-node-inputs node) (ir-node-attrs node)))
                   (hit (gethash key table)))
              (if hit (setf (aref remap (ir-node-id node)) hit (ir-node-dead-p node) t
                            eliminated (1+ eliminated))
                  (setf (gethash key table) (ir-node-id node)))))))
      (when (ir-graph-result-id g) (setf (ir-graph-result-id g) (canon (ir-graph-result-id g)))))
    (values g (list :pass 'gvn-cse-pass :eliminated eliminated))))

;;; Pass 3: O(N) Dead-Op, False-Guard & Unused Speculative Old-Load Elision
(defclass dead-op-elision-pass (lowering-pass) ())

(defparameter *elidable-read-ops*
  '(:mem-u8-read :mem-u64-read :array-u8-read :array-u64-read
    :array-u64-byte-read :array-rc2-read :stratum-ref :stratum-ref-call :pte-dirty-p))

(defun %root-live-p (node)
  (or (ir-node-writes node) (ir-node-chi-p node) (eq (ir-node-op node) :param)
      (and (ir-node-reads node) (not (getf (ir-node-attrs node) :speculative-old-load))
           (not (member (ir-node-op node) *elidable-read-ops*)))))

(defmethod run-lowering-pass ((pass dead-op-elision-pass) graph)
  (let* ((g (copy-ir-graph graph)) (used (make-array (ir-graph-next-id g) :element-type 'bit :initial-element 0))
         (work nil) (elided 0))
    (dolist (node (ir-graph-nodes g))
      (when (and (not (ir-node-dead-p node))
                 (or (eq (ir-node-op node) :nop)
                     (and (eq (ir-node-op node) :when-guard)
                          (multiple-value-bind (cv ok) (%const-value g (first (ir-node-inputs node)))
                            (and ok (null cv))))))
        (setf (ir-node-dead-p node) t) (incf elided)))
    (flet ((mark (id)
             (when (and (integerp id) (zerop (sbit used id)))
               (setf (sbit used id) 1) (push id work))))
      (when (ir-graph-result-id g) (mark (ir-graph-result-id g)))
      (dolist (node (ir-graph-nodes g))
        (when (and (not (ir-node-dead-p node)) (%root-live-p node)) (mark (ir-node-id node))))
      (loop while work do
        (let ((node (ir-find-node g (pop work))))
          (when (and node (not (ir-node-dead-p node))) (dolist (i (ir-node-inputs node)) (mark i))))))
    (dolist (node (ir-graph-nodes g))
      (when (and (not (ir-node-dead-p node)) (zerop (sbit used (ir-node-id node))))
        (setf (ir-node-dead-p node) t) (incf elided)))
    (values g (list :pass 'dead-op-elision-pass :elided elided))))

(defun default-lowering-passes ()
  (list (make-instance 'stratum-evaporation-pass) (make-instance 'gvn-cse-pass)
        (make-instance 'dead-op-elision-pass) (make-instance 'gvn-cse-pass)
        (make-instance 'dead-op-elision-pass)))

(defun run-lowering-pipeline (graph &optional (passes (default-lowering-passes)))
  (let ((current graph) (log nil))
    (dolist (pass passes (values current (nreverse log)))
      (multiple-value-bind (next stats) (run-lowering-pass pass current)
        (setf current next) (push stats log)))))
