(in-package #:clamsara.lowering)

;;; ---------------------------------------------------------------------------
;;; Level-0 Common Lisp Code Emission & Differential Validation Against Level-1
;;;
;;; Runtime objects (backing arrays, memory spaces, slow-path hooks) are bound
;;; via clean closure parameters rather than quoted mutable literals (100% ANSI
;;; CL compliant, zero warnings, Snowgrave/FASL-safe).
;;; ---------------------------------------------------------------------------

(define-condition lowering-equivalence-error (error)
  ((case-index :initarg :case-index :reader equivalence-error-case-index)
   (expected :initarg :expected :reader equivalence-error-expected)
   (actual :initarg :actual :reader equivalence-error-actual)
   (detail :initarg :detail :initform "Level-0 lowered function diverged from Level-1"
           :reader equivalence-error-detail))
  (:report (lambda (c s)
             (format s "~A on case ~D: expected ~S, got ~S"
                     (equivalence-error-detail c)
                     (equivalence-error-case-index c)
                     (equivalence-error-expected c)
                     (equivalence-error-actual c)))))

(defun %var-sym (id)
  (intern (format nil "V~D" id) (find-package '#:clamsara.lowering)))

(defun %intern-capture (captures prefix value)
  "Register VALUE in CAPTURES alist (sym . value), reusing an existing EQ capture."
  (let ((existing (find value (car captures) :key #'cdr :test #'eq)))
    (if existing
        (car existing)
        (let ((sym (intern (format nil "~A-~D" prefix (length (car captures)))
                           (find-package '#:clamsara.lowering))))
          (push (cons sym value) (car captures))
          sym))))

(defun %emit-node-expr (node hooks captures)
  (let* ((op (ir-node-op node))
         (ins (mapcar #'%var-sym (ir-node-inputs node)))
         (attrs (ir-node-attrs node)))
    (case op
      (:const `',(getf attrs :value))
      (:sub `(- ,(first ins) ,(second ins)))
      (:add `(+ ,(first ins) ,(second ins)))
      (:ash `(ash ,(first ins) ,(second ins)))
      (:truncate `(truncate ,(first ins) ,(second ins)))
      (:logand `(logand ,(first ins) ,(second ins)))
      (:logior `(logior ,(first ins) ,(second ins)))
      (:logxor `(logxor ,(first ins) ,(second ins)))
      (:logandc2 `(logandc2 ,(first ins) ,(second ins)))
      (:zerop `(zerop ,(first ins)))
      (:not `(not ,(first ins)))
      (:eq `(eq ,(first ins) ,(second ins)))
      (:lt `(< ,(first ins) ,(second ins)))
      (:le `(<= ,(first ins) ,(second ins)))
      (:and `(and ,@ins))
      (:or `(or ,@ins))
      (:bit-extract `(if (logbitp ,(first ins) ,(second ins)) 1 0))
      (:array-u8-read
       `(aref ,(%intern-capture captures "ARR" (getf attrs :array)) ,(first ins)))
      (:array-u8-write
       `(setf (aref ,(%intern-capture captures "ARR" (getf attrs :array)) ,(first ins))
              (logand ,(second ins) #xff)))
      (:array-u8-or
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins))
             (mask (second ins)))
         `(let* ((old (aref ,arr ,idx)))
            (setf (aref ,arr ,idx) (logior old (logand ,mask #xff)))
            old)))
      (:array-u64-byte-read
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins)))
         `(let* ((w (aref ,arr (ash ,idx -3)))
                 (sh (ash (logand ,idx 7) 3)))
            (,(find-symbol "MEMORY-FENCE-PRIMITIVE" "CLAMSARA.MEMORY-PROTOCOL") :acquire)
            (logand (ash w (- sh)) #xff))))
      (:array-u64-byte-write
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins))
             (val (second ins))
             (cas (find-symbol "CAS-U64-VECTOR" "CLAMSARA.MEMORY-PROTOCOL")))
         `(let* ((widx (ash ,idx -3))
                 (sh (ash (logand ,idx 7) 3))
                 (mask (the (unsigned-byte 64) (ash #xff sh)))
                 (byte (logand ,val #xff))
                 (bits (the (unsigned-byte 64) (ash byte sh))))
            (loop
              (let* ((old (aref ,arr widx))
                     (new (logior (logandc2 old mask) bits)))
                (when (= (,cas ,arr widx old new) old)
                  (return byte)))))))
      (:array-u64-byte-atomic-or
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins))
             (mask-in (second ins))
             (cas (find-symbol "CAS-U64-VECTOR" "CLAMSARA.MEMORY-PROTOCOL")))
         `(let* ((widx (ash ,idx -3))
                 (sh (ash (logand ,idx 7) 3))
                 (or-bits (the (unsigned-byte 64) (ash (logand ,mask-in #xff) sh))))
            (loop
              (let* ((old (aref ,arr widx))
                     (prev (logand (ash old (- sh)) #xff))
                     (new (logior old or-bits)))
                (when (or (= old new) (= (,cas ,arr widx old new) old))
                  (return prev)))))))
      (:array-u64-read
       `(aref ,(%intern-capture captures "ARR" (getf attrs :array)) ,(first ins)))
      (:array-u64-write
       `(setf (aref ,(%intern-capture captures "ARR" (getf attrs :array)) ,(first ins))
              ,(second ins)))
      (:array-u64-atomic-or
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins))
             (mask (second ins))
             (cas (find-symbol "CAS-U64-VECTOR" "CLAMSARA.MEMORY-PROTOCOL")))
         (if (getf attrs :shared-p)
             `(loop
                (let* ((old (aref ,arr ,idx))
                       (new (logior old ,mask)))
                  (when (= (,cas ,arr ,idx old new) old)
                    (return old))))
             `(let ((old (aref ,arr ,idx)))
                (setf (aref ,arr ,idx) (logior old ,mask))
                old))))
      (:array-u64-bit-set
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (widx (first ins))
             (bit (second ins))
             (val (third ins))
             (cas (find-symbol "CAS-U64-VECTOR" "CLAMSARA.MEMORY-PROTOCOL")))
         (if (getf attrs :shared-p)
             `(let ((mask (the (unsigned-byte 64) (ash 1 ,bit)))
                    (b (if (zerop ,val) 0 1)))
                (loop
                  (let* ((old (aref ,arr ,widx))
                         (new (if (zerop b) (logandc2 old mask) (logior old mask))))
                    (when (or (= old new) (= (,cas ,arr ,widx old new) old))
                      (return b)))))
             `(let ((mask (the (unsigned-byte 64) (ash 1 ,bit)))
                    (b (if (zerop ,val) 0 1)))
                (setf (aref ,arr ,widx)
                      (if (zerop b)
                          (logandc2 (aref ,arr ,widx) mask)
                          (logior (aref ,arr ,widx) mask)))
                b))))
      (:array-u64-bit-atomic-or
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (widx (first ins))
             (bit (second ins))
             (mask-in (third ins))
             (cas (find-symbol "CAS-U64-VECTOR" "CLAMSARA.MEMORY-PROTOCOL")))
         (if (getf attrs :shared-p)
             `(let ((bmask (the (unsigned-byte 64) (ash 1 ,bit))))
                (if (zerop ,mask-in)
                    (if (zerop (logand (aref ,arr ,widx) bmask)) 0 1)
                    (loop
                      (let* ((old (aref ,arr ,widx))
                             (prev (if (zerop (logand old bmask)) 0 1)))
                        (when (= prev 1) (return 1))
                        (when (= (,cas ,arr ,widx old (logior old bmask)) old)
                          (return 0))))))
             `(let* ((bmask (the (unsigned-byte 64) (ash 1 ,bit)))
                     (old (aref ,arr ,widx))
                     (prev (if (zerop (logand old bmask)) 0 1)))
                (unless (zerop ,mask-in)
                  (setf (aref ,arr ,widx) (logior old bmask)))
                prev))))
      (:array-rc2-read
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins)))
         `(logand (ash (aref ,arr (ash ,idx -5)) (- (ash (logand ,idx 31) 1))) 3)))
      (:array-rc2-write
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (idx (first ins))
             (val (second ins))
             (cas (find-symbol "CAS-U64-VECTOR" "CLAMSARA.MEMORY-PROTOCOL")))
         `(let* ((clamped (min 3 (max 0 ,val)))
                 (widx (ash ,idx -5))
                 (sh (ash (logand ,idx 31) 1))
                 (mask (the (unsigned-byte 64) (ash 3 sh)))
                 (bits (the (unsigned-byte 64) (ash clamped sh))))
            (loop
              (let* ((old (aref ,arr widx))
                     (new (logior (logandc2 old mask) bits)))
                (when (= (,cas ,arr widx old new) old)
                  (return clamped)))))))
      (:mem-u8-read
       `(,(find-symbol "MEM-U8" "CLAMSARA.MEMORY-PROTOCOL")
         ,(%intern-capture captures "SPACE" (getf attrs :space)) ,(first ins)))
      (:mem-u8-write
       `(setf (,(find-symbol "MEM-U8" "CLAMSARA.MEMORY-PROTOCOL")
               ,(%intern-capture captures "SPACE" (getf attrs :space)) ,(first ins))
              (logand ,(second ins) #xff)))
      (:mem-atomic-u8-write
       (let ((sp (%intern-capture captures "SPACE" (getf attrs :space)))
             (addr (first ins))
             (val (second ins))
             (mload (find-symbol "MEM-ATOMIC-LOAD-U64" "CLAMSARA.MEMORY-PROTOCOL"))
             (mcas (find-symbol "MEM-CAS-U64" "CLAMSARA.MEMORY-PROTOCOL")))
         `(let* ((byte (logand ,val #xff))
                 (waddr (logandc2 ,addr 7))
                 (sh (ash (logand ,addr 7) 3))
                 (mask (the (unsigned-byte 64) (ash #xff sh)))
                 (bits (the (unsigned-byte 64) (ash byte sh))))
            (loop
              (let* ((old (,mload ,sp waddr :acquire))
                     (new (logior (logandc2 old mask) bits)))
                (multiple-value-bind (obs won) (,mcas ,sp waddr old new :acq-rel)
                  (declare (ignore obs))
                  (when won (return byte))))))))
      (:mem-atomic-or-u8
       `(,(find-symbol "MEM-ATOMIC-OR-U8" "CLAMSARA.MEMORY-PROTOCOL")
         ,(%intern-capture captures "SPACE" (getf attrs :space))
         ,(first ins) (logand ,(second ins) #xff) :relaxed))
      (:mem-u64-read
       (let ((sp (%intern-capture captures "SPACE" (getf attrs :space))))
         (if (getf attrs :shared-p)
             `(,(find-symbol "MEM-ATOMIC-LOAD-U64" "CLAMSARA.MEMORY-PROTOCOL") ,sp ,(first ins) :acquire)
             `(,(find-symbol "MEM-U64" "CLAMSARA.MEMORY-PROTOCOL") ,sp ,(first ins)))))
      (:mem-u64-write
       (let ((sp (%intern-capture captures "SPACE" (getf attrs :space))))
         (if (getf attrs :shared-p)
             `(progn
                (,(find-symbol "MEM-ATOMIC-STORE-U64" "CLAMSARA.MEMORY-PROTOCOL")
                 ,sp ,(first ins) ,(second ins) :release)
                ,(second ins))
             `(setf (,(find-symbol "MEM-U64" "CLAMSARA.MEMORY-PROTOCOL") ,sp ,(first ins))
                    ,(second ins)))))
      (:mem-u64-bit-set
       (let ((sp (%intern-capture captures "SPACE" (getf attrs :space)))
             (waddr (first ins))
             (bit (second ins))
             (val (third ins))
             (mor (find-symbol "MEM-ATOMIC-OR-U64" "CLAMSARA.MEMORY-PROTOCOL"))
             (mand (find-symbol "MEM-ATOMIC-AND-U64" "CLAMSARA.MEMORY-PROTOCOL"))
             (mu64 (find-symbol "MEM-U64" "CLAMSARA.MEMORY-PROTOCOL")))
         (if (getf attrs :shared-p)
             `(let ((bmask (the (unsigned-byte 64) (ash 1 ,bit)))
                    (b (if (zerop ,val) 0 1)))
                (if (zerop b)
                    (,mand ,sp ,waddr (logandc2 #xffffffffffffffff bmask) :acq-rel)
                    (,mor ,sp ,waddr bmask :acq-rel))
                b)
             `(let* ((bmask (the (unsigned-byte 64) (ash 1 ,bit)))
                     (b (if (zerop ,val) 0 1))
                     (old (,mu64 ,sp ,waddr)))
                (setf (,mu64 ,sp ,waddr)
                      (if (zerop b) (logandc2 old bmask) (logior old bmask)))
                b))))
      (:mem-u64-bit-atomic-or
       (let ((sp (%intern-capture captures "SPACE" (getf attrs :space)))
             (waddr (first ins))
             (bit (second ins))
             (mask-in (third ins))
             (mor (find-symbol "MEM-ATOMIC-OR-U64" "CLAMSARA.MEMORY-PROTOCOL"))
             (mu64 (find-symbol "MEM-U64" "CLAMSARA.MEMORY-PROTOCOL")))
         `(let ((bmask (the (unsigned-byte 64) (ash 1 ,bit))))
            (if (zerop ,mask-in)
                (if (zerop (logand (,mu64 ,sp ,waddr) bmask)) 0 1)
                (let ((old (,mor ,sp ,waddr bmask :acq-rel)))
                  (if (zerop (logand old bmask)) 0 1))))))
      (:mem-atomic-or-u64
       `(,(find-symbol "MEM-ATOMIC-OR-U64" "CLAMSARA.MEMORY-PROTOCOL")
         ,(%intern-capture captures "SPACE" (getf attrs :space))
         ,(first ins) ,(second ins) :acq-rel))
      (:pte-dirty-p
       `(if (,(find-symbol "PAGE-DIRTY-P" "CLAMSARA.MEMORY-PROTOCOL")
             ,(%intern-capture captures "SPACE" (getf attrs :space)) ,(first ins))
            1 0))
      (:pte-dirty-set
       (let ((sp (%intern-capture captures "SPACE" (getf attrs :space)))
             (addr (first ins))
             (val (second ins))
             (clr (find-symbol "CLEAR-PAGE-DIRTY" "CLAMSARA.MEMORY-PROTOCOL")))
         `(progn
            (when (zerop ,val) (,clr ,sp ,addr))
            (if (zerop ,val) 0 1))))
      (:indexer-index-call
       `(values (,(find-symbol "INDEXER-ADDRESS->INDEX" "CLAMSARA.STRATA-PROTOCOL")
                 ,(%intern-capture captures "IDX" (getf attrs :indexer)) ,(first ins))))
      (:same-granule-call
       `(,(find-symbol "SAME-GRANULE-P" "CLAMSARA.STRATA-PROTOCOL")
         ,(%intern-capture captures "IDX" (getf attrs :indexer)) ,(first ins) ,(second ins)))
      (:stratum-ref-call
       `(,(find-symbol "STRATUM-REF" "CLAMSARA.STRATA-PROTOCOL")
         ,(%intern-capture captures "STRATUM" (getf attrs :stratum)) ,(first ins)))
      (:stratum-set-call
       `(setf (,(find-symbol "STRATUM-REF" "CLAMSARA.STRATA-PROTOCOL")
               ,(%intern-capture captures "STRATUM" (getf attrs :stratum)) ,(first ins))
              ,(second ins)))
      (:stratum-atomic-or-call
       `(,(find-symbol "STRATUM-ATOMIC-OR" "CLAMSARA.STRATA-PROTOCOL")
         ,(%intern-capture captures "STRATUM" (getf attrs :stratum)) ,(first ins) ,(second ins)))
      (:old-load
       `(,(find-symbol "LOAD-REFERENCE" "CLAMSARA") ,(first ins) ,(second ins)))
      (:raw-store
       `(,(find-symbol "STORE-REFERENCE" "CLAMSARA") ,(first ins) ,(second ins) ,(third ins)))
      (:raw-cas
       `(,(find-symbol "CAS-REFERENCE" "CLAMSARA")
         ,(first ins) ,(second ins) ,(third ins) ,(fourth ins)))
      (:ref-address
       `(values (,(find-symbol "REFERENCE-ADDRESS" "CLAMSARA") ,(first ins) ,(second ins))))
      (:ref-pointer-p
       `(nth-value 1 (,(find-symbol "REFERENCE-ADDRESS" "CLAMSARA") ,(first ins) ,(second ins))))
      (:loc-address
       `(,(find-symbol "REFERENCE-LOCATION-ADDRESS" "CLAMSARA") ,(first ins) ,(second ins)))
      (:when-guard
       (let* ((hook-key (getf attrs :hook))
              (hook-fn (or (cdr (assoc hook-key hooks)) hook-key))
              (hsym (%intern-capture captures "HOOK" hook-fn)))
         `(when ,(first ins)
            (funcall ,hsym ,@(rest ins)))))
      (:call-hook
       (let* ((hook-key (getf attrs :hook))
              (hook-fn (or (cdr (assoc hook-key hooks)) hook-key))
              (hsym (%intern-capture captures "HOOK" hook-fn)))
         `(funcall ,hsym ,@ins)))
      (:nop '(values))
      (otherwise
       (error "Cannot emit unsupported IR op ~S" op)))))

(defun %compute-used-ids (graph)
  (let ((used (make-hash-table :test 'eql)))
    (when (ir-graph-result-id graph)
      (setf (gethash (ir-graph-result-id graph) used) t))
    (dolist (node (ir-graph-live-nodes graph) used)
      (dolist (inp (ir-node-inputs node))
        (when (integerp inp)
          (setf (gethash inp used) t))))))

(defun emit-ir-lisp (graph &key fn-name hooks)
  "Emit clean Common Lisp code from lowered GRAPH.
Returns (VALUES form captures-alist) where CAPTURES-ALIST maps free capture symbols
to their runtime objects (arrays, memory spaces, hooks)."
  (let* ((params (ir-graph-params graph))
         (used (%compute-used-ids graph))
         (captures (list nil))
         (body-forms nil))
    (labels ((wrap-nodes (nodes)
               (if (null nodes)
                   (let ((res-id (ir-graph-result-id graph)))
                     (if res-id (list (%var-sym res-id)) (list '(values))))
                   (let* ((node (first nodes))
                          (rest (rest nodes))
                          (id (ir-node-id node)))
                     (cond
                       ((eq (ir-node-op node) :param)
                        (if (gethash id used)
                            (list `(let ((,(%var-sym id) ,(getf (ir-node-attrs node) :name)))
                                     ,@(wrap-nodes rest)))
                            (wrap-nodes rest)))
                       ((gethash id used)
                        (let ((expr (%emit-node-expr node hooks captures)))
                          (list `(let ((,(%var-sym id) ,expr))
                                   ,@(wrap-nodes rest)))))
                       (t
                        (let ((expr (%emit-node-expr node hooks captures)))
                          (cons expr (wrap-nodes rest)))))))))
      (setf body-forms (wrap-nodes (ir-graph-live-nodes graph))))
    (let* ((decl (when params `((declare (ignorable ,@params)))))
           (form (if fn-name
                     `(defun ,fn-name ,params ,@decl ,@body-forms)
                     `(lambda ,params ,@decl ,@body-forms))))
      (values form (nreverse (car captures))))))

(defun compile-ir-function (graph &key hooks)
  "Compile lowered GRAPH into a native zero-warning host closure capturing runtime backings."
  (multiple-value-bind (form captures) (emit-ir-lisp graph :hooks hooks)
    (if captures
        (let* ((syms (mapcar #'car captures))
               (vals (mapcar #'cdr captures))
               (factory (compile nil `(lambda ,syms ,form))))
          (apply factory vals))
        (compile nil form))))

(defun lower-barrier-fast-spec (spec &key (passes (default-lowering-passes)))
  "Compile a declarative collector BARRIER-FAST-SPEC plist into an effect-annotated IR graph
and run PASSES (Stratum evaporation, GVN/CSE fusion, dead-op & unused old-load elision).
Returns (VALUES optimized-graph pass-log)."
  (let ((kind (getf spec :kind)))
    (ecase kind
      ((:g1-satb-pre-plus-card-refinement :iso-strong-dlg-g1)
       (let* ((g (make-ir-graph kind '(model loc src-addr dst-addr)))
              (p-model (ir-param g 'model))
              (p-loc (ir-param g 'loc))
              (p-src (ir-param g 'src-addr))
              (p-dst (ir-param g 'dst-addr))
              (satb-p (not (null (getf spec :satb-active-p))))
              (old-id (ir-old-load g p-model p-loc))
              (c-satb (ir-const g satb-p))
              (reg-desc (getf spec :region-indexer-desc))
              (card-desc (getf spec :card-indexer-desc))
              (same-reg (ir-same-granule-p g reg-desc p-src p-dst))
              (cross-reg (ir-op g :not (list same-reg)))
              (card-idx (ir-indexer-index g card-desc p-src)))
         ;; Speculative old-load is consumed ONLY under SATB-P; when SATB is inactive,
         ;; DEAD-OP-ELISION-PASS evaporates BOTH the guard AND the :OLD-LOAD!
         (ir-guard-effect g c-satb :satb-enqueue (list old-id))
         ;; Cross-region filter -> card dirty hook (GVN merges shared (- src base) with card-idx!)
         (ir-guard-effect g cross-reg :card-dirty (list card-idx))
         (run-lowering-pipeline g passes)))
      (:lxr-object-coalescing
       (let* ((g (make-ir-graph kind '(model loc obj-start)))
              (p-model (ir-param g 'model))
              (p-loc (ir-param g 'loc))
              (p-obj (ir-param g 'obj-start))
              (old-id (ir-old-load g p-model p-loc))
              (c-one (ir-const g 1))
              (logged-spatial (getf spec :logged-spatial-desc))
              (prev (ir-stratum-atomic-or g logged-spatial p-obj c-one))
              (first-p (ir-op g :zerop (list prev))))
         (declare (ignore old-id))
         ;; LXR does not consume old-value -> :OLD-LOAD elided automatically!
         (ir-guard-effect g first-p :lxr-snapshot (list p-obj))
         (run-lowering-pipeline g passes)))
      ((:card-write :va-card-write)
       (let* ((g (make-ir-graph kind '(src-addr)))
              (p-src (ir-param g 'src-addr))
              (c-one (ir-const g 1)))
         (ir-stratum-set g (getf spec :card-spatial-desc) p-src c-one)
         (run-lowering-pipeline g passes))))))

(defun verify-lowering-equivalence (level1-fn level0-fn test-cases
                                    &key snapshot-fn reset-fn (equal-fn #'equal))
  "Differential validator: runs LEVEL1-FN and LEVEL0-FN over identical TEST-CASES
(each a list of arguments) and verifies identical return values and state snapshots."
  (loop for args in test-cases
        for idx from 0 do
    (when reset-fn (funcall reset-fn))
    (let ((r1 (multiple-value-list (apply level1-fn args)))
          (s1 (when snapshot-fn (funcall snapshot-fn))))
      (when reset-fn (funcall reset-fn))
      (let ((r0 (multiple-value-list (apply level0-fn args)))
            (s0 (when snapshot-fn (funcall snapshot-fn))))
        (unless (funcall equal-fn r1 r0)
          (error 'lowering-equivalence-error
                 :case-index idx :expected r1 :actual r0
                 :detail "Level-0 return values diverged from Level-1"))
        (when snapshot-fn
          (unless (funcall equal-fn s1 s0)
            (error 'lowering-equivalence-error
                   :case-index idx :expected s1 :actual s0
                   :detail "Level-0 post-state diverged from Level-1"))))))
  t)
