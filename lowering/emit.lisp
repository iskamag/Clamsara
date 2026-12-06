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
              ,(second ins)))
      (:array-u64-read
       `(aref ,(%intern-capture captures "ARR" (getf attrs :array)) ,(first ins)))
      (:array-u64-bit-set
       (let ((arr (%intern-capture captures "ARR" (getf attrs :array)))
             (widx (first ins))
             (bit (second ins))
             (val (third ins)))
         `(let ((mask (the (unsigned-byte 64) (ash 1 ,bit))))
            (setf (aref ,arr ,widx)
                  (if (zerop ,val)
                      (logandc2 (aref ,arr ,widx) mask)
                      (logior (aref ,arr ,widx) mask)))
            ,val)))
      (:mem-u8-read
       `(,(find-symbol "MEM-U8" "CLAMSARA.MEMORY-PROTOCOL")
         ,(%intern-capture captures "SPACE" (getf attrs :space)) ,(first ins)))
      (:mem-u8-write
       `(setf (,(find-symbol "MEM-U8" "CLAMSARA.MEMORY-PROTOCOL")
               ,(%intern-capture captures "SPACE" (getf attrs :space)) ,(first ins))
              ,(second ins)))
      (:mem-atomic-or-u8
       `(,(find-symbol "MEM-ATOMIC-OR-U8" "CLAMSARA.MEMORY-PROTOCOL")
         ,(%intern-capture captures "SPACE" (getf attrs :space))
         ,(first ins) ,(second ins) :relaxed))
      (:mem-atomic-or-u64
       `(,(find-symbol "MEM-ATOMIC-OR-U64" "CLAMSARA.MEMORY-PROTOCOL")
         ,(%intern-capture captures "SPACE" (getf attrs :space))
         ,(first ins) ,(second ins) :acq-rel))
      (:pte-dirty-p
       `(if (,(find-symbol "PAGE-DIRTY-P" "CLAMSARA.MEMORY-PROTOCOL")
             ,(%intern-capture captures "SPACE" (getf attrs :space)) ,(first ins))
            1 0))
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
