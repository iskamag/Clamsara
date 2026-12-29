(defpackage #:clamsara.lisp-client
  (:use #:cl)
  (:export #:client #:environment #:evaluate-form #:cons-value #:cons-value-p
           #:car-value #:cdr-value #:export-value #:install-environment
           #:install-cons-library #:proclaim-declaration #:load-source
           #:invoke #:call-with-evaluation #:check-value
           #:string-value-p #:sequence-length #:character-at
           #:symbol-plist-value #:make-record-value #:record-value-p
           #:record-tag-value #:record-ref-value))
(in-package #:clamsara.lisp-client)

;;; Language facilities depend on this client, not on a collector, address,
;;; arena, or interpreter's storage layout. Allocation-capable Lisp algorithms
;;; are compiled by EVALUATE-FORM so the execution implementation owns locals.
(defclass client () ())
(defmethod trucler:describe-variable :around ((client client) environment (name symbol))
  (declare (ignore environment))
  (if (keywordp name)
      (make-instance 'trucler:constant-variable-description :name name :value name)
      (call-next-method)))
(defgeneric environment (client))
(defgeneric evaluate-form (client form))
(defgeneric call-with-evaluation (client thunk)
  (:method (client thunk) (declare (ignore client)) (funcall thunk)))
(defgeneric check-value (client value)
  (:method (client value) (declare (ignore client)) value))
(defgeneric invoke (client function arguments)
  (:method (client function arguments)
    (apply (if (symbolp function)
               (clostrum:fdefinition client (environment client) function) function)
           arguments)))
(defgeneric cons-value (client car cdr))
(defgeneric cons-value-p (client object))
(defgeneric car-value (client object))
(defgeneric cdr-value (client object))
(defgeneric (setf car-value) (value client object))
(defgeneric (setf cdr-value) (value client object))
(defgeneric string-value-p (client object)
  (:method (client object) (declare (ignore client)) (stringp object)))
(defgeneric sequence-length (client object)
  (:method (client object)
    (declare (ignore client)) (check-type object vector) (length object)))
(defgeneric character-at (client object index)
  (:method (client object index) (declare (ignore client)) (char object index)))
(defgeneric symbol-plist-value (client symbol)
  (:method (client symbol) (declare (ignore client)) (symbol-plist symbol)))
(defgeneric (setf symbol-plist-value) (value client symbol)
  (:method (value client symbol) (declare (ignore client)) (setf (symbol-plist symbol) value)))
(defgeneric make-record-value (client tag length &optional initial)
  (:method (client tag length &optional initial)
    (declare (ignore client))
    (let ((vec (make-array (1+ length) :initial-element initial)))
      (setf (svref vec 0) tag)
      vec)))
(defgeneric record-value-p (client object)
  (:method (client object) (declare (ignore client)) (simple-vector-p object)))
(defgeneric record-tag-value (client record)
  (:method (client record) (declare (ignore client)) (svref record 0)))
(defgeneric record-ref-value (client record index)
  (:method (client record index) (declare (ignore client)) (svref record (1+ index))))
(defgeneric (setf record-ref-value) (value client record index)
  (:method (value client record index) (declare (ignore client)) (setf (svref record (1+ index)) value)))
(defgeneric export-value (client object)
  (:documentation "Copy guest data to host syntax or external output. Never used
to execute guest list algorithms. Preserve sharing and cycles."))

(defmethod common-macro-definitions:get-setf-expansion
    ((client client) place &optional environment)
  (extrinsicl:get-setf-expansion client (or environment (environment client))
                                #'funcall place))

(defun proclaim-declaration (client declaration)
  (let ((environment (environment client)))
    (destructuring-bind (kind &rest arguments) declaration
      (case kind
        (special (dolist (name arguments) (clostrum:make-variable client environment name)))
        ((inline notinline)
         (dolist (name arguments)
           (setf (clostrum:operator-inline client environment name) kind)))
        (optimize (clostrum:proclaim-optimize client environment arguments))
        (declaration
         (dolist (name arguments) (setf (clostrum:proclamation client environment name) name)))
        (ftype
         (dolist (name (cdr arguments))
           (setf (clostrum:operator-ftype client environment name) (car arguments))))
        (otherwise
         (let ((type (if (eq kind 'type) (pop arguments) kind)))
           (dolist (name arguments)
             (setf (clostrum:variable-type client environment name) type)))))))
  (values))

(defun expand-defstruct-form (form)
  "Expand standard (DEFSTRUCT name slot...) into managed record definitions."
  (destructuring-bind (op name-and-options &rest slot-specs) form
    (declare (ignore op))
    (let* ((name (if (consp name-and-options) (car name-and-options) name-and-options))
           (slots (mapcar (lambda (spec)
                            (if (consp spec)
                                (list (car spec) (cadr spec))
                                (list spec nil)))
                          slot-specs))
           (pkg (symbol-package name))
           (ctor (intern (format nil "MAKE-~A" name) pkg))
           (pred (intern (format nil "~A-P" name) pkg))
           (rec (gensym "REC")))
      `(progn
         (defun ,ctor (&key ,@slots)
           (let ((,rec (%make-record ',name ,(length slots) nil)))
             ,@(loop for (slot nil) in slots for i from 0
                     collect `(setf (%record-ref ,rec ,i) ,slot))
             ,rec))
         (defun ,pred (object)
           (and (%record-p object) (eq (%record-tag object) ',name)))
         ,@(loop for (slot nil) in slots for i from 0
                 for acc = (intern (format nil "~A-~A" name slot) pkg)
                 nconc `((defun ,acc (object) (%record-ref object ,i))
                         (defun (setf ,acc) (value object)
                           (setf (%record-ref object ,i) value))))
         ',name))))

(defun install-environment (client)
  (let ((environment (environment client)))
    (flet ((install (name function)
             (setf (clostrum:fdefinition client environment name) function)))
      (do-external-symbols (name :common-lisp)
        (when (special-operator-p name)
          (clostrum:make-special-operator client environment name t))
        (let ((macro (common-macro-definitions:macro-function name)))
          (when macro
            (setf (clostrum:macro-function client environment name)
                  (let ((macro macro))
                    (lambda (form environment)
                      (let ((common-macro-definitions:*client* client))
                        (funcall macro form environment))))))))
      ;; Compile-time host macro definitions produce guest-compiled expansions.
      (setf (clostrum:macro-function client environment 'defmacro)
            (lambda (form env)
              (declare (ignore env))
              (destructuring-bind (op name lambda-list &body body) form
                (declare (ignore op))
                (let* ((fvar (gensym "FORM"))
                       (evar (gensym "ENV"))
                       (expander (compile nil
                                          `(lambda (,fvar ,evar)
                                             (declare (ignore ,evar))
                                             (destructuring-bind ,lambda-list (cdr ,fvar)
                                               ,@body)))))
                  (setf (clostrum:macro-function client environment name) expander))
                `(quote ,name))))
      (setf (clostrum:macro-function client environment 'defconstant)
            (lambda (form env)
              (declare (ignore env))
              (destructuring-bind (op name value &optional doc) form
                (declare (ignore op doc))
                `(progn (proclaim '(special ,name)) (setq ,name ,value) ',name))))
      (setf (clostrum:macro-function client environment 'defstruct)
            (lambda (form env)
              (declare (ignore env))
              (expand-defstruct-form form)))
      #+sbcl
      (let ((qq (macro-function 'sb-int:quasiquote)))
        (when qq
          (setf (clostrum:macro-function client environment 'sb-int:quasiquote) qq)))
      (clostrum:make-constant client environment nil nil)
      (clostrum:make-constant client environment t t)
      ;; These operations consume only immediate scalars. There is deliberately
      ;; no catch-all host fallback for functions that traverse/allocate data.
      (dolist (name '(+ - * / 1+ 1- = /= < > <= >= zerop plusp minusp oddp evenp
                     mod rem floor ceiling truncate round abs min max expt sqrt sin cos
                     eq eql not null values error numberp integerp symbolp
                     characterp code-char char-code identity get-internal-real-time
                     fresh-line terpri))
        (install name (fdefinition name)))
      (clostrum:make-constant client environment 'internal-time-units-per-second
                             internal-time-units-per-second)
      (install 'cons (lambda (a d) (cons-value client a d)))
      (install 'consp (lambda (x) (cons-value-p client x)))
      (install 'stringp (lambda (x) (string-value-p client x)))
      (install 'symbol-plist (lambda (s) (symbol-plist-value client s)))
      (install '(setf symbol-plist) (lambda (v s) (setf (symbol-plist-value client s) v)))
      (install '%make-record (lambda (tag len &optional init) (make-record-value client tag len init)))
      (install '%record-p (lambda (x) (record-value-p client x)))
      (install '%record-tag (lambda (r) (record-tag-value client r)))
      (install '%record-ref (lambda (r i) (record-ref-value client r i)))
      (install '(setf %record-ref) (lambda (v r i) (setf (record-ref-value client r i) v)))
      (install '%sequence-length (lambda (x) (sequence-length client x)))
      (install '%string-equal
               (lambda (a b)
                 (and (= (sequence-length client a) (sequence-length client b))
                      (loop for i below (sequence-length client a)
                            always (char= (character-at client a i) (character-at client b i))))))
      (install 'car (lambda (x) (car-value client x)))
      (install 'cdr (lambda (x) (cdr-value client x)))
      (install '(setf car) (lambda (v x) (setf (car-value client x) v)))
      (install '(setf cdr) (lambda (v x) (setf (cdr-value client x) v)))
      (install 'rplaca (lambda (x v) (setf (car-value client x) v) x))
      (install 'rplacd (lambda (x v) (setf (cdr-value client x) v) x))
      (install 'fdefinition
               (lambda (name) (clostrum:fdefinition client environment (export-value client name))))
      (install '(setf fdefinition)
               (lambda (value name)
                 (setf (clostrum:fdefinition client environment (export-value client name)) value)))
      (install 'proclaim
               (lambda (declaration) (proclaim-declaration client (export-value client declaration))))
      (install 'funcall
               (lambda (function &rest arguments)
                 (invoke client function arguments)))
      (install 'apply
               (lambda (function &rest arguments)
                 (unless arguments (error "APPLY needs a final argument list"))
                 ;; Host argument marshaling does not allocate guest objects.
                 ;; The callee publishes these values before any guest allocation;
                 ;; no detached copy is read again after invoking it.
                 (let ((last (car (last arguments))))
                   (invoke client function
                           (nconc (butlast arguments)
                                  (loop while last
                                        collect (car-value client last)
                                        do (setf last (cdr-value client last))))))))
      (install 'print
               (lambda (value &optional stream) (print (export-value client value) stream) value))
      ;; TIME is implementation-defined. Measure elapsed time and preserve all
      ;; values; do not replace the benchmark's call with a no-op macro.
      (install '%report-time
               (lambda (start)
                 (format *trace-output* "~&Elapsed ~,3F seconds~%"
                         (/ (- (get-internal-real-time) start) internal-time-units-per-second))))
      (setf (clostrum:macro-function client environment 'time)
            (lambda (form environment)
              (declare (ignore environment))
              (destructuring-bind (operator expression) form
                (declare (ignore operator))
                (let ((start (gensym)))
                  `(let ((,start (get-internal-real-time)))
                     (multiple-value-prog1 ,expression (%report-time ,start))))))))
  client))

(defun install-cons-library (client)
  (let ((*package* (find-package :clamsara.lisp-client)))
    (load-source client (asdf:system-relative-pathname :clamsara "lisp/cons.lisp")))
  client)

(defun load-source (client path)
  (with-open-file (stream path)
    (loop with results = nil
          for form = (read stream nil stream) until (eq form stream)
          do (setf results (multiple-value-list (evaluate-form client form)))
          finally (return (values-list results)))))
