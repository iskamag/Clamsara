(in-package #:clamsara.maclina-guest)

(defmethod initialize-instance :after ((client guest-runtime) &key)
  (setf (memory-client (adapter:runtime-memory client)) client
        (guest-actor-root-source client) (adapter:make-client-root-source client)))
(defun program-id (client code kind)
  (or (gethash code (program-ids client))
      (setf (gethash code (program-ids client))
            (vector-push-extend (vector kind code) (programs client)))))
(defun function-record (client id module environment &optional name)
  (with-guest-roots client ((mod module) (env environment) (nm name))
    (let ((function (allocate client gm:+function+ 48)))
      (setf (raw client function 16) id
            (field client function 24) mod
            (field client function 32) env
            (field client function 40) nm)
      function)))
(defun function-program (client function)
  (aref (programs client) (raw client (check-kind client function gm:+function+) 16)))

(defun call-bytecode (client template function arguments)
  (let ((cursor (target-cursor client)))
    (unwind-protect (vm:call-bytecode client template function arguments)
      (fill (control-targets client) nil :start cursor :end (target-cursor client))
      (setf (target-cursor client) cursor))))
(defmethod vm:make-entry-handle ((client guest-runtime) target)
  (let ((index (target-cursor client)))
    (when (= index (length (control-targets client))) (error "Control target capacity exhausted"))
    (let ((generation (incf (target-serial client))))
      (unless (typep generation '(unsigned-byte 64)) (error "Control target generation exhausted"))
      (setf (aref (control-targets client) index) target
            (aref (target-generations client) index) generation)
      (incf (target-cursor client))
      (let ((handle (allocate client gm:+control+ 32)))
        (setf (raw client handle 16) index (raw client handle 24) generation) handle))))
(defmethod vm:entry-target ((client guest-runtime) handle)
  (check-kind client handle gm:+control+)
  (let* ((index (raw client handle 16)) (generation (raw client handle 24))
         (target (aref (control-targets client) index)))
    (unless (and target (= generation (aref (target-generations client) index)))
      (error "Control target is outside its dynamic extent"))
    target))
(defmethod vm:parse-key-arguments
    ((client guest-runtime) activation module nfixed count allowp start stack sp nargs argsi)
  (maclina.vm-shared:parse-key-args
   nfixed count allowp start stack sp nargs argsi nil
   :literal-reader (lambda (unused index)
                     (declare (ignore unused)) (vm:literal-value client activation module index))
   :allow-other-keys-predicate
   (lambda (key) (and (eql (guest-kind client key) gm:+symbol+)
                     (eq (source-symbol client key) :allow-other-keys)))))
(defmethod vm:binding-symbols ((client guest-runtime) list)
  (loop for tail = list then (language:cdr-value client tail) while tail
        collect (source-symbol client (language:car-value client tail))))
(defmethod vm:binding-values ((client guest-runtime) list)
  (loop for tail = list then (language:cdr-value client tail) while tail
        collect (language:car-value client tail)))

(defmethod language:call-with-evaluation ((client guest-runtime) thunk)
  (let ((roots (guest-roots client)) (context (literal-context client)))
    (unwind-protect (funcall thunk)
      (when (hosted-idle-p client)
        (setf (guest-roots client) roots (literal-context client) context)))))
(defmethod maclina.compile:call-with-literal-context ((client guest-runtime) module thunk)
  (let* ((cell (vector nil)) (memo (make-array 16 :adjustable t :fill-pointer 0))
         (context (vector cell (make-hash-table :test #'eq) memo))
         (previous (literal-context client)))
    ;; These cells are compiler roots until the enclosing evaluation publishes
    ;; its result. Guest functions own the resulting module/literal graph.
    (push cell (guest-roots client))
    (push memo (guest-roots client))
    (setf (gethash module (source-modules client)) cell
          (literal-context client) context
          (aref cell 0) (allocate client gm:+module+ 32))
    (let ((literals (make-vector client (length (machine:literals module)))))
      (setf (field client (aref cell 0) 16) literals))
    (unwind-protect (funcall thunk) (setf (literal-context client) previous))))
(defmethod maclina.compile:load-constant ((client guest-runtime) value environment)
  (declare (ignore environment))
  (let ((context (literal-context client)))
    (import-literal client value (aref context 1) (aref context 2))))
(defmethod maclina.compile:load-function ((client guest-runtime) function environment)
  (declare (ignore environment))
  (function-record client (program-id client function :bytecode)
                   (aref (aref (literal-context client) 0) 0) nil))
(defmethod maclina.compile:store-literal ((client guest-runtime) module index value)
  (if (or (gm:guest-reference-p value) (null value) (eq value t)
          (guest-fixnum-p value) (characterp value))
      (progn
        (setf (vector-ref client (field client (aref (gethash module (source-modules client)) 0) 16) index)
              (language:check-value client value))
        ;; The native bank retains link descriptors only, never guest literals.
        (setf (aref (machine:literals module) index) :managed-literal))
      (setf (aref (machine:literals module) index) value)))

(defmethod machine:compute-instance-function ((client guest-runtime) (template machine:function))
  ;; This is a compiler entry thunk, not a guest function value. After entry,
  ;; both the activation and all guest-callable functions are managed records.
  ;; Root incoming guest ARGUMENTS across FUNCTION-RECORD in case it triggers GC!
  (lambda (&rest arguments)
    (if arguments
        (let ((arg-vec (coerce arguments 'vector)))
          (call-with-roots client arg-vec
            (lambda (roots)
              (let* ((cell (gethash (machine:module template) (source-modules client)))
                     (function (function-record client (program-id client template :bytecode)
                                                (aref cell 0) nil)))
                (call-bytecode client template function (coerce roots 'list))))))
        (let* ((cell (gethash (machine:module template) (source-modules client)))
               (function (function-record client (program-id client template :bytecode)
                                          (aref cell 0) nil)))
          (call-bytecode client template function nil)))))
(defmethod vm:literal-value ((client guest-runtime) activation module index)
  (declare (ignore module))
  (vector-ref client (field client (field client activation 24) 16) index))
(defmethod vm:map-activation-roots ((client guest-runtime) visitor source location)
  (vm:visit-root visitor source location))
(defmethod vm:closure-ref ((client guest-runtime) activation index)
  (vector-ref client (field client activation 32) index))
(defmethod vm:closure-size ((client guest-runtime) function)
  (machine:environment-size (aref (function-program client function) 1)))
(defmethod machine:make-closure ((client guest-runtime) template &optional environment)
  (call-with-roots client (vector template nil)
    (lambda (roots)
      (call-with-roots client (or environment #())
        (lambda (captures)
          (setf (aref roots 1) (make-vector client (vm:closure-size client (aref roots 0))))
          (dotimes (i (length captures))
            (setf (vector-ref client (aref roots 1) i) (aref captures i)))
          (function-record client (raw client (aref roots 0) 16)
                           (field client (aref roots 0) 24) (aref roots 1)))))))
(defmethod vm:initialize-closure-environment ((client guest-runtime) closure values)
  (loop for value in values for i from 0
        do (setf (vector-ref client (field client closure 32) i) value)))
(defmethod vm:make-lexical-cell ((client guest-runtime) value)
  (with-guest-roots client ((val value))
    (let ((cell (allocate client gm:+cell+ 32)))
      (setf (field client cell 16) val) cell)))
(defmethod vm:lexical-cell-value ((client guest-runtime) cell) (field client cell 16))
(defmethod (setf vm:lexical-cell-value) (value (client guest-runtime) cell)
  (setf (field client cell 16) value))
(defmethod vm:resolve-function-designator ((client guest-runtime) environment designator)
  (if (eql (guest-kind client designator) gm:+function+) designator
      (clostrum:fdefinition client environment (source-symbol client designator))))
(defun checked-primitive-values (client &rest values)
  ;; A named receiver avoids allocating a closure per primitive call. The
  ;; temporary MV list is neither retained nor passed to a guest allocator.
  (declare (dynamic-extent values))
  (dolist (value values) (language:check-value client value))
  (values-list values))
(defmethod vm:call-function ((client guest-runtime) function arguments)
  (dolist (argument arguments) (language:check-value client argument))
  (let ((program (function-program client function)))
    (ecase (aref program 0)
      (:primitive
       (multiple-value-call #'checked-primitive-values client
         (apply (aref program 1) arguments)))
      (:bytecode (call-bytecode client (aref program 1) function arguments)))))
(defmethod language:invoke ((client guest-runtime) function arguments)
  (vm:call-function client (vm:resolve-function-designator client (language:environment client) function)
                    arguments))

(defun function-name (client value)
  (if (language:cons-value-p client value)
      (let ((operator (source-symbol client (language:car-value client value)))
            (tail (language:cdr-value client value)))
        (unless (and (eq operator 'setf) (null (language:cdr-value client tail)))
          (error "Invalid function name"))
        (list 'setf (source-symbol client (language:car-value client tail))))
      (source-symbol client value)))
(defun declaration-syntax (client value)
  ;; This conversion belongs to the compiler environment protocol. It is not
  ;; available as a data-export or guest computation operation.
  (cond ((language:cons-value-p client value)
         (cons (declaration-syntax client (language:car-value client value))
               (declaration-syntax client (language:cdr-value client value))))
        ((eql (guest-kind client value) gm:+symbol+) (source-symbol client value))
        (t value)))
(defmethod language:export-value ((client guest-runtime) value)
  (declare (ignore value))
  (error "Guest data is not exported to host backing; use direct guest access or WRITE-GUEST"))

(defun adapt-primitive (client name function)
  (cond
    ((member name '(+ - * / 1+ 1- = /= < > <= >= zerop plusp minusp oddp evenp
                   mod rem floor ceiling truncate round abs min max expt sqrt
                   ash logand logior logxor lognot))
     (let ((predicate-p (member name '(= /= < > <= >= zerop plusp minusp oddp evenp)))
           (two-val-p (member name '(floor ceiling truncate round))))
       (flet ((wrap-result (r1 r2)
                (if two-val-p
                    (with-guest-roots client ((g1 (host->guest-number client r1)))
                      (let ((g2 (host->guest-number client r2)))
                        (values g1 g2)))
                    (host->guest-number client r1))))
         (lambda (&rest arguments)
           (declare (dynamic-extent arguments))
           ;; Zero-consing 1-arg / 2-arg paths + immediate 61-bit fixnum fast path!
           (let ((a1 (first arguments))
                 (a2 (second arguments))
                 (rest2 (cddr arguments)))
             (cond
               ((and arguments (null (cdr arguments)))
                (let ((h1 (if (guest-fixnum-p a1) a1 (guest-number->host client a1))))
                  (if predicate-p
                      (funcall function h1)
                      (multiple-value-bind (r1 r2) (funcall function h1)
                        (wrap-result r1 r2)))))
               ((and (cdr arguments) (null rest2))
                (let ((h1 (if (guest-fixnum-p a1) a1 (guest-number->host client a1)))
                      (h2 (if (guest-fixnum-p a2) a2 (guest-number->host client a2))))
                  (if predicate-p
                      (funcall function h1 h2)
                      (multiple-value-bind (r1 r2) (funcall function h1 h2)
                        (wrap-result r1 r2)))))
               ((every #'guest-fixnum-p arguments)
                (if predicate-p
                    (apply function arguments)
                    (multiple-value-bind (r1 r2) (apply function arguments)
                      (wrap-result r1 r2))))
               (t
                (let ((decoded (mapcar (lambda (x) (guest-number->host client x)) arguments)))
                  (if predicate-p
                      (apply function decoded)
                      (multiple-value-bind (r1 r2) (apply function decoded)
                        (wrap-result r1 r2)))))))))))
    ((eq name 'get-internal-real-time)
     (lambda () (host->guest-number client (get-internal-real-time))))
    ((eq name '%report-time)
     (lambda (start)
       (format *trace-output* "~&Elapsed ~,3F seconds~%"
               (/ (- (get-internal-real-time) (guest-number->host client start))
                  internal-time-units-per-second))))
    ((eq name 'eql)
     (lambda (a b) (guest-eql client a b)))
    ((eq name 'symbolp)
     (lambda (value) (or (null value) (eq value t) (eql (guest-kind client value) gm:+symbol+))))
    ((eq name 'numberp) (lambda (value) (guest-number-p client value)))
    ((eq name 'integerp) (lambda (value) (guest-integer-p client value)))
    ((eq name 'rationalp) (lambda (value) (guest-rational-p client value)))
    ((eq name 'floatp) (lambda (value) (guest-float-p client value)))
    ((eq name 'realp) (lambda (value) (guest-real-p client value)))
    ((eq name 'complexp) (lambda (value) (guest-complex-p client value)))
    ((eq name 'fdefinition)
     (lambda (value) (clostrum:fdefinition client (language:environment client) (function-name client value))))
    ((equal name '(setf fdefinition))
     (lambda (value name)
       (setf (clostrum:fdefinition client (language:environment client) (function-name client name)) value)))
    ((eq name 'proclaim)
     (lambda (value) (language:proclaim-declaration client (declaration-syntax client value))))
    ((member name '(symbol-value boundp makunbound))
     (lambda (symbol)
       (let* ((source (source-symbol client symbol))
              (constant (or (null source) (eq source t) (keywordp source))))
         (case name
           (symbol-value (if constant symbol (funcall function source)))
           (boundp (or constant (funcall function source)))
           (makunbound
            (when constant (error "Cannot unbind a constant"))
            (funcall function source) symbol)))))
    ((equal name '(setf symbol-value))
     (lambda (value symbol)
       (let ((source (source-symbol client symbol)))
         (when (or (null source) (eq source t) (keywordp source)) (error "Cannot set a constant"))
         (funcall function value source))))
    ((eq name 'print)
     (lambda (value &optional (stream *standard-output*))
       (terpri stream) (write-guest client value stream) (write-char #\Space stream) value))
    ((eq name 'error)
     (lambda (&rest arguments)
       (dolist (argument arguments) (write-guest client argument *error-output*) (terpri *error-output*))
       (error "Guest ERROR")))
    (t function)))
(defmethod (setf clostrum:fdefinition) :around (value (client guest-runtime) environment name)
  (call-next-method
   (if (functionp value)
       (function-record client (program-id client (adapt-primitive client name value) :primitive) nil nil)
       (language:check-value client value))
   client environment name))

(defun install-arrays-and-symbols (client)
  (let ((environment (language:environment client)))
    (setf (aref (constant-names client) 0) (import-string client "NIL")
          (aref (constant-names client) 1) (import-string client "T"))
    (flet ((install (name code) (setf (clostrum:fdefinition client environment name) code)))
      (install 'make-array
               (lambda (dimension &rest keys)
                 (unless (evenp (length keys)) (error "Odd number of array options"))
                 (let ((initial nil))
                   (loop for (key value) on keys by #'cddr do
                     (case (source-symbol client key)
                       (:initial-element (setf initial value))
                       (:element-type (unless (eq value t) (error "Specialized arrays are not yet implemented")))
                       (otherwise (error "Unsupported array option"))))
                   (make-vector client dimension initial))))
      (install 'svref (lambda (array index) (vector-ref client array index)))
      (install '(setf svref) (lambda (value array index) (setf (vector-ref client array index) value)))
      (install 'aref (lambda (array index) (vector-ref client array index)))
      (install '(setf aref) (lambda (value array index) (setf (vector-ref client array index) value)))
      (install 'array-dimension
               (lambda (array axis) (unless (zerop axis) (error "Invalid axis")) (vector-length client array)))
      (install 'symbol-name
               (lambda (symbol)
                 (cond ((null symbol) (aref (constant-names client) 0))
                       ((eq symbol t) (aref (constant-names client) 1))
                       (t (field client (check-kind client symbol gm:+symbol+) 24)))))
      (install 'symbol-package
               (lambda (symbol)
                 (if (or (null symbol) (eq symbol t)) (import-package client (find-package :cl))
                     (field client (check-kind client symbol gm:+symbol+) 32))))
      (install 'functionp (lambda (object) (eql (guest-kind client object) gm:+function+)))
      (install 'vectorp (lambda (object) (or (eql (guest-kind client object) gm:+vector+)
                                            (eql (guest-kind client object) gm:+string+))))
      (install 'make-string
               (lambda (length &rest keys)
                 (check-type length (integer 0))
                 (unless (evenp (length keys)) (error "Odd number of string options"))
                 (let ((initial #\Space))
                   (loop for (key value) on keys by #'cddr do
                     (unless (eq (source-symbol client key) :initial-element)
                       (error "Unsupported string option"))
                     (setf initial value))
                   (check-type initial character)
                   (let ((string (allocate client gm:+string+ (+ 24 (* length 4)))))
                     (setf (raw client string 16) length)
                     (dotimes (i length string) (setf (string-ref client string i) initial))))))
      (install 'char (lambda (string index) (string-ref client string index)))
      (install '(setf char) (lambda (value string index) (setf (string-ref client string index) value)))
      ;; Rich managed runtime library: numeric tower, hash-tables, records, equality, strings, and list ops.
      (install 'eql (lambda (a b) (guest-eql client a b)))
      (install 'rationalp (lambda (x) (guest-rational-p client x)))
      (install 'floatp (lambda (x) (guest-float-p client x)))
      (install 'realp (lambda (x) (guest-real-p client x)))
      (install 'complexp (lambda (x) (guest-complex-p client x)))
      (install 'numerator (lambda (x)
                            (cond ((guest-ratio-p client x) (field client x 16))
                                  ((guest-integer-p client x) x)
                                  (t (error "Not a guest rational")))))
      (install 'denominator (lambda (x)
                              (cond ((guest-ratio-p client x) (field client x 24))
                                    ((guest-integer-p client x) 1)
                                    (t (error "Not a guest rational")))))
      (install 'realpart (lambda (x)
                           (cond ((guest-complex-p client x) (field client x 16))
                                 ((guest-real-p client x) x)
                                 (t (error "Not a guest number")))))
      (install 'imagpart (lambda (x)
                           (cond ((guest-complex-p client x) (field client x 24))
                                 ((guest-single-float-p client x) (make-guest-single-float client 0.0f0))
                                 ((guest-double-float-p client x) (make-guest-double-float client 0.0d0))
                                 ((guest-real-p client x) 0)
                                 (t (error "Not a guest number")))))
      (dolist (op '(ash logand logior logxor lognot))
        (install op (fdefinition op)))
      (install 'complex (lambda (re &optional (im 0))
                          (host->guest-number client (complex (guest-number->host client re)
                                                              (guest-number->host client im)))))
      (install 'float (lambda (n &optional proto)
                        (host->guest-number client
                                            (if proto
                                                (float (guest-number->host client n)
                                                       (guest-number->host client proto))
                                                (float (guest-number->host client n))))))
      (install 'char= (lambda (a b) (char= a b)))
      (install 'string= (lambda (a b) (guest-string= client a b)))
      (install 'equal (lambda (a b) (guest-equal client a b)))
      (install 'make-record (lambda (tag length &optional initial) (make-guest-record client tag length initial)))
      (install 'record-p (lambda (x) (guest-record-p client x)))
      (install 'record-tag (lambda (r) (guest-record-tag client r)))
      (install 'record-length (lambda (r) (guest-record-length client r)))
      (install 'record-ref (lambda (r i) (guest-record-ref client r i)))
      (install '(setf record-ref) (lambda (v r i) (setf (guest-record-ref client r i) v)))
      (install 'make-hash-table
               (lambda (&rest keys)
                 (when (oddp (length keys))
                   (error "Odd number of keyword arguments to MAKE-HASH-TABLE"))
                 (let ((size 16))
                   (loop for (k v) on keys by #'cddr do
                     (let ((ksym (source-symbol client k)))
                       (case ksym
                         (:size
                          (unless (and (guest-fixnum-p v) (>= v 0))
                            (error "MAKE-HASH-TABLE :SIZE must be a non-negative fixnum"))
                          (setf size v))
                         (:test
                          (let ((tsym (if (eql (guest-kind client v) gm:+symbol+)
                                          (source-symbol client v)
                                          nil)))
                            (unless (or (null tsym) (member tsym '(eq eql equal)))
                              (error "Unsupported MAKE-HASH-TABLE :TEST"))))
                         (otherwise nil))))
                   (make-guest-hash-table client size))))
      (install 'hash-table-p (lambda (x) (guest-hash-table-p client x)))
      (install 'hash-table-count (lambda (ht) (guest-hash-table-count client ht)))
      (install 'gethash (lambda (key ht &optional default) (guest-gethash client key ht default)))
      (install '(setf gethash) (lambda (val key ht &optional default)
                                 (setf (guest-gethash client key ht default) val)))
      (install 'remhash (lambda (key ht) (guest-remhash client key ht)))
      (install 'clrhash (lambda (ht) (guest-clrhash client ht)))
      (install 'recv-inbox (lambda () (aref (guest-inbox client) 0))))))

(defclass guest-family (genimmix)
  ((minors :initform 0 :reader adapter:minor-count)
   (majors :initform 0 :reader adapter:major-count)))
(defmethod collect-body :around ((family guest-family) roots)
  (let ((majors (adapter:major-count family)))
    (multiple-value-prog1 (call-next-method)
      (when (= majors (adapter:major-count family)) (incf (slot-value family 'minors))))))
(defmethod collect-major-body :before ((family guest-family) roots)
  (declare (ignore roots)) (incf (slot-value family 'majors)))

(defmethod allocation-refill-actions ((family g1-collector)) '(:normal :major))
(defmethod adapter:minor-count ((family g1-collector))
  (+ (g1-young-pauses family) (g1-mixed-pauses family)))
(defmethod adapter:major-count ((family g1-collector))
  (g1-full-collections family))

(defmethod allocation-refill-actions ((family claimore-collector)) '(:normal :major))
(defmethod adapter:minor-count ((family claimore-collector))
  (+ (claimore-mgc-pauses family) (claimore-ovc-pauses family)))
(defmethod adapter:major-count ((family claimore-collector))
  (claimore-full-collections family))

(defun make-guest-runtime (&key (collector :genimmix)
                                (nursery-bytes 32768) (mature-bytes (* 16 32768))
                                (region-size 32768) (region-count 24)
                                (client-class 'guest-runtime)
                                (stack-size 65536))
  "Construct a Maclina guest runtime backed by :GENIMMIX (default), :G1, :ISO-G1, or :CLAIMORE."
  (ecase collector
    (:genimmix
     (let* ((domain (make-hosted-domain :class 'adapter:lisp-domain))
            (end (+ nursery-bytes mature-bytes))
            (memory (change-class (gm:make-guest-memory domain end) 'guest-memory))
            (nursery (make-bounded-bump-allocator memory 0 nursery-bytes 32768))
            (mature (make-immix-allocator memory nursery-bytes end :block-size 32768 :line-size 128))
            (barrier (make-immix-line-barrier mature))
            (family (progn (bind-write-barrier memory barrier)
                           (change-class
                            (construct-family
                             'genimmix-family
                             (make-family-components
                              :nursery nursery :mature mature :barrier barrier
                              :host (make-host-capabilities :write-barrier t)))
                            'guest-family)))
            (client (adapter:make-client family memory :class client-class
                                         :stack-size stack-size)))
       (install-arrays-and-symbols client)
       client))
    (:g1
     (let* ((domain (adapter:make-scoped-lisp-domain))
            (end (* region-size region-count))
            (memory (change-class (gm:make-guest-memory domain end) 'guest-memory))
            (rspace (make-region-space memory 0 end :region-size region-size :grain 16 :card-size 256))
            (barrier (make-g1-barrier rspace))
            (family (progn (bind-write-barrier memory barrier)
                           (construct-family
                            'g1-family
                            (make-family-components
                             :space rspace :barrier barrier
                             :max-eden-regions 2 :tenuring-threshold 2
                             :host (make-host-capabilities :write-barrier t)))))
            (client (adapter:make-client family memory :class client-class
                                         :stack-size stack-size)))
       (install-arrays-and-symbols client)
       client))
    (:iso-g1
     (let* ((domain (adapter:make-scoped-lisp-domain))
            (end (* region-size region-count))
            (memory (change-class (gm:make-guest-memory domain end) 'guest-memory))
            (rspace (make-region-space memory 0 end :region-size region-size :grain 16 :card-size 256))
            (barrier (make-iso-g1-barrier rspace))
            (family (progn (bind-write-barrier memory barrier)
                           (construct-family
                            'iso-g1-family
                            (make-family-components
                             :space rspace :barrier barrier
                             :max-eden-regions 2 :tenuring-threshold 2
                             :host (make-host-capabilities
                                    :write-barrier t :atomic-side-metadata t :scoped-stop t)))))
            (actor (iso-register-actor family (make-iso-actor :main :max-local-regions 2)))
            (client (adapter:make-client family memory :class client-class
                                         :stack-size stack-size
                                         :initargs (list :actor actor))))
       (install-arrays-and-symbols client)
       client))
    (:claimore
     (let* ((domain (adapter:make-scoped-lisp-domain))
            (end (* region-size region-count))
            (memory (change-class (gm:make-guest-memory domain end) 'guest-memory))
            (cspace (make-claimore-space memory 0 end :block-size region-size :grain 16 :blocks-per-mb 8))
            (barrier (make-claimore-barrier cspace))
            (family (progn (bind-write-barrier memory barrier)
                           (construct-family
                            'claimore-family
                            (make-family-components
                             :space cspace :barrier barrier
                             :host (make-host-capabilities
                                    :write-barrier t :atomic-side-metadata t :off-heap-table t :scoped-stop t)))))
            (nursery (claimore-register-nursery family (make-claimore-nursery :main :max-nursery-blocks 4)))
            (client (adapter:make-client family memory :class client-class
                                         :stack-size stack-size
                                         :initargs (list :nursery nursery))))
       (install-arrays-and-symbols client)
       client))))

;;; Multi-actor Iso+G1 Maclina simulation cluster!
(defclass iso-maclina-cluster ()
  ((domain :initarg :domain :reader cluster-domain)
   (memory :initarg :memory :reader cluster-memory)
   (family :initarg :family :reader cluster-family)
   (actors :initarg :actors :reader cluster-actors)))

(defun make-iso-maclina-cluster (&key (actor-ids '(:actor-1 :actor-2))
                                      (region-size 32768) (region-count 32)
                                      (max-local-regions 2) (stack-size 65536))
  "Create a multi-actor Maclina Lisp cluster sharing one Iso+G1 heap and symbol table."
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (* region-size region-count))
         (tables (make-instance 'guest-shared-tables))
         (memory (change-class (gm:make-guest-memory domain end) 'guest-memory))
         (rspace (make-region-space memory 0 end :region-size region-size :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (family (progn (bind-write-barrier memory barrier)
                       (construct-family
                        'iso-g1-family
                        (make-family-components
                         :space rspace :barrier barrier
                         :max-eden-regions 2 :tenuring-threshold 2
                         :host (make-host-capabilities
                                :write-barrier t :atomic-side-metadata t :scoped-stop t)))))
         (clients nil))
    (setf (memory-shared-tables memory) tables)
    (dolist (id actor-ids)
      (let* ((actor (iso-register-actor family (make-iso-actor id :max-local-regions max-local-regions)))
             (client (adapter:make-client family memory :class 'guest-runtime
                                          :stack-size stack-size
                                          :initargs (list :actor actor :shared-tables tables))))
        (install-arrays-and-symbols client)
        (push (cons id client) clients)))
    (make-instance 'iso-maclina-cluster
                   :domain domain :memory memory :family family
                   :actors (nreverse clients))))

(defun cluster-actor (cluster id)
  (or (cdr (assoc id (cluster-actors cluster) :test #'eql))
      (error "No actor ~S in cluster" id)))

(defun iso-send-value (from-client to-client value)
  "Publish VALUE under Iso Strong DLG from FROM-CLIENT and deliver to TO-CLIENT's inbox.
Validates value ownership, domain/entity access, and rejects foreign-actor private objects."
  (let* ((family (adapter:runtime-family from-client))
         (domain (collector-domain family))
         (from-actor (guest-actor from-client))
         (to-actor (guest-actor to-client))
         (memory (adapter:runtime-memory from-client))
         (rspace (g1-space family)))
    (unless (eq family (adapter:runtime-family to-client))
      (error "Actors do not share one Iso+G1 cluster"))
    (language:check-value from-client value)
    (require-access domain nil)
    (when (typep domain 'scoped-protection-domain)
      (require-entity-access domain (iso-actor-id from-actor))
      (require-entity-access domain (iso-actor-id to-actor)))
    (multiple-value-bind (addr ptr) (reference-address memory value)
      (when (and ptr (not (region-object-public-p rspace addr)))
        (let ((r (region-of rspace addr)))
          (unless (eql (region-owner-actor r) (iso-actor-id from-actor))
            (error 'clamsara-error
                   :message "Iso isolation violation: cannot send another actor's private object")))))
    (iso-publish-value family value from-actor)
    (setf (aref (guest-inbox to-client) 0) value)
    value))

(defun cluster-collect-actor (cluster actor-id)
  "Run an independent actor-local GC on ACTOR-ID without pausing other actors."
  (let* ((client (cluster-actor cluster actor-id))
         (family (cluster-family cluster)))
    (maclina.vm-cross:call-with-execution
     (adapter:runtime-execution client)
     (lambda ()
       (iso-collect-local family (guest-actor client) (guest-actor-root-source client))))))

(defun cluster-collect-global (cluster &key (major nil))
  "Run a global G1 Young/Mixed or Full GC across all actors in CLUSTER."
  (let ((family (cluster-family cluster))
        (domain (cluster-domain cluster)))
    (acquire-protection domain family)
    (unwind-protect
         (if major (collect-major family domain) (collect family domain))
      (unless (eq (collector-phase family) :failed)
        (release-protection domain family)))))

(defun adapter:make-runtime (&rest arguments)
  "Construct the Clamsara-owned guest runtime; no host-backed guest objects."
  (apply #'make-guest-runtime arguments))
