(in-package #:clamsara.maclina-guest)

;;; Maclina VM execution hooks, runtime constructors, and Iso+G1 multi-actor cluster.
(defmethod initialize-instance :after ((client guest-runtime) &key)
  (let ((memory (adapter:runtime-memory client)))
    ;; Only initialize shared-tables once so multi-actor clusters never overwrite state.
    (when (null (memory-shared-tables memory))
      (setf (memory-shared-tables memory) (guest-shared-tables client)))
    (setf (guest-actor-root-source client) (adapter:make-client-root-source client))))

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
    ;; Compiler roots stay live until the enclosing evaluation publishes its result.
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
  ;; Compiler entry thunk: root incoming guest ARGUMENTS on the preallocated shadow
  ;; root stack (zero host vector/closure/list consing) across FUNCTION-RECORD.
  (let ((id (program-id client template :bytecode))
        (module (machine:module template)))
    (lambda (&rest arguments)
      (let* ((cell (gethash module (source-modules client)))
             (nargs (length arguments)))
        (if (zerop nargs)
            (let ((function (function-record client id (aref cell 0) nil)))
              (call-bytecode client template function nil))
            (let* ((stack (guest-root-stack client))
                   (base (guest-root-sp client)))
              (declare (type simple-vector stack) (type fixnum base nargs))
              (when (> (+ base nargs) (length stack))
                (error "Guest shadow root stack overflow"))
              (setf (guest-root-sp client) (+ base nargs))
              (let ((function nil))
                (unwind-protect
                     (progn
                       (loop for arg in arguments for k fixnum from base
                             do (setf (svref stack k) arg))
                       (setf function (function-record client id (aref cell 0) nil))
                       (loop for tail on arguments for k fixnum from base
                             do (setf (car tail) (svref stack k))))
                  (when (hosted-idle-p client)
                    (fill stack nil :start base :end (+ base nargs))
                    (setf (guest-root-sp client) base)))
                (call-bytecode client template function arguments))))))))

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
  ;; Zero-host-consing closure allocation using the shadow root stack directly.
  (let* ((ncap (if environment (length environment) 0))
         (total (+ 2 ncap))
         (stack (guest-root-stack client))
         (base (guest-root-sp client)))
    (declare (type simple-vector stack) (type fixnum ncap total base))
    (when (> (+ base total) (length stack))
      (error "Guest shadow root stack overflow"))
    (setf (guest-root-sp client) (+ base total))
    (unwind-protect
         (progn
           (setf (svref stack base) template
                 (svref stack (+ base 1)) nil)
           (when environment
             (dotimes (i ncap)
               (setf (svref stack (+ base 2 i)) (aref environment i))))
           (let ((size (vm:closure-size client (svref stack base))))
             (setf (svref stack (+ base 1)) (make-vector client size)))
           (let ((env-vec (svref stack (+ base 1))))
             (dotimes (i ncap)
               (setf (vector-ref client env-vec i) (svref stack (+ base 2 i)))))
           (let ((tmpl (svref stack base)))
             (function-record client (raw client tmpl 16)
                              (field client tmpl 24)
                              (svref stack (+ base 1)))))
      (when (hosted-idle-p client)
        (fill stack nil :start base :end (+ base total))
        (setf (guest-root-sp client) base)))))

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

;;; Collector statistics adapters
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

;;; Guest runtime & Iso+G1 multi-actor cluster constructors
(defun make-guest-memory-instance (domain bytes &optional shared-tables)
  (let ((memory (gm:make-guest-memory domain bytes :class 'guest-memory)))
    (when shared-tables
      (setf (memory-shared-tables memory) shared-tables))
    memory))

(defun make-guest-runtime (&key (collector :genimmix)
                                (nursery-bytes 32768) (mature-bytes (* 16 32768))
                                (region-size 32768) (region-count 24)
                                (client-class 'guest-runtime)
                                (stack-size 65536))
  "Construct a Maclina guest runtime backed by :GENIMMIX (default), :G1, :ISO-G1, or :CLAIMORE."
  (multiple-value-bind (family memory initargs)
      (ecase collector
        (:genimmix
         (let* ((domain (make-hosted-domain :class 'adapter:lisp-domain))
                (end (+ nursery-bytes mature-bytes))
                (memory (make-guest-memory-instance domain end))
                (nursery (make-bounded-bump-allocator memory 0 nursery-bytes 32768))
                (mature (make-immix-allocator memory nursery-bytes end :block-size 32768 :line-size 128))
                (barrier (make-immix-line-barrier mature))
                ;; Note: MAKE-GENIMMIX in engine/genimmix.lisp does not yet accept :CLASS;
                ;; promote cleanly to GUEST-FAMILY until Wave 3 adds :CLASS support there.
                (family (progn (bind-write-barrier memory barrier)
                               (change-class (make-genimmix nursery mature barrier) 'guest-family))))
           (values family memory nil)))
        (:g1
         (let* ((domain (adapter:make-scoped-lisp-domain))
                (end (* region-size region-count))
                (memory (make-guest-memory-instance domain end))
                (rspace (make-region-space memory 0 end :region-size region-size :grain 16 :card-size 256))
                (barrier (make-g1-barrier rspace))
                (family (progn (bind-write-barrier memory barrier)
                               (make-g1-collector rspace barrier :max-eden-regions 2 :tenuring-threshold 2))))
           (values family memory nil)))
        (:iso-g1
         (let* ((domain (adapter:make-scoped-lisp-domain))
                (end (* region-size region-count))
                (memory (make-guest-memory-instance domain end))
                (rspace (make-region-space memory 0 end :region-size region-size :grain 16 :card-size 256))
                (barrier (make-iso-g1-barrier rspace))
                (family (progn (bind-write-barrier memory barrier)
                               (make-iso-g1-collector rspace barrier :max-eden-regions 2 :tenuring-threshold 2)))
                (actor (iso-register-actor family (make-iso-actor :main :max-local-regions 2))))
           (values family memory (list :actor actor))))
        (:claimore
         (let* ((domain (adapter:make-scoped-lisp-domain))
                (end (* region-size region-count))
                (memory (make-guest-memory-instance domain end))
                (cspace (make-claimore-space memory 0 end :block-size region-size :grain 16 :blocks-per-mb 8))
                (barrier (make-claimore-barrier cspace))
                (family (progn (bind-write-barrier memory barrier)
                               (make-claimore-collector cspace barrier)))
                (nursery (claimore-register-nursery family (make-claimore-nursery :main :max-nursery-blocks 4))))
           (values family memory (list :nursery nursery)))))
    (let ((client (adapter:make-client family memory :class client-class
                                       :stack-size stack-size :initargs initargs)))
      (install-guest-primitives client)
      client)))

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
         (memory (make-guest-memory-instance domain end tables))
         (rspace (make-region-space memory 0 end :region-size region-size :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (family (progn (bind-write-barrier memory barrier)
                        (make-iso-g1-collector rspace barrier :max-eden-regions 2 :tenuring-threshold 2)))
         (clients nil))
    (dolist (id actor-ids)
      (let* ((actor (iso-register-actor family (make-iso-actor id :max-local-regions max-local-regions)))
             (client (adapter:make-client family memory :class 'guest-runtime
                                          :stack-size stack-size
                                          :initargs (list :actor actor :shared-tables tables))))
        (install-guest-primitives client)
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
    (with-family-protection (family domain)
      (if major (collect-major family domain) (collect family domain)))))

(defun adapter:make-runtime (&rest arguments)
  "Construct the Clamsara-owned guest runtime; no host-backed guest objects."
  (apply #'make-guest-runtime arguments))
