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
            (call-bytecode client template (function-record client id (aref cell 0) nil) nil)
            (let ((function nil))
              (with-shadow-root-frame (client stack base nargs)
                (loop for arg in arguments for k fixnum from base
                      do (setf (svref stack k) arg))
                (setf function (function-record client id (aref cell 0) nil))
                (loop for tail on arguments for k fixnum from base
                      do (setf (car tail) (svref stack k))))
              (call-bytecode client template function arguments)))))))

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
  (let ((ncap (if environment (length environment) 0)))
    (declare (type fixnum ncap))
    (with-shadow-root-frame (client stack base (+ 2 ncap))
      (setf (svref stack base) template
            (svref stack (+ base 1)) nil)
      (when environment
        (dotimes (i ncap)
          (setf (svref stack (+ base 2 i)) (aref environment i))))
      (setf (svref stack (+ base 1))
            (make-vector client (vm:closure-size client (svref stack base))))
      (let ((env-vec (svref stack (+ base 1))))
        (dotimes (i ncap)
          (setf (vector-ref client env-vec i) (svref stack (+ base 2 i)))))
      (let ((tmpl (svref stack base)))
        (function-record client (raw client tmpl 16)
                         (field client tmpl 24)
                         (svref stack (+ base 1)))))))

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

;;; Compatibility subclass for profiler tools (constructed directly via :CLASS, zero change-class).
(defclass guest-family (genimmix) ())

;;; Open EQL-specialized collector-heap construction protocol over BUILD-COLLECTOR-PLAN
;;; (all 8 v21 collectors: :genimmix, :g1, :iso-g1, :iso-dlg-r, :claimore, :claimore-dlg-r, :c4, :lxr).
(defun make-guest-memory-instance (domain bytes &optional shared-tables)
  (let ((memory (gm:make-guest-memory domain bytes :class 'guest-memory)))
    (when shared-tables
      (setf (memory-shared-tables memory) shared-tables))
    memory))

(defun round-claimore-bytes (region-size region-count &optional (blocks-per-sb 8))
  (let ((blocks (* blocks-per-sb (max 1 (ceiling region-count blocks-per-sb)))))
    (* region-size blocks)))

(defgeneric mutator-context-id (context)
  (:method ((ctx iso-actor)) (iso-actor-id ctx))
  (:method ((ctx claimore-nursery)) (nursery-id ctx))
  (:method (ctx) ctx))

(defgeneric mutator-context-initarg (context)
  (:method ((ctx iso-actor)) :actor)
  (:method ((ctx claimore-nursery)) :nursery)
  (:method (ctx) (declare (ignore ctx)) nil))

(defgeneric make-guest-collector-heap (collector &key nursery-bytes mature-bytes
                                                   region-size region-count
                                                   shared-tables)
  (:documentation "Construct (VALUES family memory initargs) for a Maclina guest runtime."))

(defmethod make-guest-collector-heap ((collector (eql :genimmix))
                                      &key (nursery-bytes 32768) (mature-bytes (* 16 32768))
                                           shared-tables &allow-other-keys)
  (let* ((domain (make-hosted-domain :class 'adapter:lisp-domain))
         (end (+ nursery-bytes mature-bytes))
         (memory (make-guest-memory-instance domain end shared-tables))
         (nursery (make-bounded-bump-allocator memory 0 nursery-bytes 32768))
         (mature (make-immix-allocator memory nursery-bytes end :block-size 32768 :line-size 128))
         (barrier (make-immix-line-barrier mature)))
    (bind-write-barrier memory barrier)
    (values (make-genimmix nursery mature barrier :class 'guest-family) memory nil)))

(defmethod make-guest-collector-heap ((collector (eql :g1))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (* region-size region-count))
         (memory (make-guest-memory-instance domain end shared-tables))
         (plan (build-collector-plan :g1 memory domain
                                     :base 0 :total-bytes end
                                     :region-size region-size :card-size 256 :grain 16)))
    (values plan memory nil)))

(defmethod make-guest-collector-heap ((collector (eql :iso-g1))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (* region-size region-count))
         (memory (make-guest-memory-instance domain end shared-tables))
         (plan (build-collector-plan :iso-g1 memory domain
                                     :base 0 :total-bytes end
                                     :region-size region-size :card-size 256 :grain 16))
         (actor (collector-make-mutator-context plan :main)))
    (values plan memory (list :actor actor))))

(defmethod make-guest-collector-heap ((collector (eql :iso-dlg-r))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (* region-size region-count))
         (memory (gm:provision-color-banks (make-guest-memory-instance domain end shared-tables) '(1)))
         (plan (build-collector-plan :iso-dlg-r memory domain
                                     :base 0 :total-bytes end
                                     :region-size region-size :card-size 256 :grain 16))
         (actor (collector-make-mutator-context plan :main)))
    (values plan memory (list :actor actor))))

(defmethod make-guest-collector-heap ((collector (eql :claimore))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (round-claimore-bytes region-size region-count 8))
         (memory (make-guest-memory-instance domain end shared-tables))
         (plan (build-collector-plan :claimore memory domain
                                     :base 0 :total-bytes end
                                     :block-size region-size :grain 16
                                     :blocks-per-mb 4 :mbs-per-sb 2))
         (nursery (collector-make-mutator-context plan :main)))
    (values plan memory (list :nursery nursery))))

(defmethod make-guest-collector-heap ((collector (eql :claimore-dlg-r))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (round-claimore-bytes region-size region-count 8))
         (memory (gm:provision-color-banks (make-guest-memory-instance domain end shared-tables) '(1)))
         (plan (build-collector-plan :claimore-dlg-r memory domain
                                     :base 0 :total-bytes end
                                     :block-size region-size :grain 16
                                     :blocks-per-mb 4 :mbs-per-sb 2))
         (nursery (collector-make-mutator-context plan :main)))
    (values plan memory (list :nursery nursery))))

(defmethod make-guest-collector-heap ((collector (eql :c4))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (* region-size region-count))
         (memory (gm:provision-color-banks (make-guest-memory-instance domain end shared-tables) '(1 2 3)))
         (plan (build-collector-plan :c4 memory domain
                                     :base 0 :total-bytes end
                                     :region-size region-size :card-size 256 :grain 16)))
    (values plan memory nil)))

(defmethod make-guest-collector-heap ((collector (eql :lxr))
                                      &key (region-size 32768) (region-count 24)
                                           shared-tables &allow-other-keys)
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (end (* region-size region-count))
         (memory (make-guest-memory-instance domain end shared-tables))
         (plan (build-collector-plan :lxr memory domain
                                     :base 0 :total-bytes end
                                     :block-size region-size :line-size 128 :grain 16)))
    (values plan memory nil)))

(defun make-guest-runtime (&key (collector :genimmix)
                                (nursery-bytes 32768) (mature-bytes (* 16 32768))
                                (region-size 32768) (region-count 24)
                                (client-class 'guest-runtime)
                                (stack-size 65536))
  "Construct a Maclina guest runtime backed by any of the 8 v21 collectors:
:GENIMMIX (default), :G1, :ISO-G1, :ISO-DLG-R, :CLAIMORE, :CLAIMORE-DLG-R, :C4, or :LXR."
  (multiple-value-bind (family memory initargs)
      (make-guest-collector-heap collector
                                 :nursery-bytes nursery-bytes :mature-bytes mature-bytes
                                 :region-size region-size :region-count region-count)
    (let ((client (adapter:make-client family memory :class client-class
                                       :stack-size stack-size :initargs initargs)))
      (install-guest-primitives client)
      client)))

(defclass iso-maclina-cluster ()
  ((domain :initarg :domain :reader cluster-domain)
   (memory :initarg :memory :reader cluster-memory)
   (family :initarg :family :reader cluster-family)
   (mode :initarg :mode :initform :strong-dlg :reader cluster-mode)
   (actors :initarg :actors :reader cluster-actors)))

(defgeneric cluster-mode-family (mode)
  (:method ((mode (eql :strong-dlg))) :iso-g1)
  (:method ((mode (eql :dlg-r))) :iso-dlg-r)
  (:method ((mode (eql :claimore-dlg-r))) :claimore-dlg-r))

(defun make-iso-maclina-cluster (&key (actor-ids '(:actor-1 :actor-2))
                                      (mode :strong-dlg)
                                      (region-size 32768) (region-count 32)
                                      (max-local-regions 2) (stack-size 65536))
  "Create a multi-actor Maclina Lisp cluster sharing one Iso+G1 (:STRONG-DLG),
Iso+DLG-r (:DLG-R), or Claimore+DLG-r (:CLAIMORE-DLG-R) heap."
  (declare (ignore max-local-regions))
  (let* ((domain (adapter:make-scoped-lisp-domain))
         (fam-kw (cluster-mode-family mode))
         (dlg-r-p (member mode '(:dlg-r :claimore-dlg-r)))
         (end (if (eq fam-kw :claimore-dlg-r)
                  (round-claimore-bytes region-size region-count 8)
                  (* region-size region-count)))
         (tables (make-instance 'guest-shared-tables))
         (memory (make-guest-memory-instance domain end tables))
         (family (progn
                   (when dlg-r-p (gm:provision-color-banks memory '(1)))
                   (build-collector-plan fam-kw memory domain
                                         :base 0 :total-bytes end
                                         :region-size region-size :card-size 256
                                         :block-size region-size :grain 16
                                         :blocks-per-mb 4 :mbs-per-sb 2)))
         (clients nil))
    (dolist (id actor-ids)
      (let* ((ctx (collector-make-mutator-context family id))
             (kw (mutator-context-initarg ctx))
             (client (adapter:make-client family memory :class 'guest-runtime
                                          :stack-size stack-size
                                          :initargs (list kw ctx :shared-tables tables))))
        (install-guest-primitives client)
        (when dlg-r-p
          ;; Public shared mailbox cell so DLG-r guards stored private references lazily.
          (setf (svref (guest-mailbox client) 0) (allocate client gm:+cons+ 32 t)))
        (push (cons id client) clients)))
    (make-instance 'iso-maclina-cluster
                   :domain domain :memory memory :family family :mode mode
                   :actors (nreverse clients))))

(defun cluster-actor (cluster id)
  (or (cdr (assoc id (cluster-actors cluster) :test #'eql))
      (error "No actor ~S in cluster" id)))

(defgeneric check-actor-domain-access (domain actor-id)
  (:method (domain actor-id) (declare (ignore domain actor-id)) (values))
  (:method ((domain scoped-protection-domain) actor-id)
    (require-entity-access domain actor-id)))

(defun iso-send-value (from-client to-client value)
  "Publish VALUE from FROM-CLIENT and deliver to TO-CLIENT's inbox.
Under Strong DLG (:ISO-G1), eagerly publishes VALUE; under DLG-r (:ISO-DLG-R or
:CLAIMORE-DLG-R), stores VALUE into TO-CLIENT's public mailbox cell so the write
barrier guards it lazily."
  (let* ((family (adapter:runtime-family from-client))
         (domain (collector-domain family))
         (from-ctx (guest-mutator-context from-client))
         (to-ctx (guest-mutator-context to-client))
         (memory (adapter:runtime-memory from-client))
         (space (plan-mature family)))
    (unless (eq family (adapter:runtime-family to-client))
      (error "Actors do not share one multi-actor cluster"))
    (language:check-value from-client value)
    (require-access domain nil)
    (check-actor-domain-access domain (mutator-context-id from-ctx))
    (check-actor-domain-access domain (mutator-context-id to-ctx))
    (multiple-value-bind (addr ptr) (reference-address memory value)
      (when (and ptr (not (pub-object-public-p space addr)))
        (unless (eql (pub-owner-actor space addr) (mutator-context-id from-ctx))
          (error 'clamsara-error
                 :message "Actor isolation violation: cannot send another actor's private object"))))
    (let ((mailbox (svref (guest-mailbox to-client) 0)))
      (if mailbox
          (setf (field from-client mailbox 16) value)
          (progn
            (collector-publish-shared family value from-ctx)
            (setf (aref (guest-inbox to-client) 0) value))))
    value))

(defun cluster-collect-actor (cluster actor-id)
  "Run an independent actor-local / nursery GC on ACTOR-ID without pausing other actors."
  (let* ((client (cluster-actor cluster actor-id))
         (family (cluster-family cluster)))
    (maclina.vm-cross:call-with-execution
     (adapter:runtime-execution client)
     (lambda ()
       (collector-collect-minor family (guest-actor-root-source client)
                                :owner (guest-mutator-context client))))))

(defun cluster-collect-global (cluster &key (major nil))
  "Run a global Young/Minor or Full/Major GC across all actors in CLUSTER."
  (let ((family (cluster-family cluster))
        (domain (cluster-domain cluster)))
    (with-protection (domain family)
      (if major (collect-major family domain) (collect family domain)))))

(defun adapter:make-runtime (&rest arguments)
  "Construct the Clamsara-owned guest runtime; no host-backed guest objects."
  (apply #'make-guest-runtime arguments))
