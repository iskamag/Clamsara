;;;; src/workload/setup.lisp -- concrete hosted workload construction.
;;;;
;;;; This is the single construction path used by workload smoke/acceptance
;;;; callers.  It does not create a private heap or bypass the configuration
;;;; builder: roots, address-space, object model, semispaces, barrier and
;;;; mutator are all the ordinary CLAMSARA construction services.

(in-package #:clamsara)

(defstruct (workload-runtime
            (:constructor %make-workload-runtime))
  roots root-provider root-token configuration context environment
  model clients plan coordinator address-space from-space to-space)

(defun make-workload-runtime-receiver ()
  "Reserve a caller-owned record before MAKE-WORKLOAD-RUNTIME installation.
No services are constructed here. Keep this receiver across unknown exits to
retain the exact services published before Maclina setup begins."
  (%make-workload-runtime))

(defun %fresh-workload-runtime-receiver-p (receiver)
  (and (workload-runtime-p receiver)
       (null (workload-runtime-roots receiver))
       (null (workload-runtime-root-provider receiver))
       (null (workload-runtime-root-token receiver))
       (null (workload-runtime-configuration receiver))
       (null (workload-runtime-context receiver))
       (null (workload-runtime-environment receiver))
       (null (workload-runtime-model receiver))
       (null (workload-runtime-clients receiver))
       (null (workload-runtime-plan receiver))
       (null (workload-runtime-coordinator receiver))
       (null (workload-runtime-address-space receiver))
       (null (workload-runtime-from-space receiver))
       (null (workload-runtime-to-space receiver))))

(defun make-workload-runtime
    (&key (base 4096) (extent (* 32 1024 1024)) (quantum 16)
          (page-size 256) (object-capacity nil)
          (max-object-bytes (* 8 1024 1024))
          (root-capacity 131072) (root-provider-capacity 4)
          (stack-size 65536)
          (execution :workload) (allocation-domain :default)
          plan-factory plan-extent receiver)
  "Construct a real workload environment.

The default plan is the SemiSpace reference collector over two equal `extent`
byte spaces.  A benchmark that compares collectors may instead supply
PLAN-FACTORY (a function of the whole space, the metadata domains, and the
already-constructed roots/coordinator/diagnostics/registry) and PLAN-EXTENT
(the total managed byte extent).  This setup provisions fixed CONS/STRUCT kinds
and the host model's opaque variable-size generic, single-float and integer
array kinds, plus scan-zero bignums with immediate sign/limb words. Variable
sizes use opaque rules and indexed layouts, never a slot vector proportional to
element count. STACK-SIZE is the explicit cold Maclina VM stack capacity.
Staged consumers supply their own construction-owned fixed scratch; the model
retains eight stage descriptors without reserving private payload copies.

Supply a fresh MAKE-WORKLOAD-RUNTIME-RECEIVER to retain ownership across unknown
Maclina installation exits. Before setup executes, that exact record holds the
environment, configuration, contexts and all constructed services. Original
ERROR/THROW exits are unchanged and do not acknowledge teardown. This receipt
does not promise recovery of an earlier unknown construction/registration exit."
  (when (and receiver (not (%fresh-workload-runtime-receiver-p receiver)))
    (error 'workload-capability-error :operation 'make-workload-runtime
           :reason :runtime-receiver-not-fresh))
  (unless (typep stack-size '(integer 0 #.most-positive-fixnum))
    (error 'workload-capability-error :operation 'make-workload-runtime
           :reason :invalid-stack-size))
  (unless (and (plusp extent) (plusp quantum) (zerop (mod extent quantum))
               (zerop (mod base quantum)) (> extent (* 2 quantum)))
    (error 'workload-capability-error :operation 'make-workload-runtime
           :reason :invalid-geometry))
  (unless (typep (1- (ash 1 +workload-limb-bits+)) 'fixnum)
    (error 'workload-capability-error :operation 'make-workload-runtime
           :reason :unsupported-host-limb-width))
  (let* ((required-object-capacity (ceiling (* 2 extent) quantum))
         ;; The default SemiSpace plan traces one copying role per cycle; the
         ;; two equal halves share direct-index offset zero.  Its work capacity
         ;; is one role's quantum cells, not the whole managed extent.
         (required-work-capacity (ceiling extent quantum))
         (effective-object-capacity (or object-capacity
                                        required-object-capacity))
         (runtime (or receiver (make-workload-runtime-receiver))))
    (unless (and (integerp effective-object-capacity)
                 (>= effective-object-capacity required-object-capacity))
      (error 'workload-capability-error :operation 'make-workload-runtime
             :reason (list :object-capacity-too-small
                           effective-object-capacity
                           required-object-capacity)))
    ;; Reserve the supplied identity before extensible cold constructors or
    ;; a caller plan factory can reenter. An earlier unknown construction exit
    ;; keeps this reservation; it never makes the same receiver fresh again.
    (setf (workload-runtime-configuration runtime) :constructing)
    (let* ((finalizer-capacity 128)
           (semi-domain-0
           (make-metadata-domain :base base :limit (+ base extent)
                                 :granularity quantum))
         (semi-domain-1
           (make-metadata-domain :base (+ base extent)
                                 :limit (+ base (* 2 extent))
                                 :granularity quantum))
         (semi-from
           (make-semispace-space
            :name :from :object-start-map
            (make-object-start-marks :domain semi-domain-0)
            :forwarding (make-side-forwarding :domain semi-domain-0)
            :extent extent :packing-quantum quantum :role :allocation))
         (semi-to
           (make-semispace-space
            :name :to :object-start-map
            (make-object-start-marks :domain semi-domain-1)
            :forwarding (make-side-forwarding :domain semi-domain-1)
            :extent extent :packing-quantum quantum :role :reserve))
         (roots (make-simulator-root-client
                 :provider-capacity root-provider-capacity
                 ;; Keep application and framework root bounds distinct.
                 :root-capacity (+ root-capacity (* 2 finalizer-capacity))))
         (root-provider (make-workload-root-provider root-capacity))
         (root-token (register-root-provider roots :workload root-capacity
                                             root-provider))
         (coordinator (make-simulator-coordinator
                       roots :stop-capacity 16384 :await-bound 16384))
         (managed-extent (or plan-extent (* 2 extent)))
         (address-space (make-simulator-address-space
                         :base base :byte-extent managed-extent
                         :alignment quantum :page-size page-size
                         :coordinator coordinator))
         (model (make-host-object-model
                 :capacity effective-object-capacity
                 ;; This adapter publishes base encodings, not private host tags.
                 :variant-capacity 0
                 :max-object-bytes max-object-bytes
                 :location-capacity 32 :handle-capacity 2048
                 :external-staging-only-p t
                 :stage-capacity 8 :kind-capacity 16 :slot-capacity 8))
         (cons-kind
           (make-object-kind-description
            model :cons :size-rule 32 :alignment-rule quantum
            :strong-layout '((:identity :car :offset 0)
                             (:identity :cdr :offset 8))))
         ;; Indexed and numeric arrays use private opaque host descriptors.
         ;; The model retains the variable rule and indexed offer; it never
         ;; expands a 500K-element strong-layout vector.
         (array-size-rule (make-host-variable-size-rule
                           :header-bytes 16 :element-bytes 8
                           :element-kind :reference :minimum-elements 0))
         (numeric-array-size-rule
           (make-host-variable-size-rule
            :header-bytes 16 :element-bytes 8
            :element-kind :numeric :minimum-elements 0))
         (array-layout (make-host-indexed-layout
                        :identity-function #'identity
                        :base-offset 16 :element-word-bytes 8
                        :element-strength :strong))
         (array-kind
           (make-object-kind-description
            model :array :size-rule array-size-rule
            :alignment-rule quantum :strong-layout array-layout))
         (single-float-kind
           (make-object-kind-description
            model :array-single-float :size-rule numeric-array-size-rule
            :alignment-rule quantum :strong-layout nil))
         (integer-kind
           (make-object-kind-description
            model :array-integer :size-rule numeric-array-size-rule
            :alignment-rule quantum :strong-layout nil))
         (bignum-kind
           (make-object-kind-description
            model :bignum
            :size-rule (make-host-variable-size-rule
                        :header-bytes 16 :element-bytes 8
                        :element-kind :numeric :minimum-elements 2)
            :alignment-rule quantum :strong-layout nil))
         ;; A structure uses one managed type-tag word and up to seven fields.
         (struct-kind
           (make-object-kind-description
            model :struct :size-rule 64 :alignment-rule quantum
            :strong-layout '((:identity :slot0 :offset 0)
                             (:identity :slot1 :offset 8)
                             (:identity :slot2 :offset 16)
                             (:identity :slot3 :offset 24)
                             (:identity :slot4 :offset 32)
                             (:identity :slot5 :offset 40)
                             (:identity :slot6 :offset 48)
                             (:identity :slot7 :offset 56))))
         (atomics (make-host-atomics))
         (diagnostics (make-simulator-diagnostics))
         (clients (make-simulator-clients
                   :model model :roots roots :coordinator coordinator
                   :address-space address-space :atomics atomics
                   :diagnostics diagnostics))
         (registry (make-sequential-finalizer-registry
                    :capacity finalizer-capacity :root-client roots))
         (plan
           (if plan-factory
               ;; A caller-selected collector owns its own trace geometry: a
               ;; whole-extent provider needs extent/quantum cells, so the
               ;; offered bound stays the full addressable object capacity.
               (funcall plan-factory
                        :base base :byte-extent managed-extent
                        :object-capacity effective-object-capacity
                        :quantum quantum :packing-quantum quantum
                        :trace-capacity effective-object-capacity
                        :conditional-capacity 4096
                        :finalizer-capacity finalizer-capacity
                        :root-client roots :coordinator coordinator
                        :diagnostics diagnostics :registry registry)
               (make-semispace-plan
                :from-space semi-from :to-space semi-to :root-client roots
                :coordinator coordinator :diagnostics diagnostics
                :registry registry :trace-capacity required-work-capacity
                :conditional-capacity 4096
                :finalizer-capacity finalizer-capacity
                :packing-quantum quantum)))
         (configuration (construct-plan plan clients))
         (context (bind-mutator configuration execution allocation-domain))
         (kinds (list :cons (make-workload-kind :cons cons-kind 32 quantum)
                      :array (make-workload-kind
                              :array array-kind
                              (lambda (count) (+ 16 (* count 8))) quantum)
                      :array-single-float
                      (make-workload-kind
                       :array-single-float single-float-kind
                       (lambda (count) (+ 16 (* count 8))) quantum
                       :element-type 'single-float)
                      :array-integer
                      (make-workload-kind
                       :array-integer integer-kind
                       (lambda (count) (+ 16 (* count 8))) quantum
                       :element-type 'integer)
                      :bignum (make-workload-kind
                               :bignum bignum-kind
                               (lambda (count)
                                 (let ((bytes (+ 16 (* count 8))))
                                   (when (> bytes max-object-bytes)
                                     (error 'workload-allocation-error
                                            :operation 'bignum-allocation
                                            :reason :max-object-bytes))
                                   bytes))
                               quantum)
                      :struct (make-workload-kind :struct struct-kind 64 quantum)))
         (environment
           (make-workload-environment
            configuration :execution execution
            :allocation-domain allocation-domain :root-client roots
            :root-provider root-provider :root-token root-token
            :root-locations (workload-provider-temporary-locations
                             root-provider)
            :array-header-bytes 16 :stack-size stack-size
            :kinds kinds)))
      ;; Publish the caller's exact owner before any environment-local native
      ;; method or VM setup effects. Unknown setup exits leave this inventory
      ;; reachable without intercepting/replacing the original exit.
      (setf (workload-runtime-roots runtime) roots
            (workload-runtime-root-provider runtime) root-provider
            (workload-runtime-root-token runtime) root-token
            (workload-runtime-configuration runtime) configuration
            (workload-runtime-context runtime) context
            (workload-runtime-environment runtime) environment
            (workload-runtime-model runtime) model
            (workload-runtime-clients runtime) clients
            (workload-runtime-plan runtime) plan
            (workload-runtime-coordinator runtime) coordinator
            (workload-runtime-address-space runtime) address-space
            (workload-runtime-from-space runtime) (and (not plan-factory) semi-from)
            (workload-runtime-to-space runtime) (and (not plan-factory) semi-to))
      ;; Setup initializes the fixed VM and retargets the provider before any
      ;; source form or benchmark allocation executes.
      (setup-workload-maclina environment)
      runtime)))

(defun %workload-provider-retired-p (provider)
  (not (or (workload-provider-vm provider)
           (workload-provider-client provider)
           (workload-provider-environment provider)
           (workload-provider-locations provider)
           (workload-provider-functions provider)
           (workload-provider-saved-values provider)
           (workload-provider-control-walk provider)
           (workload-provider-census-walk provider)
           (workload-provider-native-cells provider))))

(defun %retain-workload-provider-backing (provider)
  (loop for cell on (provider-retirement-backing (workload-provider-retirement provider))
        for object in (list (workload-provider-vm provider)
                            (workload-provider-client provider)
                            (workload-provider-environment provider)
                            (workload-provider-locations provider)
                            (workload-provider-functions provider)
                            (workload-provider-saved-values provider)
                            (workload-provider-control-walk provider)
                            (workload-provider-census-walk provider)
                            (workload-provider-native-cells provider))
        ;; A retry must not overwrite a detached original with NIL. Before
        ;; the GF starts, any partially copied field still has its provider.
        when (null (car cell)) do (setf (car cell) object)))

(defgeneric retire-workload-root-provider (provider runtime)
  (:documentation "Cold owner retirement after exact runtime close acknowledgements.
The invocation keeps original services/pools through the whole GF, including
qualified ERROR/THROW. A normal :COMPLETE NIL requires all backing detached.
Raw aliases are neither cleared nor guessed released."))

(defmethod retire-workload-root-provider ((provider workload-root-provider) runtime)
  (let ((receipt (workload-provider-retirement provider))
        (configuration (workload-runtime-configuration runtime))
        (environment (workload-runtime-environment runtime)))
    (unless (and (eq provider (workload-runtime-root-provider runtime))
                 (eq runtime (provider-retirement-runtime receipt))
                 (provider-retirement-active-p receipt)
                 (eq :complete (%configuration-state configuration))
                 (null (workload-runtime-root-token runtime))
                 (or (null environment)
                     (and (workload-closed-p environment)
                          (null (workload-extrinsicl-installation environment))))
                 (zerop (workload-provider-frame-count provider))
                 (zerop (workload-provider-native-cell-count provider)))
      (error 'workload-error :operation 'retire-workload-root-provider
             :reason :workload-provider-still-owned))
    ;; Registered root-location loans ended with full unregister ACK. Their
    ;; opaque token identities remain small, expired diagnostics, without a
    ;; source/value link into the retired VM or namespace.
    (let ((locations (workload-provider-locations provider)))
      (when locations
        (loop for location across locations do
          (setf (workload-location-source-kind location) :inactive
                (workload-location-source location) nil
                (workload-location-source-index location) 0
                (workload-location-value location) nil))))
    ;; These are this owner's authored fields. Do not mutate a VM, namespace,
    ;; array backing or walk that a caller may legitimately alias.
    (setf (slot-value provider 'vm) nil
          (slot-value provider 'client) nil
          (slot-value provider 'environment) nil
          (slot-value provider 'locations) nil
          (slot-value provider 'functions) nil
          (slot-value provider 'saved-values) nil
          (slot-value provider 'control-walk) nil
          (slot-value provider 'census-walk) nil
          (slot-value provider 'native-cells) nil)
    (values :complete nil)))

(defun %workload-runtime-services-retired-p (runtime)
  (not (or (workload-runtime-roots runtime)
           (workload-runtime-clients runtime)
           (workload-runtime-plan runtime)
           (workload-runtime-coordinator runtime)
           (workload-runtime-address-space runtime)
           (workload-runtime-from-space runtime)
           (workload-runtime-to-space runtime))))

(defgeneric retire-workload-runtime-services (runtime configuration)
  (:documentation "Cold detachment of this completed runtime's service links.
CONFIGURATION remains exact original custody until the whole invocation returns
:COMPLETE NIL. Raw service aliases, independently held configurations and the
original unbound object-model offer are unaffected."))

(defun %workload-runtime-service-custody-p
    (runtime clients plan roots coordinator address-space spaces)
  (let ((from (workload-runtime-from-space runtime))
        (to (workload-runtime-to-space runtime)))
    ;; NIL is a possible partial-detach result, never an acknowledgement.
    ;; Every still-present authored link must have this actual CFG as custody.
    (and (or (null (workload-runtime-clients runtime))
             (eq clients (workload-runtime-clients runtime)))
         (or (null (workload-runtime-plan runtime))
             (eq plan (workload-runtime-plan runtime)))
         (or (null (workload-runtime-roots runtime))
             (eq roots (workload-runtime-roots runtime)))
         (or (null (workload-runtime-coordinator runtime))
             (eq coordinator (workload-runtime-coordinator runtime)))
         (or (null (workload-runtime-address-space runtime))
             (eq address-space (workload-runtime-address-space runtime)))
         (or (null from) (member from spaces :test #'eq))
         (or (null to) (member to spaces :test #'eq)))))

(defmethod retire-workload-runtime-services ((runtime workload-runtime) configuration)
  (let* ((provider (workload-runtime-root-provider runtime))
         (receipt (workload-provider-retirement provider))
         (clients (%configuration-clients configuration))
         (plan (%configuration-plan configuration))
         (roots (construction-root-client clients))
         (coordinator (construction-stop-coordinator clients))
         (address-space (construction-address-space-client clients))
         (spaces (when (or (workload-runtime-from-space runtime)
                           (workload-runtime-to-space runtime))
                   (%plan-spaces plan)))
         (state (%configuration-state configuration))
         (owner-runtime (provider-retirement-runtime receipt))
         (active-p (provider-retirement-active-p receipt))
         (provider-retired-p (%workload-provider-retired-p provider))
         (custody-empty-p (not (some #'identity (provider-retirement-backing receipt)))))
    ;; Finish every MOP owner/provider projection before the final current
    ;; primitive-field comparison. A query qualifier can reenter and replace
    ;; a public runtime service link; no later query may hide that replacement.
    (unless (and (eq configuration (workload-runtime-configuration runtime))
                 (eq provider (workload-runtime-root-provider runtime))
                 (eq :complete state)
                 (eq runtime owner-runtime) active-p
                 (null (workload-runtime-root-token runtime))
                 provider-retired-p custody-empty-p
                 (%workload-runtime-service-custody-p
                  runtime clients plan roots coordinator address-space spaces))
      (error 'workload-error :operation 'retire-workload-runtime-services
             :reason :workload-runtime-still-owned))
    ;; The exact retained CFG already owns its plan/client service graph.
    ;; Detach authored runtime links only: never clear another owner's fields,
    ;; reservations, registrations, historical coverage or backing.
    (setf (workload-runtime-roots runtime) nil
          (workload-runtime-clients runtime) nil
          (workload-runtime-plan runtime) nil
          (workload-runtime-coordinator runtime) nil
          (workload-runtime-address-space runtime) nil
          (workload-runtime-from-space runtime) nil
          (workload-runtime-to-space runtime) nil)
    (values :complete nil)))

(defun close-workload-runtime (runtime)
  "Collect discharged payload and retire this exact runtime's owned services.
Unknown exits preserve the owner; qualified provider retirement is retryable.
Live results, application roots and installed consumers still refuse close."
  (let* ((provider (workload-runtime-root-provider runtime))
         (receipt (and provider (workload-provider-retirement provider))))
    (unless (workload-runtime-configuration runtime)
      (return-from close-workload-runtime (values)))
    (when receipt
      (when (provider-retirement-active-p receipt)
        (error 'workload-error :operation 'close-workload-runtime
               :reason :workload-close-busy))
      (when (and (provider-retirement-runtime receipt)
                 (not (eq runtime (provider-retirement-runtime receipt))))
        (error 'workload-error :operation 'close-workload-runtime
               :reason :foreign-workload-provider))
      (setf (provider-retirement-runtime receipt) runtime
            (provider-retirement-active-p receipt) t))
    (unwind-protect (%close-workload-runtime runtime)
      (when receipt (setf (provider-retirement-active-p receipt) nil)))))

(defun %close-workload-runtime (runtime)
  "Collect dead workload payload, then release this runtime's owned services.

Close never discards application roots. A live result, global, or explicit
root rejects close while the environment remains open. The caller must release
that root (for example, consume a completed result with WORKLOAD-EVAL NIL)
and retry. The discharge collection may move live objects on rejection."
  (let ((environment (workload-runtime-environment runtime))
        (configuration (workload-runtime-configuration runtime))
        (context (workload-runtime-context runtime))
        (provider (workload-runtime-root-provider runtime)))
    (unless configuration (return-from %close-workload-runtime (values)))
    (when (eq configuration :constructing)
      (error 'workload-error :operation 'close-workload-runtime
             :reason :incomplete-runtime-construction))
    (let ((vm (workload-provider-vm provider))
          (client (and environment (workload-maclina-client environment)))
          (installation (and environment (workload-extrinsicl-installation environment))))
      (when (and installation (not (extrinsicl:cl-installation-releasable-p installation)))
        (error 'workload-error :operation 'close-workload-runtime
               :reason :installed-function-consumers))
      (when (or (plusp (workload-provider-frame-count provider))
                (plusp (workload-provider-native-cell-count provider))
                (and vm (or (plusp (maclina.vm-cross::vm-stack-top vm))
                            (maclina.vm-cross::vm-dynenv-stack vm))))
        (error 'workload-error :operation 'close-workload-runtime
               :reason :active-workload-execution))
      ;; Do not unbind either owned context until the real root set has been
      ;; traced and all application allocations discharged. A failed collection
      ;; or live-root rejection leaves the environment and registrations intact.
      ;; A prior shutdown already in :CLOSING retries its drain/release only.
      (when (eq :published (%configuration-state configuration))
        (let* ((plan (workload-runtime-plan runtime))
               (record (make-cycle-result-record plan)))
          (collect configuration :all :explicit record)
          (unless (eq :complete (cycle-result-status record))
            (error 'workload-error :operation 'close-workload-runtime
                   :reason (list :discharge-status (cycle-result-status record)
                                 (cycle-result-reason record))))
          (multiple-value-bind (live known-p)
              (cycle-result-count record :objects-discovered)
            (unless (and known-p (zerop live)
                         (not (%configuration-has-allocated-objects-p plan)))
              (error 'workload-error :operation 'close-workload-runtime
                     :reason :reachable-objects-not-discharged)))))
      ;; Only successful ordinary discharge admits destructive close. Retain
      ;; the original services before its first full-GF boundary, including
      ;; collector, installation and unregister qualifiers. Unknown exits keep
      ;; custody even after the invocation reservation unwinds.
      (%retain-workload-provider-backing provider)
      (when (eq :published (%configuration-state configuration))
        (when environment (close-workload-environment environment))
        (when context
          (let ((status (unbind-mutator configuration context)))
            (unless (member status '(:unbound :already-unbound))
              (error 'workload-error :operation 'unbind-mutator :reason status)))))
      (multiple-value-bind (status reason) (shutdown-configuration configuration)
        (unless (eq status :complete)
          (error 'workload-error :operation 'close-workload-runtime
                 :reason (list :shutdown-status status reason))))
      ;; No installation is detached on a live-root/VM/collector/shutdown refusal.
      ;; External aliases own explicit installation loans, preflighted above.
      (when installation
        (multiple-value-bind (status reason) (extrinsicl:release-cl-installation installation)
          (unless (member status '(:released :already-released))
            (error 'workload-error :operation 'close-workload-runtime
                   :reason (list :installation-release status reason))))
        (setf (workload-extrinsicl-installation environment) nil))
      ;; These globals are VM ownership roots. Closing an older environment must
      ;; not retire another still-live environment's current client or VM.
      (when (and client (eq client maclina.machine:*client*)) (setf maclina.machine:*client* nil))
      ;; *VM* has declared type VM and is initially unbound upstream. Restore
      ;; that empty ownership state instead of storing a fabricated NIL VM.
      (when (and vm (boundp 'maclina.vm-cross::*vm*) (eq vm maclina.vm-cross::*vm*))
        (makunbound 'maclina.vm-cross::*vm*))
      (when (workload-runtime-root-token runtime)
        (%unregister-root-provider-with-ack
         (workload-runtime-roots runtime)
         (workload-runtime-root-token runtime))
        ;; The complete unregister invocation acknowledged. A later provider
        ;; qualifier exit must not retry this already inactive token.
        (setf (workload-runtime-root-token runtime) nil))
      (multiple-value-call
          (lambda (&optional (status nil status-p) (reason nil reason-p) &rest extra)
            (unless (and status-p reason-p (null extra)
                         (eq status :complete) (null reason)
                         (%workload-provider-retired-p provider))
              (error 'workload-error :operation 'close-workload-runtime
                     :reason (list :provider-retirement status reason))))
        (retire-workload-root-provider provider runtime))
      ;; Full-GF ACK, not physical primary detachment, permits the small
      ;; receipt to drop its original backing. Runtime/provider identities and
      ;; numeric capacity diagnostics remain inspectable.
      (loop for cell on (provider-retirement-backing (workload-provider-retirement provider))
            do (setf (car cell) nil))
      (multiple-value-call
          (lambda (&optional (status nil status-p) (reason nil reason-p) &rest extra)
            (unless (and status-p reason-p (null extra)
                         (eq status :complete) (null reason)
                         (%workload-runtime-services-retired-p runtime))
              (error 'workload-error :operation 'close-workload-runtime
                     :reason (list :runtime-service-retirement status reason))))
        (retire-workload-runtime-services runtime configuration))
      ;; The exact configuration stays custody through full qualified service
      ;; retirement, including a primary detach followed by ERROR/THROW.
      (setf (workload-runtime-environment runtime) nil
            (workload-runtime-context runtime) nil
            (workload-runtime-configuration runtime) nil
            (workload-runtime-root-token runtime) nil)
      (values))))

(defun run-workload-smoke (&key (extent (* 1024 1024)) (stream *standard-output*))
  "Allocate a managed node pair, collect, and report the composed result."
  (let ((runtime (make-workload-runtime :extent extent)))
    (unwind-protect
         (let* ((env (workload-runtime-environment runtime))
                (configuration (workload-runtime-configuration runtime))
                (plan (workload-runtime-plan runtime))
                (root-set
                  (make-workload-root-set
                   env (workload-provider-temporary-locations
                        (workload-runtime-root-provider runtime))))
                (a (workload-eval env `(cons nil nil))))
           ;; Keep both references in registered physical roots across every
           ;; subsequent allocation and barrier slow path.
           (workload-root-place root-set 0 a)
           (let* ((current-a (workload-root-load root-set 0))
                  (b (workload-eval env `(cons ,current-a nil)))
                  (record (make-cycle-result-record plan)))
             (workload-root-place root-set 1 b)
             (collect configuration :all :explicit record)
             ;; The smoke payload has been checked; discharge temporary roots
             ;; before configuration shutdown so reachable-object accounting
             ;; can close cleanly.
             (workload-root-clear root-set 0)
             (workload-root-clear root-set 1)
             ;; VM-CROSS retains the last result list outside BYTECODE-CALL;
             ;; clear it before the discharge cycle as well.
             (let ((vm (workload-provider-vm
                        (workload-runtime-root-provider runtime))))
               (when vm
                 (setf (maclina.vm-cross::vm-values vm) nil
                       (maclina.vm-cross::vm-dynenv-stack vm) nil
                       (maclina.vm-cross::vm-stack-top vm) 0)))
             ;; A second, empty-root cycle reclaims the moved payload.  The
             ;; runtime intentionally rejects shutdown while any object is
             ;; still retained, even if the smoke assertion already passed.
             (let ((discharge (make-cycle-result-record plan)))
               (collect configuration :all :explicit discharge)
               (unless (eq :complete (cycle-result-status discharge))
                 (error 'workload-error :operation 'run-workload-smoke
                        :reason (list :discharge-status
                                      (cycle-result-status discharge)))))
             (multiple-value-bind (moved known-p)
                 (cycle-result-count record :objects-moved)
               (unless (and (eq :complete (cycle-result-status record))
                            known-p (plusp moved))
                 (error 'workload-error :operation 'run-workload-smoke
                        :reason (list :collection-status
                                      (cycle-result-status record)
                                      :objects-moved moved :known-p known-p)))
               (format stream
                       "~&WORKLOAD-SMOKE payload=managed-cons-pair collection=:complete objects-moved=~D~%"
                       moved)
               (list :status :complete :payload :managed-cons-pair
                     :objects-moved moved))))
      (close-workload-runtime runtime))))
