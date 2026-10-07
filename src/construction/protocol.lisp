;;;; src/construction/protocol.lisp -- v14 construction declarations.
;;;;
;;;; This is the dependency-light declaration layer.  It defines the exact
;;;; public construction protocol and builder-owned private seams.  It does
;;;; not install host capability fallbacks.

(in-package #:clamsara)

(defgeneric %construction-storage-owner (object)
  (:documentation "Cold canonical ownership unit for an explicitly inventoried object.
Primitive storage owns itself. A private immutable pool may own canonical
members after proving their actual identity; foreign/forged members reject.
This does not discover reachable objects or grant ownership of arbitrary aliases."))
(defmethod %construction-storage-owner ((object t)) object)

;;; Rejections keep stable machine-readable reasons and the declaration paths
;;; that led to them.  The original condition is retained where one exists.
(define-condition construction-rejected (error)
  ((reason :initarg :reason :reader construction-rejection-reason)
   (paths :initarg :paths :initform nil :reader construction-rejection-paths)
   (cause :initarg :cause :initform nil :reader construction-rejection-cause))
  (:report (lambda (condition stream)
             (format stream "Construction rejected (~S)~@[ at ~S~]~@[; cause: ~A~]"
                     (construction-rejection-reason condition)
                     (construction-rejection-paths condition)
                     (construction-rejection-cause condition)))))

(defclass component () ())

;;; Graph declarations.  NIL is the unique empty proper list; nonempty values
;;; are copied and frozen by the builder after exactly one call.
(defgeneric component-dependencies (component))
(defgeneric component-resources (component))
(defgeneric component-constraints (component))
(defgeneric component-placement-requests (component))
(defgeneric component-barrier-contributions (component))
(defgeneric component-result-contributions (component))
(defgeneric component-cohort (component))
(defgeneric initialize-component (component context))
(defgeneric validate-component (component configuration))
(defgeneric activate-component (component context))
(defgeneric drain-component (component configuration)
  (:documentation "Before any published component deactivation, close or settle
this owner's admitted shutdown obligations without detaching dependency backing.
Return exactly :COMPLETE/NIL or :RETAINED/stable-reason. COMPLETE grants safe
deactivation under this closed configuration; retries are idempotent. A live
consumer remains owned and administratively releasable on RETAINED. The default
component declares no outstanding shutdown obligation; an owner retaining
consumers or operations must supply its own method. Unknown full-generic exits
do not acknowledge readiness, cancel authority or certify absence of effects."))
(defgeneric deactivate-component (component context))

(defmethod component-dependencies ((component component))
  (declare (ignore component)) nil)
(defmethod component-resources ((component component))
  (declare (ignore component)) nil)
(defmethod component-constraints ((component component))
  (declare (ignore component)) nil)
(defmethod component-placement-requests ((component component))
  (declare (ignore component)) nil)
(defmethod component-barrier-contributions ((component component))
  (declare (ignore component)) nil)
(defmethod component-result-contributions ((component component))
  (declare (ignore component)) nil)
(defmethod component-cohort ((component component))
  (declare (ignore component)) nil)
(defmethod initialize-component ((component component) context)
  (declare (ignore component context)) (values))
(defmethod validate-component ((component component) configuration)
  (declare (ignore component configuration)) (values))
(defmethod activate-component ((component component) context)
  (declare (ignore component context)) (values))
(defmethod drain-component ((component component) configuration)
  (declare (ignore component configuration)) (values :complete nil))
(defmethod deactivate-component ((component component) context)
  (declare (ignore component context)) (values))

;;; Private retained-storage ownership seam.  The builder calls this once for
;;; the selected clients and once for every discovered component after all
;;; initialization has completed.  A method names only storage owned by that
;;; object which is retained by the published configuration and which has not
;;; already been registered to another construction resource.  This is an
;;; explicit ownership inventory, not permission for a reflective graph walk.
(defgeneric map-construction-auxiliary-storage (owner function))
(defmethod map-construction-auxiliary-storage ((owner t) function)
  (funcall function owner)
  (values))

(defvar *construction-auxiliary-owner-seen* nil)

(defun %map-construction-auxiliary-once (owner function)
  "Invoke OWNER's explicit mapper once in the current ownership traversal."
  (let ((seen (or *construction-auxiliary-owner-seen*
                  (make-hash-table :test #'eq))))
    (let ((*construction-auxiliary-owner-seen* seen))
      (unless (gethash owner seen)
        ;; Mark before dispatch so an accidental ownership cycle terminates.
        (setf (gethash owner seen) t)
        (map-construction-auxiliary-storage owner function))))
  (values))

(defun %map-construction-cons-storage (tree function)
  "Call FUNCTION once per cons in TREE, but never infer ownership of leaves."
  (labels ((walk (object)
             (when (consp object)
               (funcall function object)
               (walk (car object))
               (walk (cdr object)))))
    (walk tree))
  (values))

;;; Opaque public contribution constructors/describers.
(defgeneric make-resource-contribution
    (component identity representation
     &key placement-identity minimum-physical-bytes logical-entry-bound
       auxiliary-bytes allocation-context exhaustion-action))
(defgeneric describe-resource-contribution (contribution))

(defgeneric make-placement-request
    (component identity minimum-extent preferred-extent maximum-extent
     &key alignment granularity access lifetime mobility reclaimability
       aliasable-p inputs size-function))
(defgeneric describe-placement-request (request))

(defgeneric make-construction-constraint
    (component kind identities &key parameters predicate description))
(defgeneric describe-construction-constraint (constraint))

(defgeneric make-barrier-reservation-claim
    (component resource-designator entry-representation maximum-live-entries))
(defgeneric describe-barrier-reservation-claim (claim))
(defgeneric make-barrier-contribution
    (component identity events
     &key reservation-claims needs-old-p needs-new-p before after
       replacement-policy failure-policy))
(defgeneric describe-barrier-contribution (contribution))

(defgeneric make-result-contribution
    (component kind identity &key description))
(defgeneric describe-result-contribution (contribution))

;;; Builder and lifecycle API.
(defgeneric construct-plan (plan clients))
(defgeneric shutdown-configuration (configuration))
(defgeneric configuration-object-model (configuration))
(defgeneric construction-resource (construction identity))
(defgeneric construction-placement (construction identity))
(defgeneric release-construction-resource (construction identity handle))
(defgeneric construction-cleanup-failure (construction)
  (:documentation "Return NIL, the first retained cleanup ERROR condition, or
:NON-LOCAL-EXIT. A fault leaves construction unacknowledged and older owners
retained. A cleanup ERROR does not replace the original exit. A cleanup
nonlocal exit follows CL transfer semantics and violates the nonfailing contract."))
(defgeneric register-construction-acquisition-abort
    (construction provider kind identity capability)
  (:documentation "Record the current cold acquisition's abort authority before
externally retained effects. KIND is :RESOURCE, :LAYOUT or :OBJECT-MODEL;
resource ID is the declared opaque EQL identity, layout ID is :MANAGED-LAYOUT,
and model ID is :BOUND-OBJECT-MODEL. PROVIDER must be the exact selected owner.
Register once during the complete
provider invocation. NIL is a legal opaque capability. Abort authority remains
usable through all method qualifiers and result capture until the builder's
final authority commit. The returned release
capability may differ; the builder retains it before validation and thereafter
uses only final release authority. The existing owner release operation also
aborts its partial acquisition."))

(defgeneric bind-object-model-for-construction
    (offer layout object-start-bindings construction)
  (:documentation "Return exactly bound-model, final-release-capability. Stateful
owners register abort authority before retained effects. The default preserves
the complete legacy BIND-OBJECT-MODEL operation under its private, failure-atomic
whole-handoff contract; opaque final capabilities may be NIL or differ from
abort capabilities. Neither primary completion nor a returned prefix ACKs the
complete operation."))
(defmethod bind-object-model-for-construction
    ((offer t) layout bindings construction)
  (declare (ignore construction))
  (let ((model (bind-object-model offer layout bindings)))
    (values model (%make-legacy-object-model-binding offer model))))
(defgeneric release-object-model-binding (offer capability configuration)
  (:documentation "Release exact binding acquisition authority after consumer
deactivation, independently of published shutdown. Normal full-GF return is
ACK; refuse held or unknown ownership by signaling, never normal :RETAINED.
The default is only the private legacy no-external-state profile. Stateful or
bulk-owning bindings must supply their owner release operation. Unknown exits
retain capability, original backing and older construction dependencies."))
(defmethod release-object-model-binding ((offer t) capability configuration)
  (declare (ignore offer capability configuration))
  (error 'construction-rejected :reason :unsupported-object-model-binding-release))

;;; Normative managed-layout protocol.  Offers, installed layouts and release
;;; capabilities remain opaque to this declaration layer.
(defgeneric managed-arena-offer (address-space-client))
(defgeneric describe-managed-arena-offer (address-space-client offer))
(defgeneric validate-managed-layout (address-space-client layout))
(defgeneric install-managed-layout (address-space-client layout))
(defgeneric install-managed-layout-for-construction
    (address-space-client layout construction)
  (:documentation "Construction-aware layout installation. The default calls
INSTALL-MANAGED-LAYOUT unchanged. A stateful provider registers abort authority
through CONSTRUCTION before any reservation, mapping or other retained effect."))
(defmethod install-managed-layout-for-construction
    ((address-space-client t) layout construction)
  (declare (ignore construction))
  (install-managed-layout address-space-client layout))
(defgeneric release-managed-layout (address-space-client release-capability))
(defgeneric space-of-reference (layout bound-model start-reference))
(defgeneric space-of-address (layout address)
  (:documentation "Return the installed layout owner of an admitted byte
address, or NIL for a gap/released layout. This bounded route query does not
recognize an object, validate a start, root a source or admit its lifetime.
Location owners use it with an already validated borrowed source address."))
(defgeneric map-managed-layout-ranges (layout function))
(defgeneric prepare-space-ownership-update (layout bound-model range owner))
(defgeneric update-space-ownership (layout commit-capability))

;;; The metadata chapter's exact space-to-authoritative-map declaration.  Space
;;; implementations provide methods; there is deliberately no default method,
;;; so applicability (not a parallel registry) identifies spaces.
(defgeneric space-object-start-map (space))

;;; Builder-owned client selection.  Concrete aggregate clients must implement
;;; every selector used by their graph; no plist or global-variable fallback is
;;; supplied here.
(defgeneric construction-object-model (clients))
(defgeneric construction-stop-coordinator (clients))
(defgeneric construction-address-space-client (clients))
(defgeneric construction-root-client (clients))
(defgeneric construction-atomics-client (clients))
(defgeneric construction-diagnostics-client (clients))
(defgeneric construction-client-profile (clients))

;;; Resource provisioning.  DESCRIPTION is a frozen builder record, and
;;; PLACEMENT is NIL or a (BASE . EXCLUSIVE-LIMIT) pair.  The acquisition must
;;; leave no externally retained state throughout the whole handoff (including
;;; receiver entry/capture) on an unknown exit unless it first
;;; registers usable abort authority with the builder. Its release capability
;;; must be bounded, non-failing and idempotent across partial and full effects.
(defgeneric %acquire-construction-resource
    (clients construction description placement))
(defgeneric %release-acquired-construction-resource (clients release-capability))

;;; Explicit address-space admission.  Policy KIND is one of :LIFETIME,
;;; :MOBILITY or :RECLAIMABILITY.  Unknown identities return false.
(defgeneric %address-space-policy-supported-p
    (address-space-client kind identity))

;;; Domain-specific constraint solvers return SATISFIED-P, KNOWN-P.  The
;;; standard kinds never call this hook.
(defgeneric %evaluate-construction-constraint
    (address-space-client kind tagged-values parameters))

;;; A cyclic cohort containing continuing stopped-mode services requires an
;;; explicit progress proof supplied by the selected coordinator integration.
(defgeneric %component-continuing-service-p (component))
(defmethod %component-continuing-service-p ((component component))
  (declare (ignore component)) nil)
(defgeneric %admit-continuing-cohort-progress
    (coordinator components construction))

;;; Binding-order protocol. Spaces are detected through the normative
;;; SPACE-OBJECT-START-MAP generic and are always delayed through binding.
(defgeneric component-requires-bound-object-model-p (component))
(defmethod component-requires-bound-object-model-p ((component component))
  (declare (ignore component)) nil)

;;; Barrier composition is deliberately not declared as a client-specialized
;;; protocol here.  The runtime module owns the ordinary private function
;;; %COMPOSE-CONFIGURATION-BARRIER.  It consumes the ordered frozen facts,
;;; checks applicability of authored BARRIER-CONTRIBUTION-* methods, and
;;; retains the actual opaque contribution objects.

;;; Private configuration access used by sibling v14 implementation modules.
(defgeneric configuration-plan (configuration))
(defgeneric configuration-clients (configuration))
(defgeneric configuration-layout (configuration))
(defgeneric configuration-construction-context (configuration))
(defgeneric construction-configuration (construction))

;;; The runtime module owns ordinary private %CLOSE-CONFIGURATION-RUNTIME and
;;; %DRAIN-CONFIGURATION-RUNTIME functions over configuration-owned admitted
;;; routes and bounded active counts.  They are not another component lifecycle.
