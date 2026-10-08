;;;; src/client/object-model.lisp -- paper-v14 client object protocol.
;;;; This file declares only the portable generic interface.  It deliberately
;;;; provides no executable fallback capability. Optional owner queries return
;;;; conservative unsupported results; ordinary unbound operations still fail.

(in-package #:clamsara)

(defgeneric release-bound-object-model (model configuration)
  (:documentation "Under acknowledged shutdown drain and component deactivation,
retire this exact configured owner's bulk backing. Return :COMPLETE/NIL or
:RETAINED/stable-reason before disposal. Prove zero actual borrows, handles,
stages and interpretation consumers; preserve immutable reference syntax.
The construction manifest owns detached storage until the whole generic call
acknowledges. ERROR/THROW preserves that ownership and the original exit; retry
continues the same terminal owner, never rebinding it. Arbitrary external raw
array aliases remain caller-owned. This is not a never-returned binding abort."))
(defmethod release-bound-object-model ((model t) configuration)
  (declare (ignore model configuration))
  (values :retained :unsupported-object-model-retirement))

(defgeneric bound-object-model-retirement-readiness (model configuration)
  (:documentation "No-effect owner-local check of actual model leases before
destructive component deactivation. Return exactly :COMPLETE/NIL or
:RETAINED/stable-reason. This grants neither detachment nor release authority;
the physical release rechecks its actual owner pools after deactivation."))
(defmethod bound-object-model-retirement-readiness ((model t) configuration)
  (declare (ignore model configuration))
  (values :retained :unsupported-object-model-retirement))

;;; One physical owner operation, shared by published and failed-private
;;; lifecycles. Callers must retain the original backing through whole-GF ACK.
(defgeneric %retire-object-model-backing (model))
(defmethod %retire-object-model-backing ((model t))
  (declare (ignore model)) (values :retained :unsupported-object-model-retirement))

;;; References, representations, and construction-time object descriptions.
(defgeneric make-object-start-binding (model space metadata))
(defgeneric describe-object-start-binding (model binding))
(defgeneric bind-object-model (model layout object-start-bindings))
(defgeneric bound-object-model-layout (model))
(defgeneric valid-reference-p (model value))
(defgeneric reference-value-valid-p (model value)
  (:documentation "Return a strict boolean indicating an admitted published
reference or represented immediate word value. This bounded pre-effect query
does not load a location. Rejecting a value is distinct from recognizing an
immediate; VALID-REFERENCE-P alone cannot establish raw-value admission."))
(defgeneric normalize-reference (model reference))
(defgeneric reference-encoding-address (model value)
  (:documentation "Read immutable reference syntax without consulting live
object starts or incarnation state. Return address,T for a syntactically
admitted reference, NIL,T for a represented immediate, or NIL,NIL for malformed,
foreign or unsupported syntax. This is not heap-validity or lifetime admission;
a retained view must resolve the address against its own matching old metadata."))
(defmethod reference-encoding-address ((model t) value)
  (declare (ignore model value)) (values nil nil))
(defgeneric normalize-reference-at-start (model reference canonical-start saved-size)
  (:documentation "Interpret REFERENCE against a supplied retained canonical
start and positive saved extent. Return that same start, its reconstruction
descriptor,T on success, or NIL,NIL,NIL for invalid syntax/extent. Consult no
live object-start or incarnation map. The caller supplies the matching immutable
interpretation and backing; this pure query retains neither. Ordinary live
normalization may reuse this format operation after its own authoritative lookup."))
(defmethod normalize-reference-at-start ((model t) reference canonical-start saved-size)
  (declare (ignore model reference canonical-start saved-size)) (values nil nil nil))
(defgeneric rebuild-reference (model new-start descriptor))
(defgeneric reference-address (model start))
(defgeneric reference-from-start (model space address))
(defgeneric canonical-reference-encoding (model address)
  (:documentation "Return the immutable canonical base encoding,T for an
admitted address in this model's fixed representation geometry, or NIL,NIL.
Return exactly two values. Read no live object-start, header or incarnation state. This format operation
grants neither source liveness nor space/extent ownership: a caller must retain
the matching original interpretation and physical owner independently."))
(defmethod canonical-reference-encoding ((model t) address)
  (declare (ignore model address)) (values nil nil))
(defgeneric retire-object-representation (model start))
(defgeneric object-size (model start))
(defgeneric object-alignment (model start))
(defgeneric object-kind (model start))
(defgeneric object-kind-descriptor (model kind))
(defgeneric object-allocation-rejection (model descriptor bytes alignment))
(defgeneric map-reference-locations (model start function))
(defgeneric map-weak-descriptors (model start function))
(defgeneric map-ephemeron-descriptors (model start function))
(defgeneric conditional-descriptor-count (model source)
  (:documentation "Return the actual protected ordinary or staged source's
nonnegative fixnum count of weak descriptors plus ephemeron pairs. It covers
the same dense set as CONDITIONAL-LOCATION-ORDINAL, including an empty set."))
(defgeneric conditional-location-ordinal (model source location)
  (:documentation "During an ordinary or staged conditional mapper callback,
return its source-local dense descriptor ordinal and total descriptor count.
Both ephemeron halves share one ordinal. Ordinals are stable under admitted
protection and movement, independent of mapper order and opaque identities.
Reject an expired, foreign, strong or substituted-source borrow."))
(defgeneric describe-reference-location (model location)
  (:documentation "During an admitted ordinary object-location borrow, return
the source object's byte address, nonwrapping incarnation generation, descriptor
strength, opaque non-nil EQL identity and a stable nonnegative fixnum descriptor
key hash. Strength is :STRONG, :WEAK,
:EPHEMERON-KEY or :EPHEMERON-VALUE; the halves share their pair identity.
Their hashes also agree. The source-local hash is derived from immutable admitted
descriptor metadata, stays stable under source movement and mutation of an opaque
identity, and may collide. It grants no physical-offset or location authority.
This bounded nonallocating query does not load the field, retain its location,
root the source or admit a heap epoch. Reject foreign, expired, stale, root,
numeric and unpublished staged locations. The caller still owns covering
protection; the returned identity is not a checkpoint or directory event mark."))
(defgeneric load-reference (model location &optional order))
(defgeneric store-reference-raw (model location value &optional order))
(defgeneric cas-reference-raw (model location old new order))
(defgeneric make-reference-location-handle (model source-start location))
(defgeneric call-with-reference-location (model handle function))
(defgeneric release-reference-location-handle (model handle)
  (:documentation "Return :RELEASED/:COMPLETE/NIL, or NIL/:FAILED and :FOREIGN-HANDLE,
:RELEASED-HANDLE or :HANDLE-BORROWED without effects. The exclusive owner must
drop all retained aliases/index references before release. A stale-source or
successful staged handle can be released; its currently borrowed callback
cannot. Backing is construction-fixed and reusable, with no hot allocation or
pool scan. Released handles resolve as :STALE until backing is reacquired;
using an old alias after release is outside the ownership contract."))
(defgeneric call-with-ephemeron-companion (model borrowed-half function)
  (:documentation "Under covering ordinary pair protection, call FUNCTION once
with a fresh opposite-half borrow and return :PRESENT. Validate the same source,
incarnation and pair identity from authoritative owner metadata, without loading
a reference or scanning source descriptors. Reject strong/weak/root/numeric,
foreign/expired/stale and unpublished staged borrows before the callback.
The fresh borrow expires on every exit and cannot be retained."))
(defgeneric make-staged-reference-location-handle
    (model staged-object descriptor-strength descriptor-identity future-start))
(defgeneric object-staging-installation-incarnation (model stage future-start)
  (:documentation "Project the exact active stage's already reserved future incarnation.
Return exactly GENERATION/T or NIL/NIL. This query neither reserves a generation
nor reads current object-start/incarnation metadata; it validates the matching
owned future extent. It grants no access to the not-yet-installed object."))
(defmethod object-staging-installation-incarnation ((model t) stage future-start)
  (declare (ignore model stage future-start)) (values nil nil))
(defgeneric initialize-object (model address kind size descriptor))
(defgeneric copy-object-representation (model source destination))
(defgeneric make-object-staging-buffer (model byte-capacity packing-quantum)
  (:documentation "During construction, provision a fresh H-byte nonmanaged
payload buffer owned by this object client, with fixed interval-address and
reference backing. The construction owner must inventory and charge the entire
returned buffer and backing before publication. Independent constructors cannot
alias payload storage. This creates no heap allocation route or checkpoint view."))
(defgeneric object-staging-address (model buffer byte-offset)
  (:documentation "Return the existing opaque address for an aligned offset in
this client's buffer, without allocation. It grants no interval ownership.
COPY-OBJECT-TO-STAGING reserves the entire charged interval until stage release;
foreign, out-of-range and unaligned queries reject before effects."))
(defgeneric object-staging-capacity (model)
  (:documentation "Return the fixed descriptor bound, currently usable free-chain
prefix and maximum admitted object bytes as nonnegative fixnums, or three NILs
for unsupported/invalid backing. This bounded nonallocating owner query is not a
reservation: callbacks may consume capacity afterward. Construction checks the
selected mover's bound; preflight checks its actual survivor count, not whole
image idleness. Exhausted monotone generations are unavailable even when free."))
(defmethod object-staging-capacity ((model t))
  (declare (ignore model)) (values nil nil nil))
(defgeneric object-staging-receipt (model stage)
  (:documentation "Return positive pool ordinal, positive nonwrapping fixnum
 generation, and strict T for the exact unreleased issued stage, or three NILs.
Return exactly three values. The tuple is model-qualified and grants identity, not payload/span admission.
It preserves the client's full existing generation range without narrowing it
by multiplying a generation by pool capacity."))
(defgeneric object-staging-from-receipt (model ordinal generation)
  (:documentation "Resolve an exact model-qualified pool ordinal and generation
 to the same unreleased active/installed stage,T, or NIL,NIL. Released/reused
backing cannot substitute its successor. Return exactly two values. Resolution grants no interval access
or whole qualified release acknowledgement; staged endpoints retain those
existing checks."))
(defmethod object-staging-receipt ((model t) stage)
  (declare (ignore model stage)) (values nil nil nil))
(defmethod object-staging-from-receipt ((model t) ordinal generation)
  (declare (ignore model ordinal generation)) (values nil nil))
(defgeneric copy-object-to-staging (model source address byte-capacity)
  (:documentation "Under covering source protection, claim exact scratch and copy
one representation. Return stage/used-bytes/:COMPLETE/NIL. Known pre-effect
refusal returns NIL/0/:FAILED/reason and changes no stage, interval or payload.
Recheck owner/source/capacity after public callbacks; a capacity query grants no
reservation. Unknown ERROR/THROW, including a post-claim or method-after exit,
retains ownership and its original exit: never infer release from a signal.
Only an explicitly returned stage is a receipt the caller can release."))
(defgeneric reserve-staged-object-destination (model staged-object address)
  (:documentation "Under covering movement and layout protection, reserve an
active exclusive stage's future representation at ADDRESS. Return its canonical
base encoding/:COMPLETE/NIL; known refusal returns NIL/:FAILED/REASON before
effects. ADDRESS may overlap old representations. Reservation changes neither
payload nor authoritative object starts nor their current incarnations. Rebuild
uses the reserved extent; future location leases use the reserved next
incarnation. The owner retires every old representation overlapping the future
extent before installation and publishes allocation/start metadata afterward.
Release cancels the reservation. A settled physical checkpoint cannot carry an
outstanding reservation. This is representation preparation, not allocation,
root retention or a checkpoint/adoption mark."))
(defgeneric map-staged-reference-locations (model staged-object function))
(defgeneric map-staged-weak-descriptors (model staged-object function))
(defgeneric map-staged-ephemeron-descriptors (model staged-object function))
(defgeneric install-staged-object (model staged-object destination))
(defgeneric release-staged-object (model staged-object)
  (:documentation "Release exclusively owned active or installed scratch, returning
:RELEASED/:COMPLETE/NIL. Refuse foreign, already released or currently borrowed
stages with NIL/:FAILED and :FOREIGN-STAGE, :RELEASED-STAGE or :STAGE-BORROWED,
without effects. Lost future-extent ownership returns :RESERVATION-LOST before
effects and retains scratch; no prefix cleanup is guessed. Release cancels uninstalled future leases; installed location
leases remain tied to the exact destination installation and incarnation,
independently of scratch reuse. Drop all aliases to this stage before its backing
is reacquired. No release is inferred after an unknown copy/install exit."))
(defgeneric reference-encoding-equal-p (model left right))
(defgeneric reference-equal (model left right))

;;; Internal-only: the physical field byte address of a validated ordinary
;;; borrowed object location, distinct from DESCRIBE-REFERENCE-LOCATION's source,
;;; derived from its owning descriptor's authoritative start.  Used by
;;; source-indexed components (cards, movement participants) under a stop; not
;;; a public client operation and not a second allocation map.
(defgeneric reference-location-object-address (model location))

;;; Opaque, snapshotted object-kind and conditional-location descriptions.
(defgeneric make-object-kind-description
    (model name &key size-rule alignment-rule strong-layout
                     weak-descriptions ephemeron-descriptions))
(defgeneric describe-object-kind (model description))
(defgeneric make-weak-location-description
    (model identity referent-kind cleared-value))
(defgeneric describe-weak-location (model description))
(defgeneric make-ephemeron-description
    (model identity clear-key-p cleared-key cleared-value))
(defgeneric describe-ephemeron (model description))
