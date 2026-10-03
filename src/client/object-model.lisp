;;;; src/client/object-model.lisp -- paper-v14 client object protocol.
;;;; This file declares only the portable generic interface.  It deliberately
;;;; provides no fallback methods: an unbound operation is not a capability.

(in-package #:clamsara)

;;; References, representations, and construction-time object descriptions.
(defgeneric make-object-start-binding (model space metadata))
(defgeneric describe-object-start-binding (model binding))
(defgeneric bind-object-model (model layout object-start-bindings))
(defgeneric bound-object-model-layout (model))
(defgeneric valid-reference-p (model value))
(defgeneric normalize-reference (model reference))
(defgeneric rebuild-reference (model new-start descriptor))
(defgeneric reference-address (model start))
(defgeneric reference-from-start (model space address))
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
strength and opaque non-nil EQL identity. Strength is :STRONG, :WEAK,
:EPHEMERON-KEY or :EPHEMERON-VALUE; the halves share their pair identity.
This bounded nonallocating query does not load the field, retain its location,
root the source or admit a heap epoch. Reject foreign, expired, stale, root,
numeric and unpublished staged locations. The caller still owns covering
protection; the returned identity is not a checkpoint or directory event mark."))
(defgeneric load-reference (model location &optional order))
(defgeneric store-reference-raw (model location value &optional order))
(defgeneric cas-reference-raw (model location old new order))
(defgeneric make-reference-location-handle (model source-start location))
(defgeneric call-with-reference-location (model handle function))
(defgeneric make-staged-reference-location-handle
    (model staged-object descriptor-strength descriptor-identity future-start))
(defgeneric initialize-object (model address kind size descriptor))
(defgeneric copy-object-representation (model source destination))
(defgeneric copy-object-to-staging (model source address byte-capacity))
(defgeneric map-staged-reference-locations (model staged-object function))
(defgeneric map-staged-weak-descriptors (model staged-object function))
(defgeneric map-staged-ephemeron-descriptors (model staged-object function))
(defgeneric install-staged-object (model staged-object destination))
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
