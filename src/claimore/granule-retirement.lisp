;;;; The selected cycle owns dead granules; an address tuple is not authority.
(in-package #:clamsara)

(defgeneric %nursery-granule-retirement-authority (plan space cycle)
  (:documentation "Return exactly FACTS, RETAINED-MASK, COVERAGE, T under the
plan's queried, closed MGC preflight or commit; otherwise four NIL values. No independent
caller mask, header, size or address grants representation retirement."))
(defmethod %nursery-granule-retirement-authority ((plan t) space cycle)
  (declare (ignore plan space cycle)) (values nil nil nil nil))

(defgeneric prepare-nursery-granule-retirement (model space cycle)
  (:documentation "Validate the exact queried cycle's model retirement without
changing source interpretations, payload or start metadata. Return exactly
:READY/NIL or :RETAINED/pre-effect-reason. The covering owner excludes future
destination publication until commit, which repeats this validation. No receipt
or caller-supplied dead mask grants destructive retirement."))
(defmethod prepare-nursery-granule-retirement ((model t) space cycle)
  (declare (ignore model space cycle))
  (values :retained :unsupported-granule-retirement))

(defgeneric retire-nursery-granules (model space cycle)
  (:documentation "Revoke actual dead-granule source interpretations and payload
under the exact cycle authority. Return exactly :COMPLETE and the original
object-start population retired, or :RETAINED and a stable pre-effect reason.
Saved stages retain their own backing. Future destination leases must be
admitted before effects. Full qualified normal return alone acknowledges this
invocation; unknown exits retain model, cycle, coverage and allocator candidate."))
(defmethod retire-nursery-granules ((model t) space cycle)
  (declare (ignore model space cycle))
  (values :retained :unsupported-granule-retirement))
