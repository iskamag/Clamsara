;;;; Logical metadata protocols and physical field offers; no representation.
;;;; Only the generic protocol is declared here.  Offers are opaque to users.

(in-package #:clamsara)

(defgeneric make-metadata-field-offer
    (model identity width
     &key legal-values operations orders object-kinds overlaps
          copy-behavior checkpoint-preservation))
(defgeneric describe-metadata-field-offer (model offer))
(defgeneric offered-metadata-fields (model))
(defgeneric field-read (model field object-or-reference))
(defgeneric field-write (model field object-or-reference value))
(defgeneric field-cas (model field object-or-reference old new))
(defgeneric field-cell-identity (model field object-or-reference))

;;; Logical metadata is independent of the supplied storage classes.
(defgeneric metadata-bounds (metadata))
(defgeneric metadata-default-value (metadata key))
(defgeneric metadata-value-valid-p (metadata key value))
(defgeneric metadata-value-equal-p (metadata key left right))
(defgeneric metadata-ref (metadata key))
(defgeneric metadata-set (metadata key value))
(defgeneric metadata-cas (metadata key old new))
(defgeneric metadata-reset (metadata key))
(defgeneric metadata-set-bit (metadata key))
(defgeneric metadata-clear-bit (metadata key))
(defgeneric metadata-reset-range (metadata range))
(defgeneric count-object-starts (object-start-map start end)
  (:documentation "Return the exact population of authoritative starts in the
half-open canonical range. No object, reference or per-start visitor is invoked.
This read grants no interpretation or movement authority."))
(defgeneric revoke-object-starts (object-start-map start end)
  (:documentation "Clear a completely admitted half-open start range and return
its original population. The caller owns representation retirement and prevents
reuse until the whole generic invocation acknowledges. Unknown qualifiers retain
that ownership. No object or per-start visitor is invoked."))
(defgeneric metadata-fold (metadata range function initial-value))
(defgeneric metadata-map-present (metadata range function))
(defgeneric metadata-project (source destination reducer))
(defgeneric metadata-transfer
    (source source-key destination destination-key)
  (:argument-precedence-order destination destination-key source source-key))
(defgeneric metadata-cell-identity (metadata key))

(defgeneric marks-retire (marks))
(defgeneric marks-active-p (marks key))
