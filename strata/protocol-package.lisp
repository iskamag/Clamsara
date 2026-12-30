(defpackage #:clamsara.strata-protocol
  (:use #:cl)
  (:export
   ;; Conditions
   #:stratum-error #:stratum-error-message
   #:stratum-phase-error #:stratum-error-stratum #:stratum-error-phase
   #:stratum-contract-error #:stratum-bounds-error #:stratum-error-index
   ;; Phase type
   #:stratum-phase-type
   ;; Core Stratum classes & orthogonal law mixins
   #:stratum #:relational-stratum #:stratum-slice-view
   #:exact-stratum #:conservative-stratum
   #:nondestructive-stratum #:destructive-stratum
   #:private-stratum #:monotone-shared-stratum #:atomic-stratum
   #:double-buffered-stratum #:versioned-stratum
   #:bit-stratum #:byte-stratum #:word-stratum #:saturating-rc-stratum
   #:address-stratum #:record-stratum
   ;; Introspection & law queries
   #:stratum-cell-count #:stratum-default #:stratum-phase
   #:stratum-charge #:stratum-exact-p #:stratum-destructive-p
   #:stratum-shared-p #:stratum-backing-descriptor
   ;; Phase guards & transitions
   #:require-stratum-writable #:require-stratum-readable
   #:require-stratum-iterable #:require-stratum-clearable
   #:seal-stratum #:begin-stratum-use #:retire-stratum #:fail-stratum
   #:release-stratum #:flip-stratum
   #:stratum-dirty-version #:stratum-seal-version
   #:stratum-mark-dirty #:stratum-seal-version! #:stratum-fine-p
   ;; Cell operations
   #:stratum-ref #:stratum-cas #:stratum-atomic-or #:stratum-atomic-add
   #:stratum-test-and-set!
   #:stratum-clear #:stratum-clear-range #:stratum-fill-range
   #:stratum-count-set #:stratum-copy!
   ;; Packed word & algebraic bulk operations
   #:stratum-word-count #:stratum-word
   #:stratum-combine! #:stratum-project!
   ;; 2D relational & slicing
   #:stratum-rows #:stratum-columns
   #:stratum-edge-ref #:stratum-clear-row
   #:stratum-slice #:make-stratum-slice-view #:require-matrix-slice-view
   #:stratum-slice-source #:stratum-slice-row #:stratum-slice-word-offset
   #:bitmatrix-set-edge #:bitmatrix-edge-p #:bitmatrix-clear-row
   #:bitmatrix-row-slice #:bitmatrix-map-row #:bitmatrix-map-column
   #:bitmatrix-row-empty-p #:bitmatrix-column-nonempty-p
   ;; Sparse discovery, word-scan & lock-free claiming protocol
   #:stratum-next-set-cell #:stratum-map-set-cells #:stratum-map-set-range
   #:stratum-next-set #:stratum-next-clear #:stratum-prev-set
   #:stratum-claim-set-bit #:stratum-claim-clear-bit
   #:stratum-claim-clear-run #:stratum-release-range
   #:stratum-reserve-bytes
   ;; Granule Indexer protocol & spatial strata
   #:granule-indexer
   #:indexer-address->index #:indexer-index->address #:indexer-contains-p
   #:indexer-granule-count #:indexer-granule-size #:same-granule-p
   #:indexer-descriptor
   #:spatial-stratum #:spatial-stratum-indexer #:spatial-stratum-storage
   #:spatial-ref #:spatial-cas #:spatial-atomic-or #:spatial-atomic-add))
