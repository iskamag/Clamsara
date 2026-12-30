(defpackage #:clamsara.strata
  (:use #:cl #:clamsara.strata-protocol #:clamsara.memory-protocol)
  (:export
   ;; Indexers
   #:shift-indexer #:make-shift-indexer
   #:shift-indexer-base #:shift-indexer-limit #:shift-indexer-granule-size
   #:shift-indexer-shift #:shift-indexer-mask #:shift-indexer-invert-mask
   #:stride-indexer #:make-stride-indexer
   #:stride-indexer-base #:stride-indexer-limit #:stride-indexer-stride
   #:segmented-indexer #:make-segmented-indexer
   #:segmented-indexer-count #:segmented-indexer-bases #:segmented-indexer-limits
   #:make-spatial-stratum
   ;; Concrete 1D & 2D Backings
   #:host-bit-stratum #:shared-host-bit-stratum #:make-host-bit-stratum
   #:host-byte-stratum #:shared-host-byte-stratum #:make-host-byte-stratum
   #:host-u16-stratum #:make-host-u16-stratum
   #:host-word-stratum #:shared-host-word-stratum #:make-host-word-stratum
   #:host-saturating-rc-stratum #:make-host-saturating-rc-stratum
   #:inline-header-stratum #:make-inline-header-stratum
   #:header-bit-ref
   #:+rc-stuck+
   #:va-bit-stratum #:shared-va-bit-stratum #:make-va-bit-stratum #:va-bit-stratum-required-bytes
   #:va-byte-stratum #:shared-va-byte-stratum #:make-va-byte-stratum #:va-byte-stratum-required-bytes
   #:va-word-stratum #:shared-va-word-stratum #:make-va-word-stratum #:va-word-stratum-required-bytes
   #:va-sparse-word-stratum #:make-va-sparse-word-stratum #:va-sparse-word-committed-pages
   #:pte-dirty-stratum #:make-pte-dirty-stratum
   #:u64-lowest-set-bit #:u64-highest-set-bit #:u64-clear-lowest-set-bit
   #:u64-logcount #:map-set-bits-u64
   #:host-bit-stratum-words
   #:host-bit-stratum-ref #:host-bit-stratum-set-bit! #:host-bit-stratum-clear-bit!
   #:host-bit-stratum-test-and-set! #:host-bit-stratum-atomic-set-bit!
   #:host-bit-stratum-next-one #:host-bit-stratum-next-zero #:host-bit-stratum-prev-one
   #:host-bit-stratum-fill-ones #:host-bit-stratum-count-ones #:host-bit-stratum-copy!
   #:do-set-bits #:reset-shared-stratum
   #:bitmatrix-stratum #:shared-bitmatrix-stratum #:make-bitmatrix-stratum
   #:bitmatrix-atomic-set-edge
   #:bitmatrix-diagonal-bit #:bitmatrix-set-diagonal-bit #:bitmatrix-clear-edges-preserving-diagonal
   #:bitmatrix-peel-live-set! #:bitmatrix-reach-live-set!
   #:double-buffered-stratum-pair #:make-double-buffered-stratum-pair
   #:pair-front #:pair-back
   #:versioned-seal-stratum #:make-versioned-seal-stratum
   #:line-hole-stratum #:make-line-hole-stratum
   #:line-hole-starts #:line-hole-lines #:line-hole-base
   #:line-hole-cursor #:line-hole-allocated-count
   #:line-hole-adjust-allocated! #:line-hole-reset-span! #:line-hole-mark-full!
   #:line-hole-peel-live-lines!
   ;; Coarsened Summary & Adaptive Views
   #:radix-summary-stratum #:make-radix-summary-stratum #:summary-backing
   #:count-summary-stratum #:make-count-summary-stratum
   #:count-summary-total #:count-summary-subtree-count
   #:bounded-active-stratum #:make-bounded-active-stratum
   #:bounded-active-count #:bounded-active-capacity
   #:two-tier-rset-stratum #:shared-two-tier-rset-stratum #:make-two-tier-rset-stratum
   #:rset-coarse-p #:rset-sparse-count #:rset-sparse-card #:rset-count #:rset-empty-p
   #:rset-add-card #:rset-remove-card #:rset-contains-card-p
   #:rset-map-cards #:rset-map-cards-concurrent #:rset-coarse-regions))
