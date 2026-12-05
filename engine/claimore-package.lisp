(defpackage #:clamsara.claimore
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.concurrency)
  (:export
   ;; 256x256 exact points-to bitmatrix + diagonal-as-storage queries (bitmatrices/c/peel.h)
   #:bitmatrix-256 #:make-bitmatrix-256 #:bm-clear #:bm-clear-row
   #:bm-set-edge #:bm-edge-p #:bm-diagonal-bit #:bm-set-diagonal-bit
   #:bm-peel-live-set #:bm-reach-live-set #:bm-column-nonempty-p
   ;; 3-level hierarchical Claimore v2 space: Blocks -> Metablocks -> Superblocks
   #:claimore-block #:block-index #:block-mb-index #:block-sb-index #:block-local-index
   #:block-base #:block-limit #:block-cursor #:block-role #:block-owner-nursery
   #:block-age #:block-escaped-p
   #:block-external-rc #:block-seal-generation #:block-dirty-generation
   #:block-fine-valid-p #:block-allocated-objects #:block-points-to #:block-starts
   #:claimore-metablock #:mb-index #:mb-sb-index #:mb-local-index #:mb-points-to
   #:claimore-superblock #:sb-index #:sb-mb-start #:sb-mb-count #:sb-points-to #:sb-external-rc
   #:claimore-space #:make-claimore-space
   #:claimore-space-block-size #:claimore-space-block-shift #:claimore-space-grain
   #:claimore-space-blocks #:claimore-space-block-count #:claimore-space-free-count
   #:claimore-space-metablocks #:claimore-space-superblocks #:claimore-space-large-threshold
   #:claimore-space-matrix-bytes
   #:claimore-block-of #:claimore-block-start-p
   ;; Thread-owned nurseries (NO CPU superblock ownership)
   #:claimore-nursery #:make-claimore-nursery #:nursery-id
   #:nursery-owned-count
   #:nursery-mgc-collections #:nursery-ovc-collections #:nursery-peeled-objects
   ;; Write & Read Barriers (points-to only, 64-bit RC, Fine demotion, healing read barrier)
   #:claimore-barrier #:make-claimore-barrier
   #:claimore-read-barrier #:make-claimore-read-barrier #:claimore-read-barrier-heals
   ;; Claimore v2 Generational Collector (Nursery MGC/line-recycling/OVC + Promotion + Mature MGC/OVC/Fine)
   #:claimore-collector #:make-claimore-collector #:claimore-space-of #:claimore-barrier-of
   #:make-family-claimore
   #:claimore-conditionals
   #:claimore-register-nursery #:claimore-nurseries
   #:claimore-reserve #:%claimore-reserve
   #:claimore-collect-nursery #:%claimore-collect-nursery
   #:claimore-collect-mature #:claimore-promote-block
   #:claimore-remap-mature-block #:claimore-sync-pte-dirty-blocks
   #:claimore-mgc-pauses #:claimore-ovc-pauses #:claimore-mature-pauses #:claimore-full-collections
   #:claimore-blocks-peeled #:claimore-mbs-peeled #:claimore-lines-recycled #:claimore-promoted-objects
   #:claimore-fine-skips #:claimore-fine-demotions #:claimore-pte-dirty-syncs #:claimore-verify-invariants))
(in-package #:clamsara.claimore)
