(defpackage #:clamsara.claimore
  (:use #:cl #:clamsara #:clamsara.concurrency)
  (:export
   ;; 256x256 exact bitmatrix + diagonal-as-storage descending peel (bitmatrices/c/peel.h)
   #:bitmatrix-256 #:make-bitmatrix-256 #:bm-clear #:bm-clear-row
   #:bm-set-edge #:bm-edge-p #:bm-diagonal-bit #:bm-set-diagonal-bit
   #:bm-peel-live-set #:bm-column-nonempty-p
   ;; Hierarchical Claimore v2 space (blocks, metablocks, 64-bit external RC, Fine certificates)
   #:claimore-block #:block-index #:block-mb-index #:block-local-index
   #:block-base #:block-limit #:block-cursor #:block-role #:block-owner-nursery
   #:block-external-rc #:block-seal-generation #:block-dirty-generation
   #:block-fine-valid-p #:block-allocated-objects #:block-points-to #:block-starts
   #:claimore-metablock #:mb-index #:mb-points-to
   #:claimore-space #:make-claimore-space
   #:claimore-space-block-size #:claimore-space-block-shift #:claimore-space-grain
   #:claimore-space-blocks #:claimore-space-block-count #:claimore-space-free-count
   #:claimore-space-metablocks #:claimore-space-large-threshold
   #:claimore-block-of #:claimore-block-start-p
   ;; Thread-owned nurseries (NO CPU superblock ownership)
   #:claimore-nursery #:make-claimore-nursery #:nursery-id
   #:nursery-mgc-collections #:nursery-ovc-collections #:nursery-peeled-objects
   ;; Write barrier + Claimore v2 collector
   #:claimore-barrier #:make-claimore-barrier
   #:claimore-collector #:make-claimore-collector #:claimore-space-of #:claimore-barrier-of
   #:claimore-register-nursery #:claimore-nurseries #:claimore-reserve
   #:claimore-collect-nursery
   #:claimore-mgc-pauses #:claimore-ovc-pauses #:claimore-full-collections
   #:claimore-blocks-peeled #:claimore-fine-skips #:claimore-verify-invariants))
(in-package #:clamsara.claimore)