(defpackage #:clamsara.claimore
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.concurrency #:clamsara.publication)
  (:export
   ;; 3-Level Permanent Strata Hierarchy (NO block-rc / mb-external-sb-rc / from-other-*)
   #:claimore-block #:block-index #:block-mb-index #:block-sb-index #:block-local-index
   #:block-base #:block-limit #:block-cursor #:block-role #:block-owner-nursery
   #:block-allocated-objects #:block-large-span
   #:block-starts #:block-lines #:block-public-bits
   #:claimore-metablock #:mb-index #:mb-sb-index #:mb-local-index
   #:mb-block-start #:mb-block-count
   #:mb-blk-occupied #:mb-blk-dirty
   #:mb-blk-points-to #:mb-blk-points-to-foreign #:mb-blk-points-forward
   #:claimore-superblock #:sb-index #:sb-mb-start #:sb-mb-count
   #:sb-mb-occupied #:sb-fine-metablocks #:sb-mb-stale
   #:sb-mb-points-to #:sb-mb-points-to-foreign
   #:superblock-space #:make-superblock-space
   #:sb-space-block-size #:sb-space-block-shift #:sb-space-line-size #:sb-space-line-shift
   #:sb-space-grain #:sb-space-grain-shift #:sb-space-large-threshold
   #:sb-space-blocks-per-mb #:sb-space-mbs-per-sb
   #:sb-space-superblocks #:sb-space-metablocks #:sb-space-blocks
   #:sb-space-block-count #:sb-space-free-count #:sb-space-sb-free-count #:sb-space-sb-rc
   #:sb-space-block-of #:sb-space-block-index-of #:sb-space-start-p
   #:sb-space-nursery-matrix #:sb-space-line-of
   #:do-blocks #:do-metablocks #:do-superblocks
   ;; Strictly Source-Local Write Barrier
   #:claimore-source-barrier #:make-claimore-source-barrier
   ;; Thread-Local Nursery (MGC + OVC)
   #:claimore-nursery #:make-claimore-nursery #:nursery-id #:nursery-owned-count
   #:nursery-mgc-count #:nursery-ovc-count #:nursery-peeled-objects
   #:claimore-register-nursery #:claimore-reserve #:claimore-collect-nursery
   ;; Mature STW-Free Concurrent + Parallel Engine + Triaged Compaction (Map PTE / Copy Fallback + Move)
   #:claimore-policy #:make-claimore-policy
   #:claimore-make-collector-plan #:claimore-make-dlg-r-plan
   #:claimore-start-concurrent-mature #:claimore-make-worker-edge-sink
   #:claimore-mature-worker-step #:claimore-finish-concurrent-mature
   #:claimore-collect-mature
   #:claimore-compact-metablock #:claimore-move-compact-block
   #:claimore-verify-invariants
   ;; Stats & Observability (for Gate 6 proofs)
   #:claimore-stale-threshold
   #:claimore-payload-blocks-scanned #:claimore-map-remapped-blocks
   #:claimore-copy-compacted-blocks #:claimore-move-compacted-blocks
   #:claimore-self-healed-foreign-bits #:claimore-stale-refreshes
   #:claimore-dead-mbs-reclaimed #:claimore-dead-blocks-reclaimed
   #:claimore-last-learned-edges))
(in-package #:clamsara.claimore)
