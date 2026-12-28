(defpackage #:clamsara.regions
  (:use #:cl #:clamsara #:clamsara.strata-protocol #:clamsara.strata #:clamsara.memory-protocol)
  (:export
   #:heap-region #:region-index #:region-base #:region-limit #:region-cursor
   #:region-tams #:region-prev-tams #:region-role #:region-owner-actor
   #:region-age #:region-local-old-p #:region-humongous-span #:region-live-bytes #:region-marked-bytes
   #:region-add-marked-bytes #:region-allocated-objects #:region-public-count #:region-card-overflow-p
   #:region-in-cset-p #:region-evac-failed-p #:region-starts #:region-public-bits #:region-clear-public-bits
   #:region-rset #:region-rset-coarse-p #:region-rset-count #:region-rset-sparse-count
   #:region-space #:make-region-space
   #:region-space-region-indexer #:region-space-card-indexer #:region-space-grain-indexer
   #:region-space-size #:region-space-shift #:region-space-mask #:region-space-invert-mask
   #:region-space-grain #:region-space-grain-shift #:region-space-grain-mask
   #:region-space-card-size #:region-space-card-shift #:region-space-cards-per-region
   #:region-space-regions #:region-space-count #:region-space-free-count #:region-space-eden-count
   #:region-space-humongous-threshold
   #:region-space-tlab-region #:region-space-tlab-eden-cap
   #:region-space-mark-pair #:region-space-prev-marks #:region-space-next-marks
   #:region-index-of #:region-of #:region-at #:same-region-p #:card-index-of #:grain-index-of
   #:region-head-of #:region-start-index #:region-start-p #:region-set-start #:region-clear-start
   #:region-object-public-p #:region-mark-public
   #:region-rset-add-card #:region-rset-clear #:region-rset-empty-p
   #:map-region-rset-objects #:map-region-rset-local-objects
   #:acquire-free-region #:%acquire-free-region
   #:acquire-humongous-regions #:%acquire-humongous-regions #:release-region
   #:region-reserve #:region-bump-available
   #:map-region-objects #:map-region-card-objects #:scan-region-objects
   #:next-mark-bit-p #:set-next-mark-bit #:prev-mark-bit-p
   #:clear-prev-marks #:clear-next-marks #:clear-region-marks #:swap-region-mark-bitmaps))
(in-package #:clamsara.regions)
