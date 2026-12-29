(defpackage #:clamsara.regions
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata #:clamsara.concurrency)
  (:export
   #:heap-region #:region-index #:region-base #:region-limit #:region-cursor
   #:region-role #:region-young-role-p #:region-owner-actor #:region-age
   #:region-live-bytes #:region-atomic-add-live-bytes
   #:region-allocated-objects #:region-humongous-span #:region-in-cset-p
   #:region-starts #:region-public-bits #:region-rset #:region-tams
   #:region-space #:make-region-space #:region-space-regions #:region-space-count
   #:region-space-size #:region-space-shift #:region-space-card-size #:region-space-card-shift
   #:region-space-grain #:region-space-grain-shift #:region-space-humongous-threshold
   #:region-space-free-count #:region-space-mark-pair #:region-space-prev-marks #:region-space-next-marks
   #:region-space-region-indexer #:region-space-card-indexer #:region-space-grain-indexer
   #:region-at #:region-of #:region-index-of #:region-start-p #:region-start-index
   #:region-acquire-free #:region-acquire-humongous #:region-release
   #:region-reserve #:region-reserve-object #:region-reset-rset
   #:region-rset-add #:region-map-rset-cards #:region-map-starts
   #:region-public-p #:region-set-public #:region-clear-public
   #:region-mark-prev-p #:region-mark-next-p #:region-mark-next-set
   #:region-flip-marks #:region-clear-next-marks
   #:do-regions))
(in-package #:clamsara.regions)
