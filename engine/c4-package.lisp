(defpackage #:clamsara.c4
  (:use #:cl #:clamsara #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.memory-protocol #:clamsara.regions #:clamsara.concurrency)
  (:export
   #:+c4-color-marked0+ #:+c4-color-marked1+ #:+c4-color-remapped+
   #:*c4-epoch-slot* #:call-with-c4-epoch-slot
   #:c4-lvb-barrier #:make-c4-lvb-barrier #:c4-lvb-reader-actor
   #:c4-write-barrier #:make-c4-write-barrier
   #:c4-lvb-heals #:c4-lvb-slot-cas-heals #:c4-lvb-coop-relocations #:c4-lvb-iu-marks
   #:c4-collector #:make-c4-collector
   #:c4-space #:c4-barrier #:c4-forwarding #:c4-conditionals
   #:c4-good-color #:c4-cycle-phase #:c4-mark-bits #:c4-relocating-regions
   #:c4-mark-pool #:c4-mark-termination #:c4-mark-terminated-p
   #:c4-cycles #:c4-relocated-objects #:c4-reclaimed-regions
   #:c4-reserve #:c4-alloc-colored-ref
   #:c4-start-mark #:c4-mark-step #:c4-finish-mark
   #:c4-relocate-step #:c4-finish-relocate #:c4-collect-cycle))
(in-package #:clamsara.c4)
