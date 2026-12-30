(defpackage #:clamsara.c4
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.concurrency #:clamsara.regions)
  (:export
   #:+c4-color-marked0+ #:+c4-color-marked1+ #:+c4-color-remapped+
   #:c4-lvb-barrier #:make-c4-lvb-barrier
   #:c4-lvb-heals #:c4-lvb-slot-cas-heals #:c4-lvb-coop-relocations #:c4-lvb-iu-marks
   #:c4-collector #:c4-collector-initargs #:c4-good-color #:c4-cycle-phase
   #:c4-make-collector-plan
   #:c4-reserve #:c4-alloc-colored-ref
   #:c4-start-mark #:c4-mark-step #:c4-finish-mark
   #:c4-relocate-step #:c4-finish-relocate #:c4-collect-cycle))
(in-package #:clamsara.c4)
