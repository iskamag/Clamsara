(defpackage #:clamsara.lxr
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata #:clamsara.concurrency)
  (:export
   #:lxr-coalescing-barrier #:make-lxr-coalescing-barrier
   #:lxr-collector #:lxr-collector-initargs #:lxr-rc-stratum
   #:lxr-make-collector-plan
   #:lxr-reserve #:lxr-collect-rc #:lxr-collect-backup-trace
   #:lxr-rc-reclaimed #:lxr-backup-reclaimed))
(in-package #:clamsara.lxr)
