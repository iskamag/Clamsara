(defpackage #:clamsara.lxr
  (:use #:cl #:clamsara #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.memory-protocol #:clamsara.concurrency)
  (:export
   #:+lxr-unlogged+ #:+lxr-logging+ #:+lxr-logged+
   #:lxr-coalescing-barrier #:make-lxr-coalescing-barrier
   #:lxr-barrier-snapshots #:lxr-barrier-coalesced-skips
   #:lxr-barrier-satb-buffer #:lxr-tracing-active-p
   #:lxr-collector #:make-lxr-collector
   #:lxr-space #:lxr-barrier #:lxr-rc-stratum #:lxr-logged-bits #:lxr-conditionals
   #:lxr-rc-pauses #:lxr-backup-traces #:lxr-rc-reclaimed #:lxr-cycle-reclaimed
   #:lxr-reserve #:lxr-object-rc
   #:lxr-collect-rc
   #:lxr-start-backup-trace #:lxr-trace-step #:lxr-finish-backup-trace
   #:lxr-backup-trace-cycle))
(in-package #:clamsara.lxr)
