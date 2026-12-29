(defpackage #:clamsara.publication
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata #:clamsara.concurrency)
  (:export
   ;; Generic publication substrate protocol (implemented by region-space AND superblock-space!)
   #:pub-owner-actor #:pub-object-public-p #:pub-mark-public
   #:pub-promote-value #:pub-in-private-p
   ;; Strong-DLG eager publication write barrier
   #:strong-dlg-barrier #:make-strong-dlg-barrier #:strong-dlg-publications
   ;; DLG-r lazy guarded publication (shared by Iso+DLG-r AND Claimore+DLG-r!)
   #:+dlg-r-guard-color+
   #:dlg-r-published-roots #:make-dlg-r-published-roots
   #:dlg-r-roots-count #:dlg-r-roots-contains-p #:dlg-r-roots-register #:dlg-r-roots-remove
   #:dlg-r-guard-barrier #:make-dlg-r-guard-barrier #:dlg-r-guard-publications
   #:dlg-r-read-barrier #:make-dlg-r-read-barrier #:dlg-r-read-traps
   #:dlg-r-seal-publication))
(in-package #:clamsara.publication)
