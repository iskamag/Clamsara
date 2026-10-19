(defpackage #:clamsara
  (:use #:cl)
  (:export
   ;; Cold construction and explicit host protection.
   #:protection-domain #:make-local-domain #:domain-owner
   #:acquire-protection #:release-protection #:require-protection
   #:collector #:precise-collector #:collector-model #:collector-domain #:collector-phase
   #:validate-binding #:collect #:collect-body #:trace-reference #:next-pending-object
   ;; Physical representation; locations are borrowed, never retained.
   #:object-model #:model-domain #:allocation-quantum #:model-covers-extent-p
   #:reference-address #:rebuild-reference #:reference-at #:object-span
   #:copy-object #:forwarded-address #:install-forwarding
   #:map-object-references #:map-root-references #:visit-reference
   #:load-reference #:store-reference
   ;; An allocator owns its inventory and free storage.
   #:allocator #:allocator-model #:allocator-domain #:allocator-base
   #:allocator-limit #:allocated-count #:admit-allocator #:allocation-capacity #:reserve #:next-allocated
   #:release-object #:free-cell-minimum-span #:initialize-free-cell #:free-cell-p #:free-cell-next
   #:bump-allocator #:make-bump-allocator #:bump-cursor #:reset-bump
   #:pool-allocator #:make-pool-allocator #:pool-stride #:pool-capacity
   ;; Exact family state, rather than a universal context or object index.
   #:cheney #:make-cheney #:cheney-source #:cheney-destination #:cheney-scan
   #:mark-sweep #:make-mark-sweep #:sweep-allocator
   #:mark-storage #:marked-p #:first-mark-p #:clear-marks #:bit-marks
   #:make-bit-marks #:marks-cover-p #:mark-count
   #:pending-stack #:make-pending-stack #:pending-capacity #:pending-peak
   #:mark-storage-of #:pending-storage-of
   ;; Hosted roots. A native host supplies its own root enumerator.
   #:vector-roots #:make-vector-roots #:root-values))
