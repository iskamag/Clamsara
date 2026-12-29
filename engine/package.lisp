(defpackage #:clamsara
  (:use #:cl #:clamsara.strata-protocol #:clamsara.strata)
  (:import-from #:clamsara.memory-protocol
                #:power-of-two-p #:cas-u64-vector #:memory-fence-primitive #:spin-loop-hint
                #:spin-lock-u64 #:spin-unlock-u64 #:with-spin-lock
                #:atomic-inc-u64 #:atomic-dec-u64 #:atomic-add-u64
                #:define-atomic-counters)
  (:export
   ;; Cold construction and explicit host protection.
   #:protection-domain #:make-local-domain #:admit-protection-domain #:domain-owner
   #:acquire-protection #:release-protection #:abandon-protection
   #:domain-protection-held-p #:domain-access-permitted-p #:domain-idle-p
   #:call-with-protection #:with-protection #:with-spin-lock #:define-atomic-counters
   #:with-heap-reference #:do-set-bits #:reset-shared-stratum
   #:require-protection #:require-access
   #:power-of-two-p #:power-of-two-shift #:exact-shift-index #:shift-start-p
   #:collector #:precise-collector #:collector-model #:collector-domain #:collector-phase
   #:collector-contains-start-p #:collector-live-count #:collector-forwarding
   #:collector-admits-size-p #:collector-reserve #:collector-reserve-shared
   #:collector-format-reference #:collector-refill #:collector-publish-shared
   #:collector-minor-count #:collector-major-count #:collector-make-mutator-context
   #:validate-binding #:run-collection #:collect #:collect-body #:collect-major #:collect-major-body
   #:check-admitted-allocator #:bind-collection-user #:bind-collection-users
   #:major-collection-supported-p #:begin-collection-mutation #:abort-collection
   #:visitor-domain #:trace-reference #:next-pending-object
   #:prepare-collection #:finish-collection #:drain-pending
   ;; Physical representation & Graph Substrate (Concept 1).
   #:object-model #:model-domain #:allocation-quantum #:model-covers-extent-p
   #:reference-address #:reference-target #:reference-color #:with-reference-color
   #:rebuild-reference #:reference-at #:object-span
   #:copy-object #:forwarded-address #:install-forwarding #:try-install-forwarding
   #:map-object-references #:map-root-references #:visit-reference #:scan-object
   #:load-reference #:store-reference #:load-reference-ordered #:store-reference-ordered
   #:cas-reference #:location-strength #:describe-reference-location
   #:reference-location-address #:field-reference-location
   #:mutator-load-reference #:mutator-store-reference #:mutator-store-field #:mutator-cas-reference
   #:mutator-init-store-reference #:mutator-bulk-copy-references #:retire-region
   ;; Reference Participants (roots, conditionals, DLG-r published roots, Evha directories).
   #:reference-participant
   #:participant-seed-roots #:participant-resolve-conditionals
   #:participant-repair-forwarded #:participant-retire-dead
   ;; Pluggable Forwarding Storage & Collection Scopes (Concept 5).
   #:forwarding-storage #:forwarding-lookup #:forwarding-try-install
   #:forwarding-clear #:forwarding-destructive-p #:forwarding-charge
   #:in-header-forwarding #:make-in-header-forwarding
   #:off-heap-forwarding-table #:make-off-heap-forwarding-table
   #:forwarding-table-indexer #:forwarding-table-stratum
   #:collection-scope #:scope-contains-address-p #:scope-boundary-seed
   #:full-heap-scope #:make-full-heap-scope
   #:allocator-scope #:make-allocator-scope
   #:predicate-scope #:make-predicate-scope
   ;; An allocator owns its inventory and free storage (Concept 3 Geometry).
   #:allocator #:allocator-model #:allocator-domain #:allocator-base
   #:allocator-limit #:in-allocator-p #:allocated-count #:adjust-allocated-count #:admit-allocator #:allocation-capacity
   #:containing-object-start #:allocator-indexer
   #:request-language #:quantized-requests #:make-quantized-requests
   #:request-minimum #:request-maximum #:request-quantum
   #:valid-request-p #:requests-aligned-p #:requests-cover-p #:allocator-requests
   #:allocation-route-covers-p
   #:allocation-request-valid-p #:reserve #:next-allocated #:allocator-start-p
   #:allocator-start-stride #:allocator-slot-count #:map-allocator-range
   #:allocator-tlab-supported-p #:lease-tlab-span #:retire-tlab-span #:tlab-publish-object
   #:release-object #:allocator-reclaimable-p #:prepare-pool-reservation
   #:free-cell-minimum-span #:initialize-free-cell #:free-cell-p #:free-cell-next
   #:bump-allocator #:make-bump-allocator #:bump-cursor #:reset-bump
   #:bounded-bump-allocator #:make-bounded-bump-allocator
   #:pool-allocator #:make-pool-allocator #:pool-stride #:pool-capacity
   ;; Exact family state, rather than a universal context or object index.
   #:cheney #:make-cheney #:cheney-source #:cheney-destination
   #:mark-sweep #:make-mark-sweep #:sweep-allocator
   #:mark-storage #:marked-p #:first-mark-p #:clear-marks #:clear-marks-range #:clear-object-mark #:bit-marks
   #:next-marked-object
   #:make-bit-marks #:marks-cover-p #:birth-marks-cover-p
   #:pending-storage #:pending-capacity #:pending-covers-p
   #:reset-pending #:push-pending #:pop-pending
   #:make-pending-storage #:pending-stack #:make-pending-stack
   #:work-buffer #:make-work-buffer
   #:pool-pending #:make-pool-pending
   #:generation-pending-storage #:make-generation-pending
   #:region-pending-storage #:make-region-pending
   #:mark-storage-of #:pending-storage-of
   #:remembering-model #:model-write-barrier #:model-read-barrier
   #:object-cards #:make-object-cards #:bind-object-cards
   #:remembered-storage #:remembered-allocator #:remembered-covers-p
   #:set-remembered #:remembered-empty-p #:next-remembered #:clear-remembered
   #:rotate-remembered #:restore-remembered #:remember-store
   #:remembered-p #:copying-generation #:make-copying-generation
   #:generation-eden #:generation-survivor #:generation-spare #:generation-mature
   #:generation-cards #:generation-pending
   #:full-copying-generation #:make-full-copying-generation
   #:generation-major-old-live #:generation-major-survivor-live
   #:sticky-pool-allocator #:sticky-mark-sweep #:make-sticky-mark-sweep #:sticky-cards
   ;; Shared bounded tracing and unified transactional read/write barriers (Concept 4).
   #:bounded-marking #:enqueue-marked #:reset-marking-work #:finish-marking-work
   #:rescan-marked-objects
   #:read-barrier #:read-barrier-covers-model-p #:bind-read-barrier
   #:barrier-pre-load-admit #:barrier-post-load-validate #:barrier-post-load-heal
   #:barrier-post-load-release #:barrier-heal-cas-win-p #:barrier-read
   #:read-barrier-pipeline #:make-read-barrier-pipeline
   #:write-barrier #:barrier-allocator #:barrier-collector #:barrier-covers-p
   #:barrier-covers-model-p #:barrier-needs-old-value-p #:barrier-needs-source-object-p
   #:barrier-pre-admit #:barrier-transform-store-value #:barrier-rollback-store
   #:record-reference-pre-store #:record-reference-pre-store-with-source
   #:record-reference-post-store #:record-reference-store
   #:record-reference-init-store
   #:barrier-pipeline #:make-barrier-pipeline #:barrier-pipeline-stages
   #:initialize-write-barrier #:bind-write-barrier
   #:dirty-object-barrier #:map-dirty-objects #:clear-dirty-objects
   ;; Block/line storage and direct-promotion GenImmix.
   #:immix-allocator #:make-immix-allocator #:immix-grain #:immix-line-size #:immix-block-size
   #:immix-grain-shift #:immix-line-shift #:immix-starts-stratum #:immix-lines-stratum
   #:immix-line-counts #:immix-clear-object-start #:immix-sweep-unmarked-with-stratum
   #:immix-map-starts
   #:moving-marks-cover-p #:immix-current-start-p #:immix-promotion-fits-p #:reclaim-unmarked
   #:immix-block-barrier #:make-immix-block-barrier
   #:immix-line-barrier #:make-immix-line-barrier
   #:select-evacuation-candidates #:evacuation-candidate-p #:evacuation-permitted-p
   #:genimmix #:make-genimmix #:genimmix-nursery #:genimmix-mature #:make-immix-pending
   ;; Hosted roots. A native host supplies its own root enumerator.
   #:vector-roots #:make-vector-roots #:root-values))
