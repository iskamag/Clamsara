(defpackage #:clamsara
  (:use #:cl)
  (:export
   ;; Cold construction and explicit host protection.
   #:protection-domain #:make-local-domain #:admit-protection-domain #:domain-owner
   #:acquire-protection #:release-protection #:abandon-protection
   #:domain-protection-held-p #:domain-access-permitted-p
   #:require-protection #:require-access
   #:power-of-two-p #:power-of-two-shift #:exact-shift-index #:shift-start-p
   #:collector #:precise-collector #:collector-model #:collector-domain #:collector-phase
   #:collector-contains-start-p #:collector-live-count
   #:validate-binding #:run-collection #:collect #:collect-body #:collect-major #:collect-major-body
   #:check-admitted-allocator #:bind-collection-user #:bind-collection-users
   #:major-collection-supported-p #:begin-collection-mutation #:abort-collection
   #:visitor-domain #:trace-reference #:next-pending-object
   #:prepare-collection #:finish-collection #:drain-pending
   ;; Physical representation; locations are borrowed, never retained.
   #:object-model #:model-domain #:allocation-quantum #:model-covers-extent-p
   #:reference-address #:rebuild-reference #:reference-at #:object-span
   #:copy-object #:forwarded-address #:install-forwarding #:try-install-forwarding
   #:map-object-references #:map-root-references #:visit-reference #:scan-object
   #:load-reference #:store-reference #:reference-location-address
   #:mutator-load-reference #:mutator-store-reference #:retire-region
   ;; An allocator owns its inventory and free storage.
   #:allocator #:allocator-model #:allocator-domain #:allocator-base
   #:allocator-limit #:allocated-count #:adjust-allocated-count #:admit-allocator #:allocation-capacity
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
   #:remembering-model #:model-write-barrier #:object-cards #:make-object-cards #:bind-object-cards
   #:remembered-storage #:remembered-allocator #:remembered-covers-p
   #:set-remembered #:remembered-empty-p #:next-remembered #:clear-remembered
   #:rotate-remembered #:restore-remembered #:remember-store
   #:remembered-p #:copying-generation #:make-copying-generation
   #:generation-eden #:generation-survivor #:generation-spare #:generation-mature
   #:generation-cards #:generation-pending
   #:full-copying-generation #:make-full-copying-generation
   #:generation-major-old-live #:generation-major-survivor-live
   #:sticky-pool-allocator #:sticky-mark-sweep #:make-sticky-mark-sweep #:sticky-cards
   ;; Shared bounded tracing and coarse write barriers.
   #:bounded-marking #:enqueue-marked #:reset-marking-work #:finish-marking-work
   #:rescan-marked-objects #:write-barrier #:barrier-allocator #:barrier-collector #:barrier-covers-p
   #:barrier-covers-model-p #:barrier-needs-old-value-p
   #:record-reference-pre-store #:record-reference-post-store #:record-reference-store
   #:initialize-write-barrier #:bind-write-barrier
   #:load-barrier #:load-barrier-allocator #:model-load-barrier
   #:barrier-load #:load-barrier-covers-model-p #:bind-load-barrier
   #:composed-write-barrier #:barrier-components #:make-barrier-bundle #:bind-barrier-bundle
   #:dirty-object-barrier #:map-dirty-objects #:clear-dirty-objects
   ;; Declared side metadata and collector-family composition.
   #:stratum #:make-stratum #:stratum-granularity #:stratum-cell-type
   #:stratum-default #:stratum-backing-kind #:stratum-index-kind
   #:stratum-shared-p #:stratum-phase #:stratum-atomicity #:stratum-cell-index
   #:stratum-base #:stratum-extent #:stratum-cell-count #:stratum-ref
   #:stratum-cas #:stratum-get #:stratum-bit-p #:stratum-set-bit
   #:stratum-clear-bit #:stratum-clear #:stratum-fold #:stratum-map-set-cells
   #:stratum-charge #:stratum-project #:seal-stratum #:begin-stratum-use
   #:retire-stratum #:fail-stratum
   #:matrix-stratum #:make-matrix-stratum #:matrix-rows
   #:matrix-columns #:matrix-set-edge #:matrix-edge-p #:matrix-clear-row
   #:matrix-closure
    #:host-capabilities #:make-host-capabilities
    #:family-plan #:family-class #:family-class-singleton
    #:structure-axis #:metadata-axis #:reclamation-axis #:moving-axis
    #:barrier-axis #:scope-axis #:concurrency-axis
    #:structure-contiguous #:structure-free-list #:structure-mark-region
    #:structure-sliding #:structure-superblock #:structure-regions
    #:metadata-side #:metadata-in-header #:metadata-in-pointer
    #:metadata-off-heap-table
    #:reclamation-trace #:reclamation-rc #:reclamation-search
    #:moving-none #:moving-stw-copy #:moving-stw-evacuate #:moving-sliding
    #:moving-concurrent-relocate
    #:barriers-card #:barriers-satb-pre #:barriers-incremental-update
    #:barriers-publication #:barriers-field-log #:barriers-lvb
    #:scope-global #:scope-private
    #:concurrency-stop-the-world #:concurrency-concurrent-mark
    #:concurrency-concurrent-relocate
    #:family-requirements #:family-constraint-p #:family-declaration-valid-p
    #:defaxis-choice #:deffamily #:defbuilder #:build-family
    #:find-family-declaration
    #:admit-family
    #:family-components #:make-family-components #:construct-family
    #:make-family-cheney #:make-family-mark-sweep
    #:make-family-copying-generation #:make-family-full-copying-generation
    #:make-family-sticky-mark-sweep #:make-family-genimmix
    #:component-table #:components-options #:component
    #:optional-component #:component-option #:install-declared-write-barrier
    #:family-role-components #:call-with-family #:make-family-host-capabilities
   #:cheney-family #:mark-sweep-family #:copying-generation-family
   #:sticky-mark-sweep-family #:genimmix-family #:c4-family
   #:g1-family #:iso-g1-family #:claimore-family
   ;; Block/line storage and direct-promotion GenImmix.
   #:immix-allocator #:make-immix-allocator #:immix-grain #:immix-line-size #:immix-block-size
   #:moving-marks-cover-p #:immix-current-start-p #:immix-promotion-fits-p #:reclaim-unmarked
   #:immix-block-barrier #:make-immix-block-barrier
   #:immix-line-barrier #:make-immix-line-barrier
   #:select-evacuation-candidates #:evacuation-candidate-p #:evacuation-permitted-p
   #:genimmix #:make-genimmix #:genimmix-nursery #:genimmix-mature #:make-immix-pending
   ;; Hosted roots. A native host supplies its own root enumerator.
   #:vector-roots #:make-vector-roots #:root-values))
