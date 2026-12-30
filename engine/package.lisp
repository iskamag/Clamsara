(defpackage #:clamsara
  (:use #:cl #:clamsara.strata-protocol #:clamsara.strata)
  (:import-from #:clamsara.memory-protocol
                #:power-of-two-p #:cas-u64-vector #:memory-fence-primitive #:spin-loop-hint
                #:atomic-inc-u64 #:atomic-dec-u64 #:atomic-add-u64
                #:define-atomic-counters #:validate-component #:require-capability)
  (:export
   ;; Cold construction and explicit host protection.
   #:protection-domain #:make-local-domain #:admit-protection-domain #:domain-owner
   #:acquire-protection #:release-protection #:abandon-protection
   #:domain-protection-held-p #:domain-access-permitted-p #:domain-idle-p
   #:call-with-protection #:with-protection #:await-domain-grace #:as-epoch-domain
   #:bind-barriers-if-supported #:barrier-attach-plan #:define-atomic-counters
   #:with-heap-reference #:do-set-bits #:reset-shared-stratum
   #:require-protection #:require-access
   #:power-of-two-p #:power-of-two-shift #:exact-shift-index #:exact-stride-index
   #:address-limit
   #:collector #:precise-collector #:collector-model #:collector-domain #:collector-phase
   #:collector-contains-start-p #:collector-live-count #:collector-forwarding
   ;; Unified v21 Collector-Plan & Mutator Protocol
   #:collector-stats #:make-collector-stats
   #:collector-plan #:plan-family #:plan-nursery #:plan-mature #:plan-large
   #:plan-barriers #:plan-coordination #:plan-forwarding #:plan-conditionals
   #:plan-policy #:plan-stats
   ;; Pure CLOS policy double-dispatch protocol (zero TYPEP in COLLECTOR-PLAN)
   #:policy-admits-size-p #:policy-reserve #:policy-reserve-shared
   #:policy-format-reference #:policy-publish-shared
   #:policy-make-mutator-context #:policy-live-count #:policy-contains-start-p
   #:policy-collect-minor #:policy-collect-major
   #:collector-admits-size-p #:collector-reserve #:collector-reserve-shared
   #:collector-format-reference #:collector-refill #:collector-publish-shared
   #:collector-collect-minor #:collector-collect-major
   #:collector-minor-count #:collector-major-count #:collector-make-mutator-context
   #:collector-charge
   #:validate-binding #:run-collection #:collect #:collect-body #:collect-major #:collect-major-body
   #:check-admitted-allocator #:bind-collection-user #:bind-collection-users
   #:major-collection-supported-p #:begin-collection-mutation #:abort-collection #:call-in-collection-phase
   #:trace-reference #:next-pending-object #:evacuate-object
   #:prepare-collection #:finish-collection #:drain-pending
   ;; Physical representation & Downward-Closure Graph Substrate
   #:object-model #:model-domain #:allocation-quantum #:model-covers-extent-p
   #:reference-address #:reference-target #:reference-color #:with-reference-color
   #:rebuild-reference #:reference-at #:object-span
   #:copy-object #:forwarded-address #:install-forwarding #:try-install-forwarding
   #:map-object-references #:map-root-references
   #:load-reference #:store-reference #:load-reference-ordered #:store-reference-ordered
   #:cas-reference #:location-strength #:describe-reference-location
   #:reference-location-address #:field-reference-location
   #:mutator-load-reference #:mutator-store-reference #:mutator-store-field #:mutator-cas-reference
   #:mutator-init-store-reference #:mutator-bulk-copy-references #:retire-region
   ;; Reference Participants
   #:reference-participant
   #:participant-seed-roots #:participant-resolve-conditionals
   #:participant-repair-forwarded #:participant-retire-dead
   ;; Pluggable Forwarding Storage & Collection Scopes
   #:forwarding-storage #:forwarding-lookup #:forwarding-try-install
   #:forwarding-clear #:forwarding-clear-range #:forwarding-destructive-p #:forwarding-charge
   #:in-header-forwarding #:make-in-header-forwarding
   #:off-heap-forwarding-table #:make-off-heap-forwarding-table
   #:forwarding-table-indexer #:forwarding-table-stratum
   #:collection-scope #:scope-contains-address-p #:scope-boundary-seed
   #:full-heap-scope #:make-full-heap-scope
   #:allocator-scope #:make-allocator-scope
   #:predicate-scope #:make-predicate-scope
   ;; Space & Allocator Protocol
   #:allocator #:allocator-model #:allocator-domain #:allocator-base
   #:allocator-limit #:in-allocator-p #:allocated-count #:adjust-allocated-count
   #:admit-allocator #:allocation-capacity #:containing-object-start #:allocator-indexer
   #:space-contains-p #:space-reserve #:space-charge
   #:request-language #:quantized-requests #:make-quantized-requests
   #:request-minimum #:request-maximum #:request-quantum
   #:valid-request-p #:requests-aligned-p #:requests-cover-p #:allocator-requests
   #:allocation-route-covers-p #:allocation-request-valid-p
   #:reserve #:next-allocated #:allocator-start-p
   #:allocator-start-stride #:allocator-slot-count #:map-allocator-range
   #:allocator-tlab-supported-p #:lease-tlab-span #:retire-tlab-span #:tlab-publish-object
   #:release-object #:allocator-reclaimable-p #:prepare-pool-reservation
   #:free-cell-minimum-span #:initialize-free-cell #:free-cell-p #:free-cell-next
   #:bump-allocator #:make-bump-allocator #:bump-cursor #:reset-bump
   #:bounded-bump-allocator #:make-bounded-bump-allocator
   #:pool-allocator #:make-pool-allocator #:pool-stride #:pool-capacity
   #:large-object-space #:make-large-object-space
   ;; Marks & Pending Storage
   #:mark-storage #:marked-p #:first-mark-p #:clear-marks #:clear-marks-range #:clear-object-mark
   #:bit-marks #:make-bit-marks #:next-marked-object #:marks-cover-p #:birth-marks-cover-p
   #:pending-storage #:pending-capacity #:pending-covers-p
   #:reset-pending #:push-pending #:pop-pending
   #:make-pending-storage #:pending-stack #:make-pending-stack
   #:work-buffer #:make-work-buffer
   #:region-pending-storage #:make-region-pending #:pool-pending #:make-pool-pending
   #:mark-storage-of #:pending-storage-of
   ;; Classic Composable Policies
   #:cheney #:make-cheney #:cheney-source #:cheney-destination
   #:mark-sweep #:make-mark-sweep #:sweep-allocator
   #:bounded-marking #:enqueue-marked #:reset-marking-work #:finish-marking-work
   #:rescan-marked-objects
   ;; Unified Transactional Read & Write Barrier Protocol
   #:remembering-model #:model-write-barrier #:model-read-barrier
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
   #:barrier-stage-count #:barrier-stage
   #:initialize-write-barrier #:bind-write-barrier
   #:dirty-object-barrier #:remember-store #:map-dirty-objects #:clear-dirty-objects
   ;; Immix Space & GenImmix Policy
   #:immix-allocator #:make-immix-allocator #:immix-grain #:immix-line-size #:immix-block-size
   #:immix-grain-shift #:immix-line-shift #:immix-starts-stratum #:immix-lines-stratum
   #:immix-line-counts #:immix-clear-object-start #:immix-sweep-unmarked-with-stratum
   #:immix-map-starts #:immix-start-index
   #:moving-marks-cover-p #:immix-current-start-p #:immix-promotion-fits-p #:reclaim-unmarked
   #:immix-block-barrier #:make-immix-block-barrier
   #:immix-line-barrier #:make-immix-line-barrier
   #:select-evacuation-candidates #:evacuation-candidate-p #:evacuation-permitted-p
   #:genimmix #:make-genimmix #:genimmix-nursery #:genimmix-mature #:make-immix-pending
   ;; Hosted roots
   #:vector-roots #:make-vector-roots #:root-values #:roots-domain))
