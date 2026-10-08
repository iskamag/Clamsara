;;;; Clamsara canonical implementation. No conformance claim beyond the tests.

(asdf:defsystem :clamsara/protocol
  :version "0.1.0"
  :description "Portable v16 client declarations; no target conformance claim."
  :depends-on ()
  :serial t
  :components ((:file "src/package")
               (:module "src/client"
                :serial t
                :components ((:file "visitors")(:file "object-model")(:file "metadata")(:file "roots")(:file "finalizers")(:file "atomics")(:file "mapping")(:file "diagnostics")(:file "coordinator")(:file "checkpoint")))))

(asdf:defsystem :clamsara/construction/protocol
  :version "0.1.0"
  :depends-on (:clamsara/protocol)
  :serial t
  :components ((:file "src/construction/protocol")
               (:file "src/construction/object-model-binding")))

(asdf:defsystem :clamsara/staging-buffer
  :version "0.1.0"
  :description "Construction-owned bounded payload scratch for reference clients."
  :depends-on (:clamsara/construction/protocol)
  :components ((:file "src/models/staging-buffer")))

(asdf:defsystem :clamsara/integer-storage
  :description "Cold integer banks sized to their complete admitted value bounds."
  :depends-on (:clamsara/construction/protocol)
  :components ((:file "src/models/integer-storage")))

(asdf:defsystem :clamsara/word-model
  :version "0.1.0"
  :description "Independent fixed-word object ABI with construction-owned pools."
  :depends-on (:clamsara/staging-buffer :clamsara/integer-storage)
  :serial t
  :components ((:file "src/models/word-model")
               (:file "src/models/word-relocation-format")
               (:file "src/models/word-checkpoint")))

(asdf:defsystem :clamsara/staged-read
  :version "0.1.0"
  :description "Actual client-owned read borrows over retained staged payload."
  :depends-on (:clamsara/host :clamsara/word-model)
  :components ((:file "src/models/staged-read")))

(asdf:defsystem :clamsara/relocation-format
  :description "Immutable canonical formats and exact staging pool receipts."
  :depends-on (:clamsara/host)
  :components ((:file "src/models/relocation-format")))

(asdf:defsystem :clamsara/portability/test
  :description "Cold MOP admission and explicit hosted capability boundaries."
  :depends-on (:clamsara/claimore/no-scan-mgc :clamsara/word-model)
  :components ((:file "test/runtime/portability"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.portability.test :run-portability-tests)
               (error "Portable cold boundaries failed"))))

(asdf:defsystem :clamsara/protocol/test
  :version "0.1.0"
  :depends-on (:clamsara/protocol)
  :components ((:file "test/client/protocol-contract"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.client.test
                                      :run-v14-client-contracts)
               (error "v14 client protocol contracts failed"))))

(asdf:defsystem :clamsara/construction
  :version "0.1.0"
  :depends-on (:clamsara/construction/protocol)
  :serial t
  :components ((:module "src/construction" :serial t
                :components ((:file "records") (:file "graph")
                             (:file "validation") (:file "layout") (:file "build")))))

(asdf:defsystem :clamsara/metadata/protocol
  :version "0.1.0"
  :depends-on (:clamsara/construction/protocol)
  :components ((:file "src/metadata/protocol")))

(asdf:defsystem :clamsara/metadata
  :version "0.1.0"
  :depends-on (:clamsara/metadata/protocol)
  :serial t
  :components ((:file "src/metadata/metadata") (:file "src/metadata/bulk-starts") (:file "src/metadata/checkpoint")))

(asdf:defsystem :clamsara/host-base
  :version "0.1.0"
  :description "Serialized SBCL host mechanisms; not target supervisor admission."
  :depends-on (:clamsara/construction :clamsara/metadata)
  :serial t
  :components ((:module "src/host" :serial t
                :components ((:file "roots") (:file "coordinator")
                             (:file "resources") (:file "address-space")
                             (:file "coordinator-checkpoint")))))

(asdf:defsystem :clamsara/runtime
  :version "0.1.0"
  :description "Clean sequential collector runtime under validation."
  :depends-on (:clamsara/host-base :closer-mop)
  :serial t
  :components ((:module "src/runtime" :serial t
                :components ((:file "protocol") (:file "space-storage") (:file "records") (:file "checkpoint-primitives") (:file "barrier") (:file "finalizers") (:file "trace") (:file "participants") (:file "spaces") (:file "nogc") (:file "immix") (:file "cycle") (:file "allocation")
                             (:file "checkpoint-state") (:file "checkpoint")))))

(asdf:defsystem :clamsara/construction/test
  :version "0.1.0"
  :depends-on (:clamsara/construction)
  :components ()
  :perform (asdf:test-op (operation component)
             (declare (ignore operation))
             (uiop:run-program
              (list "sbcl" "--noinform" "--no-sysinit" "--no-userinit" "--script"
                    (namestring (asdf:system-relative-pathname
                                 component "test/construction/contract.lisp")))
              :output *standard-output* :error-output *error-output*)))

(asdf:defsystem :clamsara/host
  :version "0.1.0"
  :description "Hosted object representation and atomic-place client."
  :depends-on (:clamsara/host-base :clamsara/staging-buffer :clamsara/integer-storage)
  :serial t
  :components ((:file "src/host/object-model")
               (:file "src/host/fields")
               (:file "src/host/atomics")
               (:file "src/host/auxiliary")
               (:file "src/host/checkpoint-state")))

(asdf:defsystem :clamsara/claimore/peel
  :version "0.1.0"
  :description "Bounded descending relation query; no collector/publication admission."
  :depends-on (:clamsara/protocol)
  :components ((:file "src/claimore/peel")))

(asdf:defsystem :clamsara/claimore/peel/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/peel)
  :components ((:file "test/claimore/peel"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.matrix.test :run-peel-tests)
               (error "Claimore relation peeling failed"))))

(asdf:defsystem :clamsara/claimore/relations
  :version "0.1.0"
  :description "Nursery allocation/store facts; not a complete Claimore collector."
  :depends-on (:clamsara/runtime :clamsara/claimore/peel)
  :components ((:file "src/claimore/relations")))

(asdf:defsystem :clamsara/claimore/relations/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/relations :clamsara/host :clamsara/word-model)
  :components ((:file "test/claimore/relations"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.relations.test :run-relation-tests)
               (error "Claimore nursery facts failed"))))

(asdf:defsystem :clamsara/claimore/incoming
  :version "0.1.0"
  :description "Typed nursery incoming leases and staged source repair."
  :depends-on (:clamsara/claimore/relations)
  :components ((:file "src/claimore/incoming")))

(asdf:defsystem :clamsara/claimore/incoming/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/incoming :clamsara/claimore/relations/test)
  :components ((:file "test/claimore/incoming"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.incoming.test :run-incoming-tests)
               (error "Claimore incoming leases failed"))))

(asdf:defsystem :clamsara/claimore/incoming-indexed/test
  :version "0.1.0"
  :description "Fixed indexed reborrowing under real incoming movement ownership."
  :depends-on (:clamsara/claimore/incoming/test)
  :components ((:file "test/claimore/incoming-indexed"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.incoming-indexed.test :run-indexed-incoming-tests)
               (error "Claimore indexed incoming leases failed"))))

(asdf:defsystem :clamsara/claimore/rebuild/test
  :version "0.1.0"
  :description "Protected physical metadata refresh and optional line-owner composition."
  :depends-on (:clamsara/claimore/incoming/test)
  :components ((:file "test/claimore/rebuild"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.rebuild.test :run-rebuild-tests)
               (error "Claimore metadata refresh failed"))))

(asdf:defsystem :clamsara/claimore/mgc
  :version "0.1.0"
  :description "Actual descending nonmoving nursery MGC under covering-stop reference coordination."
  :depends-on (:clamsara/claimore/incoming)
  :components ((:file "src/claimore/mgc")))

(asdf:defsystem :clamsara/claimore/root-input
  :description "Maintained exact current nursery root counts"
  :serial t
  :depends-on (:clamsara/claimore/mgc :clamsara/host)
  :components ((:file "src/claimore/root-input")))

(asdf:defsystem :clamsara/claimore/conditionals
  :description "Maintained nursery conditional leases and dead-target corrections"
  :depends-on (:clamsara/claimore/mgc)
  :serial t
  :components ((:file "src/claimore/conditionals") (:file "src/claimore/finalizer-pins")))

(asdf:defsystem :clamsara/claimore/conditionals/ovc
  :depends-on (:clamsara/claimore/conditionals :clamsara/claimore/ovc)
  :components ((:file "src/claimore/conditional-ovc")))

(asdf:defsystem :clamsara/claimore/conditionals/test
  :depends-on (:clamsara/claimore/conditionals/ovc :clamsara/claimore/relations/test)
  :components ((:file "test/claimore/conditionals"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.conditionals.test :run-conditional-tests)
               (error "Sparse nursery conditional ownership failed"))))
(asdf:defsystem :clamsara/claimore/no-scan-mgc
  :description "Maintained-plane MGC with cycle-owned granule reclamation"
  :serial t
  :depends-on (:clamsara/claimore/root-input :clamsara/claimore/conditionals/ovc
               :clamsara/claimore/granule-retirement/backend)
  :components ((:file "src/claimore/no-scan-mgc")))

(asdf:defsystem :clamsara/claimore/no-scan-mgc/test
  :depends-on (:clamsara/claimore/no-scan-mgc/publication :clamsara/host/concurrent-atomics
               :clamsara/host/granule-retirement
               :clamsara/word-model/granule-retirement :clamsara/claimore/relations/test)
  :components ((:file "test/claimore/no-scan-mgc"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.no-scan.test :run-no-scan-tests)
               (error "No-scan nursery MGC failed"))))

(asdf:defsystem :clamsara/claimore/no-scan-mgc/retained
  :description "Explicit saved-cut composition with the sparse nursery driver"
  :depends-on (:clamsara/claimore/no-scan-mgc :clamsara/claimore/retained-view)
  :components ((:file "src/claimore/no-scan-retained")))

(asdf:defsystem :clamsara/claimore/no-scan-mgc/publication
  :description "Static sparse-plan, publisher grace and explicit saved-cut combinations"
  :depends-on (:clamsara/claimore/no-scan-mgc/retained
               :clamsara/claimore/publication-views :clamsara/claimore/required-publication)
  :components ((:file "src/claimore/no-scan-publication")))

(asdf:defsystem :clamsara/claimore/mgc/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/mgc :clamsara/claimore/relations/test)
  :components ((:file "test/claimore/mgc"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.mgc.test :run-mgc-tests)
               (error "Claimore MGC binding failed"))))

(asdf:defsystem :clamsara/claimore/granule-retirement
  :depends-on (:clamsara/claimore/mgc)
  :components ((:file "src/claimore/granule-retirement")))

(asdf:defsystem :clamsara/claimore/granule-retirement/backend
  :depends-on (:clamsara/claimore/granule-retirement :clamsara/metadata)
  :components ((:file "src/claimore/granule-retirement-backend")))

(asdf:defsystem :clamsara/host/granule-retirement
  :description "Hosted bulk namespace revocation; no target supervisor admission."
  :depends-on (:clamsara/host :clamsara/claimore/granule-retirement/backend)
  :components ((:file "src/host/nursery-retirement")))

(asdf:defsystem :clamsara/word-model/granule-retirement
  :depends-on (:clamsara/word-model :clamsara/claimore/granule-retirement/backend)
  :components ((:file "src/models/word-nursery-retirement")))

(asdf:defsystem :clamsara/claimore/granule-retirement/test
  :depends-on (:clamsara/host/granule-retirement :clamsara/word-model/granule-retirement
               :clamsara/claimore/relations/test)
  :components ((:file "test/claimore/granule-retirement"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.granule-retirement.test
                                     :run-granule-retirement-tests)
               (error "Granule retirement geometry/authority failed"))))

(asdf:defsystem :clamsara/claimore/ovc
  :description "Precise stopped sliding nursery driver with full metadata refresh"
  :depends-on (:clamsara/claimore/mgc :clamsara/relocation-format)
  :components ((:file "src/claimore/ovc")))

(asdf:defsystem :clamsara/claimore/ovc/test
  :depends-on (:clamsara/claimore/ovc :clamsara/claimore/rebuild/test
               :clamsara/test/staging-observers)
  :components ((:file "test/claimore/ovc"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.ovc.test :run-ovc-tests)
               (error "Claimore OVC histories failed"))))

(asdf:defsystem :clamsara/claimore/typed-ovc/test
  :depends-on (:clamsara/claimore/ovc/test :clamsara/staged-read)
  :components ((:file "test/claimore/typed-ovc"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.typed-ovc.test :run-typed-ovc-tests)
               (error "Typed OVC histories failed"))))

(asdf:defsystem :clamsara/claimore/retained-view
  :version "0.1.0"
  :description "Retained immutable nursery source/payload/root view mechanism."
  :depends-on (:clamsara/claimore/ovc :clamsara/staged-read)
  :components ((:file "src/claimore/retained-view")))

(asdf:defsystem :clamsara/claimore/retained-view/test
  :depends-on (:clamsara/claimore/retained-view :clamsara/claimore/relations/test
               :clamsara/test/staging-observers)
  :components ((:file "test/claimore/retained-view"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.retained-view.test :run-retained-view-tests)
               (error "Retained nursery view histories failed"))))

(asdf:defsystem :clamsara/claimore/required-publication
  :description "Required exact-view publication before local MGC stop release"
  :depends-on (:clamsara/claimore/retained-view)
  :components ((:file "src/claimore/required-publication")))

(asdf:defsystem :clamsara/claimore/required-publication/test
  :depends-on (:clamsara/claimore/required-publication :clamsara/claimore/retained-view/test)
  :components ((:file "test/claimore/required-publication"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.required-publication.test
                                     :run-required-publication-tests)
               (error "Required MGC publication histories failed"))))

(asdf:defsystem :clamsara/claimore/checkpoint-request/test
  :depends-on (:clamsara/claimore/required-publication/test)
  :components ((:file "test/claimore/checkpoint-request"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.checkpoint-request.test :run-checkpoint-request-tests)
               (error "Explicit checkpoint request histories failed"))))

(asdf:defsystem :clamsara
  :version "0.1.0"
  :description "Clamsara: sequential hosted v16 collector framework."
  :depends-on (:clamsara/runtime :clamsara/host :clamsara/claimore/no-scan-mgc
               :clamsara/host/granule-retirement)
  :in-order-to ((asdf:test-op (asdf:test-op :clamsara/test))))

(asdf:defsystem :clamsara/word-model/test
  :version "0.1.0"
  :depends-on (:clamsara/word-model :clamsara/quality/generational/test)
  :components ((:file "test/runtime/word-model") (:file "test/runtime/word-ordinal-planes"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.runtime.word-model.test
                                           :run-word-model-tests)
                          (uiop:symbol-call :clamsara.runtime.word-ordinals.test
                                           :run-word-ordinal-tests))
               (error "Independent word model failed"))))

(asdf:defsystem :clamsara/runtime/staging-ownership/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/location-handle-lifecycle/test)
  :components ((:file "test/runtime/staging-ownership"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staging-ownership.test :run-staging-ownership-tests)
               (error "Staged ownership failed"))))

(asdf:defsystem :clamsara/test/staging-observers
  :depends-on (:clamsara/protocol)
  :components ((:file "test/staging-observers")))

(asdf:defsystem :clamsara/runtime/staging-admission/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/staging-buffer/test :clamsara/test/staging-observers)
  :components ((:file "test/runtime/staging-admission"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staging-admission.test :run-staging-admission-tests)
               (error "Staging resource admission failed"))))

(asdf:defsystem :clamsara/runtime/staging-checkpoint/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/staging-admission/test :clamsara/runtime/checkpoint-ephemerons/test)
  :components ((:file "test/runtime/staging-checkpoint"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staging-checkpoint.test :run-staging-checkpoint-tests)
               (error "Staging checkpoint budgets failed"))))

(asdf:defsystem :clamsara/runtime/staging-destinations/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/staging-ownership/test)
  :components ((:file "test/runtime/staging-destinations"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staging-destinations.test :run-staging-destination-tests)
               (error "Staged destination preparation failed"))))

(asdf:defsystem :clamsara/runtime/staged-borrow/test
  :version "0.1.0"
  :description "Bounded scalar staged access under real mapper-owned borrows."
  :depends-on (:clamsara/quality/support :clamsara/word-model)
  :components ((:file "test/runtime/staged-borrow"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staged-borrow.test :run-staged-borrow-tests)
               (error "Staged scalar borrow histories failed"))))

(asdf:defsystem :clamsara/runtime/staging-geometry/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/staging-admission/test :clamsara/runtime/staged-borrow/test
               :clamsara/runtime/staging-checkpoint/test :clamsara/staged-read)
  :components ((:file "test/runtime/staging-geometry"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staging-geometry.test :run-staging-geometry-tests)
               (error "Staged backing geometry failed"))))

(asdf:defsystem :clamsara/runtime/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime)
  :components ((:file "test/barrier/barrier"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.barrier.test
                                      :run-v14-barrier-contracts)
               (error "Barrier contracts failed"))))

(asdf:defsystem :clamsara/runtime/conditionals/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support :clamsara/word-model)
  :components ((:file "test/runtime/conditionals"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.conditionals.test
                                      :run-conditional-tests)
               (error "Conditional replay failed"))))

(asdf:defsystem :clamsara/runtime/space-selection/test
  :version "0.1.0"
  :depends-on (:clamsara :clamsara/host)
  :components ((:file "test/runtime/space-selection"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.space-selection.test
                                      :run-space-selection-tests)
               (error "Selected space lifecycle failed"))))

(asdf:defsystem :clamsara/runtime/reference-interpretation/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/reference-identity/test :clamsara/word-model)
  :components ((:file "test/runtime/reference-interpretation"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.reference-interpretation.test
                                      :run-reference-interpretation-tests)
               (error "Retained reference interpretation failed"))))

(asdf:defsystem :clamsara/runtime/location-handle-lifecycle/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/location-identity/test)
  :components ((:file "test/runtime/location-handle-lifecycle"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.location-handle-lifecycle.test
                                      :run-location-handle-lifecycle-tests)
               (error "Location handle ownership/lifecycle failed"))))

(asdf:defsystem :clamsara/runtime/location-identity/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/barrier-history/test :clamsara/word-model)
  :components ((:file "test/runtime/location-identity"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.location-identity.test
                                      :run-location-identity-tests)
               (error "Object-location identity failed"))))

(asdf:defsystem :clamsara/host/test
  :version "0.1.0"
  :depends-on (:clamsara/host-base)
  :serial t
  :components ((:file "test/host/roots") (:file "test/host/coordination")
               (:file "test/host/root-unregister"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.host.test
                                           :run-v14-root-host-contracts)
                          (uiop:symbol-call :clamsara.host.coordination.test
                                           :run-v14-coordination-host-contracts)
                          (uiop:symbol-call :clamsara.host.unregister.test
                                           :run-root-unregister-tests))
               (error "Host contracts failed"))))

(asdf:defsystem :clamsara/acceptance/test
  :version "0.1.0"
  :depends-on (:clamsara)
  :serial t
  :components ((:file "test/acceptance/metadata-safety")
               (:file "test/acceptance/host-safety")
               (:file "test/acceptance/resources-layout")
               (:file "test/acceptance/conditional-lifecycle")
               (:file "test/acceptance/ephemeron-key")
               (:file "test/acceptance/object-model-safety"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.acceptance.metadata
                                           :run-metadata-safety-acceptance)
                          (uiop:symbol-call :clamsara.acceptance.host
                                           :run-host-safety-acceptance)
                          (uiop:symbol-call :clamsara.acceptance.resources-layout
                                           :run-resources-layout-acceptance)
                          (uiop:symbol-call :clamsara.acceptance.conditional-lifecycle
                                           :run-conditional-lifecycle-acceptance)
                          (uiop:symbol-call :clamsara.acceptance.ephemeron-key
                                           :run-ephemeron-key-acceptance)
                          (uiop:symbol-call :clamsara.acceptance.object-model
                                           :run-object-model-safety-acceptance))
               (error "Acceptance contracts failed"))))

(asdf:defsystem :clamsara/test
  :version "0.1.0"
  :description "Current rewrite contracts; not full benchmark/target acceptance."
  :depends-on (:clamsara)
  :in-order-to ((asdf:test-op (asdf:test-op :clamsara/protocol/test)
                             (asdf:test-op :clamsara/host/default-storage/test)
                             (asdf:test-op :clamsara/host/runtime-planes/test)
                             (asdf:test-op :clamsara/claimore/peel/test)
                             (asdf:test-op :clamsara/claimore/relations/test)
                             (asdf:test-op :clamsara/claimore/incoming/test)
                             (asdf:test-op :clamsara/claimore/incoming-indexed/test)
                             (asdf:test-op :clamsara/claimore/rebuild/test)
                             (asdf:test-op :clamsara/claimore/mgc/test)
                             (asdf:test-op :clamsara/claimore/conditionals/test)
                             (asdf:test-op :clamsara/claimore/no-scan-mgc/test)
                             (asdf:test-op :clamsara/claimore/ovc/test)
                             (asdf:test-op :clamsara/claimore/typed-ovc/test)
                             (asdf:test-op :clamsara/claimore/publication/test)
                             (asdf:test-op :clamsara/claimore/publication-cycle/test)
                             (asdf:test-op :clamsara/claimore/retained-view/test)
                             (asdf:test-op :clamsara/claimore/required-publication/test)
                             (asdf:test-op :clamsara/claimore/checkpoint-request/test)
                             (asdf:test-op :clamsara/claimore/publication-views/test)
                             (asdf:test-op :clamsara/runtime/collection-refusals/test)
                             (asdf:test-op :clamsara/construction/test)
                             (asdf:test-op :clamsara/construction/acquisition/test)
                             (asdf:test-op :clamsara/construction/host-acquisition/test)
                             (asdf:test-op :clamsara/construction/final-constraints/test)
                             (asdf:test-op :clamsara/construction/typed-storage/test)
                             (asdf:test-op :clamsara/construction/model-binding/test)
                             (asdf:test-op :clamsara/runtime/completed-backing/test)
                             (asdf:test-op :clamsara/host/test)
                             (asdf:test-op :clamsara/host/coordinator-retirement/test)
                             (asdf:test-op :clamsara/host/atomics/test)
                             (asdf:test-op :clamsara/metadata/mature-state/test)
                             (asdf:test-op :clamsara/host/fields/test)
                             (asdf:test-op :clamsara/runtime/test)
                             (asdf:test-op :clamsara/runtime/lifecycle/test)
                             (asdf:test-op :clamsara/metadata/ordinal/test)
                             (asdf:test-op :clamsara/metadata/protocol/test)
                             (asdf:test-op :clamsara/metadata/protocol/construction/test)
                             (asdf:test-op :clamsara/metadata/storage/test)
                             (asdf:test-op :clamsara/metadata/bulk-starts/test)
                             (asdf:test-op :clamsara/metadata/offered-enumeration/test)
                             (asdf:test-op :clamsara/runtime/participants/test)
                             (asdf:test-op :clamsara/runtime/owner-visitors/test)
                             (asdf:test-op :clamsara/runtime/unknown-exits/test)
                             (asdf:test-op :clamsara/runtime/root-identity/test)
                             (asdf:test-op :clamsara/runtime/staging-buffer/test)
                             (asdf:test-op :clamsara/runtime/staging-admission/test)
                             (asdf:test-op :clamsara/runtime/staging-checkpoint/test)
                             (asdf:test-op :clamsara/runtime/staged-borrow/test)
                             (asdf:test-op :clamsara/runtime/staging-geometry/test)
                             (asdf:test-op :clamsara/runtime/reference-identity/test)
                             (asdf:test-op :clamsara/runtime/reference-interpretation/test)
                             (asdf:test-op :clamsara/word-model/test)
                             (asdf:test-op :clamsara/runtime/location-identity/test)
                             (asdf:test-op :clamsara/runtime/location-handle-lifecycle/test)
                             (asdf:test-op :clamsara/runtime/staging-ownership/test)
                             (asdf:test-op :clamsara/runtime/staging-destinations/test)
                             (asdf:test-op :clamsara/runtime/space-selection/test)
                             (asdf:test-op :clamsara/runtime/conditionals/test)
                             (asdf:test-op :clamsara/runtime/checkpoint/test)
                             (asdf:test-op :clamsara/runtime/checkpoint-ephemerons/test)
                             (asdf:test-op :clamsara/acceptance/test)
                             (asdf:test-op :clamsara/quality/driver-quiescence/test)
                             (asdf:test-op :clamsara/quality/stateful/test)
                             (asdf:test-op :clamsara/quality/barrier-history/test)
                             (asdf:test-op :clamsara/quality/root-read/test)
                             (asdf:test-op :clamsara/quality/barrier-final/test)
                             (asdf:test-op :clamsara/quality/barrier-rejection/test)
                             (asdf:test-op :clamsara/quality/barrier-admission/test)
                             (asdf:test-op :clamsara/quality/allocation/test)
                             (asdf:test-op :clamsara/quality/allocation-ownership/test)
                             (asdf:test-op :clamsara/quality/kind-snapshots/test)
                             (asdf:test-op :clamsara/quality/representation-capacity/test)
                             (asdf:test-op :clamsara/quality/reference-variants/test)
                             (asdf:test-op :clamsara/quality/finalizers/test)
                             (asdf:test-op :clamsara/quality/finalizer-drain/test)
                             (asdf:test-op :clamsara/quality/model-resources/test)
                             (asdf:test-op :clamsara/generational/test)
                             (asdf:test-op :clamsara/quality/generational/test)
                             (asdf:test-op :clamsara/tools/test)
                             (asdf:test-op :clamsara/quality/test))))

(asdf:defsystem :clamsara/runtime/checkpoint/test
  :version "0.1.0"
  :description "Actual settled collector lease, coverage and inactive restart."
  :depends-on (:clamsara/quality/generational/test :clamsara/word-model)
  :serial t
  :components ((:file "test/runtime/checkpoint-state")
               (:file "test/runtime/checkpoint-owner")
               (:file "test/runtime/checkpoint"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.runtime.checkpoint-state.test
                                           :run-checkpoint-state-tests)
                          (uiop:symbol-call :clamsara.runtime.checkpoint.test
                                           :run-checkpoint-tests)
                          (uiop:symbol-call :clamsara.runtime.checkpoint-owner.test
                                           :run-checkpoint-owner-tests))
               (error "Collector checkpoint protocol failed"))))

(asdf:defsystem :clamsara/runtime/checkpoint-ephemerons/test
  :version "0.1.0"
  :description "Value-first inactive ephemerons after collection and settled restart."
  :depends-on (:clamsara/quality/support :clamsara/word-model)
  :components ((:file "test/runtime/checkpoint-ephemerons"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.checkpoint-ephemerons.test
                                      :run-checkpoint-ephemeron-tests)
               (error "Inactive ephemeron checkpoint failed"))))

(asdf:defsystem :clamsara/quality/barrier-final/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/barrier-history/test)
  :components ((:file "test/quality/barrier-final"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.barrier-history :run-barrier-final-tests)
               (error "Final-value barrier validation failed"))))

(asdf:defsystem :clamsara/quality/barrier-rejection/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/barrier-final/test)
  :components ((:file "test/quality/barrier-rejection"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.barrier-history :run-barrier-rejection-tests)
               (error "Expected transform rejection failed"))))

(asdf:defsystem :clamsara/quality/root-read/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/barrier-history/test)
  :components ((:file "test/quality/root-read"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.barrier-history :run-root-read-tests)
               (error "Guarded root reads failed"))))

(asdf:defsystem :clamsara/quality/barrier-history/test
  :version "0.1.0"
  :description "Hosted composed-barrier histories; not target/full conformance."
  :depends-on (:clamsara/quality/support)
  :serial t
  :components ((:file "test/quality/barrier-history")
               (:file "test/quality/barrier-edges")
               (:file "test/quality/barrier-claims")
               (:file "test/quality/barrier-boundaries"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.barrier-history
                                           :run-barrier-history-tests)
                          (uiop:symbol-call :clamsara.quality.barrier-history
                                           :run-barrier-edge-tests)
                          (uiop:symbol-call :clamsara.quality.barrier-claims
                                           :run-barrier-claim-tests)
                          (uiop:symbol-call :clamsara.quality.barrier-boundaries
                                           :run-barrier-boundary-tests))
               (error "Barrier history contracts failed"))))

(asdf:defsystem :clamsara/quality/barrier-admission/test
  :version "0.1.0"
  :description "Hosted opaque-token admission histories; not full/target admission."
  :depends-on (:clamsara/quality/support)
  :serial t
  :components ((:file "test/quality/barrier-admission")
               (:file "test/quality/barrier-admission-edges"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.barrier-admission
                                           :run-opaque-admission-tests)
                          (uiop:symbol-call :clamsara.quality.barrier-admission-edges
                                           :run-opaque-admission-edge-tests))
               (error "Barrier admission contracts failed"))))

(asdf:defsystem :clamsara/workload
  :version "0.1.0"
  :description "Maclina workloads on managed storage; full runs under validation."
  :depends-on (:clamsara :extrinsicl :extrinsicl/maclina
               :clostrum-basic :trucler-native)
  :serial t
  :components ((:module "src/workload" :serial t
                :components ((:file "protocol") (:file "dependencies") (:file "roots")
                             (:file "source") (:file "maclina")
                             (:file "control") (:file "numbers") (:file "setup")
                             (:file "gabriel") (:file "gcbench")))))

(asdf:defsystem :clamsara/host/atomics/test
  :version "0.1.0"
  :depends-on (:clamsara/protocol)
  :serial t
  :components ((:file "src/host/atomics") (:file "test/host/atomics"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.host.atomics.test
                                      :run-v14-atomics-host-contracts)
               (error "Atomic-place contracts failed"))))

(asdf:defsystem :clamsara/host/concurrent-atomics
  :version "0.1.0"
  :depends-on (:clamsara/protocol)
  :components ((:file "src/host/concurrent-atomics")))

(asdf:defsystem :clamsara/claimore/publication
  :version "0.1.0"
  :depends-on (:clamsara/runtime)
  :components ((:file "src/claimore/publication")))

(asdf:defsystem :clamsara/claimore/publication/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/publication :clamsara/host/concurrent-atomics
               :clamsara/claimore/incoming/test)
  :components ((:file "test/claimore/publication"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.publication.test :run-publication-tests)
               (error "Claimore owner publication failed"))))

(asdf:defsystem :clamsara/claimore/publication-cycle
  :version "0.1.0"
  :depends-on (:clamsara/claimore/publication :clamsara/claimore/ovc)
  :components ((:file "src/claimore/publication-cycle")))

(asdf:defsystem :clamsara/claimore/publication-cycle/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/publication-cycle :clamsara/host/concurrent-atomics
               :clamsara/claimore/mgc/test)
  :components ((:file "test/claimore/publication-cycle"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.publication-cycle.test
                                      :run-publication-cycle-tests)
               (error "Claimore collection publication binding failed"))))

(asdf:defsystem :clamsara/claimore/publication-views
  :version "0.1.0"
  :depends-on (:clamsara/claimore/publication-cycle :clamsara/claimore/retained-view)
  :components ((:file "src/claimore/publication-views")))

(asdf:defsystem :clamsara/claimore/publication-views/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/publication-views :clamsara/host/concurrent-atomics
               :clamsara/claimore/retained-view/test)
  :components ((:file "test/claimore/publication-views"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.publication-views.test
                                      :run-publication-view-tests)
               (error "Claimore publication and retained view composition failed"))))

(asdf:defsystem :clamsara/claimore/selected-owner
  :description "Optional exact owner actor/root binding to a supplied Threst scheduler"
  :depends-on ("threst" :clamsara/claimore/required-publication
               :clamsara/claimore/publication-cycle :clamsara/host/concurrent-atomics)
  :components ((:file "src/claimore/selected-owner")))

(asdf:defsystem :clamsara/claimore/selected-owner/test
  :depends-on (:clamsara/claimore/selected-owner "threst/tests" :clamsara/claimore/retained-view/test)
  :components ((:file "test/claimore/selected-owner"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.selected-owner.test :run-selected-owner-tests)
               (error "Selected owner/actual actor histories failed"))))

(asdf:defsystem :clamsara/claimore/selected-owner/lifecycle-test
  :depends-on (:clamsara/claimore/selected-owner/test)
  :components ((:file "test/claimore/selected-owner-lifecycle"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.selected-lifecycle.test
                                      :run-selected-lifecycle-tests)
               (error "Selected owner lifecycle histories failed"))))

(asdf:defsystem :clamsara/claimore/no-scan-mgc/selected-owner
  :description "Static maintained-root composition with an actual selected Threst actor."
  :depends-on (:clamsara/claimore/selected-owner :clamsara/claimore/no-scan-mgc/publication)
  :components ((:file "src/claimore/no-scan-selected-owner")))

(asdf:defsystem :clamsara/claimore/no-scan-mgc/selected-owner/test
  :depends-on (:clamsara/claimore/no-scan-mgc/selected-owner
               :clamsara/claimore/selected-owner/test :clamsara/claimore/no-scan-mgc/test)
  :components ((:file "test/claimore/no-scan-selected-owner"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.claimore.no-scan-selected-owner.test
                                      :run-no-scan-selected-owner-tests)
               (error "Maintained selected owner histories failed"))))

(asdf:defsystem :clamsara/runtime/collection-refusals/test
  :version "0.1.0"
  :depends-on (:clamsara/claimore/publication-cycle/test)
  :components ((:file "test/runtime/collection-refusals"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.collection-refusals.test
                                      :run-collection-refusal-tests)
               (error "Owned public collection refusals failed"))))

(asdf:defsystem :clamsara/runtime/participants/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/runtime/participants"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.participants.test
                                       :run-movement-participant-tests)
               (error "Movement participant tests failed"))))

(asdf:defsystem :clamsara/runtime/unknown-exits/test
  :version "0.1.0"
  :description "Actual precise cycle callback effects retain covering ownership."
  :depends-on (:clamsara/quality/support :clamsara/word-model)
  :components ((:file "test/runtime/unknown-exits"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.unknown-exits.test
                                      :run-unknown-exit-tests)
               (error "Unknown cycle exit histories failed"))))

(asdf:defsystem :clamsara/runtime/owner-visitors/test
  :version "0.1.0"
  :depends-on (:clamsara/runtime/checkpoint/test :clamsara/runtime/participants/test)
  :components ((:file "test/runtime/owner-visitors"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.owner-visitors.test :run-owner-visitor-tests)
               (error "Owner visitor histories failed"))))

(asdf:defsystem :clamsara/runtime/root-identity/test
  :version "0.1.0"
  :description "Protected root identity under reordering, borrow reuse and slot reuse."
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/runtime/root-identity"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.root-identity.test
                                      :run-root-identity-tests)
               (error "Root identity histories failed"))))

(asdf:defsystem :clamsara/runtime/staging-buffer/test
  :version "0.1.0"
  :description "Actual bounded shared scratch through copy, correction and installation."
  :depends-on (:clamsara/runtime/staging-destinations/test)
  :components ((:file "test/runtime/staging-buffer"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.staging-buffer.test
                                      :run-staging-buffer-tests)
               (error "Shared staging buffer histories failed"))))

(asdf:defsystem :clamsara/runtime/reference-identity/test
  :version "0.1.0"
  :description "Reference-identity portability over a non-interning model."
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/runtime/reference-identity"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call
                      :clamsara.runtime.reference-identity.test
                      :run-reference-identity-tests)
               (error "Reference-identity tests failed"))))

(asdf:defsystem :clamsara/metadata/protocol/test
  :version "0.1.0"
  :depends-on (:clamsara/metadata/protocol)
  :components ((:file "test/metadata/protocol"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.protocol.test
                                      :run-metadata-protocol-tests)
               (error "Metadata protocol tests failed"))))

(asdf:defsystem :clamsara/metadata/protocol/construction/test
  :version "0.1.0"
  :depends-on (:clamsara :clamsara/metadata/protocol/test)
  :components ((:file "test/metadata/protocol-construction"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.protocol.construction.test
                                      :run-metadata-protocol-construction-tests)
               (error "Metadata protocol construction tests failed"))))

(asdf:defsystem :clamsara/metadata/storage/test
  :version "0.1.0"
  :depends-on (:clamsara/host/fields/test :clamsara/metadata/protocol/test)
  :components ((:file "test/metadata/storage"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.storage.test
                                      :run-metadata-storage-tests)
               (error "Metadata storage tests failed"))))

(asdf:defsystem :clamsara/metadata/bulk-starts/test
  :depends-on (:clamsara/metadata)
  :components ((:file "test/metadata/bulk-starts"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.bulk-starts.test :run-bulk-start-tests)
               (error "Bulk object-start range tests failed"))))

(asdf:defsystem :clamsara/metadata/offered-enumeration/test
  :version "0.1.0"
  :depends-on (:clamsara/host/fields/test :clamsara/metadata/protocol/test)
  :components ((:file "test/metadata/offered-enumeration"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.offered-enumeration.test
                                      :run-offered-enumeration-tests)
               (error "Offered enumeration owner tests failed"))))

(asdf:defsystem :clamsara/metadata/ordinal/test
  :version "0.1.0"
  :description "Ordinal key coverage, ordinary construction, transfer and lifetime."
  :depends-on (:clamsara/runtime/lifecycle/test)
  :components ((:file "test/metadata/ordinal"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.ordinal.test
                                      :run-ordinal-metadata-tests)
               (error "Ordinal metadata tests failed"))))

(asdf:defsystem :clamsara/runtime/lifecycle/test
  :version "0.1.0"
  :depends-on (:clamsara)
  :serial t
  :components ((:file "test/metadata/metadata") (:file "test/runtime/semispace")
               (:file "test/runtime/marksweep")
               (:file "test/runtime/nogc")
               (:file "test/runtime/immix")
               (:file "test/runtime/retained-failure")
               (:file "test/metadata/semispace"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara :run-metadata-tests)
                          (uiop:symbol-call :clamsara.runtime.test :run-v14-runtime-tests)
                          (uiop:symbol-call :clamsara.runtime.marksweep.test
                                            :run-marksweep-runtime-tests)
                          (uiop:symbol-call :clamsara.runtime.nogc.test
                                            :run-nogc-runtime-tests)
                          (uiop:symbol-call :clamsara.runtime.immix.test
                                            :run-immix-runtime-tests)
                          (uiop:symbol-call :clamsara.metadata.semispace.test
                                            :run-metadata-semispace-runtime-tests)
                          (uiop:symbol-call :clamsara.runtime.retained-failure.test
                                            :run-retained-failure-test))
               (error "Collector lifecycle tests failed"))))

(asdf:defsystem :clamsara/runtime/completed-backing/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support :clamsara/word-model :clamsara/claimore/retained-view/test)
  :components ((:file "test/runtime/completed-backing"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.runtime.completed-backing.test :run-completed-backing-tests)
               (error "Completed backing retirement failed"))))

(asdf:defsystem :clamsara/tools
  :version "0.1.0"
  :description "Native development diagnostics, not collector entry code."
  :depends-on (:asdf)
  :components ((:file "tools/debug")))

(asdf:defsystem :clamsara/tools/test
  :version "0.1.0"
  :depends-on (:clamsara/tools :clamsara/protocol)
  :components ((:file "test/tools/debug"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.debug.test :run-debug-tests)))

(asdf:defsystem :clamsara/quality/support
  :version "0.1.0"
  :depends-on (:clamsara)
  :components ((:file "test/quality/support")))

(asdf:defsystem :clamsara/host/coordinator-retirement/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/host/coordinator-retirement"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.host.coordinator-retirement.test
                                      :run-coordinator-retirement-tests)
               (error "Coordinator retirement histories failed"))))

(asdf:defsystem :clamsara/host/fields/test
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/host/fields"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.host.fields.test :run-host-field-tests)
               (error "Hosted field tests failed"))))

(asdf:defsystem :clamsara/quality/stateful/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/quality/stateful"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.stateful
                                      :run-stateful-quality-tests)
               (error "Stateful quality tests failed"))))

(asdf:defsystem :clamsara/quality/driver-quiescence/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/quality/driver-quiescence"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.driver-quiescence
                                      :run-driver-quiescence-tests)
               (error "Driver quiescence tests failed"))))

(asdf:defsystem :clamsara/quality
  :version "0.1.0"
  :description "Native structural checks, not collector allocation evidence."
  :depends-on (:clamsara :clamsara/tools)
  :components ((:file "tools/check-structure")))

(asdf:defsystem :clamsara/quality/test
  :version "0.1.0"
  :depends-on (:clamsara/quality)
  :components ((:file "test/quality/structure"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.structure.test :run-structure-tests)))

(asdf:defsystem :clamsara/host/default-storage/test
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/host/default-storage"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.host.default-storage.test :run-default-storage-tests)))

(asdf:defsystem :clamsara/host/runtime-planes/test
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/host/runtime-planes"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.host.runtime-planes.test :run-runtime-plane-tests)))

(asdf:defsystem :clamsara/quality/model-resources/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/quality/model-resources"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.model-resources
                                      :run-model-resource-quality)
               (error "Model/resource quality tests failed"))))

(asdf:defsystem :clamsara/workload/test
  :version "0.1.0"
  :description "Bounded adapter regressions, not the full benchmark gate."
  :depends-on (:clamsara/workload)
  :components ((:file "test/workload/adapter") (:file "test/workload/values")
               (:file "test/workload/teardown") (:file "test/workload/construction")
               (:file "test/workload/staging")
               (:file "test/workload/installations")
               (:file "test/workload/code-roots")
               (:file "test/workload/selectors") (:file "test/workload/numbers")
               (:file "test/workload/rest")
               (:file "test/workload/arguments")
               (:file "test/workload/mapc") (:file "test/workload/mapc-capacity")
               (:file "test/workload/provider-retirement")
               (:file "test/workload/runtime-retirement"
                :depends-on ("test/workload/provider-retirement")))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.workload.adapter.test
                                           :run-workload-adapter-tests)
                          (uiop:symbol-call :clamsara.workload.values.test
                                           :run-workload-value-lifetime-tests)
                          (uiop:symbol-call :clamsara.workload.teardown.test
                                           :run-workload-teardown-tests)
                          (uiop:symbol-call :clamsara.workload.construction.test
                                           :run-workload-construction-tests)
                          (uiop:symbol-call :clamsara.workload.staging.test
                                           :run-workload-staging-tests)
                          (uiop:symbol-call :clamsara.workload.installations.test
                                           :run-workload-installation-tests)
                          (uiop:symbol-call :clamsara.workload.code-roots.test
                                           :run-workload-code-root-tests)
                          (uiop:symbol-call :clamsara.workload.selectors.test
                                           :run-workload-selector-tests)
                          (uiop:symbol-call :clamsara.workload.numbers.test
                                           :run-workload-number-tests)
                          (uiop:symbol-call :clamsara.workload.rest.test
                                           :run-workload-rest-tests)
                          (uiop:symbol-call :clamsara.workload.arguments.test
                                           :run-workload-argument-tests)
                          (uiop:symbol-call :clamsara.workload.mapc.test
                                           :run-workload-mapc-tests)
                          (uiop:symbol-call :clamsara.workload.mapc-capacity.test
                                           :run-workload-mapc-capacity-tests)
                          (uiop:symbol-call :clamsara.workload.provider-retirement.test
                                           :run-provider-retirement-tests)
                          (uiop:symbol-call :clamsara.workload.runtime-retirement.test
                                           :run-runtime-retirement-tests))
               (error "Workload adapter tests failed"))))

(asdf:defsystem :clamsara/workload/staging/test
  :depends-on (:clamsara/workload)
  :components ((:file "test/workload/staging"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.workload.staging.test
                                      :run-workload-staging-tests)
               (error "Workload staging ownership tests failed"))))

(asdf:defsystem :clamsara/workload/construction/test
  :depends-on (:clamsara/workload)
  :components ((:file "test/workload/construction"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.workload.construction.test
                                      :run-workload-construction-tests)
               (error "Workload construction ownership tests failed"))))

(asdf:defsystem :clamsara/workload/installations/test
  :depends-on (:clamsara/workload)
  :components ((:file "test/workload/installations"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.workload.installations.test
                                      :run-workload-installation-tests)
               (error "Workload installation ownership tests failed"))))

(asdf:defsystem :clamsara/generational
  :version "0.1.0"
  :description "Optional sequential generational profile under independent review."
  :depends-on (:clamsara)
  :components ((:file "src/runtime/generational")))

(asdf:defsystem :clamsara/generational/test
  :version "0.1.0"
  :depends-on (:clamsara/generational)
  :components ((:file "test/runtime/generational"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.runtime.generational.test
                                           :run-generational-runtime-tests)
                          (uiop:symbol-call :clamsara.runtime.generational.test
                                           :run-generational-capacity-test))
               (error "Optional generational tests failed"))))

(asdf:defsystem :clamsara/quality/generational/test
  :version "0.1.0"
  :description "Independent hosted generational oracles; explicitly selected."
  :depends-on (:clamsara/generational :clamsara/quality/support
               :clamsara/quality/reference-variants/test)
  :serial t
  :components ((:file "test/quality/generational")
               (:file "test/quality/generational-history")
               (:file "test/quality/generational-copying")
               (:file "test/quality/reference-variants-generational")
               (:file "test/quality/copy-action"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.generational
                                           :run-generational-quality-tests)
                          (uiop:symbol-call :clamsara.quality.generational
                                           :run-generational-quality-tests-with-cards)
                          (uiop:symbol-call :clamsara.quality.generational
                                           :run-generational-history-tests)
                          (uiop:symbol-call :clamsara.quality.generational
                                           :run-generational-immix-mature-tests)
                          (uiop:symbol-call :clamsara.quality.generational
                                           :run-generational-copying-mature-tests)
                          (uiop:symbol-call :clamsara.quality.generational
                                           :run-generational-promotion-allocation-test)
                          (uiop:symbol-call :clamsara.quality.reference-variants
                                           :run-row-generational-acceptance)
                          (uiop:symbol-call :clamsara.quality.copy-action
                                           :run-copy-action-tests))
               (error "Generational quality tests failed"))))

(asdf:defsystem :clamsara/quality/reference-variants/test
  :version "0.1.0"
  :description "Immutable nonbase code rows over the complete descriptor domain."
  :depends-on (:clamsara/quality/support)
  :serial t
  :components ((:file "test/quality/reference-variant-fixture")
               (:file "test/quality/reference-variants")
               (:file "test/quality/reference-variant-directory")
               (:file "test/quality/reference-variant-edges"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.reference-variants
                                           :run-row-acceptance)
                          (uiop:symbol-call :clamsara.quality.reference-variants
                                           :run-row-directory-tests)
                          (uiop:symbol-call :clamsara.quality.reference-variants
                                           :run-additional-row-checks))
               (error "Reference variant acceptance failed"))))

(asdf:defsystem :clamsara/quality/representation-capacity/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/quality/representation-capacity"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.representation-capacity
                                      :run-representation-capacity-tests)
               (error "Representation capacity tests failed"))))

(asdf:defsystem :clamsara/quality/kind-snapshots/test
  :version "0.1.0"
  :description "Bound allocation geometry; not full description snapshot admission."
  :depends-on (:clamsara/quality/support)
  :serial t
  :components ((:file "test/quality/kind-snapshots")
               (:file "test/quality/kind-history")
               (:file "test/quality/construction-exit-history"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.kind-snapshots
                                           :run-kind-geometry-snapshot-tests)
                          (uiop:symbol-call :clamsara.quality.kind-history
                                           :run-kind-history-tests)
                          (uiop:symbol-call :clamsara.quality.construction-exit-history
                                           :run-construction-exit-history-tests))
               (error "Kind geometry snapshot tests failed"))))

(asdf:defsystem :clamsara/quality/allocation/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/quality/allocation"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.allocation
                                      :run-allocation-admission-tests)
               (error "Allocation admission tests failed"))))

(asdf:defsystem :clamsara/quality/allocation-ownership/test
  :version "0.1.0"
  :depends-on (:clamsara/quality/allocation/test)
  :components ((:file "test/quality/allocation-ownership"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.quality.allocation-ownership
                                      :run-allocation-ownership-tests)
               (error "Allocation ownership tests failed"))))

(asdf:defsystem :clamsara/quality/finalizers/test
  :version "0.1.0"
  :description "Hosted finalizer registration histories; not full callback admission."
  :depends-on (:clamsara/quality/support)
  :serial t
  :components ((:file "test/quality/finalizers")
               (:file "test/quality/finalizer-index")
               (:file "test/quality/root-unregister"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.finalizers
                                           :run-finalizer-registration-tests)
                          (uiop:symbol-call :clamsara.quality.finalizer-index
                                           :run-finalizer-index-tests)
                          (uiop:symbol-call :clamsara.quality.root-unregister.test
                                           :run-finalizer-unregister-tests))
               (error "Finalizer registration tests failed"))))

(asdf:defsystem :clamsara/quality/finalizer-drain/test
  :version "0.1.0"
  :description "Hosted finalizer callback/queue histories; not managed callback admission."
  :depends-on (:clamsara/quality/finalizers/test)
  :serial t
  :components ((:file "test/quality/finalizer-drain")
               (:file "test/quality/finalizer-history"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (and (uiop:symbol-call :clamsara.quality.finalizers :run-finalizer-drain-tests)
                          (uiop:symbol-call :clamsara.quality.finalizer-history
                                            :run-finalizer-history-tests))
               (error "Finalizer drain tests failed"))))

(asdf:defsystem :clamsara/construction/acquisition/test
  :depends-on (:clamsara/construction)
  :components ((:file "test/construction/acquisition"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.construction.acquisition.test :run-acquisition-tests)))

(asdf:defsystem :clamsara/construction/host-acquisition/test
  :depends-on (:clamsara/quality/support)
  :components ((:file "test/construction/host-acquisition"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.construction.host-acquisition.test :run-host-acquisition-tests)))

(asdf:defsystem :clamsara/construction/final-constraints/test
  :depends-on (:clamsara/construction/host-acquisition/test)
  :components ((:file "test/construction/final-constraints"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.construction.final-constraints.test
                              :run-final-constraint-tests)))

(asdf:defsystem :clamsara/construction/typed-storage/test
  :depends-on (:clamsara/construction/host-acquisition/test :clamsara/claimore/relations/test)
  :components ((:file "test/construction/typed-storage"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.construction.typed-storage.test :run-typed-storage-tests)))

(asdf:defsystem :clamsara/construction/model-binding/test
  :depends-on (:clamsara/quality/support :clamsara/word-model)
  :serial t
  :components ((:file "test/construction/model-binding")
               (:file "test/construction/model-binding-tuples")
               (:file "test/construction/model-binding-cap-expiry")
               (:file "test/construction/model-binding-cap-fence"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :clamsara.construction.model-binding.test :run-model-binding-tests)
             (uiop:symbol-call :clamsara.construction.model-binding-tuples.test :run-model-binding-tuple-tests)
             (uiop:symbol-call :clamsara.construction.model-binding-cap-expiry.test :run-model-binding-cap-expiry-tests)
             (uiop:symbol-call :clamsara.construction.model-binding-cap-fence.test :run-model-binding-cap-fence-tests)))

(asdf:defsystem :clamsara/metadata/mature-state
  :version "0.1.0"
  :description "Packed mature start/color and bounded grey owner; no collector binding"
  :depends-on (:clamsara/metadata :clamsara/claimore/publication)
  :components ((:file "src/metadata/mature-state")))

(asdf:defsystem :clamsara/metadata/mature-state/test
  :depends-on (:clamsara/metadata/mature-state :clamsara/host/concurrent-atomics :clamsara/runtime :clamsara/host)
  :components ((:file "test/metadata/mature-state"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :clamsara.metadata.mature.test :run-mature-state-tests)
               (error "Packed mature owner histories failed"))))
