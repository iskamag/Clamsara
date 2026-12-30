(asdf:defsystem #:clamsara/memory-protocol
  :description "Pure zero-dependency 64-bit raw-memory, atomic, and VM/ring-0 capability protocol"
  :version "21.0.0"
  :license "MIT"
  :serial t
  :components ((:file "memory/package")
               (:file "memory/host-atomics")
               (:file "memory/protocol")
               (:file "memory/admission")))

(asdf:defsystem #:clamsara/memory-sim
  :description "Hosted 64-bit flat memory and sparse 57-bit VM/ring-0 capability simulator"
  :depends-on (#:clamsara/memory-protocol)
  :serial t
  :components ((:file "memory/flat-memory")
               (:file "memory/simulator"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/memory-sim/tests))))

(asdf:defsystem #:clamsara/memory-sim/tests
  :depends-on (#:clamsara/memory-sim #:clamsara/test-harness)
  :serial t
  :components ((:file "test/memory-sim"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.memory-sim-tests '#:run)))

(asdf:defsystem #:clamsara/strata-protocol
  :description "Pure zero-dependency SICL-shaped 1D/2D Stratum and Granule-Indexer algebra"
  :version "20.0.0"
  :license "MIT"
  :serial t
  :components ((:file "strata/protocol-package")
               (:file "strata/protocol")))

(asdf:defsystem #:clamsara/strata
  :description "Mezzano-safe Stratum backings, indexers, coarsened summary towers, and 2-tier RSets"
  :version "20.0.0"
  :license "MIT"
  :depends-on (#:clamsara/strata-protocol #:clamsara/memory-protocol)
  :serial t
  :components ((:file "strata/package")
               (:file "strata/indexers")
               (:file "strata/backings")
               (:file "strata/summaries"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/lowering
  :description "Effect-annotated IR, Stratum evaporation, GVN barrier fusion, and Level-1/Level-0 differential validator"
  :version "20.0.0"
  :license "MIT"
  :depends-on (#:clamsara/strata-protocol #:clamsara/memory-protocol)
  :serial t
  :components ((:file "lowering/package")
               (:file "lowering/ir")
               (:file "lowering/passes")
               (:file "lowering/emit"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/lowering/tests))))

(asdf:defsystem #:clamsara/lowering/tests
  :depends-on (#:clamsara/lowering #:clamsara/strata #:clamsara/memory-sim
               #:clamsara/raw-word-model #:clamsara/raw-metadata
               #:clamsara/iso #:clamsara/claimore #:clamsara/c4 #:clamsara/lxr
               #:clamsara/test-harness)
  :serial t
  :components ((:file "test/lowering"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.lowering-tests '#:run)))

(asdf:defsystem #:clamsara
  :description "Composable garbage collector engines for Common Lisp (v21)"
  :version "21.0.0"
  :license "MIT"
  :depends-on (#:closer-mop #:clamsara/memory-protocol #:clamsara/strata-protocol
               #:clamsara/strata)
  :serial t
  :components ((:file "engine/package")
               (:file "engine/admission")
               (:file "engine/requests")
               (:file "engine/protocol")
               (:file "engine/barrier-protocol")
               (:file "engine/allocators")
               (:file "engine/pending")
               (:file "engine/tracing-work")
               (:file "engine/marks")
               (:file "engine/spaces")
               (:file "engine/immix")
               (:file "engine/geometry")
               (:file "engine/forwarding")
               (:file "engine/classic"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/raw-metadata
  :description "MOP logical-role x physical-storage metadata and barriers over 64-bit memory-space"
  :depends-on (#:clamsara #:clamsara/memory-protocol)
  :serial t
  :components ((:file "engine/raw-metadata")))

(asdf:defsystem #:clamsara/concurrency
  :description "TLAB fast paths, tiered barriers, scoped protection, epochs, raw u64 work packets, concurrent mark coordinator, and conditionals"
  :depends-on (#:clamsara #:clamsara/memory-protocol #:clamsara/raw-metadata)
  :serial t
  :components ((:file "engine/concurrency/conditions")
               (:file "engine/concurrency/protection")
               (:file "engine/concurrency/satb")
               (:file "engine/concurrency/work-packets")
               (:file "engine/concurrency/mark-coordinator")
               (:file "engine/concurrency/conditionals")
               (:file "engine/concurrency/tlab")))

(asdf:defsystem #:clamsara/regions
  :description "O(1) shift-indexed dynamic equal-size region space with two-tier RSets and dual mark bitmaps"
  :depends-on (#:clamsara #:clamsara/strata-protocol #:clamsara/strata #:clamsara/concurrency)
  :serial t
  :components ((:file "engine/regions-package")
               (:file "engine/regions")))

(asdf:defsystem #:clamsara/publication
  :description "Collector-agnostic Strong-DLG and DLG-r lazy guarded publication barriers"
  :depends-on (#:clamsara #:clamsara/strata #:clamsara/concurrency)
  :serial t
  :components ((:file "engine/publication-package")
               (:file "engine/publication")))

(asdf:defsystem #:clamsara/g1
  :description "Garbage-First (G1) composable barrier & evacuation policy over REGION-SPACE"
  :depends-on (#:clamsara #:clamsara/regions #:clamsara/concurrency)
  :serial t
  :components ((:file "engine/g1-package")
               (:file "engine/g1")))

(asdf:defsystem #:clamsara/iso
  :description "Iso actor-isolated heaps (Strong-DLG & DLG-r) composed over G1 + PUBLICATION"
  :depends-on (#:clamsara #:clamsara/regions #:clamsara/concurrency #:clamsara/publication #:clamsara/g1)
  :serial t
  :components ((:file "engine/iso-package")
               (:file "engine/iso"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/claimore
  :description "Real Claimore v21: strictly source-local barrier, 3-level Strata, dynamic cross-SB worklist, Map/Move compaction, + DLG-r"
  :depends-on (#:clamsara #:clamsara/strata #:clamsara/concurrency #:clamsara/publication)
  :serial t
  :components ((:file "engine/claimore-package")
               (:file "engine/claimore/space")
               (:file "engine/claimore/barrier")
               (:file "engine/claimore/nursery")
               (:file "engine/claimore/mature"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/c4
  :description "C4 continuously concurrent compacting collector with 3-state LVB, off-heap forwarding, and CLOS capability dispatch"
  :depends-on (#:clamsara #:clamsara/regions #:clamsara/concurrency)
  :serial t
  :components ((:file "engine/c4-package")
               (:file "engine/c4"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/lxr
  :description "LXR low-latency collector: 2-bit saturating coalescing deferred RC + Immix + SATB backup trace"
  :depends-on (#:clamsara #:clamsara/concurrency)
  :serial t
  :components ((:file "engine/lxr-package")
               (:file "engine/lxr"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/families
  :description "Cold AMOP family-class metaclass, axis admission, and 10 composable v21 collector declarations"
  :depends-on (#:closer-mop #:clamsara #:clamsara/concurrency #:clamsara/regions
               #:clamsara/publication #:clamsara/g1 #:clamsara/iso
               #:clamsara/claimore #:clamsara/c4 #:clamsara/lxr)
  :serial t
  :components ((:file "engine/families")))

(asdf:defsystem #:clamsara/mt-stress
  :description "Live multi-threaded SBCL OS-thread stress suite for hardware atomics, forwarding, work packets, and all concurrent collectors"
  :depends-on (#:clamsara/families #:clamsara/publication #:clamsara/iso #:clamsara/claimore #:clamsara/c4 #:clamsara/lxr #:clamsara/raw-word-model #:clamsara/memory-sim #:clamsara/raw-metadata #:clamsara/test-harness)
  :serial t
  :components ((:file "test/mt-stress"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.mt-stress-tests '#:run)))

(asdf:defsystem #:clamsara/raw-word-model
  :description "Pure 64-bit tagged-word object model over clamsara/memory-protocol"
  :depends-on (#:clamsara #:clamsara/memory-protocol #:clamsara/concurrency)
  :serial t
  :components ((:file "examples/raw-word-model"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/protocol-pbt))))

(asdf:defsystem #:clamsara/word-memory
  :description "Two hosted physical object formats for the Clamsara engine"
  :depends-on (#:clamsara)
  :serial t
  :components ((:file "examples/word-memory")))

(asdf:defsystem #:clamsara/lisp-client
  :description "Portable Lisp facilities over representation and environment client protocols"
  :depends-on (#:clostrum #:common-macro-definitions #:extrinsicl)
  :components ((:file "lisp/client")))

(asdf:defsystem #:clamsara/guest-memory
  :description "Guest records in a pointer-free unsigned-word arena"
  :depends-on (#:clamsara)
  :components ((:file "examples/guest-memory"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/guest-memory/tests))))

(asdf:defsystem #:clamsara/guest-memory/tests
  :depends-on (#:clamsara/guest-memory)
  :components ((:file "test/guest-memory"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call '#:clamsara.guest-memory-tests '#:run)))

(asdf:defsystem #:clamsara/maclina/base
  :description "Public execution/root bridge and portable Lisp client integration"
  :depends-on (#:clamsara/threst-hosted #:clamsara/concurrency #:maclina/compile #:maclina/vm-cross #:clostrum-basic #:clamsara/lisp-client)
  :serial t
  :components ((:file "adapters/maclina")))

(asdf:defsystem #:clamsara/maclina
  :description "Maclina execution with Clamsara-owned guest objects across all v21 composable collectors"
  :depends-on (#:clamsara/maclina/base #:clamsara/guest-memory #:clamsara/families #:clamsara/publication #:clamsara/regions #:clamsara/g1 #:clamsara/iso #:clamsara/claimore #:clamsara/c4 #:clamsara/lxr)
  :serial t
  :components ((:file "adapters/guest-objects")
               (:file "adapters/guest-numbers")
               (:file "adapters/guest-hash-table")
               (:file "adapters/maclina-primitives")
               (:file "adapters/maclina-runtime"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/maclina/tests))))

(asdf:defsystem #:clamsara/maclina/tests
  :depends-on (#:clamsara/maclina #:clamsara/raw-word-model #:clamsara/memory-sim #:clamsara/test-harness)
  :serial t
  :components ((:file "test/lisp-client") (:file "test/guest-runtime") (:file "test/maclina-iso-g1"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call '#:clamsara.guest-runtime-tests '#:run)
             (uiop:symbol-call '#:clamsara.maclina-iso-g1-tests '#:run)))

(asdf:defsystem #:clamsara/maclina/gabriel
  :description "Original Gabriel programs with managed guest payload"
  :depends-on (#:clamsara/maclina/tests)
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call '#:clamsara.guest-runtime-tests '#:run-gabriel)))

(asdf:defsystem #:clamsara/threst-hosted
  :description "Serialized Threst hosted-model protection and mutable roots"
  :depends-on (#:clamsara #:threst/hosted)
  :serial t
  :components ((:file "adapters/threst-hosted"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/threst-hosted/tests))))

(asdf:defsystem #:clamsara/test-harness
  :description "Shared test check/reject harness"
  :components ((:file "test/harness")))

(asdf:defsystem #:clamsara/threst-hosted/tests
  :depends-on (#:clamsara/threst-hosted #:clamsara/word-memory #:clamsara/test-harness)
  :serial t
  :components ((:file "test/threst-hosted")
               (:file "test/threst-hosted-suite-isolation"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.threst-hosted-tests '#:run)
             (uiop:symbol-call '#:clamsara.threst-hosted-suite-isolation '#:run)))

(asdf:defsystem #:clamsara/threst-hosted-allocation
  :description "Serialized hosted refill and explicit caller-root publication"
  :depends-on (#:clamsara/word-memory #:clamsara/threst-hosted)
  :serial t
  :components ((:file "adapters/threst-hosted-allocation"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/threst-hosted-allocation/tests))))

(asdf:defsystem #:clamsara/threst-hosted-allocation/tests
  :depends-on (#:clamsara/threst-hosted-allocation #:clamsara/test-harness)
  :serial t
  :components ((:file "test/threst-hosted-allocation"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.threst-hosted-allocation-tests '#:run)))

(asdf:defsystem #:clamsara/protocol-pbt
  :description "Clean-room protocol-only CLOS/MOP law suites, adversarial proxies, and shrinking state-machine PBT across all 10 families"
  :depends-on (#:clamsara/strata #:clamsara/families #:clamsara/raw-word-model
               #:clamsara/memory-sim #:clamsara/test-harness)
  :serial t
  :components ((:file "test/protocol-pbt"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.protocol-pbt-tests '#:run)))

(asdf:defsystem #:clamsara/storage-audit
  :description "Cold physical-size accounting; SBCL adapter, no runtime dependency"
  :depends-on (#:clamsara)
  :serial t
  :components ((:file "tools/storage-audit"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/storage-audit/tests))))

(asdf:defsystem #:clamsara/storage-audit/tests
  :depends-on (#:clamsara/storage-audit)
  :serial t
  :components ((:file "test/storage-audit"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.storage-audit '#:run-storage-tests)))
