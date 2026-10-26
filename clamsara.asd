(asdf:defsystem #:clamsara
  :description "Composable garbage collector engines for Common Lisp"
  :version "18.0.0"
  :license "MIT"
  :depends-on (#:closer-mop)
  :serial t
  :components ((:file "engine/package")
               (:file "engine/admission")
               (:file "engine/requests")
               (:file "engine/protocol")
               (:file "engine/allocators")
               (:file "engine/cheney")
               (:file "engine/index-set")
               (:file "engine/pending")
               (:file "engine/tracing-work")
               (:file "engine/pool-pending")
               (:file "engine/generation-pending")
               (:file "engine/mark-sweep")
               (:file "engine/remembered")
               (:file "engine/generations")
               (:file "engine/generation-major")
               (:file "engine/sticky")
               (:file "engine/immix")
               (:file "engine/genimmix"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/tests))))

(asdf:defsystem #:clamsara/word-memory
  :description "Two hosted physical object formats for the Clamsara engine"
  :depends-on (#:clamsara)
  :serial t
  :components ((:file "examples/word-memory")))

(asdf:defsystem #:clamsara/maclina
  :description "Hosted Maclina client using public execution/root protocols"
  :depends-on (#:clamsara/threst-hosted #:maclina/compile #:maclina/vm-cross #:clostrum-basic)
  :serial t
  :components ((:file "adapters/maclina-memory") (:file "adapters/maclina"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/maclina/tests))))

(asdf:defsystem #:clamsara/maclina/tests
  :depends-on (#:clamsara/maclina)
  :components ((:file "test/maclina"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call '#:clamsara.maclina-tests '#:run)))

(asdf:defsystem #:clamsara/threst-hosted
  :description "Serialized Threst hosted-model protection and mutable roots"
  :depends-on (#:clamsara #:threst/hosted)
  :serial t
  :components ((:file "adapters/threst-hosted"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/threst-hosted/tests))))

(asdf:defsystem #:clamsara/threst-hosted/tests
  :depends-on (#:clamsara/threst-hosted #:clamsara/word-memory)
  :serial t
  :components ((:file "test/threst-hosted"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.threst-hosted-tests '#:run)))

(asdf:defsystem #:clamsara/threst-hosted-allocation
  :description "Serialized hosted refill and explicit caller-root publication"
  :depends-on (#:clamsara/word-memory #:clamsara/threst-hosted)
  :serial t
  :components ((:file "adapters/threst-hosted-allocation"))
  :in-order-to ((asdf:test-op (asdf:test-op #:clamsara/threst-hosted-allocation/tests))))

(asdf:defsystem #:clamsara/threst-hosted-allocation/tests
  :depends-on (#:clamsara/threst-hosted-allocation)
  :serial t
  :components ((:file "test/threst-hosted-allocation"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.threst-hosted-allocation-tests '#:run)))

(asdf:defsystem #:clamsara/tests
  :depends-on (#:clamsara/word-memory)
  :serial t
  :components ((:file "test/engine") (:file "test/generations") (:file "test/generation-major")
               (:file "test/sticky") (:file "test/pending") (:file "test/generation-pending")
               (:file "test/requests") (:file "test/remembered") (:file "test/genimmix"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.engine-tests '#:run)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-generations)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-major)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-sticky)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-pending)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-generation-pending)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-requests)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-remembered)
             (uiop:symbol-call '#:clamsara.engine-tests '#:run-genimmix)))

(asdf:defsystem #:clamsara/storage-audit
  :description "Cold physical-size accounting; SBCL adapter, no runtime dependency"
  :depends-on (#:clamsara)
  :serial t
  :components ((:file "support/storage-audit")))

(asdf:defsystem #:clamsara/storage-audit/tests
  :depends-on (#:clamsara/storage-audit)
  :serial t
  :components ((:file "test/storage-audit"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:clamsara.storage-audit '#:run-storage-tests)))
