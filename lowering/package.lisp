(defpackage #:clamsara.lowering
  (:use #:cl #:clamsara.strata-protocol)
  (:export
   ;; IR structures & builders
   #:ir-node #:ir-node-id #:ir-node-op #:ir-node-inputs #:ir-node-attrs
   #:ir-node-reads #:ir-node-writes #:ir-node-chi-p #:ir-node-dead-p
   #:ir-graph #:make-ir-graph #:ir-graph-name #:ir-graph-params
   #:ir-graph-nodes #:ir-graph-result-id #:ir-graph-live-nodes
   #:ir-add-node #:ir-find-node #:ir-set-result #:copy-ir-graph
   ;; High-level reflective IR constructors
   #:ir-param #:ir-const #:ir-op
   #:ir-indexer-index #:ir-same-granule-p
   #:ir-stratum-ref #:ir-stratum-set #:ir-stratum-atomic-or
   #:ir-old-load #:ir-raw-store #:ir-raw-cas #:ir-guard-effect #:ir-hook
   ;; Optimization passes (CLOS)
   #:lowering-pass #:run-lowering-pass
   #:stratum-evaporation-pass #:gvn-cse-pass #:dead-op-elision-pass
   #:default-lowering-passes #:run-lowering-pipeline
   ;; Lisp emission, collector barrier-spec lowering & differential validation
   #:lower-barrier-fast-spec
   #:emit-ir-lisp #:compile-ir-function
   #:verify-lowering-equivalence #:lowering-equivalence-error))
