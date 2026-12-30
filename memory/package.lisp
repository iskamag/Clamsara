;;;; Pure 64-bit raw-memory, atomic, and VM/ring-0 capability protocol.
;;;; Zero runtime dependencies so Clamsara, Threst, Wonderworld, SICL, and
;;;; Mezzano can share one exact substrate without circular dependencies.
(defpackage #:clamsara.memory-protocol
  (:use #:cl)
  (:export
   ;; Host atomic primitives (1-file portability layer for SBCL / CCL / Mezzano / Snowgrave)
   #:cas-u64-vector #:memory-fence-primitive #:spin-loop-hint
   #:spin-lock-u64 #:spin-unlock-u64 #:with-spin-lock
   #:atomic-inc-u64 #:atomic-dec-u64 #:atomic-add-u64
   #:define-atomic-counters
   #:power-of-two-p #:power-of-two-shift #:exact-stride-index #:exact-shift-index
   ;; 64-bit scalar & enum types
   #:u8 #:u32 #:u64 #:address #:memory-order #:page-protection
   ;; Common Lisp conditions & restarts (no C/Go error-code tuples)
   #:memory-error #:memory-error-space
   #:memory-access-error #:memory-access-address #:memory-access-kind
   #:unmapped-page-fault #:protection-fault #:protection-fault-mode
   #:unaligned-access-error #:unaligned-access-alignment
   #:memory-capability-error #:memory-capability-required
   #:memory-contract-error #:page-wired-error #:page-wired-address
   #:retry-access
   ;; Base memory & atomic protocol classes
   #:memory-space #:atomic-memory #:memory-atomic-p
   ;; Six orthogonal VM / ring-0 capability mixins
   #:paged-memory-capability
   #:page-protection-capability
   #:wired-memory-capability
   #:pte-access-bits-capability
   #:va-remap-capability
   #:tlb-shootdown-capability
   ;; Cold-time capability validation & CLOS strategy dispatch
   #:validate-component #:require-capability #:verify-capability-methods
   #:zero-memory-range #:memory-remap-or-copy
   #:memory-protect-range #:memory-shootdown-if-capable
   #:memory-page-dirty-p #:memory-clear-page-dirty
   ;; Raw 64-bit scalar & bulk access
   #:mem-u8 #:mem-u32 #:mem-u64
   #:mem-copy #:mem-move #:mem-zero #:address-mapped-p
   ;; Ordered 64-bit atomics
   #:mem-atomic-load-u64 #:mem-atomic-store-u64 #:mem-cas-u64
   #:mem-fetch-add-u64 #:mem-atomic-or-u8 #:mem-atomic-or-u64
   #:mem-atomic-and-u64 #:mem-fence
   ;; Paged virtual-memory capability
   #:page-size #:page-shift #:reserve-va-range #:release-va-range
   #:commit-pages #:decommit-pages #:zero-pages
   ;; Page protection & fault classification capability
   #:page-protection-of #:protect-pages #:classify-page-fault
   ;; Wired / non-pageable memory capability
   #:wire-pages #:unwire-pages #:page-wired-p
   ;; Hardware PTE accessed/dirty bit capability
   #:page-dirty-p #:clear-page-dirty #:clear-range-dirty
   #:page-accessed-p #:clear-page-accessed #:clear-range-accessed
   ;; VA aliasing & physical frame remapping capability
   #:page-frame-id #:map-frame-alias #:remap-pages #:unmap-alias
   ;; TLB shootdown capability
   #:shootdown-tlb #:tlb-epoch))
