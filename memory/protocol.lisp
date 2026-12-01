(in-package #:clamsara.memory-protocol)

;;; 64-bit-only machine types (48-bit and 57-bit canonical VA safe).
(deftype u8 () '(unsigned-byte 8))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype address () '(unsigned-byte 64))
(deftype memory-order () '(member :relaxed :acquire :release :acq-rel :seq-cst))
(deftype page-protection () '(member :none :ro :rw))

;;; Structured Common Lisp condition hierarchy.
;;; In Snowgrave-closed Mezzano supervisor units, cold proofs eliminate
;;; impossible contract checks and unrecoverable faults lower to a target trap.
(define-condition memory-error (error)
  ((space :initarg :space :reader memory-error-space)))

(define-condition memory-access-error (memory-error)
  ((address :initarg :address :reader memory-access-address)
   (kind :initarg :kind :reader memory-access-kind))
  (:report (lambda (c stream)
             (format stream "Memory ~(~A~) error at #x~X in ~S"
                     (memory-access-kind c) (memory-access-address c) (memory-error-space c)))))

(define-condition unmapped-page-fault (memory-access-error) ()
  (:report (lambda (c stream)
             (format stream "Unmapped page fault (~(~A~)) at #x~X in ~S"
                     (memory-access-kind c) (memory-access-address c) (memory-error-space c)))))

(define-condition protection-fault (memory-access-error)
  ((mode :initarg :mode :reader protection-fault-mode))
  (:report (lambda (c stream)
             (format stream "Page protection fault (~(~A~) on ~S page) at #x~X in ~S"
                     (memory-access-kind c) (protection-fault-mode c)
                     (memory-access-address c) (memory-error-space c)))))

(define-condition unaligned-access-error (memory-access-error)
  ((alignment :initarg :alignment :reader unaligned-access-alignment))
  (:report (lambda (c stream)
             (format stream "Unaligned ~(~A~) access (requires ~D-byte alignment) at #x~X in ~S"
                     (memory-access-kind c) (unaligned-access-alignment c)
                     (memory-access-address c) (memory-error-space c)))))

(define-condition memory-capability-error (memory-error)
  ((capability :initarg :capability :reader memory-capability-required))
  (:report (lambda (c stream)
             (format stream "Memory space ~S does not provide required capability ~S"
                     (memory-error-space c) (memory-capability-required c)))))

(define-condition memory-contract-error (memory-error)
  ((message :initarg :message :initform "Memory contract violation"))
  (:report (lambda (c stream)
             (format stream "~A (space ~S)" (slot-value c 'message) (memory-error-space c)))))

(define-condition page-wired-error (memory-error)
  ((address :initarg :address :reader page-wired-address))
  (:report (lambda (c stream)
             (format stream "Page at #x~X is wired and cannot be decommitted or released in ~S"
                     (page-wired-address c) (memory-error-space c)))))

;;; Base protocol classes.
(defclass memory-space () ())
(defclass atomic-memory (memory-space) ())

;;; Orthogonal VM / ring-0 capability mixins.
;;; Hosts, Wonderworld adapters, or simulators mix in the exact capabilities
;;; they provide; consumers prove required capabilities at cold admission.
(defclass paged-memory-capability () ())
(defclass page-protection-capability () ())
(defclass wired-memory-capability () ())
(defclass pte-access-bits-capability () ())
(defclass va-remap-capability () ())
(defclass tlb-shootdown-capability () ())

(defun require-capability (space capability-class)
  "Cold admission proof that SPACE provides CAPABILITY-CLASS."
  (unless (typep space capability-class)
    (error 'memory-capability-error :space space :capability capability-class))
  space)

;;; Raw 64-bit byte-addressed memory access.
(defgeneric mem-u8 (space address)
  (:documentation "Read one unsigned 8-bit byte at 64-bit virtual ADDRESS."))
(defgeneric (setf mem-u8) (value space address)
  (:documentation "Write one unsigned 8-bit byte at 64-bit virtual ADDRESS."))
(defgeneric mem-u32 (space address)
  (:documentation "Read one little-endian unsigned 32-bit word at 4-byte-aligned ADDRESS."))
(defgeneric (setf mem-u32) (value space address)
  (:documentation "Write one little-endian unsigned 32-bit word at 4-byte-aligned ADDRESS."))
(defgeneric mem-u64 (space address)
  (:documentation "Read one little-endian unsigned 64-bit word at 8-byte-aligned ADDRESS."))
(defgeneric (setf mem-u64) (value space address)
  (:documentation "Write one little-endian unsigned 64-bit word at 8-byte-aligned ADDRESS."))

(defgeneric mem-copy (space destination source bytes)
  (:documentation "Copy BYTES from non-overlapping SOURCE to DESTINATION."))
(defgeneric mem-move (space destination source bytes)
  (:documentation "Copy BYTES from SOURCE to DESTINATION, safe when intervals overlap."))
(defgeneric mem-zero (space address bytes)
  (:documentation "Zero BYTES starting at ADDRESS."))
(defgeneric address-mapped-p (space address)
  (:documentation "Return true iff ADDRESS lies within currently mapped storage of SPACE."))

;;; Ordered 64-bit atomic operations on ATOMIC-MEMORY.
(defgeneric mem-atomic-load-u64 (space address order)
  (:documentation "Atomic 64-bit load at 8-byte-aligned ADDRESS with MEMORY-ORDER."))
(defgeneric mem-atomic-store-u64 (space address value order)
  (:documentation "Atomic 64-bit store of VALUE at 8-byte-aligned ADDRESS with MEMORY-ORDER."))
(defgeneric mem-cas-u64 (space address expected new order)
  (:documentation "Atomic 64-bit compare-and-swap; returns (VALUES old-value won-p)."))
(defgeneric mem-fetch-add-u64 (space address delta order)
  (:documentation "Atomic 64-bit wrapping fetch-add; returns previous 64-bit value."))
(defgeneric mem-atomic-or-u8 (space address mask order)
  (:documentation "Atomic 8-bit bitwise OR; returns previous 8-bit value."))
(defgeneric mem-atomic-or-u64 (space address mask order)
  (:documentation "Atomic 64-bit bitwise OR; returns previous 64-bit value."))
(defgeneric mem-atomic-and-u64 (space address mask order)
  (:documentation "Atomic 64-bit bitwise AND; returns previous 64-bit value."))
(defgeneric mem-fence (space order)
  (:documentation "Memory ordering fence of MEMORY-ORDER."))

;;; Capability 1: Paged virtual memory (commit / decommit / zero-pages).
(defgeneric page-size (space)
  (:documentation "Power-of-two virtual page size in bytes (typically 4096)."))
(defgeneric page-shift (space)
  (:documentation "Bit shift of PAGE-SIZE (e.g. 12 for 4096-byte pages)."))
(defgeneric reserve-va-range (space base bytes)
  (:documentation "Reserve page-aligned virtual address range [BASE, BASE+BYTES) uncommitted."))
(defgeneric release-va-range (space base bytes)
  (:documentation "Release reserved range [BASE, BASE+BYTES). Signals PAGE-WIRED-ERROR if wired."))
(defgeneric commit-pages (space base bytes &key protection)
  (:documentation "Back reserved pages [BASE, BASE+BYTES) with zeroed physical frames."))
(defgeneric decommit-pages (space base bytes)
  (:documentation "Release physical frames for [BASE, BASE+BYTES), keeping VA reserved."))
(defgeneric zero-pages (space base bytes)
  (:documentation "Bulk-zero committed pages in [BASE, BASE+BYTES)."))

;;; Capability 2: Page protection & fault classification hooks.
(defgeneric page-protection-of (space address)
  (:documentation "Return :NONE, :RO, :RW for a mapped page, or NIL if uncommitted/unreserved."))
(defgeneric protect-pages (space base bytes mode)
  (:documentation "Set page protection MODE (:NONE, :RO, :RW) across committed [BASE, BASE+BYTES)."))
(defgeneric classify-page-fault (space address access-kind)
  (:documentation "Extensible hook (e.g. for Wonderworld / Claimore) classifying a fault."))
(defmethod classify-page-fault ((space memory-space) address access-kind)
  (declare (ignore address access-kind))
  :fault)

;;; Capability 3: Wired / non-pageable supervisor memory.
(defgeneric wire-pages (space base bytes)
  (:documentation "Pin committed pages [BASE, BASE+BYTES) resident and non-pageable."))
(defgeneric unwire-pages (space base bytes)
  (:documentation "Release wired residency pin on [BASE, BASE+BYTES)."))
(defgeneric page-wired-p (space address)
  (:documentation "Return true iff the page containing ADDRESS is currently wired."))

;;; Capability 4: Hardware PTE accessed / dirty bits.
(defgeneric page-dirty-p (space address)
  (:documentation "Return true iff the hardware/emulated PTE dirty bit is set for ADDRESS."))
(defgeneric clear-page-dirty (space address)
  (:documentation "Clear the PTE dirty bit for the page containing ADDRESS."))
(defgeneric clear-range-dirty (space base bytes)
  (:documentation "Clear PTE dirty bits across [BASE, BASE+BYTES)."))
(defgeneric page-accessed-p (space address)
  (:documentation "Return true iff the hardware/emulated PTE accessed bit is set for ADDRESS."))
(defgeneric clear-page-accessed (space address)
  (:documentation "Clear the PTE accessed bit for the page containing ADDRESS."))
(defgeneric clear-range-accessed (space base bytes)
  (:documentation "Clear PTE accessed bits across [BASE, BASE+BYTES)."))

;;; Capability 5: VA aliasing & physical frame remapping.
(defgeneric page-frame-id (space address)
  (:documentation "Return the current physical frame identity for ADDRESS, or NIL if uncommitted."))
(defgeneric map-frame-alias (space alias-base source-base bytes &key protection)
  (:documentation "Map reserved ALIAS-BASE to the same physical frames as committed SOURCE-BASE."))
(defgeneric remap-pages (space dest-base source-base bytes)
  (:documentation "Move physical frame mappings from SOURCE-BASE to reserved DEST-BASE without copying."))
(defgeneric unmap-alias (space alias-base bytes)
  (:documentation "Unmap alias pages without releasing frames still mapped elsewhere."))

;;; Capability 6: Cross-core TLB shootdown.
(defgeneric shootdown-tlb (space base bytes &key scope)
  (:documentation "Purge stale TLB entries for [BASE, BASE+BYTES) across SCOPE (coordinated with Threst)."))
(defgeneric tlb-epoch (space)
  (:documentation "Monotonic count of completed TLB shootdowns in SPACE."))
