(defpackage #:clamsara.concurrency
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata #:clamsara.raw-metadata)
  (:export
   ;; Conditions
   #:clamsara-error #:clamsara-error-message
   #:heap-exhausted-error #:heap-exhausted-family #:heap-exhausted-bytes
   #:protection-contract-error #:protection-error-domain
   #:epoch-quiescence-error #:epoch-error-domain #:epoch-error-target
   ;; SATB buffer (downward lexical closure flush)
   #:satb-buffer #:make-satb-buffer #:satb-buffer-count #:satb-buffer-capacity
   #:satb-buffer-empty-p #:satb-record #:flush-satb-buffer
   #:satb-reserve-slot #:satb-release-reservation #:satb-record-reserved
   ;; Shared Concurrent Mark Coordinator (G1, Iso, C4, LXR)
   #:concurrent-mark-coordinator #:make-concurrent-mark-coordinator
   #:mark-coord-pool #:mark-coord-termination #:mark-coord-satb #:mark-coord-active-p
   #:mark-coord-start #:mark-coord-stop #:mark-coord-push
   #:mark-coord-drain-satb #:mark-coord-drain-step #:mark-coord-terminated-p
   ;; Tiered barriers & healing read barrier
   #:barrier-tier #:barrier-fast-spec #:read-barrier #:barrier-read
   #:healing-read-barrier #:healing-barrier-space #:heal-forwarded-slot
   #:model-memory-space #:barrier-cas-reference
   ;; Mutator contexts & TLABs
   #:mutator-context #:make-mutator-context #:mutator-tlab-cursor #:mutator-tlab-limit
   #:mutator-tlab-chunk-bytes #:mutator-tlab-allocator #:mutator-barrier-buffer
   #:mutator-tlab-bump #:mutator-route-allocator #:format-tlab-filler
   #:retire-tlab #:refill-tlab #:allocate-via-tlab #:distinct-major-collection-p
   ;; Scoped protection domains & reader epochs
   #:epoch-domain #:scoped-protection-domain #:make-scoped-protection-domain
   #:domain-active-stop-count #:domain-active-stops
   #:acquire-scoped-protection #:%acquire-scoped-protection #:%acquire-scoped-protection-4
   #:release-scoped-protection #:require-scoped-protection
   #:entity-stopped-p #:require-entity-access
   #:domain-continue-service-admitted-p #:require-continue-service
   #:current-epoch #:enter-epoch #:leave-epoch #:actor-epoch
   #:acquire-epoch-slot #:release-epoch-slot #:enter-epoch-slot #:leave-epoch-slot
   #:epoch-slot-epoch #:advance-epoch #:epoch-quiescent-p #:advance-and-await-epoch
   ;; Work packets & termination coordinator
   #:work-packet #:make-work-packet #:work-packet-words #:work-packet-count
   #:work-packet-capacity #:work-packet-push #:work-packet-pop
   #:work-packet-pool #:make-work-packet-pool #:work-packet-pool-full-count
   #:work-packet-pool-packet-capacity
   #:claim-empty-packet #:return-empty-packet #:publish-full-packet #:steal-full-packet
   #:pool-push-word-with-packet #:pool-pop-word-with-packet #:pool-flush-packet
   #:pool-push-word-shared #:pool-flush-local-packet
   #:pool-overflow-p #:pool-mark-overflow #:pool-clear-overflow
   #:trace-claim-object
   #:termination-coordinator #:make-termination-coordinator #:termination-pool
   #:termination-active-workers #:termination-satb-buffers
   #:register-satb-buffer #:worker-enter #:worker-leave #:work-terminated-p
   ;; Conditional liveness registry (weak cells, ephemerons, finalizers)
   #:conditional-registry #:make-conditional-registry #:conditional-nil-word
   #:conditional-model #:conditional-shared-p
   #:conditional-weak-policy #:conditional-weak-targets #:conditional-weak-active #:conditional-weak-count
   #:conditional-eph-keys #:conditional-eph-vals #:conditional-eph-active #:conditional-eph-count
   #:conditional-fin-targets #:conditional-fin-tags #:conditional-fin-support #:conditional-fin-active #:conditional-fin-count
   #:conditional-pending-targets #:conditional-pending-tags #:conditional-pending-support #:conditional-pending-count
   #:register-weak-cell #:weak-cell-value #:unregister-weak-cell
   #:register-ephemeron #:ephemeron-entry #:unregister-ephemeron
   #:register-finalizer #:pending-finalizer-count #:queue-pending-finalizer #:pop-pending-finalizer
   #:collector-word-live-p #:collector-mark-word #:collector-drain-mark-work
   #:resolve-conditionals #:resolve-conditionals-for-collector
   #:conditionals-repair-forwarded #:conditionals-repair-forwarded-with-color
   #:conditionals-pin-for-rc #:conditionals-retire-dead-rc #:conditionals-map-support-roots))
(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Conditions, Tiered Barriers, Healing Read Barrier & Shared Protocol Hooks
;;; Zero DEFMACRO — Snowgrave closes every form directly.
;;; ---------------------------------------------------------------------------

(define-condition clamsara-error (error)
  ((message :initarg :message :initform "Clamsara contract error" :reader clamsara-error-message))
  (:report (lambda (c stream) (write-string (clamsara-error-message c) stream))))

(define-condition heap-exhausted-error (clamsara-error)
  ((family :initarg :family :reader heap-exhausted-family)
   (bytes :initarg :bytes :reader heap-exhausted-bytes))
  (:report "Heap exhausted"))

(define-condition protection-contract-error (clamsara-error)
  ((domain :initarg :domain :reader protection-error-domain)))

(define-condition epoch-quiescence-error (clamsara-error)
  ((domain :initarg :domain :reader epoch-error-domain)
   (target-epoch :initarg :target-epoch :reader epoch-error-target)))

;;; Tiered Barriers (Tier 0 hardware, Tier 1 inline, Tier 2 slow hooks)
(defgeneric barrier-tier (barrier)
  (:documentation "Return :HARDWARE (Tier 0), :INLINE (Tier 1), or :SLOW-HOOK (Tier 2)."))
(defmethod barrier-tier ((barrier write-barrier)) :slow-hook)

(defgeneric barrier-fast-spec (barrier)
  (:documentation "Cold declarative specification for compiler inline fast-path emission."))
(defmethod barrier-fast-spec ((barrier write-barrier)) '(:kind :slow-hook))

;;; Healing read barrier specializing the unified CLAMSARA:READ-BARRIER protocol.
(defclass healing-read-barrier (read-barrier)
  ((space :type atomic-memory :initarg :space :reader healing-barrier-space)
   (forwarding :type (or null forwarding-storage) :initarg :forwarding :initform nil
               :reader healing-barrier-forwarding)))

(defun heal-forwarded-word (space model addr word &optional forwarding)
  (multiple-value-bind (target pointer) (reference-address model word)
    (declare (ignore target))
    (if pointer
        (multiple-value-bind (forwarded present)
            (if forwarding
                (forwarding-lookup forwarding word)
                (forwarded-address model word))
          (if present
              (let ((healed (rebuild-reference model word forwarded)))
                ;; Best-effort idempotent self-healing CAS.
                (mem-cas-u64 space addr word healed :acq-rel)
                healed)
              word))
        word)))

(defgeneric heal-forwarded-slot (barrier model location observed)
  (:documentation "Heal a forwarded OBSERVED reference at LOCATION; specialized by collectors
such as Claimore or C4 that maintain edge/RC/color metadata when healing."))

(defmethod heal-forwarded-slot ((barrier healing-read-barrier) (model object-model) location observed)
  (heal-forwarded-word (healing-barrier-space barrier)
                       model
                       (reference-location-address model location)
                       observed
                       (healing-barrier-forwarding barrier)))

(defmethod barrier-post-load-heal ((barrier healing-read-barrier) (model object-model) location raw-value)
  (heal-forwarded-slot barrier model location raw-value))

(defmethod barrier-read ((barrier healing-read-barrier) (model object-model) location)
  (let* ((space (healing-barrier-space barrier))
         (addr (reference-location-address model location))
         (word (mem-atomic-load-u64 space addr :acquire)))
    (heal-forwarded-slot barrier model location word)))

(defgeneric model-memory-space (model)
  (:documentation "Return the underlying raw MEMORY-SPACE for a raw-memory OBJECT-MODEL, or NIL."))
(defmethod model-memory-space ((model object-model)) nil)

(defgeneric mutator-route-allocator (family)
  (:documentation "Primary allocator from which mutator TLABs lease chunks."))
(defgeneric distinct-major-collection-p (family)
  (:documentation "True iff COLLECT-MAJOR-BODY performs a distinct escalation beyond COLLECT-BODY."))
(defmethod distinct-major-collection-p ((family collector)) nil)

(defgeneric format-tlab-filler (model address bytes)
  (:documentation "Format unused bump-allocator TLAB gap [ADDRESS, ADDRESS+BYTES) as inert filler
so dense bump inventory walks remain contiguous without inflating ALLOCATED-COUNT."))
(defmethod format-tlab-filler ((model object-model) address bytes)
  (declare (ignore model address bytes))
  (error 'clamsara-error
         :message "Dense bump TLAB interior gap requires a model-defined FORMAT-TLAB-FILLER method"))
