;;;; paper-v14 sequential execution protocol declarations.
(in-package #:clamsara)

;;; Allocation and cycle reporting.
(defgeneric bind-mutator (configuration execution allocation-domain))
(defgeneric unbind-mutator (configuration context))
(defgeneric allocate-object (context kind bytes alignment descriptor))
(defgeneric allocate-raw (allocator bytes alignment kind))
(defgeneric %prepare-allocation-metadata (space context address charged-bytes))
(defgeneric %finish-allocation-metadata (space context reference))
(defgeneric refill-mutator (allocator context request))
(defgeneric make-cycle-result-record (collection-owner))
(defgeneric cycle-result-owner (result-record))
(defgeneric collection-refusal-condition (refusal-owner reason)
  (:documentation "Return an immutable cold-owned condition for an admitted reason, or NIL.
This is data ownership, not permission to infer clean failure from a condition."))
(defgeneric reject-collection (result-record reason)
  (:documentation "Signal the owned collection refusal after every surrounding owner settles.
Bounded owners reuse immutable cold conditions; unsupported reasons retain legacy signaling."))
(defgeneric collect (configuration scope cause result-record &key algorithm checkpoint)
  (:documentation "Collect the admitted scope. CHECKPOINT T explicitly requests
the plan's bound retained nursery cut; NIL performs collection only. Provisioning
a checkpoint owner never makes every collection a checkpoint request."))
(defgeneric automatic-collect (configuration scope cause))
(defgeneric cycle-result-status (result-record))
(defgeneric cycle-result-phase (result-record))
(defgeneric cycle-result-scope (result-record))
(defgeneric cycle-result-algorithm (result-record))
(defgeneric cycle-result-cause (result-record))
(defgeneric cycle-result-reason (result-record))
(defgeneric cycle-result-count (result-record counter))
(defgeneric cycle-counter-known-p (collection-owner counter))
(defgeneric cycle-counter-description (collection-owner counter))
(defgeneric cycle-cause-known-p (collection-owner cause))
(defgeneric cycle-cause-description (collection-owner cause))
(defgeneric cycle-reason-known-p (collection-owner reason))
(defgeneric cycle-reason-description (collection-owner reason))

;;; The one construction-bound reference route.
(defgeneric configuration-barrier (configuration))
(defgeneric barrier-store (barrier context location new))
(defgeneric barrier-compare-exchange (barrier context location expected new))
(defgeneric barrier-read (barrier context location))
(defgeneric barrier-bulk-store (barrier context locations new-values))
(defgeneric barrier-contribution-reserve
    (contribution context operation location))
(defgeneric barrier-contribution-admit
    (contribution reservation context operation location))
(defgeneric barrier-contribution-transform
    (contribution reservation context operation location old candidate)
  (:documentation "Return candidate/:COMPLETE, NIL/:RETRY, or NIL/:REJECTED and
an owner-preallocated ERROR condition. A normal :REJECTED result certifies a
failure-atomic refusal before exposure; all reservations remain cancelable.
The driver cancels them and releases its guard/pin before signaling that exact
condition. Signaling/throwing inside a callback remains an unknown fatal fault."))
(defgeneric barrier-contribution-before-exposure
    (contribution reservation context operation location old final))
(defgeneric barrier-contribution-after-exposure
    (contribution reservation context operation location old final))
(defgeneric barrier-contribution-cancel (contribution reservation))

;;; Space lifecycle, movement repair, and tracing.
(defgeneric %plan-collection-space-p (plan scope space))
(defgeneric prepare-space (space cycle))
(defgeneric trace-reference (trace-context reference))
(defgeneric trace-object (space trace-context start))
(defgeneric object-live-p (space cycle reference))
(defgeneric reclaim-space (space cycle))
(defgeneric cancel-reclaim-space (space cycle))
(defgeneric finish-space (space cycle))
(defgeneric %establish-plan-liveness (plan cycle)
  (:documentation "Supply this algorithm's liveness and conditional/finalizer
staging under the admitted coverage. Return :COMPLETE/NIL or :FAILED/reason.
The common driver owns trace begin/finish, reclaim preflight, closed commit and
stop release. A precise binding may already publish forwarding/root repair;
unknown exits retain that ownership. Never change algorithms after effects."))
(defgeneric %plan-conditional-corrected-reference (plan cycle original cleared-value))
(defgeneric %cycle-counter-measured-p (plan cycle counter))

;;; Mature providers own reservation geometry and preserve out-of-scope starts.
(defgeneric prepare-promotion-space (space cycle))
(defgeneric reserve-promotion (space cycle bytes alignment kind))
(defgeneric promotion-reclamation-admitted-p (space cycle population-bound))
(defgeneric reclaim-promotion-space (space cycle))
(defgeneric cancel-promotion-space (space cycle))
(defgeneric finish-promotion-space (space cycle))
(defgeneric reserve-copy-destination (plan source-space cycle start model))

(defclass movement-participant (component) ())
(defgeneric map-cycle-movements (cycle function))
(defgeneric map-cycle-deaths (cycle function))
(defgeneric prepare-movement-participant (participant cycle))
(defgeneric cancel-movement-participant (participant cycle))
(defgeneric finish-movement-participant (participant cycle))

(defgeneric begin-trace-context (cycle scope work-capacity))
(defgeneric trace-context-cycle (trace-context))
(defgeneric trace-context-scope (trace-context))
(defgeneric trace-scope-contains-p (trace-context space start))
(defgeneric trace-discovery-count (trace-context))
(defgeneric map-trace-discoveries (trace-context function))
(defgeneric trace-claim-object (trace-context space start))
(defgeneric trace-await-claim (trace-context space start))
(defgeneric trace-commit-object
    (trace-context claim reservation work-space work-start))
(defgeneric trace-abandon-object (trace-context claim reservation reason))
(defgeneric trace-take-work (trace-context worker))
(defgeneric trace-finish-work (trace-context worker space start))
(defgeneric trace-fail (trace-context reason))
(defgeneric finish-trace-context (trace-context))
