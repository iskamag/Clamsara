;;;; Full stopped sequential collection lifecycle, including conditionals.
(in-package #:clamsara)

;; A publication obligation is cold owner data, not a second collector or a
;; callback bank. Only the driver commits it after the full qualified hook.
(defclass cycle-publication-candidate ()
  ((generation :initform 0)
   (state :initform :empty)))
(defclass cycle-publication (component)
  ((cycle :initform nil)
   (candidate :initform nil)
   (ticket :initform nil)
   (phase :initform :idle)
   (reason :initform nil)))
(defgeneric %plan-publication-obligation (plan cycle))
(defmethod %plan-publication-obligation ((plan sequential-runtime-plan) cycle)
  (declare (ignore plan cycle)) nil)
(defgeneric %acknowledge-plan-publication (plan cycle)
  (:documentation "Return candidate, ticket, status, reason for this cycle.
The complete qualified call is the boundary. Neither a primary return nor an
already sealed predecessor acknowledges the current obligation."))
(defmethod %acknowledge-plan-publication ((plan sequential-runtime-plan) cycle)
  (declare (ignore plan cycle)) (values nil nil :complete nil))
(defgeneric %plan-preserve-cycle-error-p (plan))
(defmethod %plan-preserve-cycle-error-p ((plan sequential-runtime-plan))
  (declare (ignore plan)) nil)

(defun %publication-receipt-values
    (&optional view ticket status (reason nil reason-p) (extra nil extra-p) &rest ignored)
  ;; Named receiver has no captured environment. Missing/excess values never
  ;; acknowledge publication; the ignored tail need not become a result list.
  (declare (ignore extra ignored))
  (values view ticket status reason (and reason-p (not extra-p))))

(defun %invoke-plan-publication (plan cycle)
  (let* ((owner (%plan-publication-obligation plan cycle))
         (candidate (and owner (slot-value owner 'candidate)))
         (ticket (and owner (slot-value owner 'ticket))))
    (multiple-value-bind (view generation status reason exact-p)
        (multiple-value-call #'%publication-receipt-values
          (%acknowledge-plan-publication plan cycle))
      (unless (and exact-p (eq status :complete) (null reason)
                   (eq view candidate) (eql generation ticket)
                   (or (null owner)
                       (and (eq (slot-value owner 'cycle) cycle)
                            (eq (slot-value owner 'phase) :captured)
                            (eq (slot-value owner 'candidate) candidate)
                            (eql (slot-value owner 'ticket) ticket)
                            (typep candidate 'cycle-publication-candidate)
                            (eq (slot-value candidate 'state) :captured)
                            (eql (slot-value candidate 'generation) ticket))))
        (when owner
          (setf (slot-value owner 'reason) (or reason :publication-not-acknowledged)
                (slot-value owner 'phase) :retained))
        (return-from %invoke-plan-publication
          (values :failed :post-publication-failure)))
      ;; All qualified calls and receipt checks are finished. These stores
      ;; publish only this exact captured candidate; no callback intervenes.
      (when owner
        (setf (slot-value owner 'phase) :acknowledged
              (slot-value candidate 'state) :sealed))
      (values :complete nil))))

(defmethod %plan-collection-space-p ((plan sequential-runtime-plan) scope space)
  (declare (ignore plan scope space)) t)

(defun %select-cycle-spaces (cycle scope)
  ;; Query the owner once per declared space. Later phases never reselect.
  (let ((selected (%cycle-spaces cycle)) (count 0))
    (fill selected nil)
    (dolist (space (%plan-spaces (%cycle-plan cycle)))
      (let ((answer (%plan-collection-space-p (%cycle-plan cycle) scope space)))
        (unless (or (eq answer t) (null answer))
          (fill selected nil)
          (return-from %select-cycle-spaces :invalid-collection-space-selection))
        (when answer
          (setf (aref selected count) space)
          (incf count))))
    (when (zerop count)
      (return-from %select-cycle-spaces :invalid-collection-space-selection)))
  (values))

(defun %plan-raw-allocations-idle-p (plan)
  ;; Whole-profile retirement/capture owns every configured allocator.
  (loop for space in (%plan-spaces plan)
        always (not (%allocator-last-valid-p (%space-allocator space)))))

(defgeneric %plan-allocation-admission-refusal (plan cycle scope)
  (:documentation "Return NIL for admission or an owned no-effect refusal reason.
Unknown callback exits remain nonlocal exits, not refusal receipts."))
(defmethod %plan-allocation-admission-refusal
    ((plan sequential-runtime-plan) cycle scope)
  (declare (ignore plan scope))
  ;; The default owns only the selected spaces. Compositions also admit any
  ;; unselected allocator whose state their actual preparation/commit changes.
  (loop for space across (%cycle-spaces cycle) while space do
    (when (%allocator-last-valid-p (%space-allocator space))
      (return-from %plan-allocation-admission-refusal :allocation-busy)))
  (values))

(defun %require-cycle-reuse (cycle)
  ;; A new operation cannot erase ownership left by the preceding one.
  (when (or (%cycle-retained-p cycle)
            (%plan-retained-cycle (%cycle-plan cycle))
            (%cycle-stop-token cycle) (%cycle-coverage cycle))
    (%runtime-reject :collection-busy))
  (values))

(defun %begin-reclamation-batch (cycle)
  (fill (%cycle-movement-old cycle) nil :end (%cycle-movement-count cycle))
  (fill (%cycle-movement-new cycle) nil :end (%cycle-movement-count cycle))
  (%runtime-space-clear (%cycle-death-spaces cycle) (%cycle-death-count cycle))
  (fill (%cycle-death-starts cycle) nil :end (%cycle-death-count cycle))
  (fill (%cycle-retirement-starts cycle) nil :end (%cycle-retirement-count cycle))
  (setf (%cycle-movement-count cycle) 0 (%cycle-death-count cycle) 0
        (%cycle-retirement-count cycle) 0 (%cycle-current-retirement-space cycle) nil)
  (values))

(defun %begin-conditional-batch (cycle)
  ;; Only the preceding populated prefix holds descriptor payloads.
  (let ((count (%conditional-count cycle)))
    (fill (%conditional-source cycle) nil :end count)
    (fill (%conditional-kind cycle) nil :end count)
    (fill (%conditional-id cycle) nil :end count)
    (fill (%conditional-original-key cycle) nil :end count)
    (fill (%conditional-original-value cycle) nil :end count)
    (fill (%conditional-new-key cycle) nil :end count)
    (fill (%conditional-new-value cycle) nil :end count)
    (fill (%conditional-clear-key-p cycle) nil :end count))
  (setf (%conditional-count cycle) 0 (%cycle-current-start cycle) nil
        (%cycle-current-conditional-index cycle) 0 (%cycle-conditional-mode cycle) nil
        (%cycle-conditional-match-p cycle) nil)
  (values))

(defun %begin-finalizer-batch (cycle)
  (let ((count (%finalizer-count cycle)))
    (fill (%finalizer-token cycle) nil :end count)
    (fill (%finalizer-original cycle) nil :end count)
    (fill (%finalizer-corrected cycle) nil :end count)
    (fill (%finalizer-candidate-p cycle) nil :end count))
  ;; Ordinals are sparse within the registry, not a stage-ordered prefix.
  (fill (%finalizer-index cycle) nil)
  (setf (%finalizer-count cycle) 0)
  (values))

(defun %begin-cycle (cycle configuration scope cause algorithm &optional checkpoint)
  (%require-cycle-reuse cycle)
  (%begin-reclamation-batch cycle)
  (setf (slot-value cycle 'configuration) configuration
        (slot-value cycle 'scope) scope (slot-value cycle 'cause) cause
        (slot-value cycle 'algorithm) algorithm (%cycle-phase cycle) :preparing
        (slot-value cycle 'checkpoint-request) checkpoint
        (%cycle-forwarding-published-p cycle) nil
        (%cycle-commit-started-p cycle) nil (%cycle-retained-reason cycle) nil)
  (fill (%cycle-counts cycle) 0)
  cycle)

(defgeneric %plan-scope-supported-p (plan scope))
(defmethod %plan-scope-supported-p ((plan sequential-runtime-plan) scope)
  (declare (ignore plan))
  (eq scope :all))

(defun %scope-supported-p (plan scope)
  (%plan-scope-supported-p plan scope))

;;; Plan phase hooks keep the required full-heap plans unchanged while an
;;; admitted composition can select its participating spaces and source sets.
(defgeneric %plan-stop-scope (plan cycle))
(defmethod %plan-stop-scope ((plan sequential-runtime-plan) cycle)
  (declare (ignore plan))
  (%cycle-scope cycle))

(defgeneric %prepare-cycle-spaces (plan cycle))
(defgeneric %cancel-plan-preflight (plan cycle))
(defmethod %cancel-plan-preflight ((plan sequential-runtime-plan) cycle)
  (declare (ignore plan cycle))
  (values))
(defmethod %prepare-cycle-spaces ((plan sequential-runtime-plan) cycle)
  (declare (ignore plan))
  (loop for space across (%cycle-spaces cycle) while space do
    (prepare-space space cycle))
  (values :complete nil))

(defgeneric %trace-plan-additional-roots (plan cycle))
(defmethod %trace-plan-additional-roots
    ((plan sequential-runtime-plan) cycle)
  (declare (ignore plan cycle))
  (values :complete nil))

(defgeneric %map-plan-conditional-sources (plan cycle function))
(defmethod %map-plan-conditional-sources
    ((plan sequential-runtime-plan) cycle function)
  (declare (ignore plan))
  (map-trace-discoveries (%cycle-trace cycle) function))

(defgeneric %prepare-plan-reclamation (plan cycle))
(defgeneric %finish-plan-reclamation (plan cycle))

(defun %reference-status (cycle reference)
  "Return :IMMEDIATE, :OUT-OF-SCOPE or :IN-SCOPE and current live judgment."
  (let* ((configuration (%cycle-configuration cycle))
         (model (configuration-object-model configuration))
         (trace (%cycle-trace cycle)))
    (unless (valid-reference-p model reference)
      (return-from %reference-status (values :immediate nil nil nil)))
    (multiple-value-bind (start descriptor) (normalize-reference model reference)
      (declare (ignore descriptor))
      (let ((space (space-of-reference (configuration-layout configuration) model start)))
        (unless space
          (trace-fail trace :fatal-invariant)
          (return-from %reference-status (values :in-scope nil nil start)))
        (if (not (trace-scope-contains-p trace space start))
            (values :out-of-scope t space start)
            (values :in-scope (object-live-p space cycle start) space start))))))

(defun %ephemeron-key-live-p (cycle key clear-key-p cleared-key)
  (let ((model (configuration-object-model (%cycle-configuration cycle))))
    (multiple-value-bind (status live-p space start)
        (%reference-status cycle key)
      (declare (ignore space start))
      (case status
        (:immediate
         (not (and clear-key-p
                   (reference-encoding-equal-p model key cleared-key))))
        (:out-of-scope t)
        (:in-scope (and live-p t))))))

(defun %inspect-discovery-ephemerons (cycle start)
  (setf (%cycle-current-start cycle) start)
  (map-ephemeron-descriptors
   (configuration-object-model (%cycle-configuration cycle)) start
   cycle)
  (values))

(defun %inspect-ephemeron (cycle identity key-location value-location
                           clear-key-p cleared-key cleared-value)
  (declare (ignore identity))
  (let* ((model (configuration-object-model (%cycle-configuration cycle)))
         ;; Required order: value first, then key only for an active pair.
         (value (load-reference model value-location)))
    (unless (reference-encoding-equal-p model value cleared-value)
      (let ((key (load-reference model key-location)))
        (when (%ephemeron-key-live-p cycle key clear-key-p cleared-key)
          (trace-reference (%cycle-trace cycle) value)))))
  (values))

(defun %ephemeron-closure (cycle)
  (loop
    (let ((before (trace-discovery-count (%cycle-trace cycle))))
      (setf (%cycle-conditional-mode cycle) :discover)
      (%map-plan-conditional-sources
       (%cycle-plan cycle) cycle cycle)
      (multiple-value-bind (status reason) (%drain-strong-work cycle)
        (unless (eq status :complete)
          (return (values status reason))))
      (when (= before (trace-discovery-count (%cycle-trace cycle)))
        (return (values :complete nil))))))

(defun %finalizer-ordinal-p (cycle ordinal)
  (let ((capacity (finalizer-capacity (%plan-registry (%cycle-plan cycle)))))
    (and (typep capacity '(integer 0 #.most-positive-fixnum))
         (<= capacity (length (%finalizer-index cycle)))
         (typep ordinal '(integer 0 #.most-positive-fixnum))
         (< ordinal capacity))))

(defun %stage-finalizer-registration (cycle token referent)
  (let* ((index (%finalizer-count cycle))
         (ordinals (%finalizer-index cycle))
         (ordinal (finalizer-registration-index
                   (%plan-registry (%cycle-plan cycle)) token)))
    (unless (and (< index (length (%finalizer-token cycle)))
                 (%finalizer-ordinal-p cycle ordinal)
                 (null (aref ordinals ordinal)))
      (trace-fail (%cycle-trace cycle) :weak-storage-exhausted)
      (return-from %stage-finalizer-registration (values)))
    (multiple-value-bind (status live-p space start)
        (%reference-status cycle referent)
      (declare (ignore space start))
      (setf (aref (%finalizer-token cycle) index) token
            (aref (%finalizer-original cycle) index) referent
            (aref (%finalizer-candidate-p cycle) index)
            (and (eq status :in-scope) (not live-p))
            (aref (%finalizer-corrected cycle) index)
            (if (and (eq status :in-scope) live-p)
                (trace-reference (%cycle-trace cycle) referent)
                referent)
            (aref ordinals ordinal) (1+ index))
      (incf (%finalizer-count cycle))))
  (values))

(defun %stage-finalizers-and-retain (cycle)
  ;; Enumeration fills the entire bounded vector before any dead candidate is
  ;; traced.  Thus exhaustion cannot select a partial finalizer batch.
  (%begin-finalizer-batch cycle)
  (setf (%cycle-finalizer-mode cycle) :stage)
  (map-finalizer-registrations (%plan-registry (%cycle-plan cycle))
                               cycle)
  (when (%trace-failed-reason (%cycle-trace cycle))
    (return-from %stage-finalizers-and-retain
      (values :failed (%trace-failed-reason (%cycle-trace cycle)))))
  (dotimes (index (%finalizer-count cycle))
    (when (aref (%finalizer-candidate-p cycle) index)
      (setf (aref (%finalizer-corrected cycle) index)
            (trace-reference (%cycle-trace cycle)
                             (aref (%finalizer-original cycle) index)))))
  (multiple-value-bind (status reason) (%drain-strong-work cycle)
    (unless (eq status :complete)
      (return-from %stage-finalizers-and-retain (values status reason))))
  (%ephemeron-closure cycle))

(defun %revalidate-finalizer-registration (cycle token referent)
  (let* ((ordinals (%finalizer-index cycle))
         (ordinal (finalizer-registration-index
                   (%plan-registry (%cycle-plan cycle)) token))
         (entry (and (%finalizer-ordinal-p cycle ordinal)
                     (aref ordinals ordinal)))
         (index (and (typep entry '(integer 1 #.most-positive-fixnum))
                     (<= entry (%finalizer-count cycle)) (1- entry)))
         (model (configuration-object-model (%cycle-configuration cycle))))
    (unless (and index (eql token (aref (%finalizer-token cycle) index))
                 (reference-encoding-equal-p
                  model referent (aref (%finalizer-original cycle) index)))
      (trace-fail (%cycle-trace cycle) :weak-storage-exhausted)
      (return-from %revalidate-finalizer-registration (values)))
    (setf (aref ordinals ordinal) (- entry)))
  (values))

(defun %revalidate-finalizers (cycle &optional repeat-p)
  (when repeat-p
    ;; Start another descriptor replay only from a wholly validated batch.
    ;; This receipt is not a collector ownership or checkpoint epoch mark.
    (loop for entry across (%finalizer-index cycle) do
      (when (and entry (not (minusp entry)))
        (return-from %revalidate-finalizers (values :failed :fatal-invariant))))
    (dotimes (i (length (%finalizer-index cycle)))
      (when (aref (%finalizer-index cycle) i)
        (setf (aref (%finalizer-index cycle) i) (- (aref (%finalizer-index cycle) i))))))
  (let ((registry (%plan-registry (%cycle-plan cycle))))
    (setf (%cycle-finalizer-mode cycle) :validate)
    (map-finalizer-registrations
     registry cycle)
    (loop for entry across (%finalizer-index cycle) do
      (when (and entry (plusp entry))
        (trace-fail (%cycle-trace cycle) :weak-storage-exhausted)))
    (let ((candidates 0))
      (dotimes (index (%finalizer-count cycle))
        (when (aref (%finalizer-candidate-p cycle) index)
          (incf candidates)))
      (when (> (+ (%registry-pending-count registry) candidates)
               (%registry-capacity registry))
        (trace-fail (%cycle-trace cycle) :weak-storage-exhausted))))
  (if (%trace-failed-reason (%cycle-trace cycle))
      (values :failed (%trace-failed-reason (%cycle-trace cycle)))
      (values :complete nil)))

(defmethod %plan-conditional-corrected-reference
    ((plan sequential-runtime-plan) cycle original cleared-value)
  (declare (ignore plan))
  (multiple-value-bind (status live-p space start)
      (%reference-status cycle original)
    (declare (ignore space start))
    (case status
      ((:immediate :out-of-scope) original)
      (:in-scope (if live-p
                     (trace-reference (%cycle-trace cycle) original)
                     cleared-value)))))

(defun %conditional-corrected-reference (cycle original cleared-value)
  (%plan-conditional-corrected-reference (%cycle-plan cycle) cycle original cleared-value))

(defun %conditional-replay-fail (cycle)
  (setf (%cycle-conditional-match-p cycle) nil)
  (when (eq (%cycle-conditional-mode cycle) :stage)
    (trace-fail (%cycle-trace cycle) :weak-storage-exhausted))
  nil)

(defun %conditional-location-index (cycle location)
  (unless (%cycle-conditional-match-p cycle)
    (return-from %conditional-location-index nil))
  (let* ((base (%cycle-current-conditional-index cycle))
         (source (%cycle-current-start cycle))
         (model (configuration-object-model (%cycle-configuration cycle))))
    (multiple-value-bind (ordinal count)
        (conditional-location-ordinal model source location)
      (unless (and (typep ordinal 'fixnum) (typep count 'fixnum)
                   (< -1 ordinal count))
        (return-from %conditional-location-index (%conditional-replay-fail cycle)))
      (if (eq (%cycle-conditional-mode cycle) :stage)
          (unless (= count (- (%conditional-count cycle) base))
            (return-from %conditional-location-index (%conditional-replay-fail cycle)))
          (progn
            (when (> count (- (%conditional-count cycle) base))
              (return-from %conditional-location-index (%conditional-replay-fail cycle)))
            ;; Cardinality must describe exactly this staged source span. No
            ;; order or representation of the provider's EQL IDs is inferred.
            (let ((end (+ base count)))
              (unless (and (eq source (aref (%conditional-source cycle) (1- end)))
                           (or (= end (%conditional-count cycle))
                               (not (eq source (aref (%conditional-source cycle) end)))))
                (return-from %conditional-location-index (%conditional-replay-fail cycle))))))
      (+ base ordinal))))

(defun %conditional-pair-index (cycle key-location value-location)
  (let ((value-index (%conditional-location-index cycle value-location)))
    (when value-index
      (let ((key-index (%conditional-location-index cycle key-location)))
        (if (eql key-index value-index) value-index
            (%conditional-replay-fail cycle))))))

(defun %stage-conditional (cycle index kind identity source original-key original-value
                           new-key new-value clear-key-p)
  (when index
    (when (aref (%conditional-kind cycle) index)
      (return-from %stage-conditional (%conditional-replay-fail cycle)))
    (setf (aref (%conditional-source cycle) index) source
          (aref (%conditional-kind cycle) index) kind
          (aref (%conditional-id cycle) index) identity
          (aref (%conditional-original-key cycle) index) original-key
          (aref (%conditional-original-value cycle) index) original-value
          (aref (%conditional-new-key cycle) index) new-key
          (aref (%conditional-new-value cycle) index) new-value
          (aref (%conditional-clear-key-p cycle) index) clear-key-p)
    t))

(defun %stage-weak-descriptor (cycle identity location cleared-value)
  (let* ((index (%conditional-location-index cycle location))
         (model (configuration-object-model (%cycle-configuration cycle))))
    (unless index (return-from %stage-weak-descriptor (values)))
    (let* ((original (load-reference model location))
           (corrected (%conditional-corrected-reference
                       cycle original cleared-value)))
      (%stage-conditional cycle index :weak identity (%cycle-current-start cycle)
                          nil original nil corrected nil)))
  (values))

(defun %stage-ephemeron-descriptor (cycle identity key-location value-location
                                    clear-key-p cleared-key cleared-value)
  (let* ((model (configuration-object-model (%cycle-configuration cycle)))
         (index (%conditional-pair-index cycle key-location value-location)))
    (unless index (return-from %stage-ephemeron-descriptor (values)))
    ;; Value-first preserves the inactive cleared-value rule.
    (let* ((original-value (load-reference model value-location))
         (original-key (load-reference model key-location))
         (inactive-p
           (reference-encoding-equal-p model original-value cleared-value))
         (key-live-p
           (and (not inactive-p)
                (%ephemeron-key-live-p cycle original-key
                                       clear-key-p cleared-key)))
         (new-key
           (cond ((not key-live-p) (if clear-key-p cleared-key original-key))
                 (t (%conditional-corrected-reference
                     cycle original-key original-key))))
         (new-value
           (cond (inactive-p original-value)
                 (key-live-p
                  (%conditional-corrected-reference
                   cycle original-value cleared-value))
                 (t cleared-value))))
      (%stage-conditional cycle index :ephemeron identity (%cycle-current-start cycle)
                          original-key original-value new-key new-value clear-key-p)))
  (values))

(defun %stage-discovery-conditionals (cycle space start)
  (declare (ignore space))
  (setf (%cycle-current-start cycle) start
        (%cycle-current-conditional-index cycle) (%conditional-count cycle)
        (%cycle-conditional-mode cycle) :stage
        (%cycle-conditional-match-p cycle) t)
  (let* ((model (configuration-object-model (%cycle-configuration cycle)))
         (base (%conditional-count cycle))
         (count (conditional-descriptor-count model start)))
    ;; Reserve before any callback, so an entirely omitted set cannot vanish.
    (unless (and (typep count 'fixnum) (<= 0 count)
                 (<= count (- (length (%conditional-source cycle)) base)))
      (%conditional-replay-fail cycle)
      (return-from %stage-discovery-conditionals (values)))
    (incf (%conditional-count cycle) count)
    (fill (%conditional-source cycle) start :start base :end (+ base count))
    (fill (%conditional-kind cycle) nil :start base :end (+ base count))
    (map-weak-descriptors model start cycle)
    (map-ephemeron-descriptors
     model start cycle))
  (loop for index from (%cycle-current-conditional-index cycle) below (%conditional-count cycle)
        unless (aref (%conditional-kind cycle) index)
          do (%conditional-replay-fail cycle))
  (values))

(defun %stage-all-conditionals (cycle)
  (%begin-conditional-batch cycle)
  (setf (%cycle-conditional-mode cycle) :stage)
  (let ((initial (trace-discovery-count (%cycle-trace cycle))))
    (%map-plan-conditional-sources
     (%cycle-plan cycle) cycle cycle)
    (cond ((%trace-failed-reason (%cycle-trace cycle))
         (values :failed (%trace-failed-reason (%cycle-trace cycle))))
        ;; Closure was final.  Staging may correct a seen reference but must not
        ;; add liveness now.
        ((/= (trace-discovery-count (%cycle-trace cycle)) initial)
         (values :failed :fatal-invariant))
        (t (values :complete nil)))))

(defun %conditional-expected-kind (cycle weak-p)
  (ecase (%cycle-conditional-mode cycle)
    (:validate (if weak-p :weak :ephemeron))
    (:commit (if weak-p :validated-weak :validated-ephemeron))
    (:verify (if weak-p :committed-weak :committed-ephemeron))))
(defun %conditional-completed-kind (cycle weak-p)
  (ecase (%cycle-conditional-mode cycle)
    (:validate (if weak-p :validated-weak :validated-ephemeron))
    (:commit (if weak-p :committed-weak :committed-ephemeron))
    (:verify (if weak-p :verified-weak :verified-ephemeron))))

(defmethod visit-discovered-object ((cycle sequential-cycle) space start)
  (if (eq (%cycle-conditional-mode cycle) :stage)
      (%stage-discovery-conditionals cycle space start)
      (%inspect-discovery-ephemerons cycle start)))
(defmethod visit-finalizer-registration ((cycle sequential-cycle) token referent)
  (ecase (%cycle-finalizer-mode cycle)
    (:stage (%stage-finalizer-registration cycle token referent))
    (:validate (%revalidate-finalizer-registration cycle token referent))))
(defmethod visit-weak-descriptor ((cycle sequential-cycle) identity location cleared-value)
  (if (eq (%cycle-conditional-mode cycle) :stage)
      (%stage-weak-descriptor cycle identity location cleared-value)
      (%conditional-check-or-commit-weak cycle identity location cleared-value)))
(defmethod visit-ephemeron-descriptor ((cycle sequential-cycle) identity key value cp ck cv)
  (case (%cycle-conditional-mode cycle)
    (:discover (%inspect-ephemeron cycle identity key value cp ck cv))
    (:stage (%stage-ephemeron-descriptor cycle identity key value cp ck cv))
    (otherwise (%conditional-check-or-commit-ephemeron cycle identity key value cp ck cv))))

(defun %conditional-check-or-commit-weak (cycle identity location cleared-value)
  (declare (ignore cleared-value))
  (let* ((index (%conditional-location-index cycle location))
         (model (configuration-object-model (%cycle-configuration cycle))))
    (unless index (return-from %conditional-check-or-commit-weak (values)))
    (if (and (eql identity (aref (%conditional-id cycle) index))
             (eq (aref (%conditional-kind cycle) index) (%conditional-expected-kind cycle t)))
        (let* ((observed (load-reference model location))
               (expected (aref (if (eq (%cycle-conditional-mode cycle) :verify)
                                   (%conditional-new-value cycle) (%conditional-original-value cycle)) index)))
          (unless (reference-encoding-equal-p model observed expected)
            (%conditional-replay-fail cycle)
            (return-from %conditional-check-or-commit-weak (values)))
          (when (eq (%cycle-conditional-mode cycle) :commit)
            (let ((corrected (aref (%conditional-new-value cycle) index)))
              (unless (reference-encoding-equal-p model observed corrected)
                (store-reference-raw model location corrected))))
          (setf (aref (%conditional-kind cycle) index) (%conditional-completed-kind cycle t)))
        (%conditional-replay-fail cycle)))
  (values))

(defun %conditional-check-or-commit-ephemeron
    (cycle identity key-location value-location clear-key-p cleared-key cleared-value)
  (declare (ignore cleared-key cleared-value))
  (let* ((index (%conditional-pair-index cycle key-location value-location))
         (model (configuration-object-model (%cycle-configuration cycle))))
    (unless index (return-from %conditional-check-or-commit-ephemeron (values)))
    (if (and (eql identity (aref (%conditional-id cycle) index))
             (eq (aref (%conditional-kind cycle) index) (%conditional-expected-kind cycle nil))
             (eql (and clear-key-p t) (and (aref (%conditional-clear-key-p cycle) index) t)))
        ;; Replay never interprets a numerical destination through the old map.
        ;; Inactive uncleared keys remain exact encodings, with value-first judgment.
        (let* ((value (load-reference model value-location))
               (key (load-reference model key-location))
               (verify-p (eq (%cycle-conditional-mode cycle) :verify))
               (expected-value (aref (if verify-p (%conditional-new-value cycle)
                                               (%conditional-original-value cycle)) index))
               (expected-key (aref (if verify-p (%conditional-new-key cycle)
                                             (%conditional-original-key cycle)) index)))
          (unless (and (reference-encoding-equal-p model value expected-value)
                       (reference-encoding-equal-p model key expected-key))
            (%conditional-replay-fail cycle)
            (return-from %conditional-check-or-commit-ephemeron (values)))
          (when (eq (%cycle-conditional-mode cycle) :commit)
            (let ((new-value (aref (%conditional-new-value cycle) index))
                  (new-key (aref (%conditional-new-key cycle) index)))
              (unless (reference-encoding-equal-p model value new-value)
                (store-reference-raw model value-location new-value))
              (unless (reference-encoding-equal-p model key new-key)
                (store-reference-raw model key-location new-key))))
          (setf (aref (%conditional-kind cycle) index) (%conditional-completed-kind cycle nil)))
        (%conditional-replay-fail cycle)))
  (values))

(defun %replay-conditional-source (cycle source index end mode &optional staged-p)
  "Replay one actual ordinary/staged source span through shared typed judgment.
:VERIFY checks installed corrected encodings without writing a second time."
  (let ((model (configuration-object-model (%cycle-configuration cycle))))
    (setf (%cycle-current-conditional-index cycle) index (%cycle-current-start cycle) source
          (%cycle-conditional-mode cycle) mode (%cycle-conditional-match-p cycle) t)
    (unless (eql (conditional-descriptor-count model source) (- end index))
      (return-from %replay-conditional-source
        (values :failed (if (eq mode :validate) :weak-storage-exhausted :post-publication-failure))))
    (if staged-p
        (progn
          (map-staged-weak-descriptors model source cycle)
          (map-staged-ephemeron-descriptors model source cycle))
        (progn
          (map-weak-descriptors model source cycle)
          (map-ephemeron-descriptors model source cycle)))
    (loop for row from index below end unless
      (member (aref (%conditional-kind cycle) row)
              (ecase mode
                (:validate '(:validated-weak :validated-ephemeron))
                (:commit '(:committed-weak :committed-ephemeron))
                (:verify '(:verified-weak :verified-ephemeron))))
      do (%conditional-replay-fail cycle))
    (if (%cycle-conditional-match-p cycle) (values :complete nil)
        (values :failed (if (eq mode :validate) :weak-storage-exhausted :post-publication-failure)))))

(defun %check-or-commit-conditionals (cycle mode)
  (loop with index = 0 while (< index (%conditional-count cycle))
        for source = (aref (%conditional-source cycle) index)
        for end = (loop for next from (1+ index) below (%conditional-count cycle)
                        while (eq source (aref (%conditional-source cycle) next))
                        finally (return next)) do
    (multiple-value-bind (status reason) (%replay-conditional-source cycle source index end mode)
      (unless (eq status :complete)
        (return-from %check-or-commit-conditionals (values status reason))))
    (setf index end))
  (values :complete nil))

(defun %cancel-ready (plan cycle ready-space-count ready-participant-count)
  (loop for participant in (%plan-movement-participants plan)
        repeat ready-participant-count do
          (cancel-movement-participant participant cycle))
  (dotimes (index ready-space-count)
    (cancel-reclaim-space (aref (%cycle-spaces cycle) index) cycle))
  (values))

(defmethod %prepare-plan-reclamation
    ((plan sequential-runtime-plan) cycle)
  (let ((ready-spaces 0)
        (ready-participants 0))
    (loop for space across (%cycle-spaces cycle) while space do
      (multiple-value-bind (status reason) (reclaim-space space cycle)
        (unless (eq status :ready)
          (%cancel-ready plan cycle ready-spaces ready-participants)
          (return-from %prepare-plan-reclamation
            (values :failed (or reason :preflight-failed))))
        (incf ready-spaces)))
    (dolist (participant (%plan-movement-participants plan))
      (multiple-value-bind (status reason)
          (prepare-movement-participant participant cycle)
        (unless (eq status :ready)
          (%cancel-ready plan cycle ready-spaces ready-participants)
          (return-from %prepare-plan-reclamation
            (values :failed (or reason :preflight-failed))))
        (incf ready-participants)))
    (values :complete nil)))

(defmethod %finish-plan-reclamation
    ((plan sequential-runtime-plan) cycle)
  (dolist (participant (%plan-movement-participants plan))
    (finish-movement-participant participant cycle))
  (loop for space across (%cycle-spaces cycle) while space do
    (finish-space space cycle))
  (values :complete nil))

(defun %commit-cycle-finalizers (cycle)
  (let ((registry (%plan-registry (%cycle-plan cycle))))
    (dotimes (index (%finalizer-count cycle))
      (let ((token (aref (%finalizer-token cycle) index))
            (original (aref (%finalizer-original cycle) index))
            (corrected (aref (%finalizer-corrected cycle) index)))
        (if (aref (%finalizer-candidate-p cycle) index)
            (freeze-finalizer-candidate registry token original corrected)
            (unless (eq :corrected (correct-finalizer-referent registry token original corrected))
              (return-from %commit-cycle-finalizers (values :failed :post-publication-failure)))))))
  (values :complete nil))
(defun %publish-cycle-finalizers (cycle)
  (publish-pending-finalizers (%plan-registry (%cycle-plan cycle)))
  (let ((candidates 0))
    (dotimes (index (%finalizer-count cycle))
      (when (aref (%finalizer-candidate-p cycle) index) (incf candidates)))
    (%cycle-counter-incf cycle :finalizers-enqueued candidates))
  (values :complete nil))

(defgeneric %commit-plan-cycle (plan cycle))
(defmethod %commit-plan-cycle ((plan sequential-runtime-plan) cycle)
  (multiple-value-bind (status reason) (%commit-cycle-finalizers cycle)
    (unless (eq status :complete) (return-from %commit-plan-cycle (values status reason))))
  (multiple-value-bind (status reason) (%check-or-commit-conditionals cycle :commit)
    (unless (eq status :complete) (return-from %commit-plan-cycle (values status reason))))
  (%cycle-counter-incf cycle :weak-corrections (%conditional-count cycle))
  (multiple-value-bind (status reason) (%finish-plan-reclamation plan cycle)
    (unless (eq status :complete)
      (return-from %commit-plan-cycle (values status (or reason :post-publication-failure)))))
  (%publish-cycle-finalizers cycle))
(defun %commit-cycle (cycle)
  (setf (%cycle-phase cycle) :reclaim/correct (%cycle-commit-started-p cycle) t)
  (%commit-plan-cycle (%cycle-plan cycle) cycle))

(defun %release-cycle-stop (cycle expected)
  (let ((result (release-safepoint (%plan-coordinator (%cycle-plan cycle))
                                   (%cycle-stop-token cycle))))
    (unless (eq result expected)
      (setf (%cycle-retained-p cycle) t
            (%cycle-retained-reason cycle) :fatal-invariant)
      (return-from %release-cycle-stop nil))
    (setf (%cycle-stop-token cycle) nil
          (%cycle-coverage cycle) nil)
    t))

(defun %cycle-failure (cycle reason)
  (let ((plan (%cycle-plan cycle)))
    (setf (%cycle-retained-reason cycle) reason)
    (if (or (%cycle-forwarding-published-p cycle)
            (%cycle-commit-started-p cycle))
        (progn
          ;; Source/destination or commit state is externally visible.  Keep
          ;; the covering stop and reject every later entry.
          (setf (%cycle-retained-p cycle) t
                (%plan-retained-cycle plan) cycle
                (%plan-state plan) :retained)
          (values :retained reason))
        (progn
          (%cancel-plan-preflight plan cycle)
          (when (%cycle-stop-token cycle)
            (unless (%release-cycle-stop cycle :released)
              (setf (%plan-retained-cycle plan) cycle
                    (%plan-state plan) :retained)
              (return-from %cycle-failure
                (values :retained :fatal-invariant))))
          (setf (%plan-state plan) :open)
          (values :retained reason)))))

(defun %retain-unknown-cycle (cycle)
  ;; No receipt establishes that an unknown callback exit was effect-free.
  ;; Keep the covering stop and all component ownership for inspection.
  (let ((plan (%cycle-plan cycle)))
    (setf (%cycle-retained-p cycle) t
          (%cycle-retained-reason cycle)
          (if (or (%cycle-forwarding-published-p cycle)
                  (%cycle-commit-started-p cycle))
              :post-publication-failure :fatal-invariant)
          (%plan-retained-cycle plan) cycle (%plan-state plan) :retained))
  (values :retained (%cycle-retained-reason cycle)))

(defun %establish-precise-liveness (plan cycle &optional (stage-conditionals-p t))
  ;; Precise collectors bind the same driver without relabeling coarse queries.
  (setf (%cycle-phase cycle) :roots)
  (with-root-snapshot (%plan-root-client plan) (%cycle-coverage cycle)
                      cycle)
  (multiple-value-bind (status reason)
      (%trace-plan-additional-roots plan cycle)
    (unless (eq status :complete)
      (return-from %establish-precise-liveness (values :failed reason))))
  (multiple-value-bind (status reason) (%drain-strong-work cycle)
    (unless (eq status :complete)
      (return-from %establish-precise-liveness (values :failed reason))))
  (setf (%cycle-phase cycle) :weak-closure)
  (multiple-value-bind (status reason) (%ephemeron-closure cycle)
    (unless (eq status :complete)
      (return-from %establish-precise-liveness (values :failed reason))))
  (setf (%cycle-phase cycle) :finalizer-retention)
  (multiple-value-bind (status reason) (%stage-finalizers-and-retain cycle)
    (unless (eq status :complete)
      (return-from %establish-precise-liveness (values :failed reason))))
  (multiple-value-bind (status reason) (%revalidate-finalizers cycle)
    (unless (eq status :complete)
      (return-from %establish-precise-liveness (values :failed reason))))
  (when stage-conditionals-p
    (multiple-value-bind (status reason) (%stage-all-conditionals cycle)
      (unless (eq status :complete)
        (return-from %establish-precise-liveness (values :failed reason))))
    ;; A sliding binding stages once after its complete destination map exists.
    (multiple-value-bind (status reason)
        (%check-or-commit-conditionals cycle :validate)
      (unless (eq status :complete)
        (return-from %establish-precise-liveness (values :failed reason)))))
  (values :complete nil))

(defmethod %establish-plan-liveness ((plan sequential-runtime-plan) cycle)
  (%establish-precise-liveness plan cycle))

(defun %execute-cycle (cycle)
  (let* ((plan (%cycle-plan cycle))
         (coordinator (%plan-coordinator plan)))
    (multiple-value-bind (token rejection)
        (request-safepoint coordinator (%plan-stop-scope plan cycle)
                           :collection)
      (when rejection
        (setf (%plan-state plan) :open)
        (return-from %execute-cycle
          (values :rejected (case rejection
                             (:busy :collection-busy)
                             (otherwise :preflight-failed)))))
      (setf (%cycle-stop-token cycle) token)
      (multiple-value-bind (same-token coverage await-failure)
          (await-safepoint coordinator token)
        (unless (eq same-token token)
          (setf (%cycle-retained-p cycle) t
                (%cycle-retained-reason cycle) :fatal-invariant
                (%plan-state plan) :retained)
          (return-from %execute-cycle (values :retained :fatal-invariant)))
        (when await-failure
          (unless (%release-cycle-stop cycle :cancelled)
            (setf (%plan-state plan) :retained)
            (return-from %execute-cycle (values :retained :fatal-invariant)))
          (setf (%plan-state plan) :open)
          (return-from %execute-cycle (values :retained :coverage-failed)))
        (setf (%cycle-coverage cycle) coverage)))
    ;; All fallible phases below run with complete coverage.
    (unwind-protect
      (handler-case
        (progn
          (multiple-value-bind (status reason)
              (%prepare-cycle-spaces plan cycle)
            (unless (eq status :complete)
              (return-from %execute-cycle (%cycle-failure cycle reason))))
          (begin-trace-context cycle (%cycle-scope cycle)
                               (%plan-trace-capacity plan))
          (multiple-value-bind (status reason) (%establish-plan-liveness plan cycle)
            (unless (eq status :complete)
              (return-from %execute-cycle (%cycle-failure cycle reason))))
          ;; No claim, reservation or active work item may survive into
          ;; reclamation: "Finish returns complete only after quiescence, else
          ;; the first failure reason."  The context's own termination check is
          ;; the evidence, not the individual drain statuses.
          (multiple-value-bind (status reason)
              (finish-trace-context (%cycle-trace cycle))
            (unless (eq status :complete)
              (return-from %execute-cycle
                (%cycle-failure cycle (or reason :fatal-invariant)))))
          (multiple-value-bind (status reason) (%prepare-plan-reclamation plan cycle)
            (unless (eq status :complete)
              (return-from %execute-cycle (%cycle-failure cycle reason))))
          (multiple-value-bind (status reason) (%commit-cycle cycle)
            (unless (eq status :complete)
              (return-from %execute-cycle (%cycle-failure cycle reason))))
          (multiple-value-bind (status reason) (%invoke-plan-publication plan cycle)
            (unless (eq status :complete)
              (return-from %execute-cycle (%cycle-failure cycle reason))))
          (setf (%cycle-phase cycle) :release)
          (unless (%release-cycle-stop cycle :released)
            (setf (%plan-state plan) :retained
                  (%plan-retained-cycle plan) cycle)
            (return-from %execute-cycle (values :retained :fatal-invariant)))
          (setf (%plan-state plan) :open)
          (values :complete :complete))
        (error (condition)
          (%retain-unknown-cycle cycle)
          (when (%plan-preserve-cycle-error-p plan) (error condition))
          (values :retained (%cycle-retained-reason cycle))))
      ;; ERROR is only one possible nonlocal exit. THROW and outer returns
      ;; must retain the same ownership while preserving their original exit.
      ;; Known failure and success paths already settle the plan state.
      (when (eq (%plan-state plan) :collecting) (%retain-unknown-cycle cycle)))))

(defgeneric %plan-checkpoint-request-supported-p (plan algorithm))
(defmethod %plan-checkpoint-request-supported-p ((plan sequential-runtime-plan) algorithm)
  (declare (ignore plan algorithm)) nil)

(defun %validate-collection-entry (configuration scope cause record algorithm checkpoint)
  (let* ((plan (%configuration-runtime-plan configuration))
         (selected (or algorithm (%plan-default-algorithm plan))))
    ;; The cycle owns a public invocation while live publication permits drain.
    ;; Keep ordinary mutator admission OPEN until those earlier writers finish.
    (when (eq :entering (slot-value (%plan-cycle plan) 'phase))
      (%runtime-reject :collection-busy))
    (unless (eq (cycle-result-owner record) plan)
      (%runtime-reject :foreign-result-record))
    (unless (%scope-supported-p plan scope)
      (%runtime-reject :unsupported-scope))
    (unless (member selected (%plan-algorithms plan) :test #'eq)
      (%runtime-reject :unsupported-algorithm))
    (unless (or (null checkpoint) (eq checkpoint t))
      (%runtime-reject :invalid-checkpoint-request))
    (when (and checkpoint (not (eq t (%plan-checkpoint-request-supported-p plan selected))))
      (%runtime-reject :unsupported-checkpoint-request))
    (unless (cycle-cause-known-p plan cause)
      (%runtime-reject :unsupported-cause))
    (%require-ordinary-runtime-entry plan)
    (values plan selected)))

(defmethod collect (configuration scope cause result-record &key algorithm checkpoint)
  (declare (ignore configuration scope cause result-record algorithm checkpoint))
  (%runtime-reject :foreign-result-record))

(defgeneric %collect-plan (plan configuration scope cause algorithm &key checkpoint)
  (:documentation "Execute an admitted collection through ordinary plan MOP methods.
Public argument checks precede this operation. An owner-specific around method
may acquire publication authority before the common driver reads roots or heap
interpretations; it must retain that authority on unknown exits. Return status
and reason only after every surrounding owner settles; the public entry then
updates the caller's result record once."))

(defmethod collect (configuration scope cause
                    (record sequential-cycle-result) &key algorithm checkpoint)
  (multiple-value-bind (plan selected)
      (%validate-collection-entry configuration scope cause record algorithm checkpoint)
    (let* ((cycle (%plan-cycle plan))
           (previous-phase (slot-value cycle 'phase)) (returned-p nil))
      (%require-cycle-reuse cycle)
      (%require-next-trace-generation (%cycle-trace cycle))
      ;; Freeze the invocation before surrounding plan methods, without closing
      ;; writes already admitted under the publication owner's permits. The
      ;; existing phase excludes public reentry; it grants no collection ACK.
      (setf (slot-value cycle 'configuration) configuration
            (slot-value cycle 'scope) scope (slot-value cycle 'cause) cause
            (slot-value cycle 'algorithm) selected (slot-value cycle 'checkpoint-request) checkpoint
            (slot-value cycle 'phase) :entering)
      (unwind-protect
           (multiple-value-bind (status reason)
               (%collect-plan plan configuration scope cause selected :checkpoint checkpoint)
             (setf returned-p t)
             (when (and (eq status :rejected)
                        (eq :entering (slot-value cycle 'phase)))
               (setf (slot-value cycle 'phase) previous-phase))
             (when (eq :entering (slot-value cycle 'phase))
               ;; A qualified normal return without entering the driver is not
               ;; completion. Preserve every owner acquired by its methods.
               (%retain-unknown-cycle cycle)
               (setf status :retained reason :fatal-invariant))
             (when (and (eq status :complete)
                        (or (%plan-admission-closed-p plan) (not (eq :open (%plan-state plan)))))
               ;; A normal qualified return cannot bless revoked admission.
               (%retain-unknown-cycle cycle)
               (setf status :retained reason :fatal-invariant))
             (if (eq status :rejected)
                 (reject-collection record reason)
                 (%fill-result record cycle status reason)))
        ;; Includes unknown exits before the inner driver began. Never reset
        ;; an entered owner to OPEN merely because it returned no stop token.
        (when (or (not returned-p) (eq :admitting (%plan-state plan)))
          (%retain-unknown-cycle cycle))))))

(defmethod %collect-plan ((plan sequential-runtime-plan) configuration scope cause
                         selected &key checkpoint)
  ;; Admission changes private owner state only after every public rejection
  ;; above.  The caller record remains untouched until a terminal boundary.
  (let ((cycle (%plan-cycle plan)))
      (%require-cycle-reuse cycle)
      (%require-next-trace-generation (%cycle-trace cycle))
      (unless (and (eq :open (slot-value plan 'state))
                   (eq :entering (slot-value cycle 'phase))
                   (eq configuration (slot-value cycle 'configuration))
                   (eq scope (slot-value cycle 'scope)) (eq cause (slot-value cycle 'cause))
                   (eq selected (slot-value cycle 'algorithm))
                   (eq checkpoint (slot-value cycle 'checkpoint-request)))
        (%runtime-reject :collection-request-changed))
      ;; The outer owner has now acknowledged its earlier permit drain.
      (setf (slot-value plan 'state) :admitting)
      (let ((begun-p nil))
        (unwind-protect
             (progn
               (let ((refusal (%select-cycle-spaces cycle scope)))
                 (when refusal (return-from %collect-plan (values :rejected refusal))))
               ;; The callback may revoke admission. The existing guard checks
               ;; the state still owned here, coordinator admission and pins.
               (let ((refusal (%ordinary-runtime-entry-refusal plan :admitting)))
                 (when refusal (return-from %collect-plan (values :rejected refusal))))
               (let ((refusal (%plan-allocation-admission-refusal plan cycle scope)))
                 (when refusal (return-from %collect-plan (values :rejected refusal))))
               (let ((refusal (%ordinary-runtime-entry-refusal plan :admitting)))
                 (when refusal (return-from %collect-plan (values :rejected refusal))))
               (%begin-cycle cycle configuration scope cause selected checkpoint)
               (setf (%plan-state plan) :collecting begun-p t)
               (%execute-cycle cycle))
          (when (and (not begun-p) (eq (%plan-state plan) :admitting))
            (setf (%plan-state plan) :open))))))

(defmethod automatic-collect (configuration scope cause)
  (let ((plan (%configuration-runtime-plan configuration)))
    (handler-case
        (let* ((record (%plan-automatic-result plan))
               (result (collect configuration scope cause record)))
          (values (cycle-result-status result) (cycle-result-reason result)))
      (runtime-rejection (condition)
        (values :rejected (runtime-rejection-reason condition))))))


(defun %configuration-has-allocated-objects-p (plan)
  (block present
    (dolist (space (%plan-spaces plan) nil)
      (metadata-map-present
       (%space-object-start-map space) (%space-range space)
       (lambda (key value)
         (declare (ignore key value))
         (return-from present t))))))

(defun %close-configuration-runtime (configuration)
  "Preflight and atomically close the fixed sequential entry routes."
  (let ((plan (%configuration-runtime-plan configuration)))
    ;; FATAL is not a recoverable retained movement/image obligation. Reject
    ;; this post-fatal entry before the caller changes shutdown state. Existing
    ;; fatal closure, roots, pins and acquisition ownership remain untouched.
    (when (eq (%plan-state plan) :fatal)
      (%runtime-reject :fatal-invariant))
    (unless (member (%plan-state plan) '(:open :retained) :test #'eq)
      (%runtime-reject :collection-busy))
    (when (eq :open (%plan-state plan)) (%require-ordinary-runtime-entry plan))
    (when (plusp (%plan-active-context-count plan))
      (%runtime-reject :active-mutator-contexts))
    (when (and (eq :open (%plan-state plan))
               (not (%plan-raw-allocations-idle-p plan)))
      (%runtime-reject :allocation-busy))
    (when (and (eq (%plan-state plan) :open)
               (%configuration-has-allocated-objects-p plan))
      (%runtime-reject :reachable-objects-not-discharged))
    (unless (eq (%plan-state plan) :retained)
      (setf (%plan-state plan) :closing))
    (values)))

(defun %drain-configuration-runtime (configuration)
  (let ((plan (%configuration-runtime-plan configuration)))
    (cond ((eq (%plan-state plan) :fatal)
           (%runtime-reject :fatal-invariant))
          ((eq (%plan-state plan) :retained)
           (values :retained
                   (or (%cycle-retained-reason (%plan-retained-cycle plan))
                       :fatal-invariant)))
          ((plusp (%plan-active-context-count plan))
           (values :retained :active-mutator-contexts))
          (t
           (setf (%plan-state plan) :closed)
           (values :complete nil)))))
