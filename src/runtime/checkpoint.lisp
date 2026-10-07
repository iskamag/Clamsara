;;;; Collector checkpoint lifetime. Settled admission carries real idle state;
;;;; it does not implement resumable marking or private run-ahead.
(in-package #:clamsara)

(defclass checkpoint-root-visitor (traversal-visitor)
  ((plan :initarg :plan :reader %checkpoint-root-plan)
   (model :initarg :model :reader %checkpoint-root-model)
   (client :initarg :client :reader %checkpoint-root-client)
   (valid-p :initform nil :accessor %checkpoint-root-valid-p)))

(defstruct (collector-checkpoint-lease
             (:constructor %make-collector-checkpoint-lease
                 (owner mode actors actions coverages pins root-visitor)))
  (owner nil :read-only t) (mode nil :read-only t)
  actors actions coverages pins (root-visitor nil :read-only t)
  (state :live) (active-call-p nil))

(defun %live-checkpoint-p (plan lease)
  (and (collector-checkpoint-lease-p lease)
       (eq plan (collector-checkpoint-lease-owner lease))
       (eq :live (collector-checkpoint-lease-state lease))
       (eq lease (%plan-checkpoint-lease plan))
       (eq :checkpoint (%plan-state plan))))

(defun %checkpoint-actor-index (lease actor)
  (position actor (collector-checkpoint-lease-actors lease) :test #'eq))

(defun %checkpoint-entry-idle-p (plan)
  (and (eql 0 (%plan-barrier-pin-count plan))
       ;; :SETTLED carries the entire fixed profile, including allocator
       ;; state. A raw receipt is an active owner even before a context has
       ;; published an authoritative start. This is not a logical checkpoint
       ;; mark or a requirement on future independently retained local views.
       (%plan-raw-allocations-idle-p plan)
       (let ((context (%plan-contexts plan))
             (count (%plan-active-context-count plan)))
         (and (typep count 'fixnum) (<= 0 count)
              (loop repeat count
                    always (and (typep context 'sequential-execution-context)
                                (eq plan (%context-plan context))
                                (eq :bound (%context-state context))
                                (eq :idle (%context-barrier-state context))
                                (eql 0 (%context-finalizer-depth context))
                                (progn (setf context (%context-next context)) t))
                    finally (return (null context)))))))

(defmethod checkpoint-actors-admitted-p
    ((coordinator simulator-coordinator) (plan sequential-runtime-plan) actors)
  ;; This is the binding for the serialized profile: no separate workers run.
  ;; The supplied frozen vector defines membership. Existing context claims
  ;; must be included, and every supplied identity must name such a claim.
  (unless (and (eq coordinator (%plan-coordinator plan))
               (eq (%plan-configuration plan)
                   (simulator-coordinator-configuration coordinator))
               (not (simulator-coordinator-retired-p coordinator))
               (%checkpoint-entry-idle-p plan))
    (return-from checkpoint-actors-admitted-p (values nil :collector-busy)))
  (dotimes (index (length actors))
    (unless (loop for context = (%plan-contexts plan) then (%context-next context)
                  while context
                  thereis (eq (aref actors index) (%context-execution context)))
      (return-from checkpoint-actors-admitted-p (values nil :foreign-actor))))
  (loop for context = (%plan-contexts plan) then (%context-next context)
        while context
        unless (position (%context-execution context) actors :test #'eq)
          do (return-from checkpoint-actors-admitted-p
               (values nil :incomplete-actors)))
  (values t nil))

(defmethod checkpoint-actor-gated-p ((plan sequential-runtime-plan) actor)
  (let ((lease (%plan-checkpoint-lease plan)))
    (and (%live-checkpoint-p plan lease)
         (not (null (%checkpoint-actor-index lease actor))))))

(defmethod begin-collector-checkpoint ((plan t) mode actors)
  (declare (ignore plan mode actors)) (values nil :unsupported-mode))

(defmethod begin-collector-checkpoint ((plan sequential-runtime-plan) mode actors)
  (unless (and (eq mode :settled) (%settled-checkpoint-supported-p plan))
    (return-from begin-collector-checkpoint (values nil :unsupported-mode)))
  (unless (and (not (%plan-admission-closed-p plan))
               (eq :open (%plan-state plan))
               (null (%plan-checkpoint-lease plan))
               (collector-execution-admitted-p (%plan-coordinator plan) plan)
               (%checkpoint-entry-idle-p plan))
    (return-from begin-collector-checkpoint (values nil :collector-busy)))
  (unless (typep actors 'simple-vector)
    (return-from begin-collector-checkpoint (values nil :foreign-actor)))
  (dotimes (index (length actors))
    (dotimes (prior index)
      (when (eq (aref actors index) (aref actors prior))
        (return-from begin-collector-checkpoint (values nil :foreign-actor)))))
  (multiple-value-bind (admitted reason)
      (checkpoint-actors-admitted-p (%plan-coordinator plan) plan actors)
    (unless (and admitted (null reason))
      (return-from begin-collector-checkpoint
        (values nil (or reason :incomplete-actors)))))
  (unless (%settled-checkpoint-state-valid-p plan)
    (return-from begin-collector-checkpoint (values nil :collector-busy)))
  ;; Cold storage is finite in the frozen membership size. No driver backing
  ;; or stopped-path reserve is obtained here. Publication is one serialized
  ;; host admission transaction; native binding requires its actual guard.
  (handler-case
      (let* ((count (length actors))
             (lease (%make-collector-checkpoint-lease
                     plan mode (copy-seq actors)
                     (make-array count :initial-element nil)
                     (make-array count :initial-element nil)
                     (make-array count :initial-element nil)
                     (make-instance 'checkpoint-root-visitor :plan plan
                                    :model (configuration-object-model
                                            (%plan-configuration plan))
                                    :client (%plan-root-client plan)))))
        (setf (%plan-checkpoint-restored-p plan) nil
              (%plan-checkpoint-lease plan) lease
              (%plan-state plan) :checkpoint)
        (values lease nil))
    (storage-condition () (values nil :insufficient-reserve))))

(defmethod prepare-checkpoint-actor ((plan t) lease actor coverage)
  (declare (ignore plan lease actor coverage))
  (values :rejected :invalid-checkpoint))

(defun %checkpoint-closed-failure (plan)
  (setf (%plan-state plan) :fatal)
  (fatal-diagnostic (%plan-diagnostics plan) :checkpoint-invariant))

(defmethod visit-root-location ((visitor checkpoint-root-visitor) root-client location)
  (unless (and (eq root-client (%checkpoint-root-client visitor))
               (eq :exact (root-location-kind root-client location))
               (object-model-checkpoint-root-valid-p
                (%checkpoint-root-model visitor) (load-root root-client location)))
    (setf (%checkpoint-root-valid-p visitor) nil))
  (values))
(defmethod visit-root-snapshot ((visitor checkpoint-root-visitor) snapshot)
  (map-root-locations snapshot visitor)
  (values))
(defun %checkpoint-roots-valid-p (plan lease coverage)
  ;; Begin provisions one validation owner. Prepare's active-call guard keeps
  ;; nested public entry from resetting its outer receipt or acquiring a pin.
  (let ((visitor (collector-checkpoint-lease-root-visitor lease)))
    (unless (and (typep visitor 'checkpoint-root-visitor)
                 (eq plan (%checkpoint-root-plan visitor))
                 (eq (%plan-root-client plan) (%checkpoint-root-client visitor))
                 (eq (configuration-object-model (%plan-configuration plan))
                     (%checkpoint-root-model visitor)))
      (return-from %checkpoint-roots-valid-p nil))
    (setf (%checkpoint-root-valid-p visitor) t)
    (with-root-snapshot (%checkpoint-root-client visitor) coverage visitor)
    (%checkpoint-root-valid-p visitor)))

(defmethod prepare-checkpoint-actor
    ((plan sequential-runtime-plan) lease actor coverage)
  (unless (and (not (%plan-admission-closed-p plan))
               (%live-checkpoint-p plan lease)
               (not (collector-checkpoint-lease-active-call-p lease)))
    (return-from prepare-checkpoint-actor (values :rejected :invalid-checkpoint)))
  (let ((index (%checkpoint-actor-index lease actor)))
    (unless index
      (return-from prepare-checkpoint-actor (values :rejected :invalid-checkpoint)))
    (let ((actions (collector-checkpoint-lease-actions lease)))
      (case (aref actions index)
        (:park
         (return-from prepare-checkpoint-actor
           (if (eq coverage (aref (collector-checkpoint-lease-coverages lease) index))
               (values :park nil) (values :rejected :invalid-checkpoint))))
        ((:rejected :consumed)
         (return-from prepare-checkpoint-actor (values :rejected :invalid-checkpoint))))
      (let ((completed-p nil))
        (setf (collector-checkpoint-lease-active-call-p lease) t)
        (unwind-protect
             (multiple-value-bind (pin reason)
                 (retain-checkpoint-actor-coverage
                  (%plan-coordinator plan) plan actor coverage)
               ;; A contradictory host result is fatal, but its acquired
               ;; ownership must remain discoverable rather than be lost.
               (when pin
                 (setf (aref (collector-checkpoint-lease-pins lease) index) pin
                       (aref (collector-checkpoint-lease-coverages lease) index) coverage))
               (cond ((and pin (null reason))
                      (if (%checkpoint-roots-valid-p plan lease coverage)
                          (progn (setf (aref actions index) :park completed-p t)
                                 (values :park nil))
                          (progn (setf (aref actions index) :rejected completed-p t)
                                 (values :rejected :foreign-movable-root))))
                     (pin (setf completed-p t) (%checkpoint-closed-failure plan))
                     (t (setf (aref actions index) :rejected completed-p t)
                        (values :rejected (or reason :incomplete-coverage)))))
          (setf (collector-checkpoint-lease-active-call-p lease) nil)
          (unless completed-p (%checkpoint-closed-failure plan)))))))

(defmethod map-checkpoint-ranges ((plan t) lease actor visit)
  (declare (ignore plan lease actor visit)) (values nil :invalid-checkpoint))
(defmethod map-checkpoint-ranges
    ((plan sequential-runtime-plan) lease actor visit)
  (declare (ignore visit))
  ;; Every admitted settled actor parks. No empty private traversal is invented
  ;; to make a held live heap appear to support private run-ahead.
  (unless (%live-checkpoint-p plan lease)
    (return-from map-checkpoint-ranges (values nil :invalid-checkpoint)))
  (values nil :invalid-checkpoint))

(defmethod end-collector-checkpoint ((plan sequential-runtime-plan) lease)
  (unless (and (collector-checkpoint-lease-p lease)
               (eq plan (collector-checkpoint-lease-owner lease)))
    (%runtime-reject :invalid-checkpoint))
  (when (eq :ended (collector-checkpoint-lease-state lease))
    (return-from end-collector-checkpoint (values)))
  (unless (and (%live-checkpoint-p plan lease)
               (not (collector-checkpoint-lease-active-call-p lease)))
    (%runtime-reject :invalid-checkpoint))
  ;; Reverse acquisition order. Coverage remains held if a release fails; the
  ;; plan closes instead of proceeding with a partially released owner set.
  (let ((pins (collector-checkpoint-lease-pins lease)) (completed-p nil))
    (setf (collector-checkpoint-lease-active-call-p lease) t)
    (unwind-protect
         (progn
           (loop for index downfrom (1- (length pins)) to 0
                 for pin = (aref pins index)
                 when pin
                   do (multiple-value-bind (released reason)
                          (release-checkpoint-actor-coverage (%plan-coordinator plan) pin)
                        (unless (and released (null reason))
                          (%checkpoint-closed-failure plan))
                        (setf (aref pins index) nil)))
           (fill (collector-checkpoint-lease-actors lease) nil)
           (fill (collector-checkpoint-lease-actions lease) nil)
           (fill (collector-checkpoint-lease-coverages lease) nil)
           (setf (%checkpoint-root-valid-p
                  (collector-checkpoint-lease-root-visitor lease)) nil)
           (setf (collector-checkpoint-lease-state lease) :ended
                 (%plan-checkpoint-lease plan) nil
                 (%plan-state plan) :open
                 completed-p t))
      (setf (collector-checkpoint-lease-active-call-p lease) nil)
      (unless completed-p (%checkpoint-closed-failure plan))))
  ;; This only releases the collector pin. The host dispatch/root stop remains
  ;; held and is released separately after sealing or safe abort cleanup.
  (values))

(defun copy-checkpoint-actor (plan lease actor coverage visit)
  (multiple-value-bind (action reason)
      (prepare-checkpoint-actor plan lease actor coverage)
    (cond (reason (values :rejected reason))
          ((eq action :park) (values :park nil))
          ((eq action :private)
           (multiple-value-bind (complete why)
               (map-checkpoint-ranges plan lease actor visit)
             (if (and complete (null why)) (values :private nil)
                 (values :rejected (or why :capture-failed)))))
          (t (values :rejected :invalid-checkpoint)))))

(defmethod restore-collector-checkpoint ((plan t) mode)
  (declare (ignore plan mode)) (values nil :restore-failed))
(defmethod restore-collector-checkpoint ((plan sequential-runtime-plan) mode)
  ;; The caller has installed image pages, rebound non-image machinery to NIL
  ;; and holds the external dispatch gate. Do not reinterpret a source lease
  ;; as a restart token or release its live coverage under a purported restore.
  ;; Restored provider owners validate their selected roots using the model
  ;; root entry under fresh coverage before the one global activation barrier.
  (when (or (%plan-admission-closed-p plan)
            (%plan-checkpoint-lease plan)
            (not (member (%plan-state plan) '(:open :checkpoint :checkpoint-inactive))))
    (return-from restore-collector-checkpoint (values nil :restore-failed)))
  (setf (%plan-state plan) :checkpoint-inactive
        (%plan-checkpoint-restored-p plan) nil)
  (unless (and (eq mode :settled)
               (%settled-checkpoint-supported-p plan)
               (%checkpoint-entry-idle-p plan)
               (%settled-checkpoint-state-valid-p plan))
    (return-from restore-collector-checkpoint (values nil :restore-failed)))
  (setf (%plan-checkpoint-restored-p plan) t)
  (values t nil))

(defmethod activate-collector-checkpoint ((plan sequential-runtime-plan))
  (unless (and (not (%plan-admission-closed-p plan))
               (eq :checkpoint-inactive (%plan-state plan))
               (%plan-checkpoint-restored-p plan)
               (null (%plan-checkpoint-lease plan))
               (%checkpoint-entry-idle-p plan)
               (%settled-checkpoint-state-valid-p plan))
    (return-from activate-collector-checkpoint (values nil :restore-failed)))
  ;; Called by the one host barrier after every participant's validation. This
  ;; owner publication does not enable scheduler dispatch or image page faults.
  (setf (%plan-checkpoint-restored-p plan) nil (%plan-state plan) :open)
  (values t nil))
