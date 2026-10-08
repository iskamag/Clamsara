;;;; Required local MGC publication: one cold owner, the existing view cohort.
(in-package #:clamsara)

(defclass required-nursery-publication (cycle-publication)
  ((capture :initarg :capture :reader %required-publication-capture)))
(defclass required-retained-nursery-capture (retained-nursery-capture)
  ((publication :reader %required-capture-publication)))
(defclass required-retained-view-plan-mixin (retained-view-plan-mixin) ())
(defclass required-retained-view-reference-plan
    (required-retained-view-plan-mixin claimore-reference-plan) ())
(defclass required-retained-view-sliding-plan
    (required-retained-view-plan-mixin claimore-sliding-plan) ())

(defun make-required-retained-nursery-capture (space &rest bounds)
  "Cold provision the existing view cohort plus one required-publication owner.
Payload copies are separately provisioned by that cohort; this binding adds no
per-object arrays. Capture, selection and collection require serialized control."
  (let ((capture (apply #'make-retained-nursery-capture space bounds)))
    (change-class capture 'required-retained-nursery-capture)
    (setf (slot-value capture 'publication)
          (make-instance 'required-nursery-publication :capture capture))
    capture))
(defmethod component-dependencies ((capture required-retained-nursery-capture))
  (append (call-next-method) (list (%required-capture-publication capture))))

(defmethod bind-retained-nursery-capture
    ((plan claimore-reference-plan) (capture required-retained-nursery-capture))
  (%require-retained-nursery-binding plan capture)
  (unless (or (eq (class-of plan) (find-class 'claimore-reference-plan))
              (eq (class-of plan) (find-class 'claimore-sliding-plan)))
    (%runtime-reject :retained-view-plan-composition-required))
  (change-class plan (if (typep plan 'claimore-sliding-plan)
                        'required-retained-view-sliding-plan
                        'required-retained-view-reference-plan)
                :retained-capture capture))

(defmethod %retained-capture-selection-admitted-p
    ((capture required-retained-nursery-capture))
  (member (slot-value (%required-capture-publication capture) 'phase)
          '(:idle :acknowledged) :test #'eq))
(defmethod %retained-capture-completion-state
    ((capture required-retained-nursery-capture)) :captured)
(defmethod %plan-preserve-cycle-error-p
    ((plan required-retained-view-plan-mixin)) t)
(defmethod %plan-publication-obligation
    ((plan required-retained-view-plan-mixin) cycle)
  (when (and (%cycle-checkpoint-request-p cycle) (eq :mgc (%cycle-algorithm cycle)))
    (%required-capture-publication (%plan-retained-capture plan))))
(defmethod %plan-retained-view ((plan required-retained-view-plan-mixin))
  (let ((owner (%required-capture-publication (%plan-retained-capture plan))))
    (or (slot-value owner 'candidate) (call-next-method))))

(defmethod %collect-plan :around
    ((plan required-retained-view-plan-mixin) configuration scope cause algorithm &key checkpoint)
  (if (not (and checkpoint (eq algorithm :mgc)))
      (call-next-method)
      (let* ((capture (%plan-retained-capture plan))
             (owner (%required-capture-publication capture))
             (view (aref (%retained-capture-views capture)
                         (%retained-capture-selected capture)))
             (cycle (%plan-cycle plan))
             (returned-p nil))
        ;; Freeze the selection/ticket before any collector callback. Existing
        ;; view/source/root/staging preflight still decides physical admission.
        (unless (and (%retained-capture-selection-admitted-p capture)
                     (eq :empty (%retained-state view))
                     (< (%retained-view-generation view) most-positive-fixnum))
          (return-from %collect-plan (values :rejected :collection-busy)))
        (setf (slot-value owner 'cycle) cycle
              (slot-value owner 'candidate) view
              (slot-value owner 'ticket) (1+ (%retained-view-generation view))
              (slot-value owner 'reason) nil
              (slot-value owner 'phase) :armed)
        (unwind-protect
             (multiple-value-prog1 (call-next-method) (setf returned-p t))
          (cond
            ((or (%cycle-retained-p cycle) (%cycle-stop-token cycle)
                 (%cycle-coverage cycle) (not returned-p))
             ;; Request/await errors lie outside the default driver's inner
             ;; handler too. Never reinterpret them as a clean refusal.
             (unless returned-p (%retain-unknown-cycle cycle))
             (unless (eq (slot-value owner 'phase) :acknowledged)
               (setf (slot-value owner 'phase) :retained)))
            ((not (eq (slot-value owner 'phase) :acknowledged))
             ;; A known precommit refusal released its actual stop. Only this
             ;; no-effect path may make the unprepared candidate reusable.
             (setf (slot-value owner 'cycle) nil
                   (slot-value owner 'candidate) nil
                   (slot-value owner 'ticket) nil
                   (slot-value owner 'phase) :idle)))))))

(defmethod %capture-plan-retained-view
    ((plan required-retained-view-plan-mixin) cycle)
  ;; Required capture belongs to the whole publication hook, not the optional
  ;; FINISH :AFTER method. No duplicate physical copy is made here.
  (declare (ignore plan cycle)) (values))

(defmethod %cancel-plan-preflight :after
    ((plan required-retained-view-plan-mixin) cycle)
  ;; PREPARED is set only after the complete inner common preflight succeeds.
  ;; A later qualified refusal therefore owns every declared ready participant
  ;; and selected space. Cancel those exact owners before making the private
  ;; candidate empty. No payload copy exists before commit; burn its ticket.
  (when (and (%cycle-checkpoint-request-p cycle) (eq :mgc (%cycle-algorithm cycle))
             (not (%cycle-commit-started-p cycle)))
    (let* ((owner (%required-capture-publication (%plan-retained-capture plan)))
           (view (slot-value owner 'candidate)))
      (when (and (eq (slot-value owner 'cycle) cycle)
                 (eq (slot-value owner 'phase) :armed)
                 view (eq (%retained-state view) :prepared)
                 (eql (%retained-view-generation view) (slot-value owner 'ticket)))
        (%cancel-ready plan cycle
                       (loop for space across (%cycle-spaces cycle)
                             while space count space)
                       (length (%plan-movement-participants plan)))
        (setf (%retained-state view) :empty))))
  (values))

(defgeneric capture-required-retained-nursery-view (publication cycle)
  (:documentation "Capture this cycle's frozen candidate under its actual stop.
Return exact candidate, ticket, status, reason. All qualifiers remain covered
by the driver; no consumer/adoption may enter until its final acknowledgement."))
(defmethod capture-required-retained-nursery-view
    ((owner required-nursery-publication) cycle)
  (let* ((view (slot-value owner 'candidate))
         (plan (%cycle-plan cycle))
         (query (%mgc-query plan)))
    (unless (and (eq (slot-value owner 'cycle) cycle)
                 (eq (slot-value owner 'phase) :armed)
                 (%cycle-stop-token cycle) (%cycle-coverage cycle)
                 (%cycle-commit-started-p cycle)
                 (eq (%mgc-cycle query) cycle) (%mgc-ready-p query)
                 (eq (%retained-space (%retained-source view)) (%mgc-space query))
                 (eq (%retained-model (%retained-source view))
                     (configuration-object-model (%plan-configuration plan)))
                 (eq (%retained-root-client (%retained-roots view)) (%plan-root-client plan))
                 (eq (%retained-state view) :prepared)
                 (eql (%retained-view-generation view) (slot-value owner 'ticket)))
      (return-from capture-required-retained-nursery-view
        (values nil nil :failed :publication-source-mismatch)))
    (capture-retained-nursery-view view (%cycle-coverage cycle))))
(defmethod %acknowledge-plan-publication
    ((plan required-retained-view-plan-mixin) cycle)
  (if (not (and (%cycle-checkpoint-request-p cycle) (eq :mgc (%cycle-algorithm cycle))))
      (call-next-method)
      (let ((owner (%required-capture-publication (%plan-retained-capture plan))))
        (multiple-value-bind (view ticket status reason exact-p)
            (multiple-value-call #'%publication-receipt-values
              (capture-required-retained-nursery-view owner cycle))
          (unless (and exact-p
                       (eq view (slot-value owner 'candidate))
                       (eql ticket (slot-value owner 'ticket))
                       (eq status :complete) (null reason)
                       (eq (%retained-state view) :captured))
            (setf (slot-value owner 'reason) (or reason :publication-not-acknowledged))
            (return-from %acknowledge-plan-publication
              (values nil nil :failed (slot-value owner 'reason))))
          (setf (slot-value owner 'phase) :captured)
          (values view ticket :complete nil)))))
