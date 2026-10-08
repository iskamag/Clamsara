;;;; Optional Threst binding: one actual owner actor, no scheduler policy copy.
(in-package #:clamsara)

(defgeneric bind-selected-actor-root-scope (client entity roots)
  (:documentation "Cold bind the complete supported writable root scope before execution."))
(defgeneric await-selected-actor-context (client entity token roots)
  (:documentation "Return actual saved context/:COMPLETE/NIL, or NIL/:PENDING/reason.
The actor has ceased managed execution before a complete receipt. The calling
scheduler stack retains its continuation until actual restore or destruction."))
(defgeneric selected-actor-context-valid-p (client entity context roots))
(defgeneric selected-actor-execution-admitted-p (client entity))
(defgeneric selected-actor-binding-drained-p (client entity))
(defgeneric selected-owner-resume-admitted-p (coordinator entity)
  (:documentation "Certify live owner resumption after the full publication call.
A stop release alone does not grant this authority. The physical restore owner
must also validate its own saved continuation and actual execution substrate."))
(defmethod selected-owner-resume-admitted-p ((coordinator t) entity)
  (declare (ignore entity)) nil)
(defmethod selected-actor-context-valid-p ((client t) entity context roots)
  (declare (ignore entity context roots)) nil)
(defmethod selected-actor-execution-admitted-p ((client t) entity)
  (declare (ignore entity)) nil)
(defmethod selected-actor-binding-drained-p ((client t) entity)
  (declare (ignore entity)) nil)

(defclass threst-owner-root-client (simulator-root-client)
  ((binding :initform nil :accessor %owner-root-binding)))
(defun make-threst-owner-root-client (&key (provider-capacity 4) (root-capacity 32))
  (change-class (make-simulator-root-client :provider-capacity provider-capacity
                 :root-capacity root-capacity) 'threst-owner-root-client))

(defclass threst-owner-root-borrow ()
  ((binding :initarg :binding :reader %orb-binding)
   (visitor :initform nil :accessor %orb-visitor)
   (coverage :initform nil :accessor %orb-coverage)))
(defclass threst-owner-coverage ()
  ((binding :initarg :binding :reader %oc-binding)
   (token :initform nil :accessor %oc-token)
   (root-generation :initform nil :accessor %oc-root-generation)))
(defclass threst-owner-coordinator (coordinator)
  ((scheduler :initarg :scheduler :reader %oc-scheduler)
   (entity :initarg :entity :reader %oc-entity)
   (client :initarg :client :reader %oc-client)
   (roots :initarg :roots :reader %oc-roots)
   (atomics :initarg :atomics :reader %oc-atomics)
   (controller :initarg :controller :reader %oc-controller)
   (configuration :initform nil :accessor %oc-configuration)
   (selector :initarg :selector :reader %oc-selector)
   (scope :initform nil :accessor %oc-scope)
   (root-record :initform nil :accessor %oc-root-record)
   (token :initform nil :accessor %oc-current-token)
   (phase :initform :idle :accessor %oc-phase)
   (coverage :initform nil :accessor %oc-coverage-object)
   (borrow :initform nil :accessor %oc-borrow)
   (failure :initform (make-condition 'runtime-rejection :reason :fatal-invariant)
            :reader %oc-failure)))

(defun make-threst-owner-coordinator (scheduler entity roots client atomics)
  (unless (and (typep roots 'threst-owner-root-client)
               (eq :new (threst:entity-phase entity))
               (member entity (coerce (threst:scheduler-entities scheduler) 'list) :test #'eq)
               (null (%owner-root-binding roots))
               (atomic-execution-identity atomics))
    (%runtime-reject :invalid-mgc-binding))
  (let ((binding (make-instance 'threst-owner-coordinator :scheduler scheduler
                  :entity entity :roots roots :client client :atomics atomics
                  :controller (atomic-execution-identity atomics)
                  :selector (list :entities (vector (threst:entity-incarnation entity))))))
    (setf (%owner-root-binding roots) binding
          (%oc-coverage-object binding) (make-instance 'threst-owner-coverage :binding binding)
          (%oc-borrow binding) (make-instance 'threst-owner-root-borrow :binding binding))
    binding))

(defun %owner-controller-p (binding)
  (eq (%oc-controller binding) (atomic-execution-identity (%oc-atomics binding))))
(defun %selected-context-values
    (&optional context status (reason nil present-p) (extra nil extra-p) &rest ignored)
  (declare (ignore extra ignored))
  (values context status reason (and present-p (not extra-p))))
(defmethod initialize-component ((binding threst-owner-coordinator) construction)
  (let* ((capacity (simulator-root-location-capacity (%oc-roots binding)))
         (backing (make-array capacity :initial-element nil))
         (scope (make-array capacity :displaced-to backing :fill-pointer 0)))
    ;; Explicit displacement exposes the actual pointer backing to the cold
    ;; inventory. A fill-pointer header must not hide an uncharged data vector.
    (setf (%oc-configuration binding) (construction-configuration construction)
          (%oc-scope binding) scope
          (%oc-root-record binding) (threst:make-root-record :complete nil :locations scope)))
  (values))
(defmethod map-construction-auxiliary-storage ((binding threst-owner-coordinator) visitor)
  (call-next-method)
  (dolist (object (list (%oc-selector binding) (second (%oc-selector binding))
                        (%oc-scope binding) (and (%oc-scope binding) (array-displacement (%oc-scope binding)))
                        (%oc-root-record binding) (%oc-coverage-object binding)
                        (%oc-borrow binding) (%oc-failure binding)))
    (when object (funcall visitor object)))
  (values))
(defmethod validate-component ((binding threst-owner-coordinator) configuration)
  (unless (and (eq configuration (%oc-configuration binding)) (%owner-controller-p binding)
               (eq :new (threst:entity-phase (%oc-entity binding)))
               (eq :idle (%oc-phase binding))
               (eq binding (%plan-coordinator (configuration-plan configuration))))
    (%runtime-reject :invalid-mgc-binding))
  ;; This root service owns the directory. Freeze its actual registered cells,
  ;; including finalizer roots, after all owners initialized and before start.
  (let* ((scope (%oc-scope binding)) (roots (%oc-roots binding))
         (backing (array-displacement scope)))
    (unless (and (typep backing 'simple-vector)
                 (= (array-total-size scope) (length backing) (simulator-root-location-capacity roots))
                 (eql 0 (nth-value 1 (array-displacement scope))))
      (error (%oc-failure binding)))
    (setf (fill-pointer scope) 0)
    (loop for entry across (simulator-root-entry-reserve roots)
          when (simulator-root-entry-active-p entry) do
            (unless (vector-push (simulator-root-entry-location entry) scope)
              (error (%oc-failure binding))))
    ;; The full bind is an extension callback. Exclude legitimate late provider
    ;; edits before entering it, then validate the actual frozen cells afterward.
    ;; A full-GF unknown exit retains this fence; it is not absence evidence.
    (setf (simulator-root-admission-closed-p roots) t)
    (multiple-value-call
        (lambda (&optional status (reason nil present-p) &rest excess)
          (unless (and present-p (null excess) (eq :complete status) (null reason))
            (error (%oc-failure binding))))
      (bind-selected-actor-root-scope (%oc-client binding) (%oc-entity binding)
                                      (%oc-root-record binding)))
    (unless (and (eq scope (threst:root-record-locations (%oc-root-record binding)))
                 (eq backing (array-displacement scope))
                 (= (array-total-size scope) (length backing))
                 (eql 0 (nth-value 1 (array-displacement scope)))
                 (loop with index = 0 for entry across (simulator-root-entry-reserve roots)
                       when (simulator-root-entry-active-p entry) do
                         (unless (and (< index (length scope))
                                      (eq (aref scope index) (simulator-root-entry-location entry)))
                           (return nil))
                         (incf index)
                       finally (return (= index (length scope)))))
      (error (%oc-failure binding)))
    ;; Only the full owner bind acknowledgement freezes this complete scope.
    ;; Later activation qualifiers cannot add/remove unrepresented roots.
    (setf (threst:root-record-complete (%oc-root-record binding)) t
          (simulator-root-admission-closed-p roots) nil))
  (values))

(defmethod register-root-provider :around ((roots threst-owner-root-client) identity capacity provider)
  (let* ((binding (%owner-root-binding roots))
         (configuration (and binding (%oc-configuration binding))))
    (when (and configuration (%oc-root-record binding)
               (threst:root-record-complete (%oc-root-record binding)))
      (host-reject :root-registration-closed)))
  (call-next-method))
(defmethod unregister-root-provider :around ((roots threst-owner-root-client) token)
  (declare (ignore token))
  (let* ((binding (%owner-root-binding roots))
         (configuration (and binding (%oc-configuration binding))))
    (when (and configuration (%oc-root-record binding)
               (threst:root-record-complete (%oc-root-record binding))
               (not (eq :closing (%configuration-state configuration))))
      (host-reject :root-generation-protected)))
  (call-next-method))

(defun %require-selected-root-caller (roots)
  (let* ((binding (%owner-root-binding roots))
         (configuration (and binding (%oc-configuration binding))))
    (when (and configuration
               (not (collector-execution-admitted-p binding (configuration-plan configuration))))
      (host-reject :root-access-stopped))))
(defmethod root-provider-load :around ((roots threst-owner-root-client) token location)
  (declare (ignore token location)) (%require-selected-root-caller roots)
  (call-next-method))
(defmethod root-provider-store :around ((roots threst-owner-root-client) context token location reference)
  (declare (ignore context token location reference)) (%require-selected-root-caller roots)
  (call-next-method))

(defun %hold-threst-owner (binding)
  (unless (%owner-controller-p binding) (return-from %hold-threst-owner :pending))
  (when (member (%oc-phase binding) '(:failed :retired)) (error (%oc-failure binding)))
  (unless (%oc-current-token binding)
    (setf (%oc-phase binding) :requesting)
    (let ((token (threst:request-stop (%oc-scheduler binding) (%oc-selector binding) :reason :claimore)))
      (unless (and (typep token 'fixnum) (plusp token))
        (unless (and (eq :open (threst:scheduler-status (%oc-scheduler binding)))
                     (member token '(:busy :capacity :invalid-selector :unknown-entity :unknown-provider)))
          (error (%oc-failure binding)))
        (setf (%oc-phase binding) :idle)
        (return-from %hold-threst-owner :pending))
      (setf (%oc-current-token binding) token (%oc-phase binding) :pending)))
  (let* ((entity (%oc-entity binding)) (token (%oc-current-token binding))
         (roots (threst:entity-roots entity)))
    (when (eq :running (threst:entity-phase entity))
      (multiple-value-bind (context status reason exact-p)
          (multiple-value-call #'%selected-context-values
            (await-selected-actor-context (%oc-client binding) entity token roots))
        (when (and exact-p (null context) (eq status :pending) reason)
          (return-from %hold-threst-owner :pending))
        (unless (and exact-p (eq status :complete) (null reason)
                     (eq t (selected-actor-context-valid-p (%oc-client binding) entity context roots)))
          (error (%oc-failure binding)))
        (unless (eq :complete (threst:complete-context-handoff (%oc-scheduler binding) entity context roots))
          (error (%oc-failure binding)))
        (unless (eq :stopped (threst:commit-stop (%oc-scheduler binding) entity
                                               (threst:scheduler-stop (%oc-scheduler binding))))
          (error (%oc-failure binding)))))
    (unless (eq t (selected-actor-context-valid-p (%oc-client binding) entity
                                               (threst:entity-context entity) roots))
      (error (%oc-failure binding)))
    (multiple-value-bind (coverage reason) (threst:await-stop token)
      (when (eq reason :pending) (return-from %hold-threst-owner :pending))
      (unless (eql token coverage) (error (%oc-failure binding))))
    (let ((coverage (%oc-coverage-object binding)))
      (setf (%oc-token coverage) token
            (%oc-root-generation coverage) (simulator-root-generation (%oc-roots binding))
            (simulator-root-admission-closed-p (%oc-roots binding)) t
            (%oc-phase binding) :held)
      :complete)))

(defclass selected-owner-plan-mixin () ())
(defclass selected-owner-reference-plan
    (selected-owner-plan-mixin claimore-publication-plan-mixin
     required-retained-view-plan-mixin claimore-reference-plan) ())
(defclass selected-owner-sliding-plan
    (selected-owner-plan-mixin claimore-publication-plan-mixin
     required-retained-view-plan-mixin claimore-sliding-plan) ())
(defgeneric bind-selected-claimore-owner (plan capture atomics publishers readers)
  (:documentation "Cold compose a stock private nursery plan with an exact actor,
live publisher grace and REQUIRED matching retained publication. Third-party
plan roles must implement their own ordinary composed method; none is flattened."))
(defmethod bind-selected-claimore-owner ((plan t) capture atomics publishers readers)
  (declare (ignore capture atomics publishers readers)) (%runtime-reject :invalid-mgc-binding))
(defmethod bind-selected-claimore-owner
    ((plan claimore-reference-plan) (capture required-retained-nursery-capture) atomics publishers readers)
  (unless (and (or (eq (class-of plan) (find-class 'claimore-reference-plan))
                   (eq (class-of plan) (find-class 'claimore-sliding-plan)))
               (eq :construction (%plan-state plan)) (null (%plan-configuration plan))
               (typep (%plan-coordinator plan) 'threst-owner-coordinator))
    (%runtime-reject :invalid-mgc-binding))
  (%require-retained-nursery-binding plan capture)
  (let ((publication (%make-claimore-collection-publication plan atomics publishers readers)))
    ;; CPL is the owner protocol: physical stop before the live seal, live
    ;; seal/drain before required candidate arming, then the common collector.
    (change-class plan (if (typep plan 'claimore-sliding-plan)
                          'selected-owner-sliding-plan 'selected-owner-reference-plan)
                  :publication publication :retained-capture capture)))
(defmethod %plan-stop-scope ((plan selected-owner-plan-mixin) cycle)
  (declare (ignore cycle)) (%oc-selector (%plan-coordinator plan)))
(defmethod %collect-plan :around ((plan selected-owner-plan-mixin) configuration scope cause algorithm &key checkpoint)
  (declare (ignore configuration scope cause algorithm checkpoint))
  (let ((binding (%plan-coordinator plan)) (settled nil))
    (unwind-protect
         (progn
           (when (not (eq :complete (%hold-threst-owner binding)))
             ;; No collector entry/mark/root interpretation has begun. The real
             ;; pending stop remains this binding's custody for a later retry.
             (setf settled t)
             (return-from %collect-plan (values :rejected :collection-busy)))
           (setf settled t))
      (unless settled
        ;; Never guess release or translate a qualified unknown exit.
        ;; The full public REQUEST may have published before an original exit
        ;; prevented its handle return. The retained scheduler is still this
        ;; binding's custody; absence of a returned token proves no absence.
        (setf (%oc-phase binding) :failed)
        (close-collector-admission plan :fatal-invariant)))
    ;; The publication/common driver owns its own known rejection and unknown
    ;; exit receipts. Never classify their conditions here. In either case the
    ;; selected stop remains held unless that driver actually releases it.
    (call-next-method)))

(defmethod request-safepoint ((binding threst-owner-coordinator) scope reason)
  (declare (ignore reason))
  (unless (and (%owner-controller-p binding) (eq :held (%oc-phase binding))
               (eq scope (%oc-selector binding)))
    (return-from request-safepoint (values nil :busy)))
  (values (%oc-current-token binding) nil))
(defmethod await-safepoint ((binding threst-owner-coordinator) token)
  (unless (and (%owner-controller-p binding) (eql token (%oc-current-token binding))
               (eq :held (%oc-phase binding)) (eql token (threst:await-stop token)))
    (error (%oc-failure binding)))
  (values token (%oc-coverage-object binding) nil))
(defmethod release-safepoint ((binding threst-owner-coordinator) token)
  (unless (and (%owner-controller-p binding) (eql token (%oc-current-token binding))
               (eq :held (%oc-phase binding))
               (not (%plan-admission-closed-p (configuration-plan (%oc-configuration binding)))))
    (return-from release-safepoint :invalid))
  (let ((result (threst:release-stop token)))
    (unless (eq :released result) (return-from release-safepoint :invalid)))
  (setf (%oc-current-token binding) nil (%oc-token (%oc-coverage-object binding)) nil
        (%oc-phase binding) :idle (simulator-root-admission-closed-p (%oc-roots binding)) nil)
  :released)
(defmethod collector-execution-admitted-p ((binding threst-owner-coordinator) plan)
  (and (eq plan (configuration-plan (%oc-configuration binding)))
       (not (%plan-admission-closed-p plan))
       (member (%plan-state plan) '(:construction :open :admitting :collecting))
       (eq :open (threst:scheduler-status (%oc-scheduler binding)))
       (not (member (%oc-phase binding) '(:failed :retired)))
       (or (%owner-controller-p binding)
           ;; The physical client checks the actual actor execution identity.
           (and (member (%oc-phase binding) '(:idle :pending :requesting))
                (eq t (selected-actor-execution-admitted-p (%oc-client binding) (%oc-entity binding)))))))
(defmethod selected-owner-resume-admitted-p ((binding threst-owner-coordinator) entity)
  (let* ((configuration (%oc-configuration binding))
         (plan (and configuration (configuration-plan configuration))))
    (and (eq entity (%oc-entity binding))
         (eq :published (%configuration-state configuration))
         (eq :idle (%oc-phase binding)) (null (%oc-current-token binding))
         (eq :open (%plan-state plan)) (not (%plan-admission-closed-p plan))
         ;; This is the actual live publication owner's final ACK, not a new
         ;; mark/generation counter or an inferred stop-release receipt.
         (eq :idle (%cp-phase (%plan-publication plan)))
         (eq :open (threst:scheduler-status (%oc-scheduler binding))) t)))
(defmethod raw-allocation-execution-admitted-p
    ((binding threst-owner-coordinator) plan allocator)
  (let ((allowed
          (and (eq plan (configuration-plan (%oc-configuration binding)))
               (member (%allocator-space allocator) (%plan-spaces plan) :test #'eq)
               (eq :open (threst:scheduler-status (%oc-scheduler binding)))
               (not (member (%oc-phase binding) '(:failed :retired)))
               (if (eq :collecting (%plan-state plan))
                   (%owner-controller-p binding)
                   (and (member (%oc-phase binding) '(:idle :pending :requesting))
                        (eq t (selected-actor-execution-admitted-p
                                (%oc-client binding) (%oc-entity binding))))))))
    ;; Reuse this plan's already inventoried stable busy condition. No mutable
    ;; reason/shared diagnostic, condition allocation, or new condition slot.
    (values allowed (unless allowed (%cp-busy (%plan-publication plan))))))

(defmethod threst:visit-stop-root-snapshot ((borrow threst-owner-root-borrow) coverage)
  (setf (%orb-coverage borrow) coverage)
  (visit-root-snapshot (%orb-visitor borrow) borrow)
  :ok)
(defmethod with-root-snapshot ((roots threst-owner-root-client) (coverage threst-owner-coverage) visitor)
  (let* ((binding (%owner-root-binding roots)) (borrow (%oc-borrow binding))
         (snapshot (simulator-client-snapshot roots)))
    (unless (and (%owner-controller-p binding)
                 (eq binding (%oc-binding coverage)) (eq :held (%oc-phase binding))
                 (eql (%oc-token coverage) (%oc-current-token binding))
                 (eql (%oc-root-generation coverage) (simulator-root-generation roots))
                 (not (simulator-root-snapshot-active-p snapshot)))
      (host-reject :invalid-root-coverage))
    (setf (%orb-visitor borrow) visitor (simulator-root-snapshot-active-p snapshot) t)
    (unwind-protect
         (unless (eq :ok (threst:with-root-snapshot (%oc-token coverage) borrow))
           (error (%oc-failure binding)))
      (setf (%orb-visitor borrow) nil (%orb-coverage borrow) nil
            (simulator-root-snapshot-active-p snapshot) nil)))
  (values))
(defmethod map-root-locations ((borrow threst-owner-root-borrow) visitor)
  (let* ((binding (%orb-binding borrow)) (roots (%oc-roots binding))
         (coverage (%orb-coverage borrow)) (n (threst:coverage-count coverage))
         (locations (threst:coverage-roots coverage)))
    (unless (and (eq :held (%oc-phase binding)) (= n (length (%oc-scope binding)))
                 (< (simulator-root-pass roots) most-positive-fixnum))
      (host-reject :incomplete-root-scope))
    (let ((*simulator-root-map-client* roots) (*simulator-root-map-function* visitor)
          (*simulator-root-map-pass* (incf (simulator-root-pass roots)))
          (*simulator-root-map-count* 0))
      (dotimes (i n)
        (let* ((location (aref locations i))
               (entry (gethash location (simulator-root-directory roots)))
               (*simulator-root-map-token* (and entry (simulator-root-entry-token entry))))
          (unless *simulator-root-map-token* (host-reject :foreign-root-location))
          (%simulator-root-visitor location)))
      (unless (= n *simulator-root-map-count*) (host-reject :incomplete-root-scope))))
  (values))
(defmethod drain-component ((binding threst-owner-coordinator) configuration)
  (declare (ignore configuration))
  ;; RETIRED records the primary's logical revocation, not the whole generic
  ;; call's acknowledgement. An outer qualifier can exit after that revocation;
  ;; retry still proves physical context/stop absence before safe deactivation.
  (cond ((or (not (member (%oc-phase binding) '(:idle :retired))) (%oc-current-token binding))
         (values :retained :coordinator-stop-retained))
        ((not (eq t (selected-actor-binding-drained-p (%oc-client binding) (%oc-entity binding))))
         (values :retained :actor-context-still-owned))
        (t (values :complete nil))))
(defmethod deactivate-component ((binding threst-owner-coordinator) construction)
  (declare (ignore construction))
  (multiple-value-bind (status reason)
      (multiple-value-call #'%shutdown-drain-receipt
        (values :invalid-component-drain-result)
        (drain-component binding (%oc-configuration binding)))
    (unless (and (eq :complete status) (null reason)) (error (%oc-failure binding))))
  ;; Construction publishes this component before the full initializer call.
  ;; A BEFORE/AROUND exit can therefore leave no root record at all.
  (when (%oc-root-record binding)
    (setf (threst:root-record-complete (%oc-root-record binding)) nil))
  (setf (%oc-phase binding) :retired)
  (values))
