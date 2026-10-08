;;;; Bind a drained DLG-r admission owner to the real collection driver.
;;;; The heap/roots still use the named covering-stop reference profile.
(in-package #:clamsara)

(defclass claimore-publication-plan-mixin ()
  ((publication :initarg :publication :reader %plan-publication)))
(defclass publication-reference-plan
    (claimore-publication-plan-mixin claimore-reference-plan) ())
(defclass publication-sliding-plan
    (claimore-publication-plan-mixin claimore-sliding-plan) ())
(defclass collection-bound-publication-owner (publication-owner)
  ((binding :initarg :binding :reader %collection-publication-binding)))

(defclass claimore-collection-publication (component traversal-visitor)
  ((plan :initarg :plan :reader %cp-plan)
   (owner :initform nil :accessor %cp-owner)
   (phase :initform :idle :accessor %cp-phase)
   (epoch :initform nil :accessor %cp-epoch)
   (busy :initform (make-condition 'runtime-rejection :reason :collection-busy)
         :reader %cp-busy)
   (exhausted :initform (make-condition 'runtime-rejection :reason :generation-exhausted)
              :reader %cp-exhausted)))

(defgeneric bind-claimore-publication (plan atomics publisher-capacity reader-capacity))
(defgeneric claimore-publication-owner (plan))
(defgeneric claimore-publication-plan (interpretation)
  (:documentation "Return the statically bound plan identity, without granting heap access.
Use the live interpretation only inside its admitted publication callback."))
(defmethod claimore-publication-plan ((binding claimore-collection-publication))
  (%cp-plan binding))
(defmethod claimore-publication-owner ((plan claimore-publication-plan-mixin))
  (%cp-owner (%plan-publication plan)))

(defun %make-claimore-collection-publication (plan atomics publishers readers)
  (unless (and (eq :construction (%plan-state plan)) (null (%plan-configuration plan)))
    (%runtime-reject :invalid-mgc-binding))
  (let ((binding (make-instance 'claimore-collection-publication :plan plan)))
    (setf (%cp-owner binding)
          (make-publication-owner :atomics atomics :interpretation binding
            :publisher-capacity publishers :reader-capacity readers))
    (change-class (%cp-owner binding) 'collection-bound-publication-owner :binding binding)
    binding))

(defmethod bind-claimore-publication ((plan claimore-reference-plan) atomics publishers readers)
  "Cold bind publisher/reader grace to every real MGC and OVC invocation.
Known foreign sites must join this owner's permit before reading target state
or publishing their exact incoming lease. This does not install compiler sites,
save a historical interpretation, or replace private-actor stop/root coverage."
  (unless (member (class-of plan)
                  (list (find-class 'claimore-reference-plan) (find-class 'claimore-sliding-plan)))
    ;; Third-party subclasses must opt in with their own composed bind method.
    ;; Flattening one would discard its ordinary MOP authority and owned data.
    (%runtime-reject :invalid-mgc-binding))
  (let ((binding (%make-claimore-collection-publication plan atomics publishers readers)))
    (change-class plan (if (typep plan 'claimore-sliding-plan)
                          'publication-sliding-plan 'publication-reference-plan)
                  :publication binding)))

(defmethod component-dependencies ((plan claimore-publication-plan-mixin))
  (append (call-next-method) (list (%plan-publication plan))))
(defmethod component-dependencies ((binding claimore-collection-publication))
  (list (%cp-owner binding)))
(defmethod map-construction-auxiliary-storage ((binding claimore-collection-publication) function)
  (call-next-method)
  (funcall function (%cp-busy binding)) (funcall function (%cp-exhausted binding))
  (values))
(defmethod validate-component ((binding claimore-collection-publication) configuration)
  (unless (and (eq (%cp-plan binding) (configuration-plan configuration))
               (typep (%cp-plan binding) 'claimore-publication-plan-mixin)
               (eq binding (%plan-publication (%cp-plan binding)))
               (eq :idle (%cp-phase binding))
               (not (%po-fault-p (%cp-owner binding)))
               (loop for permit across (%po-permits (%cp-owner binding)) always
                     (zerop (%po-load (%cp-owner binding) (%pp-state permit)))))
    (%runtime-reject :invalid-mgc-binding))
  (values))
(defmethod enter-publication :around ((owner collection-bound-publication-owner) (permit publication-permit))
  (%with-publication-effects (owner enter-publication)
    (multiple-value-bind (receipt status generation epoch) (call-next-method)
      (unless (eq status :entered)
        (return-from enter-publication (values receipt status generation epoch)))
      ;; Join BEFORE inspecting lifecycle/plan state. A cold or retired owner
      ;; never hands a live interpretation to its caller or callback.
      (let* ((binding (%collection-publication-binding owner)) (plan (%cp-plan binding))
             (configuration (%plan-configuration plan)))
        (unless (and configuration (eq :published (%configuration-state configuration))
                     (not (%plan-admission-closed-p plan)) (eq :open (%plan-state plan))
                     (member (%cp-phase binding) '(:idle :sealed)))
          (multiple-value-bind (released reason) (leave-publication owner permit generation epoch)
            (return-from enter-publication
              (values nil (if (eq :released released) :configuration-closed :retained) reason)))))
      (values receipt status generation epoch))))

(defun %drain-collection-publication (binding)
  (let ((settled nil))
    (unwind-protect
      (progn
      ;; Fence new joins BEFORE any component/resource teardown. Earlier
      ;; permits can finish through their administrative LEAVE operation.
      (multiple-value-bind (epoch status) (seal-publication-owner (%cp-owner binding))
        (unless (and (eq :ready status) (publication-owner-ready-p (%cp-owner binding) epoch))
          (setf settled t)
          (return-from %drain-collection-publication (values :retained :collection-busy)))
        (setf (%cp-phase binding) :retired settled t)
        (values :complete nil)))
      (unless settled (%retain-publication-collection binding)))))

(defun %collection-publication-drained-p (binding)
  (and (eq :retired (%cp-phase binding))
       (not (%po-fault-p (%cp-owner binding)))
       (loop for permit across (%po-permits (%cp-owner binding)) always
             (zerop (%po-load (%cp-owner binding) (%pp-state permit))))))

(defmethod drain-component ((plan claimore-publication-plan-mixin) configuration)
  (declare (ignore configuration))
  (%drain-collection-publication (%plan-publication plan)))
(defmethod drain-component ((binding claimore-collection-publication) configuration)
  (declare (ignore configuration))
  (if (%collection-publication-drained-p binding)
      (values :complete nil)
      (values :retained :collection-busy)))
(defmethod deactivate-component :before ((plan claimore-publication-plan-mixin) construction)
  (declare (ignore construction))
  ;; Preserve the defensive direct/prepublication path, using the same owner
  ;; operation rather than a second seal algorithm or an exception whitelist.
  (unless (eq :complete (%drain-collection-publication (%plan-publication plan)))
    (error (%cp-busy (%plan-publication plan)))))
(defmethod deactivate-component :before ((binding claimore-collection-publication) construction)
  (declare (ignore construction))
  (unless (%collection-publication-drained-p binding)
    (error (%cp-busy binding))))

(defmethod publication-interpretation-valid-p ((binding claimore-collection-publication))
  ;; This is live authority for a fixed plan/space, never a saved address map.
  ;; All old readers drain before the plan can change representations. Saved
  ;; checkpoint consumers must hold the independent retained nursery view.
  (let ((plan (%cp-plan binding)))
    (and (typep plan 'claimore-reference-plan)
         (not (eq :failed (%cp-phase binding)))
         (not (%plan-admission-closed-p plan))
         (member (%plan-state plan) '(:construction :open) :test #'eq)
         t)))

(defmethod visit-publication-retirement ((binding claimore-collection-publication) previous successor)
  ;; Previous live readers are already gone. The common collector has either
  ;; completed its actual commit or acknowledged no-effect cancellation.
  (let ((plan (%cp-plan binding)) (cycle (%plan-cycle (%cp-plan binding))))
    (unless (and (eq binding previous) (eq binding successor)
                 (eq :running (%cp-phase binding)) (eq :open (%plan-state plan))
                 (null (%cycle-stop-token cycle)) (null (%cycle-coverage cycle))
                 (not (%plan-admission-closed-p plan)))
      (error (%cp-busy binding))))
  :complete)

(defun %retain-publication-collection (binding)
  (setf (%cp-phase binding) :failed)
  (let ((plan (%cp-plan binding)))
    (close-collector-admission plan :fatal-invariant)
    (unless (member (%plan-state plan) '(:retained :fatal))
      (setf (%plan-state plan) :fatal)))
  (close-publication-owner (%cp-owner binding))
  (values))

(defmethod %collect-plan :around ((plan claimore-publication-plan-mixin)
                                 configuration scope cause algorithm &key checkpoint)
  (declare (ignore checkpoint))
  (let* ((binding (%plan-publication plan)) (owner (%cp-owner binding))
         (cycle (%plan-cycle plan)) (settled nil))
    ;; Reject stale held cycles and exhaustion before acquiring a new seal.
    (%require-cycle-reuse cycle)
    (%require-next-trace-generation (%cycle-trace cycle))
    (unless (member (%cp-phase binding) '(:idle :sealed)) (error (%cp-busy binding)))
    (unwind-protect
         (progn
           (let ((head (%po-load owner (%po-head owner))))
             (unless (%po-head-valid-p owner head)
               (%retain-publication-collection binding) (setf settled t)
               (error (%cp-busy binding)))
             (when (>= (%po-epoch owner head) (%po-epoch-limit owner))
               ;; Last-generation exhaustion is a no-effect admission refusal,
               ;; rather than a new seal that cannot subsequently reopen.
               (setf settled t)
               (return-from %collect-plan (values :rejected :generation-exhausted))))
           (multiple-value-bind (epoch status) (seal-publication-owner owner)
             (case status
               ((:ready :draining)
                (setf (%cp-epoch binding) epoch (%cp-phase binding) :sealed))
               ((:foreign-controller :contention)
                (setf settled t)
                (return-from %collect-plan (values :rejected :collection-busy)))
               (otherwise
                (%retain-publication-collection binding) (setf settled t)
                (error (%cp-busy binding)))))
           (unless (publication-owner-ready-p owner (%cp-epoch binding))
             ;; The real earlier permits remain owned. No roots, mark epoch,
             ;; stop, representation or caller result has been touched.
             (setf settled t)
             (return-from %collect-plan (values :rejected :collection-busy)))
           (setf (%cp-phase binding) :running)
           (multiple-value-bind (result reason) (call-next-method)
             (if (and (eq :open (%plan-state plan))
                      (not (%plan-admission-closed-p plan))
                      (null (%cycle-stop-token cycle)) (null (%cycle-coverage cycle)))
                 (multiple-value-bind (epoch status)
                     (advance-publication-owner owner (%cp-epoch binding) binding binding)
                   (declare (ignore epoch))
                   (if (eq status :complete)
                       (setf (%cp-phase binding) :idle (%cp-epoch binding) nil)
                       (progn
                         (%retain-publication-collection binding)
                         (setf result :retained reason :fatal-invariant))))
                 (progn
                   (%retain-publication-collection binding)
                   (setf result :retained reason :fatal-invariant)))
             (setf settled t)
             (values result reason)))
      ;; Includes original THROW and early callback errors; never guess that
      ;; their effects were absent from the condition's class or local state.
      (unless settled (%retain-publication-collection binding)))))
