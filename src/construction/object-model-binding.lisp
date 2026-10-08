;;;; Cold private binding ownership; ordinary MOP, no dispatch bank.
(in-package #:clamsara)

;; The compatibility adapter's own opaque private cap is distinct from an
;; arbitrary returned value. Unsupported or substituted caps cannot silently
;; inherit its no-external-state release promise.
(defclass %legacy-object-model-binding ()
  ((offer :initarg :offer :reader %legacy-binding-offer)
   (model :initarg :model :reader %legacy-binding-model)))
(defun %make-legacy-object-model-binding (offer model)
  (make-instance '%legacy-object-model-binding :offer offer :model model))
(defmethod release-object-model-binding
    ((offer t) (receipt %legacy-object-model-binding) configuration)
  (declare (ignore configuration))
  (unless (eq offer (%legacy-binding-offer receipt))
    (error 'construction-rejected :reason :foreign-object-model-binding-release))
  ;; Only the private failure-atomic legacy profile: no external install/lease.
  (values))

(defclass %private-object-model-binding ()
  ((offer :initarg :offer :reader %binding-offer)
   (construction :initarg :construction :reader %binding-construction)
   (layout :initarg :layout :reader %binding-layout)
   (bindings :initarg :bindings :reader %binding-starts)
   (model :initform nil :accessor %binding-model)
   (phase :initform :pending :accessor %binding-phase)
   (whole-returned-p :initform nil :accessor %binding-whole-returned-p)
   ;; Until complete independent manifest registration, this exact inventory
   ;; retains originals. Partial inventory/registration never admits detach.
   (inventory :initform nil :accessor %binding-inventory)))

(defvar *private-object-model-binding* nil)

(defun %binding-reject (reason)
  (error 'construction-rejected :reason reason))

(defun %enter-private-object-model-binding (offer layout bindings)
  (let ((receipt *private-object-model-binding*))
    (when receipt
      (unless (and (eq offer (%binding-offer receipt))
                   (eq layout (%binding-layout receipt))
                   (eq bindings (%binding-starts receipt))
                   (eq :pending (%binding-phase receipt)))
        (%binding-reject :object-model-binding-invocation-mismatch))
      (setf (%binding-phase receipt) :binding)))
  (values))

(defmacro %with-private-object-model-preparation ((offer layout bindings) &body body)
  ;; This is the authored private producer's absence proof, not an inference
  ;; from a condition or from an empty constructor receipt. Preparatory backing
  ;; is private failure-atomic storage; the constructor boundary ends that proof.
  (let ((receipt (gensym "BINDING")) (returned (gensym "RETURNED")))
    `(let ((,receipt *private-object-model-binding*) (,returned nil))
       (when ,receipt
         (unless (and (eq ,offer (%binding-offer ,receipt))
                      (eq ,layout (%binding-layout ,receipt))
                      (eq ,bindings (%binding-starts ,receipt))
                      (eq :binding (%binding-phase ,receipt))
                      (null (%binding-model ,receipt)))
           (%binding-reject :object-model-binding-invocation-mismatch))
         (setf (%binding-phase ,receipt) :preparing))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body) (setf ,returned t))
         (when (and ,receipt (not ,returned)
                    (eq :preparing (%binding-phase ,receipt))
                    (null (%binding-model ,receipt)))
           (setf (%binding-phase ,receipt) :absent))))))

(defun %begin-private-object-model-constructor ()
  (let ((receipt *private-object-model-binding*))
    (when receipt
      (unless (and (eq :preparing (%binding-phase receipt))
                   (null (%binding-model receipt)))
        (%binding-reject :object-model-binding-owner-mismatch))
      ;; MAKE/ALLOCATE/INITIALIZE-INSTANCE qualifiers may retain the receiver
      ;; before our capture method. An exit past this point cannot prove absence.
      (setf (%binding-phase receipt) :constructing)))
  (values))

(defun %capture-private-object-model (model)
  (let ((receipt *private-object-model-binding*))
    (when receipt
      (unless (and (eq :constructing (%binding-phase receipt))
                   (null (%binding-model receipt)))
        (%binding-reject :object-model-binding-owner-mismatch))
      ;; The actual receiver is retained before ordinary initializer methods.
      ;; Earlier/outer allocator and constructor qualifiers remain unknown.
      (setf (%binding-model receipt) model
            (%binding-phase receipt) :initializing)))
  (values))

(defun %acknowledge-private-object-model-constructor (model)
  (let ((receipt *private-object-model-binding*))
    (when receipt
      (cond ((and (eq :constructing (%binding-phase receipt))
                  (null (%binding-model receipt)))
             ;; An ordinary same-specializer initializer method may replace
             ;; the early capture method. This actual normal MAKE return is a
             ;; later owner receipt; it proves nothing about earlier exits.
             (%capture-private-object-model model))
            ((and (eq :initializing (%binding-phase receipt))
                  (eq model (%binding-model receipt))))
            (t (%binding-reject :object-model-binding-owner-mismatch)))))
  model)

(defun %finish-private-object-model (model)
  (let ((receipt *private-object-model-binding*))
    (when receipt
      (unless (and (eq model (%binding-model receipt))
                   (eq :initializing (%binding-phase receipt)))
        (%binding-reject :object-model-binding-owner-mismatch))
      ;; Both authored constructors reach this only after filling all pools.
      (setf (%binding-phase receipt) :inventory)
      (map-construction-auxiliary-storage
       model (lambda (object) (push object (%binding-inventory receipt))))
      ;; The older configuration auxiliary resource must own every original
      ;; before any later tuple, query, store or release qualifier can exit.
      ;; Registration is legal only here, while construction is still BUILDING.
      ;; Its whole mapper/registration return is required before READY; unknown
      ;; exits leave the actual inventory and model backing intact.
      (%register-bound-owner-storage (%binding-construction receipt) receipt)
      (setf (%binding-phase receipt) :ready)))
  model)

(defun %bind-private-object-model (offer layout bindings construction)
  (let ((receipt (make-instance '%private-object-model-binding
                   :offer offer :construction construction
                   :layout layout :bindings bindings)))
    (register-construction-acquisition-abort
     construction offer :object-model :bound-object-model receipt)
    (let ((*private-object-model-binding* receipt))
      ;; Entry belongs to this caller-owned acquisition, not a replaceable
      ;; same-specializer :AROUND method on the ordinary legacy generic.
      (%enter-private-object-model-binding offer layout bindings)
      (let ((model (bind-object-model offer layout bindings)))
        (unless (and (eq :ready (%binding-phase receipt))
                     (eq model (%binding-model receipt)))
          (%binding-reject :object-model-binding-owner-mismatch))
        ;; Only a normal whole legacy return proves this invocation's handoff.
        ;; A more-specific outer :AROUND may have entered an identical inner
        ;; call first; primary/initializer completion cannot settle that case.
        (setf (%binding-whole-returned-p receipt) t)
        (values model receipt)))))

(defun %retire-private-object-model-binding (offer receipt configuration)
  (unless (and (eq offer (%binding-offer receipt))
               (eq configuration
                   (construction-configuration (%binding-construction receipt))))
    (%binding-reject :foreign-object-model-binding-release))
  (when (eq :absent (%binding-phase receipt))
    ;; The exact private primary exited before its constructor boundary. There
    ;; is no model backing to detach; earlier layout/resources can now unwind.
    (return-from %retire-private-object-model-binding (values)))
  (unless (and (%binding-whole-returned-p receipt)
               (eq :ready (%binding-phase receipt)))
    (%binding-reject :unresolved-object-model-binding))
  ;; No fabricated :CLOSING/:DRAINED/ready state. Each model supplies the same
  ;; physical operation used by its real completed shutdown operation.
  (let ((result (multiple-value-list
                 (%retire-object-model-backing (%binding-model receipt)))))
    (unless (equal result '(:complete nil))
      (%binding-reject
       (if (and (= 2 (length result)) (eq :retained (first result)) (second result))
           (second result) :invalid-object-model-retirement-result))))
  ;; Independent configuration auxiliary ownership now protects all originals
  ;; through subsequent release qualifiers and exact retry. A released opaque
  ;; capability grants no backing loan and must not keep that bulk after ACK.
  (setf (%binding-inventory receipt) nil)
  (values))

(defmethod release-object-model-binding
    ((offer t) (receipt %private-object-model-binding) configuration)
  (%retire-private-object-model-binding offer receipt configuration))

(defmethod map-construction-auxiliary-storage
    ((receipt %private-object-model-binding) function)
  (call-next-method)
  ;; Inventory is a proper cold list, not an arbitrary tree. Iterate its exact
  ;; cells rather than add stack depth proportional to a full pool's records.
  (loop for tail on (%binding-inventory receipt)
        do (funcall function tail) (funcall function (car tail)))
  (values))
