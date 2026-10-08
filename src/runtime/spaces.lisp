;;;; Sequential spaces and authored SemiSpace/MarkSweep plan components.
(in-package #:clamsara)

(defclass runtime-allocator ()
  ((last-valid-p :initform nil :accessor %allocator-last-valid-p)))

(defun %check-space-extent (extent packing-quantum)
  "Require a positive, quantum-multiple extent with a power-of-two quantum."
  (unless (and (typep extent '(integer 1 *))
               (%positive-power-of-two-p packing-quantum)
               (zerop (mod extent packing-quantum)))
    (%runtime-reject :invalid-space-extent))
  (values))

(defclass bump-runtime-allocator (runtime-allocator)
  ((space :initarg :space :reader %allocator-space)
   (cursor :initform 0 :accessor %allocator-cursor)
   (limit :initform 0 :accessor %allocator-limit)
   (last-cursor :initform 0 :accessor %allocator-last-cursor)))

(defclass free-list-runtime-allocator (runtime-allocator)
  ((space :initarg :space :reader %allocator-space)
   (starts :initform nil :accessor %free-starts)
   (limits :initform nil :accessor %free-limits)
   (count :initform 0 :accessor %free-count)
   (last-index :initform 0 :accessor %free-last-index)
   (last-start :initform 0 :accessor %free-last-start)))

(defclass runtime-space (component)
  ((name :initarg :name :reader %space-name)
   (object-start-map :initarg :object-start-map :reader %space-object-start-map)
   (extent :initarg :extent :reader %space-extent)
   (placement-id :initform (gensym "RUNTIME-SPACE-")
                 :reader %space-placement-id)
   (state-resource-id :initform (gensym "RUNTIME-SPACE-STATE-")
                      :reader %space-state-resource-id)
   (packing-quantum :initarg :packing-quantum :reader %space-packing-quantum)
   (base :initform nil :accessor %space-base)
   (limit :initform nil :accessor %space-limit)
   (range :initform nil :accessor %space-range)
   (configuration :initform nil :accessor %space-configuration)
   (model :initform nil :accessor %space-model)
   (allocator :initform nil :accessor %space-allocator)))

(defclass promotion-space (runtime-space)
  ((promotion-allocator :initform nil :accessor %space-promotion-allocator)
   (promotion-cycle :initform nil :accessor %space-promotion-cycle)))

(defmethod deactivate-component ((allocator runtime-allocator) context)
  (declare (ignore context))
  (setf (%allocator-last-valid-p allocator) nil) (values))
(defmethod deactivate-component :after ((allocator free-list-runtime-allocator) context)
  (declare (ignore context))
  (setf (%free-starts allocator) nil (%free-limits allocator) nil) (values))
(defmethod deactivate-component ((space runtime-space) context)
  (when (%space-allocator space) (deactivate-component (%space-allocator space) context))
  (values))
(defmethod deactivate-component :after ((space promotion-space) context)
  (when (%space-promotion-allocator space)
    (deactivate-component (%space-promotion-allocator space) context))
  (setf (%space-promotion-cycle space) nil) (values))

(defmethod %prepare-allocation-metadata ((space runtime-space) context address charged-bytes)
  (declare (ignore space context address charged-bytes)) (values))
(defmethod %finish-allocation-metadata ((space runtime-space) context reference)
  (declare (ignore space context reference)) (values))

(defmethod validate-component :after ((space promotion-space) configuration)
  (declare (ignore configuration))
  ;; Construction is allowed to inspect dispatch. Runtime uses only the bound
  ;; behaviors; inheriting a role name without its operations is not admission.
  (dolist (operation (list #'prepare-promotion-space #'reclaim-promotion-space
                           #'cancel-promotion-space #'finish-promotion-space))
    (unless (compute-applicable-methods operation (list space nil))
      (%runtime-reject :invalid-generational-spaces)))
  (unless (and (compute-applicable-methods #'reserve-promotion
                                          (list space nil 1 1 nil))
               (compute-applicable-methods #'promotion-reclamation-admitted-p
                                          (list space nil 0)))
    (%runtime-reject :invalid-generational-spaces))
  (values))

(defmethod reserve-promotion ((space promotion-space) cycle bytes alignment kind)
  (unless (and (eq cycle (%space-promotion-cycle space))
               (%space-promotion-allocator space)
               (typep bytes '(integer 1 *))
               (%positive-power-of-two-p alignment)
               (<= alignment (%space-packing-quantum space)))
    (%runtime-reject :fatal-invariant))
  (allocate-raw (%space-promotion-allocator space) bytes alignment kind))

(defmethod cancel-promotion-space ((space promotion-space) cycle)
  (unless (or (null (%space-promotion-cycle space))
              (eq cycle (%space-promotion-cycle space)))
    (%runtime-reject :fatal-invariant))
  (cancel-reclaim-space space cycle)
  (setf (%space-promotion-cycle space) nil)
  (values))

(defmethod space-object-start-map ((space runtime-space))
  (%space-object-start-map space))

(defmethod component-resources ((space runtime-space))
  (list (make-resource-contribution
         space (%space-state-resource-id space) :runtime-object-vector
         :minimum-physical-bytes 16 :logical-entry-bound 0
         :auxiliary-bytes 1024 :allocation-context :construction-only
         :exhaustion-action :reject-before-publication)))

(defmethod component-dependencies ((space runtime-space))
  (list (%space-object-start-map space)))

(defmethod component-requires-bound-object-model-p ((space runtime-space))
  (declare (ignore space)) t)

(defmethod component-placement-requests ((space runtime-space))
  (list (make-placement-request
         space (%space-placement-id space)
         (%space-extent space) (%space-extent space) (%space-extent space)
         :alignment (%space-packing-quantum space)
         :granularity (%space-packing-quantum space)
         :access '(:read :write)
         :lifetime :configuration :mobility :fixed
         :reclaimability :collector :aliasable-p nil)))

(defmethod initialize-component ((space runtime-space) context)
  (multiple-value-bind (base limit present-p)
      (construction-placement context (%space-placement-id space))
    (unless (and present-p (typep base '(integer 0 *))
                 (typep limit '(integer 1 *))
                 (= (- limit base) (%space-extent space))
                 (zerop (mod base (%space-packing-quantum space))))
      (%runtime-reject :invalid-space-placement))
    (setf (%space-base space) base
          (%space-limit space) limit
          (%space-range space) (cons base limit)
          (%space-configuration space) (construction-configuration context)
          (%space-model space)
          (configuration-object-model (construction-configuration context))))
  (multiple-value-bind (handle present-p physical entries auxiliary)
      (construction-resource context (%space-state-resource-id space))
    (unless (and present-p (typep handle 'simple-vector)
                 (zerop entries) (>= physical 16) (>= auxiliary 1024))
      (%runtime-reject :resource-capacity-mismatch)))
  (%register-resource-auxiliary context (%space-state-resource-id space)
                                (%space-range space))
  (values))

(defmethod validate-component ((space runtime-space) configuration)
  (unless (and (eq configuration (%space-configuration space))
               (%space-model space)
               (%positive-power-of-two-p (%space-packing-quantum space)))
    (%runtime-reject :invalid-space))
  (multiple-value-bind (base limit granularity)
      (metadata-bounds (%space-object-start-map space))
    (unless (and (= base (%space-base space)) (= limit (%space-limit space))
                 (<= granularity (%space-packing-quantum space)))
      (%runtime-reject :object-start-coverage)))
  (values))

(defun %space-contains-address-p (space address)
  (and (<= (%space-base space) address) (< address (%space-limit space))))

(defun %raw-allocation-admission-values
    (&optional (allowed nil allowed-p) condition (extra nil extra-p) &rest ignored)
  (declare (ignore extra ignored))
  (values allowed condition
          (and allowed-p (not extra-p) (or (eq allowed t) (null allowed))
               (or (null condition) (and (null allowed) (typep condition 'condition))))))

(defun %check-raw-allocation-barrier-boundary (allocator)
  ;; Raw allocator handles are retained by contexts too. Do not let direct
  ;; use bypass fatal closure or allocate underneath a borrowed barrier slot.
  ;; Collector preparation still allocates in :COLLECTING with zero pins.
  (let ((configuration (%space-configuration (%allocator-space allocator))))
    (when configuration
      (let ((plan (%configuration-runtime-plan configuration)))
        (when (eq (%plan-state plan) :fatal)
          (%runtime-reject :fatal-invariant))
        (unless (and (not (%plan-admission-closed-p plan))
                     (member (%plan-state plan) '(:open :collecting)))
          (%runtime-reject :collection-busy))
        (when (%plan-coordinator plan)
          (multiple-value-bind (allowed condition exact-p)
              (multiple-value-call #'%raw-allocation-admission-values
                (raw-allocation-execution-admitted-p (%plan-coordinator plan) plan allocator))
            (unless (and exact-p (eq allowed t))
              (when (and exact-p condition) (error condition))
              (%runtime-reject :collection-busy))))
        (when (plusp (%plan-barrier-pin-count plan))
          (%runtime-reject :barrier-busy)))))
  ;; A successful reservation owns the sole rollback receipt until its owner
  ;; commits or cancels it. Even an exhausted nested request must not erase it.
  (when (%allocator-last-valid-p allocator)
    (%runtime-reject :allocation-busy))
  (values))

(defmethod allocate-raw ((allocator bump-runtime-allocator) bytes alignment kind)
  (declare (ignore kind))
  (%check-raw-allocation-barrier-boundary allocator)
  (let* ((old (%allocator-cursor allocator))
         (start (%align-up old alignment))
         (end (+ start bytes)))
    (if (or (< end start) (> end (%allocator-limit allocator)))
        (progn (setf (%allocator-last-valid-p allocator) nil)
               (values nil nil))
        (progn
          (setf (%allocator-last-cursor allocator) old
                (%allocator-cursor allocator) end
                (%allocator-last-valid-p allocator) t)
          (values start t)))))

(defmethod allocate-raw ((allocator free-list-runtime-allocator)
                         bytes alignment kind)
  (declare (ignore kind))
  (%check-raw-allocation-barrier-boundary allocator)
  (dotimes (index (%free-count allocator) (values nil nil))
    (let* ((old (aref (%free-starts allocator) index))
           (start (%align-up old alignment))
           (end (+ start bytes)))
      (when (and (>= end start) (<= end (aref (%free-limits allocator) index)))
        ;; Runtime plans admit ALIGNMENT <= Q and Q-aligned extents.  A prefix
        ;; would otherwise need another bounded free descriptor.
        (unless (= old start) (%runtime-reject :invalid-alignment))
        (setf (%free-last-index allocator) index
              (%free-last-start allocator) old
              (aref (%free-starts allocator) index) end
              (%allocator-last-valid-p allocator) t)
        (return (values start t))))))

(defgeneric %cancel-raw-allocation (allocator))
(defmethod %cancel-raw-allocation ((allocator bump-runtime-allocator))
  (when (%allocator-last-valid-p allocator)
    (setf (%allocator-cursor allocator) (%allocator-last-cursor allocator)
          (%allocator-last-valid-p allocator) nil))
  (values))
(defmethod %cancel-raw-allocation ((allocator free-list-runtime-allocator))
  (when (%allocator-last-valid-p allocator)
    (setf (aref (%free-starts allocator) (%free-last-index allocator))
          (%free-last-start allocator)
          (%allocator-last-valid-p allocator) nil))
  (values))

(defun %commit-raw-allocation (allocator)
  (setf (%allocator-last-valid-p allocator) nil)
  (values))

(defmethod refill-mutator ((allocator runtime-allocator)
                           (context sequential-execution-context) request)
  ;; The sequential reference configuration allocates directly from its
  ;; bounded space allocator.  It has no hidden TLAB refill source.
  (declare (ignore allocator request))
  (unless (eq (%context-state context) :bound)
    (%runtime-reject :foreign-context))
  (%require-ordinary-runtime-entry (%context-plan context))
  nil)

;;; ------------------------------------------------------------------
;;; Copying-space role.
;;;
;;; A copying space owns one half of a copying pair: a role (:ALLOCATION
;;; collects, :RESERVE receives), a partner, and a forwarding stratum.  Plans
;;; and the allocation router compose against this protocol, never a concrete
;;; SemiSpace class, so a new copying space (the generational nursery, or a
;;; host-supplied one) composes without editing the plan.

(defclass copying-space (promotion-space)
  ((partner :initform nil :accessor %copying-partner)
   (role :initarg :role :accessor %copying-role)
   (candidate-role :initform nil :accessor %copying-candidate-role)
   (forwarding :initarg :forwarding :reader %space-forwarding)
   ;; Each source owns a span of the shared, preprovided retirement vector.
   ;; Multiple copying pairs can participate in the same stopped cycle.
   (retirement-begin :initform 0 :accessor %copying-retirement-begin)
   (retirement-end :initform 0 :accessor %copying-retirement-end)))

(defgeneric copying-partner (space))
(defmethod copying-partner ((space copying-space)) (%copying-partner space))
(defgeneric copying-role (space))
(defmethod copying-role ((space copying-space)) (%copying-role space))
(defgeneric %set-copying-pair (space partner))
(defmethod %set-copying-pair ((space copying-space) partner)
  (setf (%copying-partner space) partner)
  (values))

(defun %copying-pair-compatible-p (first second)
  (and (not (eq first second))
       (or (null (copying-partner first)) (eq (copying-partner first) second))
       (or (null (copying-partner second)) (eq (copying-partner second) first))))

(defclass semispace-space (copying-space) ())

(defmethod component-dependencies ((space copying-space))
  (append (call-next-method) (list (%space-forwarding space))))

(defmethod initialize-component :after ((space copying-space) context)
  (unless (typep (%space-forwarding space) 'forwarding-metadata)
    (%runtime-reject :invalid-forwarding-metadata))
  (multiple-value-bind (base limit granularity)
      (metadata-bounds (%space-forwarding space))
    (unless (and (= base (%space-base space)) (= limit (%space-limit space))
                 (= granularity (%space-packing-quantum space)))
      (%runtime-reject :forwarding-capacity-mismatch)))
  (let ((allocator (make-instance 'bump-runtime-allocator :space space)))
    (setf (%allocator-cursor allocator) (%space-base space)
          (%allocator-limit allocator) (%space-limit space)
          (%space-allocator space) allocator)
    (%register-resource-auxiliary context (%space-state-resource-id space)
                                  allocator))
  (setf (%space-promotion-allocator space)
        (make-instance 'bump-runtime-allocator :space space))
  (%register-resource-auxiliary context (%space-state-resource-id space)
                                (%space-promotion-allocator space))
  (metadata-reset-range (%space-object-start-map space) (%space-range space))
  (metadata-reset-range (%space-forwarding space) (%space-range space))
  (values))

(defun make-semispace-space (&key name object-start-map forwarding
                                      extent packing-quantum role)
  (unless (member role '(:allocation :reserve))
    (%runtime-reject :invalid-space-role))
  (%check-space-extent extent packing-quantum)
  (make-instance 'semispace-space :name name :object-start-map object-start-map
                 :extent extent :packing-quantum packing-quantum :role role
                 :forwarding forwarding))

(defun %forwarding-key (space start)
  (let ((address (reference-address (%space-model space) start)))
    (unless (%space-contains-address-p space address)
      (%runtime-reject :fatal-invariant))
    address))

(defun %copying-destination (space cycle start)
  (declare (ignore cycle start))
  (%copying-partner space))

(defmethod %space-in-cycle-scope-p ((space copying-space) cycle start)
  (declare (ignore cycle start))
  (eq (%copying-role space) :allocation))

(defmethod prepare-space ((space copying-space) cycle)
  (declare (ignore cycle))
  (setf (%copying-candidate-role space)
        (if (eq (%copying-role space) :allocation) :reserve :allocation)
        (%copying-retirement-begin space) 0
        (%copying-retirement-end space) 0)
  (when (eq (%copying-role space) :reserve)
    (let ((allocator (%space-allocator space)))
      (setf (%allocator-cursor allocator) (%space-base space)
            (%allocator-last-valid-p allocator) nil)
      (metadata-reset-range (%space-object-start-map space) (%space-range space))))
  (metadata-reset-range (%space-forwarding space) (%space-range space))
  (values))

(defun %reserve-semispace-copy-destination (space cycle start model)
  (let* ((destination (%copying-destination space cycle start))
         (bytes (object-size model start))
         (alignment (object-alignment model start))
         (quantum (%space-packing-quantum space)))
    (unless (and (typep bytes '(integer 1 *))
                 (%positive-power-of-two-p alignment)
                 (<= alignment quantum))
      (return-from %reserve-semispace-copy-destination
        (values nil nil nil nil :fatal-invariant)))
    (let ((allocator (%space-allocator destination))
          (charged (%align-up bytes quantum)))
      (multiple-value-bind (address success-p)
          (allocate-raw allocator charged quantum (object-kind model start))
        (if success-p
            (values destination address bytes allocator nil)
            (values nil nil nil nil :capacity-exhausted))))))

(defun %trace-copy-object (space context start reserve-destination)
  ;; RESERVE-DESTINATION is a top-level private function, called only for the
  ;; first claimant.  It returns destination, address, bytes, owned allocator,
  ;; and failure reason.  A NIL reason means success.  The allocator is non-NIL
  ;; only if this call owns a successful ALLOCATE-RAW reservation; a promotion
  ;; address reserved by plan preflight transfers no allocator reservation.
  (multiple-value-bind (status claim reservation)
      (trace-claim-object context space start)
    (case status
      (:seen
       (unless (eq :complete (trace-await-claim context space start))
         (trace-fail context :fatal-invariant)
         (return-from %trace-copy-object start))
       (or (metadata-ref (%space-forwarding space) (%forwarding-key space start))
           (progn (trace-fail context :fatal-invariant) start)))
      (:failed start)
      (:first
       (let* ((cycle (trace-context-cycle context))
              (model (%space-model space)))
         ;; A known reservation refusal can abandon this exact claim.  Any
         ;; unknown exit, including after initialization or start publication,
         ;; escapes to the cycle owner with its destination/receipt intact.
         (multiple-value-bind (destination address bytes owned-allocator reason)
             (funcall reserve-destination space cycle start model)
           (when reason
             (trace-abandon-object context claim reservation reason)
             (return-from %trace-copy-object start))
           (let* ((kind (object-kind model start))
                  (descriptor (object-kind-descriptor model kind))
                  (new (initialize-object model address kind bytes descriptor)))
             (copy-object-representation model start new)
             (metadata-set (%space-object-start-map destination) address 1)
             ;; Forwarding becomes visible only after the destination ABI and
             ;; authoritative object-start fact exist.
             (metadata-set (%space-forwarding space)
                           (%forwarding-key space start) new)
             (setf (%cycle-forwarding-published-p cycle) t)
             (when owned-allocator (%commit-raw-allocation owned-allocator))
             (unless (%record-cycle-movement cycle start new)
               (trace-fail context :post-publication-failure)
               (return-from %trace-copy-object start))
             (%cycle-counter-incf cycle :bytes-moved bytes)
             (unless (eq :complete
                         (trace-commit-object context claim reservation destination new))
               (trace-fail context :post-publication-failure)
               (return-from %trace-copy-object start))
             new)))))))

(defmethod reserve-copy-destination
    ((plan sequential-runtime-plan) source-space cycle start model)
  (declare (ignore plan))
  (%reserve-semispace-copy-destination source-space cycle start model))

(defun %reserve-configured-copy-destination (space cycle start model)
  (reserve-copy-destination (%cycle-plan cycle) space cycle start model))

(defmethod trace-object ((space copying-space)
                         (context sequential-trace-context) start)
  (%trace-copy-object space context start #'%reserve-configured-copy-destination))

(defmethod object-live-p ((space copying-space) cycle reference)
  (declare (ignore cycle))
  (let ((model (%space-model space)))
    (if (not (valid-reference-p model reference))
        nil
        (multiple-value-bind (start descriptor) (normalize-reference model reference)
          (declare (ignore descriptor))
          (and (%space-contains-address-p space (reference-address model start))
               (or (metadata-ref (%space-forwarding space)
                                 (%forwarding-key space start))
                   nil))))))

(defun %stage-semispace-retirement (cycle address)
  (let* ((space (%cycle-current-retirement-space cycle))
         (model (%space-model space))
         (index (%cycle-retirement-count cycle)))
    (when (>= index (length (%cycle-retirement-starts cycle)))
      (trace-fail (%cycle-trace cycle) :capacity-exhausted)
      (return-from %stage-semispace-retirement (values)))
    (let ((start (reference-from-start model space address)))
      (setf (aref (%cycle-retirement-starts cycle) index) start)
      (incf (%cycle-retirement-count cycle))
      (unless (object-live-p space cycle start)
        (unless (%record-cycle-death cycle space start)
          (trace-fail (%cycle-trace cycle) :capacity-exhausted)))))
  (values))

(defmethod visit-metadata-entry ((cycle sequential-cycle) address value)
  (declare (ignore value)) (%stage-semispace-retirement cycle address))

(defmethod reclaim-space ((space copying-space) cycle)
  ;; Enumerate every source representation while authoritative starts still
  ;; exist.  The callback cannot mutate traversed metadata, so actual clear and
  ;; retirement remain a later closed commit obligation.
  (when (eq (%copying-role space) :allocation)
    (setf (%copying-retirement-begin space) (%cycle-retirement-count cycle))
    (setf (%cycle-current-retirement-space cycle) space)
    (metadata-map-present (%space-object-start-map space) (%space-range space)
                          cycle)
    (setf (%cycle-current-retirement-space cycle) nil)
    (setf (%copying-retirement-end space) (%cycle-retirement-count cycle))
    (when (%trace-failed-reason (%cycle-trace cycle))
      (return-from reclaim-space
        (values :failed (%trace-failed-reason (%cycle-trace cycle))))))
  ;; Equal Q-charged extents make destination capacity order-independent.
  ;; Copy allocation already checked every bound before forwarding.
  (values :ready nil))

(defmethod cancel-reclaim-space ((space copying-space) cycle)
  (declare (ignore cycle))
  (setf (%copying-candidate-role space) nil
        (%copying-retirement-begin space) 0
        (%copying-retirement-end space) 0)
  (values))

(defmethod finish-space ((space copying-space) cycle)
  (when (eq (%copying-role space) :allocation)
    (metadata-reset-range (%space-object-start-map space) (%space-range space))
    ;; The authoritative clear precedes bounded retirement of every source
    ;; representation, not only live objects that have movement records.
    (loop for index from (%copying-retirement-begin space)
          below (%copying-retirement-end space)
          do
      ;; Do not normalize or ask the public model for an address after the
      ;; authoritative start range has been cleared.
      (retire-object-representation
       (%space-model space) (aref (%cycle-retirement-starts cycle) index)))
    (metadata-reset-range (%space-forwarding space) (%space-range space))
    (let ((allocator (%space-allocator space)))
      (setf (%allocator-cursor allocator) (%space-base space)
            (%allocator-last-valid-p allocator) nil))
    (setf (%copying-role space) :reserve))
  (when (%copying-candidate-role space)
    (setf (%copying-role space) (%copying-candidate-role space)
          (%copying-candidate-role space) nil))
  (values))

(defmethod prepare-promotion-space ((space copying-space) cycle)
  (unless (eq (%copying-role space) :allocation)
    (%runtime-reject :fatal-invariant))
  (let ((active (%space-allocator space))
        (shadow (%space-promotion-allocator space)))
    (setf (%allocator-cursor shadow) (%allocator-cursor active)
          (%allocator-limit shadow) (%allocator-limit active)
          (%allocator-last-valid-p shadow) nil
          (%space-promotion-cycle space) cycle))
  (values :complete nil))

(defmethod promotion-reclamation-admitted-p
    ((space copying-space) cycle population-bound)
  (declare (ignore cycle))
  (and (typep population-bound '(integer 0 *))
       (<= population-bound (/ (%space-extent space)
                               (%space-packing-quantum space)))))

(defmethod reclaim-promotion-space ((space copying-space) cycle)
  (unless (eq cycle (%space-promotion-cycle space))
    (%runtime-reject :fatal-invariant))
  ;; Reserved but unoccupied extents remain charged until the next full copy.
  ;; A minor does not judge mature liveness or alter its source/destination role.
  (values :ready nil))

(defmethod finish-promotion-space ((space copying-space) cycle)
  (unless (eq cycle (%space-promotion-cycle space))
    (%runtime-reject :fatal-invariant))
  (setf (%allocator-cursor (%space-allocator space))
        (%allocator-cursor (%space-promotion-allocator space))
        (%allocator-last-valid-p (%space-allocator space)) nil
        (%space-promotion-cycle space) nil)
  (values))

(defclass semispace-plan (sequential-runtime-plan) ())

(defmethod %plan-required-work-capacity ((plan semispace-plan))
  ;; Only one copying role can be a source domain during a cycle.
  (loop for space in (%plan-spaces plan)
        maximize (ceiling (%space-extent space)
                          (%space-packing-quantum space))))

(defmethod %trace-plan-direct-index ((plan semispace-plan) context space address)
  ;; The two equal roles are mutually exclusive source domains. Their direct
  ;; claim cells share offset zero across cycles.
  (when (member space (%plan-spaces plan) :test #'eq)
    (%trace-index-in-space context 0 space address)))

(defmethod component-constraints ((plan semispace-plan))
  (let ((spaces (%plan-spaces plan)))
    (list (make-construction-constraint
           plan :equal-extent
           (mapcar (lambda (space) (list :placement (%space-placement-id space)))
                   spaces)
           :description "SemiSpace ranges have equal Q-charged capacity"))))

(defun make-semispace-plan (&key from-space to-space root-client coordinator
                              diagnostics registry trace-capacity
                              conditional-capacity finalizer-capacity
                              packing-quantum allocation-routes
                              movement-participants)
  (unless (and (%positive-power-of-two-p packing-quantum)
               (typep from-space 'copying-space)
               (typep to-space 'copying-space)
               (= (%space-extent from-space) (%space-extent to-space))
               (= (%space-packing-quantum from-space) packing-quantum)
               (= (%space-packing-quantum to-space) packing-quantum)
               (%copying-pair-compatible-p from-space to-space)
               (eq (%copying-role from-space) :allocation)
               (eq (%copying-role to-space) :reserve))
    (%runtime-reject :invalid-semispace-pair))
  (let ((plan
          (%make-space-plan
           'semispace-plan :semispace :spaces (list from-space to-space)
           :root-client root-client :coordinator coordinator :diagnostics diagnostics
           :registry registry :trace-capacity trace-capacity
           :conditional-capacity conditional-capacity
           :finalizer-capacity finalizer-capacity :packing-quantum packing-quantum
           :allocation-routes (or allocation-routes
                                  (list (list :default from-space :all)))
           :movement-participants movement-participants)))
    (%set-copying-pair from-space to-space)
    (%set-copying-pair to-space from-space)
    plan))

;;; ------------------------------------------------------------------
;;; Marking spaces.
;;;
;;; MarkSweep and Immix both retain one logical mark map and share the exact
;;; claim/mark/commit trace protocol and the mark-based liveness test.  Those
;;; live here once; each concrete space supplies its own reclamation.

(defclass marking-space (runtime-space)
  ((marks :initarg :marks :reader %space-marks)))

(defgeneric space-marks (space))
(defmethod space-marks ((space marking-space)) (%space-marks space))

(defmethod component-dependencies ((space marking-space))
  (append (call-next-method) (list (%space-marks space))))

(defmethod %space-in-cycle-scope-p ((space marking-space) cycle start)
  ;; The trace owner already checked its frozen physical-space selection.
  ;; Exact per-start policies may further narrow this judgment in a subclass.
  (declare (ignore space cycle start)) t)

(defmethod trace-object ((space marking-space)
                         (context sequential-trace-context) start)
  (multiple-value-bind (status claim reservation)
      (trace-claim-object context space start)
    (case status
      (:seen start)
      (:failed start)
      (:first
       ;; The claim and mark remain owned if a client operation escapes.
       ;; A signalled error is not evidence that publication can be undone.
       (metadata-set-bit (%space-marks space)
                         (reference-address (%space-model space) start))
       (if (eq :complete (trace-commit-object context claim reservation space start))
           start
           (progn (trace-fail context :fatal-invariant) start))))))

(defmethod object-live-p ((space marking-space) cycle reference)
  (declare (ignore cycle))
  (let ((model (%space-model space)))
    (if (not (valid-reference-p model reference))
        nil
        (multiple-value-bind (start descriptor) (normalize-reference model reference)
          (declare (ignore descriptor))
          (and (%space-contains-address-p space (reference-address model start))
               (marks-active-p (%space-marks space)
                               (reference-address model start)))))))

;;; ------------------------------------------------------------------
;;; MarkSweep.

(defclass marksweep-space (marking-space promotion-space)
  ((descriptor-capacity :initarg :descriptor-capacity
                        :reader %marksweep-descriptor-capacity)
   (free-resource-id :initform (gensym "MARKSWEEP-FREE-")
                     :reader %marksweep-free-resource-id)
   (active-starts :initform nil :accessor %marksweep-active-starts)
   (active-limits :initform nil :accessor %marksweep-active-limits)
   (candidate-starts :initform nil :accessor %marksweep-candidate-starts)
   (candidate-limits :initform nil :accessor %marksweep-candidate-limits)
   (candidate-count :initform 0 :accessor %marksweep-candidate-count)
   (candidate-ready-p :initform nil :accessor %marksweep-candidate-ready-p)
   (reclaim-cycle :initform nil :accessor %marksweep-reclaim-cycle)
   (preserve-all-p :initform nil :accessor %marksweep-preserve-all-p)
   (reclaim-cursor :initform 0 :accessor %marksweep-reclaim-cursor)
   (reclaim-free-start :initform 0 :accessor %marksweep-reclaim-free-start)
   (reclaim-callback :initform nil :accessor %marksweep-reclaim-callback)))

(defmethod deactivate-component :after ((space marksweep-space) context)
  (declare (ignore context))
  (setf (%marksweep-active-starts space) nil (%marksweep-active-limits space) nil
        (%marksweep-candidate-starts space) nil (%marksweep-candidate-limits space) nil
        (%marksweep-reclaim-cycle space) nil) (values))

(defmethod component-resources ((space marksweep-space))
  (let ((entries (* 4 (%marksweep-descriptor-capacity space))))
    (append (call-next-method)
            (list (make-resource-contribution
                   space (%marksweep-free-resource-id space) :runtime-index-vector
                   :minimum-physical-bytes (+ 16 (* 8 entries))
                   :logical-entry-bound entries
                   :auxiliary-bytes 1024 :allocation-context :construction-only
                   :exhaustion-action :reject-before-publication)))))

(defmethod initialize-component :after ((space marksweep-space) context)
  (let ((capacity (%marksweep-descriptor-capacity space)))
    (multiple-value-bind (handle present-p physical entries auxiliary)
        (construction-resource context (%marksweep-free-resource-id space))
      (unless (and present-p (typep handle 'simple-vector)
                   (>= physical (+ 16 (* 8 (* 4 capacity))))
                   (>= auxiliary 1024)
                   (>= entries (* 4 capacity))
                   (>= (length handle) (* 4 capacity)))
        (%runtime-reject :free-descriptor-capacity))
      (setf (%marksweep-active-starts space)
            (make-array capacity :displaced-to handle)
            (%marksweep-active-limits space)
            (make-array capacity :displaced-to handle
                        :displaced-index-offset capacity)
            (%marksweep-candidate-starts space)
            (make-array capacity :displaced-to handle
                        :displaced-index-offset (* 2 capacity))
            (%marksweep-candidate-limits space)
            (make-array capacity :displaced-to handle
                        :displaced-index-offset (* 3 capacity))))
    (let ((allocator (make-instance 'free-list-runtime-allocator :space space)))
      (setf (aref (%marksweep-active-starts space) 0) (%space-base space)
            (aref (%marksweep-active-limits space) 0) (%space-limit space)
            (%free-starts allocator) (%marksweep-active-starts space)
            (%free-limits allocator) (%marksweep-active-limits space)
            (%free-count allocator) 1
            (%space-allocator space) allocator)
      (%register-resource-auxiliary context (%space-state-resource-id space)
                                    allocator))
    (setf (%space-promotion-allocator space)
          (make-instance 'free-list-runtime-allocator :space space))
    (%register-resource-auxiliary context (%space-state-resource-id space)
                                  (%space-promotion-allocator space))
    (setf (%marksweep-reclaim-callback space)
          (lambda (key value)
            (declare (ignore value))
            (%marksweep-visit-start space key)))
    (dolist (object (list (%marksweep-active-starts space)
                          (%marksweep-active-limits space)
                          (%marksweep-candidate-starts space)
                          (%marksweep-candidate-limits space)
                          (%marksweep-reclaim-callback space)))
      (%register-resource-auxiliary context (%marksweep-free-resource-id space)
                                    object)))
  (metadata-reset-range (%space-object-start-map space) (%space-range space))
  (metadata-reset-range (%space-marks space) (%space-range space))
  (values))

(defun make-marksweep-space (&key name object-start-map marks extent
                               packing-quantum descriptor-capacity)
  (unless (and (typep descriptor-capacity '(integer 1 *))
               (typep extent '(integer 1 *))
               (%positive-power-of-two-p packing-quantum)
               (zerop (mod extent packing-quantum)))
    (%runtime-reject :invalid-marksweep-space))
  (make-instance 'marksweep-space :name name
                 :object-start-map object-start-map :marks marks
                 :extent extent :packing-quantum packing-quantum
                 :descriptor-capacity descriptor-capacity))

(defmethod prepare-space ((space marksweep-space) cycle)
  (declare (ignore cycle))
  ;; A stopped cycle prepares a fresh logical mark epoch without changing the
  ;; allocation map.  A bit map retires by clearing; an epoch map advances a
  ;; counter and leaves stale bits physically set but inactive.
  (marks-retire (%space-marks space))
  (setf (%marksweep-candidate-count space) 0
        (%marksweep-candidate-ready-p space) nil)
  (values))

(defun %marksweep-add-free (space start limit)
  (when (minusp (%marksweep-candidate-count space))
    (return-from %marksweep-add-free nil))
  (when (< start limit)
    (let ((index (%marksweep-candidate-count space)))
      (when (>= index (%marksweep-descriptor-capacity space))
        (return-from %marksweep-add-free nil))
      (setf (aref (%marksweep-candidate-starts space) index) start
            (aref (%marksweep-candidate-limits space) index) limit)
      (incf (%marksweep-candidate-count space))))
  t)

(defun %marksweep-reset-free-candidate (space cycle)
  "Begin a fresh free-interval candidate over SPACE for CYCLE."
  (setf (%marksweep-reclaim-cycle space) cycle
        (%marksweep-reclaim-cursor space) (%space-base space)
        (%marksweep-reclaim-free-start space) (%space-base space)
        (%marksweep-candidate-count space) 0
        (%marksweep-candidate-ready-p space) nil))

(defun %marksweep-close-free-candidate (space)
  "Append SPACE's trailing free interval.  Return T when it fit."
  (when (%marksweep-add-free space (%marksweep-reclaim-free-start space)
                             (%space-limit space))
    (setf (%marksweep-candidate-ready-p space) t)))

(defun %marksweep-publish-free-candidate (space)
  "Make SPACE's ready candidate authoritative; recycle the old maps."
  (unless (%marksweep-candidate-ready-p space)
    (%runtime-reject :fatal-invariant))
  (rotatef (%marksweep-active-starts space) (%marksweep-candidate-starts space))
  (rotatef (%marksweep-active-limits space) (%marksweep-candidate-limits space))
  (let ((allocator (%space-allocator space)))
    (setf (%free-starts allocator) (%marksweep-active-starts space)
          (%free-limits allocator) (%marksweep-active-limits space)
          (%free-count allocator) (%marksweep-candidate-count space)
          (%allocator-last-valid-p allocator) nil))
  (setf (%marksweep-candidate-ready-p space) nil)
  (values))

(defun %marksweep-visit-start (space address)
  ;; A negative count is this owner's private capacity-refusal receipt. Skip
  ;; later callbacks, without guessing whether an arbitrary ERROR was clean.
  (when (minusp (%marksweep-candidate-count space))
    (return-from %marksweep-visit-start (values)))
  (let* ((cycle (%marksweep-reclaim-cycle space))
         (model (%space-model space))
         ;; Canonical start encodings in the reference host are rebuilt by
         ;; normalizing an allocated base obtained from the map binding.
         (start (reference-from-start model space address))
         (bytes (object-size model start))
         (end (+ address (%align-up bytes (%space-packing-quantum space)))))
    (unless (and (>= address (%marksweep-reclaim-cursor space))
                 (> end address) (<= end (%space-limit space)))
      (%runtime-reject :fatal-invariant))
    (if (or (%marksweep-preserve-all-p space)
            (object-live-p space cycle start))
        (progn
          (unless (%marksweep-add-free space
                                       (%marksweep-reclaim-free-start space)
                                       address)
            (setf (%marksweep-candidate-count space) -1)
            (return-from %marksweep-visit-start (values)))
          (setf (%marksweep-reclaim-free-start space) end))
        (unless (%record-cycle-death cycle space start)
          (setf (%marksweep-candidate-count space) -1)
          (return-from %marksweep-visit-start (values))))
    (setf (%marksweep-reclaim-cursor space) end)))

(defun %marksweep-build-free-candidate (space cycle preserve-all-p)
  (%marksweep-reset-free-candidate space cycle)
  (setf (%marksweep-preserve-all-p space) preserve-all-p)
  (metadata-map-present (%space-object-start-map space)
                        (%space-range space)
                        (%marksweep-reclaim-callback space))
  (unless (%marksweep-close-free-candidate space)
    (setf (%marksweep-candidate-count space) 0)
    (return-from %marksweep-build-free-candidate
      (values :retained :capacity-exhausted)))
  ;; Unknown ERROR/THROW propagates to the cycle owner, which retains coverage
  ;; and all private candidates. It is not a capacity-refusal certificate.
  (values :ready nil))

(defmethod reclaim-space ((space marksweep-space) cycle)
  (%marksweep-build-free-candidate space cycle nil))

(defmethod prepare-promotion-space ((space marksweep-space) cycle)
  (let ((active (%space-allocator space))
        (shadow (%space-promotion-allocator space)))
    (setf (%free-starts shadow) (%marksweep-candidate-starts space)
          (%free-limits shadow) (%marksweep-candidate-limits space)
          (%free-count shadow) (%free-count active)
          (%allocator-last-valid-p shadow) nil)
    (dotimes (index (%free-count active))
      (setf (aref (%free-starts shadow) index)
            (aref (%free-starts active) index)
            (aref (%free-limits shadow) index)
            (aref (%free-limits active) index)))
    (setf (%space-promotion-cycle space) cycle))
  (values :complete nil))

(defmethod promotion-reclamation-admitted-p
    ((space marksweep-space) cycle population-bound)
  (declare (ignore cycle))
  (and (typep population-bound '(integer 0 *))
       (<= (1+ population-bound) (%marksweep-descriptor-capacity space))))

(defmethod reclaim-promotion-space ((space marksweep-space) cycle)
  (unless (eq cycle (%space-promotion-cycle space))
    (%runtime-reject :fatal-invariant))
  (%marksweep-build-free-candidate space cycle t))

(defmethod finish-promotion-space ((space marksweep-space) cycle)
  (unless (eq cycle (%space-promotion-cycle space))
    (%runtime-reject :fatal-invariant))
  (%marksweep-publish-free-candidate space)
  (setf (%space-promotion-cycle space) nil)
  (values))

(defmethod cancel-reclaim-space ((space marksweep-space) cycle)
  (declare (ignore cycle))
  (setf (%marksweep-candidate-ready-p space) nil
        (%marksweep-candidate-count space) 0)
  (values))

(defmethod finish-space ((space marksweep-space) cycle)
  (unless (%marksweep-candidate-ready-p space)
    (%runtime-reject :fatal-invariant))
  ;; Death enumeration was completely validated during preflight.  Clearing
  ;; authoritative starts is now a bounded non-failing commit obligation.
  (dotimes (index (%cycle-death-count cycle))
    (when (eq space (%runtime-space-ref (%cycle-death-spaces cycle) index))
      (let ((start (aref (%cycle-death-starts cycle) index)))
        (metadata-reset (%space-object-start-map space)
                        (reference-address (%space-model space) start))
        (retire-object-representation (%space-model space) start))))
  (%marksweep-publish-free-candidate space)
  (values))

(defclass marksweep-plan (sequential-runtime-plan) ())

(defun make-marksweep-plan (&key space root-client coordinator diagnostics registry
                              trace-capacity conditional-capacity
                              finalizer-capacity packing-quantum allocation-routes
                              movement-participants)
  (unless (and (typep space 'marksweep-space)
               (= (%space-packing-quantum space) packing-quantum))
    (%runtime-reject :invalid-marksweep-space))
  (%make-space-plan
   'marksweep-plan :marksweep :spaces (list space) :root-client root-client
   :coordinator coordinator :diagnostics diagnostics :registry registry
   :trace-capacity trace-capacity :conditional-capacity conditional-capacity
   :finalizer-capacity finalizer-capacity :packing-quantum packing-quantum
   :allocation-routes allocation-routes :movement-participants movement-participants))

;;; Owner-local carried checkpoint state.
(defun %checkpoint-object-end (space address)
  (let* ((model (%space-model space)) (reference (reference-from-start model space address))
         (bytes (and reference (object-size model reference)))
         (alignment (and reference (object-alignment model reference)))
         (quantum (%space-packing-quantum space)))
    (unless (and reference (valid-reference-p model reference)
                 (eql address (reference-address model reference))
                 (typep bytes '(integer 1 #.most-positive-fixnum))
                 (%positive-power-of-two-p alignment) (<= alignment quantum)
                 (zerop (mod address alignment))
                 (<= bytes (- (%space-limit space) address)))
      (return-from %checkpoint-object-end nil))
    (let ((end (+ address (%align-up bytes quantum))))
      (and (<= end (%space-limit space)) end))))

(defun %checkpoint-object-extents-valid-p (space)
  (let ((previous-end (%space-base space)) (map (%space-object-start-map space))
        (quantum (%space-packing-quantum space)))
    (multiple-value-bind (base limit granularity) (metadata-bounds map)
      (and (= base (%space-base space)) (= limit (%space-limit space))
           (<= granularity quantum)
           (loop for address from base below limit by granularity
                 for present = (metadata-ref map address) always
                   (and (member present '(0 1) :test #'eql)
                        (or (zerop present)
                            (let ((end (%checkpoint-object-end space address)))
                              (and (zerop (mod (- address base) quantum)) end
                                   (<= previous-end address)
                                   (progn (setf previous-end end) t))))))))))

(defun %checkpoint-no-object-overlap-p (space low high)
  (let ((map (%space-object-start-map space)))
    (multiple-value-bind (base limit granularity) (metadata-bounds map)
      (loop for address from base below limit by granularity always
        (or (not (eql 1 (metadata-ref map address)))
            (let ((end (%checkpoint-object-end space address)))
              (and end (or (<= end low) (>= address high)))))))))

(defun %checkpoint-bump-valid-p (space allocator)
  (and (eq (%allocator-space allocator) space)
       (not (%allocator-last-valid-p allocator))
       (= (%allocator-limit allocator) (%space-limit space))
       (<= (%space-base space) (%allocator-cursor allocator) (%space-limit space))
       (zerop (mod (- (%allocator-cursor allocator) (%space-base space))
                   (%space-packing-quantum space)))
       (%checkpoint-no-object-overlap-p space (%allocator-cursor allocator) (%space-limit space))))

(defun %checkpoint-freelist-valid-p (space allocator)
  (let ((capacity (%marksweep-descriptor-capacity space))
        (base (%space-base space)) (limit (%space-limit space))
        (free-bytes 0) (object-bytes 0) (previous (%space-base space)))
    (and (eq (%allocator-space allocator) space) (not (%allocator-last-valid-p allocator))
         (eq (%free-starts allocator) (%marksweep-active-starts space))
         (eq (%free-limits allocator) (%marksweep-active-limits space))
         (%checkpoint-vector-p (%free-starts allocator) capacity)
         (%checkpoint-vector-p (%free-limits allocator) capacity)
         (%checkpoint-natural-p (%free-count allocator) capacity)
         (loop for i below (%free-count allocator)
               for low = (aref (%free-starts allocator) i)
               for high = (aref (%free-limits allocator) i) always
                 (and (<= base previous low high limit)
                      (zerop (mod (- low base) (%space-packing-quantum space)))
                      (zerop (mod (- high base) (%space-packing-quantum space)))
                      (%checkpoint-no-object-overlap-p space low high)
                      (progn (incf free-bytes (- high low)) (setf previous high) t)))
         (multiple-value-bind (mb ml granularity) (metadata-bounds (%space-object-start-map space))
           (loop for address from mb below ml by granularity do
             (when (eql 1 (metadata-ref (%space-object-start-map space) address))
               (incf object-bytes (- (%checkpoint-object-end space address) address))))
           (= (+ free-bytes object-bytes) (- limit base))))))

(%define-settled-checkpoint-owner semispace-space)
(%define-settled-checkpoint-owner marksweep-space)
(%define-settled-checkpoint-owner semispace-plan)
(%define-settled-checkpoint-owner marksweep-plan)

(defmethod checkpoint-owner-valid-p ((space runtime-space) configuration mode)
  (%checkpoint-valid-result
   (and (eq mode :settled)
        (eq (%space-configuration space) configuration)
        (eq (%space-model space) (configuration-object-model configuration))
        (member space (%plan-spaces (configuration-plan configuration)) :test #'eq)
        (find (%space-object-start-map space) (%configuration-component-order configuration) :test #'eq)
        (%positive-power-of-two-p (%space-packing-quantum space))
        (%checkpoint-object-extents-valid-p space))))
(defmethod checkpoint-owner-valid-p ((space marking-space) configuration mode)
  (%checkpoint-with-valid-base
    (find (%space-marks space) (%configuration-component-order configuration) :test #'eq)))
(defmethod checkpoint-owner-valid-p :around ((space promotion-space) configuration mode)
  (if (%space-promotion-cycle space) (values nil :restore-failed)
      (call-next-method)))
(defmethod checkpoint-owner-valid-p ((space marksweep-space) configuration mode)
  (%checkpoint-with-valid-base
    (not (%marksweep-candidate-ready-p space))
    (%checkpoint-freelist-valid-p space (%space-allocator space))))
(defmethod checkpoint-owner-valid-p ((space copying-space) configuration mode)
  (let ((partner (copying-partner space)))
    (%checkpoint-with-valid-base
          partner (not (eq partner space))
          (eq (copying-partner partner) space)
          (member partner (%plan-spaces (configuration-plan configuration)) :test #'eq)
          (member (copying-role space) '(:allocation :reserve))
          (not (eq (copying-role space) (copying-role partner)))
          (null (%copying-candidate-role space))
          (find (%space-forwarding space) (%configuration-component-order configuration) :test #'eq)
          (%checkpoint-bump-valid-p space (%space-allocator space))
          (or (eq (copying-role space) :allocation)
              (= (%allocator-cursor (%space-allocator space)) (%space-base space)))
          (multiple-value-bind (base limit granularity) (metadata-bounds (%space-forwarding space))
            (loop for key from base below limit by granularity
                  always (null (metadata-ref (%space-forwarding space) key)))))))
