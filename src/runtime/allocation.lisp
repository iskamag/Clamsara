;;;; Mutator binding and exact sequential allocation retry protocol.
(in-package #:clamsara)

(defun %allocation-route (plan domain)
  (find domain (%plan-allocation-routes plan) :key #'first :test #'eql))

(defun %route-space (plan route)
  (let ((declared (second route)))
    (if (typep declared 'copying-space)
        (let ((active (if (eq (copying-role declared) :allocation)
                          declared (copying-partner declared))))
          (unless (and active (eq (copying-role active) :allocation)
                       (member active (%plan-spaces plan) :test #'eq))
            (%runtime-reject :fatal-invariant))
          active)
        declared)))

(defmethod bind-mutator (configuration execution allocation-domain)
  (let* ((plan (%configuration-runtime-plan configuration))
         (route (%allocation-route plan allocation-domain)))
    (%require-ordinary-runtime-entry plan)
    (unless route (%runtime-reject :invalid-kind))
    (when (= (%plan-next-context-generation plan) most-positive-fixnum)
      (%runtime-reject :generation-exhausted))
    (when (= (%plan-active-context-count plan) most-positive-fixnum)
      (%runtime-reject :insufficient-reserve))
    (let* ((barrier (configuration-barrier configuration))
           (barrier-count (length (%barrier-contributions barrier)))
           (space (%route-space plan route))
           (context
             (make-instance
              'sequential-execution-context
              :configuration configuration :plan plan :execution execution
              :allocation-domain allocation-domain
              :allocator (%space-allocator space)
              :generation (incf (%plan-next-context-generation plan))
              :refill-request (make-array 3 :initial-element nil)
              :barrier-reservations
              (make-array barrier-count :initial-element nil)
              :barrier-reserved-p
              (make-array barrier-count :initial-element nil))))
      ;; Publication follows complete context provisioning.
      (setf (%context-next context) (%plan-contexts plan)
            (%plan-contexts plan) context)
      (incf (%plan-active-context-count plan))
      context)))

(defun %unlink-plan-context (plan context)
  (let ((current (%plan-contexts plan)) (previous nil))
    (dotimes (unused (%plan-active-context-count plan))
      (declare (ignorable unused))
      (unless (typep current 'sequential-execution-context)
        (%runtime-reject :fatal-invariant))
      (when (eq current context)
        (if previous
            (setf (%context-next previous) (%context-next current))
            (setf (%plan-contexts plan) (%context-next current)))
        (setf (%context-next current) nil)
        (return-from %unlink-plan-context (values)))
      (setf previous current current (%context-next current)))
    (%runtime-reject :fatal-invariant)))

(defmethod unbind-mutator (configuration
                           (context sequential-execution-context))
  (let ((plan (%configuration-runtime-plan configuration)))
    (unless (and (eq configuration (%context-configuration context))
                 (eq plan (%context-plan context)))
      (%runtime-reject :foreign-context))
    (case (%context-state context)
      (:unbound :already-unbound)
      (:bound
       (when (or (plusp (%context-finalizer-depth context))
                 (and (%context-allocator context)
                      (%allocator-last-valid-p (%context-allocator context)))
                 (%plan-admission-closed-p plan)
                 (not (eq (%context-barrier-state context) :idle))
                 (member (%plan-state plan)
                         '(:collecting :retained :fatal :checkpoint :checkpoint-inactive))
                 (and (%plan-coordinator plan)
                      (not (collector-execution-admitted-p (%plan-coordinator plan) plan))))
         (return-from unbind-mutator :retry))
       (%unlink-plan-context plan context)
       (setf (%context-state context) :unbound
             (%context-allocator context) nil
             (%context-cursor context) 0
             (%context-limit context) 0)
       (fill (%context-refill-request context) nil)
       (fill (%context-barrier-reservations context) nil)
       (fill (%context-barrier-reserved-p context) nil)
       (decf (%plan-active-context-count plan))
       :unbound)
      (otherwise (%runtime-reject :fatal-invariant)))))

(defun %validate-allocation (context kind bytes alignment descriptor)
  (let* ((configuration (%context-configuration context))
         (model (configuration-object-model configuration))
         (plan (%context-plan context))
         (maximum (%context-target-maximum
                   (configuration-construction-context configuration)))
         (expected (handler-case (object-kind-descriptor model kind)
                     (error () nil))))
    (cond ((or (null expected) (not (eq expected descriptor))) :invalid-kind)
          ((not (typep bytes '(integer 1 *))) :invalid-size)
          ((not (%positive-power-of-two-p alignment)) :invalid-alignment)
          ((> alignment (%plan-packing-quantum plan)) :invalid-alignment)
          ;; Check the rounded charge in the target domain before any raw
          ;; reservation, refill or collection.  CL integers do not wrap.
          ((> bytes (- maximum (1- (%plan-packing-quantum plan))))
           :arithmetic-overflow)
          ((null (%allocation-route plan (%context-domain context))) :invalid-kind)
          (t (object-allocation-rejection
              model expected bytes alignment)))))

(defun %attempt-object-allocation (context kind bytes descriptor)
  (let* ((configuration (%context-configuration context))
         (model (configuration-object-model configuration))
         (plan (%context-plan context))
         (route (%allocation-route plan (%context-domain context)))
         (space (%route-space plan route))
         (allocator (%space-allocator space))
         (charged (%align-up bytes (%plan-packing-quantum plan))))
    (setf (%context-allocator context) allocator)
    ;; A known pre-entry refusal owns no new effects. In particular, a nested
    ;; busy request must not poison its enclosing successful reservation.
    (%check-raw-allocation-barrier-boundary allocator)
    (let ((settled-p nil))
      (unwind-protect
          (multiple-value-bind (address success-p)
              (allocate-raw allocator charged (%plan-packing-quantum plan) kind)
            (%require-ordinary-runtime-entry plan)
            (unless success-p
              (when (%allocator-last-valid-p allocator)
                (%runtime-reject :fatal-invariant))
              (setf settled-p t)
              (return-from %attempt-object-allocation (values nil nil)))
            (unless (%allocator-last-valid-p allocator)
              (%runtime-reject :fatal-invariant))
            (%prepare-allocation-metadata space context address charged)
            (%require-ordinary-runtime-entry plan)
              (let ((reference
                      (initialize-object model address kind bytes descriptor)))
                (unless (and (valid-reference-p model reference)
                             (= address (reference-address model reference)))
                  (%runtime-reject :fatal-invariant))
                ;; A nested callback may have closed admission and caught its
                ;; own diagnostic. It cannot make this outer entry succeed.
                (%require-ordinary-runtime-entry plan)
                (metadata-set (%space-object-start-map space) address 1)
                (unless (reference-value-valid-p model reference)
                  (%runtime-reject :fatal-invariant))
                (%finish-allocation-metadata space context reference)
                (%require-ordinary-runtime-entry plan)
                ;; The start admits scanning the initialized representation;
                ;; space-owned refinement completes before the raw claim ends.
                (%commit-raw-allocation allocator)
                (setf settled-p t)
                (values reference t)))
          (unless settled-p
            ;; Callbacks may have effected reservation, initialization or publication
            ;; before ERROR, THROW or another nonlocal exit. No returned
            ;; receipt proves which effects happened. Keep the raw claim and
            ;; all representations/facts; never guess rollback from locals
            ;; assigned only after a callback returns. Preserve the original
            ;; exit while closing every ordinary route.
            (setf (%plan-state plan) :fatal)
            (close-collector-admission plan :fatal-invariant))))))

(defun %automatic-success-p (status outcome)
  (and (eq status :complete) (eq outcome :complete)))

(defmethod allocate-object ((context sequential-execution-context)
                            kind bytes alignment descriptor)
  (unless (eq (%context-state context) :bound)
    (%runtime-reject :foreign-context))
  (%require-ordinary-runtime-entry (%context-plan context))
  (let ((validation (%validate-allocation context kind bytes alignment descriptor)))
    (when validation
      (return-from allocate-object (values nil :failed validation))))
  ;; Stage 1: current local allocator.
  (multiple-value-bind (reference success-p)
      (%attempt-object-allocation context kind bytes descriptor)
    (when success-p
      (return-from allocate-object (values reference :allocated nil))))
  ;; Stage 2: one refill attempt.  The reference sequential allocator has no
  ;; hidden refill source, but the protocol call is still made exactly once.
  (let ((request (%context-refill-request context)))
    (setf (aref request 0) bytes
          (aref request 1) alignment
          (aref request 2) kind)
    (when (refill-mutator (%context-allocator context) context request)
      (multiple-value-bind (reference success-p)
        (%attempt-object-allocation context kind bytes descriptor)
        (when success-p
          (return-from allocate-object (values reference :allocated nil))))))
  (let* ((plan (%context-plan context))
         (route (%allocation-route plan (%context-domain context)))
         (route-scope (third route)))
    ;; Stage 3: configured route collection and one retry only after COMPLETE.
    (multiple-value-bind (status outcome)
        (automatic-collect (%context-configuration context) route-scope
                           :allocation-route)
      (when (%automatic-success-p status outcome)
        (multiple-value-bind (reference success-p)
            (%attempt-object-allocation context kind bytes descriptor)
          (when success-p
            (return-from allocate-object (values reference :allocated nil)))))
      ;; A retained cycle stops escalation only when it actually retained the
      ;; stop.  A clean pre-effect failure reopens the plan and holds nothing,
      ;; so a distinct full collection may still recover it (the ladder's
      ;; "full collection" arm).  A genuinely retained stop never escalates.
      ;; This is the deliberate policy the generational minor needs: a minor
      ;; that cannot reserve promotion capacity before tracing leaves the plan
      ;; :open with the stop released, and a full collection (a major) needs no
      ;; promotion room, so it recovers the heap instead of deadlocking.
      (let ((escalate-p
              (and (not (eq route-scope :all))
                   (if (eq status :retained)
                       (eq :open (%plan-state plan))
                       t))))
        (unless escalate-p
          (when (eq status :retained)
            (return-from allocate-object (values nil :failed outcome))))
        ;; Rejection does not count as permission to retry, but a distinct full
        ;; scope is still attempted once when construction admits it.
        (when escalate-p
          (multiple-value-bind (full-status full-outcome)
              (automatic-collect (%context-configuration context) :all
                                 :allocation-full)
            (when (eq full-status :retained)
              (return-from allocate-object (values nil :failed full-outcome)))
            (when (%automatic-success-p full-status full-outcome)
              (multiple-value-bind (reference success-p)
                  (%attempt-object-allocation context kind bytes descriptor)
                (when success-p
                  (return-from allocate-object
                    (values reference :allocated nil))))))))
      (values nil :failed :heap-exhausted))))
