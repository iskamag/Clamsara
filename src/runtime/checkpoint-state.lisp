;;;; Frozen owner graph orchestration and runtime plan state.
(in-package #:clamsara)

(defun %checkpoint-contexts-valid-p (plan)
  (let ((count 0) (configuration (%plan-configuration plan)) (previous nil))
    (loop for context = (%plan-contexts plan) then (%context-next context) while context do
      (when (>= count (%plan-active-context-count plan)) (return-from %checkpoint-contexts-valid-p nil))
      (unless (and (eq (%context-state context) :bound)
                   (eq (%context-configuration context) configuration) (eq (%context-plan context) plan)
                   (typep (%context-generation context) '(integer 1 #.most-positive-fixnum))
                   (<= (%context-generation context) (%plan-next-context-generation plan))
                   ;; Bind publishes a fresh monotone generation at the head;
                   ;; unbind only removes links. Strict descent proves unique
                   ;; identities and rejects reordered/cyclic carried lists.
                   (or (null previous) (< (%context-generation context) previous))
                   (= (length (%context-barrier-reservations context))
                      (1- (length (%configuration-barrier-owner-indices configuration))))
                   (= (length (%context-barrier-reserved-p context))
                      (length (%context-barrier-reservations context)))
                   (eq (%context-barrier-state context) :idle) (zerop (%context-finalizer-depth context))
                   (notany #'identity (%context-barrier-reserved-p context))
                   (notany #'identity (%context-barrier-reservations context))
                   (let* ((route (%allocation-route plan (%context-domain context)))
                          (space (and route (%route-space plan route))))
                     ;; A copying context may retain its old allocator cache;
                     ;; each allocation refreshes it from the admitted route.
                     (and space (%context-allocator context)
                          (let ((cached (%allocator-space (%context-allocator context))))
                            (or (eq cached space)
                                (and (typep space 'copying-space)
                                     (eq cached (copying-partner space))))))))
        (return-from %checkpoint-contexts-valid-p nil))
      (setf previous (%context-generation context)) (incf count))
    (and (%checkpoint-natural-p (%plan-next-context-generation plan))
         (= count (%plan-active-context-count plan)))))

(defun %checkpoint-cycle-history-phase-p (cycle)
  ;; Abort before publication preserves its last reached phase. Commit failure
  ;; never reopens; :RECLAIM/CORRECT is therefore not an idle historical phase.
  (case (%cycle-phase cycle)
    ((nil) (and (null (%cycle-configuration cycle))
                (zerop (%trace-generation (%cycle-trace cycle)))
                (not (%cycle-forwarding-published-p cycle))
                (not (%cycle-commit-started-p cycle))))
    (:release (%cycle-commit-started-p cycle))
    ((:preparing :roots :weak-closure :finalizer-retention)
     (and (not (%cycle-forwarding-published-p cycle))
          (not (%cycle-commit-started-p cycle))
          (or (eq (%cycle-phase cycle) :preparing) (%cycle-retained-reason cycle))))
    (otherwise nil)))

(defun %checkpoint-cycle-spaces-valid-p (plan cycle)
  ;; Validate carried references without consulting the live selection owner.
  (let ((selected (%cycle-spaces cycle))
        (remaining (%plan-spaces plan))
        (ended-p nil))
    (and (%checkpoint-vector-p selected (length remaining))
         (loop for space across selected always
           (if (null space)
               (progn (setf ended-p t) t)
               (and (not ended-p)
                    (progn
                      (loop while (and remaining (not (eq space (car remaining))))
                            do (setf remaining (cdr remaining)))
                      (when remaining
                        (setf remaining (cdr remaining)) t))))))))

(defun %checkpoint-trace-states-valid-p (trace)
  ;; Old generations are inert scratch. A future generation is not: it could
  ;; become a false :seen claim after recovery advances the trace generation.
  (and (%checkpoint-natural-p (%trace-generation trace)
                              (%trace-maximum-generation trace))
       (loop for encoded across (%trace-states trace) always
         (or (null encoded)
             (and (typep encoded '(integer 1 #.most-positive-fixnum))
                  (<= 1 (floor encoded 4) (%trace-generation trace))
                  (not (zerop (mod encoded 4))))))))

(defun %checkpoint-plan-resource-handle (plan identity)
  (loop for entry across (%configuration-capacity-account (%plan-configuration plan))
        when (eql identity (%capacity-account-entry-identity entry))
          return (%capacity-account-entry-handle entry)))

(defun %checkpoint-plan-index-handle (plan)
  (%checkpoint-plan-resource-handle plan (%plan-index-resource-id plan)))

(defun %runtime-object-plane (cycle index)
  ;; Fixed storage roles, not a callable/dispatch bank.
  (case index
    (0 (%trace-source-addresses (%cycle-trace cycle)))
    (1 (%trace-states (%cycle-trace cycle)))
    (2 (%trace-work-addresses (%cycle-trace cycle)))
    (3 (%cycle-movement-old cycle)) (4 (%cycle-movement-new cycle))
    (5 (%cycle-death-starts cycle)) (6 (%cycle-retirement-starts cycle))))

(defun %runtime-object-suffix-plane (cycle index)
  (case index
    (0 (%cycle-spaces cycle))
    (1 (%conditional-source cycle)) (2 (%conditional-kind cycle))
    (3 (%conditional-id cycle)) (4 (%conditional-original-key cycle))
    (5 (%conditional-original-value cycle)) (6 (%conditional-new-key cycle))
    (7 (%conditional-new-value cycle)) (8 (%conditional-clear-key-p cycle))
    (9 (%finalizer-token cycle)) (10 (%finalizer-original cycle))
    (11 (%finalizer-corrected cycle)) (12 (%finalizer-candidate-p cycle))
    (13 (%finalizer-index cycle))))

(defun %runtime-object-view-bound-p (view backing offset capacity &optional (element-type t))
  (and (vectorp view)
       (if (eq element-type t)
           (eq (array-element-type view) t)
           (and (equal element-type '(unsigned-byte 32))
                (not (eq (array-element-type view) t))
                (typep view '(array (unsigned-byte 32) (*)))))
       (eql capacity (length view))
       (multiple-value-bind (actual displacement) (array-displacement view)
         (and (eq actual backing) (eql displacement offset)))))

(defun %checkpoint-runtime-object-family-p (plan)
  (and (%runtime-object-resource-ids-valid-p plan)
       (%checkpoint-natural-p (%plan-trace-capacity plan))
       (%checkpoint-natural-p (%plan-conditional-capacity plan))
       (%checkpoint-natural-p (%plan-finalizer-capacity plan))
       (let ((cycle (%plan-cycle plan)) (ids (%plan-object-resource-ids plan)))
         (and
          (equal (%runtime-object-resource-representation plan 0)
                 (%runtime-object-resource-representation plan 2))
          (eq (not (null (typep (%cycle-trace cycle) 'relative-address-trace-context)))
              (equal '(simple-array (unsigned-byte 32) (*)) (%runtime-object-resource-representation plan 0)))
          (loop for i below 7 always
            (let ((handle (%checkpoint-plan-resource-handle plan (aref ids i))))
              (and (%runtime-object-resource-storage-p plan i handle)
                   (>= (length handle) (%plan-trace-capacity plan))
                   (not (eq handle (%checkpoint-plan-index-handle plan)))
                   ;; Distinct independent physical owners cannot alias.
                   (loop for j below i never
                     (eq handle (%checkpoint-plan-resource-handle plan (aref ids j))))
                   (%runtime-object-view-bound-p (%runtime-object-plane cycle i)
                                                 handle 0 (%plan-trace-capacity plan)
                                                 (%runtime-object-resource-element-type plan i)))))
          (let* ((handle (%checkpoint-plan-resource-handle plan (aref ids 7)))
                 (spaces (%cycle-spaces cycle))
                 (suffix (and (vectorp spaces) (array-displacement spaces)))
                 (expected (and (typep handle 'simple-vector)
                                (%runtime-object-resource-entry-count plan 7 (length handle))))
                 (offset 0))
            (and expected
                 (not (eq handle (%checkpoint-plan-index-handle plan)))
                 (loop for i below 7 never
                   (eq handle (%checkpoint-plan-resource-handle plan (aref ids i))))
                 (%runtime-object-view-bound-p suffix handle 0 expected)
                 (loop for i below 14
                       for count = (cond ((zerop i) (length (%plan-spaces plan)))
                                         ((<= i 8) (%plan-conditional-capacity plan))
                                         (t (%plan-finalizer-capacity plan))) always
                   (prog1 (%runtime-object-view-bound-p (%runtime-object-suffix-plane cycle i)
                                                        suffix offset count)
                     (incf offset count)))))))))

(defun %checkpoint-cycle-idle-p (plan)
  (let* ((cycle (%plan-cycle plan)) (trace (%cycle-trace cycle)))
    (and (eq (%cycle-plan cycle) plan) (%checkpoint-cycle-history-phase-p cycle)
         (%checkpoint-cycle-spaces-valid-p plan cycle)
         (null (%plan-retained-cycle plan))
         (not (%cycle-retained-p cycle)) (null (%cycle-stop-token cycle)) (null (%cycle-coverage cycle))
         (zerop (%plan-barrier-pin-count plan))
         (or (eq (%cycle-configuration cycle) (%plan-configuration plan))
             (and (null (%cycle-configuration cycle)) (null (%cycle-phase cycle))
                  (zerop (%trace-generation trace))))
         (eq (trace-context-cycle trace) cycle)
         (= (%trace-capacity trace) (%plan-trace-capacity plan))
         (%checkpoint-runtime-object-family-p plan)
         (%checkpoint-vector-p (%cycle-counts cycle) (length (%plan-counters plan)))
         (%runtime-space-family-valid-p
          (%trace-source-spaces trace) (%trace-work-spaces trace) (%cycle-death-spaces cycle)
          (%cycle-counts cycle) (%trace-capacity trace) (%plan-spaces plan)
          (%checkpoint-plan-index-handle plan))
         (%checkpoint-vector-p (%trace-source-addresses trace) (%trace-capacity trace))
         (%checkpoint-vector-p (%trace-states trace) (%trace-capacity trace))
         (%checkpoint-trace-states-valid-p trace)
         (%checkpoint-vector-p (%trace-work-addresses trace) (%trace-capacity trace))
         (%checkpoint-natural-p (%cycle-movement-count cycle) (%trace-capacity trace))
         (%checkpoint-natural-p (%cycle-death-count cycle) (%trace-capacity trace))
         (%checkpoint-natural-p (%cycle-retirement-count cycle) (%trace-capacity trace))
         (%checkpoint-natural-p (%conditional-count cycle) (%plan-conditional-capacity plan))
         (%checkpoint-natural-p (%finalizer-count cycle) (%plan-finalizer-capacity plan))
         (%checkpoint-vector-p (%cycle-movement-old cycle) (%trace-capacity trace))
         (%checkpoint-vector-p (%cycle-movement-new cycle) (%trace-capacity trace))
         (%checkpoint-vector-p (%cycle-death-starts cycle) (%trace-capacity trace))
         (<= 0 (%trace-take-index trace) (%trace-committed-count trace)
             (%trace-reserved-count trace) (%trace-capacity trace))
         ;; A failed precommit attempt leaves inactive scratch reset by Begin
         ;; Trace; successful history must have relinquished every work unit.
         (or (%trace-failed-reason trace)
             (and (= (%trace-take-index trace) (%trace-committed-count trace)
                     (%trace-reserved-count trace)) (null (%trace-active-index trace)))))))

(defun %checkpoint-owner-valid-for-configuration-p (owner configuration)
  (multiple-value-bind (valid reason)
      (checkpoint-owner-valid-p owner configuration :settled)
    (and (eq valid t) (null reason))))

(defun %checkpoint-owner-entries-p (configuration validation-p)
  ;; One immutable owner prefix was derived and charged at construction.
  ;; No hash lookup, per-operation visited set or quadratic deduplication.
  (loop for owner across (%configuration-owner-order configuration) always
    (if validation-p (%checkpoint-owner-valid-for-configuration-p owner configuration)
        (eq t (checkpoint-owner-supported-p owner configuration :settled)))))

(defun %checkpoint-owner-graph-valid-p (configuration)
  (let* ((components (%configuration-component-order configuration))
         (barrier (configuration-barrier configuration))
         (owners (%configuration-owner-order configuration))
         (indices (%configuration-barrier-owner-indices configuration))
         (next (length components)))
    (and (typep owners 'simple-vector) (typep indices 'simple-vector)
         (plusp (length indices)) (<= next (length owners) (+ next (length indices)))
         (loop for owner across components for index from 0 always (eq owner (aref owners index)))
         (loop for index across indices for edge from 0
               always
           (and (%checkpoint-natural-p index) (< index (length owners)) (<= index next)
                (or (plusp edge) (eq barrier (aref owners index)))
                (progn (when (= index next) (incf next)) t)))
         (= next (length owners)))))

(defun %checkpoint-graph-bound-p (plan configuration)
  (let ((components (%configuration-component-order configuration)))
    (and (eq plan (configuration-plan configuration))
         (eq configuration (%plan-configuration plan))
         (typep components 'simple-vector) (plusp (length components))
         (find plan components :test #'eq)
         (find (%plan-coordinator plan) components :test #'eq)
         (find (%plan-registry plan) components :test #'eq)
         (loop for space in (%plan-spaces plan) always (find space components :test #'eq))
         (loop for participant in (%plan-movement-participants plan) always
           (find participant components :test #'eq))
         (%configuration-barrier-bound-p configuration)
         (%checkpoint-owner-graph-valid-p configuration))))

(defun %settled-checkpoint-supported-p (plan)
  (handler-case
      (let ((configuration (%plan-configuration plan)))
        (and (%checkpoint-graph-bound-p plan configuration)
             (%checkpoint-owner-entries-p configuration nil)
             (eq t (object-model-checkpoint-supported-p
                    (configuration-object-model configuration) :settled))))
    (error () nil)))

(defmethod checkpoint-owner-valid-p ((plan sequential-runtime-plan) configuration mode)
  (%checkpoint-valid-result
   (and (eq mode :settled) (%checkpoint-graph-bound-p plan configuration)
        (not (%plan-admission-closed-p plan))
        (member (%plan-state plan) '(:open :checkpoint :checkpoint-inactive))
        (%checkpoint-cycle-idle-p plan) (%checkpoint-contexts-valid-p plan))))

(defun %settled-checkpoint-state-valid-p (plan)
  (handler-case
      (let ((configuration (%plan-configuration plan)))
        (and (%settled-checkpoint-supported-p plan)
             (multiple-value-bind (valid reason)
                 (object-model-checkpoint-valid-p
                  (configuration-object-model configuration) configuration :settled)
               (and (eq valid t) (null reason)))
             (%checkpoint-owner-entries-p configuration t)))
    (error () nil)))
