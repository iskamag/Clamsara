;;;; Immutable composed reference-store driver for the sequential profile.
(in-package #:clamsara)

(defclass composed-barrier ()
  ((model :initarg :model :reader %barrier-model)
   (contributions :initarg :contributions :reader %barrier-contributions)
   ;; Each facts element is a frozen plist whose :EVENTS value is a copied
   ;; proper list/vector, plus :NEEDS-OLD-P, :NEEDS-NEW-P and
   ;; :REPLACEMENT-POLICY.  Builder and runtime share no record class.
   (facts :initarg :facts :reader %barrier-facts)
   (busy-p :initform nil :accessor %barrier-busy-p)
   (failed-p :initform nil :accessor %barrier-failed-p)))

(%define-settled-checkpoint-owner composed-barrier)
(defmethod checkpoint-owner-valid-p ((barrier composed-barrier) configuration mode)
  (%checkpoint-valid-result
   (and (eq mode :settled)
        (eq (%barrier-model barrier) (configuration-object-model configuration))
        (typep (%barrier-contributions barrier) 'vector)
        (typep (%barrier-facts barrier) 'vector)
        (= (length (%barrier-contributions barrier)) (length (%barrier-facts barrier)))
        (let ((final-seen-p nil))
          (loop for facts across (%barrier-facts barrier) always
            (and (%barrier-facts-valid-p facts)
                 (let ((policy (getf facts :replacement-policy)))
                   (and (not (and final-seen-p (eq policy :transform)))
                        (progn (when (eq policy :observe-final)
                                 (setf final-seen-p t)) t))))))
        ;; This driver owns its actual contribution sequence. The generic
        ;; graph walker only interprets the construction-owned edge indices.
        (let ((owners (%configuration-owner-order configuration))
              (indices (%configuration-barrier-owner-indices configuration)))
          (and (typep owners 'simple-vector) (typep indices 'simple-vector)
               (= (length indices) (1+ (length (%barrier-contributions barrier))))
               (loop for actual across (%barrier-contributions barrier) for i from 1
                     for index = (aref indices i) always
                 (and (%checkpoint-natural-p index) (< index (length owners))
                      (eq actual (aref owners index))))))
        (not (%barrier-busy-p barrier)) (not (%barrier-failed-p barrier)))))

(defun %same-cold-method-combination-p (actual expected)
  ;; FIND-METHOD-COMBINATION may return a fresh definition object (ECL does).
  ;; Pointer identity is sufficient, not necessary. Compare the complete cold
  ;; definition through the MOP, without depending on private slot names. Do
  ;; not mistake two opaque, slotless objects of one class for equal definitions.
  (or (eq actual expected)
      (and (typep actual 'standard-object)
           (eq (class-of actual) (class-of expected))
           (let ((slots (closer-mop:class-slots (class-of actual))))
             (and (some (lambda (slot)
                          (slot-boundp actual (closer-mop:slot-definition-name slot)))
                        slots)
                  (every (lambda (slot)
                           (let* ((name (closer-mop:slot-definition-name slot))
                                  (bound-p (slot-boundp actual name)))
                             (and (eq bound-p (slot-boundp expected name))
                                  (or (not bound-p)
                                      (eql (slot-value actual name)
                                           (slot-value expected name))))))
                         slots))))))

(defun %barrier-primary-candidate-p (generic actual event-position event)
  ;; Ordinary construction only. There is no portable wildcard-valued CLOS
  ;; applicability query. Inspect known inputs without fabricating values for
  ;; the reservation, context, location or payload positions. Nothing here
  ;; executes an author method or retains a method registry in the barrier.
  ;; Cold MOP access uses the implementation's compatibility layer. These
  ;; metaobjects do not survive in the constructed execution driver.
  ;; The protocol declares STANDARD combination; other combinations refuse.
  (unless (%same-cold-method-combination-p
           (closer-mop:generic-function-method-combination generic)
           (closer-mop:find-method-combination generic 'standard nil))
    (%runtime-reject :unsupported-barrier-method-combination))
  (flet ((matches (specializer value)
             (typecase specializer
               (closer-mop:eql-specializer
                (eql value (closer-mop:eql-specializer-object specializer)))
               (class (typep value specializer))
               (t (%runtime-reject :unsupported-barrier-method-specializer)))))
      (some (lambda (method)
              (and (null (method-qualifiers method))
                   (let ((specializers (closer-mop:method-specializers method)))
                     (and (matches (first specializers) actual)
                          (or (null event-position)
                              (matches (nth event-position specializers)
                                       event))))))
          (closer-mop:generic-function-methods generic))))

(defun %barrier-event-driver-supported-p (event)
  "Which admitted barrier events this required sequential profile drives.
ROOT-PROVIDER-READ drives :ROOT-READ through the same admission/exposure path;
the selected contributions, not that driver alone, establish exposure coverage."
  (member event '(:read :store :cas :root-read :root-store :bulk) :test #'eq))

(defun %barrier-facts-valid-p (facts)
  ;; Construction freezes these four pairs in order. Bound both walks before
  ;; GETF/FIND, so malformed or cyclic carried lists cannot hide a contribution
  ;; or trap Restore. No author description is rerun to reconstruct the facts.
  (let ((remaining facts))
    (unless (and (loop for key in '(:events :needs-old-p :needs-new-p :replacement-policy)
                      always
                  (and (consp remaining) (consp (cdr remaining))
                       (eq key (car remaining))
                       (progn (setf remaining (cddr remaining)) t)))
                 (null remaining))
      (return-from %barrier-facts-valid-p nil)))
  (let ((events (getf facts :events)))
    (and (member (getf facts :needs-old-p) '(nil t))
         (member (getf facts :needs-new-p) '(nil t))
         (member (getf facts :replacement-policy) '(:observe :transform :observe-final))
         (cond ((vectorp events)
                (and (<= (length events) 6)
                     (every #'%barrier-event-driver-supported-p events)))
               (t (let ((remaining events) (count 0))
                    (loop while (consp remaining) do
                      (when (or (= count 6)
                                (not (%barrier-event-driver-supported-p (car remaining))))
                        (return-from %barrier-facts-valid-p nil))
                      (incf count) (setf remaining (cdr remaining)))
                    (null remaining))))
         (not (and (find :read events) (find :cas events))))))

(defun make-composed-barrier (ordered-actuals ordered-facts model)
  (unless (and (vectorp ordered-actuals) (vectorp ordered-facts)
               (= (length ordered-actuals) (length ordered-facts)))
    (%runtime-reject :invalid-barrier-composition))
  (let ((final-seen-p nil))
   (dotimes (index (length ordered-facts))
    (let* ((actual (aref ordered-actuals index))
           (facts (aref ordered-facts index))
           (events (getf facts :events))
           (policy (getf facts :replacement-policy)))
      (unless (and (listp facts)
                   (or (listp events) (vectorp events))
                   (member policy '(:observe :transform :observe-final)))
        (%runtime-reject :invalid-barrier-composition))
      (when (and final-seen-p (eq policy :transform))
        (%runtime-reject :unordered-barrier-final-validation))
      (when (eq policy :observe-final) (setf final-seen-p t))
      ;; Every admitted event must name a driver entry this profile installs;
      ;; otherwise the rule composes and can never execute.
      (dolist (event (coerce events 'list))
        (unless (%barrier-event-driver-supported-p event)
          (%runtime-reject :unsupported-barrier-event)))
      ;; The paper does not settle shared-vs-separate reservation/callback
      ;; ownership for a dual READ+CAS contribution. Do not choose a contract
      ;; by allocating more scratch. Reject before publishing this composition.
      (when (and (find :read events) (find :cas events))
        (%runtime-reject :ambiguous-cas-reservation-contract))
      ;; A compatible primary is necessary under STANDARD combination, not
      ;; proof of the unknown argument domains, effective-method behavior or
      ;; target allocation freedom. An author's own token specialization is
      ;; not a requirement to accept NIL (or any other invented probe value).
      (dolist (event (coerce events 'list))
        (flet ((required (generic &optional event-position)
                 (unless (%barrier-primary-candidate-p
                          generic actual event-position event)
                   (%runtime-reject :missing-barrier-execution-method))))
          (required #'barrier-contribution-reserve 2)
          (required #'barrier-contribution-admit 3)
          (required #'barrier-contribution-before-exposure 3)
          (required #'barrier-contribution-after-exposure 3)
          (required #'barrier-contribution-cancel)
          (when (member policy '(:transform :observe-final))
            (required #'barrier-contribution-transform 3)))))))
  (make-instance 'composed-barrier :model model
                 :contributions ordered-actuals
                 :facts ordered-facts))

(defun %barrier-event-p (barrier index event)
  (find event (getf (aref (%barrier-facts barrier) index) :events)
        :test #'eq))

(defun %validate-barrier-entry (barrier context)
  (let ((configuration (%context-configuration context)))
    (unless (and (eq (%context-state context) :bound)
                 (typep configuration '%configuration)
                 (eq barrier (configuration-barrier configuration)))
      (%runtime-reject :foreign-context)))
  (when (or (%barrier-failed-p barrier)
            (eq (%plan-state (%context-plan context)) :fatal))
    (%runtime-reject :fatal-invariant))
  (unless (and (not (%plan-admission-closed-p (%context-plan context)))
               (eq (%plan-state (%context-plan context)) :open))
    (%runtime-reject :collection-busy))
  (let* ((plan (%context-plan context)) (coordinator (%plan-coordinator plan)))
    (when (and coordinator (not (collector-execution-admitted-p coordinator plan)))
      (%runtime-reject :collection-busy)))
  (values))

(defun %barrier-raw-load (barrier location operation)
  (if (member operation '(:root-read :root-store))
      (provider-root-load location)
      (load-reference (%barrier-model barrier) location :acquire)))

(defun %barrier-raw-store (barrier location value operation)
  (if (member operation '(:root-read :root-store))
      (provider-root-store location value)
      (store-reference-raw (%barrier-model barrier) location value :release)))

(defun %barrier-fatal (barrier context reason)
  ;; Close before invoking a hosted diagnostic: ERROR or THROW may be caught
  ;; outside this entry. Preserve unresolved scratch and its configuration pin.
  (setf (%barrier-failed-p barrier) t
        (%context-barrier-state context) :failed
        (%plan-state (%context-plan context)) :fatal)
  (fatal-diagnostic (%plan-diagnostics (%context-plan context)) reason)
  (%runtime-reject reason))

(defun %check-barrier-still-open (barrier context)
  ;; A callback can catch a diagnostic from another nested context. That must
  ;; not turn its enclosing operation into a successful or retrying heap entry.
  (unless (and (not (%barrier-failed-p barrier))
               (eq (%plan-state (%context-plan context)) :open))
    (%barrier-fatal barrier context :fatal-invariant))
  (values))

(defun %barrier-operation-event (barrier index operation)
  ;; Dual READ+CAS is rejected at construction. A disjoint rule has exactly one
  ;; applicable path. Keep reserve/admit consistent with admitted event methods
  ;; and the existing transform/exposure convention (see contract addendum).
  (if (eq operation :cas)
      (cond ((%barrier-event-p barrier index :read) :read)
            ((%barrier-event-p barrier index :cas) :cas))
      (when (%barrier-event-p barrier index operation) operation)))

(defun %barrier-bulk-locations-p (locations)
  "A bulk operand is a nonempty proper sequence of writable locations."
  (and (typep locations 'sequence)
       (plusp (length locations))))

(defun %check-context-barrier-storage (context count)
  (unless (and (slot-boundp context 'barrier-reservations)
               (slot-boundp context 'barrier-reserved-p)
               (= (length (%context-barrier-reservations context)) count)
               (= (length (%context-barrier-reserved-p context)) count))
    (%runtime-reject :barrier-capacity-exhausted))
  (values))

(defun %cancel-barrier-reservations (barrier context &optional write-only-p)
  (let ((reservations (%context-barrier-reservations context))
        (owned (%context-barrier-reserved-p context)))
    (loop for index downfrom (1- (length owned)) to 0
          when (and (aref owned index)
                    (or (not write-only-p)
                        (not (%barrier-event-p barrier index :read))))
            do (barrier-contribution-cancel
                (aref (%barrier-contributions barrier) index)
                (aref reservations index))
               ;; A nested fatal escape could have been caught inside CANCEL.
               ;; In that case retain the token as unresolved, never cancel it
               ;; again. Otherwise its normal terminal return settles ownership.
               (%check-barrier-still-open barrier context)
               (setf (aref owned index) nil (aref reservations index) nil)))
  (values))

(defun %reserve-barrier-path (barrier context operation location)
  (let ((reservations (%context-barrier-reservations context))
        (owned (%context-barrier-reserved-p context)))
    (dotimes (index (length owned) :ready)
      (let ((event (%barrier-operation-event barrier index operation)))
        (when event
          (multiple-value-bind (reservation status)
              (barrier-contribution-reserve
               (aref (%barrier-contributions barrier) index)
               context event location)
            (case status
              (:ready
               ;; NIL can be an opaque successful token. Ownership is separate.
               (setf (aref reservations index) reservation
                     (aref owned index) t))
              (:retry)
              (otherwise (%runtime-reject :invalid-barrier-reserve-result)))
            (%check-barrier-still-open barrier context)
            (when (eq status :retry) (return :retry))))))))

(defun %admit-barrier-path (barrier context operation location)
  (let ((reservations (%context-barrier-reservations context))
        (owned (%context-barrier-reserved-p context)))
    (dotimes (index (length owned) :complete)
      (when (aref owned index)
        (let ((status
                (barrier-contribution-admit
                 (aref (%barrier-contributions barrier) index)
                 (aref reservations index) context
                 (%barrier-operation-event barrier index operation) location)))
          (%check-barrier-still-open barrier context)
          (case status
            (:complete)
            (:retry (return :retry))
            (otherwise (%runtime-reject :invalid-barrier-admit-result))))))))

(defun %barrier-candidate-shape-p (event location candidate)
  (or (not (eq event :bulk))
      (and (typep candidate 'sequence)
           (= (length candidate) (length location)))))

(defun %barrier-final-candidate-equal-p (barrier event candidate checked)
  ;; The object model owns exact reference encoding equality, including
  ;; immediates. A bulk result has the same encodings in the same positions.
  (if (eq event :bulk)
      (and (typep checked 'sequence)
           (= (length candidate) (length checked))
           (let ((left-list-p (listp candidate)) (right-list-p (listp checked))
                 (left candidate) (right checked))
             (dotimes (index (length candidate) t)
               (unless (reference-encoding-equal-p
                        (%barrier-model barrier)
                        (if left-list-p (pop left) (aref candidate index))
                        (if right-list-p (pop right) (aref checked index)))
                 (return nil)))))
      (reference-encoding-equal-p (%barrier-model barrier) candidate checked)))

(defun %transform-barrier-path (barrier context event location old candidate)
  (let ((reservations (%context-barrier-reservations context))
        (owned (%context-barrier-reserved-p context)))
    (dotimes (index (length owned) (values candidate :complete))
      (when (and (aref owned index)
                 (%barrier-event-p barrier index event)
                 (member (getf (aref (%barrier-facts barrier) index)
                               :replacement-policy)
                         '(:transform :observe-final)))
        (multiple-value-bind (next status rejection)
            (barrier-contribution-transform
             (aref (%barrier-contributions barrier) index)
             (aref reservations index) context event location old candidate)
          (%check-barrier-still-open barrier context)
          (case status
            (:complete
             (unless (%barrier-candidate-shape-p event location next)
               (%runtime-reject :invalid-barrier-transform-result))
             (if (eq :observe-final
                     (getf (aref (%barrier-facts barrier) index)
                           :replacement-policy))
                 (unless (%barrier-final-candidate-equal-p barrier event candidate next)
                   (%runtime-reject :invalid-barrier-final-result))
                 (setf candidate next))
             (%check-barrier-still-open barrier context))
            (:retry (return (values nil :retry)))
            (:rejected
             ;; Only an explicit normal result certifies failure atomicity.
             ;; Never infer it from a signalled condition's class or identity.
             (unless (and (null next) (typep rejection 'error)
                          (eq (%context-barrier-state context) :pre-effect))
               (%runtime-reject :invalid-barrier-transform-result))
             (return (values nil :rejected rejection)))
            (otherwise (%runtime-reject :invalid-barrier-transform-result))))))))

(defun %barrier-exposure-callbacks (barrier context operation location old
                                    observed final before-p)
  (let ((reservations (%context-barrier-reservations context))
        (owned (%context-barrier-reserved-p context)))
    ;; One contribution-first pass. All fallible transforms have finished.
    ;; Mismatch has already canceled write-only tokens, leaving only READ.
    (dotimes (index (length owned))
      (when (aref owned index)
        (let* ((event (%barrier-operation-event barrier index operation))
               (value (if (member event '(:read :root-read)) observed final))
               (actual (aref (%barrier-contributions barrier) index))
               (reservation (aref reservations index)))
          (if before-p
              (barrier-contribution-before-exposure
               actual reservation context event location old value)
              (progn
                (barrier-contribution-after-exposure
                 actual reservation context event location old value)
                (%check-barrier-still-open barrier context)
                (setf (aref owned index) nil
                      (aref reservations index) nil)))
          (%check-barrier-still-open barrier context)))))
  (values))

(defun %finish-barrier-invocation (barrier context outcome guard-owned-p)
  ;; This runs on *every* exit after scratch acquisition, including a reserve
  ;; which signals/throws before returning a token. Such an unknown violation
  ;; cannot be relabeled :RETRY/:REJECTED or assumed failure-atomic.
  (unless (eq (%context-barrier-state context) :failed)
    (%check-barrier-still-open barrier context)
    (unless outcome
      (%barrier-fatal barrier context
                      (if (eq (%context-barrier-state context) :exposing)
                          :post-publication-failure
                          :fatal-invariant)))
    (let ((settled-p nil))
      (unwind-protect
           (progn
             (when (member outcome '(:retry :rejected))
               (%cancel-barrier-reservations barrier context))
             (when (find t (%context-barrier-reserved-p context))
               (%barrier-fatal barrier context :fatal-invariant))
             (setf settled-p t))
        ;; CANCEL is required not to fail, but an ERROR or non-error exit must
        ;; still leave the runtime closed rather than drop remaining tokens.
        (unless (or settled-p (eq (%context-barrier-state context) :failed))
          (%barrier-fatal barrier context :fatal-invariant))))
    (when guard-owned-p (setf (%barrier-busy-p barrier) nil))
    (setf (%context-barrier-state context) :idle)
    (decf (%plan-barrier-pin-count (%context-plan context))))
  (values))

(defun %execute-barrier-operation (barrier context location operation expected new)
  (%validate-barrier-entry barrier context)
  ;; Acquire the invocation *before* any scratch clear or authored callback.
  ;; This is not the core location guard: reserve still precedes that guard.
  (unless (eq (%context-barrier-state context) :idle)
    (return-from %execute-barrier-operation (values nil nil :retry)))
  (%check-context-barrier-storage context (length (%barrier-contributions barrier)))
  (let ((outcome nil) (guard-owned-p nil) (rejection nil))
    (setf (%context-barrier-state context) :pre-effect)
    ;; Each admitted bound context owns at most one pin. Context generations
    ;; bound the total by MOST-POSITIVE-FIXNUM; no per-call history is consumed.
    (incf (%plan-barrier-pin-count (%context-plan context)))
    (multiple-value-prog1
      (block pre-exposure
       (unwind-protect
         (macrolet ((retry ()
                      '(progn (setf outcome :retry)
                              (return-from %execute-barrier-operation
                                (values nil nil :retry))))
                    (rejected (condition)
                      `(progn (setf outcome :rejected rejection ,condition)
                              (return-from pre-exposure
                                (values nil nil :rejected)))))
           (fill (%context-barrier-reservations context) nil)
           (fill (%context-barrier-reserved-p context) nil)
           (when (eq (%reserve-barrier-path barrier context operation location) :retry)
             (retry))
           (when (%barrier-busy-p barrier) (retry))
           (setf (%barrier-busy-p barrier) t guard-owned-p t)
           (when (eq (%admit-barrier-path barrier context operation location) :retry)
             (retry))
           (let* ((raw (%barrier-raw-load barrier location operation))
                  (matched-p nil)
                  (write-p nil)
                  (observed raw)
                  (final new))
             (%check-barrier-still-open barrier context)
             (when (eq operation :cas)
               (setf matched-p (reference-encoding-equal-p
                                (%barrier-model barrier) raw expected))
               (%check-barrier-still-open barrier context))
             (setf write-p (or matched-p (member operation '(:store :root-store))))
             (when (member operation '(:read :root-read :cas))
               (multiple-value-bind (value status condition)
                   (%transform-barrier-path barrier context
                                            (if (eq operation :root-read) :root-read :read)
                                            location raw raw)
                 (when (eq status :retry) (retry))
                 (when (eq status :rejected) (rejected condition))
                 (setf observed value)))
             (when write-p
               (multiple-value-bind (value status condition)
                   (%transform-barrier-path barrier context operation location raw new)
                 (when (eq status :retry) (retry))
                 (when (eq status :rejected) (rejected condition))
                 (setf final value)))
             (when (and (eq operation :cas) (not matched-p))
               (%cancel-barrier-reservations barrier context t))
             ;; Enter the non-failing phase before the first BEFORE invocation,
             ;; not after it or after the raw store. No later cancel is an undo.
             (setf (%context-barrier-state context) :exposing)
             (%barrier-exposure-callbacks
              barrier context operation location raw observed final t)
             (when write-p (%barrier-raw-store barrier location final operation))
             (%check-barrier-still-open barrier context)
             (%barrier-exposure-callbacks
              barrier context operation location raw observed final nil)
             (setf outcome :complete)
             (values (if (member operation '(:read :root-read :cas)) observed final)
                     matched-p :complete)))
         (%finish-barrier-invocation barrier context outcome guard-owned-p)))
      ;; ERROR invokes handlers before unwinding. Deliver only after driver
      ;; ownership has settled, so handlers cannot observe live reservations.
      (when rejection (error rejection)))))

(defun %execute-barrier-bulk-operation (barrier context locations new-values)
  "One aggregate :BULK insertion over LOCATIONS with NEW-VALUES.

Every applicable :BULK rule reserves, admits, transforms and is exposed exactly
once for the whole operation; the driver then writes the sole raw store per
location.  A :BULK rule sees the equal-length location/old/candidate sequences,
so it either processes the exact layout under one aggregate reservation or
lowers internally to scalar work.  Scalar :STORE rules are not part of a bulk
operation."
  (%validate-barrier-entry barrier context)
  (unless (eq (%context-barrier-state context) :idle)
    (return-from %execute-barrier-bulk-operation (values nil :retry)))
  (let ((count (length locations)))
    (unless (and (%barrier-bulk-locations-p locations)
                 (typep new-values 'sequence) (= (length new-values) count))
      (%runtime-reject :invalid-bulk-operation)))
  (%check-context-barrier-storage context (length (%barrier-contributions barrier)))
  (let ((outcome nil) (guard-owned-p nil) (count (length locations)) (rejection nil))
    (setf (%context-barrier-state context) :pre-effect)
    (incf (%plan-barrier-pin-count (%context-plan context)))
    (multiple-value-prog1
      (block pre-exposure
       (unwind-protect
         (macrolet ((retry ()
                      '(progn (setf outcome :retry)
                              (return-from %execute-barrier-bulk-operation
                                (values nil :retry))))
                    (rejected (condition)
                      `(progn (setf outcome :rejected rejection ,condition)
                              (return-from pre-exposure (values nil :rejected)))))
           (fill (%context-barrier-reservations context) nil)
           (fill (%context-barrier-reserved-p context) nil)
           (when (eq (%reserve-barrier-path barrier context :bulk locations) :retry)
             (retry))
           (when (%barrier-busy-p barrier) (retry))
           (setf (%barrier-busy-p barrier) t guard-owned-p t)
           (when (eq (%admit-barrier-path barrier context :bulk locations) :retry)
             (retry))
           (let ((old (map 'simple-vector
                           (lambda (location)
                             (%barrier-raw-load barrier location :store))
                           locations))
                 (final new-values))
             (%check-barrier-still-open barrier context)
             (multiple-value-bind (value status condition)
                 (%transform-barrier-path barrier context :bulk locations
                                          old new-values)
               (when (eq status :retry) (retry))
               (when (eq status :rejected) (rejected condition))
               (setf final value))
             (setf (%context-barrier-state context) :exposing)
             (%barrier-exposure-callbacks
              barrier context :bulk locations old old final t)
             (dotimes (position count)
               (%barrier-raw-store barrier (elt locations position)
                                   (elt final position) :store))
             (%check-barrier-still-open barrier context)
             (%barrier-exposure-callbacks
              barrier context :bulk locations old old final nil))
           (setf outcome :complete)
           (values count :stored))
         (%finish-barrier-invocation barrier context outcome guard-owned-p)))
      (when rejection (error rejection)))))

(defun %barrier-store-operation (barrier context location new operation)
  (multiple-value-bind (value matched-p status)
      (%execute-barrier-operation barrier context location operation nil new)
    (declare (ignore matched-p))
    (values value (if (eq status :complete) :stored status))))

(defmethod barrier-store ((barrier composed-barrier)
                          (context sequential-execution-context) location new)
  (%barrier-store-operation barrier context location new :store))

(defmethod barrier-read ((barrier composed-barrier)
                         (context sequential-execution-context) location)
  (multiple-value-bind (value matched-p status)
      (%execute-barrier-operation barrier context location :read nil nil)
    (declare (ignore matched-p))
    (values value status)))

(defun %validate-root-barrier-context (client context)
  (unless (and (typep context 'sequential-execution-context)
               (typep (%context-plan context) 'sequential-runtime-plan)
               (typep (%context-configuration context) '%configuration)
               (eq client (%plan-root-client (%context-plan context)))
               (eq (%context-configuration context)
                   (%plan-configuration (%context-plan context)))
               (eq (%context-state context) :bound))
    (%runtime-reject :invalid-root-location))
  (values))

(defmethod root-provider-read ((client simulator-root-client) context token location)
  (%with-provider-root-entry (client token location t)
    (%validate-root-barrier-context client context)
    (multiple-value-bind (value matched-p status)
        (%execute-barrier-operation
         (configuration-barrier (%context-configuration context))
         context location :root-read nil nil)
      (declare (ignore matched-p))
      (values value status))))

(defmethod barrier-compare-exchange
    ((barrier composed-barrier) (context sequential-execution-context)
     location expected new)
  (%execute-barrier-operation barrier context location :cas expected new))

(defmethod barrier-bulk-store ((barrier composed-barrier)
                               (context sequential-execution-context)
                               locations new-values)
  (%execute-barrier-bulk-operation barrier context locations new-values))

(defmethod barrier-store ((barrier composed-barrier) context location new)
  (declare (ignore barrier context location new))
  (%runtime-reject :foreign-context))

(defmethod barrier-read ((barrier composed-barrier) context location)
  (declare (ignore barrier context location))
  (%runtime-reject :foreign-context))

(defmethod barrier-bulk-store ((barrier composed-barrier) context locations new-values)
  (declare (ignore barrier context locations new-values))
  (%runtime-reject :foreign-context))

(defmethod barrier-compare-exchange
    ((barrier composed-barrier) context location expected new)
  (declare (ignore barrier context location expected new))
  (%runtime-reject :foreign-context))

(defmethod configuration-barrier ((configuration %configuration))
  (unless (%configuration-barrier-bound-p configuration)
    (%runtime-reject :unbound-configuration-barrier))
  (%configuration-barrier configuration))
