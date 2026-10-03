;;;; Expected transform refusal is a result, never an exception whitelist.
(in-package #:clamsara.quality.barrier-history)

(defclass rejecting-transform-rule (rule)
  ((fault :initform (make-condition 'runtime-rejection :reason :foreign-manager))
   (rejection-mode :initarg :rejection-mode :initform :normal :reader rejection-mode)
   (reject-every-attempt-p :initform nil :accessor reject-every-attempt-p)))
(defclass rejecting-final-rule (rejecting-transform-rule) ())
(defmethod describe-barrier-contribution ((r rejecting-final-rule))
  (values (rule-name r) (copy-list (rule-events r)) nil nil nil
          (copy-list (rule-before r)) nil :observe-final
          :retry-before-exposure/fatal-after))
(defmethod barrier-contribution-transform
    ((r rejecting-transform-rule) token context operation location old candidate)
  (let ((reject-p (and (eq (rule-phase r) :transform) (eq (rule-action r) :reject)
                       (or (reject-every-attempt-p r)
                           (and *capture* (not (rule-fired r)))))))
    (multiple-value-bind (value status) (call-next-method)
      (if reject-p
          (ecase (rejection-mode r)
            (:normal (values nil :rejected (rule-fault r)))
            (:missing (values nil :rejected))
            (:not-error (values nil :rejected :not-a-condition))
            (:candidate (values candidate :rejected (rule-fault r)))
            (:signal (error (rule-fault r)))
            (:throw (throw 'review-nonlocal-exit :unknown-transform-exit)))
          (values value status)))))

(defvar *rejection-cancel-target* nil)
(defvar *rejection-cancel-mode* nil)
(defmethod barrier-contribution-cancel :before ((r rejecting-transform-rule) token)
  (declare (ignore token))
  (when (and *capture* (eq r *rejection-cancel-target*))
    (ecase *rejection-cancel-mode*
      (:error (error (rule-fault r)))
      (:throw (throw 'review-nonlocal-exit :unknown-cancel-exit)))))

(defun rejection-rules (event &optional (kind :transform))
  (let ((class (ecase kind (:transform 'rejecting-transform-rule)
                          (:observe-final 'rejecting-final-rule))))
    (list (make-instance class :name :a :events (list event) :before '(:b))
          (make-instance class :name :b :events (list event) :before '(:c))
          (make-instance class :name :c :events (list event)))))

(defun check-rejection-settled (world condition target)
  ;; Called by HANDLER-BIND, before any enclosing provider/location unwind.
  (let ((barrier (configuration-barrier (world-configuration world)))
        (context (world-context world)) (plan (world-plan world)))
    (check (eq condition (rule-fault target)) "Driver replaced the preallocated rejection")
    (check (and (eq (clamsara::%plan-state plan) :open)
                (not (clamsara::%barrier-failed-p barrier))
                (not (clamsara::%barrier-busy-p barrier))
                (eq (clamsara::%context-barrier-state context) :idle)
                (zerop (clamsara::%plan-barrier-pin-count plan))
                (notany #'identity (clamsara::%context-barrier-reserved-p context))
                (notany #'identity (clamsara::%context-barrier-reservations context)))
           "Rejection handler ran before driver ownership settled")
    (settled)))

(defun expect-transform-rejection (world target thunk)
  (let ((seen nil))
    (check
     (eq :delivered
         (block delivered
           (handler-bind
               ((runtime-rejection
                  (lambda (condition)
                    (check-rejection-settled world condition target)
                    (setf seen t)
                    (return-from delivered :delivered))))
             (funcall thunk)
             :unexpected-return)))
     "Expected rejection was not delivered")
    (check seen "Expected condition handler was skipped")
    ;; The caller-owned provider borrow settles only when its own frame unwinds.
    (check (zerop (clamsara::simulator-provider-token-borrowers
                  (world-root-token world))) "Outer provider entry leaked its borrow")))

(defun test-transform-rejection (operation index kind)
  (let* ((rules (rejection-rules (event-for operation) kind)) (target (nth index rules)))
    (one (list :explicit-rejection operation index kind) rules
         (lambda (world source old new)
           (setf (rule-phase target) :transform (rule-action target) :reject)
           (expect-transform-rejection world target
             (lambda () (invoke world source operation old new)))
           (check-equal 1 *raw-loads*) (check-equal 0 *raw-stores*)
           (check (null (names-at :before)) "Rejected transform exposed a value")
           (check (null (names-at :after)) "Rejected transform consumed a token")
           (check-equal '(:c :b :a) (names-at :cancel))
           (check (eq old (raw-slot world source operation)) "Rejected transform changed location")
           (dolist (r rules)
             (check-equal 1 (token-total r #'token-acquires))
             (check-equal 1 (token-total r #'token-cancels))
             (check-equal 0 (token-total r #'token-consumes)))
           ;; Restore only the author-controlled decision, never library state.
           (clear-actions) (reset-observer)
           (check-completion world source operation old new)))))

(defun rejection-mixed-rules ()
  (list (make-instance 'rejecting-transform-rule :name :w1 :events '(:cas) :before '(:r1))
        (make-instance 'rejecting-transform-rule :name :r1 :events '(:read) :before '(:w2))
        (make-instance 'rejecting-transform-rule :name :w2 :events '(:cas) :before '(:r2))
        (make-instance 'rejecting-transform-rule :name :r2 :events '(:read))))

(defun test-union-transform-rejection (operation name)
  (let* ((rules (rejection-mixed-rules)) (target (find name rules :key #'rule-name)))
    (one (list :union-rejection operation name) rules
         (lambda (world source old new)
           (setf (rule-phase target) :transform (rule-action target) :reject)
           (expect-transform-rejection world target
             (lambda () (invoke world source operation old new)))
           (check-equal 1 *raw-loads*) (check-equal 0 *raw-stores*)
           (check-equal '(:r2 :w2 :r1 :w1) (names-at :cancel))
           (check (null (names-at :before)) "Rejected CAS exposed its read or write path")
           (check (eq old (raw-slot world source operation)) "Rejected CAS changed location")
           (clear-actions) (reset-observer)
           (check-completion world source operation old new)))))

(defun test-bulk-transform-rejection (index kind)
  (let* ((rules (rejection-rules :bulk kind)) (target (nth index rules)))
    (one (list :aggregate-rejection index kind) rules
         (lambda (world source old new)
           (setf (rule-phase target) :transform (rule-action target) :reject)
           (expect-transform-rejection world target
             (lambda () (invoke-final-bulk world source (vector new old))))
           (check-equal 2 *raw-loads*) (check-equal 0 *raw-stores*)
           (check (null (names-at :before)) "Rejected aggregate exposed a pair")
           (check-equal '(:c :b :a) (names-at :cancel))
           (check (eq old (raw-final-bulk-slot world source 1)) "Rejected aggregate changed first slot")
           (check (null (raw-final-bulk-slot world source 2)) "Rejected aggregate changed second slot")
           (dolist (r rules)
             (check-equal 1 (token-total r #'token-acquires))
             (check-equal 1 (token-total r #'token-cancels))
             (check-equal 0 (token-total r #'token-consumes)))
           (clear-actions) (reset-observer)
           (multiple-value-bind (count status) (invoke-final-bulk world source (vector new old))
             (check (and (= count 2) (eq status :stored)) "Rejected aggregate could not be reused"))
           (settled)))))

(defun test-rejection-fatal (mode &optional cancel-index cancel-mode)
  (let* ((rules (rejection-rules :store)) (target (second rules)))
    (one (list :rejection-fatal mode cancel-index cancel-mode) rules
         (lambda (world source old new)
           (setf (slot-value target 'rejection-mode) mode
                 (rule-phase target) :transform (rule-action target) :reject)
           (let ((*rejection-cancel-target* (and cancel-index (nth cancel-index rules)))
                 (*rejection-cancel-mode* cancel-mode))
             (check (eq :fatal-invariant (attempt-invoke world source :store old new))
                    "Unknown or malformed refusal was treated as recoverable"))
           (check-equal 1 *raw-loads*) (check-equal 0 *raw-stores*)
           (check (null (names-at :before)) "Malformed refusal exposed")
           (check (eq old (raw-slot world source :store)) "Malformed refusal changed slot")
           (when cancel-index
             (check-equal (subseq '(:c :b :a) 0 (- 2 cancel-index)) (names-at :cancel))
             (check (find t (clamsara::%context-barrier-reserved-p (world-context world)))
                    "Failed cancellation dropped unresolved ownership"))
           (closure-probes world)) :fatal t)))

(defun run-barrier-rejection-tests ()
  (let ((*cases* 0) (*failures* 0))
    (dolist (kind '(:transform :observe-final))
      (dolist (operation '(:read :store :match :mismatch :root-read :root-store))
        (dotimes (index 3) (test-transform-rejection operation index kind)))
      (dotimes (index 3) (test-bulk-transform-rejection index kind)))
    (dolist (name '(:w1 :r1 :w2 :r2)) (test-union-transform-rejection :match name))
    (dolist (name '(:r1 :r2)) (test-union-transform-rejection :mismatch name))
    (dolist (mode '(:missing :not-error :candidate :signal :throw)) (test-rejection-fatal mode))
    (dolist (mode '(:error :throw))
      (dotimes (index 3) (test-rejection-fatal :normal index mode)))
    (check (zerop *failures*) "Transform rejection: ~D failed of ~D" *failures* *cases*)
    (format t "~&BARRIER-REJECTION-HISTORIES-PASS cases=~D~%" *cases*))
  t)

;;; A prebound caller/handler avoids allocating diagnostic closures per attempt.
(defvar *rejection-profile-world* nil)
(defvar *rejection-profile-target* nil)
(defvar *rejection-profile-operation* nil)
(defvar *rejection-profile-source* nil)
(defvar *rejection-profile-old* nil)
(defvar *rejection-profile-new* nil)
(defvar *rejection-profile-location* nil)
(defvar *rejection-profile-ordinal* 0)
(defvar *rejection-profile-control* nil)

(defun rejection-profile-handler (condition)
  (unless (eq condition (rule-fault *rejection-profile-target*))
    (error "Profiler received a replacement condition"))
  (throw 'barrier-rejection-profile :rejected))

(defun rejection-profile-location-visitor (identity location)
  (declare (ignore identity))
  (when (= 1 *rejection-profile-ordinal*)
    (let* ((world *rejection-profile-world*) (context (world-context world))
           (barrier (configuration-barrier (world-configuration world))))
      (ecase *rejection-profile-operation*
        (:read (barrier-read barrier context location))
        (:store (barrier-store barrier context location *rejection-profile-new*))
        (:match (barrier-compare-exchange barrier context location *rejection-profile-old* *rejection-profile-new*))
        (:mismatch (barrier-compare-exchange barrier context location nil *rejection-profile-new*)))))
  (incf *rejection-profile-ordinal*)
  (values))

(defun rejection-profile-round ()
  (setf *rejection-profile-ordinal* 0)
  (let* ((world *rejection-profile-world*) (operation *rejection-profile-operation*)
         (result
           (catch 'barrier-rejection-profile
             (handler-bind ((runtime-rejection #'rejection-profile-handler))
               (case operation
                 (:root-read (root-provider-read (world-roots world) (world-context world)
                                                 (world-root-token world) *rejection-profile-location*))
                 (:root-store (root-provider-store (world-roots world) (world-context world)
                                                   (world-root-token world) *rejection-profile-location*
                                                   *rejection-profile-new*))
                 (otherwise (map-reference-locations (world-model world) *rejection-profile-source*
                                                     #'rejection-profile-location-visitor)))
               :unexpected-return))))
    (unless (and (eq result :rejected) (eq :open (clamsara::%plan-state (world-plan world)))
                 (eq :idle (clamsara::%context-barrier-state (world-context world)))
                 (zerop (clamsara::%plan-barrier-pin-count (world-plan world)))
                 (zerop (clamsara::simulator-provider-token-borrowers (world-root-token world))))
      (error "Repeated rejection did not settle its real caller ownership"))))

(defun rejection-profile-positive-control ()
  (setf *rejection-profile-control* (make-array 4 :initial-element nil)))

(defun run-barrier-rejection-allocation-rounds ()
  (dolist (kind '(:transform :observe-final))
    (dolist (operation '(:read :store :match :mismatch :root-read :root-store))
      (let* ((*rules* (rejection-rules (event-for operation) kind)) (*capture* nil)
             (*rejection-profile-world* (make-review-world :stop-capacity 10000))
             (*rejection-profile-operation* operation)
             (*rejection-profile-source* (allocate-node *rejection-profile-world* 701))
             (*rejection-profile-old* (allocate-node *rejection-profile-world* 702))
             (*rejection-profile-new* (allocate-node *rejection-profile-world* 703))
             (*rejection-profile-location* (clamsara.quality.support::%root-location *rejection-profile-world* 3))
             (*rejection-profile-target* (second *rules*)))
        (unwind-protect
             (progn
               (set-world-root *rejection-profile-world* 0 *rejection-profile-source*)
               (set-world-root *rejection-profile-world* 1 *rejection-profile-old*)
               (set-world-root *rejection-profile-world* 2 *rejection-profile-new*)
               (set-world-root *rejection-profile-world* 3 *rejection-profile-old*)
               (set-node-slot *rejection-profile-world* *rejection-profile-source* 1 *rejection-profile-old*)
               (setf (rule-phase *rejection-profile-target*) :transform
                     (rule-action *rejection-profile-target*) :reject
                     (reject-every-attempt-p *rejection-profile-target*) t)
               (dotimes (i 2048) (rejection-profile-round))
               #+sbcl
               (progn
                 (sb-ext:gc :full t) (sb-kernel:run-pending-finalizers)
                 (sb-sys:without-gcing
                   (dotimes (i 2048) (rejection-profile-round))
                   (let ((bytes (sb-aprof:aprof-run
                                 (lambda () (dotimes (i 256) (rejection-profile-round))) :stream nil)))
                     (check-equal 0 bytes)
                     (format t "~&BARRIER-REJECTION-ALLOCATION ~S/~S bytes=~D rounds=256~%" kind operation bytes)))))
          (setf (reject-every-attempt-p *rejection-profile-target*) nil)
          (clear-actions)
          (close-quality-world *rejection-profile-world*)))))
  #+sbcl
  (let ((bytes (sb-aprof:aprof-run #'rejection-profile-positive-control :stream nil)))
    (check (plusp bytes) "Rejection allocation control was not instrumented")
    (format t "~&BARRIER-REJECTION-POSITIVE-CONTROL bytes=~D~%" bytes))
  t)

(defun run-barrier-rejection-baseline-counterexamples ()
  (let ((*cases* 0) (*failures* 0))
    (dolist (entry '((:store :normal) (:bulk :normal) (:store :signal)))
      (let* ((operation (first entry)) (mode (second entry))
             (rules (rejection-rules operation)) (target (second rules)))
        (one (list :old-transform-refusal operation mode) rules
             (lambda (world source old new)
               (setf (slot-value target 'rejection-mode) mode
                     (rule-phase target) :transform (rule-action target) :reject)
               (let ((result (catch 'clamsara::simulator-fatal
                               (if (eq operation :bulk)
                                   (invoke-final-bulk world source (vector new old))
                                   (invoke world source operation old new)) :unexpected)))
                 (check (eq result :fatal-invariant) "Old driver unexpectedly understood explicit rejection")
                 (check (find t (clamsara::%context-barrier-reserved-p (world-context world)))
                        "Old driver did not retain unresolved tokens")
                 (check (eq :fatal (clamsara::%plan-state (world-plan world))) "Old driver owner was open")
                 (check (null (names-at :cancel)) "Old driver canceled unknown failure")
                 (format t "~&OLD-REJECTION-COUNTEREXAMPLE ~S/~S outcome=~S original-condition-undelivered owner=fatal tokens-retained~%"
                         operation mode result))) :fatal t)))
    (check (zerop *failures*) "Old rejection counterexample failed"))
  t)
