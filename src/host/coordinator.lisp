;;;; Bounded serialized simulator coordination; no native scheduler claim.
(in-package #:clamsara)

(defclass coordinator (component) ())
(defvar *simulator-next-stop-identity* 1)
(defclass simulator-coordinator (coordinator)
  ((roots :initarg :roots :reader simulator-coordinator-roots)
   (coverage :initarg :coverage :reader simulator-coordinator-coverage)
   ;; Immutable reserve geometry outlives its retired record bank.
   (stop-capacity :initarg :stop-capacity :reader simulator-stop-capacity)
   (base :initarg :base :reader simulator-stop-base)
   (next :initform 0 :accessor simulator-stop-next)
   (await-bound :initarg :await-bound :reader simulator-await-bound)
   (joined :initarg :joined :reader simulator-joined-providers)
   (wake-counts :initarg :wake-counts :reader simulator-wake-counts)
   (current :initform nil :accessor simulator-current-stop)
   (state :initform :idle :accessor simulator-stop-state)
   (retired-p :initform nil :accessor simulator-coordinator-retired-p)
   (configuration :initform nil :accessor simulator-coordinator-configuration)
   ;; Deterministic injected host failure before/after any partial join.
   (fail-after :initform nil :accessor simulator-await-fail-after)
   (last-await-steps :initform 0 :accessor simulator-last-await-steps)))

(defun make-simulator-coordinator (roots &key (stop-capacity 16384) await-bound)
  (unless (and (typep roots 'simulator-root-client)
               (typep stop-capacity '(integer 1 #.most-positive-fixnum)))
    (host-reject :invalid-coordinator-capacity))
  (let* ((provider-capacity (length (simulator-root-providers roots)))
         (bound (or await-bound (1+ provider-capacity)))
         (base *simulator-next-stop-identity*))
    (unless (and (typep bound '(integer 1 #.most-positive-fixnum))
                 (<= stop-capacity (- most-positive-fixnum base)))
      (host-reject :invalid-coordinator-bound))
    (let* ((coverage (make-array stop-capacity))
           (coordinator (make-instance 'simulator-coordinator :roots roots
                         :coverage coverage :stop-capacity stop-capacity
                         :base base :await-bound bound
                         :joined (make-array provider-capacity :element-type 'bit
                                             :initial-element 0)
                         :wake-counts (make-array provider-capacity :initial-element 0))))
      (dotimes (i stop-capacity)
        (setf (aref coverage i)
              (%make-simulator-coverage :coordinator coordinator
                                       :token (+ base i) :roots roots)))
      ;; Reserve nonoverlapping token identities at ordinary construction.
      (incf *simulator-next-stop-identity* stop-capacity)
      coordinator)))

(defun %simulator-current-coverage (coordinator)
  (aref (simulator-coordinator-coverage coordinator)
        (- (simulator-current-stop coordinator) (simulator-stop-base coordinator))))
(defun %simulator-stop-admitted-p (coordinator)
  (and (not (simulator-coordinator-retired-p coordinator))
       (let ((configuration (simulator-coordinator-configuration coordinator)))
         (or (null configuration) (eq :published (%configuration-state configuration))))))

(defmethod request-safepoint ((coordinator simulator-coordinator) scope reason)
  (unless (eq scope :all)
    (return-from request-safepoint (values nil :unsupported-scope)))
  (unless (and reason (symbolp reason))
    (return-from request-safepoint (values nil :invalid-reason)))
  (unless (%simulator-stop-admitted-p coordinator)
    (return-from request-safepoint (values nil :configuration-closed)))
  (when (member (simulator-stop-state coordinator) '(:pending :covered :coverage-failed))
    (return-from request-safepoint (values nil :busy)))
  (when (= (simulator-stop-next coordinator)
           (length (simulator-coordinator-coverage coordinator)))
    (return-from request-safepoint (values nil :insufficient-reserve)))
  (let ((roots (simulator-coordinator-roots coordinator)))
    (when (or (%simulator-root-entry-active-p roots)
              (simulator-root-admission-closed-p roots)
              (simulator-root-snapshot-active-p (simulator-client-snapshot roots)))
      (return-from request-safepoint (values nil :busy)))
    (let ((token (+ (simulator-stop-base coordinator) (simulator-stop-next coordinator))))
      (incf (simulator-stop-next coordinator))
      (setf (simulator-current-stop coordinator) token
            (simulator-stop-state coordinator) :pending
            (simulator-root-admission-closed-p roots) t
            (simulator-last-await-steps coordinator) 0)
      (fill (simulator-joined-providers coordinator) 0)
      (setf (simulator-coverage-root-generation (%simulator-current-coverage coordinator))
            (simulator-root-generation roots))
      (values token nil))))

(defmethod await-safepoint ((coordinator simulator-coordinator) token)
  (unless (and (eql token (simulator-current-stop coordinator))
               (eq :pending (simulator-stop-state coordinator))
               (not (simulator-coordinator-retired-p coordinator)))
    (host-reject :invalid-await-token))
  (let* ((roots (simulator-coordinator-roots coordinator))
         (providers (simulator-root-providers roots))
         (joined (simulator-joined-providers coordinator))
         (count 0) (steps 0)
         (fail-after (simulator-await-fail-after coordinator))
         (coverage (%simulator-current-coverage coordinator)))
    (block attempt
      ;; One final step is reserved for completion/failure publication.
      (dotimes (i (length providers))
        (when (or (>= steps (1- (simulator-await-bound coordinator)))
                  (and fail-after (>= count fail-after)))
          (return-from attempt nil))
        (incf steps)
        (when (aref providers i)
          ;; Serialized execution has no concurrent writer; this is an
          ;; explicit provider acknowledgement, not a native thread save.
          (setf (sbit joined i) 1)
          (incf count)))
      (when (and fail-after (>= count fail-after)) (return-from attempt nil))
      (when (/= (simulator-coverage-root-generation coverage)
                (simulator-root-generation roots))
        (return-from attempt nil))
      (setf (simulator-coverage-protected-p coverage) t
            (simulator-stop-state coordinator) :covered))
    (setf (simulator-last-await-steps coordinator) (1+ steps))
    (if (eq :covered (simulator-stop-state coordinator))
        (values token coverage nil)
        (progn
          (setf (simulator-stop-state coordinator) :coverage-failed)
          (values token nil :coverage-failed)))))

(defmethod release-safepoint ((coordinator simulator-coordinator) token)
  ;; The retained finite reserve identifies every admitted token, including
  ;; exact repeats older than the current stop. No token identity is reused.
  (unless (and (%simulator-stop-geometry-valid-p coordinator)
               (typep token 'fixnum)
               (<= (simulator-stop-base coordinator) token)
               (< token (+ (simulator-stop-base coordinator)
                           (simulator-stop-next coordinator))))
    (return-from release-safepoint :invalid))
  ;; Successful bank retirement proved the complete issued prefix terminal.
  ;; The immutable interval and never-reissued NEXT retain exact repeat
  ;; admission without holding all unused coverage records. This is a new
  ;; no-effect invocation, not acknowledgement of any earlier qualified exit.
  (when (null (simulator-coordinator-coverage coordinator))
    (return-from release-safepoint
      (if (and (simulator-coordinator-retired-p coordinator)
               (%simulator-coordinator-drained-p coordinator))
          :already-released :invalid)))
  (let ((coverage (aref (simulator-coordinator-coverage coordinator)
                        (- token (simulator-stop-base coordinator)))))
    (when (simulator-coverage-terminal-result coverage)
      (return-from release-safepoint :already-released)))
  (when (or (simulator-coordinator-retired-p coordinator)
            (not (eql token (simulator-current-stop coordinator))))
    (return-from release-safepoint :invalid))
  (case (simulator-stop-state coordinator)
    ((:released :cancelled) (return-from release-safepoint :already-released))
    ((:covered :coverage-failed))
    (otherwise (return-from release-safepoint :invalid)))
  (let* ((coverage (%simulator-current-coverage coordinator))
         (failed (eq :coverage-failed (simulator-stop-state coordinator)))
         (joined (simulator-joined-providers coordinator))
         (wake-counts (simulator-wake-counts coordinator)))
    (when (or (plusp (simulator-coverage-borrowers coverage))
              (simulator-coverage-correction-failed-p coverage))
      (return-from release-safepoint :invalid))
    (setf (simulator-coverage-protected-p coverage) nil)
    (dotimes (i (length joined))
      (when (= 1 (sbit joined i))
        (setf (sbit joined i) 0)
        (incf (aref wake-counts i))))
    (setf (simulator-root-admission-closed-p (simulator-coordinator-roots coordinator)) nil
          (simulator-stop-state coordinator) (if failed :cancelled :released)
          (simulator-coverage-terminal-result coverage) (if failed :cancelled :released))
    (if failed :cancelled :released)))

(defmethod initialize-component :after ((coordinator simulator-coordinator) context)
  (setf (simulator-coordinator-configuration coordinator) (construction-configuration context)))
(defmethod validate-component :after ((coordinator simulator-coordinator) configuration)
  (unless (and (eq (construction-client-profile (configuration-clients configuration))
                   :sequential-host)
               (plusp (simulator-await-bound coordinator))
               (not (simulator-coordinator-retired-p coordinator))
               (eq (simulator-coordinator-roots coordinator)
                   (construction-root-client (configuration-clients configuration))))
    (error 'construction-rejected :reason :unsupported-coordinator-profile)))
(defun %simulator-stop-geometry-values-valid-p (base capacity next current)
  (and (typep base '(integer 1 #.most-positive-fixnum))
         (typep capacity '(integer 1 #.most-positive-fixnum))
         (<= capacity (- most-positive-fixnum base))
         (typep next 'fixnum) (<= 0 next capacity)
         (if (zerop next)
             (null current)
             (eql current (+ base next -1)))))

(defun %simulator-stop-geometry-valid-p (coordinator)
  (%simulator-stop-geometry-values-valid-p
   (simulator-stop-base coordinator) (simulator-stop-capacity coordinator)
   (simulator-stop-next coordinator) (simulator-current-stop coordinator)))

(defun %simulator-coordinator-state-drained-p
    (coordinator bank roots base capacity next current state retired-p)
  ;; One pure state algorithm serves full getter queries and the last primitive
  ;; owner check. No callback or GF is invoked while traversing actual records.
  (and (%simulator-stop-geometry-values-valid-p base capacity next current)
       (if (zerop next) (eq :idle state) (member state '(:released :cancelled)))
         (if (null bank)
             retired-p
             (and (typep bank 'simple-vector)
                  (= (length bank) capacity)
                  (loop for record across bank for index from 0
                        always
                        (and (simulator-coverage-p record)
                             (eq coordinator (simulator-coverage-coordinator record))
                             (eq roots (simulator-coverage-roots record))
                             (eql (+ base index) (simulator-coverage-token record))
                             (typep (simulator-coverage-root-generation record)
                                    '(integer 0 #.most-positive-fixnum))
                             (eql 0 (simulator-coverage-borrowers record))
                             (not (simulator-coverage-protected-p record))
                             (not (simulator-coverage-correction-failed-p record))
                             (if (< index next)
                                 (and (member (simulator-coverage-terminal-result record)
                                              '(:released :cancelled))
                                      (or (/= index (1- next))
                                          (eq state
                                              (simulator-coverage-terminal-result record))))
                                 (null (simulator-coverage-terminal-result record)))))))))

(defun %simulator-coordinator-drained-p (coordinator)
  (%simulator-coordinator-state-drained-p
   coordinator (simulator-coordinator-coverage coordinator)
   (simulator-coordinator-roots coordinator) (simulator-stop-base coordinator)
   (simulator-stop-capacity coordinator) (simulator-stop-next coordinator)
   (simulator-current-stop coordinator) (simulator-stop-state coordinator)
   (simulator-coordinator-retired-p coordinator)))
(defmethod drain-component ((coordinator simulator-coordinator) configuration)
  (declare (ignore configuration))
  (if (%simulator-coordinator-drained-p coordinator)
      (values :complete nil)
      (values :retained :coordinator-stop-retained)))
(defmethod deactivate-component ((coordinator simulator-coordinator) context)
  (unless (%simulator-coordinator-drained-p coordinator)
    (host-reject :coordinator-stop-retained))
  (let* ((bank (simulator-coordinator-coverage coordinator))
        (joined (simulator-joined-providers coordinator))
        (configuration (simulator-coordinator-configuration coordinator))
        (published-retirement-p
          (and (eq :closing (%context-state context))
               (eq configuration (construction-configuration context)))))
    (when published-retirement-p
      ;; State alone does not prove custody. The independently registered
      ;; exact originals survive every remaining qualifier and retry. Private
      ;; initialization unwind may precede this inventory: keep its bank.
      (unless (and (or (null bank) (%simulator-auxiliary-retains-object-p context bank))
                   (or (null joined) (%simulator-auxiliary-retains-object-p context joined)))
        (host-reject :coordinator-backing-not-retained)))
    (call-next-method)
    (unless (and (%simulator-coordinator-drained-p coordinator)
                 (eq bank (simulator-coordinator-coverage coordinator))
                 (eq joined (simulator-joined-providers coordinator)))
      (host-reject :coordinator-retirement-state-changed))
    ;; All full owner queries are finished. A late getter may itself replace
    ;; fields or mutate records; compare the actual owner and re-run the same
    ;; pure drain algorithm immediately before primitive commit. The host
    ;; resource proof also reads actual owner fields, with no getter callback.
    (unless (and (eq bank (slot-value coordinator 'coverage))
                 (eq joined (slot-value coordinator 'joined))
                 (%simulator-coordinator-state-drained-p
                  coordinator bank (slot-value coordinator 'roots)
                  (slot-value coordinator 'base) (slot-value coordinator 'stop-capacity)
                  (slot-value coordinator 'next) (slot-value coordinator 'current)
                  (slot-value coordinator 'state) (slot-value coordinator 'retired-p))
                 (eq published-retirement-p
                     (and (eq :closing (slot-value context 'state))
                          (eq configuration (slot-value coordinator 'configuration))
                          (eq configuration (slot-value context 'configuration))
                          (eq context (slot-value configuration 'construction))))
                 (or (not published-retirement-p)
                     (and (or (null bank) (%simulator-auxiliary-retains-object-p context bank))
                          (or (null joined) (%simulator-auxiliary-retains-object-p context joined)))))
      (host-reject :coordinator-retirement-state-changed))
    (setf (slot-value coordinator 'retired-p) t)
    (when published-retirement-p
      (setf (slot-value coordinator 'coverage) nil
            (slot-value coordinator 'joined) nil)))
  (values))

(defmethod retain-checkpoint-actor-coverage
    ((coordinator simulator-coordinator) plan actor coverage)
  ;; This serialized host binding certifies all registered writable roots at
  ;; its actual stop, AND asks the plan for the actor's retained entry gate.
  ;; It is not a native context/stack save and is never inferred from a token.
  (let ((configuration (simulator-coordinator-configuration coordinator))
        (roots (simulator-coordinator-roots coordinator)))
    (unless (and configuration
                 (eq plan (configuration-plan configuration))
                 (not (simulator-coordinator-retired-p coordinator))
                 (eq :covered (simulator-stop-state coordinator))
                 (simulator-coverage-p coverage)
                 (eq coordinator (simulator-coverage-coordinator coverage))
                 (eq roots (simulator-coverage-roots coverage))
                 (eql (simulator-current-stop coordinator)
                      (simulator-coverage-token coverage))
                 (eq coverage (%simulator-current-coverage coordinator))
                 (simulator-coverage-protected-p coverage)
                 (not (simulator-coverage-correction-failed-p coverage))
                 (null (simulator-coverage-terminal-result coverage))
                 (simulator-root-admission-closed-p roots)
                 (eql (simulator-root-generation roots)
                      (simulator-coverage-root-generation coverage))
                 (typep (simulator-coverage-borrowers coverage)
                        '(integer 0 #.(1- most-positive-fixnum)))
                 (checkpoint-actor-gated-p plan actor))
      (return-from retain-checkpoint-actor-coverage
        (values nil :incomplete-coverage)))
    (incf (simulator-coverage-borrowers coverage))
    (values coverage nil)))

(defmethod collector-execution-admitted-p ((coordinator simulator-coordinator) plan)
  (let ((configuration (simulator-coordinator-configuration coordinator)))
    (and configuration
         (eq plan (configuration-plan configuration))
         (eq :published (%configuration-state configuration))
         (not (simulator-coordinator-retired-p coordinator))
         (member (simulator-stop-state coordinator) '(:idle :released :cancelled)))))

(defmethod raw-allocation-execution-admitted-p
    ((coordinator simulator-coordinator) plan allocator)
  (declare (ignore allocator))
  ;; This pre-existing profile is serialized. Its collector owns administrative
  ;; reservations during collection; an ordinary open entry still needs its gate.
  (not (null
        (and (not (simulator-coordinator-retired-p coordinator))
             (eq plan (configuration-plan (simulator-coordinator-configuration coordinator)))
             (or (eq :collecting (%plan-state plan))
                 (collector-execution-admitted-p coordinator plan))))))

(defmethod release-checkpoint-actor-coverage
    ((coordinator simulator-coordinator) pin)
  (unless (and (simulator-coverage-p pin)
               (eq coordinator (simulator-coverage-coordinator pin))
               (eq :covered (simulator-stop-state coordinator))
               (eql (simulator-current-stop coordinator)
                    (simulator-coverage-token pin))
               (simulator-coverage-protected-p pin)
               (typep (simulator-coverage-borrowers pin)
                      '(integer 1 #.most-positive-fixnum)))
    (return-from release-checkpoint-actor-coverage
      (values nil :invalid-checkpoint)))
  (decf (simulator-coverage-borrowers pin))
  (values t nil))

(defclass simulator-diagnostics ()
  ((reason :initform nil :accessor simulator-fatal-reason)
   (escape :initarg :escape :reader simulator-fatal-escape)))
(defun make-simulator-diagnostics (&key (escape 'simulator-fatal))
  (make-instance 'simulator-diagnostics :escape escape))
(defmethod monotonic-clock ((diagnostics simulator-diagnostics))
  (declare (ignore diagnostics)) (get-internal-real-time))
(defmethod fatal-diagnostic ((diagnostics simulator-diagnostics) reason)
  (setf (simulator-fatal-reason diagnostics) reason)
  (throw (simulator-fatal-escape diagnostics) reason))

;;; ------------------------------------------------------------------
;;; One root pass over the actual stop and root operations (threst.tex).
;;; There is no unconditional unwind release: failed Await has no coverage
;;; and takes explicit cancellation, while callback failure after partial
;;; correction retains the stop and enters closed failure.

(defun stopped-root-pass (coordinator root-client diagnostics function)
  (multiple-value-bind (token request-failure)
      (request-safepoint coordinator :all :collection)
    (if request-failure
        (values nil request-failure)
        (multiple-value-bind (same-token coverage await-failure)
            (await-safepoint coordinator token)
          (declare (ignore same-token))
          (if await-failure
              (progn
                (unless (eq :cancelled (release-safepoint coordinator token))
                  (fatal-diagnostic diagnostics :safepoint-cancel-invariant))
                (values nil await-failure))
              (progn
                (with-root-snapshot root-client coverage function)
                (unless (eq :released (release-safepoint coordinator token))
                  (fatal-diagnostic diagnostics :safepoint-release-invariant))
                (values t nil)))))))
