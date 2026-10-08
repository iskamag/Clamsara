;;;; Actual public construction histories. Load quality/support and word-model first.
;;;; Weak receipts cover the two actual payload planes, not every owner field.
(defpackage #:clamsara.construction.model-binding.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-model-binding-tests #:run-model-binding-baseline))
(in-package #:clamsara.construction.model-binding.test)

(defstruct (history (:constructor %make-history)) word-p mode (exit-mode :error) cleanup-mode
  observation construction configuration offer model receipt entry weak
  handle stage caught outcome
  (original (make-condition 'simple-error :format-control "original binding failure"))
  (cleanup-original (make-condition 'simple-error :format-control "original binding cleanup failure")))
(defvar *history* nil)
(defvar *temporary-methods* nil)
(defvar *inside-legacy* nil)
(defvar *kept* nil)

(defgeneric payload-bytes (model))
(defmethod payload-bytes ((model clamsara::host-bound-object-model))
  (clamsara::host-model-arena model))
(defmethod payload-bytes ((model clamsara.word-model::bound-word-object-model))
  (clamsara.word-model::bytes model))
(defgeneric payload-words (model))
(defmethod payload-words ((model clamsara::host-bound-object-model))
  (clamsara::host-model-words model))
(defmethod payload-words ((model clamsara.word-model::bound-word-object-model))
  (clamsara.word-model::words model))

(defun install-method (name qualifiers specializers form)
  ;; Restore any exact preexisting method; never remove a peer's method.
  (let* ((generic (fdefinition name))
         (previous (find-method generic qualifiers specializers nil))
         (method (eval form)))
    (push (list generic method previous) *temporary-methods*)
    method))
(defun call-with-methods (function)
  (let ((*temporary-methods* nil))
    (unwind-protect (funcall function)
      (dolist (record *temporary-methods*)
        (destructuring-bind (generic method previous) record
          (remove-method generic method)
          (when previous (add-method generic previous)))))))
(defun eql-specializer (object) (sb-mop:intern-eql-specializer object))
(defun bound-class-name ()
  (if (history-word-p *history*) 'clamsara.word-model::bound-word-object-model
      'clamsara::host-bound-object-model))
(defun transfer (&optional cleanup-p)
  (let ((condition (if cleanup-p (history-cleanup-original *history*)
                       (history-original *history*)))
        (mode (if cleanup-p (history-cleanup-mode *history*)
                  (history-exit-mode *history*))))
    (ecase mode
      (:error (error condition))
      (:throw (throw (if cleanup-p 'binding-cleanup-exit 'binding-exit)
                (values (if cleanup-p :cleanup :original)
                        (if cleanup-p 89 71) condition))))))
(defun capture-model (&optional model)
  (let ((owner (or model
                   (and (history-receipt *history*)
                        (clamsara::%binding-model (history-receipt *history*))))))
    (when owner
      (setf (history-model *history*) owner)
      (unless (history-weak *history*)
        (let ((bytes (payload-bytes owner)) (words (payload-words owner)))
          (check (and (arrayp bytes) (arrayp words)) "Missing actual payload planes")
          (setf (history-weak *history*)
                (vector (sb-ext:make-weak-pointer bytes)
                        (sb-ext:make-weak-pointer words))))))))
(defun live-planes-p (history)
  (and (history-weak history)
       (every (lambda (p) (nth-value 1 (sb-ext:weak-pointer-value p)))
              (history-weak history))))
(defun dead-planes-p (history)
  (and (history-weak history)
       (notany (lambda (p) (nth-value 1 (sb-ext:weak-pointer-value p)))
               (history-weak history))))
(defun original-cause-p (condition original)
  (or (eq condition original)
      (and (typep condition 'clamsara::construction-rejected)
           (original-cause-p (clamsara::construction-rejection-cause condition) original))))

(defun install-registration-observer (offer)
  (install-method 'register-construction-acquisition-abort '(:after)
    (list (find-class 'clamsara::%construction-context) (eql-specializer offer)
          (find-class 't) (find-class 't) (find-class 't))
    `(defmethod register-construction-acquisition-abort :after
         ((construction clamsara::%construction-context) (provider (eql ',offer)) kind identity cap)
       (declare (ignore provider identity))
       (when (eq kind :object-model)
         (setf (history-construction *history*) construction
               (history-configuration *history*) (clamsara::construction-configuration construction)
               (history-receipt *history*) cap
               (history-entry *history*) (clamsara::%context-current-acquisition construction))
         (when (member (history-mode *history*) '(:inventory-registration :auxiliary-registration))
           (install-binding-registration-fault cap))))))

(defun install-binding-registration-fault (receipt)
  (if (eq :inventory-registration (history-mode *history*))
      (install-method 'clamsara::map-construction-auxiliary-storage '(:around)
        (list (eql-specializer receipt) (find-class 't))
        `(defmethod clamsara::map-construction-auxiliary-storage :around
             ((owner (eql ',receipt)) function)
           ;; First exact receipt is really registered, then the full mapper
           ;; exits without acknowledging the complete independent inventory.
           (call-next-method owner
             (lambda (object)
               (funcall function object)
               (capture-model)
               (transfer)))))
      (install-method 'clamsara::%construction-storage-owner '(:after)
        (list (eql-specializer receipt))
        `(defmethod clamsara::%construction-storage-owner :after ((owner (eql ',receipt)))
           (declare (ignore owner))
           ;; This is the actual auxiliary registrar's owner query, before it
           ;; can publish this receipt into its resource manifest.
           (capture-model)
           (transfer)))))

(defun acquire-real-lease (construction)
  ;; Real representation and authoritative start; no fake stage/handle state.
  (let* ((model (history-model *history*))
         (kind (object-kind-descriptor model :quality-node))
         (reference nil))
    (map-managed-layout-ranges
     (configuration-layout (clamsara::construction-configuration construction))
     (lambda (space map low high)
       (declare (ignore space high))
       (unless reference
         (setf reference (initialize-object model low kind 32 kind))
         (metadata-set-bit map low))))
    (check reference "No actual representation was initialized")
    (ecase (history-mode *history*)
      (:handle
       (map-reference-locations model reference
         (lambda (identity location)
           (declare (ignore identity))
           (unless (history-handle *history*)
             (setf (history-handle *history*)
                   (make-reference-location-handle model reference location)))))
       (check (history-handle *history*) "Actual location handle was not acquired"))
      (:stage
       (multiple-value-bind (stage bytes status reason)
           (copy-object-to-staging model reference 16384 32)
         (check (and stage (= bytes 32) (eq status :complete) (null reason))
                "Actual staging acquisition refused: ~S/~S" status reason)
         (setf (history-stage *history*) stage))))))

(defun install-plan-failure (plan)
  (install-method 'initialize-component '(:before)
    (list (eql-specializer plan) (find-class 't))
    `(defmethod initialize-component :before ((component (eql ',plan)) construction)
       (declare (ignore component))
       (setf (history-construction *history*) construction
             (history-configuration *history*) (clamsara::construction-configuration construction))
       (capture-model (configuration-object-model (clamsara::construction-configuration construction)))
       (when (member (history-mode *history*) '(:stage :handle))
         (acquire-real-lease construction))
       (transfer))))
(defun install-release-fault (offer qualifier)
  (install-method 'release-object-model-binding (list qualifier)
    (list (eql-specializer offer) (find-class 't) (find-class 't))
    `(defmethod release-object-model-binding ,qualifier
         ((provider (eql ',offer)) capability configuration)
       (declare (ignore provider capability configuration))
       ,@(when (eq qualifier :around) '((call-next-method)))
       (transfer t))))

(defun install-owner-initializer-hook (mode)
  (let ((name (bound-class-name)))
    (install-method 'initialize-instance '(:after) (list (find-class name))
      `(defmethod initialize-instance :after ((model ,name) &rest initargs)
         (declare (ignore initargs))
         (when *history*
           (capture-model model)
           (if (eq ',mode :incomplete-inventory)
               (install-method 'clamsara::map-construction-auxiliary-storage '(:around)
                 (list (eql-specializer model) (find-class 't))
                 `(defmethod clamsara::map-construction-auxiliary-storage :around
                      ((owner (eql ',model)) function)
                    ;; One real mapper receipt, then an unknown exit. Pools are
                    ;; filled by this point; inventory has not acknowledged.
                    (funcall function (payload-bytes owner))
                    (transfer)))
               ;; This exits the real initializer before MAKE-INSTANCE returns;
               ;; the authored binding body has not filled any record pools.
               (transfer)))))))
(defun install-initializer-replacement (mode)
  ;; This replaces the actual same-specializer method rather than nesting an
  ;; EQL hook around it. INSTALL-METHOD restores that exact previous method.
  (let ((name (bound-class-name)))
    (install-method 'initialize-instance '(:around) (list (find-class name))
      `(defmethod initialize-instance :around ((model ,name) &rest initargs)
         (declare (ignore initargs))
         (multiple-value-prog1 (call-next-method)
           ;; The test retains the real initialized receiver and weak payload
           ;; receipts. It never calls the production capture/phase helpers.
           (capture-model model)
           (unless (eq ',mode :initializer-replacement-normal)
             (transfer)))))))
(defun install-pre-capture-hook (mode)
  ;; SBCL's ordinary MOP ALLOCATE-INSTANCE is deliberately exercised here.
  ;; The returned raw receiver is retained, without claiming initialized slots.
  (let ((class (find-class (bound-class-name))))
    (install-method 'allocate-instance '(:around) (list (eql-specializer class))
      `(defmethod allocate-instance :around ((class (eql ',class)) &rest initargs)
         (declare (ignore initargs))
         (let ((model (call-next-method)))
           (setf (history-model *history*) model)
           (if (eq ',mode :allocator-before-capture)
               (transfer)
               (install-method 'initialize-instance '(:around)
                 (list (eql-specializer model))
                 `(defmethod initialize-instance :around ((owner (eql ',model)) &rest arguments)
                    (declare (ignore owner arguments))
                    ;; This more-specific outer method never reaches capture.
                    (transfer))))
           model)))))
(defun install-legacy-fault (offer mode)
  (let ((qualifier (ecase mode
                     (:legacy-before :before) (:legacy-after :after)
                     ((:legacy-around :nested-legacy) :around))))
    (install-method 'bind-object-model (list qualifier)
      (list (eql-specializer offer) (find-class 't) (find-class 't))
      `(defmethod bind-object-model ,qualifier ((model (eql ',offer)) layout starts)
         ,@(unless (eq qualifier :around) '((declare (ignore model layout starts))))
         ,(cond
            ((eq mode :nested-legacy)
             '(if *inside-legacy* (call-next-method)
                  (let ((*inside-legacy* t))
                    (capture-model (bind-object-model model layout starts))
                    (transfer))))
            ((eq qualifier :around)
             '(multiple-value-prog1 (call-next-method) (capture-model) (transfer)))
            ((eq qualifier :after) '(progn (capture-model) (transfer)))
            (t '(transfer)))))))

(defun make-history (word-p mode &optional (exit-mode :error) cleanup-mode)
  (let* ((*history* (%make-history :word-p word-p :mode mode :exit-mode exit-mode
                                 :cleanup-mode cleanup-mode))
         (observation (make-construction-observation))
         (*construction-observation* observation))
    (setf (history-observation *history*) observation)
    (call-with-methods
     (lambda ()
       (setf (history-outcome *history*)
             (multiple-value-list
              (catch 'binding-cleanup-exit
                (catch 'binding-exit
                  (handler-case
                      (make-quality-world :algorithm :marksweep
                        :model-factory (and word-p
                          (lambda () (clamsara.word-model:make-word-object-model
                            :kind-capacity 16 :location-capacity 32 :handle-capacity 256
                            :stage-capacity 16 :max-object-bytes 256)))
                        :configure-model
                        (lambda (offer)
                          (setf (history-offer *history*) offer)
                          (install-registration-observer offer)
                          (case mode
                            ((:legacy-before :legacy-after :legacy-around :nested-legacy)
                             (install-legacy-fault offer mode))
                            ((:incomplete-pools :incomplete-inventory)
                             (install-owner-initializer-hook mode))
                            ((:initializer-replacement-normal :initializer-replacement-exit)
                             (install-initializer-replacement mode))
                            ((:allocator-before-capture :initializer-before-capture)
                             (install-pre-capture-hook mode)))
                          (when cleanup-mode
                            (install-release-fault offer
                              (if (eq mode :release-around) :around :after))))
                        :configure-plan
                        (lambda (plan)
                          (when (member mode '(:post-return :stage :handle :release-after :release-around
                                              :initializer-replacement-normal))
                            (install-plan-failure plan))))
                    (error (condition) (setf (history-caught *history*) condition)))))))))
    (unless (history-construction *history*)
      (setf (history-construction *history*) (observed-construction observation)))
    (when (history-construction *history*)
      (setf (history-configuration *history*)
            (clamsara::construction-configuration (history-construction *history*))))
    *history*))

(defun produce-history (word-p mode &optional (exit-mode :error) cleanup-mode)
  ;; Leaving the producer's Lisp frame avoids treating its raw array locals as
  ;; proof. JOIN is not asserted to certify native thread-resource retirement.
  (sb-thread:join-thread
   (sb-thread:make-thread (lambda () (make-history word-p mode exit-mode cleanup-mode)))))
(defun assert-original-exit (history &optional cleanup-throw-p)
  (if (or cleanup-throw-p (eq :throw (history-exit-mode history)))
      (check (and (null (history-caught history))
                  (equal (history-outcome history)
                         (if cleanup-throw-p
                             (list :cleanup 89 (history-cleanup-original history))
                             (list :original 71 (history-original history)))))
             "Changed actual THROW values in ~S" (history-mode history))
      (check (original-cause-p (history-caught history) (history-original history))
             "Changed original ERROR cause in ~S: ~S" (history-mode history) (history-caught history))))
(defun assert-private-failed (history)
  (check (eq :failed (clamsara::%configuration-state (history-configuration history)))
         "Failed binding manufactured a published/shutdown state")
  (check (not (eq :closing (clamsara::%context-state (history-construction history))))
         "Private cleanup impersonated published shutdown"))
(defun assert-held (history)
  (assert-private-failed history)
  (let* ((construction (history-construction history)) (entry (history-entry history))
         (older (rest (member entry (clamsara::%context-transaction-log construction) :test #'eq))))
    (check (and entry (eq :release-failed (clamsara::%transaction-entry-phase entry))
                (not (clamsara::%transaction-entry-released-p entry))
                (construction-cleanup-failure construction)
                (eq :unwinding (clamsara::%context-state construction)))
           "Unknown/busy binding incorrectly acknowledged release")
    (check (and older (every (lambda (e) (not (clamsara::%transaction-entry-released-p e))) older))
           "Older dependencies released under an unacknowledged binding")
    (check (clamsara::%simulator-layout-active-p
            (configuration-layout (history-configuration history)))
           "Retained binding lost its exact installed layout")))
(defun assert-ready-inventory (history)
  (let ((receipt (history-receipt history)))
    (check (and (eq :ready (clamsara::%binding-phase receipt))
                (clamsara::%binding-whole-returned-p receipt)
                (eq (history-model history) (clamsara::%binding-model receipt)))
           "No complete exact owner handoff")
    (if (clamsara::%transaction-entry-released-p (history-entry history))
        (check (null (clamsara::%binding-inventory receipt))
               "Released opaque cap still owns its original bulk inventory")
        (let* ((construction (history-construction history))
               (resource (clamsara::%resource-state-release-capability
                          (gethash :configuration-auxiliary (clamsara::%context-resources construction))))
               (manifest (clamsara::%simulator-resource-manifest resource)))
          (check (not (clamsara::%simulator-resource-released-p resource))
                 "Unacknowledged release lost independent inventory ownership")
          (loop for pointer across (history-weak history) do
            (check (find (sb-ext:weak-pointer-value pointer) manifest :test #'eq)
                   "Independent manifest omitted an actual original payload plane"))))))
(defun retry-same-history (history)
  (let ((entry (history-entry history)))
    ;; Public construction produced the retained transaction. This is its
    ;; existing private unwind operation, not a fabricated shutdown lifecycle.
    (clamsara::%prepublication-unwind (history-configuration history) :test-retry)
    (check (and (eq entry (history-entry history))
                (clamsara::%transaction-entry-released-p entry)
                (eq :released (clamsara::%context-state (history-construction history))))
           "Same binding transaction retry did not acknowledge")
    (check (and (null (payload-bytes (history-model history)))
                (null (payload-words (history-model history))))
           "Acknowledged binding retained payload")
    (check (null (clamsara::%binding-inventory (history-receipt history)))
           "Acknowledged retry left an issued cap owning bulk")
    (sb-ext:gc :full t)
    (check (dead-planes-p history) "Acknowledged retry retains original payload planes")))

(defun run-model-binding-baseline (&optional (expected :auto))
  "Old source: :RETAINED; fixed source: :RETIRED. Only ordinary public FULL GC."
  (dolist (word-p '(nil t))
    (let* ((history (produce-history word-p :post-return))
           (actual (if (and (null (payload-bytes (history-model history)))
                           (null (payload-words (history-model history)))) :retired :retained))
           (wanted (if (eq expected :auto) (if (history-entry history) :retired :retained) expected)))
      (push history *kept*)
      (assert-original-exit history)
      (assert-private-failed history)
      (check (eq wanted actual) "Binding baseline expected ~S, got ~S" wanted actual)
      (sb-ext:gc :full t)
      (check (if (eq actual :retired) (dead-planes-p history) (live-planes-p history))
             "Baseline reachability disagrees with the actual payload owner")
      (format t "~&MODEL-BINDING baseline ~A actual payload planes ~S; failed configuration/model retained~%"
              (if word-p :word :host) actual)))
  t)

(defun run-model-binding-tests ()
  (run-model-binding-baseline :retired)
  (dolist (word-p '(nil t))
    (dolist (mode '(:stage :handle))
      (let ((history (produce-history word-p mode)))
        (push history *kept*) (assert-original-exit history) (assert-held history)
        (assert-ready-inventory history)
        (check (live-planes-p history) "Busy binding partially detached")
        (check (equal '(:released :complete nil)
                      (multiple-value-list
                       (if (eq mode :stage)
                           (release-staged-object (history-model history) (history-stage history))
                           (release-reference-location-handle (history-model history) (history-handle history)))))
               "Public release of actual caller-owned lease refused")
        (setf (history-stage history) nil (history-handle history) nil)
        (retry-same-history history)))
    (dolist (mode '(:release-after :release-around))
      (dolist (cleanup-mode '(:error :throw))
        (let ((history (produce-history word-p mode :error cleanup-mode)))
          (push history *kept*)
          (assert-original-exit history (eq cleanup-mode :throw))
          (assert-held history) (assert-ready-inventory history)
          (check (and (null (payload-bytes (history-model history)))
                      (null (payload-words (history-model history))))
                 "Fault did not follow actual physical detach")
          (sb-ext:gc :full t)
          (check (live-planes-p history) "Full-GF exit lost original detached inventory")
          (retry-same-history history))))
    (dolist (mode '(:legacy-before :legacy-after :legacy-around :nested-legacy
                   :incomplete-pools :incomplete-inventory
                   :allocator-before-capture :initializer-before-capture
                   :inventory-registration :auxiliary-registration))
      (dolist (exit-mode '(:error :throw))
        (let ((history (produce-history word-p mode exit-mode)))
          (push history *kept*) (assert-original-exit history) (assert-held history)
          (check (not (clamsara::%binding-whole-returned-p (history-receipt history)))
                 "Unknown whole legacy invocation manufactured a normal return")
          (case mode
            ((:legacy-before :allocator-before-capture :initializer-before-capture)
             (check (null (clamsara::%binding-model (history-receipt history)))
                    "Pre-capture exit invented captured owner authority"))
            (:incomplete-pools
             (check (eq :initializing (clamsara::%binding-phase (history-receipt history)))
                    "Incomplete record pools were admitted as ready"))
            ((:incomplete-inventory :inventory-registration :auxiliary-registration)
             (check (and (eq :inventory (clamsara::%binding-phase (history-receipt history)))
                         (clamsara::%binding-inventory (history-receipt history)))
                    "Partial real inventory was admitted as complete")))
          (when (member mode '(:inventory-registration :auxiliary-registration))
            (check (and (arrayp (payload-bytes (history-model history)))
                        (arrayp (payload-words (history-model history))))
                   "Unacknowledged independent registration detached payload")
            (let* ((resource (clamsara::%resource-state-release-capability
                              (gethash :configuration-auxiliary
                                       (clamsara::%context-resources (history-construction history)))))
                   (registered (find (history-receipt history)
                                     (clamsara::%simulator-resource-manifest resource) :test #'eq)))
              (check (eq (not (null registered)) (eq mode :inventory-registration))
                     "Registration failure did not occur at the actual recorded prefix")))
          (when (history-weak history)
            (sb-ext:gc :full t)
            (check (live-planes-p history) "Unknown constructor/bind prefix detached its actual payload")))))
    ;; A post-return THROW must also survive ordinary acknowledged cleanup.
    (let ((history (produce-history word-p :post-return :throw)))
      (push history *kept*) (assert-original-exit history) (assert-private-failed history)
      (check (eq :released (clamsara::%context-state (history-construction history)))
             "Known post-return THROW did not acknowledge cleanup"))
    ;; Normal constructor acknowledgment remains available when an ordinary
    ;; same-specializer initializer method replaces best-effort early capture.
    (let ((history (produce-history word-p :initializer-replacement-normal)))
      (push history *kept*) (assert-original-exit history) (assert-private-failed history)
      (assert-ready-inventory history)
      (check (and (clamsara::%transaction-entry-released-p (history-entry history))
                  (eq :released (clamsara::%context-state (history-construction history)))
                  (null (payload-bytes (history-model history)))
                  (null (payload-words (history-model history))))
             "Normal replacement constructor return lost actual owner retirement")
      (sb-ext:gc :full t)
      (check (dead-planes-p history) "Normal replacement return retained actual retired payload"))
    (dolist (exit-mode '(:error :throw))
      (let ((history (produce-history word-p :initializer-replacement-exit exit-mode)))
        (push history *kept*) (assert-original-exit history) (assert-held history)
        (check (and (eq :constructing (clamsara::%binding-phase (history-receipt history)))
                    (null (clamsara::%binding-model (history-receipt history)))
                    (not (clamsara::%binding-whole-returned-p (history-receipt history))))
               "Unknown replacement initializer exit invented constructor acknowledgment")
        (sb-ext:gc :full t)
        (check (live-planes-p history) "Unknown replacement initializer exit lost real retained payload"))))
  (format t "~&MODEL-BINDING 62 actual Host/Word public construction, registration exits, lease refusal, whole-GF retry, unknown-prefix/replacement histories PASS~%")
  t)
