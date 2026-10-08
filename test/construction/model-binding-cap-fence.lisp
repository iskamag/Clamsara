;;;; Load after quality/support, word-model, and construction/model-binding.
;;;; Actual public auxiliary release attempts from full binding qualifiers.
(defpackage #:clamsara.construction.model-binding-cap-fence.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-model-binding-cap-fence-tests))
(in-package #:clamsara.construction.model-binding-cap-fence.test)

(defstruct fence-history history lifecycle qualifier exit-mode refused-p)
(defvar *fence* nil)
(defvar *kept* nil)
(defun producer (function) (sb-thread:join-thread (sb-thread:make-thread function)))
(defun auxiliary-state (history)
  (gethash :configuration-auxiliary
           (clamsara::%context-resources
            (clamsara.construction.model-binding.test::history-construction history))))
(defun auxiliary-resource (history)
  (clamsara::%resource-state-release-capability (auxiliary-state history)))
(defun assert-original-manifest (history)
  (let* ((resource (auxiliary-resource history))
         (manifest (clamsara::%simulator-resource-manifest resource)))
    (check (and manifest (not (clamsara::%simulator-resource-released-p resource))
                (not (clamsara::%resource-state-released-p (auxiliary-state history))))
           "Binding qualifier lost its independent original-backing owner")
    (loop for pointer across (clamsara.construction.model-binding.test::history-weak history) do
      (multiple-value-bind (plane live-p) (sb-ext:weak-pointer-value pointer)
        (check (and live-p (find plane manifest :test #'eq))
               "Auxiliary manifest omitted an actual original payload plane")))))
(defun attempt-early-auxiliary-release (configuration)
  (let* ((history (fence-history-history *fence*))
         (construction (clamsara.construction.model-binding.test::history-construction history))
         (entry (clamsara.construction.model-binding.test::history-entry history))
         (state (auxiliary-state history)) (resource (auxiliary-resource history))
         (manifest (clamsara::%simulator-resource-manifest resource))
         (handle (construction-resource construction :configuration-auxiliary)))
    (check (and (eq configuration (clamsara.construction.model-binding.test::history-configuration history))
                (eq :releasing (clamsara::%transaction-entry-phase entry))
                (not (clamsara::%transaction-entry-released-p entry))
                (eq (fence-history-lifecycle *fence*) (clamsara::%context-state construction))
                (eq handle (clamsara::%resource-state-handle state)))
           "Auxiliary attempt did not enter the actual unacknowledged binding call")
    (assert-original-manifest history)
    (let ((reason
            (handler-case
                (progn (release-construction-resource construction :configuration-auxiliary handle)
                       :incorrectly-returned)
              (clamsara::construction-rejected (condition)
                (clamsara::construction-rejection-reason condition)))))
      (format t "~&CAP-FENCE ~A ~A ~A public aux verdict=~S released=~S manifest-preserved=~S binding-ACK=~S~%"
              (if (clamsara.construction.model-binding.test::history-word-p history) :word :host)
              (fence-history-lifecycle *fence*) (fence-history-qualifier *fence*) reason
              (clamsara::%simulator-resource-released-p resource)
              (eq manifest (clamsara::%simulator-resource-manifest resource))
              (clamsara::%transaction-entry-released-p entry))
      (check (eq :object-model-backing-still-owned reason)
             "Public auxiliary release passed an unacknowledged binding owner"))
    (check (and (eq manifest (clamsara::%simulator-resource-manifest resource))
                (not (clamsara::%resource-state-released-p state))
                (not (clamsara::%simulator-resource-released-p resource))
                (not (clamsara::%transaction-entry-released-p entry)))
           "Refused auxiliary release changed manifest or acknowledgment")
    (assert-original-manifest history)
    (setf (fence-history-refused-p *fence*) t)))
(defun install-fence-qualifier (offer qualifier)
  (clamsara.construction.model-binding.test::install-method
   'release-object-model-binding (list qualifier)
   (list (sb-mop:intern-eql-specializer offer) (find-class 't) (find-class 't))
   `(defmethod release-object-model-binding ,qualifier
        ((provider (eql ',offer)) capability configuration)
      (declare (ignore provider capability))
      ,@(when (eq qualifier :around) '((call-next-method)))
      (attempt-early-auxiliary-release configuration)
      (clamsara.construction.model-binding.test::transfer t))))

(defun build-history (word-p lifecycle qualifier exit-mode)
  (let* ((history (clamsara.construction.model-binding.test::%make-history
                   :word-p word-p :mode :post-return :cleanup-mode exit-mode))
         (clamsara.construction.model-binding.test::*history* history)
         (*fence* (make-fence-history :history history :lifecycle lifecycle
                                     :qualifier qualifier :exit-mode exit-mode)))
    (clamsara.construction.model-binding.test::call-with-methods
     (lambda ()
       (setf (clamsara.construction.model-binding.test::history-outcome history)
             (multiple-value-list
              (catch 'clamsara.construction.model-binding.test::binding-cleanup-exit
                (handler-case
                    (let ((world
                            (make-quality-world :algorithm :marksweep
                              :model-factory (and word-p
                                (lambda () (clamsara.word-model:make-word-object-model
                                  :kind-capacity 16 :location-capacity 32 :handle-capacity 256
                                  :stage-capacity 16 :max-object-bytes 256)))
                              :configure-model
                              (lambda (offer)
                                (setf (clamsara.construction.model-binding.test::history-offer history) offer)
                                (clamsara.construction.model-binding.test::install-registration-observer offer)
                                (install-fence-qualifier offer qualifier))
                              :configure-plan
                              (and (eq lifecycle :unwinding)
                                   #'clamsara.construction.model-binding.test::install-plan-failure))))
                      ;; Published close has no fabricated private state. The
                      ;; real quality mutator discharges and publicly unbinds.
                      (clamsara.construction.model-binding.test::capture-model (world-model world))
                      (dotimes (index (clamsara.quality.support::world-root-count world))
                        (set-world-root world index nil))
                      (check (eq :complete (cycle-result-status (collect-world world)))
                             "Published fence setup failed to discharge")
                      (check (eq :unbound (unbind-mutator (world-configuration world) (world-context world)))
                             "Published fence setup failed to unbind")
                      (shutdown-configuration (world-configuration world)))
                  (error (condition)
                    (setf (clamsara.construction.model-binding.test::history-caught history) condition))))))))
    *fence*))
(defun assert-exit (fence)
  (let* ((history (fence-history-history fence))
         (throw-p (eq :throw (fence-history-exit-mode fence))))
    (if (eq :unwinding (fence-history-lifecycle fence))
        ;; Cleanup ERROR retains the original provider ERROR cause. A cleanup
        ;; THROW follows CL transfer semantics and supplies its original values.
        (progn
          (clamsara.construction.model-binding.test::assert-original-exit history throw-p)
          (check (if throw-p
                     (eq :non-local-exit
                         (construction-cleanup-failure
                          (clamsara.construction.model-binding.test::history-construction history)))
                     (eq (clamsara.construction.model-binding.test::history-cleanup-original history)
                         (construction-cleanup-failure
                          (clamsara.construction.model-binding.test::history-construction history))))
                 "Private fence cleanup lost its actual ERROR/THROW owner"))
        (if throw-p
            (check (and (null (clamsara.construction.model-binding.test::history-caught history))
                        (equal (clamsara.construction.model-binding.test::history-outcome history)
                               (list :cleanup 89
                                     (clamsara.construction.model-binding.test::history-cleanup-original history))))
                   "Published fence changed original THROW values")
            (check (eq (clamsara.construction.model-binding.test::history-caught history)
                       (clamsara.construction.model-binding.test::history-cleanup-original history))
                   "Published fence changed the original ERROR")))))
(defun assert-held (fence)
  (let* ((history (fence-history-history fence))
         (construction (clamsara.construction.model-binding.test::history-construction history))
         (configuration (clamsara.construction.model-binding.test::history-configuration history))
         (entry (clamsara.construction.model-binding.test::history-entry history))
         (model (clamsara.construction.model-binding.test::history-model history))
         (older (rest (member entry (clamsara::%context-transaction-log construction) :test #'eq))))
    (check (and (fence-history-refused-p fence)
                (eq (fence-history-lifecycle fence) (clamsara::%context-state construction))
                (eq :release-failed (clamsara::%transaction-entry-phase entry))
                (not (clamsara::%transaction-entry-released-p entry))
                older (every (lambda (e) (not (clamsara::%transaction-entry-released-p e))) older)
                (eq (if (eq :unwinding (fence-history-lifecycle fence)) :failed :closing)
                    (clamsara::%configuration-state configuration))
                (null (clamsara.construction.model-binding.test::payload-bytes model))
                (null (clamsara.construction.model-binding.test::payload-words model)))
           "Unknown binding qualifier acknowledged disposal or lost its real lifecycle")
    (sb-ext:gc :full t)
    (assert-original-manifest history)))
(defun run-one (word-p lifecycle qualifier exit-mode)
  (let* ((fence (producer (lambda () (build-history word-p lifecycle qualifier exit-mode))))
         (history (fence-history-history fence))
         ;; These actual issued objects remain strong before and after retry.
         (cap (clamsara.construction.model-binding.test::history-receipt history))
         (entry (clamsara.construction.model-binding.test::history-entry history))
         (configuration (clamsara.construction.model-binding.test::history-configuration history))
         (model (clamsara.construction.model-binding.test::history-model history)))
    (push fence *kept*)
    (assert-exit fence)
    (producer (lambda () (assert-held fence)))
    (producer
     (lambda ()
       ;; The exact scoped fault method has unwound; retry the existing entry.
       (if (eq lifecycle :unwinding)
           (clamsara::%prepublication-unwind configuration :fence-retry)
           (check (equal '(:complete nil) (multiple-value-list (shutdown-configuration configuration)))
                  "Published same-entry retry did not close"))))
    (check (and (eq cap (clamsara.construction.model-binding.test::history-receipt history))
                (eq entry (clamsara.construction.model-binding.test::history-entry history))
                (eq configuration (clamsara.construction.model-binding.test::history-configuration history))
                (eq model (clamsara.construction.model-binding.test::history-model history))
                (clamsara::%transaction-entry-released-p entry)
                (eq :released
                    (clamsara::%context-state
                     (clamsara.construction.model-binding.test::history-construction history)))
                (clamsara::%simulator-resource-released-p (auxiliary-resource history))
                (null (clamsara::%simulator-resource-manifest (auxiliary-resource history))))
           "Same issued-cap/entry retry lost authority or failed to release the independent manifest")
    (sb-ext:gc :full t)
    (check (clamsara.construction.model-binding.test::dead-planes-p history)
           "Retained issued cap/config/model pin payload after the fence retry")))
(defun run-model-binding-cap-fence-tests ()
  (dolist (word-p '(nil t))
    (dolist (lifecycle '(:unwinding :closing))
      (dolist (qualifier '(:after :around))
        (dolist (exit-mode '(:error :throw))
          (run-one word-p lifecycle qualifier exit-mode)))))
  (format t "~&ISSUED-BINDING-CAP-FENCE 16 actual Host/Word public unwind/close qualifier refusal and same-entry retry histories PASS~%")
  t)
