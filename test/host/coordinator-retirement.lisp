;;;; Retired coordinator identity, independent manifest custody and raw loans.
(defpackage #:clamsara.host.coordinator-retirement.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-coordinator-retirement-tests))
(in-package #:clamsara.host.coordinator-retirement.test)

(defstruct owner configuration coordinator historical token weak raw marker outcome replacement-weak)
(defvar *kept* nil)
(defvar *hook-owner* nil)
(defvar *hook-mode* nil)
(defvar *initialization-owner* nil)
(defvar *late-query-owner* nil)
(defvar *late-query-count* 0)

(defun produced (function)
  (sb-thread:join-thread (sb-thread:make-thread function)))
(defun live-roles (owner)
  (loop for role in '(bank joined unissued-record)
        for weak in (owner-weak owner)
        when (nth-value 1 (sb-ext:weak-pointer-value weak)) collect role))
(defun watch-world (world &optional raw-p)
  (let* ((coordinator (world-coordinator world))
         (bank (clamsara::simulator-coordinator-coverage coordinator)))
    (make-owner :configuration (world-configuration world) :coordinator coordinator
                :token (world-root-token world)
                :weak (mapcar #'sb-ext:make-weak-pointer
                              (list bank (clamsara::simulator-joined-providers coordinator)
                                    (aref bank 31)))
                :raw (when raw-p bank)
                :marker (make-condition 'simple-error :format-control "original coordinator exit"))))
(defun history-stop (owner)
  (multiple-value-bind (token reason)
      (request-safepoint (owner-coordinator owner) :all :history)
    (assert (null reason))
    (multiple-value-bind (same coverage failure)
        (await-safepoint (owner-coordinator owner) token)
      (assert (and (eql same token) coverage (null failure)))
      (setf (owner-historical owner) coverage)
      (assert (eq :released (release-safepoint (owner-coordinator owner) token))))))
(defun observe (owner expected)
  ;; Disclosed isolated reachability boundary. Production retirement does not
  ;; collect, scrub machine stacks, clear caches or alter failed ownership.
  (pushnew owner *kept*)
  (sb-ext:gc :full t)
  (assert (equal expected (live-roles owner)) () "Expected ~S, got ~S" expected (live-roles owner)))
(defun assert-history (owner)
  (let* ((coordinator (owner-coordinator owner))
         (token (clamsara::simulator-coverage-token (owner-historical owner)))
         (base (clamsara::simulator-stop-base coordinator))
         (next (clamsara::simulator-stop-next coordinator)))
    (dotimes (index next)
      (assert (eq :already-released (release-safepoint coordinator (+ base index)))))
    (dolist (wrong (list nil :wrong (1- base) (+ base next) (1+ most-positive-fixnum)))
      (assert (eq :invalid (release-safepoint coordinator wrong))))
    (assert (eq :already-released (release-safepoint coordinator token)))
    (assert (eq :configuration-closed (nth-value 1 (request-safepoint coordinator :all :late))))
    (assert (clamsara::simulator-coordinator-retired-p coordinator))
    (assert (= 32 (clamsara::simulator-stop-capacity coordinator)))
    (assert (not (fboundp '(setf clamsara::simulator-stop-capacity))))
    (assert (eq coordinator (clamsara::simulator-coverage-coordinator (owner-historical owner))))
    (assert (not (clamsara::simulator-coverage-protected-p (owner-historical owner))))
    (assert (clamsara::simulator-provider-token-active-p (owner-token owner)))))

(defun closed-history (&optional raw-p)
  (let ((owner
          (produced (lambda ()
                      (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
                             (owner (watch-world world raw-p)))
                        (history-stop owner)
                        (close-quality-world world)
                        owner)))))
    (observe owner (if raw-p '(bank unissued-record) nil))
    (assert-history owner)
    (when raw-p
      (assert (eq (owner-raw owner) (sb-ext:weak-pointer-value (first (owner-weak owner)))))
      (assert (= 32 (length (owner-raw owner)))))))

(defun hook ()
  (ecase *hook-mode*
    (:error (error (owner-marker *hook-owner*)))
    (:throw (throw 'coordinator-exit (values :original 71 (owner-marker *hook-owner*))))
    (:reenter
     (assert (handler-case
                 (progn (shutdown-configuration (owner-configuration *hook-owner*)) nil)
               (clamsara::construction-rejected (condition)
                 (eq :shutdown-busy (clamsara::construction-rejection-reason condition))))))))
(defun with-deactivation-method (owner qualifier mode function)
  (let* ((coordinator (owner-coordinator owner))
         (generic #'deactivate-component)
         (method
           (eval `(defmethod deactivate-component ,qualifier
                      ((coordinator (eql ',coordinator)) context)
                    (declare (ignore coordinator context))
                    ,@(when (eq qualifier :around) '((call-next-method)))
                    ,(if (eq mode :repeat) '(call-next-method) '(hook))))))
    (unwind-protect
         (let ((*hook-owner* owner) (*hook-mode* mode)) (funcall function))
      (remove-method generic method))))
(defun capture-close (owner world)
  (setf (owner-outcome owner)
        (multiple-value-list
         (catch 'coordinator-exit
           (handler-case (progn (close-quality-world world) :returned)
             (error (condition) (values :error condition)))))))

(defun qualified-history (qualifier mode)
  (let ((owner
          (produced
           (lambda ()
             (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
                    (owner (watch-world world)))
               (history-stop owner)
               (with-deactivation-method owner qualifier mode
                 (lambda () (capture-close owner world)))
               (ecase mode
                 (:error (assert (eq (owner-marker owner) (second (owner-outcome owner)))))
                 (:throw (assert (equal (list :original 71 (owner-marker owner))
                                        (owner-outcome owner)))))
               owner)))))
    ;; The original bank remains independently held even if the primary
    ;; detached its own fields. No completed deactivation ACK is invented.
    (assert (eq :closing (clamsara::%configuration-state (owner-configuration owner))))
    (observe owner '(bank joined unissued-record))
    (assert (equal '(:complete nil)
                   (multiple-value-list (shutdown-configuration (owner-configuration owner)))))
    (observe owner nil)
    (assert-history owner)))

(defun normal-combination-history (mode)
  (let ((owner
          (produced
           (lambda ()
             (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
                    (owner (watch-world world)))
               (history-stop owner)
               (with-deactivation-method owner :around mode
                 (lambda () (close-quality-world world)))
               owner)))))
    (observe owner nil)
    (assert-history owner)))

(defun protected-snapshot-history ()
  (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
         (coordinator (world-coordinator world))
         (bank (clamsara::simulator-coordinator-coverage coordinator)))
    (assert (eq :unbound (unbind-mutator (world-configuration world) (world-context world))))
    (multiple-value-bind (token reason) (request-safepoint coordinator :all :old-cut)
      (assert (null reason))
      (multiple-value-bind (same coverage failure) (await-safepoint coordinator token)
        (assert (and (eql same token) (null failure)))
        (with-root-snapshot
         (world-roots world) coverage
         (lambda (snapshot)
           (declare (ignore snapshot))
           (assert (equal '(:retained :coordinator-stop-retained)
                          (multiple-value-list (drain-component coordinator (world-configuration world)))))
           ;; The earlier ordinary-runtime admission also truthfully refuses
           ;; this actual covering stop, before closing/deactivation effects.
           (signals-runtime-reason
            (lambda () (shutdown-configuration (world-configuration world)))
            :collection-busy)
           (assert (eq bank (clamsara::simulator-coordinator-coverage coordinator)))
           (assert (not (clamsara::simulator-coordinator-retired-p coordinator)))
           (assert (plusp (clamsara::simulator-coverage-borrowers coverage)))))
        (assert (eq :released (release-safepoint coordinator token)))
        (assert (equal '(:complete nil)
                       (multiple-value-list (shutdown-configuration (world-configuration world)))))))))

(defun missing-manifest-history ()
  (let ((owner
          (produced
           (lambda ()
             (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
                    (owner (watch-world world))
                    (coordinator (owner-coordinator owner))
                    (construction (world-context world)))
               (declare (ignore construction))
               (history-stop owner)
               (let* ((context (clamsara::configuration-construction-context (world-configuration world)))
                      (state (gethash :configuration-auxiliary (clamsara::%context-resources context)))
                      (resource (clamsara::%resource-state-release-capability state))
                      (manifest (clamsara::%simulator-resource-manifest resource))
                      (bank (clamsara::simulator-coordinator-coverage coordinator))
                      (index (position bank manifest :test #'eq)))
                 (assert index)
                 ;; A real corrupted registration does not authorize detach.
                 (setf (aref manifest index) nil)
                 (assert (handler-case (progn (close-quality-world world) nil)
                           (clamsara::host-protocol-error (condition)
                             (eq :coordinator-backing-not-retained (clamsara::host-error-reason condition)))))
                 (assert (eq bank (clamsara::simulator-coordinator-coverage coordinator)))
                 (setf (aref manifest index) bank))
               owner)))))
    (observe owner '(bank joined unissued-record))
    (assert (eq :complete (shutdown-configuration (owner-configuration owner))))
    (observe owner nil)
    (assert-history owner)))

(defun corrupted-prefix-history ()
  (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
         (owner (watch-world world))
         (coordinator (owner-coordinator owner)))
    (history-stop owner)
    (assert (eq :unbound (unbind-mutator (world-configuration world) (world-context world))))
    (let ((record (owner-historical owner)))
      (setf (clamsara::simulator-coverage-terminal-result record) nil)
      (assert (equal '(:retained :coordinator-stop-retained)
                     (multiple-value-list (shutdown-configuration (world-configuration world)))))
      (assert (not (clamsara::simulator-coordinator-retired-p coordinator)))
      (setf (clamsara::simulator-coverage-terminal-result record) :released))
    (assert (eq :complete (shutdown-configuration (world-configuration world))))
    (let ((next (clamsara::simulator-stop-next coordinator)))
      (setf (clamsara::simulator-stop-next coordinator) (1+ (clamsara::simulator-stop-capacity coordinator)))
      (assert (eq :invalid (release-safepoint coordinator (clamsara::simulator-stop-base coordinator))))
      (setf (clamsara::simulator-stop-next coordinator) next))
    (assert-history owner)))

(defun private-initialization-history ()
  (let ((owner
          (produced
           (lambda ()
             (let ((*initialization-owner* nil) (method nil))
               (unwind-protect
                    (assert
                     (handler-case
                         (progn
                           (make-quality-world
                            :stop-capacity 32 :root-count 1
                            :configure-plan
                            (lambda (plan)
                              (let ((coordinator (clamsara::%plan-coordinator plan)))
                                (setf method
                                      (eval `(defmethod initialize-component :after
                                                 ((coordinator (eql ',coordinator)) context)
                                               (setf *initialization-owner*
                                                     (make-owner
                                                      :configuration (clamsara::construction-configuration context)
                                                      :coordinator coordinator
                                                      :marker (make-condition 'simple-error :format-control "private initializer exit")))
                                               (error (owner-marker *initialization-owner*))))))))
                           nil)
                       (error (condition)
                         (and *initialization-owner*
                              (eq condition (owner-marker *initialization-owner*))))))
                 (when method (remove-method #'initialize-component method)))
               (let* ((owner *initialization-owner*)
                      (bank (clamsara::simulator-coordinator-coverage (owner-coordinator owner))))
                 (assert bank)
                 (assert (eq :released (clamsara::%context-state
                                       (clamsara::configuration-construction-context (owner-configuration owner)))))
                 (setf (owner-weak owner) (mapcar #'sb-ext:make-weak-pointer
                                                (list bank
                                                      (clamsara::simulator-joined-providers (owner-coordinator owner))
                                                      (aref bank 31))))
                 owner))))))
    ;; Private initialization preceded independent auxiliary enumeration.
    ;; Its coordinator remains a real owner, not a manufactured absence ACK.
    (observe owner '(bank joined unissued-record))))

(defun foreign-token-and-root-service-history ()
  (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
         (owner (watch-world world))
         (coordinator (owner-coordinator owner))
         (roots (world-roots world)))
    (history-stop owner)
    (close-quality-world world)
    ;; The independent raw service and its actual registration remain usable.
    (assert (null (root-provider-load roots (owner-token owner)
                                     (clamsara::simulator-root-location (world-root-provider world) 0))))
    (let* ((other (make-simulator-coordinator roots :stop-capacity 1))
           (next (clamsara::simulator-stop-next coordinator)))
      (multiple-value-bind (foreign reason) (request-safepoint other :all :foreign)
        (assert (null reason))
        (assert (eq :invalid (release-safepoint coordinator foreign)))
        (assert (= next (clamsara::simulator-stop-next coordinator)))
        (multiple-value-bind (same coverage failure) (await-safepoint other foreign)
          (assert (and (eql same foreign) coverage (null failure)))
          (assert (eq :released (release-safepoint other foreign))))))
    (assert-history owner)))

(defun late-query-history ()
  (let ((owner
          (produced
           (lambda ()
             (let* ((world (make-quality-world :stop-capacity 32 :root-count 1))
                    (owner (watch-world world))
                    (coordinator (owner-coordinator owner))
                    (*late-query-owner* owner) (*late-query-count* 0)
                    (generic #'clamsara::simulator-joined-providers)
                    (method
                      (eval `(defmethod clamsara::simulator-joined-providers :around
                                 ((coordinator (eql ',coordinator)))
                               (multiple-value-prog1 (call-next-method)
                                 (when (eq :closing (clamsara::%configuration-state
                                                    (owner-configuration *late-query-owner*)))
                                   (incf *late-query-count*)
                                   (when (= 2 *late-query-count*)
                                     ;; Created by this actual full getter, with
                                     ;; no independent manifest or raw owner.
                                     (let ((replacement (copy-seq (slot-value coordinator 'clamsara::coverage))))
                                       (setf (owner-replacement-weak *late-query-owner*)
                                             (sb-ext:make-weak-pointer replacement)
                                             (slot-value coordinator 'clamsara::coverage) replacement)))))))))
               (history-stop owner)
               (unwind-protect (capture-close owner world)
                 (remove-method generic method))
               (assert (= 2 *late-query-count*))
               owner)))))
    (push owner *kept*)
    (sb-ext:gc :full t)
    (format t "~&COORDINATOR-LATE-QUERY state=~S outcome=~S replacement-live=~S originals=~S~%"
            (clamsara::%configuration-state (owner-configuration owner))
            (first (owner-outcome owner))
            (nth-value 1 (sb-ext:weak-pointer-value (owner-replacement-weak owner)))
            (live-roles owner))
    (assert (eq :error (first (owner-outcome owner))))
    (assert (typep (second (owner-outcome owner)) 'clamsara::host-protocol-error))
    (assert (eq :coordinator-retirement-state-changed
                (clamsara::host-error-reason (second (owner-outcome owner)))))
    (assert (eq :closing (clamsara::%configuration-state (owner-configuration owner))))
    (assert (not (clamsara::simulator-coordinator-retired-p (owner-coordinator owner))))
    (assert (null (owner-raw owner)))
    (assert (nth-value 1 (sb-ext:weak-pointer-value (owner-replacement-weak owner))))
    (observe owner '(bank joined unissued-record))
    ;; The injected owner takes a real raw loan of its replacement before
    ;; restoring the exact independently manifested original for retry. Both
    ;; actual owners remain held, no replacement is discarded to pass GC.
    (produced
     (lambda ()
       (let* ((coordinator (owner-coordinator owner))
              (original (sb-ext:weak-pointer-value (first (owner-weak owner))))
              (context (clamsara::configuration-construction-context (owner-configuration owner))))
         (assert (clamsara::%simulator-auxiliary-retains-object-p context original))
         (setf (owner-raw owner) (slot-value coordinator 'clamsara::coverage)
               (slot-value coordinator 'clamsara::coverage) original)
         (assert (equal '(:complete nil)
                        (multiple-value-list (shutdown-configuration (owner-configuration owner))))))))
    (observe owner '(unissued-record))
    (assert (eq (owner-raw owner) (sb-ext:weak-pointer-value (owner-replacement-weak owner))))
    (assert-history owner)))

(defun run-coordinator-retirement-tests ()
  (closed-history)
  (closed-history t)
  (dolist (qualifier '(:before :after :around))
    (dolist (mode '(:error :throw)) (qualified-history qualifier mode)))
  (normal-combination-history :reenter)
  (normal-combination-history :repeat)
  (protected-snapshot-history)
  (missing-manifest-history)
  (corrupted-prefix-history)
  (private-initialization-history)
  (foreign-token-and-root-service-history)
  (late-query-history)
  (format t "~&COORDINATOR-RETIREMENT 16 actual owner histories PASS~%")
  t)
