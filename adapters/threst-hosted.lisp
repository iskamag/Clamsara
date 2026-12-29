(defpackage #:clamsara.threst-hosted
  (:use #:cl #:clamsara)
  (:export #:hosted-domain #:make-hosted-domain #:hosted-scheduler #:hosted-host
           #:hosted-stop-handle #:hosted-state #:settle-hosted-stop #:collect-hosted
           #:mutator-allocator #:allocation-refill-actions))
(in-package #:clamsara.threst-hosted)

;;; Allocation routing is independent of any client object representation.
(defgeneric mutator-allocator (family)
  (:documentation "Pure query for the current ordinary allocation route."))
(defmethod mutator-allocator ((family cheney)) (cheney-source family))
(defmethod mutator-allocator ((family mark-sweep)) (sweep-allocator family))
(defmethod mutator-allocator ((family copying-generation)) (generation-eden family))
(defmethod mutator-allocator ((family genimmix)) (genimmix-nursery family))

(defgeneric allocation-refill-actions (family)
  (:documentation "Cold finite refill policy: (:NORMAL) or (:NORMAL :MAJOR)."))
(defmethod allocation-refill-actions ((family collector)) '(:normal))
(defmethod allocation-refill-actions ((family sticky-mark-sweep)) '(:normal :major))

;;; One exclusive event-driving owner, using Threst's explicit hosted model.
;;; This is not a native safepoint, stack-rootmap or atomic release binding.
;;; Exclusion covers the entire COLLECT-HOSTED call and all method qualifiers:
;;; no concurrent or reentrant raw scheduler dispatch/heap entry is admitted.
(defclass hosted-domain (protection-domain)
  ((scheduler :initarg :scheduler :reader hosted-scheduler)
   (host :initarg :host :reader hosted-host)
   (stop-handle :initform nil :reader hosted-stop-handle)
   (state :initform :idle :reader hosted-state)
   (coverage :initform nil)
   (family-returned :initform nil)
   (operation :initform :normal)))

(defun make-hosted-domain (&key (class 'hosted-domain))
  "Cold construction of an exclusively driven Threst model scheduler.
Only MAKE-HOSTED-DOMAIN establishes this profile; arbitrary schedulers are not
admitted. The hosted model rejects continuing-provider registration."
  (unless (subtypep class 'hosted-domain) (error "Not a hosted protection domain"))
  (multiple-value-bind (scheduler host) (threst:make-model-scheduler)
    (make-instance class :scheduler scheduler :host host)))

(defun quarantine (domain)
  ;; The canonical cell blocks both NIL mutators and escaped collector calls,
  ;; even if a visitor qualifier failed after COLLECT published :COMPLETE.
  (setf (domain-owner domain) domain
        (slot-value domain 'state) :failed
        (slot-value domain 'coverage) nil))

(defgeneric settle-hosted-stop (domain)
  (:documentation "One explicit hosted progress step after requesting a stop.
Return :COMPLETE only after the model's mounted contexts reached safepoints.
This is not a spin/wait implementation for asynchronous native execution."))
(defmethod settle-hosted-stop ((domain hosted-domain))
  (threst:model-reach-safepoints (hosted-scheduler domain) (hosted-host domain)))

(defmethod acquire-protection ((domain hosted-domain) (owner collector))
  (unless (and (eq domain (collector-domain owner))
               (eq (hosted-state domain) :idle) (null (domain-owner domain)))
    (error "Hosted protection is held or belongs to another collector"))
  (let ((complete nil))
    (setf (domain-owner domain) domain
          (slot-value domain 'state) :acquiring
          (slot-value domain 'stop-handle) nil)
    (unwind-protect
         (let ((handle (threst:request-stop (hosted-scheduler domain) '(:all)
                                           :reason :clamsara-collection)))
           (unless (and (typep handle 'fixnum) (plusp handle))
             (error "Threst stop request was refused: ~S" handle))
           (setf (slot-value domain 'stop-handle) handle)
           (unless (eq (settle-hosted-stop domain) :complete)
             (error "Hosted stop did not settle"))
           (multiple-value-bind (coverage reason) (threst:await-stop handle)
             (unless (and (eql coverage handle) (null reason))
               (error "Threst stop did not establish coverage: ~S ~S" coverage reason)))
           (setf (domain-owner domain) owner
                 (slot-value domain 'state) :held
                 complete t)
           owner)
      (unless complete (quarantine domain)))))

(defun borrowed-coverage (domain)
  (unless (and (eq (hosted-state domain) :collecting)
               (slot-value domain 'coverage))
    (error "Root access is outside the actual Threst borrow"))
  (slot-value domain 'coverage))

(defmethod threst:visit-stop-root-snapshot ((domain hosted-domain) coverage)
  (unless (and (eq (hosted-state domain) :collecting)
               (not (slot-value domain 'coverage))
               (not (slot-value domain 'family-returned))
               (threst:stop-root-snapshot-valid-p (hosted-stop-handle domain) coverage))
    (error "Unexpected, repeated or unauthenticated hosted root visitor"))
  ;; :ALL still permits registered continuing providers in Threst. This
  ;; serialized model profile admits none, and uses only the public coverage.
  (loop for provider across (threst:coverage-providers coverage)
        when provider do (error "Continuing providers are not admitted by this profile"))
  (setf (slot-value domain 'coverage) coverage)
  (unwind-protect
       (let ((owner (domain-owner domain)))
         (ecase (slot-value domain 'operation)
           (:normal (collect owner domain))
           (:major (collect-major owner domain)))
         (setf (slot-value domain 'family-returned) t)
         :ok)
    (setf (slot-value domain 'coverage) nil)))

(defmethod map-root-references ((domain hosted-domain) visitor)
  (let ((coverage (borrowed-coverage domain)))
    (unless (eq domain (visitor-domain visitor))
      (error "Root visitor belongs to another protection domain"))
    (dotimes (index (threst:coverage-count coverage))
      ;; The token denotes the actual model root cell. Do not copy its value
      ;; or allocate a descriptor around it. Major marking/transport reuse it.
      (visit-reference visitor domain (aref (threst:coverage-roots coverage) index)))))

(defmethod load-reference ((domain hosted-domain) location)
  (borrowed-coverage domain)
  (threst:model-root-value location))
(defmethod store-reference ((domain hosted-domain) location value)
  (borrowed-coverage domain)
  ;; Threst's explicit model context/codec admits unsigned 16-bit root values.
  (unless (typep value '(unsigned-byte 16))
    (error "Root value is outside the Threst hosted model"))
  (setf (threst:model-root-value location) value))

(defmethod release-protection ((domain hosted-domain) (owner collector))
  (require-protection domain owner)
  (unless (and (eq (hosted-state domain) :ready)
               (eq (collector-phase owner) :complete)
               (not (slot-value domain 'coverage)))
    (error "Hosted release requires a successful complete borrow"))
  (let ((complete nil))
    (unwind-protect
         (let ((status (threst:release-stop (hosted-stop-handle domain))))
           (unless (eq status :released)
             (error "Threst did not release the stop: ~S" status))
           ;; The exclusive model owner cannot dispatch an entity between
           ;; these publications. A native host needs its actual interval.
           (setf (domain-owner domain) nil
                 (slot-value domain 'state) :released
                 complete t)
           :released)
      (unless complete (quarantine domain)))))

(defmethod domain-idle-p ((domain hosted-domain))
  (and (eq (hosted-state domain) :idle)
       (null (domain-owner domain))))

(defmethod collector-refill ((collector collector) bytes (roots hosted-domain)
                             &key owner shared context-roots)
  (declare (ignore context-roots))
  (flet ((try-reserve ()
           (if shared
               (collector-reserve-shared collector bytes owner)
               (collector-reserve collector bytes owner))))
    (dolist (major '(nil t) (values nil nil))
      (when (or (not major) (major-collection-supported-p collector))
        (collect-hosted collector :major major)
        (multiple-value-bind (addr ok) (try-reserve)
          (when ok (return (values addr t))))))))

(defun collect-hosted (collector &key major)
  "Run one complete family operation beneath an actual Threst model stop.
The exclusive event-driving caller must not interleave scheduler/heap entries,
including reentrant callbacks across the complete release effective method.
Failure quarantines the domain and retains every actual returned stop handle;
an already released generation remains released. No rollback, raw scheduler
fence or administrative recovery is supplied by this profile."
  (let ((domain (collector-domain collector)) (complete nil))
    ;; A rejected reentrant call has no effects on its enclosing operation.
    (unless (and (typep domain 'hosted-domain)
                 (eq (hosted-state domain) :idle) (null (domain-owner domain)))
      (error "Hosted collection is reentrant, failed or belongs to another profile"))
    (unwind-protect
         (progn
           (acquire-protection domain collector)
           (require-protection domain collector)
           (setf (slot-value domain 'operation) (if major :major :normal)
                 (slot-value domain 'family-returned) nil
                 (slot-value domain 'state) :collecting)
           (let* ((handle (hosted-stop-handle domain))
                  (receipt (threst:with-root-snapshot handle domain)))
             (unless (and (eq receipt :ok) (slot-value domain 'family-returned)
                          (eq (collector-phase collector) :complete)
                          (not (slot-value domain 'coverage)))
               (error "Hosted collection lacks a complete borrow receipt: ~S" receipt))
             (setf (slot-value domain 'state) :ready)
             (unless (and (eq (release-protection domain collector) :released)
                          (eq (hosted-state domain) :released)
                          (null (domain-owner domain))
                          (eql handle (hosted-stop-handle domain))
                          (eq (threst:stop-status handle) :released)
                          (eq (collector-phase collector) :complete)
                          (not (slot-value domain 'coverage)))
               (error "Hosted release lacks established release postconditions")))
           ;; Keep this invocation fenced until the whole release CEM returns.
           (setf (slot-value domain 'state) :idle complete t)
           (values))
      ;; Includes outer acquisition, root-visitor and release qualifiers, not
      ;; merely the primary family invocation or a successful core phase.
      (unless complete (quarantine domain)))))
