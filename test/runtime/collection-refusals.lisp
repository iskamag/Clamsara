;;;; Actual raw reservations, protected root reads and consumed stop reserves.
(defpackage #:clamsara.runtime.collection-refusals.test
  (:use #:cl #:clamsara)
  (:local-nicknames (#:r #:clamsara.claimore.relations.test)
                    (#:p #:clamsara.claimore.publication-cycle.test)
                    (#:m #:clamsara.claimore.mgc.test))
  (:export #:run-collection-refusal-tests #:run-collection-refusal-allocation-rounds
           #:run-collection-refusal-baseline))
(in-package #:clamsara.runtime.collection-refusals.test)
(defun check (value text) (unless value (error "~A" text)) value)
(defvar *condition-allocations* 0)
#+sbcl
(defun observe-condition-allocation (original designator &rest initargs)
  (declare (dynamic-extent initargs))
  ;; This is SBCL's actual allocator, including calls reached through compiled
  ;; function constants which bypass an encapsulated CL:MAKE-CONDITION.
  (incf *condition-allocations*) (apply original designator initargs))
(defmacro with-condition-allocation-observer (&body body)
  #+sbcl
  `(progn
     (sb-int:encapsulate 'sb-kernel:allocate-condition 'clamsara-refusal-allocation
                        #'observe-condition-allocation)
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'sb-kernel:allocate-condition 'clamsara-refusal-allocation)))
  #-sbcl `(progn ,@body))

(defclass collection-root-location ()
  ((rig :initarg :rig :reader location-rig)
   (record :initarg :record :reader location-record)
   (value :initform :protected-root-value :accessor location-value)
   (condition :initform nil :accessor location-condition)))
(defclass collection-root-provider () ((location :initarg :location :reader provider-location)))
(defmethod map-provider-roots ((provider collection-root-provider) visitor)
  (funcall visitor (provider-location provider)))
(defmethod provider-root-kind ((location collection-root-location)) :exact)
(defmethod provider-root-store ((location collection-root-location) value)
  (setf (location-value location) value))
(defun refused-collection (rig record expected)
  (handler-case
      (progn (collect (r::rig-configuration rig) :all :explicit record :algorithm :mgc)
             (error "Actual collector did not refuse"))
    (runtime-rejection (condition)
      (check (eq expected (runtime-rejection-reason condition)) "Public refusal reason changed")
      condition)))
(defmethod provider-root-load ((location collection-root-location))
  ;; The real service has already borrowed this provider interpretation. The
  ;; configured coordinator must refuse a new stop, without fake busy flags.
  (let ((rig (location-rig location)))
    (check (clamsara::%simulator-root-entry-active-p (r::rig-roots rig)) "Root read lacks actual borrow")
    (setf (location-condition location)
          (refused-collection rig (location-record location) :collection-busy)))
  (location-value location))

(defun exhaust-stop-reserve (rig)
  (let ((coordinator (clamsara::%plan-coordinator (r::rig-plan rig))))
    (loop repeat (- (length (clamsara::simulator-coordinator-coverage coordinator))
                    (clamsara::simulator-stop-next coordinator)) do
      (multiple-value-bind (token rejection) (request-safepoint coordinator :all :collection)
        (check (and token (null rejection)) "Cannot consume actual cold stop reserve")
        (multiple-value-bind (same coverage failure) (await-safepoint coordinator token)
          (check (and (eql same token) coverage (null failure)) "Cold stop lacked actual coverage"))
        (check (eq :released (release-safepoint coordinator token)) "Cold stop could not release")))
  t))

(defun expected-reason (kind)
  (ecase kind (:raw :allocation-busy) (:busy :collection-busy) (:reserve :preflight-failed)))
(defun producer (kind rig record &optional location token)
  (if (eq kind :busy)
      (progn
        (check (eq :protected-root-value
                   (root-provider-load (r::rig-roots rig) token location)) "Real root value changed")
        (location-condition location))
      (refused-collection rig record (expected-reason kind))))

(defun setup-producer (abi starts kind)
  (let* ((rig (p::fixture abi starts)) (plan (r::rig-plan rig)) (record (make-cycle-result-record plan))
         (object (m::node rig)) (location nil) (token nil))
    (r::root rig 0 object)
    ;; Establish a nonempty prior successful report. No rejection may clear or
    ;; rewrite its status/reason/counters to manufacture the untouched property.
    (p::complete rig :mgc record)
    (ecase kind
      (:raw (check (nth-value 1 (allocate-raw (clamsara::%space-allocator (r::rig-outside rig))
                                           16 16 :small)) "Cannot hold real outside raw reservation"))
      (:busy (setf location (make-instance 'collection-root-location :rig rig :record record)
                   token (register-root-provider (r::rig-roots rig) :owned-refusal-reader 1
                           (make-instance 'collection-root-provider :location location))))
      (:reserve (exhaust-stop-reserve rig)))
    (values rig record object location token)))

(defun record-snapshot (record)
  (list (cycle-result-status record) (cycle-result-phase record) (cycle-result-scope record)
        (cycle-result-algorithm record) (cycle-result-cause record) (cycle-result-reason record)
        (copy-seq (clamsara::%result-counts record)) (copy-seq (clamsara::%result-known record))))
(defun unchanged-record-p (record snapshot)
  (and (eq (first snapshot) (cycle-result-status record)) (eq (second snapshot) (cycle-result-phase record))
       (eq (third snapshot) (cycle-result-scope record)) (eq (fourth snapshot) (cycle-result-algorithm record))
       (eq (fifth snapshot) (cycle-result-cause record)) (eq (sixth snapshot) (cycle-result-reason record))
       (equalp (seventh snapshot) (clamsara::%result-counts record))
       (equalp (eighth snapshot) (clamsara::%result-known record))))
(defun check-live-refusal (rig record object snapshot)
  (let* ((plan (r::rig-plan rig)) (owner (claimore-publication-owner plan))
         (cycle (clamsara::%plan-cycle plan)))
    (check (and (unchanged-record-p record snapshot) (m::live rig object)
                (eq :open (clamsara::%plan-state plan)) (not (clamsara::%po-fault-p owner))
                (eq :idle (clamsara::%cp-phase (clamsara::%plan-publication plan)))
                (null (clamsara::%cycle-stop-token cycle)) (null (clamsara::%cycle-coverage cycle)))
           "Known refusal lost actual heap/gate/stop/report ownership")))

(defun resource-history (rig)
  (let* ((plan (r::rig-plan rig)) (automatic (clamsara::%plan-automatic-result plan))
         (owner (clamsara::%result-refusals automatic)) (storage nil)
         (construction (clamsara::configuration-construction-context (r::rig-configuration rig)))
         (state (gethash (clamsara::%plan-object-resource-id plan) (clamsara::%context-resources construction)))
         (resource (clamsara::%resource-state-release-capability state)))
    (clamsara::map-construction-auxiliary-storage owner (lambda (object) (push object storage)))
    (check (and (= 4 (length storage)) (= 4 (length (remove-duplicates storage :test #'eq)))
                (every (lambda (object)
                         (find object (clamsara::%simulator-resource-manifest resource) :test #'eq))
                       storage))
           "Automatic report refusal data missing from actual physical resource inventory")))

(defun immutable-refusal-history (plan)
  ;; Ownership is per cold report, and reasons cannot be rewritten by a later
  ;; rejection. Undeclared reasons deliberately use the legacy signaling path.
  (let* ((first (make-cycle-result-record plan)) (second (make-cycle-result-record plan))
         (owner (clamsara::%result-refusals first)) (previous nil))
    (dolist (reason '(:allocation-busy :collection-busy :preflight-failed))
      (let ((condition (handler-case (reject-collection first reason)
                         (runtime-rejection (condition) condition))))
        (check (and (eq reason (runtime-rejection-reason condition))
                    (eq condition (collection-refusal-condition owner reason))
                    (not (member condition previous :test #'eq))
                    (not (eq condition (collection-refusal-condition (clamsara::%result-refusals second) reason))))
               "Cold reports shared or rewrote immutable refusal data")
        (push condition previous)))
    (check (equal (mapcar #'runtime-rejection-reason previous)
                  '(:preflight-failed :collection-busy :allocation-busy))
           "A later rejection changed an earlier condition")
    (let ((*condition-allocations* 0))
      (with-condition-allocation-observer
        (let ((condition (handler-case (reject-collection first :undeclared-client-reason)
                           (runtime-rejection (condition) condition))))
          (check (eq :undeclared-client-reason (runtime-rejection-reason condition))
                 "Undeclared owner reason changed legacy public behavior")))
      #+sbcl (check (= 1 *condition-allocations*) "Undeclared reason silently entered bounded profile"))))

(defun refusal-history (abi starts kind &optional allocation-profile-p baseline-p)
  (multiple-value-bind (rig record object location token) (setup-producer abi starts kind)
    (let ((snapshot (record-snapshot record)) (first nil))
      (resource-history rig)
      (immutable-refusal-history (r::rig-plan rig))
      (dotimes (i 8) (setf first (producer kind rig record location token)))
      (let ((*condition-allocations* 0))
        (with-condition-allocation-observer
          (flet ((refusal-round ()
                   (let ((condition (producer kind rig record location token)))
                     (unless baseline-p (check (eq first condition) "Known refusal made a new condition"))
                     (check (eq (expected-reason kind) (runtime-rejection-reason condition)) "Immutable reason changed")
                     (check-live-refusal rig record object snapshot))))
            (if allocation-profile-p
                (let ((bytes (sb-aprof:aprof-run (lambda () (dotimes (i 256) (refusal-round))) :stream nil)))
                  (format t "~&COLLECTION-REFUSAL-APROF ~S/~S/~S ~D B/256 constructors=~D~%"
                          abi starts kind bytes *condition-allocations*)
                  (check (zerop bytes) "Owned instrumented refusal path allocated"))
                (dotimes (i 4) (refusal-round)))))
        #+sbcl (check (if baseline-p (plusp *condition-allocations*) (zerop *condition-allocations*))
                      "Condition allocator observer missed baseline or fixed path still constructs")
        (when baseline-p
          (format t "~&COLLECTION-REFUSAL-BASELINE ~S constructors=~D/4~%" kind *condition-allocations*)))
      (when (eq kind :raw)
        (check (clamsara::%allocator-last-valid-p (clamsara::%space-allocator (r::rig-outside rig)))
               "Rejection canceled another real raw reservation")
        (clamsara::%cancel-raw-allocation (clamsara::%space-allocator (r::rig-outside rig))))
      (when token (unregister-root-provider (r::rig-roots rig) token))
      ;; An actually exhausted stop namespace cannot run another collection or
      ;; be reset for convenient cleanup. Preserve the real admitted fixture.
      (unless (eq kind :reserve) (p::complete rig :mgc)))))

(defun construction-positive-control ()
  (let ((*condition-allocations* 0))
    (with-condition-allocation-observer
      (handler-case (clamsara::%runtime-reject :collection-busy)
        (runtime-rejection (condition) (check (eq :collection-busy (runtime-rejection-reason condition)) "Control reason"))))
    #+sbcl (check (= 1 *condition-allocations*) "Actual condition-construction positive control did not fire")
    (format t "~&COLLECTION-REFUSAL condition-allocator-control=~D~%" *condition-allocations*)))

(defun run-collection-refusal-tests ()
  (construction-positive-control)
  (dolist (abi '(:host :word)) (dolist (starts '(:packed :scalar))
    (dolist (kind '(:raw :busy :reserve)) (refusal-history abi starts kind))))
  (format t "~&COLLECTION-REFUSAL 12 actual reservation/root-borrow/stop-exhaustion histories PASS~%") t)
(defun run-collection-refusal-allocation-rounds ()
  (construction-positive-control)
  (dolist (abi '(:host :word)) (dolist (starts '(:packed :scalar))
    (dolist (kind '(:raw :busy :reserve)) (refusal-history abi starts kind t)))) t)
(defun run-collection-refusal-baseline ()
  (construction-positive-control)
  (dolist (kind '(:raw :busy :reserve)) (refusal-history :word :scalar kind nil t)) t)
