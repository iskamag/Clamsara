;;;; src/construction/build.lisp -- transactional v14 construction.

(in-package #:clamsara)

(defun %call-client-selector (clients name function)
  (let ((value
          (handler-case (funcall function clients)
            (error (condition)
              (%reject :client-selector-signaled
                       (list (list :clients name)) condition)))))
    (unless value
      (%reject :missing-required-client (list (list :clients name))))
    value))

(defun %record-transaction (construction kind identity payload)
  ;; Both cells are allocated before calling the complete provider GF.
  (let ((entry (%make-transaction-entry
                :kind kind :identity identity :payload payload
                :phase :prepared :authority :none :released-p nil)))
    (push entry (%context-transaction-log construction))
    entry))

(defun %require-acquisition-entry (construction)
  (unless (and (eq :building (%context-state construction))
               (null (%context-current-acquisition construction)))
    (%reject :construction-acquisition-not-idle)))

(defmethod register-construction-acquisition-abort
    ((construction %construction-context) provider kind identity capability)
  (let ((entry (%context-current-acquisition construction)))
    (unless (and (eq :building (%context-state construction))
                 entry (eq :calling (%transaction-entry-phase entry))
                 (eq kind (%transaction-entry-kind entry))
                 (eql identity (%transaction-entry-identity entry))
                 (eq provider
                     (ecase kind
                       (:resource
                        (configuration-clients
                         (construction-configuration construction)))
                       ((:layout :object-model) (first (%transaction-entry-payload entry)))))
                 (eq :none (%transaction-entry-authority entry)))
      (%reject :invalid-construction-abort-handoff))
    ;; Presence, rather than CAPABILITY's truth value, records ownership.
    (setf (%transaction-entry-abort-capability entry) capability
          (%transaction-entry-authority entry) :abort)
    (values capability :recorded)))

(defun %begin-acquisition (construction entry)
  (%require-acquisition-entry construction)
  (setf (%context-current-acquisition construction) entry
        (%transaction-entry-phase entry) :calling))

(defun %end-acquisition (construction entry)
  ;; Legacy authority requires no externally retained state throughout the
  ;; whole handoff, including receiver entry/capture, on an unknown exit.
  ;; A failure-atomic body or exception class alone does not establish this.
  ;; Stateful providers' registered authority survives the complete GF,
  ;; including exits from :AROUND/:AFTER methods and malformed return values.
  ;; Binding's nested public constructor cannot provide absence evidence on a
  ;; never-returned call. No registered cap means unresolved, not abandoned.
  (when (and (eq :object-model (%transaction-entry-kind entry))
             (eq :calling (%transaction-entry-phase entry))
             (eq :none (%transaction-entry-authority entry)))
    (setf (%transaction-entry-authority entry) :unresolved))
  (when (eq :calling (%transaction-entry-phase entry))
    (setf (%transaction-entry-phase entry)
          (ecase (%transaction-entry-authority entry)
            (:none :abandoned) ((:abort :final) :owned) (:unresolved :unresolved))))
  (setf (%context-current-acquisition construction) nil))

(defun %check-acquisition-return (entry exact-p path reason)
  (unless exact-p
    (when (eq :none (%transaction-entry-authority entry))
      (setf (%transaction-entry-authority entry) :unresolved))
    (%reject reason (list path))))

(defun %resource-placement-pair (description construction)
  (let ((identity (%resource-description-placement-identity description)))
    (when identity
      (multiple-value-bind (base limit present-p)
          (construction-placement construction identity)
        (unless present-p
          (%reject :missing-solved-resource-placement
                   (list (%resource-description-path description))))
        (cons base limit)))))

(defun %acquire-resource (description clients construction target-maximum)
  (%require-acquisition-entry construction)
  (let* ((identity (%resource-description-identity description))
         (placement (%resource-placement-pair description construction))
         (provider-placement (and placement (cons (car placement) (cdr placement))))
         (path (%resource-description-path description))
         (state (%make-resource-state :description description :acquired-p nil))
         (entry nil)
         ;; The receiver and all retained bookkeeping precede provider effects.
         ;; A conforming five-value return creates no list or new receipt.
         (receiver
           (lambda (&optional (handle nil handle-p) (physical-bytes nil physical-p)
                              (entry-capacity nil entries-p) (auxiliary-bytes nil auxiliary-p)
                              (capability nil capability-p)
                              (extra nil extra-p) &rest overflow)
             (declare (ignore extra))
             ;; Retain the reported prefix even when shape is invalid. These
             ;; fields do not become acquired/release authority until exact
             ;; acknowledgement; pending abort authority remains independent.
             (setf (%resource-state-release-capability state) capability
                   (%resource-state-handle state) handle
                   (%resource-state-physical-bytes state) physical-bytes
                   (%resource-state-entry-capacity state) entry-capacity
                   (%resource-state-auxiliary-bytes state) auxiliary-bytes
                   (%transaction-entry-returned-count entry)
                   (cond (extra-p (+ 6 (length overflow))) (capability-p 5)
                         (auxiliary-p 4) (entries-p 3) (physical-p 2) (handle-p 1) (t 0)))
             (%check-acquisition-return
              entry (and capability-p (not extra-p)) path
              :wrong-resource-acquisition-values)
             ;; One authority store is the ownership commit. Until this store,
             ;; the original abort remains intact and usable at every boundary.
             (setf (%transaction-entry-authority entry) :final
                   (%resource-state-acquired-p state) t
                   (%transaction-entry-phase entry) :owned
                   (%transaction-entry-abort-capability entry) nil)
             ;; Returned capability ownership is stable before any validation.
             (%check-resource-capacity
              physical-bytes entry-capacity auxiliary-bytes description
              target-maximum path :insufficient-or-invalid-resource-capacity)
             (when (and placement
                        (> physical-bytes (- (cdr placement) (car placement))))
               (%reject :resource-does-not-fit-placement (list path)))
             state)))
    (when (nth-value 1 (gethash identity (%context-resources construction)))
      (%reject :duplicate-construction-acquisition (list path)))
    (setf (gethash identity (%context-resources construction)) state
          entry (%record-transaction construction :resource identity state))
    (%begin-acquisition construction entry)
    (unwind-protect
         (multiple-value-call receiver
           (handler-case
               (%acquire-construction-resource clients construction description provider-placement)
             (error (condition)
               (%reject :resource-acquisition-signaled (list path) condition))))
      (%end-acquisition construction entry))))

(defmethod release-construction-resource
    ((construction %construction-context) identity handle)
  (let ((state (gethash identity (%context-resources construction))))
    (unless (and state (%resource-state-acquired-p state))
      (return-from release-construction-resource (values)))
    (when (%resource-state-released-p state)
      (return-from release-construction-resource (values)))
    (unless (eq handle (%resource-state-handle state))
      (%reject :resource-release-handle-mismatch
               (list (%resource-description-path
                      (%resource-state-description state)))))
    (unless (member (%context-state construction)
                    '(:unwinding :closing :released) :test #'eql)
      (%reject :resource-release-outside-lifecycle
               (list (%resource-description-path
                      (%resource-state-description state)))))
    (when (eq identity :configuration-auxiliary)
      (let ((binding (find :object-model (%context-transaction-log construction)
                           :key #'%transaction-entry-kind :test #'eq)))
        ;; A physical primary may already have detached while its full binding
        ;; release is still executing or unacknowledged. The independent
        ;; manifest remains the actual owner across all such qualifiers/retries.
        ;; Earlier unwind with no binding entry still releases its own resource.
        (when (or (and binding (not (%transaction-entry-released-p binding)))
                  (and (eq (%context-state construction) :closing)
                       (not (member (%configuration-runtime-state
                                     (construction-configuration construction))
                                    '(:model-released :backing-retired) :test #'eq))))
          (%reject :object-model-backing-still-owned))))
    (%release-acquired-construction-resource
     (configuration-clients (construction-configuration construction))
     (%resource-state-release-capability state))
    (setf (%resource-state-released-p state) t)
    (values)))

(defun %release-transaction-entry (entry configuration)
  (when (%transaction-entry-released-p entry)
    (return-from %release-transaction-entry (values)))
  (case (%transaction-entry-phase entry)
    ((:prepared :abandoned)
     ;; No provider effect has acquired this reserved bookkeeping.
     (setf (%transaction-entry-released-p entry) t
           (%transaction-entry-phase entry) :released)
     (return-from %release-transaction-entry (values)))
    ((:owned :release-failed) nil)
    (otherwise (%reject :unresolved-construction-acquisition)))
  (setf (%transaction-entry-phase entry) :releasing)
  (unwind-protect
       (progn
         (ecase (%transaction-entry-kind entry)
           (:resource
            (let* ((state (%transaction-entry-payload entry))
                   (construction (%configuration-construction configuration)))
              (ecase (%transaction-entry-authority entry)
                (:final
                 (if (%resource-state-acquired-p state)
                     (release-construction-resource
                      construction (%transaction-entry-identity entry)
                      (%resource-state-handle state))
                     ;; The authority commit can precede public ready exposure.
                     (%release-acquired-construction-resource
                      (configuration-clients configuration)
                      (%resource-state-release-capability state))))
                (:abort
                 (%release-acquired-construction-resource
                  (configuration-clients configuration)
                  (%transaction-entry-abort-capability entry))))
              (setf (%resource-state-released-p state) t)))
           (:layout
            (let ((payload (%transaction-entry-payload entry)))
              (release-managed-layout
               (first payload)
               (ecase (%transaction-entry-authority entry)
                 (:abort (%transaction-entry-abort-capability entry))
                 (:final (second payload))))))
           (:object-model
            (let ((payload (%transaction-entry-payload entry)))
              (let ((result
                      (multiple-value-list
                       (release-object-model-binding
                        (first payload)
                        (ecase (%transaction-entry-authority entry)
                          (:abort (%transaction-entry-abort-capability entry))
                          (:final (second payload)))
                        configuration))))
                (when (eq :retained (first result))
                  (%reject :object-model-binding-release-retained)))
              ;; Only the normal complete owner operation ACKs release. Drop
              ;; builder-owned receipt/inventory aliases after that boundary.
              (setf (second payload) nil (third payload) nil
                    (%transaction-entry-abort-capability entry) nil))))
         (setf (%transaction-entry-released-p entry) t
               (%transaction-entry-phase entry) :released))
    (unless (%transaction-entry-released-p entry)
      (setf (%transaction-entry-phase entry) :release-failed)))
  (values))

(defun %install-reference-layout
    (reference-layout address-client configuration construction)
  (%require-acquisition-entry construction)
  (handler-case (validate-managed-layout address-client reference-layout)
    (error (condition)
      (%reject :managed-layout-validation-signaled
               (list '(:clients :address-space :validate-managed-layout)) condition)))
  (let* ((path '(:clients :address-space :install-managed-layout))
         (payload (list address-client nil nil))
         (entry nil)
         (receiver
           (lambda (&optional (installed-layout nil installed-p) (capability nil capability-p)
                              (extra nil extra-p) &rest overflow)
             (declare (ignore extra))
             (setf (second payload) capability (third payload) installed-layout
                   (%transaction-entry-returned-count entry)
                   (cond (extra-p (+ 3 (length overflow))) (capability-p 2) (installed-p 1) (t 0)))
             (%check-acquisition-return
              entry (and capability-p (not extra-p)) path
              :wrong-managed-layout-install-values)
             (setf (%transaction-entry-authority entry) :final
                   (%transaction-entry-phase entry) :owned
                   (%transaction-entry-abort-capability entry) nil)
             (unless installed-layout (%reject :nil-installed-layout (list path)))
             (setf (%configuration-layout configuration) installed-layout)
             installed-layout)))
    (setf entry (%record-transaction construction :layout :managed-layout payload))
    (%begin-acquisition construction entry)
    (unwind-protect
         (multiple-value-call receiver
           (handler-case
               (install-managed-layout-for-construction
                address-client reference-layout construction)
             (error (condition)
               (%reject :managed-layout-install-signaled (list path) condition))))
      (%end-acquisition construction entry))))

(defun %checked-claim-sums (barriers resource-table construction target-maximum)
  (let ((sums (make-hash-table :test #'eql)))
    (loop for barrier across barriers
          do (dolist (claim (%barrier-description-claims barrier))
               (let* ((key (second (%claim-description-resource-designator
                                    claim)))
                      (old (gethash key sums 0))
                      (new (%checked-target-add
                            old (%claim-description-maximum-live-entries claim)
                            target-maximum (%claim-description-path claim))))
                 (setf (gethash key sums) new))))
    (maphash
     (lambda (identity required)
       (multiple-value-bind (handle present-p physical capacity auxiliary)
           (construction-resource construction identity)
         (declare (ignore handle physical auxiliary))
         (unless present-p
           (%reject :barrier-claim-resource-not-acquired
                    (list (%resource-description-path
                           (gethash identity resource-table)))))
         (when (> required capacity)
           (%reject :barrier-claim-capacity-exhausted
                    (list (%resource-description-path
                           (gethash identity resource-table)))))))
     sums)
    sums))

(defun %validate-complete-constraints
    (constraints construction address-client resource-table placement-table
     target-maximum)
  (dolist (constraint constraints)
    (multiple-value-bind (satisfied-p ready-p)
        (%constraint-satisfied-p constraint construction address-client
                                 resource-table placement-table target-maximum)
      (unless ready-p
        (%reject :incomplete-constraint-values
                 (%constraint-paths constraint resource-table placement-table)))
      (unless satisfied-p
        (%reject :construction-constraint-false
                 (%constraint-paths constraint resource-table placement-table))))))

(defun %validate-space-map-declarations (nodes)
  (loop for node across nodes
        when (%component-node-space-p node)
          do (let ((map (%component-node-object-start-map node)))
               (unless (typep map 'component)
                 (%reject :object-start-map-is-not-component
                          (list (%component-node-path node))))
               (unless (member map (%component-node-dependencies node)
                               :test #'eq)
                 (%reject :object-start-map-is-not-direct-dependency
                          (list (%component-node-path node))))
               (unless (%find-node nodes map)
                 (%reject :object-start-map-outside-graph
                          (list (%component-node-path node)))))))

(defun %binding-phase-groups (groups nodes)
  "Return pre-binding and post-binding groups, rejecting a map held behind a
space/model-consuming group before any component initialization occurs."
  (let ((post-table (make-hash-table :test #'eq))
        (pre nil)
        (post nil))
    (dolist (group groups)
      (let ((post-p
              (or (some (lambda (node)
                          (or (%component-node-space-p node)
                              (handler-case
                                  (component-requires-bound-object-model-p
                                   (%component-node-component node))
                                (error (condition)
                                  (%reject :binding-marker-signaled
                                           (list (%component-node-path node))
                                           condition)))))
                        (%initialization-group-nodes group))
                  (some (lambda (dependency)
                          (gethash dependency post-table))
                        (%initialization-group-dependencies group)))))
        (setf (gethash group post-table) post-p)
        (if post-p (push group post) (push group pre))))
    (setf pre (nreverse pre)
          post (nreverse post))
    (loop for node across nodes
          when (%component-node-space-p node)
            do (let* ((map (%component-node-object-start-map node))
                      (map-node (%find-node nodes map))
                      (map-group
                        (find-if (lambda (group)
                                   (member map-node
                                           (%initialization-group-nodes group)
                                           :test #'eq))
                                 groups)))
                 (when (gethash map-group post-table)
                   (%reject :object-model-binding-order-impossible
                            (list (%component-node-path node)
                                  (%component-node-path map-node))))))
    (values pre post)))

(defun %initialize-group (group configuration construction)
  ;; Append one cell per component through the configuration's tail pointer
  ;; (O(1) each) instead of copying the whole list per component.  Each
  ;; component is still published before its INITIALIZE-COMPONENT call, so
  ;; partial initialization unwinds correctly.
  (dolist (node (%initialization-group-nodes group))
    (let ((component (%component-node-component node))
          (tail (%configuration-initialization-order-tail configuration)))
      (let ((cell (list component)))
        (if tail
            (setf (cdr tail) cell)
            (setf (%configuration-initialization-order configuration) cell))
        (setf (%configuration-initialization-order-tail configuration) cell))
      (initialize-component component construction)
      (setf (%component-node-initialized-p node) t))))

(defun %bind-configuration-object-model
    (nodes offered-model configuration construction)
  (%require-acquisition-entry construction)
  (let ((bindings
          (loop for node across nodes
                when (%component-node-space-p node)
                  collect
                  (let* ((space (%component-node-component node))
                         (map (%component-node-object-start-map node))
                         (path (append (%component-node-path node)
                                       (list :object-start-binding)))
                         (binding
                           (handler-case
                               (make-object-start-binding offered-model space map)
                             (error (condition)
                               (%reject :object-start-binding-signaled
                                        (list path) condition))))
                         (description
                           (%multiple-at-path
                            (append path (list :description))
                            #'describe-object-start-binding offered-model
                            binding)))
                    (unless (= (length description) 2)
                      (%reject :wrong-object-start-binding-values (list path)))
                    (unless (and (eq (first description) space)
                                 (eq (second description) map))
                      (%reject :object-start-binding-mismatch (list path)))
                    binding))))
    (let* ((path '(:clients :object-model :bind))
           (starts (coerce bindings 'simple-vector))
           (payload (list offered-model nil nil))
           (entry nil)
           (receiver
             (lambda (&optional (bound nil bound-p) (capability nil capability-p)
                                (extra nil extra-p) &rest overflow)
               (declare (ignore extra))
               (setf (second payload) capability (third payload) bound
                     (%transaction-entry-returned-count entry)
                     (cond (extra-p (+ 3 (length overflow)))
                           (capability-p 2) (bound-p 1) (t 0)))
               (%check-acquisition-return entry (and capability-p (not extra-p))
                                          path :wrong-object-model-binding-values)
               (setf (%transaction-entry-authority entry) :final
                     (%transaction-entry-phase entry) :owned
                     (%transaction-entry-abort-capability entry) nil)
               (unless bound (%reject :nil-bound-object-model (list path)))
               (unless (eq (%configuration-layout configuration)
                           (handler-case (bound-object-model-layout bound)
                             (error (condition)
                               (%reject :bound-object-model-layout-signaled (list path) condition))))
                 (%reject :bound-object-model-layout-mismatch (list path)))
               (setf (%configuration-object-model configuration) bound
                     (%configuration-object-model-bound-p configuration) t)
               bound)))
      (setf entry (%record-transaction construction :object-model :bound-object-model payload))
      (%begin-acquisition construction entry)
      (unwind-protect
           (multiple-value-call receiver
             (handler-case
                 (bind-object-model-for-construction
                  offered-model (%configuration-layout configuration) starts construction)
               (error (condition) (%reject :bind-object-model-signaled (list path) condition))))
        (%end-acquisition construction entry)))))

(defun %admit-continuing-cohorts (groups coordinator construction)
  (dolist (group groups)
    (when (and (%initialization-group-cyclic-p group)
               (%initialization-group-continuing-p group))
      (let ((values
              (handler-case
                  (multiple-value-list
                   (%admit-continuing-cohort-progress
                    coordinator
                    (coerce (mapcar #'%component-node-component
                                    (%initialization-group-nodes group))
                            'simple-vector)
                    construction))
                (error (condition)
                  (%reject :cohort-progress-admission-signaled
                           (mapcar #'%component-node-path
                                   (%initialization-group-nodes group))
                           condition)))))
        (unless (first values)
          (%reject (or (second values) :cohort-progress-not-admitted)
                   (mapcar #'%component-node-path
                           (%initialization-group-nodes group))))))))

(defun %runtime-entry-point (name reason)
  ;; CONSTRUCTION sits below HOST/RUNTIME in the ASDF graph, so these
  ;; integration points cannot be direct calls without a dependency cycle.
  ;; They resolve dynamically: a construction-only image loads without the
  ;; upper layers and rejects with a stable reason when it reaches one.  The
  ;; quoted symbol keeps the reference grep-visible and SYMBOL-FUNCTION keeps
  ;; the reference out of call position, so no undefined-function warning.
  (if (fboundp name) (symbol-function name) (%reject reason)))

(defun %check-resource-capacity (physical-bytes entry-capacity auxiliary-bytes
                                 description target-maximum path reason)
  ;; Each actual must be a nonnegative integer within the target address
  ;; space and at least its advertised minimum.  Callers keep distinct
  ;; rejection reasons because the lifecycle stage differs.
  (dolist (pair `((,physical-bytes
                   . ,(%resource-description-minimum-physical-bytes
                       description))
                  (,entry-capacity
                   . ,(%resource-description-logical-entry-bound
                       description))
                  (,auxiliary-bytes
                   . ,(%resource-description-auxiliary-bytes
                       description))))
    (unless (and (%nonnegative-integer-p (car pair))
                 (<= (car pair) target-maximum)
                 (>= (car pair) (cdr pair)))
      (%reject reason (list path))))
  (values))

(defun %register-configuration-auxiliary (construction object)
  (let ((register
          (%runtime-entry-point
           '%register-resource-auxiliary :resource-auxiliary-registrar-unavailable)))
    (handler-case
        (funcall register construction :configuration-auxiliary object)
      (error (condition)
        (%reject :configuration-auxiliary-registration-failed nil condition))))
  object)

(defun %register-owner-auxiliary-storage (construction clients nodes)
  "Charge each explicitly owned retained object once, without graph reflection."
  (let ((storage-seen (make-hash-table :test #'eq))
        (*construction-auxiliary-owner-seen* (make-hash-table :test #'eq)))
    (labels ((register (object)
               (when object
                 (let ((owner (%construction-storage-owner object)))
                   (unless (gethash owner storage-seen)
                     (setf (gethash owner storage-seen) t)
                     (%register-configuration-auxiliary construction owner)))))
             (map-owner (owner path)
               (handler-case
                   (%map-construction-auxiliary-once owner #'register)
                 (error (condition)
                   (%reject :auxiliary-storage-enumeration-failed
                            (list path) condition)))))
      (map-owner clients '(:clients))
      (dotimes (index (length nodes))
        (let ((node (aref nodes index)))
          (map-owner (%component-node-component node)
                     (%component-node-path node))))))
  (values))

(defun %register-builder-tree (construction root)
  "Register every builder-owned retained object and every cons/vector/hash
backing it.  Component/client/host objects are registered by their owners."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((walk (object)
               (when (and object
                          (or (consp object)
                              (vectorp object)
                              (hash-table-p object)
                              (typep object 'structure-object)
                              (typep object '%configuration)
                              (typep object '%construction-context)
                              (typep object '%reference-layout)))
                 (unless (gethash object seen)
                   (setf (gethash object seen) t)
                   (%register-configuration-auxiliary construction object)
                   (typecase object
                     (cons
                      (walk (car object))
                      (walk (cdr object)))
                     (string nil)
                     (vector (map nil #'walk object))
                     (hash-table
                      (maphash (lambda (key value)
                                 (declare (ignore key))
                                 (walk value))
                               object))
                     (%configuration
                      (walk (%configuration-graph object))
                      (walk (%configuration-component-order object))
                      (walk (%configuration-owner-order object))
                      (walk (%configuration-barrier-owner-indices object))
                      (walk (%configuration-construction object))
                      (walk (%configuration-barrier object))
                      (walk (%configuration-capacity-account object))
                      (walk (%configuration-result-schema object))
                      (walk (%configuration-initialization-order object)))
                     (%construction-context
                      (walk (%context-resources object))
                      (walk (%context-placements object))
                      (walk (%context-transaction-log object)))
                     (%reference-layout
                      (walk (%layout-arena object))
                      (walk (%layout-assignments object))
                      (walk (%layout-ordered-solutions object))
                      (walk (%layout-free-intervals object)))
                     (%arena-description
                      (walk (%arena-description-path object))
                      (walk (%arena-description-permitted-accesses object))
                      (walk (%arena-description-exclusions object)))
                     (%component-node
                      (walk (%component-node-path object))
                      (walk (%component-node-dependencies object))
                      (walk (%component-node-resources object))
                      (walk (%component-node-placements object))
                      (walk (%component-node-constraints object))
                      (walk (%component-node-barriers object))
                      (walk (%component-node-results object)))
                     (%resource-description
                      (walk (%resource-description-path object))
                      (walk (%resource-description-representation object)))
                     (%placement-description
                      (walk (%placement-description-path object))
                      (walk (%placement-description-access object))
                      (walk (%placement-description-inputs object)))
                     (%constraint-description
                      (walk (%constraint-description-path object))
                      (walk (%constraint-description-identities object))
                      (walk (%constraint-description-parameters object))
                      (walk (%constraint-description-description object)))
                     (%claim-description
                      (walk (%claim-description-path object))
                      (walk (%claim-description-resource-designator object))
                      (walk (%claim-description-entry-representation object)))
                     (%barrier-description
                      (walk (%barrier-description-actual object))
                      (walk (%barrier-description-path object))
                      (walk (%barrier-description-events object))
                      (walk (%barrier-description-claims object))
                      (walk (%barrier-description-before object))
                      (walk (%barrier-description-after object)))
                     (%result-description
                      (walk (%result-description-path object))
                      (walk (%result-description-stable-description object)))
                     (%placement-solution
                      (walk (%placement-solution-description object))
                      (walk (%placement-solution-alias-of object)))
                     (%resource-state
                      (walk (%resource-state-description object)))
                     (%transaction-entry
                      (walk (%transaction-entry-payload object))
                      (walk (%transaction-entry-abort-capability object)))
                     (%capacity-account-entry nil)
                     (t nil))))))
      (walk root)))
  root)

(defun %call-runtime-barrier-composer (barriers bound-model construction)
  (let ((composer
          (%runtime-entry-point
           'make-composed-barrier :barrier-composer-unavailable))
        (actuals
          (map 'simple-vector #'%barrier-description-actual barriers))
        (facts
          (map 'simple-vector
               (lambda (description)
                 (list :events
                       (copy-list (%barrier-description-events description))
                       :needs-old-p
                       (%barrier-description-needs-old-p description)
                       :needs-new-p
                       (%barrier-description-needs-new-p description)
                       :replacement-policy
                       (%barrier-description-replacement-policy description)))
               barriers)))
    ;; Runtime retains these exact objects.  Register all vector/list/actual
    ;; roots before the manifest closes.
    (%register-builder-tree construction actuals)
    (%register-builder-tree construction facts)
    (let ((barrier
            (handler-case
                (funcall composer actuals facts bound-model)
              (error (condition)
                (%reject :barrier-composition-signaled
                         (loop for description across barriers
                               collect (%barrier-description-path description))
                         condition)))))
      (unless barrier
        (%reject :barrier-composer-returned-no-route
                 (loop for description across barriers
                       collect (%barrier-description-path description))))
      (%register-configuration-auxiliary construction barrier)
      barrier)))

(defun %freeze-configuration-owners (configuration barriers)
  ;; Cold EQ indexing derives one bounded traversal from the already frozen
  ;; graph. No hot hash table or per-checkpoint deduplication is retained.
  (let* ((components (%configuration-component-order configuration))
         (seen (make-hash-table :test #'eq))
         (owners nil) (count 0)
         (indices (make-array (1+ (length barriers)) :initial-element 0)))
    (labels ((include-owner (owner)
               (multiple-value-bind (index present) (gethash owner seen)
                 (if present index
                     (progn (setf (gethash owner seen) count)
                            (push owner owners) (prog1 count (incf count)))))))
      (map nil #'include-owner components)
      (setf (aref indices 0) (include-owner (%configuration-barrier configuration)))
      (loop for description across barriers for i from 1 do
        (setf (aref indices i) (include-owner (%barrier-description-actual description)))))
    (setf (%configuration-owner-order configuration) (coerce (nreverse owners) 'simple-vector)
          (%configuration-barrier-owner-indices configuration) indices))
  (values))

(defun %register-installed-layout-storage (construction configuration)
  (let ((register
          (%runtime-entry-point
           '%register-installed-layout-auxiliary
           :installed-layout-auxiliary-registrar-unavailable)))
    (handler-case
        (funcall register
                 construction (%configuration-layout configuration)
                 :configuration-auxiliary)
      (error (condition)
        (%reject :installed-layout-auxiliary-registration-failed nil condition))))
  ;; The installed layout does not retain its opaque release capability, but
  ;; the exact transaction log does.  Charge that record explicitly.
  (let ((entry (find :layout (%context-transaction-log construction)
                     :key #'%transaction-entry-kind :test #'eql)))
    (unless entry (%reject :layout-transaction-missing))
    (%register-builder-tree construction (%transaction-entry-payload entry)))
  (values))

(defun %register-bound-owner-storage (construction owner)
  (handler-case
      (map-construction-auxiliary-storage
       owner
       (lambda (object)
         (%register-configuration-auxiliary construction object)))
    (error (condition)
      (%reject :bound-model-auxiliary-registration-failed nil condition)))
  (values))

(defun %register-bound-model-storage (construction bound-model)
  (%register-bound-owner-storage construction bound-model)
  ;; Opaque capabilities name their own retained storage through the same
  ;; ownership mapper. The builder never decodes a model receipt.
  (let* ((entry (find :object-model (%context-transaction-log construction)
                      :key #'%transaction-entry-kind :test #'eq))
         (payload (and entry (%transaction-entry-payload entry))))
    (when payload
      (%register-bound-owner-storage
       construction
       (ecase (%transaction-entry-authority entry)
         (:abort (%transaction-entry-abort-capability entry))
         (:final (second payload))))))
  (values))

(defmethod release-object-model-binding :around
    (offer capability (configuration %configuration))
  (let* ((construction (%configuration-construction configuration))
         (entry (find :object-model (%context-transaction-log construction)
                      :key #'%transaction-entry-kind :test #'eq))
         (payload (and entry (%transaction-entry-payload entry))))
    (unless (and entry (eq :releasing (%transaction-entry-phase entry))
                 (eq offer (first payload))
                 (eq capability
                     (ecase (%transaction-entry-authority entry)
                       (:abort (%transaction-entry-abort-capability entry))
                       (:final (second payload))))
                 (member (%context-state construction) '(:unwinding :closing) :test #'eq))
      (%reject :object-model-binding-release-outside-lifecycle))
    (call-next-method)))

(defun %validate-final-resource-state (state target-maximum)
  (let ((description (%resource-state-description state)))
    (%check-resource-capacity
     (%resource-state-physical-bytes state)
     (%resource-state-entry-capacity state)
     (%resource-state-auxiliary-bytes state)
     description target-maximum
     (%resource-description-path description)
     :invalid-final-resource-capacity)))

(defun %make-capacity-account (resources construction)
  (map 'simple-vector
       (lambda (description)
         (let* ((identity (%resource-description-identity description))
                (state (gethash identity (%context-resources construction))))
           (%make-capacity-account-entry
            :identity identity
            :representation (%resource-description-representation description)
            :placement-identity
            (%resource-description-placement-identity description)
            :allocation-context
            (%resource-description-allocation-context description)
            :exhaustion-action
            (%resource-description-exhaustion-action description)
            :handle (%resource-state-handle state)
            :physical-bytes (%resource-state-physical-bytes state)
            :entry-capacity (%resource-state-entry-capacity state)
            :auxiliary-bytes (%resource-state-auxiliary-bytes state))))
       (coerce resources 'vector)))

(defun %close-resource-capacity-account
    (resources construction account target-maximum)
  ;; ACCOUNT and all retained graph objects already exist and are registered.
  (let ((close-manifests
          (%runtime-entry-point
           '%close-resource-manifests :resource-manifest-closer-unavailable)))
    (handler-case (funcall close-manifests construction)
      (error (condition)
        (%reject :resource-manifest-closure-signaled nil condition))))
  (loop for description in resources
        for entry across account
        do (let* ((identity (%resource-description-identity description))
                  (state (gethash identity (%context-resources construction))))
             (%validate-final-resource-state state target-maximum)
             (let ((placement
                     (%resource-placement-pair description construction)))
               (when (and placement
                          (> (%resource-state-physical-bytes state)
                             (- (cdr placement) (car placement))))
                 (%reject :final-resource-does-not-fit-placement
                          (list (%resource-description-path description)))))
             ;; Finalize the already registered snapshot; no persistent object
             ;; is allocated after manifest closure.
             (setf (%capacity-account-entry-physical-bytes entry)
                   (%resource-state-physical-bytes state)
                   (%capacity-account-entry-entry-capacity entry)
                   (%resource-state-entry-capacity state)
                   (%capacity-account-entry-auxiliary-bytes entry)
                   (%resource-state-auxiliary-bytes state))))
  account)

(defun %prepublication-unwind (configuration original-failure)
  "Release abandoned construction without replacing its original exit.
A failed cleanup retains its exact entry and all older owners."
  (declare (ignore original-failure))
  (let ((construction (%configuration-construction configuration))
        (returned-p nil))
    (setf (%context-state construction) :unwinding
          (%configuration-state configuration) :failed)
    (unwind-protect
         (progn
           (handler-case
               (progn
                 (dolist (component
                          (reverse (%configuration-initialization-order configuration)))
                   (deactivate-component component construction))
                 (dolist (entry (%context-transaction-log construction))
                   (%release-transaction-entry entry configuration))
                 ;; Failed configurations retain diagnostics too. Sever their
                 ;; builder aliases only after every whole release ACK, using
                 ;; the same owner operation as completed shutdown.
                 (%retire-construction-resource-aliases configuration)
                 (setf (%context-state construction) :released))
             (error (condition)
               ;; Stop here: no older dependency is released under this owner.
               ;; Preserve the original exit and expose this retained fault.
               (setf (%context-cleanup-failure construction) condition)))
           (setf returned-p t))
      (unless returned-p
        ;; A cleanup THROW violates the nonfailing contract. CL's nonlocal
        ;; cleanup exit supersedes the original transfer, but never certifies
        ;; release or permits tearing down earlier dependencies.
        (setf (%context-cleanup-failure construction) :non-local-exit)))
    (values)))

(defmethod construct-plan ((plan component) clients)
  ;; All mandatory selectors and declarations run before the first host effect.
  (let* ((profile (%call-client-selector clients :profile
                                         #'construction-client-profile))
         (offered-model (%call-client-selector clients :object-model
                                               #'construction-object-model))
         (coordinator (%call-client-selector clients :stop-coordinator
                                             #'construction-stop-coordinator))
         (address-client (%call-client-selector clients :address-space
                                                #'construction-address-space-client)))
    (unless (eql profile :sequential-host)
      (%reject :unsupported-construction-profile
               (list '(:clients :profile))))
    (unless (typep coordinator 'component)
      (%reject :stop-coordinator-is-not-component
               (list '(:clients :stop-coordinator))))
    (let* ((nodes (%discover-component-graph plan coordinator))
           (groups (%build-initialization-groups nodes))
           (arena (%snapshot-arena address-client)))
      (%validate-space-map-declarations nodes)
      (multiple-value-bind
          (resources placements constraints barriers ordered-barriers schema
           resource-table placement-table barrier-table)
          (%validate-declarations nodes address-client)
        (declare (ignore barriers barrier-table))
        (let* ((binding-groups
                 (multiple-value-list (%binding-phase-groups groups nodes)))
               (pre-binding (first binding-groups))
               (post-binding (second binding-groups))
               (component-order
                 (coerce (loop for group in groups
                               append (mapcar #'%component-node-component
                                              (%initialization-group-nodes group)))
                         'simple-vector))
               (configuration
                 (make-instance '%configuration :plan plan :clients clients
                                :graph nodes :component-order component-order))
               (construction
                 (make-instance '%construction-context
                                :configuration configuration
                                :target-maximum
                                (%target-maximum
                                 (%arena-description-address-width arena)))))
          (setf (%configuration-construction configuration) construction
                (%configuration-result-schema configuration) schema)
          (let ((result nil) (failure nil))
            ;; ERROR is not the only way a client can abandon construction.
            ;; Defer resignal until cleanup has completed, and let UNWIND-PROTECT
            ;; preserve other nonlocal exits and all their values unchanged.
            (unwind-protect
                 (handler-case
                     (setf result
                           (progn
                              (%admit-continuing-cohorts groups coordinator construction)
                              (multiple-value-bind (reference-layout target-maximum)
                                  (%solve-placements placements constraints arena construction
                                                     address-client resource-table
                                                     placement-table)
                                (setf (%context-target-maximum construction) target-maximum)
                                (%install-reference-layout reference-layout address-client
                                                           configuration construction)
                                ;; Stable graph/list order is the acquisition order.
                                (dolist (resource resources)
                                  (%acquire-resource resource clients construction
                                                     target-maximum))
                                ;; The installed host layout retains this exact solved object.
                                (%register-builder-tree construction reference-layout)
                                (%register-installed-layout-storage construction configuration)
                                (%checked-claim-sums ordered-barriers resource-table
                                                     construction target-maximum)
                                (%validate-complete-constraints
                                 constraints construction address-client resource-table
                                 placement-table target-maximum)
                                (dolist (group pre-binding)
                                  (%initialize-group group configuration construction))
                                (%bind-configuration-object-model
                                 nodes offered-model configuration construction)
                                (%register-bound-model-storage
                                 construction (%configuration-object-model configuration))
                                (setf (%configuration-barrier configuration)
                                      (%call-runtime-barrier-composer
                                       ordered-barriers
                                       (%configuration-object-model configuration)
                                       construction)
                                      (%configuration-barrier-bound-p configuration) t)
                                (%freeze-configuration-owners configuration ordered-barriers)
                                (dolist (group post-binding)
                                  (%initialize-group group configuration construction))
                                ;; Owners enumerate preexisting retained headers/backing
                                ;; which no acquired component resource already owns.  The
                                ;; builder registers their exact EQ identities once; it does
                                ;; not reflect over arbitrary host graphs.
                                (%register-owner-auxiliary-storage
                                 construction clients nodes)
                                ;; Host manifests include every persistent fixed record/view
                                ;; created during initialization.  Closure may raise the
                                ;; actual capacities; requested auxiliary bytes are minima.
                                (setf (%configuration-capacity-account configuration)
                                      (%make-capacity-account resources construction))
                                ;; Register the complete persistent builder graph, including
                                ;; the capacity vector itself, before closure.
                                (%register-builder-tree construction configuration)
                                (%close-resource-capacity-account
                                 resources construction
                                 (%configuration-capacity-account configuration)
                                 target-maximum)
                                ;; Initialization and manifest closure can raise
                                ;; actual auxiliary capacity. The earlier acquired
                                ;; receipts cannot certify these final values.
                                (%validate-complete-constraints
                                 constraints construction address-client resource-table
                                 placement-table target-maximum)
                                ;; Validation cannot repair; activation remains private.
                                (dolist (group groups)
                                  (dolist (node (%initialization-group-nodes group))
                                    (validate-component (%component-node-component node)
                                                        configuration)))
                                (dolist (group groups)
                                  (dolist (node (%initialization-group-nodes group))
                                    (let ((component (%component-node-component node)))
                                      (activate-component component construction)
                                      (setf (%component-node-activated-p node) t))))
                                ;; The one core publication point.
                                (setf (%context-state construction) :published
                                      (%configuration-state configuration) :published)
                                configuration)))
                   (error (condition) (setf failure condition)))
              (unless (eq (%configuration-state configuration) :published)
                (%prepublication-unwind configuration
                                        (or failure :non-local-exit))))
            (when failure (error failure))
            result))))))

(defun %close-runtime-for-shutdown (configuration)
  (funcall (%runtime-entry-point
            '%close-configuration-runtime :runtime-close-unavailable)
           configuration))

(defun %shutdown-drain-receipt
    (rejection &optional (status nil status-p) (reason nil reason-p) &rest extra)
  ;; Valid two-value owner results need no list/receiver allocation. Malformed
  ;; extras belong only to the cold diagnostic path, not an inferred receipt.
  (declare (dynamic-extent extra))
  (unless (and status-p reason-p (null extra)
               (member status '(:complete :retained) :test #'eq)
               (if (eq status :complete) (null reason) reason))
    (%reject rejection))
  (values status reason))

(defun %drain-runtime-for-shutdown (configuration deactivation-order)
  (multiple-value-bind (status reason)
      (multiple-value-call #'%shutdown-drain-receipt
        (values :invalid-runtime-drain-result)
        (funcall (%runtime-entry-point
                  '%drain-configuration-runtime :runtime-drain-unavailable)
                 configuration))
    (when (eq status :retained)
      (return-from %drain-runtime-for-shutdown (values status reason))))
  ;; This is the frozen graph's actual teardown order. Readiness can seal new
  ;; owner admission, but cannot detach backing before every owner acknowledges.
  ;; In particular the publication plan fences its companion before that
  ;; companion is visited; no concrete owner interpretation is in the builder.
  (dolist (component deactivation-order)
    (multiple-value-bind (status reason)
        (multiple-value-call #'%shutdown-drain-receipt
          (values :invalid-component-drain-result)
          (drain-component component configuration))
      (when (eq status :retained)
        (return-from %drain-runtime-for-shutdown (values status reason)))))
  ;; Retained cuts explain their own obligations before the model's underlying
  ;; stage pools report busy. Both checks precede all component detachment.
  (multiple-value-call #'%shutdown-drain-receipt
    (values :invalid-object-model-readiness-result)
    (bound-object-model-retirement-readiness
     (%configuration-object-model configuration) configuration)))

(defmethod bound-object-model-retirement-readiness :around
    (model (configuration %configuration))
  (unless (and (eq model (%configuration-object-model configuration))
               (%configuration-object-model-bound-p configuration)
               (eq :closing (%configuration-state configuration))
               (null (%configuration-runtime-state configuration))
               (zerop (%configuration-shutdown-deactivation-index configuration))
               (zerop (%configuration-shutdown-release-index configuration)))
    (%reject :object-model-readiness-outside-lifecycle))
  (call-next-method))

(defmethod release-bound-object-model :around
    (model (configuration %configuration))
  ;; The framework owns lifecycle admission; the ordinary model method owns
  ;; its representation and actual leases. Neither inspects the other's slots.
  (unless (and (eq model (%configuration-object-model configuration))
               (%configuration-object-model-bound-p configuration)
               (eq :closing (%configuration-state configuration))
               (eq :drained (%configuration-runtime-state configuration))
               (= (%configuration-shutdown-deactivation-index configuration)
                  (length (%configuration-initialization-order configuration))))
    (%reject :object-model-retirement-outside-lifecycle))
  (call-next-method))

(defun %retire-construction-resource-aliases (configuration)
  ;; All whole release calls have acknowledged. Keep numeric accounts and IDs,
  ;; but remove the builder's strong aliases in two linear passes (no per-entry
  ;; account search). Retrying an interrupted pass is idempotent.
  (maphash (lambda (identity state)
             (declare (ignore identity))
             (setf (%resource-state-handle state) nil
                   (%resource-state-acquired-p state) nil))
           (%context-resources (%configuration-construction configuration)))
  (loop for account across (%configuration-capacity-account configuration)
        do (setf (%capacity-account-entry-handle account) nil))
  (values))

(defmethod shutdown-configuration :around ((configuration %configuration))
  ;; Full owner methods may invoke public lifecycle operations themselves.
  ;; Keep one invocation's authority through every qualifier and unknown exit,
  ;; so an inner call cannot acknowledge backing before an outer call does.
  (let ((construction (%configuration-construction configuration)))
    (when (%context-current-acquisition construction)
      (%reject :shutdown-busy))
    (setf (%context-current-acquisition construction) configuration)
    (unwind-protect
         (call-next-method)
      (when (eq configuration (%context-current-acquisition construction))
        (setf (%context-current-acquisition construction) nil)))))

(defmethod shutdown-configuration ((configuration %configuration))
  (case (%configuration-state configuration)
    (:complete (return-from shutdown-configuration (values :complete nil)))
    (:published
     ;; Runtime first proves that closing cannot strand reachable objects, then
     ;; atomically closes its fixed routes.  A signal therefore leaves the
     ;; configuration published and usable.  The admitted sequential profile
     ;; has no concurrent construction-state writer in this handoff.
     (%close-runtime-for-shutdown configuration)
     (setf (%configuration-state configuration) :closing
           (%context-state (%configuration-construction configuration))
           :closing))
    (:closing nil)
    (otherwise
     (%reject :configuration-not-published)))
  (let ((deactivation-order
          (reverse (%configuration-initialization-order configuration))))
    (unless (%configuration-runtime-state configuration)
      (multiple-value-bind (status reason)
          (%drain-runtime-for-shutdown configuration deactivation-order)
        (case status
          (:retained
           (return-from shutdown-configuration (values :retained reason)))
          (:complete
           (unless (null reason) (%reject :invalid-runtime-drain-result))
           (setf (%configuration-runtime-state configuration) :drained))
          (otherwise (%reject :invalid-runtime-drain-result)))))
    ;; Drained: consumers before dependencies, then exact transaction reverse.
    (let ((construction (%configuration-construction configuration)))
      (when (eq :drained (%configuration-runtime-state configuration))
        (loop for component in
                (nthcdr (%configuration-shutdown-deactivation-index configuration)
                        deactivation-order)
              for index from (%configuration-shutdown-deactivation-index configuration)
              do (deactivate-component component construction)
                 (setf (%configuration-shutdown-deactivation-index configuration)
                       (1+ index)))
        (let ((receipt (multiple-value-list
                        (release-bound-object-model
                         (%configuration-object-model configuration) configuration))))
          (unless (and (= 2 (length receipt))
                       (member (first receipt) '(:complete :retained) :test #'eq)
                       (if (eq :complete (first receipt)) (null (second receipt))
                           (second receipt)))
            (%reject :invalid-object-model-retirement-result))
          (when (eq :retained (first receipt))
            (return-from shutdown-configuration (values :retained (second receipt))))
          (setf (%configuration-runtime-state configuration) :model-released)))
      (when (eq :model-released (%configuration-runtime-state configuration))
        (loop for entry in (%context-transaction-log construction)
              for index from 0
              when (>= index (%configuration-shutdown-release-index configuration))
                do (%release-transaction-entry entry configuration)
                   (setf (%configuration-shutdown-release-index configuration)
                         (1+ index)))
        (%retire-construction-resource-aliases configuration)
        (setf (%configuration-runtime-state configuration) :backing-retired))
      (unless (eq :backing-retired (%configuration-runtime-state configuration))
        (%reject :invalid-runtime-retirement-state))
      (setf (%context-state construction) :released
            (%configuration-state configuration) :complete)
      (values :complete nil))))
