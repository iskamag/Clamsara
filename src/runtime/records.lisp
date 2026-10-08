;;;; Fixed sequential runtime state and opaque report records.
(in-package #:clamsara)

(define-condition runtime-rejection (error)
  ((reason :initarg :reason :reader runtime-rejection-reason))
  (:report (lambda (condition stream)
             (format stream "v14 runtime rejected entry: ~S"
                     (runtime-rejection-reason condition)))))

(defun %runtime-reject (reason)
  (error 'runtime-rejection :reason reason))

(defun %checked-nonnegative-integer (value reason)
  (unless (typep value '(integer 0 *)) (%runtime-reject reason))
  value)

(defun %positive-power-of-two-p (value)
  (and (typep value '(integer 1 *)) (zerop (logand value (1- value)))))

(defun %align-up (value alignment)
  (unless (and (typep value '(integer 0 *))
               (%positive-power-of-two-p alignment))
    (%runtime-reject :arithmetic-overflow))
  (let ((sum (+ value (1- alignment))))
    (when (< sum value) (%runtime-reject :arithmetic-overflow))
    (logand sum (- alignment))))

(defparameter +sequential-core-counters+
  '((:objects-discovered . "Committed first object discoveries")
    (:objects-moved . "Objects copied or promoted")
    (:bytes-moved . "Representation bytes copied or promoted")
    (:objects-dead . "Objects proved dead at reclaim preflight")
    (:weak-corrections . "Weak or ephemeron descriptors committed")
    (:finalizers-enqueued . "Finalizer registrations published pending")))

(defparameter +sequential-core-causes+
  '((:explicit . "Caller requested collection")
    (:allocation-route . "Configured allocation route exhausted")
    (:allocation-full . "Full-heap escalation from allocation")))

(defparameter +sequential-core-reasons+
  '((:complete . "Collection completed and published")
    (:preflight-failed . "A fallible preflight did not become ready")
    (:unsupported-scope . "The requested collection scope is not admitted")
    (:invalid-collection-space-selection . "The admitted scope selected no spaces or returned a non-boolean")
    (:generation-exhausted . "A nonwrapping runtime generation has no successor")
    (:capacity-exhausted . "A construction-bounded runtime capacity was exhausted")
    (:cancelled . "Collection was cancelled before publication")
    (:weak-storage-exhausted . "Conditional or finalizer staging capacity was exhausted")
    (:post-publication-failure . "Failure followed forwarding or commit publication")
    (:heap-exhausted . "No admitted allocation destination has capacity")
    (:collection-busy . "Another owner or retained cycle owns collection")
    (:allocation-busy . "An unresolved raw reservation owns an affected allocator")
    (:unsupported-algorithm . "The requested algorithm is not bound")
    (:unsupported-cause . "The requested cause is not registered")
    (:foreign-result-record . "The result record belongs to another entry owner")
    (:fatal-invariant . "A closed runtime invariant was violated")
    (:coverage-failed . "The coordinator could not establish declared coverage")))

(defclass sequential-collection-refusals ()
  ;; Each condition has a permanent reason. A saved earlier rejection is never
  ;; rewritten by a later collection. Records own these data, not shared code.
  ((allocation-busy :initform (make-condition 'runtime-rejection :reason :allocation-busy)
                    :reader %refusal-allocation-busy)
   (collection-busy :initform (make-condition 'runtime-rejection :reason :collection-busy)
                    :reader %refusal-collection-busy)
   (preflight-failed :initform (make-condition 'runtime-rejection :reason :preflight-failed)
                     :reader %refusal-preflight-failed)))
(defmethod collection-refusal-condition ((owner sequential-collection-refusals) reason)
  (case reason
    (:allocation-busy (%refusal-allocation-busy owner))
    (:collection-busy (%refusal-collection-busy owner))
    (:preflight-failed (%refusal-preflight-failed owner))))
(defmethod collection-refusal-condition ((owner t) reason)
  (declare (ignore owner reason)) nil)
(defmethod map-construction-auxiliary-storage ((owner sequential-collection-refusals) function)
  (call-next-method)
  (funcall function (%refusal-allocation-busy owner))
  (funcall function (%refusal-collection-busy owner))
  (funcall function (%refusal-preflight-failed owner))
  (values))

(defclass sequential-cycle-result ()
  ((owner :initarg :owner :reader cycle-result-owner)
   (refusals :initform (make-instance 'sequential-collection-refusals) :reader %result-refusals)
   (status :initform :uninitialized :accessor %result-status)
   (phase :initform nil :accessor %result-phase)
   (scope :initform nil :accessor %result-scope)
   (algorithm :initform nil :accessor %result-algorithm)
   (cause :initform nil :accessor %result-cause)
   (reason :initform nil :accessor %result-reason)
   (counts :initarg :counts :reader %result-counts)
   (known :initarg :known :reader %result-known)))

(defmethod reject-collection ((record sequential-cycle-result) reason)
  (let ((condition (collection-refusal-condition (%result-refusals record) reason)))
    (if (and (typep condition 'runtime-rejection)
             (eq reason (runtime-rejection-reason condition)))
        (error condition)
        ;; Custom/undeclared or malformed owner reasons remain the old API,
        ;; expressly outside the bounded preallocated-condition profile.
        (%runtime-reject reason))))
(defmethod reject-collection ((record t) reason)
  (%runtime-reject reason))

(defmethod cycle-result-status ((record sequential-cycle-result))
  (%result-status record))
(defmethod cycle-result-phase ((record sequential-cycle-result))
  (%result-phase record))
(defmethod cycle-result-scope ((record sequential-cycle-result))
  (%result-scope record))
(defmethod cycle-result-algorithm ((record sequential-cycle-result))
  (%result-algorithm record))
(defmethod cycle-result-cause ((record sequential-cycle-result))
  (%result-cause record))
(defmethod cycle-result-reason ((record sequential-cycle-result))
  (%result-reason record))


(defclass sequential-trace-context ()
  ((cycle :initarg :cycle :reader trace-context-cycle)
   (scope :initform nil :accessor %trace-scope)
   (generation :initform 0 :accessor %trace-generation)
   (capacity :initarg :capacity :reader %trace-capacity)
   (source-spaces :initarg :source-spaces :reader %trace-source-spaces)
   ;; One plus the source's byte offset in its owning space. Zero is unused.
   ;; Space identity supplies the base; no absolute-address width is imposed.
   (source-addresses :initarg :source-addresses :reader %trace-source-addresses)
   (states :initarg :states :reader %trace-states)
   (work-spaces :initarg :work-spaces :reader %trace-work-spaces)
   ;; One plus the destination byte offset per committed work item. A reference
   ;; is rebuilt from the owning space only when a consumer scans or matches it.
   (work-addresses :initarg :work-addresses :reader %trace-work-addresses)
   (reserved-count :initform 0 :accessor %trace-reserved-count)
   (committed-count :initform 0 :accessor %trace-committed-count)
   (take-index :initform 0 :accessor %trace-take-index)
   (active-index :initform nil :accessor %trace-active-index)
   (failed-reason :initform nil :accessor %trace-failed-reason)))

(defclass relative-address-trace-context (sequential-trace-context) ())

(defmethod trace-context-scope ((context sequential-trace-context))
  (%trace-scope context))
(defmethod trace-discovery-count ((context sequential-trace-context))
  (%trace-committed-count context))

(defclass sequential-cycle (traversal-visitor)
  ((plan :initarg :plan :reader %cycle-plan)
   ;; Compact plan-ordered prefix, frozen before collection admission.
   (spaces :initarg :spaces :reader %cycle-spaces)
   (configuration :initform nil :accessor %cycle-configuration)
   (scope :initform nil :accessor %cycle-scope)
   (algorithm :initform nil :accessor %cycle-algorithm)
   ;; Explicit caller intent, not proof of capture/whole publication ACK.
   (checkpoint-request :initform nil :type boolean :accessor %cycle-checkpoint-request-p)
   (cause :initform nil :accessor %cycle-cause)
   (phase :initform nil :accessor %cycle-phase)
   (trace :initarg :trace :accessor %cycle-trace)
   (stop-token :initform nil :accessor %cycle-stop-token)
   (coverage :initform nil :accessor %cycle-coverage)
   (forwarding-published-p :initform nil :accessor %cycle-forwarding-published-p)
   (commit-started-p :initform nil :accessor %cycle-commit-started-p)
   (retained-p :initform nil :accessor %cycle-retained-p)
   (retained-reason :initform nil :accessor %cycle-retained-reason)
   ;; Movement/death vectors are filled in commit order.
   (movement-old :initarg :movement-old :reader %cycle-movement-old)
   (movement-new :initarg :movement-new :reader %cycle-movement-new)
   (movement-count :initform 0 :accessor %cycle-movement-count)
   (death-spaces :initarg :death-spaces :reader %cycle-death-spaces)
   (death-starts :initarg :death-starts :reader %cycle-death-starts)
   (death-count :initform 0 :accessor %cycle-death-count)
   ;; Every representation in a retiring SemiSpace, including unreachable
   ;; objects, is staged before authoritative starts are cleared.  This is
   ;; separate from semantic death enumeration.
   (retirement-starts :initarg :retirement-starts
                      :reader %cycle-retirement-starts)
   (retirement-count :initform 0 :accessor %cycle-retirement-count)
   (current-retirement-space :initform nil
                             :accessor %cycle-current-retirement-space)
   ;; Conditional descriptor staging.  A record is keyed by source start,
   ;; strength and descriptor identity; no borrowed location is retained.
   (conditional-source :initarg :conditional-source :reader %conditional-source)
   (conditional-kind :initarg :conditional-kind :reader %conditional-kind)
   (conditional-id :initarg :conditional-id :reader %conditional-id)
   (conditional-original-key :initarg :conditional-original-key
                             :reader %conditional-original-key)
   (conditional-original-value :initarg :conditional-original-value
                               :reader %conditional-original-value)
   (conditional-new-key :initarg :conditional-new-key
                        :reader %conditional-new-key)
   (conditional-new-value :initarg :conditional-new-value
                          :reader %conditional-new-value)
   (conditional-clear-key-p :initarg :conditional-clear-key-p
                            :reader %conditional-clear-key-p)
   (conditional-count :initform 0 :accessor %conditional-count)
   ;; Finalizer batch: token, exact original and corrected encodings.
   (finalizer-token :initarg :finalizer-token :reader %finalizer-token)
   (finalizer-original :initarg :finalizer-original :reader %finalizer-original)
   (finalizer-corrected :initarg :finalizer-corrected :reader %finalizer-corrected)
   (finalizer-candidate-p :initarg :finalizer-candidate-p
                          :reader %finalizer-candidate-p)
   ;; Ordinal -> stage index + 1. Revalidation negates each accepted entry.
   ;; NIL is an unused ordinal; a positive entry still awaits revalidation.
   (finalizer-index :initarg :finalizer-index :reader %finalizer-index)
   (finalizer-count :initform 0 :accessor %finalizer-count)
   (counts :initarg :counts :reader %cycle-counts)
   (finalizer-mode :initform nil :accessor %cycle-finalizer-mode)
   (current-start :initform nil :accessor %cycle-current-start)
   (current-conditional-index :initform 0
                              :accessor %cycle-current-conditional-index)
   (conditional-mode :initform nil :accessor %cycle-conditional-mode)
   (conditional-match-p :initform nil :accessor %cycle-conditional-match-p)))


(defun %cycle-space-selected-p (cycle space)
  (loop for selected across (%cycle-spaces cycle)
        while selected
        when (eq selected space) return t
        finally (return nil)))

(defun %runtime-object-entry-count (trace-capacity conditional-capacity
                                  finalizer-capacity space-count)
  (+ (* 7 trace-capacity) (* 8 conditional-capacity)
     (* 5 finalizer-capacity) space-count))

(defun %runtime-object-resource-entry-count (plan index &optional maximum)
  (if (< index 7) (%plan-trace-capacity plan)
      (let ((conditional (%plan-conditional-capacity plan))
            (finalizers (%plan-finalizer-capacity plan))
            (spaces (length (%plan-spaces plan))))
        ;; Carried-state callers supply actual handle length. Prove products
        ;; fit that FIXNUM budget before computing any suffix count.
        (when (or (null maximum)
                  (and (typep maximum 'fixnum) (<= 0 maximum)
                       (typep conditional 'fixnum) (<= 0 conditional)
                       (typep finalizers 'fixnum) (<= 0 finalizers)
                       (<= spaces maximum)
                       (<= conditional (floor (- maximum spaces) 8))
                       (<= finalizers (floor (- maximum spaces (* 8 conditional)) 5))))
          (+ (* 8 conditional) (* 5 finalizers) spaces)))))

(defun %runtime-object-resource-auxiliary (index)
  (if (< index 7) 256 16384))


(defun %plan-object-resource-id (plan)
  ;; Fixed suffix also owns cycle/result headers, preserving their inventory ID.
  (aref (%plan-object-resource-ids plan) 7))

(defun %runtime-object-resource-ids-valid-p (plan)
  (let ((ids (%plan-object-resource-ids plan)))
    (and (typep ids 'simple-vector) (= 8 (length ids))
         (loop for i below 8 always
           (and (aref ids i)
                (loop for j below i never (eql (aref ids i) (aref ids j))))))))

(defun %make-cycle (plan trace-capacity conditional-capacity finalizer-capacity
                    object-storage index-storage construction)
  ;; OBJECT-STORAGE and INDEX-STORAGE are the exact acquired construction
  ;; resources.  Displaced headers and capability records are covered by the
  ;; contribution's auxiliary-byte charge and are allocated only here, before
  ;; publication.
  (let ((object-offset 0) (index-offset (length (%plan-counters plan)))
        (catalogue (coerce (copy-list (%plan-spaces plan)) 'simple-vector))
        (suffix (aref object-storage 7)))
    (labels ((space-storage ()
               (multiple-value-bind (storage count)
                   (%make-runtime-space-storage index-storage index-offset trace-capacity catalogue)
                 (incf index-offset count)
                 storage))
             (objects (count)
               (prog1 (make-array count :displaced-to suffix
                                  :displaced-index-offset object-offset)
                 (incf object-offset count))))
      (let* ((trace-source-spaces (space-storage))
             (trace-source-addresses (aref object-storage 0))
             (trace-states (aref object-storage 1))
             (trace-work-spaces (space-storage))
             (trace-work-addresses (aref object-storage 2))
             (cycle (make-instance
                     'sequential-cycle :plan plan :trace nil
                     :spaces (objects (length (%plan-spaces plan)))
                     :movement-old (aref object-storage 3)
                     :movement-new (aref object-storage 4)
                     :death-spaces (space-storage)
                     :death-starts (aref object-storage 5)
                     :retirement-starts (aref object-storage 6)
                     :conditional-source (objects conditional-capacity)
                     :conditional-kind (objects conditional-capacity)
                     :conditional-id (objects conditional-capacity)
                     :conditional-original-key (objects conditional-capacity)
                     :conditional-original-value (objects conditional-capacity)
                     :conditional-new-key (objects conditional-capacity)
                     :conditional-new-value (objects conditional-capacity)
                     :conditional-clear-key-p (objects conditional-capacity)
                     :finalizer-token (objects finalizer-capacity)
                     :finalizer-original (objects finalizer-capacity)
                     :finalizer-corrected (objects finalizer-capacity)
                     :finalizer-candidate-p (objects finalizer-capacity)
                     :finalizer-index (objects finalizer-capacity)
                     :counts (make-array (length (%plan-counters plan))
                                         :displaced-to index-storage))))
        (setf (%cycle-trace cycle)
              (make-instance (if (equal '(simple-array (unsigned-byte 32) (*))
                                        (%runtime-object-resource-representation plan 0))
                                 'relative-address-trace-context 'sequential-trace-context)
                             :cycle cycle :capacity trace-capacity
                             :source-spaces trace-source-spaces
                             :source-addresses trace-source-addresses
                             :states trace-states
                             :work-spaces trace-work-spaces
                             :work-addresses trace-work-addresses))
        (unless (and (= object-offset (length suffix)) (= index-offset (length index-storage)))
          (%runtime-reject :resource-capacity-mismatch))
        ;; Register every persistent construction allocation, not merely its
        ;; estimated byte budget.  EQ dedup covers displaced arrays backed by
        ;; one acquired vector without hiding their headers.
        (dolist (object
                  (list cycle (%cycle-trace cycle)
                        (%cycle-spaces cycle)
                        (%conditional-source cycle) (%conditional-kind cycle)
                        (%conditional-id cycle) (%conditional-original-key cycle)
                        (%conditional-original-value cycle)
                        (%conditional-new-key cycle) (%conditional-new-value cycle)
                        (%conditional-clear-key-p cycle)
                        (%finalizer-token cycle) (%finalizer-original cycle)
                        (%finalizer-corrected cycle) (%finalizer-candidate-p cycle)
                        (%finalizer-index cycle)))
          (%register-resource-auxiliary
           construction (%plan-object-resource-id plan) object))
        (dolist (object (list catalogue trace-source-spaces trace-work-spaces
                             (%cycle-death-spaces cycle) (%cycle-counts cycle)))
          (%register-resource-auxiliary construction (%plan-index-resource-id plan) object))
        cycle))))

(defclass sequential-runtime-plan (component)
  ((root-client :initarg :root-client :reader %plan-root-client)
   (coordinator :initarg :coordinator :reader %plan-coordinator)
   (diagnostics :initarg :diagnostics :reader %plan-diagnostics)
   (registry :initarg :registry :reader %plan-registry)
   (spaces :initarg :spaces :reader %plan-spaces)
   (movement-participants :initarg :movement-participants :initform nil
                          :reader %plan-movement-participants)
   (trace-capacity :initarg :trace-capacity :reader %plan-trace-capacity)
   (conditional-capacity :initarg :conditional-capacity
                         :reader %plan-conditional-capacity)
   (finalizer-capacity :initarg :finalizer-capacity
                       :reader %plan-finalizer-capacity)
   (packing-quantum :initarg :packing-quantum :reader %plan-packing-quantum)
   (configuration :initform nil :accessor %plan-configuration)
   (cycle :initform nil :accessor %plan-cycle)
   (automatic-result :initform nil :accessor %plan-automatic-result)
   (state :initform :construction :accessor %plan-state)
   ;; Separate from the reusable phase machine. End/unwind/initialization may
   ;; change STATE but cannot undo an emergency owner publication fence.
   (admission-closed-p :initform nil :accessor %plan-admission-closed-p)
   (admission-close-reason :initform nil :accessor %plan-admission-close-reason)
   (retained-cycle :initform nil :accessor %plan-retained-cycle)
   (active-context-count :initform 0 :accessor %plan-active-context-count)
   ;; Intrusive owner list: binding is cold, retirement changes no cons cells.
   ;; Checkpoint membership comes from the host vector; this list validates
   ;; that no existing owner claim has been omitted from that frozen vector.
   (contexts :initform nil :accessor %plan-contexts)
   ;; Live non-image interlock. A loader rebinds this to NIL; a lease is never
   ;; a carried collector descriptor or a restart capability.
   (checkpoint-lease :initform nil :accessor %plan-checkpoint-lease)
   (checkpoint-restored-p :initform nil :accessor %plan-checkpoint-restored-p)
   ;; Includes unresolved fatal invocations. Never confuse these ownership pins
   ;; with a retained collector cycle or a coordinator stop token.
   (barrier-pin-count :initform 0 :accessor %plan-barrier-pin-count)
   (next-context-generation :initform 0 :accessor %plan-next-context-generation)
   (allocation-routes :initarg :allocation-routes :initform nil
                      :reader %plan-allocation-routes)
   (default-algorithm :initarg :default-algorithm :reader %plan-default-algorithm)
   (algorithms :initarg :algorithms :reader %plan-algorithms)
   (causes :initarg :causes :reader %plan-causes)
   (reasons :initarg :reasons :reader %plan-reasons)
   (counters :initarg :counters :reader %plan-counters)
   (object-resource-id :initform (map 'simple-vector (lambda (name) (gensym name))
                                     '("TRACE-SOURCES-" "TRACE-STATES-" "TRACE-WORK-"
                                       "MOVEMENT-OLD-" "MOVEMENT-NEW-" "DEATH-STARTS-"
                                       "RETIREMENT-STARTS-" "RUNTIME-SUFFIX-"))
                       :reader %plan-object-resource-ids)
   (index-resource-id :initform (gensym "RUNTIME-INDICES-")
                      :reader %plan-index-resource-id)))

(defmethod map-construction-auxiliary-storage
    ((plan sequential-runtime-plan) function)
  (call-next-method)
  ;; These exact cons structures are retained by the published plan.  Their
  ;; leaves are components, symbols, descriptions or other owners and are not
  ;; inferred as plan-owned storage here.
  (%map-construction-cons-storage (%plan-spaces plan) function)
  (%map-construction-cons-storage (%plan-movement-participants plan) function)
  (%map-construction-cons-storage (%plan-allocation-routes plan) function)
  (%map-construction-cons-storage (%plan-algorithms plan) function)
  (%map-construction-cons-storage (%plan-causes plan) function)
  (%map-construction-cons-storage (%plan-reasons plan) function)
  (%map-construction-cons-storage (%plan-counters plan) function)
  (funcall function (%plan-object-resource-ids plan))
  (values))

(defun %checked-plan-allocation-routes (plan)
  "Return a cold, private copy of admitted (domain space scope) routes."
  (handler-case
      (let ((domains (make-hash-table :test #'eql)))
        (loop for route in (%proper-list-copy (%plan-allocation-routes plan)
                                             :allocation-routes)
              for copy = (%proper-list-copy route :allocation-route)
              do (unless (and (= (length copy) 3)
                              (member (second copy) (%plan-spaces plan) :test #'eq)
                              (%plan-scope-supported-p plan (third copy))
                              (not (gethash (first copy) domains)))
                   (%runtime-reject :invalid-allocation-route))
                 (setf (gethash (first copy) domains) t)
              collect copy))
    (construction-rejected () (%runtime-reject :invalid-allocation-route))))

(defun %make-common-plan-instance (class &rest initargs &key
                                     root-client coordinator diagnostics registry
                                     spaces (movement-participants nil)
                                     trace-capacity conditional-capacity
                                     finalizer-capacity packing-quantum
                                     allocation-routes default-algorithm algorithms
                                     (causes +sequential-core-causes+)
                                     (reasons +sequential-core-reasons+)
                                     (counters +sequential-core-counters+)
                                     &allow-other-keys)
  (declare (ignore root-client coordinator diagnostics registry spaces
                   movement-participants allocation-routes))
  (%checked-nonnegative-integer trace-capacity :invalid-trace-capacity)
  (when (zerop trace-capacity) (%runtime-reject :invalid-trace-capacity))
  (%checked-nonnegative-integer conditional-capacity :invalid-conditional-capacity)
  (%checked-nonnegative-integer finalizer-capacity :invalid-finalizer-capacity)
  (unless (%positive-power-of-two-p packing-quantum)
    (%runtime-reject :invalid-packing-quantum))
  (unless (and default-algorithm (member default-algorithm algorithms :test #'eq))
    (%runtime-reject :unsupported-algorithm))
  (let ((plan (apply #'make-instance class
                     :causes causes :reasons reasons :counters counters initargs)))
    (setf (slot-value plan 'allocation-routes) (%checked-plan-allocation-routes plan))
    plan))

(defun %make-space-plan (class algorithm &key spaces root-client coordinator
                                              diagnostics registry trace-capacity
                                              conditional-capacity
                                              finalizer-capacity packing-quantum
                                              allocation-routes
                                              movement-participants)
  "Construct one full-heap plan over SPACES.

ALGORITHM is both the default and the sole admitted algorithm.  ROUTES default
to the first space under a full (:ALL) scope."
  (%make-common-plan-instance
   class :root-client root-client :coordinator coordinator
   :diagnostics diagnostics :registry registry :spaces spaces
   :trace-capacity trace-capacity :conditional-capacity conditional-capacity
   :finalizer-capacity finalizer-capacity :packing-quantum packing-quantum
   :allocation-routes (or allocation-routes
                          (list (list :default (first spaces) :all)))
   :movement-participants movement-participants
   :default-algorithm algorithm :algorithms (list algorithm)))

(defun %runtime-index-entry-count (plan)
  (multiple-value-bind (bits slots count)
      (%runtime-space-geometry (length (%plan-spaces plan)) (%plan-trace-capacity plan))
    (declare (ignore bits slots))
    (+ (length (%plan-counters plan)) (* 3 count))))

(defun %runtime-index-auxiliary-bytes (plan)
  ;; Three data owners, one exact catalogue and the counter displaced header.
  (+ 4096 (* 8 (length (%plan-spaces plan)))))

(defgeneric %runtime-object-resource-representation (plan index)
  (:documentation "Cold physical representation of a complete scratch plane.
Source/work offsets depend on declared space extents, not eventual placements.
All logical cells remain provisioned; opaque references keep object storage."))
(defgeneric %runtime-relative-address-bounds-p (metadata))
(defmethod %runtime-relative-address-bounds-p ((metadata t))
  (declare (ignore metadata)) nil)
(defmethod %runtime-relative-address-bounds-p ((metadata metadata-storage))
  ;; Optional cold proof from the concrete geometry owner. Unresolved placement
  ;; domains and independent providers keep the original absolute representation.
  (and (typep (storage-base metadata) '(integer 0 #.most-positive-fixnum))
       (typep (storage-limit metadata) '(integer 1 #.most-positive-fixnum))))
(defmethod %runtime-object-resource-representation
    ((plan sequential-runtime-plan) index)
  (if (and (member index '(0 2))
           (every (lambda (space)
                    (and (typep (%space-extent space) '(integer 1 4294967295))
                         (%runtime-relative-address-bounds-p (%space-object-start-map space))))
                  (%plan-spaces plan)))
      '(simple-array (unsigned-byte 32) (*))
      :runtime-object-vector))

(defun %runtime-object-resource-element-type (plan index)
  (let ((representation (%runtime-object-resource-representation plan index)))
    (cond ((equal representation '(simple-array (unsigned-byte 32) (*)))
           '(unsigned-byte 32))
          ((eq representation :runtime-object-vector) t)
          (t (%runtime-reject :resource-capacity-mismatch)))))

(defun %runtime-object-resource-storage-p (plan index storage)
  ;; Standard TYPEP recognizes native upgraded element aliases. The shared
  ;; domain proof also refuses general T arrays: matching values alone never
  ;; establishes the physical numeric representation.
  (if (eq t (%runtime-object-resource-element-type plan index))
      (typep storage 'simple-vector)
      (and (%integer-plane-covers-p storage 0 4294967295)
           (typep storage '(simple-array (unsigned-byte 32) (*))))))

(defun %runtime-object-resource-minimum (plan index count)
  (+ 16 (* count (if (equal '(simple-array (unsigned-byte 32) (*))
                           (%runtime-object-resource-representation plan index))
                    4 8))))


(defmethod component-resources ((plan sequential-runtime-plan))
  (unless (and (%runtime-object-resource-ids-valid-p plan)
               (equal (%runtime-object-resource-representation plan 0)
                      (%runtime-object-resource-representation plan 2)))
    (%runtime-reject :resource-capacity-mismatch))
  (append
   (list (make-resource-contribution
          plan :configuration-auxiliary :runtime-object-vector
          :minimum-physical-bytes 16 :logical-entry-bound 0
          :auxiliary-bytes 65536 :allocation-context :construction-only
          :exhaustion-action :reject-before-publication))
   ;; Each complete physical plane is independently acquired. No combined
   ;; contiguous backing, sparse capacity or runtime allocation is required.
   (loop for identity across (%plan-object-resource-ids plan) for index from 0
         for count = (%runtime-object-resource-entry-count plan index) collect
           (make-resource-contribution
            plan identity (%runtime-object-resource-representation plan index)
            :minimum-physical-bytes (%runtime-object-resource-minimum plan index count)
            :logical-entry-bound count
            :auxiliary-bytes (%runtime-object-resource-auxiliary index)
            :allocation-context :construction-only
            :exhaustion-action :reject-before-publication))
   (let ((indices (%runtime-index-entry-count plan)))
     (list (make-resource-contribution
            plan (%plan-index-resource-id plan) :runtime-index-vector
            :minimum-physical-bytes (+ 16 (* 8 indices)) :logical-entry-bound indices
            :auxiliary-bytes (%runtime-index-auxiliary-bytes plan)
            :allocation-context :construction-only
            :exhaustion-action :reject-before-publication)))))

(defmethod component-dependencies ((plan sequential-runtime-plan))
  (append (copy-list (%plan-spaces plan))
          (copy-list (%plan-movement-participants plan))
          (list (%plan-registry plan) (%plan-coordinator plan))))

(defmethod component-requires-bound-object-model-p
    ((plan sequential-runtime-plan))
  (declare (ignore plan)) t)

(defun %runtime-object-resource-views (plan context)
  (unless (and (%runtime-object-resource-ids-valid-p plan)
               (equal (%runtime-object-resource-representation plan 0)
                      (%runtime-object-resource-representation plan 2)))
    (%runtime-reject :resource-capacity-mismatch))
  (let ((views (make-array 8)))
    (loop for identity across (%plan-object-resource-ids plan) for index from 0
          for expected = (%runtime-object-resource-entry-count plan index) do
      (multiple-value-bind (objects present-p physical entries auxiliary)
          (construction-resource context identity)
        (unless (and present-p (%runtime-object-resource-storage-p plan index objects)
                     (>= physical (%runtime-object-resource-minimum plan index expected))
                     (>= auxiliary (%runtime-object-resource-auxiliary index))
                     (>= entries expected) (>= (length objects) expected)
                     (loop for previous below index never
                       (eq objects (array-displacement (aref views previous)))))
          (%runtime-reject :resource-capacity-mismatch))
        ;; The exact prefix view preserves a legal overprovisioned handle.
        (setf (aref views index)
              (make-array expected
                          :element-type (%runtime-object-resource-element-type plan index)
                          :displaced-to objects))
        (%register-resource-auxiliary context identity (aref views index))))
    views))

(defmethod initialize-component ((plan sequential-runtime-plan) context)
  (when (%plan-admission-closed-p plan)
    (%runtime-reject :collection-busy))
  (let ((object-views (%runtime-object-resource-views plan context)))
    (multiple-value-bind (indices present-p physical entries auxiliary)
        (construction-resource context (%plan-index-resource-id plan))
      (unless (and present-p (typep indices 'simple-vector)
                   (>= physical (+ 16 (* 8 (%runtime-index-entry-count plan))))
                   (>= auxiliary (%runtime-index-auxiliary-bytes plan))
                   (>= entries (%runtime-index-entry-count plan))
                   (>= (length indices) (%runtime-index-entry-count plan))
                   (loop for view across object-views never (eq indices (array-displacement view))))
        (%runtime-reject :resource-capacity-mismatch))
      (let ((index-view (make-array (%runtime-index-entry-count plan) :displaced-to indices)))
        (setf (%plan-cycle plan)
              (%make-cycle plan (%plan-trace-capacity plan)
                           (%plan-conditional-capacity plan)
                           (%plan-finalizer-capacity plan)
                           object-views index-view context)
              (%plan-automatic-result plan) (make-cycle-result-record plan))
        (%register-resource-auxiliary context (%plan-index-resource-id plan) index-view)
        (%register-resource-auxiliary context (%plan-object-resource-id plan) (%plan-automatic-result plan))
        (%map-construction-auxiliary-once
         (%result-refusals (%plan-automatic-result plan))
         (lambda (storage)
           (%register-resource-auxiliary context (%plan-object-resource-id plan) storage)))
        (%register-resource-auxiliary context (%plan-index-resource-id plan) (%result-counts (%plan-automatic-result plan)))
        (%register-resource-auxiliary context (%plan-index-resource-id plan) (%result-known (%plan-automatic-result plan))))))
  (setf (%plan-configuration plan) (construction-configuration context)
        (%plan-state plan) :initialized)
  (values))

(defgeneric %plan-required-work-capacity (plan))

(defmethod %plan-required-work-capacity ((plan sequential-runtime-plan))
  "Cells one cycle can discover across co-resident spaces."
  (loop for space in (%plan-spaces plan)
        sum (ceiling (%space-extent space)
                     (%space-packing-quantum space))))

(defmethod validate-component ((plan sequential-runtime-plan) configuration)
  (%checked-plan-allocation-routes plan)
  (unless (eq configuration (%plan-configuration plan))
    (%runtime-reject :foreign-configuration))
  (unless (eq (configuration-plan configuration) plan)
    (%runtime-reject :foreign-plan))
  (unless (configuration-object-model configuration)
    (%runtime-reject :unbound-object-model))
  (when (> (%plan-required-work-capacity plan) (%plan-trace-capacity plan))
    (%runtime-reject :invalid-trace-capacity))
  ;; A cycle stages at most one record per live finalizer registration, so the
  ;; plan's FINALIZER-CAPACITY must cover the bound registry's live capacity.
  ;; Otherwise a full registry makes %stage-finalizer-registration overflow its
  ;; staging vector and the cycle retains :WEAK-STORAGE-EXHAUSTED at a legal
  ;; registration load (construction.tex charges the F-entry staging account).
  (let ((capacity (finalizer-capacity (%plan-registry plan))))
    (unless (and (typep capacity '(integer 0 #.most-positive-fixnum))
                 (<= capacity (%plan-finalizer-capacity plan)))
      (%runtime-reject :invalid-finalizer-capacity)))
  (values))

(defmethod activate-component ((plan sequential-runtime-plan) context)
  (declare (ignore context))
  ;; Construction activation cannot reopen a checkpoint or a restored image.
  ;; The latter has a distinct validated owner publication entry.
  (unless (and (not (%plan-admission-closed-p plan))
               (eq (%plan-state plan) :initialized))
    (%runtime-reject :collection-busy))
  (setf (%plan-state plan) :open)
  (values))

(defmethod deactivate-component ((plan sequential-runtime-plan) context)
  (when (or (%plan-admission-closed-p plan)
            (%plan-checkpoint-lease plan)
            (eq (%plan-state plan) :checkpoint-inactive))
    (%runtime-reject :collection-busy))
  (setf (%plan-state plan) :closed)
  (let ((cycle (%plan-cycle plan)))
    (when cycle
      ;; Construction already inventories this independent small diagnostic
      ;; vector. Do not create persistent storage during retirement or retain
      ;; the cycle counters' displaced runtime-index backing.
      (let ((record (%plan-automatic-result plan)))
        (cond
          (record
           (let ((counts (%result-counts record)))
             (unless (= (length counts) (length (%cycle-counts cycle)))
               (%runtime-reject :invalid-cycle-result-storage))
             (replace counts (%cycle-counts cycle))
             (setf (slot-value cycle 'counts) counts)))
          ((and (eq :unwinding (%context-state context))
                (eq :failed (%configuration-state (construction-configuration context))))
           ;; An unpublished interrupted initializer may not have constructed
           ;; its result record. No public diagnostic receipt exists yet.
           (setf (slot-value cycle 'counts) nil))
          (t (%runtime-reject :missing-cycle-result-storage))))
      (let ((trace (%cycle-trace cycle)))
        (when trace
          (%retire-runtime-space-storage (%trace-source-spaces trace))
          (%retire-runtime-space-storage (%trace-work-spaces trace))
          (setf (slot-value trace 'source-spaces) nil (slot-value trace 'work-spaces) nil
                (slot-value trace 'source-addresses) nil (slot-value trace 'work-addresses) nil
                (slot-value trace 'states) nil)))
      (%retire-runtime-space-storage (%cycle-death-spaces cycle))
      (setf (slot-value cycle 'spaces) nil
            (slot-value cycle 'movement-old) nil (slot-value cycle 'movement-new) nil
            (slot-value cycle 'death-spaces) nil (slot-value cycle 'death-starts) nil
            (slot-value cycle 'retirement-starts) nil
            (slot-value cycle 'conditional-source) nil (slot-value cycle 'conditional-kind) nil
            (slot-value cycle 'conditional-id) nil (slot-value cycle 'conditional-original-key) nil
            (slot-value cycle 'conditional-original-value) nil
            (slot-value cycle 'conditional-new-key) nil (slot-value cycle 'conditional-new-value) nil
            (slot-value cycle 'conditional-clear-key-p) nil
            (slot-value cycle 'finalizer-token) nil (slot-value cycle 'finalizer-original) nil
            (slot-value cycle 'finalizer-corrected) nil (slot-value cycle 'finalizer-candidate-p) nil
            (slot-value cycle 'finalizer-index) nil)))
  (setf (%plan-cycle plan) nil (%plan-retained-cycle plan) nil
        (%plan-automatic-result plan) nil)
  (values))

(defmethod make-cycle-result-record ((plan sequential-runtime-plan))
  (make-instance 'sequential-cycle-result :owner plan
                 :counts (make-array (length (%plan-counters plan))
                                     :initial-element nil)
                 :known (make-array (length (%plan-counters plan))
                                    :initial-element nil)))

(defmethod make-cycle-result-record ((configuration %configuration))
  (make-cycle-result-record (%configuration-runtime-plan configuration)))

(defun %schema-find (key schema)
  (position key schema :key #'car :test #'eq))

(defmethod cycle-counter-known-p ((plan sequential-runtime-plan) counter)
  (not (null (%schema-find counter (%plan-counters plan)))))
(defmethod cycle-counter-description ((plan sequential-runtime-plan) counter)
  (cdr (assoc counter (%plan-counters plan) :test #'eq)))
(defmethod cycle-cause-known-p ((plan sequential-runtime-plan) cause)
  (not (null (%schema-find cause (%plan-causes plan)))))
(defmethod cycle-cause-description ((plan sequential-runtime-plan) cause)
  (cdr (assoc cause (%plan-causes plan) :test #'eq)))
(defmethod cycle-reason-known-p ((plan sequential-runtime-plan) reason)
  (not (null (%schema-find reason (%plan-reasons plan)))))
(defmethod cycle-reason-description ((plan sequential-runtime-plan) reason)
  (cdr (assoc reason (%plan-reasons plan) :test #'eq)))

(defmethod cycle-result-count ((record sequential-cycle-result) counter)
  (let* ((owner (cycle-result-owner record))
         (index (%schema-find counter (%plan-counters owner))))
    (unless index (%runtime-reject :unknown-counter))
    (if (aref (%result-known record) index)
        (values (aref (%result-counts record) index) t)
        (values nil nil))))

(defun %cycle-counter-incf (cycle counter &optional (delta 1))
  (let ((index (%schema-find counter (%plan-counters (%cycle-plan cycle)))))
    (unless index (%runtime-reject :unknown-counter))
    (incf (aref (%cycle-counts cycle) index) delta)))

(defmethod %cycle-counter-measured-p ((plan sequential-runtime-plan) cycle counter)
  (declare (ignore plan cycle counter)) t)

(defun %fill-result (record cycle status reason)
  (setf (%result-status record) status
        (%result-phase record) (%cycle-phase cycle)
        (%result-scope record) (%cycle-scope cycle)
        (%result-algorithm record) (%cycle-algorithm cycle)
        (%result-cause record) (%cycle-cause cycle)
        (%result-reason record) reason)
  (loop for entry in (%plan-counters (%cycle-plan cycle)) for index from 0 do
    (let ((known (%cycle-counter-measured-p
                  (%cycle-plan cycle) cycle (car entry))))
      (setf (aref (%result-counts record) index)
            (when known (aref (%cycle-counts cycle) index))
            (aref (%result-known record) index) known)))
  record)

(defclass sequential-execution-context ()
  ((configuration :initarg :configuration :reader %context-configuration)
   (plan :initarg :plan :reader %context-plan)
   (execution :initarg :execution :reader %context-execution)
   (allocation-domain :initarg :allocation-domain :reader %context-domain)
   (allocator :initarg :allocator :accessor %context-allocator)
   (cursor :initform 0 :accessor %context-cursor)
   (limit :initform 0 :accessor %context-limit)
   (generation :initarg :generation :reader %context-generation)
   (next :initform nil :accessor %context-next)
   (refill-request :initarg :refill-request :reader %context-refill-request)
   (barrier-reservations :initarg :barrier-reservations
                         :reader %context-barrier-reservations)
   (barrier-reserved-p :initarg :barrier-reserved-p
                       :reader %context-barrier-reserved-p)
   ;; The sole owner of the fixed barrier scratch: :IDLE, :PRE-EFFECT,
   ;; :EXPOSING, or :FAILED. Failed ownership cannot be silently recycled.
   (barrier-state :initform :idle :accessor %context-barrier-state)
   ;; Active callback frames pin their execution context until unwind cleanup.
   (finalizer-depth :initform 0 :accessor %context-finalizer-depth)
   (state :initform :bound :accessor %context-state)))

(defun %configuration-runtime-plan (configuration)
  (let ((plan (configuration-plan configuration)))
    (unless (typep plan 'sequential-runtime-plan)
      (%runtime-reject :unsupported-algorithm))
    plan))

(defun %ordinary-runtime-entry-refusal (plan owned-state)
  ;; Return an actual admission judgment. Unknown qualified getter exits still
  ;; escape; callers cannot derive this no-effect refusal from their condition.
  (cond
    ((eq (%plan-state plan) :fatal) :fatal-invariant)
    ((or (%plan-admission-closed-p plan)
         (not (eq (%plan-state plan) owned-state))) :collection-busy)
    ((and (%plan-coordinator plan)
          (not (collector-execution-admitted-p (%plan-coordinator plan) plan)))
     :collection-busy)
    ((plusp (%plan-barrier-pin-count plan)) :barrier-busy)))

(defun %require-ordinary-runtime-entry (plan &optional (owned-state :open))
  ;; Every ordinary route uses the same admission judgment.
  (let ((reason (%ordinary-runtime-entry-refusal plan owned-state)))
    (when reason (%runtime-reject reason)))
  (values))

(defmethod close-collector-admission ((plan sequential-runtime-plan) reason)
  ;; No callbacks, allocation, phase changes, lease release or context unlink.
  ;; The native binding must lower and serialize this publication under the
  ;; same admission guard as ordinary entries; hosted execution is serialized.
  (unless (%plan-admission-closed-p plan)
    (setf (%plan-admission-close-reason plan) reason
          (%plan-admission-closed-p plan) t))
  (values :closed (%plan-admission-close-reason plan)))
