(in-package #:clamsara)

;;; Core GC Protocols: Protection Domain, Object Model, Allocator, Forwarding,
;;; Reference Participant, and Collector / Collector-Plan.
;;; Construction is ordinary CLOS; Snowgrave closes selected classes/methods.

;;; ---------------------------------------------------------------------------
;;; 1. Protection Domain Protocol
;;; ---------------------------------------------------------------------------
(defclass protection-domain ()
  ((owner      :type t :initform nil :accessor domain-owner)
   (allocators :type list :initform nil)))

(defclass local-domain (protection-domain) ())

(defgeneric admit-protection-domain (domain)
  (:documentation "Validate cold lifecycle-cell representation on DOMAIN."))
(defmethod admit-protection-domain ((domain protection-domain))
  (require-stock-cell domain 'owner))
(defmethod admit-protection-domain (domain)
  (declare (ignore domain))
  (error "Expected a protection-domain"))

(defun make-local-domain ()
  "Single-threaded hosted protection; no native safepoint claim."
  (admit-protection-domain (make-instance 'local-domain)))

(defgeneric acquire-protection (domain owner)
  (:documentation "Stop the domain before returning. OWNER is non-NIL."))
(defgeneric release-protection (domain owner)
  (:documentation "Resume a domain whose heap is untouched or successfully collected."))
(defgeneric abandon-protection (domain owner)
  (:documentation "Release a domain being discarded after a terminal collection failure."))

(defgeneric domain-protection-held-p (domain owner)
  (:documentation "True iff OWNER currently holds protection (full or scoped) on DOMAIN."))
(defmethod domain-protection-held-p ((domain protection-domain) owner)
  (and owner (eq (domain-owner domain) owner)))

(defgeneric domain-access-permitted-p (domain owner)
  (:documentation "True iff OWNER (NIL for a mutator, or an active stop holder) may access DOMAIN."))
(defmethod domain-access-permitted-p ((domain protection-domain) owner)
  (eq (domain-owner domain) owner))

(defgeneric domain-idle-p (domain)
  (:documentation "True iff DOMAIN currently has no active protection stop."))
(defmethod domain-idle-p ((domain protection-domain))
  (null (domain-owner domain)))

(defgeneric owner-failed-p (owner)
  (:documentation "True iff protection OWNER transitioned to a terminal :FAILED state."))
(defmethod owner-failed-p (owner) (declare (ignore owner)) nil)

(defmacro with-protection ((domain owner) &body body)
  "Acquire protection on DOMAIN for OWNER, execute BODY, and release unless :FAILED."
  (let ((dvar (gensym "DOMAIN"))
        (ovar (gensym "OWNER")))
    `(let ((,dvar ,domain)
           (,ovar ,owner))
       (acquire-protection ,dvar ,ovar)
       (unwind-protect (progn ,@body)
         (unless (owner-failed-p ,ovar)
           (release-protection ,dvar ,ovar))))))

(defgeneric await-domain-grace (domain owner)
  (:documentation "Await an epoch grace period on DOMAIN if epoch-capable, else no-op."))
(defmethod await-domain-grace ((domain protection-domain) owner)
  (declare (ignore owner)) (values))

(defgeneric as-epoch-domain (domain)
  (:documentation "Return DOMAIN if it is an epoch-capable domain, else NIL."))
(defmethod as-epoch-domain (domain) (declare (ignore domain)) nil)

(defun require-protection (domain owner)
  (unless (and owner (domain-protection-held-p domain owner))
    (error "The caller does not hold this protection domain")))

(defun require-access (domain owner)
  (unless (domain-access-permitted-p domain owner)
    (error "Allocation lacks authority for this protection domain")))

(defmethod acquire-protection ((domain local-domain) owner)
  (unless (and owner (null (domain-owner domain)))
    (error "Protection domain is already held, or owner is NIL"))
  (setf (domain-owner domain) owner))

(defmethod release-protection ((domain local-domain) owner)
  (require-protection domain owner)
  (setf (domain-owner domain) nil))

;;; ---------------------------------------------------------------------------
;;; 2. Object Model & Mutator Reference Protocol
;;; ---------------------------------------------------------------------------
(defmacro with-heap-reference ((addr-var model value &optional allocator) &body body)
  "Bind ADDR-VAR to the canonical (UNSIGNED-BYTE 64) address of VALUE in MODEL
and execute BODY iff VALUE is a pointer (and within ALLOCATOR when supplied)."
  (let ((pvar (gensym "PTR"))
        (avar (when allocator (gensym "ALLOC"))))
    `(multiple-value-bind (,addr-var ,pvar) (reference-address ,model ,value)
       (when ,pvar
         (let ((,addr-var (the (unsigned-byte 64) ,addr-var))
               ,@(when allocator `((,avar ,allocator))))
           (declare (type (unsigned-byte 64) ,addr-var))
           ,@(if allocator
                 `((when (in-allocator-p ,avar ,addr-var)
                     ,@body))
                 body))))))

(defclass object-model ()
  ((domain :type protection-domain :initarg :domain :reader model-domain)))

(defgeneric allocation-quantum (model))
(defgeneric model-covers-extent-p (model base limit))
(defgeneric reference-address (model value))
(defgeneric reference-target (model value))
(defmethod reference-target ((model object-model) value)
  (multiple-value-bind (addr ptr) (reference-address model value)
    (if ptr (values addr 0 t) (values nil 0 nil))))
(defgeneric reference-color (model value))
(defmethod reference-color ((model object-model) value) (declare (ignore value)) 0)
(defgeneric with-reference-color (model value color))
(defmethod with-reference-color ((model object-model) value color) (declare (ignore color)) value)
(defgeneric rebuild-reference (model original address))
(defgeneric reference-at (model address))
(defgeneric object-span (model reference))
(defgeneric copy-object (model reference destination))
(defgeneric forwarded-address (model reference))
(defgeneric install-forwarding (model reference destination))
(defgeneric try-install-forwarding (model reference destination))
(defmethod try-install-forwarding ((model object-model) reference destination)
  (multiple-value-bind (existing present) (forwarded-address model reference)
    (if present
        (values existing nil)
        (progn (install-forwarding model reference destination)
               (values destination t)))))
(defgeneric evacuation-permitted-p (model reference))
(defmethod evacuation-permitted-p ((model object-model) reference) (declare (ignore reference)) t)

(defgeneric map-object-references (model reference fn))
(defgeneric map-root-references (roots fn))
(defgeneric load-reference (owner location))
(defgeneric store-reference (owner location value))
(defgeneric load-reference-ordered (owner location &optional order))
(defmethod load-reference-ordered (owner location &optional (order :acquire))
  (declare (ignore order))
  (load-reference owner location))
(defgeneric store-reference-ordered (owner location value &optional order))
(defmethod store-reference-ordered (owner location value &optional (order :release))
  (declare (ignore order))
  (store-reference owner location value))
(defgeneric cas-reference (owner location expected new &optional order))
(defmethod cas-reference (owner location expected new &optional (order :acq-rel))
  (declare (ignore order))
  (let ((old (load-reference owner location)))
    (if (eql old expected)
        (progn (store-reference owner location new) (values old t))
        (values old nil))))
(defgeneric location-strength (owner location))
(defmethod location-strength (owner location) (declare (ignore owner location)) :strong)
(defgeneric describe-reference-location (owner location))
(defmethod describe-reference-location (owner location)
  (values owner location (location-strength owner location)))
(defgeneric reference-location-address (model location))
(defgeneric field-reference-location (model source-object slot-offset))
(defmethod field-reference-location ((model object-model) source-object slot-offset)
  (declare (type fixnum slot-offset))
  (multiple-value-bind (base ptr) (reference-address model source-object)
    (unless ptr (error "FIELD-REFERENCE-LOCATION requires a pointer SOURCE-OBJECT"))
    (+ (the (unsigned-byte 64) base) slot-offset)))

(defgeneric mutator-load-reference (model location))
(defmethod mutator-load-reference ((model object-model) location)
  (require-access (model-domain model) nil)
  (load-reference model location))
(defgeneric mutator-store-reference (model location value))
(defmethod mutator-store-reference ((model object-model) location value)
  (require-access (model-domain model) nil)
  (store-reference model location value))
(defgeneric mutator-store-field (model source-object slot-offset value))
(defmethod mutator-store-field ((model object-model) source-object slot-offset value)
  (mutator-store-reference model (field-reference-location model source-object slot-offset) value))
(defgeneric mutator-cas-reference (model location expected new &optional order))
(defmethod mutator-cas-reference ((model object-model) location expected new &optional (order :acq-rel))
  (require-access (model-domain model) nil)
  (cas-reference model location expected new order))
(defgeneric mutator-init-store-reference (model location value))
(defmethod mutator-init-store-reference ((model object-model) location value)
  (require-access (model-domain model) nil)
  (store-reference model location value))
(defgeneric mutator-bulk-copy-references (model dst-locations src-locations count))
(defmethod mutator-bulk-copy-references ((model object-model) dst-locations src-locations count)
  (declare (type fixnum count))
  (require-access (model-domain model) nil)
  (dotimes (i count count)
    (let ((val (mutator-load-reference model (aref src-locations i))))
      (mutator-store-reference model (aref dst-locations i) val))))

(defgeneric retire-region (model base limit))

;;; ---------------------------------------------------------------------------
;;; 3. Reference Participant & Cold Binding Protocol
;;; ---------------------------------------------------------------------------
(defclass reference-participant () ())
(defgeneric participant-seed-roots (participant scope fn))
(defmethod participant-seed-roots ((participant reference-participant) scope fn)
  (declare (ignore scope fn)) (values))
(defgeneric participant-resolve-conditionals (participant collector live-p-fn mark-fn drain-fn))
(defmethod participant-resolve-conditionals ((participant reference-participant)
                                           collector live-p-fn mark-fn drain-fn)
  (declare (ignore collector live-p-fn mark-fn drain-fn)) (values))
(defgeneric participant-repair-forwarded (participant model forwarding))
(defmethod participant-repair-forwarded ((participant reference-participant) model forwarding)
  (declare (ignore model forwarding)) (values))
(defgeneric participant-retire-dead (participant live-p-fn))
(defmethod participant-retire-dead ((participant reference-participant) live-p-fn)
  (declare (ignore live-p-fn)) (values))

(defclass vector-roots (reference-participant)
  ((values :type vector :initarg :values :reader root-values)
   (domain :type protection-domain :initarg :domain :reader roots-domain)))

(defun make-vector-roots (domain values)
  (make-instance 'vector-roots :domain domain :values (coerce values 'vector)))

(defmethod participant-seed-roots ((roots vector-roots) scope fn)
  (declare (ignore scope))
  (map-root-references roots fn))
(defmethod map-root-references ((roots vector-roots) fn)
  (dotimes (index (length (root-values roots)))
    (funcall fn roots index)))
(defmethod load-reference ((roots vector-roots) location)
  (aref (root-values roots) location))
(defmethod store-reference ((roots vector-roots) location value)
  (setf (aref (root-values roots) location) value))

(defclass collection-binding ()
  ((first-user :type (or null cons) :initform nil)
   (shared     :type boolean :initform nil)
   (exclusive  :type boolean :initform nil)))

(defun check-collection-user (component collector &optional exclusive)
  (let ((first (slot-value component 'first-user)) (key (slot-value collector 'binding-key)))
    (unless (and (or (not (slot-value component 'exclusive)) (eq first key))
                 (or (not exclusive)
                     (and (not (slot-value component 'shared)) (or (null first) (eq first key)))))
      (error "Persistent collection state belongs to another family"))))

(defun bind-collection-user (component collector &optional exclusive)
  (check-collection-user component collector exclusive)
  (let ((first (slot-value component 'first-user)) (key (slot-value collector 'binding-key)))
    (cond ((null first) (setf (slot-value component 'first-user) key))
          ((not (eq first key)) (setf (slot-value component 'shared) t)))
    (when exclusive (setf (slot-value component 'exclusive) t))))

(defun bind-collection-users (components collector &optional exclusive)
  "Check every component before publishing any binding, preventing partial ownership."
  (dolist (component components) (check-collection-user component collector exclusive))
  (dolist (component components) (bind-collection-user component collector exclusive)))

;;; ---------------------------------------------------------------------------
;;; 4. Allocator & Space Protocol
;;; ---------------------------------------------------------------------------
(deftype address () '(unsigned-byte 64))
(deftype address-limit () '(integer 1 #x10000000000000000))

(defclass allocator (collection-binding)
  ((model      :type object-model :initarg :model :reader allocator-model)
   (base       :type address :initarg :base :reader allocator-base)
   (limit      :type address-limit :initarg :limit :reader allocator-limit)
   (requests   :type request-language :initarg :requests :reader allocator-requests)
   (count-word :type (simple-array (unsigned-byte 64) (1))
               :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (indexer    :type (or null granule-indexer) :initform nil)))

(defun allocator-domain (allocator) (model-domain (allocator-model allocator)))
(declaim (inline in-allocator-p))
(defun in-allocator-p (allocator address)
  (declare (type (unsigned-byte 64) address))
  (and (<= (allocator-base allocator) address) (< address (allocator-limit allocator))))
(defun allocator-slot-count (allocator stride)
  (exact-stride-index (allocator-limit allocator) (allocator-base allocator) stride))
(defun allocation-request-valid-p (allocator bytes)
  (valid-request-p (allocator-requests allocator) bytes))
(defun allocation-route-covers-p (source destination)
  (requests-cover-p (allocator-requests destination) (allocator-requests source)
                    (- (allocator-limit source) (allocator-base source))))

(defgeneric allocated-count (allocator))
(defmethod allocated-count ((allocator allocator))
  (the fixnum (aref (the (simple-array (unsigned-byte 64) (1))
                         (slot-value allocator 'count-word)) 0)))

(defun %set-allocated-count (allocator value)
  (declare (type fixnum value))
  (let ((cw (slot-value allocator 'count-word)))
    (declare (type (simple-array (unsigned-byte 64) (1)) cw))
    (setf (aref cw 0) (the (unsigned-byte 64) value))
    (memory-fence-primitive :release)
    value))

(defgeneric adjust-allocated-count (allocator delta))
(defmethod adjust-allocated-count ((allocator allocator) delta)
  (declare (type fixnum delta))
  (let ((cw (slot-value allocator 'count-word)))
    (declare (type (simple-array (unsigned-byte 64) (1)) cw))
    (cond
      ((zerop delta) (the fixnum (aref cw 0)))
      ((plusp delta)
       (the fixnum (+ (atomic-add-u64 cw 0 (the (unsigned-byte 64) delta)) delta)))
      (t
       (let ((sub (the (unsigned-byte 64) (- delta))))
         (loop
           (let ((old (aref cw 0)))
             (declare (type (unsigned-byte 64) old))
             (let ((new (if (>= old sub) (- old sub) 0)))
               (declare (type (unsigned-byte 64) new))
               (when (= (cas-u64-vector cw 0 old new) old)
                 (return (the fixnum new)))))))))))

(defgeneric space-charge (space))
(defmethod space-charge ((space allocator)) 0)

(defgeneric allocator-tlab-supported-p (allocator))
(defmethod allocator-tlab-supported-p ((allocator allocator)) nil)
(defgeneric lease-tlab-span (allocator min-bytes target-bytes &optional owner))
(defmethod lease-tlab-span ((allocator allocator) min-bytes target-bytes &optional owner)
  (declare (ignore min-bytes target-bytes owner))
  (error "Allocator does not support TLAB span leasing"))
(defgeneric tlab-publish-object (allocator address bytes))
(defmethod tlab-publish-object ((allocator allocator) address bytes)
  (declare (ignore address bytes))
  (error "Allocator does not support TLAB object publication"))
(defgeneric retire-tlab-span (allocator cursor limit &optional owner))
(defmethod retire-tlab-span ((allocator allocator) cursor limit &optional owner)
  (declare (ignore cursor limit owner))
  (error "Allocator does not support TLAB span retirement"))

(defgeneric allocator-start-p (allocator address))
(defgeneric allocator-start-stride (allocator))
(defmethod allocator-start-stride ((allocator allocator))
  (allocation-quantum (allocator-model allocator)))
(defgeneric containing-object-start (allocator interior-address))
(defgeneric allocator-indexer (allocator))
(defgeneric allocation-capacity (allocator))
(defgeneric admit-allocator (allocator))
(defgeneric reserve (allocator bytes &optional owner))
(defgeneric next-allocated (allocator cursor))
(defgeneric release-object (allocator reference owner))
(defgeneric allocator-reclaimable-p (allocator))
(defmethod allocator-reclaimable-p ((allocator allocator)) nil)
(defgeneric prepare-pool-reservation (allocator address owner))

(defgeneric free-cell-minimum-span (model))
(defgeneric initialize-free-cell (model address next))
(defgeneric free-cell-p (model address))
(defgeneric free-cell-next (model address))

(defgeneric map-allocator-range (allocator start end fn &optional scanned-through))
(defmethod map-allocator-range ((allocator allocator) start end fn &optional scanned-through)
  (let* ((model (allocator-model allocator))
         (base (allocator-base allocator))
         (limit (allocator-limit allocator))
         (cursor (if scanned-through (max base scanned-through) base))
         (progress cursor))
    (loop
      (when (>= cursor limit) (return progress))
      (multiple-value-bind (reference next present) (next-allocated allocator cursor)
        (unless present (return progress))
        (setf cursor next)
        (let* ((addr (reference-address model reference))
               (obj-end (+ addr (object-span model reference))))
          (when (>= addr end) (return progress))
          (when (> obj-end start)
            (funcall fn reference)
            (setf progress (max progress next))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Pluggable Forwarding Storage Protocol
;;; ---------------------------------------------------------------------------
(defclass forwarding-storage () ())
(defgeneric forwarding-lookup (storage reference))
(defgeneric forwarding-try-install (storage reference destination))
(defgeneric forwarding-clear (storage))
(defgeneric forwarding-clear-range (storage base limit))
(defmethod forwarding-clear-range ((s forwarding-storage) base limit)
  (declare (ignore base limit)) s)
(defgeneric forwarding-destructive-p (storage))
(defgeneric forwarding-charge (storage))

;;; ---------------------------------------------------------------------------
;;; 6. Unified Collector & Collector-Plan Protocol (Direct CLOS — Zero Policy Trampolines!)
;;; ---------------------------------------------------------------------------
(defclass collector ()
  ((domain      :type protection-domain :initarg :domain :reader collector-domain)
   (binding-key :type cons :initform (cons nil nil))
   (phase       :type t :initform :idle :reader collector-phase)))

(defmethod owner-failed-p ((owner collector))
  (eq (collector-phase owner) :failed))

(defmethod release-protection ((domain local-domain) (owner collector))
  (require-protection domain owner)
  (unless (member (collector-phase owner) '(:idle :complete))
    (error "Only an untouched or successfully collected domain may release its protection"))
  (setf (domain-owner domain) nil))

(defmethod abandon-protection ((domain local-domain) (owner collector))
  (require-protection domain owner)
  (unless (eq (collector-phase owner) :failed)
    (error "Only a terminal collection failure may abandon its protection"))
  (setf (domain-owner domain) nil))

(defclass precise-collector (collector)
  ((model :type object-model :initarg :model :reader collector-model)))

(defclass collector-stats ()
  ((words :type (simple-array (unsigned-byte 64) (8))
          :initform (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
          :reader %stats-words)))

(define-atomic-counters (%stats-words 8 :read %stat-get :inc %stat-inc :add %stat-add :write %stat-set)
  (stats-minor-count :const +cstat-minors+)
  (stats-major-count :const +cstat-majors+)
  (stats-evacuated   :const +cstat-evacuated+)
  (stats-reclaimed   :const +cstat-reclaimed+))

(defclass collector-plan (precise-collector)
  ((family       :initarg :family       :initform nil :reader plan-family)
   (nursery      :initarg :nursery      :initform nil :reader plan-nursery)
   (mature       :initarg :mature       :initform nil :reader plan-mature)
   (large        :initarg :large        :initform nil :reader plan-large)
   (barriers     :initarg :barriers     :initform nil :reader plan-barriers)
   (coordination :initarg :coordination :initform nil :reader plan-coordination)
   (forwarding   :initarg :forwarding   :initform nil :reader plan-forwarding)
   (conditionals :initarg :conditionals :initform nil :reader plan-conditionals)
   (stats        :type collector-stats  :initarg :stats
                 :initform (make-instance 'collector-stats) :reader plan-stats)))

(defgeneric collector-forwarding (collector))
(defmethod collector-forwarding ((collector collector)) nil)
(defmethod collector-forwarding ((plan collector-plan)) (plan-forwarding plan))

(defgeneric collector-admits-size-p (collector bytes))
(defmethod collector-admits-size-p ((collector collector) bytes)
  (declare (ignore bytes)) nil)
(defmethod collector-admits-size-p ((plan collector-plan) bytes)
  (let ((n (plan-nursery plan)) (m (plan-mature plan)))
    (or (and n (allocation-request-valid-p n bytes))
        (and m (allocation-request-valid-p m bytes)))))

(defgeneric collector-reserve (collector bytes &optional owner))
(defmethod collector-reserve ((collector collector) bytes &optional owner)
  (declare (ignore bytes owner))
  (error "Collector does not implement COLLECTOR-RESERVE"))
(defmethod collector-reserve ((plan collector-plan) bytes &optional owner)
  (reserve (or (plan-nursery plan) (plan-mature plan)) bytes owner))

(defgeneric collector-reserve-shared (collector bytes &optional owner))
(defmethod collector-reserve-shared ((collector collector) bytes &optional owner)
  (collector-reserve collector bytes owner))
(defmethod collector-reserve-shared ((plan collector-plan) bytes &optional owner)
  (reserve (plan-mature plan) bytes owner))

(defgeneric collector-format-reference (collector address))
(defmethod collector-format-reference ((collector precise-collector) address)
  (reference-at (collector-model collector) address))

(defgeneric collector-publish-shared (collector value &optional owner))
(defmethod collector-publish-shared ((collector collector) value &optional owner)
  (declare (ignore owner)) value)

(defgeneric collector-make-mutator-context (collector id))
(defmethod collector-make-mutator-context ((collector collector) id)
  (declare (ignore id)) nil)

(defgeneric collector-minor-count (collector))
(defmethod collector-minor-count ((collector collector)) 0)
(defmethod collector-minor-count ((plan collector-plan))
  (stats-minor-count (plan-stats plan)))

(defgeneric collector-major-count (collector))
(defmethod collector-major-count ((collector collector)) 0)
(defmethod collector-major-count ((plan collector-plan))
  (stats-major-count (plan-stats plan)))

(defgeneric collector-contains-start-p (collector address))
(defmethod collector-contains-start-p ((collector collector) address)
  (declare (ignore address)) nil)
(defmethod collector-contains-start-p ((plan collector-plan) address)
  (or (and (plan-nursery plan) (allocator-start-p (plan-nursery plan) address))
      (and (plan-mature plan) (allocator-start-p (plan-mature plan) address))
      (and (plan-large plan) (allocator-start-p (plan-large plan) address))))

(defgeneric collector-live-count (collector))
(defmethod collector-live-count ((collector collector)) 0)
(defmethod collector-live-count ((plan collector-plan))
  (+ (if (plan-nursery plan) (allocated-count (plan-nursery plan)) 0)
     (if (plan-mature plan) (allocated-count (plan-mature plan)) 0)
     (if (plan-large plan) (allocated-count (plan-large plan)) 0)))

(defgeneric collector-charge (collector))
(defmethod collector-charge ((collector collector)) 0)
(defmethod collector-charge ((plan collector-plan))
  (+ (if (plan-nursery plan) (space-charge (plan-nursery plan)) 0)
     (if (plan-mature plan) (space-charge (plan-mature plan)) 0)
     (if (plan-large plan) (space-charge (plan-large plan)) 0)
     (if (plan-forwarding plan) (forwarding-charge (plan-forwarding plan)) 0)))

(defgeneric collector-collect-minor (collector roots &key owner))
(defmethod collector-collect-minor ((collector collector) roots &key owner)
  (declare (ignore owner))
  (with-protection ((collector-domain collector) collector)
    (collect collector roots)))

(defgeneric collector-collect-major (collector roots))
(defmethod collector-collect-major ((collector collector) roots)
  (with-protection ((collector-domain collector) collector)
    (collect-major collector roots)))

(defgeneric collector-refill (collector bytes roots &key owner shared context-roots))
(defmethod collector-refill ((collector collector) bytes roots &key owner shared context-roots)
  (flet ((try-reserve ()
           (if shared
               (collector-reserve-shared collector bytes owner)
               (collector-reserve collector bytes owner))))
    (multiple-value-bind (addr ok) (try-reserve)
      (when ok (return-from collector-refill (values addr t))))
    ;; 1. Owner-local minor collection (only for non-shared allocations with an active owner).
    (when (and owner (not shared) (or context-roots roots))
      (collector-collect-minor collector (or context-roots roots) :owner owner)
      (multiple-value-bind (addr ok) (try-reserve)
        (when ok (return-from collector-refill (values addr t)))))
    ;; 2. Global minor collection using full ROOTS (never single-actor context-roots).
    (when roots
      (collector-collect-minor collector roots)
      (multiple-value-bind (addr ok) (try-reserve)
        (when ok (return-from collector-refill (values addr t))))
      ;; 3. Full/major collection if supported.
      (when (major-collection-supported-p collector)
        (collector-collect-major collector roots)
        (multiple-value-bind (addr ok) (try-reserve)
          (when ok (return-from collector-refill (values addr t))))))
    (values nil nil)))

;;; ---------------------------------------------------------------------------
;;; 7. Cold Binding Validation & Collection Lifecycle State Machine
;;; ---------------------------------------------------------------------------
(defgeneric validate-binding (collector)
  (:method-combination progn :most-specific-last)
  (:documentation "Cold lifecycle admission shared by every collector."))
(defmethod validate-binding progn ((collector collector))
  (admit-protection-domain (collector-domain collector))
  (require-stock-cell collector 'phase))
(defmethod validate-binding progn ((collector precise-collector))
  (unless (eq (collector-domain collector) (model-domain (collector-model collector)))
    (error "Collector and object model belong to different domains")))

(defgeneric check-admitted-allocator (collector allocator))
(defmethod check-admitted-allocator ((collector collector) (allocator allocator))
  (let ((domain (collector-domain collector)))
    (unless (and (eq (collector-model collector) (allocator-model allocator))
                 (eq domain (allocator-domain allocator))
                 (member allocator (slot-value domain 'allocators)))
      (error "Allocator is not admitted by this collector's model and domain"))))
(defmethod check-admitted-allocator (collector allocator)
  (declare (ignore collector allocator))
  (error "Allocator is not admitted by this collector's model and domain"))

(defgeneric prepare-collection (collector))
(defgeneric finish-collection (collector))
(defgeneric trace-reference (collector value))
(defgeneric next-pending-object (collector))
(defgeneric abort-collection (collector))
(defmethod abort-collection ((collector collector)) nil)

(defmethod finish-collection :before ((collector collector))
  (begin-collection-mutation collector))

(defun begin-collection-mutation (collector)
  "Mark the first irreversible change of the current collection."
  (case (collector-phase collector)
    (:running (setf (slot-value collector 'phase) :mutating))
    (:mutating nil)
    (t (error "Collection mutation started outside a collection"))))

(defmacro with-collection-phase ((collector previous) &body body)
  (let ((cvar (gensym "COL"))
        (pvar (gensym "PREV"))
        (done (gensym "DONE"))
        (restored (gensym "RESTORED")))
    `(let ((,cvar ,collector)
           (,pvar ,previous)
           (,done nil))
       (setf (slot-value ,cvar 'phase) :running)
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (setf (slot-value ,cvar 'phase) :complete
                    ,done t))
         (unless ,done
           (let ((,restored nil))
             (unwind-protect
                  (unless (eq (collector-phase ,cvar) :mutating)
                    (abort-collection ,cvar)
                    (setf (slot-value ,cvar 'phase) ,pvar
                          ,restored t))
               (unless ,restored
                 (setf (slot-value ,cvar 'phase) :failed)))))))))

(defun call-in-collection-phase (collector thunk)
  "Execute THUNK inside a valid :RUNNING collection phase if COLLECTOR is not already active."
  (let ((cur (collector-phase collector)))
    (cond ((member cur '(:running :mutating)) (funcall thunk))
          ((member cur '(:idle :complete))
           (with-collection-phase (collector cur) (funcall thunk)))
          (t (error "Collector is in terminal failed state")))))

(defun run-collection (collector roots body)
  "Common whole-invocation boundary for fixed named family operations (zero closure consing)."
  (require-protection (collector-domain collector) collector)
  (let ((previous (collector-phase collector)))
    (unless (member previous '(:idle :complete))
      (error "Collector is active or failed"))
    (with-collection-phase (collector previous)
      (funcall body collector roots)
      (values))))

(defgeneric major-collection-supported-p (collector))
(defmethod major-collection-supported-p ((collector collector)) t)

(defgeneric collect-body (collector roots))
(defgeneric collect-major-body (collector roots))
(defmethod collect-major-body ((collector collector) roots)
  (collect-body collector roots))

(defun collect (collector roots)
  (run-collection collector roots #'collect-body))

(defun collect-major (collector roots)
  (unless (major-collection-supported-p collector)
    (error "This collector family has no major collection"))
  (run-collection collector roots #'collect-major-body))

(defun evacuate-object (model value target collector &optional forwarding)
  "Copy, forward and rebuild one evacuation via FORWARDING-STORAGE."
  (when collector (begin-collection-mutation collector))
  (copy-object model value target)
  (let ((fwd (or forwarding (and collector (collector-forwarding collector)))))
    (if fwd
        (multiple-value-bind (winner won) (forwarding-try-install fwd value target)
          (declare (ignore won))
          (rebuild-reference model value winner))
        (progn
          (install-forwarding model value target)
          (rebuild-reference model value target)))))

(defun %trace-location (collector owner location)
  (let* ((old (load-reference owner location))
         (new (trace-reference collector old)))
    (unless (eql old new)
      (begin-collection-mutation collector)
      (store-reference owner location new))
    new))

(defun drain-pending (collector)
  (let ((model (collector-model collector)))
    (flet ((visit-loc (location)
             (%trace-location collector model location)))
      (declare (dynamic-extent #'visit-loc))
      (loop
        (multiple-value-bind (object present) (next-pending-object collector)
          (unless present (return))
          (map-object-references model object #'visit-loc))))))

(defmethod collect-body ((collector precise-collector) roots)
  (prepare-collection collector)
  (flet ((visit-root (owner location)
           (%trace-location collector owner location)))
    (declare (dynamic-extent #'visit-root))
    (map-root-references roots #'visit-root))
  (drain-pending collector)
  (finish-collection collector))
