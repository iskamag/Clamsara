(in-package #:clamsara)

;;; Construction is ordinary CLOS. A supervisor deployment closes the selected
;;; classes and methods with Snowgrave; hosted dispatch is not that proof.

(defclass protection-domain ()
  ;; Authority tokens are opaque; lifecycle admission requires a T cell.
  ((owner :type t :initform nil :accessor domain-owner)
   ;; Cold region owners only. Never queried by allocation or tracing.
   (allocators :type list :initform nil)))

(defclass local-domain (protection-domain) ())

(defun admit-protection-domain (domain)
  "Validate cold lifecycle-cell representation on DOMAIN."
  (unless (typep domain 'protection-domain)
    (error "Expected a protection-domain"))
  (require-stock-cell domain 'owner))

(defun make-local-domain ()
  "Single-threaded hosted protection; no native safepoint claim."
  (admit-protection-domain (make-instance 'local-domain)))

(defgeneric acquire-protection (domain owner)
  (:documentation "Stop the domain before returning. OWNER is non-NIL.
Failure must leave the domain protected or restore its previous state."))
(defgeneric release-protection (domain owner)
  (:documentation "Resume a domain whose heap is untouched or successfully
collected. A collector that failed after heap mutation must remain protected
until the host abandons the domain. Native hosts own their release."))
(defgeneric abandon-protection (domain owner)
  (:documentation "Release a domain whose heap is being discarded after a
terminal collection failure. Only a :FAILED collector is abandonable; the heap
must not be used again. Native hosts own their noninterruptible release."))

(defmethod acquire-protection ((domain local-domain) owner)
  (unless (and owner (null (domain-owner domain)))
    (error "Protection domain is already held, or owner is NIL"))
  (setf (domain-owner domain) owner))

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
(defmethod owner-failed-p (owner)
  (declare (ignore owner))
  nil)

(defmacro with-protection ((domain owner) &body body)
  "Acquire protection on DOMAIN for OWNER, execute BODY, and release unless
OWNER transitioned to :FAILED."
  (let ((dvar (gensym "DOMAIN"))
        (ovar (gensym "OWNER")))
    `(let ((,dvar ,domain)
           (,ovar ,owner))
       (acquire-protection ,dvar ,ovar)
       (unwind-protect (progn ,@body)
         (unless (owner-failed-p ,ovar)
           (release-protection ,dvar ,ovar))))))

(defgeneric call-with-protection (domain owner thunk)
  (:documentation "Execute THUNK with protection held on DOMAIN by OWNER."))
(defmethod call-with-protection ((domain protection-domain) owner thunk)
  (with-protection (domain owner)
    (funcall thunk)))

(defgeneric await-domain-grace (domain owner)
  (:documentation "Await an epoch grace period on DOMAIN if epoch-capable, else no-op."))
(defmethod await-domain-grace ((domain protection-domain) owner)
  (declare (ignore owner))
  (values))

(defgeneric as-epoch-domain (domain)
  (:documentation "Return DOMAIN if it is an epoch-capable domain, else NIL."))
(defmethod as-epoch-domain (domain)
  (declare (ignore domain)) nil)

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

(defun require-protection (domain owner)
  (unless (and owner (domain-protection-held-p domain owner))
    (error "The caller does not hold this protection domain")))

(defun require-access (domain owner)
  ;; Mutator allocation is allowed while unheld (or outside conflicting scopes).
  (unless (domain-access-permitted-p domain owner)
    (error "Allocation lacks authority for this protection domain")))

(defgeneric call-with-delegated-protection (domain holder delegate thunk)
  (:documentation "Execute THUNK with protection authority delegated from HOLDER to DELEGATE."))
(defmethod call-with-delegated-protection ((domain protection-domain) holder delegate thunk)
  (declare (ignore domain holder delegate))
  (funcall thunk))
(defmethod call-with-delegated-protection ((domain local-domain) holder delegate thunk)
  (if (and holder delegate (eq (domain-owner domain) holder))
      (progn
        (setf (domain-owner domain) delegate)
        (unwind-protect (funcall thunk)
          (setf (domain-owner domain) holder)))
      (funcall thunk)))

(defclass object-model ()
  ((domain :type protection-domain :initarg :domain :reader model-domain)))

(defgeneric allocation-quantum (model)
  (:documentation "Uniform power-of-two alignment and extent quantum.
Dense bump allocation does not insert unformatted padding objects. Other
allocators own their start geometry and explicit allocation inventory."))
(defgeneric model-covers-extent-p (model base limit)
  (:documentation "Cold proof of readable/writable physical backing for the
entire interval. A protection domain is one physical address namespace."))
(defgeneric reference-address (model value)
  (:documentation "Return canonical address, pointer-p. Valid heap references
denote current object starts; immediates are not conservative candidates."))
(defgeneric reference-target (model value)
  (:documentation "Return (VALUES base-address interior-offset pointer-p).
Ordinary object-start pointers return interior-offset 0; derived/interior pointers
preserve their byte offset relative to base-address."))
(defmethod reference-target ((model object-model) value)
  (multiple-value-bind (addr ptr) (reference-address model value)
    (if ptr (values addr 0 t) (values nil 0 nil))))
(defgeneric reference-color (model value)
  (:documentation "Extract collector-owned inline edge metadata bits from VALUE (0 if uncolored)."))
(defmethod reference-color ((model object-model) value)
  (declare (ignore value)) 0)
(defgeneric with-reference-color (model value color)
  (:documentation "Return VALUE with collector-owned inline edge metadata set to COLOR."))
(defmethod with-reference-color ((model object-model) value color)
  (declare (ignore color)) value)
(defgeneric rebuild-reference (model original address)
  (:documentation "Rebuild ORIGINAL at ADDRESS, preserving its alias flavor."))
(defgeneric reference-at (model address)
  (:documentation "Decode the model's scan reference at a KNOWN object start.
The physical layout must supply its type: a header or a segregated format.
An arbitrary address does not recover a headerless mixed object's type."))
(defgeneric object-span (model reference)
  (:documentation "Positive allocation extent, a multiple of the quantum.
Called before installing forwarding; forwarded source payload need not retain
the old object's layout."))
(defgeneric copy-object (model reference destination)
  (:documentation "Copy exactly the object's physical extent; do not forward it."))
(defgeneric forwarded-address (model reference)
  (:documentation "Return target address, present-p. Address zero is valid."))
(defgeneric install-forwarding (model reference destination)
  (:documentation "Install the first forwarding address in the source format.
This provider may use source storage or explicitly provisioned side storage."))
(defgeneric try-install-forwarding (model reference destination)
  (:documentation "Install a forwarding pointer (atomically on concurrent models).
Returns (VALUES winner-destination won-p). If already forwarded, returns the
existing winning destination and NIL."))
(defmethod try-install-forwarding ((model object-model) reference destination)
  (multiple-value-bind (existing present) (forwarded-address model reference)
    (if present
        (values existing nil)
        (progn
          (install-forwarding model reference destination)
          (values destination t)))))
(defgeneric evacuation-permitted-p (model reference)
  (:documentation "Protected object mobility predicate; NIL pins REFERENCE in place
(e.g., humongous objects, stationary public objects in local blocks, or FFI pins)."))
(defmethod evacuation-permitted-p ((model object-model) reference)
  (declare (ignore reference)) t)

(defgeneric map-object-references (model reference fn)
  (:documentation "Invoke downward lexical closure FN(location) for each strong reference slot in REFERENCE."))
(defgeneric map-root-references (roots fn)
  (:documentation "Invoke downward lexical closure FN(owner location) for each protected strong external root location."))
(defgeneric load-reference (owner location))
(defgeneric store-reference (owner location value))
(defgeneric load-reference-ordered (owner location &optional order)
  (:documentation "Ordered load from LOCATION (default delegates to LOAD-REFERENCE)."))
(defmethod load-reference-ordered (owner location &optional (order :acquire))
  (declare (ignore order))
  (load-reference owner location))
(defgeneric store-reference-ordered (owner location value &optional order)
  (:documentation "Ordered store to LOCATION (default delegates to STORE-REFERENCE)."))
(defmethod store-reference-ordered (owner location value &optional (order :release))
  (declare (ignore order))
  (store-reference owner location value))
(defgeneric cas-reference (owner location expected new &optional order)
  (:documentation "Atomic compare-and-swap at LOCATION returning (VALUES observed won-p)."))
(defmethod cas-reference (owner location expected new &optional (order :acq-rel))
  (declare (ignore order))
  (let ((old (load-reference owner location)))
    (if (eql old expected)
        (progn (store-reference owner location new) (values old t))
        (values old nil))))
(defgeneric location-strength (owner location)
  (:documentation "Reference strength of LOCATION: :STRONG, :WEAK, :EPHEMERON-KEY, :EPHEMERON-VALUE, or :FINALIZER."))
(defmethod location-strength (owner location)
  (declare (ignore owner location)) :strong)
(defgeneric describe-reference-location (owner location)
  (:documentation "Return stable re-addressable descriptor (VALUES container slot-key strength)."))
(defmethod describe-reference-location (owner location)
  (values owner location (location-strength owner location)))
(defgeneric reference-location-address (model location)
  (:documentation "Translate an opaque client pointer location to its physical
byte address in the model's protection domain, for address-based barriers.
Changing a client's location encoding requires this translation to change too."))
(defgeneric field-reference-location (model source-object slot-offset)
  (:documentation "Translate (SOURCE-OBJECT, SLOT-OFFSET) to a physical reference LOCATION for MODEL."))
(defmethod field-reference-location ((model object-model) source-object slot-offset)
  (declare (type fixnum slot-offset))
  (multiple-value-bind (base ptr) (reference-address model source-object)
    (unless ptr (error "FIELD-REFERENCE-LOCATION requires a pointer SOURCE-OBJECT"))
    (+ (the (unsigned-byte 64) base) slot-offset)))
(defgeneric mutator-load-reference (model location)
  (:documentation "The client pointer-read entry. Read barriers specialize this
operation; collectors use LOAD-REFERENCE directly."))
(defmethod mutator-load-reference ((model object-model) location)
  (require-access (model-domain model) nil)
  (load-reference model location))
(defgeneric mutator-store-reference (model location value)
  (:documentation "The client pointer-write entry. Barriers specialize this
operation; collector repairs and representation formatting use STORE-REFERENCE
directly. Raw stores by mutators require their own admitted barrier protocol."))
(defmethod mutator-store-reference ((model object-model) location value)
  (require-access (model-domain model) nil)
  (store-reference model location value))
(defgeneric mutator-store-field (model source-object slot-offset value)
  (:documentation "Object-aware client pointer-write entry passing SOURCE-OBJECT directly
to barriers with BARRIER-NEEDS-SOURCE-OBJECT-P, avoiding backward CONTAINING-OBJECT-START scans."))
(defmethod mutator-store-field ((model object-model) source-object slot-offset value)
  (mutator-store-reference model (field-reference-location model source-object slot-offset) value))
(defgeneric mutator-cas-reference (model location expected new &optional order)
  (:documentation "The client atomic CAS pointer entry honoring write and read barriers."))
(defmethod mutator-cas-reference ((model object-model) location expected new &optional (order :acq-rel))
  (require-access (model-domain model) nil)
  (cas-reference model location expected new order))
(defgeneric mutator-init-store-reference (model location value)
  (:documentation "Mutator initializing store into a newborn object (skips pre-store old-value load)."))
(defmethod mutator-init-store-reference ((model object-model) location value)
  (require-access (model-domain model) nil)
  (store-reference model location value))
(defgeneric mutator-bulk-copy-references (model dst-locations src-locations count)
  (:documentation "Mutator bulk copy of COUNT reference locations from SRC-LOCATIONS to DST-LOCATIONS."))
(defmethod mutator-bulk-copy-references ((model object-model) dst-locations src-locations count)
  (declare (type fixnum count))
  (require-access (model-domain model) nil)
  (dotimes (i count count)
    (let ((val (mutator-load-reference model (aref src-locations i))))
      (mutator-store-reference model (aref dst-locations i) val))))

;;; Unified Reference Participant Protocol (roots, conditionals, DLG-r published roots, directories).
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
(defgeneric retire-region (model base limit)
  (:documentation "Retire representation-owned auxiliary state for a dead
region before allocator reuse. No per-object retirement walk is prescribed."))

;;; These are cold bindings, not a runtime resource graph. Transient facts
;;; can be shared by serialized collectors; persistent facts require one user.
(defclass collection-binding ()
  ((first-user :type (or null cons) :initform nil)
   (shared :type boolean :initform nil)
   (exclusive :type boolean :initform nil)))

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
  (dolist (component components)
    (check-collection-user component collector exclusive))
  (dolist (component components)
    (bind-collection-user component collector exclusive)))

(deftype address () '(unsigned-byte 64))
(deftype address-limit () '(integer 1 #x10000000000000000))

(defun power-of-two-shift (n)
  "Return bit shift for a positive power-of-two fixnum N, or -1 otherwise."
  (declare (type fixnum n))
  (if (power-of-two-p n) (1- (integer-length n)) -1))

(defun exact-stride-index (address base stride)
  "Return the exact fixnum quotient of (- ADDRESS BASE) by STRIDE without rational /."
  (declare (type (integer 0 #x10000000000000000) address base) (type fixnum stride))
  (when (< address base) (error "Address below base"))
  (let ((raw-diff (- address base)))
    (when (> raw-diff most-positive-fixnum) (error "Address offset exceeds fixnum range"))
    (let ((diff raw-diff))
      (declare (type fixnum diff))
      (multiple-value-bind (index remainder) (truncate diff stride)
        (unless (zerop remainder) (error "Unaligned address"))
        index))))

(declaim (inline exact-shift-index))
(defun exact-shift-index (address base shift mask)
  "Fast power-of-two version of EXACT-STRIDE-INDEX using shift and mask."
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 64) address base)
           (type (integer 0 60) shift)
           (type fixnum mask))
  (when (< address base) (error "Address below base"))
  (let ((raw-diff (- address base)))
    (when (> raw-diff most-positive-fixnum) (error "Address offset exceeds fixnum range"))
    (let ((diff raw-diff))
      (declare (type fixnum diff))
      (unless (zerop (logand diff mask)) (error "Unaligned address"))
      (ash diff (- shift)))))

(defclass allocator (collection-binding)
  ((model :type object-model :initarg :model :reader allocator-model)
   (base :type address :initarg :base :reader allocator-base)
   (limit :type address-limit :initarg :limit :reader allocator-limit)
   (requests :type request-language :initarg :requests :reader allocator-requests)
   (count-word :type (simple-array (unsigned-byte 64) (1))
               :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (indexer :type (or null granule-indexer) :initform nil)))

(defun allocator-domain (allocator) (model-domain (allocator-model allocator)))
(defgeneric allocated-count (allocator)
  (:documentation "Current number of live allocations owned by ALLOCATOR."))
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
(defgeneric adjust-allocated-count (allocator delta)
  (:documentation "Atomically adjust ALLOCATOR's allocated object count by DELTA."))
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
(declaim (inline in-allocator-p))
(defun in-allocator-p (allocator address)
  (declare (type (unsigned-byte 64) address))
  (and (<= (allocator-base allocator) address) (< address (allocator-limit allocator))))
(defun allocator-slot-count (allocator stride)
  (exact-stride-index (allocator-limit allocator) (allocator-base allocator) stride))

(defgeneric map-allocator-range (allocator start end fn &optional scanned-through)
  (:documentation "Scan current allocations of ALLOCATOR overlapping [START, END)
whose starts are at or above SCANNED-THROUGH, invoking downward closure FN(ref)
once per object. Returns updated SCANNED-THROUGH address cursor."))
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

;;; Uniform Space Protocol Bridges (MMTk x 10 single-responsibility spaces)
(defgeneric space-contains-p (space address)
  (:documentation "True iff ADDRESS lies within SPACE."))
(defmethod space-contains-p ((space allocator) address)
  (in-allocator-p space address))

(defgeneric space-reserve (space bytes &optional owner)
  (:documentation "Reserve BYTES in SPACE; returns (VALUES address present-p)."))
(defmethod space-reserve ((space allocator) bytes &optional owner)
  (reserve space bytes owner))

(defgeneric space-charge (space)
  (:documentation "Metadata byte footprint owned by SPACE."))
(defmethod space-charge ((space allocator)) 0)

(defgeneric allocator-tlab-supported-p (allocator)
  (:documentation "Cold proof that ALLOCATOR supports contiguous TLAB span leasing."))
(defmethod allocator-tlab-supported-p ((allocator allocator)) nil)

(defgeneric lease-tlab-span (allocator min-bytes target-bytes &optional owner)
  (:documentation "Lease a contiguous aligned span [BASE, LIMIT) of between MIN-BYTES
and TARGET-BYTES bytes for thread-local bump allocation, returning (VALUES base limit present-p).
Does not mark object starts or increment ALLOCATED-COUNT; callers publish objects via
TLAB-PUBLISH-OBJECT and return unused tails via RETIRE-TLAB-SPAN."))
(defmethod lease-tlab-span ((allocator allocator) min-bytes target-bytes &optional owner)
  (declare (ignore min-bytes target-bytes owner))
  (error "Allocator does not support TLAB span leasing"))

(defgeneric tlab-publish-object (allocator address bytes)
  (:documentation "Record a newly carved TLAB object start at ADDRESS of BYTES in ALLOCATOR."))
(defmethod tlab-publish-object ((allocator allocator) address bytes)
  (declare (ignore address bytes))
  (error "Allocator does not support TLAB object publication"))

(defgeneric retire-tlab-span (allocator cursor limit &optional owner)
  (:documentation "Return or seal an unused TLAB tail [CURSOR, LIMIT) back to ALLOCATOR."))
(defmethod retire-tlab-span ((allocator allocator) cursor limit &optional owner)
  (declare (ignore cursor limit owner))
  (error "Allocator does not support TLAB span retirement"))

(defgeneric allocator-start-p (allocator address)
  (:documentation "Exact current-allocation start membership for a known model
address. A recycled extent's interior address is not a start, and freed cells
are absent. Query-only; never mutates inventory or allocation state."))

(defgeneric allocator-start-stride (allocator)
  (:documentation "Uniform byte stride between possible object starts in ALLOCATOR."))
(defmethod allocator-start-stride ((allocator allocator))
  (allocation-quantum (allocator-model allocator)))
(defgeneric containing-object-start (allocator interior-address)
  (:documentation "Locate the enclosing current object start for INTERIOR-ADDRESS in ALLOCATOR.
Returns (VALUES start-address T) or (VALUES 0 NIL). Unifies interior roots, BOT, and source lookup."))
(defgeneric allocator-indexer (allocator)
  (:documentation "Return a cached GRANULE-INDEXER mapping addresses in ALLOCATOR to start-stride indices."))
(defun %build-allocator-indexer (allocator)
  (let ((stride (allocator-start-stride allocator))
        (base (allocator-base allocator))
        (limit (allocator-limit allocator)))
    (if (power-of-two-p stride)
        (make-shift-indexer base limit stride)
        (make-stride-indexer base limit stride))))
(defmethod allocator-indexer ((allocator allocator))
  (or (slot-value allocator 'indexer)
      (setf (slot-value allocator 'indexer) (%build-allocator-indexer allocator))))
(defgeneric allocation-capacity (allocator)
  (:documentation "Upper bound on simultaneous allocations; used only to
provision pending storage. It is not a second allocation inventory."))
(defun allocation-request-valid-p (allocator bytes)
  "Fixed request facade, shared by RESERVE and copy-route admission.
The language's complete membership method must be pure and return T or NIL."
  (valid-request-p (allocator-requests allocator) bytes))

(defun allocation-route-covers-p (source destination)
  "Cold request inclusion; physical/current capacity is proved separately."
  (requests-cover-p (allocator-requests destination) (allocator-requests source)
                    (- (allocator-limit source) (allocator-base source))))
(defgeneric reserve (allocator bytes &optional owner)
  (:documentation "Reserve an extent, returning address, present-p. OOM returns
NIL,NIL before changing allocator state. Initialization is the client's job;
no collection or allocation may intervene before initialization is complete.
A bump allocator succeeds exactly at its cursor when a valid request fits its
remaining bytes, advancing by BYTES. A pool with a free head accepts every
valid request into that one cell. Subtypes must preserve these capacity laws;
hidden count quotas or other OOM policies need a different allocator contract.
An Immix allocator bump-allocates within a free line run, otherwise leases a
fitting block-bounded run. It never silently rounds requests or spans blocks."))
(defgeneric next-allocated (allocator cursor)
  (:documentation "Enumerate the allocator's current allocations, returning
reference,next-cursor,present-p. Start at its base; removing the current object
is permitted. No collector-owned copy of the inventory is required."))
(defgeneric release-object (allocator reference owner)
  (:documentation "Return an unmarked current allocation to this allocator.
Only allocators whose ALLOCATOR-RECLAIMABLE-P proof is T may be swept one
object at a time; batch-reclaiming allocators use their own operation."))
(defgeneric allocator-reclaimable-p (allocator)
  (:documentation "Cold exact-T proof that MARK-SWEEP can reclaim individual
current allocations from ALLOCATOR, either through RELEASE-OBJECT or a
family-specific reclamation operation. Unknown allocators refuse by default."))
(defmethod allocator-reclaimable-p ((allocator allocator)) nil)
(defgeneric prepare-pool-reservation (allocator address owner)
  (:documentation "Prepare a known free cell before unlinking/count publication.
Do not allocate, reenter allocation, change head/count/links or the free-cell representation.
Failure leaves it free; partial side metadata must be safe for a free cell.
Successful initialization must preserve any newborn-state facts established here."))

(defgeneric free-cell-minimum-span (model)
  (:documentation "Minimum bytes touched by the free-cell representation."))
(defgeneric initialize-free-cell (model address next)
  (:documentation "Format an allocator-owned free cell, including its link."))
(defgeneric free-cell-p (model address))
(defgeneric free-cell-next (model address))

(defclass collector ()
  ((domain :type protection-domain :initarg :domain :reader collector-domain)
   ;; Immutable cold identity, without a backpointer retaining this collector
   ;; and its pending arrays through every allocator it has ever used.
   (binding-key :type cons :initform (cons nil nil))
   ;; Lifecycle publication is admitted only for a stock cell of type T:
   ;; :IDLE, :RUNNING (pre-mutation), :MUTATING, :COMPLETE or :FAILED.
   (phase :type t :initform :idle :reader collector-phase)))

(defmethod owner-failed-p ((owner collector))
  (eq (collector-phase owner) :failed))

(defclass precise-collector (collector)
  ((model :type object-model :initarg :model :reader collector-model)))

;;; Shared atomic counter record & lean composable COLLECTOR-PLAN (14 effective slots total).
(defclass collector-stats ()
  ((words :type (simple-array (unsigned-byte 64) (8))
          :initform (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
          :reader %stats-words)))

(defun make-collector-stats ()
  (make-instance 'collector-stats))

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
   (policy       :initarg :policy       :initform nil :reader plan-policy)
   (stats        :type collector-stats  :initarg :stats
                 :initform (make-collector-stats) :reader plan-stats)))

(defgeneric policy-run-minor (policy plan roots owner))
(defmethod policy-run-minor (policy plan roots owner)
  (if owner
      (policy-collect-minor policy plan roots :owner owner)
      (with-protection ((collector-domain plan) plan)
        (collect plan roots))))

(defgeneric policy-run-major (policy plan roots))
(defmethod policy-run-major (policy plan roots)
  (declare (ignore policy))
  (with-protection ((collector-domain plan) plan)
    (collect-major plan roots)))

(defgeneric policy-charge (policy plan))
(defmethod policy-charge (policy plan)
  (declare (ignore policy))
  (+ (if (plan-nursery plan) (space-charge (plan-nursery plan)) 0)
     (if (plan-mature plan) (space-charge (plan-mature plan)) 0)
     (if (plan-large plan) (space-charge (plan-large plan)) 0)
     (if (plan-forwarding plan) (forwarding-charge (plan-forwarding plan)) 0)))

(defgeneric collector-collect-minor (collector roots &key owner)
  (:documentation "Run a minor/local/nursery collection under the collector's protection protocol."))
(defmethod collector-collect-minor ((collector collector) roots &key owner)
  (declare (ignore owner))
  (with-protection ((collector-domain collector) collector)
    (collect collector roots)))
(defmethod collector-collect-minor ((plan collector-plan) roots &key owner)
  (policy-run-minor (plan-policy plan) plan roots owner))

(defgeneric collector-collect-major (collector roots)
  (:documentation "Run a full/major collection under the collector's protection protocol."))
(defmethod collector-collect-major ((collector collector) roots)
  (with-protection ((collector-domain collector) collector)
    (collect-major collector roots)))
(defmethod collector-collect-major ((plan collector-plan) roots)
  (policy-run-major (plan-policy plan) plan roots))

(defgeneric collector-charge (collector)
  (:documentation "Total metadata byte footprint across all spaces and strata of COLLECTOR."))
(defmethod collector-charge ((collector collector)) 0)
(defmethod collector-charge ((plan collector-plan))
  (policy-charge (plan-policy plan) plan))

;;; Pure CLOS Policy Double-Dispatch Protocol on COLLECTOR-PLAN (Zero TYPEP!)
(defgeneric policy-admits-size-p (policy plan bytes))
(defmethod policy-admits-size-p (policy plan bytes)
  (declare (ignore policy))
  (let ((n (plan-nursery plan)) (m (plan-mature plan)))
    (or (and n (allocation-request-valid-p n bytes))
        (and m (allocation-request-valid-p m bytes)))))

(defgeneric policy-reserve (policy plan bytes owner))
(defmethod policy-reserve (policy plan bytes owner)
  (declare (ignore policy))
  (reserve (or (plan-nursery plan) (plan-mature plan)) bytes owner))

(defgeneric policy-reserve-shared (policy plan bytes owner))
(defmethod policy-reserve-shared (policy plan bytes owner)
  (declare (ignore policy))
  (reserve (plan-mature plan) bytes owner))

(defgeneric policy-format-reference (policy plan address))
(defmethod policy-format-reference (policy plan address)
  (declare (ignore policy))
  (reference-at (collector-model plan) address))

(defgeneric policy-publish-shared (policy plan value owner))
(defmethod policy-publish-shared (policy plan value owner)
  (declare (ignore policy plan owner))
  value)

(defgeneric policy-make-mutator-context (policy plan id))
(defmethod policy-make-mutator-context (policy plan id)
  (declare (ignore policy plan id))
  nil)

(defgeneric policy-live-count (policy plan))
(defmethod policy-live-count (policy plan)
  (declare (ignore policy))
  (+ (if (plan-nursery plan) (allocated-count (plan-nursery plan)) 0)
     (if (plan-mature plan) (allocated-count (plan-mature plan)) 0)
     (if (plan-large plan) (allocated-count (plan-large plan)) 0)))

(defgeneric policy-contains-start-p (policy plan address))
(defmethod policy-contains-start-p (policy plan address)
  (declare (ignore policy))
  (or (and (plan-nursery plan) (allocator-start-p (plan-nursery plan) address))
      (and (plan-mature plan) (allocator-start-p (plan-mature plan) address))
      (and (plan-large plan) (allocator-start-p (plan-large plan) address))))

(defgeneric policy-collect-minor (policy plan roots &key owner))
(defgeneric policy-collect-major (policy plan roots))

;;; ---------------------------------------------------------------------------
;;; Pluggable Forwarding Storage Core Protocol (Concept 5)
;;; ---------------------------------------------------------------------------
(defclass forwarding-storage () ())

(defgeneric forwarding-lookup (storage reference)
  (:documentation "Return (VALUES target-address T) if REFERENCE is forwarded, else (VALUES NIL NIL)."))
(defgeneric forwarding-try-install (storage reference destination)
  (:documentation "Atomically install DESTINATION for REFERENCE.
Returns (VALUES winner-destination won-p)."))
(defgeneric forwarding-clear (storage)
  (:documentation "Reset forwarding table after epoch grace / retirement."))
(defgeneric forwarding-clear-range (storage base limit)
  (:documentation "Clear forwarding entries strictly within [BASE, LIMIT) without disturbing concurrent evacuators."))
(defmethod forwarding-clear-range ((s forwarding-storage) base limit)
  (declare (ignore base limit))
  s)
(defgeneric forwarding-destructive-p (storage)
  (:documentation "True iff installing forwarding destroys the source object header."))
(defgeneric forwarding-charge (storage)
  (:documentation "Exact physical memory footprint in bytes of this forwarding storage."))

(defclass in-header-forwarding (forwarding-storage destructive-stratum)
  ((model :type object-model :initarg :model :reader %in-header-model)))

(defun make-in-header-forwarding (model)
  (unless (typep model 'object-model)
    (error "IN-HEADER-FORWARDING requires an OBJECT-MODEL"))
  (make-instance 'in-header-forwarding :model model))

(defmethod forwarding-destructive-p ((s in-header-forwarding)) t)
(defmethod forwarding-charge ((s in-header-forwarding)) 0)
(defmethod forwarding-lookup ((s in-header-forwarding) reference)
  (forwarded-address (%in-header-model s) reference))
(defmethod forwarding-try-install ((s in-header-forwarding) reference destination)
  (try-install-forwarding (%in-header-model s) reference destination))
(defmethod forwarding-clear ((s in-header-forwarding)) s)

(defgeneric collector-forwarding (collector)
  (:documentation "Return the FORWARDING-STORAGE used by moving COLLECTOR, or NIL for non-moving collectors."))
(defmethod collector-forwarding ((collector collector)) nil)
(defmethod collector-forwarding ((plan collector-plan)) (plan-forwarding plan))

(defgeneric collector-admits-size-p (collector bytes)
  (:documentation "True iff COLLECTOR can admit a single allocation of BYTES."))
(defmethod collector-admits-size-p ((collector collector) bytes)
  (declare (ignore bytes))
  nil)

(defgeneric collector-reserve (collector bytes &optional owner)
  (:documentation "Reserve BYTES from COLLECTOR's mutator allocation route. Returns (VALUES address present-p)."))
(defmethod collector-reserve ((collector collector) bytes &optional owner)
  (declare (ignore bytes owner))
  (error "Collector does not implement COLLECTOR-RESERVE"))

(defgeneric collector-reserve-shared (collector bytes &optional owner)
  (:documentation "Reserve BYTES from COLLECTOR's shared/long-lived allocation route.
Defaults to COLLECTOR-RESERVE for collectors without a separate actor-local or nursery route."))
(defmethod collector-reserve-shared ((collector collector) bytes &optional owner)
  (collector-reserve collector bytes owner))

(defgeneric collector-format-reference (collector address)
  (:documentation "Construct a valid mutator-ready reference for a newly allocated object at ADDRESS.
Defaults to (REFERENCE-AT MODEL ADDRESS); colored collectors (e.g. C4) attach their good color."))
(defmethod collector-format-reference ((collector precise-collector) address)
  (reference-at (collector-model collector) address))

(defgeneric collector-publish-shared (collector value &optional owner)
  (:documentation "Ensure VALUE is visible across shared/foreign contexts. Default is a no-op returning VALUE."))
(defmethod collector-publish-shared ((collector collector) value &optional owner)
  (declare (ignore owner))
  value)

(defgeneric collector-minor-count (collector)
  (:documentation "Total minor/local/RC/nursery collection pauses completed by COLLECTOR."))
(defmethod collector-minor-count ((collector collector)) 0)
(defmethod collector-minor-count ((plan collector-plan))
  (stats-minor-count (plan-stats plan)))

(defgeneric collector-major-count (collector)
  (:documentation "Total major/full/backup-trace collections completed by COLLECTOR."))
(defmethod collector-major-count ((collector collector)) 0)
(defmethod collector-major-count ((plan collector-plan))
  (stats-major-count (plan-stats plan)))

(defgeneric collector-make-mutator-context (collector id)
  (:documentation "Register and return a per-mutator context (e.g. Iso actor or Claimore nursery), or NIL."))
(defmethod collector-make-mutator-context ((collector collector) id)
  (declare (ignore id))
  nil)

(defgeneric collector-refill (collector bytes roots &key owner shared context-roots)
  (:documentation "Run collector-specific refill/collection (local/minor then major if supported) and retry
reservation for BYTES. Returns (VALUES address present-p)."))
(defmethod collector-refill ((collector collector) bytes roots &key owner shared context-roots)
  (declare (ignore context-roots))
  (flet ((try-reserve ()
           (if shared
               (collector-reserve-shared collector bytes owner)
               (collector-reserve collector bytes owner))))
    (multiple-value-bind (addr ok) (try-reserve)
      (when ok (return-from collector-refill (values addr t))))
    (when roots
      (let ((domain (collector-domain collector)))
        (with-protection (domain collector)
          (collect collector roots))
        (multiple-value-bind (addr ok) (try-reserve)
          (when ok (return-from collector-refill (values addr t))))
        (when (major-collection-supported-p collector)
          (with-protection (domain collector)
            (collect-major collector roots))
          (multiple-value-bind (addr ok) (try-reserve)
            (when ok (return-from collector-refill (values addr t)))))))
    (values nil nil)))

(defmethod collector-refill ((plan collector-plan) bytes roots &key owner shared context-roots)
  (flet ((try-reserve ()
           (if shared
               (collector-reserve-shared plan bytes owner)
               (collector-reserve plan bytes owner))))
    (multiple-value-bind (addr ok) (try-reserve)
      (when ok (return-from collector-refill (values addr t))))
    ;; Try independent actor-local / nursery scoped collection FIRST (no global STW!)
    (when (and owner (not shared) (or context-roots roots))
      (collector-collect-minor plan (or context-roots roots) :owner owner)
      (multiple-value-bind (addr ok) (try-reserve)
        (when ok (return-from collector-refill (values addr t)))))
    (when roots
      (collector-collect-minor plan roots)
      (multiple-value-bind (addr ok) (try-reserve)
        (when ok (return-from collector-refill (values addr t))))
      (when (major-collection-supported-p plan)
        (collector-collect-major plan roots)
        (multiple-value-bind (addr ok) (try-reserve)
          (when ok (return-from collector-refill (values addr t))))))
    (values nil nil)))

(defgeneric collector-contains-start-p (collector address)
  (:documentation "Exact O(1) membership test: true iff ADDRESS is a current live
object start in any allocator/region owned by COLLECTOR."))
(defmethod collector-contains-start-p ((collector collector) address)
  (declare (ignore address)) nil)

(defgeneric collector-live-count (collector)
  (:documentation "Total current allocated object count across all regions/allocators owned by COLLECTOR."))
(defmethod collector-live-count ((collector collector)) 0)

(defun validate-binding (collector)
  "Cold lifecycle admission shared by every collector."
  (let ((domain (collector-domain collector)))
    (unless (typep domain 'protection-domain) (error "Collector requires a protection domain"))
    (require-stock-cell collector 'phase)
    (require-stock-cell domain 'owner)
    (when (typep collector 'precise-collector)
      (unless (eq domain (model-domain (collector-model collector)))
        (error "Collector and object model belong to different domains")))))

(defun check-admitted-allocator (collector allocator)
  (let ((domain (collector-domain collector)))
    (unless (and (typep allocator 'allocator)
                 (eq (collector-model collector) (allocator-model allocator))
                 (eq domain (allocator-domain allocator))
                 (member allocator (slot-value domain 'allocators)))
      (error "Allocator is not admitted by this collector's model and domain"))))

(defgeneric prepare-collection (collector))
(defgeneric finish-collection (collector))
(defgeneric trace-reference (collector value)
  (:documentation "Return the retained reference. Immediates and references
outside the selected collection domain pass through. Family state proves
first discovery; the shared visitor does not impose marks or forwarding."))
(defgeneric next-pending-object (collector)
  (:documentation "Return a current retained object, present-p, or NIL,NIL."))

(defun begin-collection-mutation (collector)
  "Mark the first irreversible change of the current collection. From here a
failure is terminal because the heap or collector state cannot be replayed."
  (case (collector-phase collector)
    (:running (setf (slot-value collector 'phase) :mutating))
    (:mutating nil)
    (t (error "Collection mutation started outside a collection"))))

(defun call-in-collection-phase (collector thunk)
  "Execute THUNK inside a valid :RUNNING collection phase if COLLECTOR is not already active."
  (let ((cur (collector-phase collector)))
    (if (member cur '(:running :mutating))
        (funcall thunk)
        (let ((done nil))
          (unless (member cur '(:idle :complete))
            (error "Collector is in terminal failed state"))
          (setf (slot-value collector 'phase) :running)
          (unwind-protect
               (multiple-value-prog1 (funcall thunk)
                 (setf (slot-value collector 'phase) :complete
                       done t))
            (unless done
              (if (eq (collector-phase collector) :mutating)
                  (setf (slot-value collector 'phase) :failed)
                  (progn
                    (abort-collection collector)
                    (setf (slot-value collector 'phase) cur)))))))))

(defgeneric abort-collection (collector)
  (:documentation "Restore collector-local state after an error before
BEGIN-COLLECTION-MUTATION. The heap is intact. Implementations must not mutate
the heap and must leave the collector ready for a retry."))
(defmethod abort-collection ((collector collector)) nil)

(defmethod finish-collection :before ((collector collector))
  ;; Reclamation is the shared finish boundary unless tracing already crossed it.
  (begin-collection-mutation collector))

(defun evacuate-object (model value target collector &optional forwarding)
  "Copy, forward and rebuild one evacuation via FORWARDING-STORAGE; this is the
first irreversible change on every copying route. COLLECTOR may be NIL for
lock-free concurrent evacuators (e.g. Iso actor-local or STW-free Claimore)."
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

(defun run-collection (collector roots body)
  "The common whole-invocation boundary for fixed named family operations."
  (require-protection (collector-domain collector) collector)
  (let ((previous (collector-phase collector)))
    (unless (member previous '(:idle :complete))
      (error "Collector is active or failed"))
    (let ((complete nil))
      (setf (slot-value collector 'phase) :running)
      (unwind-protect
           (progn
             (funcall body collector roots)
             (setf (slot-value collector 'phase) :complete
                   complete t)
             (values))
        (unless complete
          (let ((restored nil))
            (unwind-protect
                 (unless (eq (collector-phase collector) :mutating)
                   (abort-collection collector)
                   (setf (slot-value collector 'phase) previous
                         restored t))
              (unless restored
                (setf (slot-value collector 'phase) :failed)))))))))

(defun collect (collector roots)
  "Run the normal family operation under caller-held protection. Success
retains protection. A failure before the first mutation restores the previous
phase and may be retried or released; a failure after mutation poisons the
collector, with no heap rollback."
  (run-collection collector roots #'collect-body))

(defgeneric major-collection-supported-p (collector)
  (:documentation "Cold proof that COLLECT-MAJOR is a defined family operation.
The default is true because the default COLLECT-MAJOR-BODY performs the
family's ordinary collection. A family that only collects minors must refuse
both this proof and COLLECT-MAJOR-BODY."))
(defmethod major-collection-supported-p ((collector collector)) t)

(defun collect-major (collector roots)
  "Run the family's full/major operation under the same lifecycle and owner.
Refusal happens before the lifecycle publishes :RUNNING."
  (unless (major-collection-supported-p collector)
    (error "This collector family has no major collection"))
  (run-collection collector roots #'collect-major-body))

(defgeneric collect-major-body (collector roots)
  (:documentation "Full-collection extension point, invoked only by
the family operation under held protection and phase :RUNNING. COLLECT-MAJOR
selects it explicitly; a full-capable family may select it before minor work.
The default is the family's ordinary collection; a family with a distinct full
operation specializes this method. Families must call
BEGIN-COLLECTION-MUTATION before their first irreversible change."))

(defgeneric collect-body (collector roots)
  (:documentation "Family extension point, called only by COLLECT under held
protection with phase :RUNNING. The complete effective invocation, including
outer qualifiers, must return before COLLECT publishes :COMPLETE. Nontracing
families implement this method without adopting precise-tracing state.
Families must call BEGIN-COLLECTION-MUTATION before their first irreversible
change."))

(defmethod collect-major-body ((collector collector) roots)
  (collect-body collector roots))

(defmethod collect-body ((collector precise-collector) roots)
  (prepare-collection collector)
  (flet ((visit-root (owner location)
           (%trace-location collector owner location)))
    (declare (dynamic-extent #'visit-root))
    (map-root-references roots #'visit-root))
  (drain-pending collector)
  (finish-collection collector))

;;; Pure CLOS policy double-dispatch methods for COLLECTOR-PLAN (defined after all DEFGENERICs).
(defmethod collector-admits-size-p ((plan collector-plan) bytes)
  (policy-admits-size-p (plan-policy plan) plan bytes))
(defmethod collector-reserve ((plan collector-plan) bytes &optional owner)
  (policy-reserve (plan-policy plan) plan bytes owner))
(defmethod collector-reserve-shared ((plan collector-plan) bytes &optional owner)
  (policy-reserve-shared (plan-policy plan) plan bytes owner))
(defmethod collector-format-reference ((plan collector-plan) address)
  (policy-format-reference (plan-policy plan) plan address))
(defmethod collector-publish-shared ((plan collector-plan) value &optional owner)
  (policy-publish-shared (plan-policy plan) plan value owner))
(defmethod collector-make-mutator-context ((plan collector-plan) id)
  (policy-make-mutator-context (plan-policy plan) plan id))
(defmethod collector-live-count ((plan collector-plan))
  (policy-live-count (plan-policy plan) plan))
(defmethod collector-contains-start-p ((plan collector-plan) address)
  (policy-contains-start-p (plan-policy plan) plan address))
(defmethod collect-body ((plan collector-plan) roots)
  (policy-collect-minor (plan-policy plan) plan roots))
(defmethod collect-major-body ((plan collector-plan) roots)
  (policy-collect-major (plan-policy plan) plan roots))

(defmethod release-protection ((domain local-domain) owner)
  (require-protection domain owner)
  (setf (domain-owner domain) nil))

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

(defun validate-extent (model base limit)
  (let ((quantum (allocation-quantum model)))
    (unless (and (power-of-two-p quantum)
                 (typep base 'address) (typep limit 'address-limit)
                 (< base limit)
                 (<= (- limit base) most-positive-fixnum)
                 (zerop (logand base (1- quantum)))
                 (zerop (logand (- limit base) (1- quantum)))
                 (model-covers-extent-p model base limit))
      (error "Invalid allocator extent or model quantum"))))

(defgeneric admit-allocator (allocator)
  (:documentation "Cold authoritative extent/request admission. The allocator
is the owner. Claims last for the domain lifetime; failed formatting retains
its claim. Representation specializations validate before publishing claims."))
(defmethod admit-allocator ((allocator allocator))
  (validate-extent (allocator-model allocator) (allocator-base allocator) (allocator-limit allocator))
  (let ((domain (allocator-domain allocator)))
    (require-access domain nil)
    (unless (and (slot-boundp allocator 'requests)
                 (typep (allocator-requests allocator) 'request-language)
                 (typep (request-maximum (allocator-requests allocator)) 'fixnum)
                 (plusp (request-maximum (allocator-requests allocator)))
                 (eq t (requests-aligned-p (allocator-requests allocator)
                                           (allocation-quantum (allocator-model allocator)))))
      (error "Allocator request language lacks an aligned cold proof"))
    (dolist (other (slot-value domain 'allocators))
      (when (and (< (allocator-base allocator) (allocator-limit other))
                 (< (allocator-base other) (allocator-limit allocator)))
        (error "Allocator regions overlap in one protection domain")))
    (push allocator (slot-value domain 'allocators))
    (setf (slot-value allocator 'indexer) (%build-allocator-indexer allocator)))
  allocator)
