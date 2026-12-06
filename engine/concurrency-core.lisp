(defpackage #:clamsara.concurrency
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.raw-metadata)
  (:export
   #:clamsara-error #:clamsara-error-message
   #:heap-exhausted-error #:heap-exhausted-family #:heap-exhausted-bytes
   #:protection-contract-error #:protection-error-domain
   #:epoch-quiescence-error #:epoch-error-domain #:epoch-error-target
   #:satb-buffer #:make-satb-buffer #:satb-buffer-count #:satb-buffer-capacity
   #:satb-buffer-empty-p #:satb-record #:flush-satb-buffer
   #:barrier-tier #:barrier-fast-spec #:read-barrier #:barrier-read
   #:healing-read-barrier #:healing-barrier-space #:heal-forwarded-slot
   #:model-memory-space #:barrier-cas-reference
   #:mutator-context #:make-mutator-context #:mutator-tlab-cursor #:mutator-tlab-limit
   #:mutator-tlab-chunk-bytes #:mutator-tlab-allocator #:mutator-barrier-buffer
   #:mutator-tlab-bump #:mutator-route-allocator #:format-tlab-filler
   #:retire-tlab #:refill-tlab #:allocate-via-tlab #:distinct-major-collection-p
   #:epoch-domain #:scoped-protection-domain #:make-scoped-protection-domain
   #:domain-active-stop-count #:domain-active-stops
   #:acquire-scoped-protection #:%acquire-scoped-protection #:%acquire-scoped-protection-4
   #:release-scoped-protection #:require-scoped-protection
   #:entity-stopped-p #:require-entity-access
   #:domain-continue-service-admitted-p #:require-continue-service
   #:current-epoch #:enter-epoch #:leave-epoch #:actor-epoch
   #:epoch-quiescent-p #:advance-and-await-epoch
   #:work-packet #:make-work-packet #:work-packet-words #:work-packet-count
   #:work-packet-capacity #:work-packet-push #:work-packet-pop
   #:work-packet-pool #:make-work-packet-pool #:work-packet-pool-full-count
   #:claim-empty-packet #:return-empty-packet #:publish-full-packet #:steal-full-packet
   #:trace-claim-object
   #:termination-coordinator #:make-termination-coordinator #:termination-pool
   #:termination-active-workers #:termination-satb-buffers
   #:register-satb-buffer #:worker-enter #:worker-leave #:work-terminated-p
   #:conditional-registry #:make-conditional-registry #:conditional-nil-word
   #:conditional-weak-policy #:conditional-weak-targets #:conditional-weak-active #:conditional-weak-count
   #:conditional-eph-keys #:conditional-eph-vals #:conditional-eph-active #:conditional-eph-count
   #:conditional-fin-targets #:conditional-fin-tags #:conditional-fin-support #:conditional-fin-active #:conditional-fin-count
   #:conditional-pending-targets #:conditional-pending-tags #:conditional-pending-support #:conditional-pending-count
   #:register-weak-cell #:weak-cell-value #:unregister-weak-cell
   #:register-ephemeron #:ephemeron-entry #:unregister-ephemeron
   #:register-finalizer #:pending-finalizer-count #:queue-pending-finalizer #:pop-pending-finalizer
   #:collector-word-live-p #:collector-mark-word #:collector-drain-mark-work
   #:resolve-conditionals #:resolve-conditionals-for-collector #:conditionals-repair-forwarded))
(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Core Concurrency Substrate (Conditions, Tiered Read/Write Barriers, Scoped
;;; Protection Domains & Reader Epochs) — Zero dependency on legacy collectors!
;;; ---------------------------------------------------------------------------

;;; Conditions
(define-condition clamsara-error (error)
  ((message :initarg :message :initform "Clamsara contract error" :reader clamsara-error-message))
  (:report (lambda (c stream) (write-string (clamsara-error-message c) stream))))

(define-condition heap-exhausted-error (clamsara-error)
  ((family :initarg :family :reader heap-exhausted-family)
   (bytes :initarg :bytes :reader heap-exhausted-bytes))
  (:report "Heap exhausted"))

(define-condition protection-contract-error (clamsara-error)
  ((domain :initarg :domain :reader protection-error-domain)))

(define-condition epoch-quiescence-error (clamsara-error)
  ((domain :initarg :domain :reader epoch-error-domain)
   (target-epoch :initarg :target-epoch :reader epoch-error-target)))

;;; Tiered Barriers (Tier 0 hardware, Tier 1 inline, Tier 2 slow hooks)
(defgeneric barrier-tier (barrier)
  (:documentation "Return :HARDWARE (Tier 0), :INLINE (Tier 1), or :SLOW-HOOK (Tier 2)."))
(defmethod barrier-tier ((barrier write-barrier)) :slow-hook)

(defgeneric barrier-fast-spec (barrier)
  (:documentation "Cold declarative specification for compiler inline fast-path emission."))
(defmethod barrier-fast-spec ((barrier write-barrier)) '(:kind :slow-hook))

;;; Healing read barrier specializing the unified CLAMSARA:READ-BARRIER protocol.
(defclass healing-read-barrier (read-barrier)
  ((space :type atomic-memory :initarg :space :reader healing-barrier-space)
   (forwarding :type (or null forwarding-storage) :initarg :forwarding :initform nil
               :reader healing-barrier-forwarding)))

(defun heal-forwarded-word (space model addr word &optional forwarding)
  (multiple-value-bind (target pointer) (reference-address model word)
    (declare (ignore target))
    (if pointer
        (multiple-value-bind (forwarded present)
            (if forwarding
                (forwarding-lookup forwarding word)
                (forwarded-address model word))
          (if present
              (let ((healed (rebuild-reference model word forwarded)))
                ;; Best-effort idempotent self-healing CAS.
                (mem-cas-u64 space addr word healed :acq-rel)
                healed)
              word))
        word)))

(defgeneric heal-forwarded-slot (barrier model location observed)
  (:documentation "Heal a forwarded OBSERVED reference at LOCATION; specialized by collectors
such as Claimore or C4 that maintain edge/RC/color metadata when healing."))

(defmethod heal-forwarded-slot ((barrier healing-read-barrier) (model object-model) location observed)
  (heal-forwarded-word (healing-barrier-space barrier)
                       model
                       (reference-location-address model location)
                       observed
                       (healing-barrier-forwarding barrier)))

(defmethod barrier-post-load-heal ((barrier healing-read-barrier) (model object-model) location raw-value)
  (heal-forwarded-slot barrier model location raw-value))

(defmethod barrier-read ((barrier healing-read-barrier) (model object-model) location)
  (let* ((space (healing-barrier-space barrier))
         (addr (reference-location-address model location))
         (word (mem-atomic-load-u64 space addr :acquire)))
    (heal-forwarded-slot barrier model location word)))

(defgeneric model-memory-space (model)
  (:documentation "Return the underlying raw MEMORY-SPACE for a raw-memory OBJECT-MODEL, or NIL."))
(defmethod model-memory-space ((model object-model)) nil)

(defgeneric mutator-route-allocator (family)
  (:documentation "Primary allocator from which mutator TLABs lease chunks."))
(defgeneric distinct-major-collection-p (family)
  (:documentation "True iff COLLECT-MAJOR-BODY performs a distinct escalation beyond COLLECT-BODY."))
(defmethod distinct-major-collection-p ((family collector)) nil)

;;; Scoped Protection Domains, Continuing Services & Reader Epochs (DLG-r)
;;; Preallocated fixed-capacity vectors — zero dynamic consing on hot paths!
(defconstant +epoch-slot-claiming+ #x3fffffff)

(defun %atomic-inc-u64 (words idx)
  (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
  (loop
    (let* ((old (aref words idx))
           (new (the (unsigned-byte 64) (1+ old))))
      (when (= (cas-u64-vector words idx old new) old)
        (return new)))))

(defun %atomic-dec-u64 (words idx)
  (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
  (loop
    (let ((old (aref words idx)))
      (when (zerop old)
        (return nil))
      (let ((new (the (unsigned-byte 64) (1- old))))
        (when (= (cas-u64-vector words idx old new) old)
          (return new))))))

(defun %u64-spin-lock (words idx)
  (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
  (loop
    (when (and (zerop (aref words idx))
               (= 0 (cas-u64-vector words idx 0 1)))
      (memory-fence-primitive :acquire)
      (return))))

(defun %u64-spin-unlock (words idx)
  (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
  (memory-fence-primitive :release)
  (cas-u64-vector words idx 1 0)
  (values))

(defclass epoch-domain ()
  ((epoch-words :type (simple-array (unsigned-byte 64) (2)) :initarg :epoch-words
                :initform (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
   (reader-actors :type simple-vector :initarg :reader-actors)
   (reader-epochs :type (simple-array (unsigned-byte 64) (*)) :initarg :reader-epochs)
   (reader-depths :type (simple-array (unsigned-byte 64) (*)) :initarg :reader-depths)))

(defgeneric current-epoch (domain))
(defmethod current-epoch ((domain epoch-domain))
  (let ((val (aref (the (simple-array (unsigned-byte 64) (2)) (slot-value domain 'epoch-words)) 0)))
    (memory-fence-primitive :acquire)
    val))

(defclass scoped-protection-domain (protection-domain epoch-domain)
  ((stop-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :stop-lock
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (stop-owners :type simple-vector :initarg :stop-owners)
   (stop-scopes :type simple-vector :initarg :stop-scopes)
   (stop-continues :type simple-vector :initarg :stop-continues)
   (stop-count :type (and fixnum (integer 0 *)) :initform 0 :reader domain-active-stop-count)))

(defun make-scoped-protection-domain (&key (max-stops 16) (max-readers 64))
  (unless (and (typep max-stops 'fixnum) (plusp max-stops)
               (typep max-readers 'fixnum) (plusp max-readers))
    (error 'clamsara-error :message "Scoped domain capacities must be positive fixnums"))
  (admit-protection-domain
   (make-instance 'scoped-protection-domain
                  :epoch-words (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
                  :stop-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                  :stop-owners (make-array max-stops :initial-element nil)
                  :stop-scopes (make-array max-stops :initial-element nil)
                  :stop-continues (make-array max-stops :initial-element nil)
                  :reader-actors (make-array max-readers :initial-element nil)
                  :reader-epochs (make-array max-readers :element-type '(unsigned-byte 64) :initial-element 0)
                  :reader-depths (make-array max-readers :element-type '(unsigned-byte 64) :initial-element 0))))

(defun %find-stop-slot-unlocked (domain owner)
  (let ((owners (slot-value domain 'stop-owners)))
    (declare (type simple-vector owners))
    (dotimes (i (length owners) nil)
      (when (eq (svref owners i) owner)
        (return i)))))

(defun domain-active-stops (domain)
  "Cold inspection helper returning active (owner scope continue-set) tuples."
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (let ((owners (slot-value domain 'stop-owners))
               (scopes (slot-value domain 'stop-scopes))
               (continues (slot-value domain 'stop-continues))
               (result nil))
           (dotimes (i (length owners) (nreverse result))
             (when (svref owners i)
               (push (list (svref owners i) (svref scopes i) (svref continues i)) result))))
      (%u64-spin-unlock lock 0))))

(defun find-stop-slot (domain owner)
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (%find-stop-slot-unlocked domain owner)
      (%u64-spin-unlock lock 0))))

(defun scopes-conflict-p (a b)
  (cond
    ((or (eq a :all) (eq b :all)) t)
    ((and (consp a) (eq (first a) :scope) (consp b) (eq (first b) :scope))
     (eql (second a) (second b)))
    ((and (consp a) (eq (first a) :entities) (consp b) (eq (first b) :entities))
     (let ((va (second a)) (vb (second b)))
       (dotimes (i (length va) nil)
         (let ((id (aref va i)))
           (dotimes (j (length vb))
             (when (eql id (aref vb j))
               (return-from scopes-conflict-p t)))))))
    (t t)))

(defgeneric %acquire-scoped-protection-4 (domain owner scope continue-set))
(defgeneric acquire-scoped-protection (domain owner scope &key continue-set))
(defgeneric release-scoped-protection (domain owner))

(defun %acquire-scoped-protection (domain owner scope)
  (%acquire-scoped-protection-4 domain owner scope nil))

(defmethod %acquire-scoped-protection-4 ((domain scoped-protection-domain) owner scope continue-set)
  (unless owner
    (error 'protection-contract-error :domain domain :message "Protection owner must be non-NIL"))
  (unless (or (eq scope :all)
              (and (consp scope) (eq (first scope) :scope) (consp (rest scope)) (null (cddr scope)))
              (and (consp scope) (eq (first scope) :entities) (consp (rest scope)) (null (cddr scope))
                   (vectorp (second scope))))
    (error 'protection-contract-error :domain domain :message "Invalid stop scope"))
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (let ((owners (slot-value domain 'stop-owners))
               (scopes (slot-value domain 'stop-scopes))
               (continues (slot-value domain 'stop-continues))
               (free-slot nil))
           (declare (type simple-vector owners scopes continues))
           (dotimes (i (length owners))
             (let ((active-owner (svref owners i)))
               (cond
                 (active-owner
                  (when (or (eq active-owner owner)
                            (scopes-conflict-p (svref scopes i) scope))
                    (error 'protection-contract-error :domain domain
                           :message "Stop scope conflicts with active stop")))
                 ((null free-slot)
                  (setf free-slot i)))))
           (unless free-slot
             (error 'protection-contract-error :domain domain :message "Scoped protection stop table full"))
           (setf (svref owners free-slot) owner
                 (svref scopes free-slot) scope
                 (svref continues free-slot) continue-set)
           (incf (slot-value domain 'stop-count))
           (when (eq scope :all)
             (setf (domain-owner domain) owner))
           owner)
      (%u64-spin-unlock lock 0))))

(defmethod acquire-scoped-protection ((domain scoped-protection-domain) owner scope
                                      &key continue-set)
  (%acquire-scoped-protection-4 domain owner scope continue-set))

(defun require-scoped-protection (domain owner)
  "Verify OWNER currently holds an active full or scoped stop on DOMAIN."
  (unless (and owner (find-stop-slot domain owner))
    (error 'protection-contract-error :domain domain
           :message "Caller does not hold an active protection stop"))
  owner)

(defmethod domain-access-permitted-p ((domain scoped-protection-domain) owner)
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (if (null owner)
             (null (domain-owner domain))
             (not (null (%find-stop-slot-unlocked domain owner))))
      (%u64-spin-unlock lock 0))))

(defun entity-stopped-p (domain entity-id)
  "Return T iff ENTITY-ID is currently paused by an :ALL or (:ENTITIES ...) stop."
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (let ((owners (slot-value domain 'stop-owners))
               (scopes (slot-value domain 'stop-scopes)))
           (declare (type simple-vector owners scopes))
           (dotimes (i (length owners) nil)
             (when (svref owners i)
               (let ((scope (svref scopes i)))
                 (cond ((eq scope :all) (return t))
                       ((and (consp scope) (eq (first scope) :entities))
                        (let ((ids (second scope)))
                          (dotimes (j (length ids))
                            (when (eql entity-id (aref ids j))
                              (return-from entity-stopped-p t))))))))))
      (%u64-spin-unlock lock 0))))

(defun require-entity-access (domain entity-id)
  "Verify ENTITY-ID is not currently stopped on DOMAIN."
  (when (entity-stopped-p domain entity-id)
    (error 'protection-contract-error :domain domain
           :message "Entity is currently stopped by an active protection scope"))
  entity-id)

(defun %release-scoped-protection-locked (domain owner)
  (let ((slot (%find-stop-slot-unlocked domain owner)))
    (unless slot
      (error 'protection-contract-error :domain domain
             :message "Owner does not hold an active scoped stop"))
    (let ((scope (svref (slot-value domain 'stop-scopes) slot)))
      (setf (svref (slot-value domain 'stop-owners) slot) nil
            (svref (slot-value domain 'stop-scopes) slot) nil
            (svref (slot-value domain 'stop-continues) slot) nil)
      (decf (slot-value domain 'stop-count))
      (when (eq scope :all)
        (setf (domain-owner domain) nil)))
    :released))

(defun %release-scoped-protection-unchecked (domain owner)
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (%release-scoped-protection-locked domain owner)
      (%u64-spin-unlock lock 0))))

(defmethod release-scoped-protection ((domain scoped-protection-domain) (owner collector))
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (let ((slot (%find-stop-slot-unlocked domain owner)))
           (unless slot
             (error 'protection-contract-error :domain domain
                    :message "Owner does not hold an active scoped stop"))
           (unless (member (collector-phase owner) '(:idle :complete))
             (error 'protection-contract-error :domain domain
                    :message "Cannot release failed or active collector; use ABANDON-PROTECTION"))
           (%release-scoped-protection-locked domain owner))
      (%u64-spin-unlock lock 0))))

(defmethod release-scoped-protection ((domain scoped-protection-domain) owner)
  (%release-scoped-protection-unchecked domain owner))

(defmethod acquire-protection ((domain scoped-protection-domain) owner)
  (%acquire-scoped-protection-4 domain owner :all nil))
(defmethod release-protection ((domain scoped-protection-domain) owner)
  (release-scoped-protection domain owner))
(defmethod abandon-protection ((domain scoped-protection-domain) (owner collector))
  (unless (eq (collector-phase owner) :failed)
    (error 'protection-contract-error :domain domain
           :message "Only a :FAILED collector may abandon protection"))
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (let ((slot (%find-stop-slot-unlocked domain owner)))
           (unless slot
             (error 'protection-contract-error :domain domain :message "Collector holds no active stop"))
           (let ((scope (svref (slot-value domain 'stop-scopes) slot)))
             (setf (svref (slot-value domain 'stop-owners) slot) nil
                   (svref (slot-value domain 'stop-scopes) slot) nil
                   (svref (slot-value domain 'stop-continues) slot) nil)
             (decf (slot-value domain 'stop-count))
             (when (eq scope :all)
               (setf (domain-owner domain) nil))))
      (%u64-spin-unlock lock 0))))

(defun service-in-continue-set-p (service continue-set)
  (cond ((null continue-set) nil)
        ((listp continue-set) (not (null (member service continue-set :test #'eq))))
        ((vectorp continue-set)
         (dotimes (i (length continue-set) nil)
           (when (eq (aref continue-set i) service) (return t))))
        (t nil)))

(defun domain-continue-service-admitted-p (domain service)
  "Return T iff SERVICE is permitted to progress under all currently active stops."
  (let ((lock (slot-value domain 'stop-lock)))
    (%u64-spin-lock lock 0)
    (unwind-protect
         (let ((owners (slot-value domain 'stop-owners))
               (continues (slot-value domain 'stop-continues)))
           (declare (type simple-vector owners continues))
           (dotimes (i (length owners) t)
             (when (and (svref owners i)
                        (not (service-in-continue-set-p service (svref continues i))))
               (return nil))))
      (%u64-spin-unlock lock 0))))

(defun require-continue-service (domain service)
  (unless (domain-continue-service-admitted-p domain service)
    (error 'protection-contract-error :domain domain
           :message "Service is not in the active stop continue-set"))
  service)

;;; Reader-quiescence / DLG-r epoch protocol (zero consing, supports nested enter/leave).
(defgeneric enter-epoch (domain actor))
(defgeneric leave-epoch (domain actor))
(defgeneric actor-epoch (domain actor))
(defgeneric epoch-quiescent-p (domain target-epoch))
(defgeneric advance-and-await-epoch (domain owner &key space shootdown-base shootdown-bytes))

(defun find-reader-slot (domain actor)
  (let ((actors (slot-value domain 'reader-actors))
        (depths (slot-value domain 'reader-depths)))
    (declare (type simple-vector actors)
             (type (simple-array (unsigned-byte 64) (*)) depths))
    (dotimes (i (length actors) nil)
      (let ((d (aref depths i)))
        (when (and (plusp d) (/= d +epoch-slot-claiming+) (eq (svref actors i) actor))
          (return i))))))

(defmethod enter-epoch ((domain epoch-domain) actor)
  (unless actor
    (error 'protection-contract-error :domain domain :message "Epoch reader actor must be non-NIL"))
  (let ((actors (slot-value domain 'reader-actors))
        (epochs (slot-value domain 'reader-epochs))
        (depths (slot-value domain 'reader-depths))
        (ewords (slot-value domain 'epoch-words))
        (existing (find-reader-slot domain actor)))
    (declare (type simple-vector actors)
             (type (simple-array (unsigned-byte 64) (*)) epochs depths)
             (type (simple-array (unsigned-byte 64) (2)) ewords))
    (if existing
        (progn
          (%atomic-inc-u64 depths existing)
          (aref epochs existing))
        (let ((claimed (dotimes (i (length depths) nil)
                         (when (and (zerop (aref depths i))
                                    (= 0 (cas-u64-vector depths i 0 +epoch-slot-claiming+)))
                           (return i)))))
          (unless claimed
            (error 'protection-contract-error :domain domain :message "Epoch reader table full"))
          (memory-fence-primitive :seq-cst)
          (let ((e (current-epoch domain)))
            (setf (svref actors claimed) actor
                  (aref epochs claimed) e)
            (memory-fence-primitive :seq-cst)
            (cas-u64-vector depths claimed +epoch-slot-claiming+ 1)
            (%atomic-inc-u64 ewords 1)
            e)))))

(defmethod leave-epoch ((domain epoch-domain) actor)
  (let ((slot (find-reader-slot domain actor)))
    (unless slot
      (error 'protection-contract-error :domain domain :message "Actor is not inside an epoch"))
    (let ((depths (slot-value domain 'reader-depths))
          (actors (slot-value domain 'reader-actors))
          (ewords (slot-value domain 'epoch-words)))
      (declare (type (simple-array (unsigned-byte 64) (*)) depths)
               (type simple-vector actors)
               (type (simple-array (unsigned-byte 64) (2)) ewords))
      (loop
        (let ((cur (aref depths slot)))
          (cond
            ((zerop cur)
             (error 'protection-contract-error :domain domain :message "Actor is not inside an epoch"))
            ((= cur +epoch-slot-claiming+)
             nil)
            ((= cur 1)
             (when (= cur (cas-u64-vector depths slot 1 +epoch-slot-claiming+))
               (setf (svref actors slot) nil)
               (memory-fence-primitive :seq-cst)
               (cas-u64-vector depths slot +epoch-slot-claiming+ 0)
               (%atomic-dec-u64 ewords 1)
               (return)))
            (t
             (when (= cur (cas-u64-vector depths slot cur (the (unsigned-byte 64) (1- cur))))
               (return))))))))
  (values))

(defmethod actor-epoch ((domain epoch-domain) actor)
  (let ((slot (find-reader-slot domain actor)))
    (when slot
      (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value domain 'reader-epochs)) slot))))

(defmethod epoch-quiescent-p ((domain epoch-domain) target-epoch)
  (memory-fence-primitive :seq-cst)
  (let ((epochs (slot-value domain 'reader-epochs))
        (depths (slot-value domain 'reader-depths)))
    (declare (type (simple-array (unsigned-byte 64) (*)) epochs depths))
    (dotimes (i (length depths) t)
      (let ((d (aref depths i)))
        (memory-fence-primitive :acquire)
        (when (or (= d +epoch-slot-claiming+)
                  (and (plusp d) (< (aref epochs i) target-epoch)))
          (return nil))))))

(defmethod advance-and-await-epoch ((domain epoch-domain) owner
                                    &key space shootdown-base shootdown-bytes)
  (unless owner
    (error 'protection-contract-error :domain domain
           :message "Epoch advance requires a non-NIL owner"))
  (when (or shootdown-base shootdown-bytes)
    (unless (and space shootdown-base shootdown-bytes)
      (error 'protection-contract-error :domain domain
             :message "TLB shootdown requires SPACE, SHOOTDOWN-BASE, and SHOOTDOWN-BYTES"))
    (require-capability space 'tlb-shootdown-capability))
  ;; Monotonically publish TARGET first so no concurrent ENTER-EPOCH can enter CUR after
  ;; quiescence verification begins. Never roll ewords[0] back: rolling back breaks epoch
  ;; monotonicity, creates ABA with readers that observed TARGET, and starves drainage!
  (let ((ewords (slot-value domain 'epoch-words)))
    (declare (type (simple-array (unsigned-byte 64) (2)) ewords))
    (loop
      (let* ((cur (aref ewords 0))
             (target (the (unsigned-byte 64) (1+ cur))))
        (when (= cur (cas-u64-vector ewords 0 cur target))
          (memory-fence-primitive :seq-cst)
          (unless (epoch-quiescent-p domain target)
            (error 'epoch-quiescence-error :domain domain :target-epoch target
                   :message "Active readers still hold a prior epoch"))
          (when (or shootdown-base shootdown-bytes)
            (shootdown-tlb space shootdown-base shootdown-bytes :scope :all))
          (return target))))))

;;; ---------------------------------------------------------------------------
;;; SATB / Pre-Write Mutator Barrier Buffer (raw 64-bit words, thread-safe ring)
;;;   state[0] = micro-lock (0/1), state[1] = count, state[2] = active flushers,
;;;   state[3] = monotonic activity-seq (observed by WORK-TERMINATED-P!),
;;;   state[4] = ring head, state[5] = ring tail.
;;; ---------------------------------------------------------------------------
(defclass satb-buffer ()
  ((words :type (simple-array (unsigned-byte 64) (*)) :initarg :words)
   (state :type (simple-array (unsigned-byte 64) (6)) :initarg :state)))

(defun make-satb-buffer (&optional (capacity 256))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "SATB buffer capacity must be a positive fixnum"))
  (make-instance 'satb-buffer
                 :words (make-array capacity :element-type '(unsigned-byte 64)
                                    :initial-element 0)
                 :state (make-array 6 :element-type '(unsigned-byte 64)
                                    :initial-element 0)))

(defun satb-buffer-count (buffer)
  (memory-fence-primitive :acquire)
  (aref (the (simple-array (unsigned-byte 64) (6)) (slot-value buffer 'state)) 1))

(defun satb-buffer-seq (buffer)
  (memory-fence-primitive :acquire)
  (aref (the (simple-array (unsigned-byte 64) (6)) (slot-value buffer 'state)) 3))

(defun satb-buffer-capacity (buffer)
  (length (the (simple-array (unsigned-byte 64) (*)) (slot-value buffer 'words))))

(defun satb-buffer-empty-p (buffer)
  (let ((st (slot-value buffer 'state)))
    (declare (type (simple-array (unsigned-byte 64) (6)) st))
    (memory-fence-primitive :acquire)
    (let ((empty (and (zerop (aref st 1)) (zerop (aref st 2)))))
      (memory-fence-primitive :acquire)
      empty)))

(defun satb-ensure-space (buffer &optional on-full)
  "Guarantee at least one free slot in BUFFER before a mutator commits a CAS/store."
  (let ((cap (satb-buffer-capacity buffer)))
    (declare (type fixnum cap))
    (when (>= (satb-buffer-count buffer) cap)
      (unless on-full
        (error 'clamsara-error :message "SATB buffer full with no flush callback"))
      (funcall on-full buffer)
      (when (>= (satb-buffer-count buffer) cap)
        (error 'clamsara-error :message "SATB flush callback did not drain buffer")))))

(defun satb-record (buffer word &optional on-full)
  "Atomically record overwritten 64-bit WORD into BUFFER. When full, invokes ON-FULL
(which must drain BUFFER or await space) before storing."
  (declare (type (unsigned-byte 64) word))
  (let* ((words (slot-value buffer 'words))
         (st (slot-value buffer 'state))
         (cap (length words)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (6)) st)
             (type fixnum cap))
    (loop
      (%u64-spin-lock st 0)
      (let ((count (aref st 1))
            (seq-before (aref st 3)))
        (if (< count cap)
            (let* ((tail (aref st 5))
                   (next-tail (if (= (1+ tail) cap) 0 (1+ tail))))
              (setf (aref st 3) (ldb (byte 64 0) (1+ seq-before))
                    (aref words tail) word
                    (aref st 5) next-tail
                    (aref st 1) (1+ count))
              (memory-fence-primitive :seq-cst)
              (%u64-spin-unlock st 0)
              (return word))
            (progn
              (%u64-spin-unlock st 0)
              (unless on-full
                (error 'clamsara-error :message "SATB buffer full with no flush callback"))
              (funcall on-full buffer)
              (memory-fence-primitive :acquire)
              (when (and (>= (aref st 1) cap)
                         (= (aref st 3) seq-before))
                (error 'clamsara-error :message "SATB flush callback did not drain buffer"))))))))

(defun flush-satb-buffer (buffer visitor)
  "Drain all recorded 64-bit words from BUFFER into VISITOR (a function of one u64 word).
Thread-safe with concurrent SATB-RECORD, keeps SATB-BUFFER-EMPTY-P false while flushing is
in progress, and preserves unvisited entries if VISITOR signals an error."
  (let* ((words (slot-value buffer 'words))
         (st (slot-value buffer 'state))
         (cap (length words))
         (done 0))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (6)) st)
             (type fixnum cap done))
    (%atomic-inc-u64 st 2)
    (memory-fence-primitive :seq-cst)
    (unwind-protect
         (let ((to-drain 0))
           (declare (type fixnum to-drain))
           (%u64-spin-lock st 0)
           (setf to-drain (aref st 1))
           (%u64-spin-unlock st 0)
           (dotimes (i to-drain done)
             (let ((word 0) (have nil))
               (declare (type (unsigned-byte 64) word))
               (%u64-spin-lock st 0)
               (let ((count (aref st 1)))
                 (when (plusp count)
                   (let* ((head (aref st 4))
                          (next-head (if (= (1+ head) cap) 0 (1+ head))))
                     (setf word (aref words head)
                           (aref st 4) next-head
                           (aref st 1) (1- count)
                           (aref st 3) (ldb (byte 64 0) (1+ (aref st 3)))
                           have t))))
               (%u64-spin-unlock st 0)
               (unless have (return done))
               (let ((ok nil))
                 (unwind-protect
                      (progn
                        (funcall visitor word)
                        (setf ok t)
                        (incf done))
                   (unless ok
                     ;; Preserve unvisited entry at front of ring when VISITOR unwinds!
                     (%u64-spin-lock st 0)
                     (let ((count (aref st 1)))
                       (when (< count cap)
                         (let* ((head (aref st 4))
                                (prev-head (if (zerop head) (1- cap) (1- head))))
                           (setf (aref words prev-head) word
                                 (aref st 4) prev-head
                                 (aref st 1) (1+ count)
                                 (aref st 3) (ldb (byte 64 0) (1+ (aref st 3)))))))
                     (%u64-spin-unlock st 0)))))))
      (%atomic-dec-u64 st 2))))

;;; ---------------------------------------------------------------------------
;;; Raw (unsigned-byte 64) Lock-Free ABA-Safe Work-Packet Pool & Termination
;;; ---------------------------------------------------------------------------
(defconstant +treiber-empty+ #xffffffff)

(defclass work-packet ()
  ((index :type fixnum :initarg :index :initform -1 :reader work-packet-index)
   (words :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader work-packet-words)
   (count :type fixnum :initform 0 :accessor work-packet-count)))

(defun make-work-packet (&optional (capacity 512) (index -1))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "Work packet capacity must be positive"))
  (make-instance 'work-packet
                 :index index
                 :words (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)))

(defun work-packet-capacity (packet)
  (length (work-packet-words packet)))

(defun work-packet-push (packet word)
  (declare (type work-packet packet) (type (unsigned-byte 64) word))
  (let ((count (work-packet-count packet))
        (words (work-packet-words packet)))
    (declare (type fixnum count) (type (simple-array (unsigned-byte 64) (*)) words))
    (if (< count (length words))
        (progn (setf (aref words count) word
                     (work-packet-count packet) (1+ count))
               t)
        nil)))

(defun work-packet-pop (packet)
  (declare (type work-packet packet))
  (let ((count (work-packet-count packet)))
    (declare (type fixnum count))
    (if (plusp count)
        (let ((idx (1- count)))
          (declare (type fixnum idx))
          (setf (work-packet-count packet) idx)
          (values (aref (work-packet-words packet) idx) t))
        (values 0 nil))))

(defun %treiber-push (heads head-idx next-links pkt-idx)
  "Lock-free ABA-safe 32-bit-version-tagged Treiber stack push."
  (declare (type (simple-array (unsigned-byte 64) (5)) heads)
           (type (simple-array (unsigned-byte 32) (*)) next-links)
           (type fixnum head-idx pkt-idx))
  (loop
    (let* ((old (aref heads head-idx))
           (old-idx (ldb (byte 32 0) old))
           (next-ver (ldb (byte 32 0) (1+ (ldb (byte 32 32) old))))
           (new (the (unsigned-byte 64) (logior (ash next-ver 32) pkt-idx))))
      (setf (aref next-links pkt-idx) old-idx)
      (memory-fence-primitive :release)
      (when (= (cas-u64-vector heads head-idx old new) old)
        (return pkt-idx)))))

(defun %treiber-pop (heads head-idx next-links)
  "Lock-free ABA-safe 32-bit-version-tagged Treiber stack pop."
  (declare (type (simple-array (unsigned-byte 64) (5)) heads)
           (type (simple-array (unsigned-byte 32) (*)) next-links)
           (type fixnum head-idx))
  (loop
    (let* ((old (aref heads head-idx))
           (old-idx (ldb (byte 32 0) old)))
      (when (= old-idx +treiber-empty+)
        (return nil))
      (memory-fence-primitive :acquire)
      (let* ((next-idx (aref next-links old-idx))
             (next-ver (ldb (byte 32 0) (1+ (ldb (byte 32 32) old))))
             (new (the (unsigned-byte 64) (logior (ash next-ver 32) next-idx))))
        (when (= (cas-u64-vector heads head-idx old new) old)
          (return old-idx))))))

(defclass work-packet-pool (pending-storage)
  ((packet-capacity :type (and fixnum (integer 1 *)) :initarg :packet-capacity)
   (total-packets :type (and fixnum (integer 1 *)) :initarg :total-packets)
   (packets :type simple-vector :initarg :packets)
   (next-links :type (simple-array (unsigned-byte 32) (*)) :initarg :next-links)
   (heads :type (simple-array (unsigned-byte 64) (5)) :initarg :heads)
   (local-packet :type (or null work-packet) :initarg :local-packet :initform nil)
   (total-capacity :type (and fixnum (integer 1 *)) :initarg :total-capacity)))

(defun work-packet-pool-full-count (pool)
  (let ((n (aref (the (simple-array (unsigned-byte 64) (5)) (slot-value pool 'heads)) 2)))
    (memory-fence-primitive :acquire)
    n))

(defun make-work-packet-pool (&key (packet-count 16) (packet-capacity 512))
  (unless (and (typep packet-count 'fixnum) (plusp packet-count)
               (typep packet-capacity 'fixnum) (plusp packet-capacity))
    (error 'clamsara-error :message "Work packet pool requires positive packet count and capacity"))
  (let ((packets (make-array packet-count :initial-element nil))
        (next-links (make-array packet-count :element-type '(unsigned-byte 32)
                                :initial-element +treiber-empty+))
        (heads (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0)))
    (setf (aref heads 0) +treiber-empty+
          (aref heads 1) +treiber-empty+
          (aref heads 2) 0
          (aref heads 3) 0
          (aref heads 4) 0)
    (dotimes (i packet-count)
      (setf (svref packets i) (make-work-packet packet-capacity i)))
    (dotimes (i (1- packet-count))
      (%treiber-push heads 0 next-links i)
      (%atomic-inc-u64 heads 3))
    (make-instance 'work-packet-pool
                   :packet-capacity packet-capacity
                   :total-packets packet-count
                   :packets packets
                   :next-links next-links
                   :heads heads
                   :local-packet (svref packets (1- packet-count))
                   :total-capacity (* packet-count packet-capacity))))

(defun %work-packet-pool-index (pool packet)
  (let ((idx (work-packet-index packet))
        (packets (slot-value pool 'packets)))
    (declare (type fixnum idx) (type simple-vector packets))
    (unless (and (>= idx 0) (< idx (length packets)) (eq (svref packets idx) packet))
      (error 'clamsara-error :message "Work packet does not belong to this WORK-PACKET-POOL"))
    idx))

(defun claim-empty-packet (pool)
  "Lock-free ABA-safe claim of an empty WORK-PACKET from POOL."
  (let* ((heads (slot-value pool 'heads))
         (idx (%treiber-pop heads 0 (slot-value pool 'next-links))))
    (when idx
      (%atomic-dec-u64 heads 3)
      (let ((pkt (the work-packet (svref (the simple-vector (slot-value pool 'packets)) idx))))
        (setf (work-packet-count pkt) 0)
        pkt))))

(defun return-empty-packet (pool packet)
  "Lock-free ABA-safe return of an empty WORK-PACKET to POOL."
  (unless (typep packet 'work-packet)
    (error 'clamsara-error :message "Expected a WORK-PACKET"))
  (let ((idx (%work-packet-pool-index pool packet))
        (heads (slot-value pool 'heads)))
    (setf (work-packet-count packet) 0)
    (%atomic-inc-u64 heads 3)
    (%treiber-push heads 0 (slot-value pool 'next-links) idx))
  (values))

(defun publish-full-packet (pool packet)
  "Lock-free ABA-safe publication of a non-empty WORK-PACKET to POOL."
  (unless (and (typep packet 'work-packet) (plusp (work-packet-count packet)))
    (error 'clamsara-error :message "Cannot publish an empty or non-packet entry"))
  (let ((idx (%work-packet-pool-index pool packet))
        (heads (slot-value pool 'heads)))
    (%atomic-inc-u64 heads 4)
    (%atomic-inc-u64 heads 2)
    (%treiber-push heads 1 (slot-value pool 'next-links) idx))
  (values))

(defun steal-full-packet (pool)
  "Lock-free ABA-safe steal of a full WORK-PACKET from POOL."
  (let* ((heads (slot-value pool 'heads))
         (idx (%treiber-pop heads 1 (slot-value pool 'next-links))))
    (when idx
      (%atomic-dec-u64 heads 2)
      (the work-packet (svref (the simple-vector (slot-value pool 'packets)) idx)))))

;;; PENDING-STORAGE protocol implementation for WORK-PACKET-POOL (raw u64 words only).
(defmethod pending-capacity ((pool work-packet-pool))
  (slot-value pool 'total-capacity))
(defmethod pending-covers-p ((pool work-packet-pool) (allocator allocator))
  (not (null (model-memory-space (allocator-model allocator)))))
(defmethod reset-pending ((pool work-packet-pool))
  (loop for pkt = (steal-full-packet pool) while pkt do (return-empty-packet pool pkt))
  (let ((local (slot-value pool 'local-packet)))
    (if local
        (setf (work-packet-count local) 0)
        (setf (slot-value pool 'local-packet) (claim-empty-packet pool))))
  (values))
(defmethod push-pending ((pool work-packet-pool) reference address)
  (declare (ignore address) (type (unsigned-byte 64) reference))
  (let ((local (or (slot-value pool 'local-packet)
                   (let ((claimed (claim-empty-packet pool)))
                     (when claimed
                       (setf (slot-value pool 'local-packet) claimed))
                     claimed))))
    (unless (and local (work-packet-push (the work-packet local) reference))
      (when local
        (let ((lp (the work-packet local)))
          (when (plusp (work-packet-count lp))
            (publish-full-packet pool lp))))
      (let ((fresh (claim-empty-packet pool)))
        (unless fresh
          (setf (slot-value pool 'local-packet) nil)
          (error 'clamsara-error :message "Work packet pool capacity exhausted"))
        (let ((fp (the work-packet fresh)))
          (setf (slot-value pool 'local-packet) fp)
          (work-packet-push fp reference))))))
(defmethod pop-pending ((pool work-packet-pool))
  (let ((local (slot-value pool 'local-packet)))
    (when local
      (multiple-value-bind (word ok) (work-packet-pop (the work-packet local))
        (when ok (return-from pop-pending (values word t))))))
  (loop
    (let ((stolen (steal-full-packet pool)))
      (unless stolen (return (values nil nil)))
      (let ((sp (the work-packet stolen)))
        (multiple-value-bind (word ok) (work-packet-pop sp)
          (if ok
              (let ((old (slot-value pool 'local-packet)))
                (when old (return-empty-packet pool (the work-packet old)))
                (setf (slot-value pool 'local-packet) sp)
                (return (values word t)))
              (return-empty-packet pool sp)))))))

(defclass termination-coordinator ()
  ((pool :type work-packet-pool :initarg :pool :reader termination-pool)
   (active-word :type (simple-array (unsigned-byte 64) (1)) :initarg :active-word)
   (satb-buffers :type simple-vector :initarg :satb-buffers)
   ;; satb-state[0] = lock, satb-state[1] = registered SATB count
   (satb-state :type (simple-array (unsigned-byte 64) (2)) :initarg :satb-state)))

(defun termination-active-workers (coordinator)
  (memory-fence-primitive :acquire)
  (aref (the (simple-array (unsigned-byte 64) (1)) (slot-value coordinator 'active-word)) 0))

(defun make-termination-coordinator (pool &key (max-satb-buffers 64))
  (unless (and (typep max-satb-buffers 'fixnum) (plusp max-satb-buffers))
    (error 'clamsara-error :message "Termination coordinator SATB capacity must be positive"))
  (make-instance 'termination-coordinator
                 :pool pool
                 :active-word (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                 :satb-buffers (make-array max-satb-buffers :initial-element nil)
                 :satb-state (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)))

(defun termination-satb-buffers (coordinator)
  (let* ((bufs (slot-value coordinator 'satb-buffers))
         (st (slot-value coordinator 'satb-state))
         (n (progn (memory-fence-primitive :acquire) (aref st 1)))
         (result nil))
    (dotimes (i n (nreverse result))
      (push (svref bufs i) result))))

(defun register-satb-buffer (coordinator buffer)
  (let ((bufs (slot-value coordinator 'satb-buffers))
        (st (slot-value coordinator 'satb-state)))
    (declare (type simple-vector bufs)
             (type (simple-array (unsigned-byte 64) (2)) st))
    (%u64-spin-lock st 0)
    (unwind-protect
         (let ((n (aref st 1)))
           (dotimes (i n)
             (when (eq (svref bufs i) buffer)
               (return-from register-satb-buffer buffer)))
           (when (= n (length bufs))
             (error 'clamsara-error :message "Termination coordinator SATB registry full"))
           (setf (svref bufs n) buffer)
           (memory-fence-primitive :release)
           (setf (aref st 1) (1+ n))
           buffer)
      (%u64-spin-unlock st 0))))

(defun worker-enter (coordinator)
  "Lock-free atomic worker enter via hardware CAS (bumps activity-epoch for race-free termination)."
  (%atomic-inc-u64 (slot-value (termination-pool coordinator) 'heads) 4)
  (%atomic-inc-u64 (slot-value coordinator 'active-word) 0))

(defun worker-leave (coordinator)
  "Lock-free atomic worker leave via hardware CAS."
  (let ((next (%atomic-dec-u64 (slot-value coordinator 'active-word) 0)))
    (unless next
      (error 'clamsara-error :message "Active worker count underflow"))
    next))

(defun %satb-activity-sum (bufs count)
  (declare (type simple-vector bufs) (type fixnum count))
  (let ((sum 0))
    (declare (type (unsigned-byte 64) sum))
    (dotimes (i count sum)
      (setf sum (ldb (byte 64 0) (+ sum (satb-buffer-seq (the satb-buffer (svref bufs i)))))))))

(defun work-terminated-p (coordinator)
  "Producer-aware lock-free linearizable termination: validates pool activity-epoch, SATB
registry count, AND monotonic SATB activity-seq sum unchanged across checking
active-workers==0, full-count==0, empty full-stack, empty local-packet, and empty SATBs."
  (let* ((pool (termination-pool coordinator))
         (heads (slot-value pool 'heads))
         (bufs (slot-value coordinator 'satb-buffers))
         (satb-st (slot-value coordinator 'satb-state))
         (v1 (aref (the (simple-array (unsigned-byte 64) (5)) heads) 4))
         (n1 (progn (memory-fence-primitive :acquire) (aref satb-st 1)))
         (s1 (%satb-activity-sum bufs n1)))
    (declare (type (simple-array (unsigned-byte 64) (5)) heads)
             (type simple-vector bufs)
             (type (simple-array (unsigned-byte 64) (2)) satb-st))
    (memory-fence-primitive :seq-cst)
    (and (zerop (termination-active-workers coordinator))
         (zerop (work-packet-pool-full-count pool))
         (= +treiber-empty+ (ldb (byte 32 0) (aref heads 1)))
         (let ((local (slot-value pool 'local-packet)))
           (or (null local) (zerop (work-packet-count local))))
         (dotimes (i n1 t)
           (unless (satb-buffer-empty-p (the satb-buffer (svref bufs i)))
             (return nil)))
         (progn
           (memory-fence-primitive :seq-cst)
           (and (= v1 (aref heads 4))
                (= n1 (aref satb-st 1))
                (= s1 (%satb-activity-sum bufs n1)))))))
