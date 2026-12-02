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
   #:healing-read-barrier #:healing-barrier-space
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
   #:register-satb-buffer #:worker-enter #:worker-leave #:work-terminated-p))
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

;;; Separate READ-BARRIER root class (not a WRITE-BARRIER).
(defclass read-barrier ()
  ((allocator :type allocator :initarg :allocator :reader barrier-allocator)))

(defgeneric barrier-read (barrier model location)
  (:documentation "Read-barrier load from LOCATION. Concurrent moving barriers heal forwarding idempotently."))
(defmethod barrier-read (barrier (model object-model) location)
  (declare (ignore barrier))
  (load-reference model location))

;;; Healing read barrier for concurrent moving collectors.
(defclass healing-read-barrier (read-barrier)
  ((space :type atomic-memory :initarg :space :reader healing-barrier-space)))

(defun heal-forwarded-word (space model addr word)
  (multiple-value-bind (target pointer) (reference-address model word)
    (declare (ignore target))
    (if pointer
        (multiple-value-bind (forwarded present) (forwarded-address model word)
          (if present
              (let ((healed (rebuild-reference model word forwarded)))
                ;; Best-effort idempotent self-healing CAS.
                (mem-cas-u64 space addr word healed :acq-rel)
                healed)
              word))
        word)))

(defmethod barrier-read ((barrier healing-read-barrier) (model object-model) location)
  (let* ((space (healing-barrier-space barrier))
         (addr (reference-location-address model location))
         (word (mem-atomic-load-u64 space addr :acquire)))
    (heal-forwarded-word space model addr word)))

(defgeneric model-memory-space (model)
  (:documentation "Return the underlying raw MEMORY-SPACE for a raw-memory OBJECT-MODEL, or NIL."))
(defmethod model-memory-space ((model object-model)) nil)

;;; Scoped Protection Domains, Continuing Services & Reader Epochs (DLG-r)
;;; Preallocated fixed-capacity vectors — zero dynamic consing on hot paths!
(defclass epoch-domain ()
  ((epoch :type (unsigned-byte 64) :initform 0 :reader current-epoch)
   (reader-actors :type simple-vector :initarg :reader-actors)
   (reader-epochs :type (simple-array (unsigned-byte 64) (*)) :initarg :reader-epochs)
   (reader-depths :type (simple-array fixnum (*)) :initarg :reader-depths)
   (reader-count :type (and fixnum (integer 0 *)) :initform 0)))

(defclass scoped-protection-domain (protection-domain epoch-domain)
  ((stop-owners :type simple-vector :initarg :stop-owners)
   (stop-scopes :type simple-vector :initarg :stop-scopes)
   (stop-continues :type simple-vector :initarg :stop-continues)
   (stop-count :type (and fixnum (integer 0 *)) :initform 0 :reader domain-active-stop-count)))

(defun make-scoped-protection-domain (&key (max-stops 16) (max-readers 64))
  (unless (and (typep max-stops 'fixnum) (plusp max-stops)
               (typep max-readers 'fixnum) (plusp max-readers))
    (error 'clamsara-error :message "Scoped domain capacities must be positive fixnums"))
  (admit-protection-domain
   (make-instance 'scoped-protection-domain
                  :stop-owners (make-array max-stops :initial-element nil)
                  :stop-scopes (make-array max-stops :initial-element nil)
                  :stop-continues (make-array max-stops :initial-element nil)
                  :reader-actors (make-array max-readers :initial-element nil)
                  :reader-epochs (make-array max-readers :element-type '(unsigned-byte 64) :initial-element 0)
                  :reader-depths (make-array max-readers :element-type 'fixnum :initial-element 0))))

(defun domain-active-stops (domain)
  "Cold inspection helper returning active (owner scope continue-set) tuples."
  (let ((owners (slot-value domain 'stop-owners))
        (scopes (slot-value domain 'stop-scopes))
        (continues (slot-value domain 'stop-continues))
        (result nil))
    (dotimes (i (length owners) (nreverse result))
      (when (svref owners i)
        (push (list (svref owners i) (svref scopes i) (svref continues i)) result)))))

(defun find-stop-slot (domain owner)
  (let ((owners (slot-value domain 'stop-owners)))
    (declare (type simple-vector owners))
    (dotimes (i (length owners) nil)
      (when (eq (svref owners i) owner)
        (return i)))))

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
    owner))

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
  (if (null owner)
      (null (domain-owner domain))
      (not (null (find-stop-slot domain owner)))))

(defun entity-stopped-p (domain entity-id)
  "Return T iff ENTITY-ID is currently paused by an :ALL or (:ENTITIES ...) stop."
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
                       (return-from entity-stopped-p t)))))))))))

(defun require-entity-access (domain entity-id)
  "Verify ENTITY-ID is not currently stopped on DOMAIN."
  (when (entity-stopped-p domain entity-id)
    (error 'protection-contract-error :domain domain
           :message "Entity is currently stopped by an active protection scope"))
  entity-id)

(defun %release-scoped-protection-unchecked (domain owner)
  (let ((slot (find-stop-slot domain owner)))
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

(defmethod release-scoped-protection ((domain scoped-protection-domain) (owner collector))
  (let ((slot (find-stop-slot domain owner)))
    (unless slot
      (error 'protection-contract-error :domain domain
             :message "Owner does not hold an active scoped stop"))
    (unless (member (collector-phase owner) '(:idle :complete))
      (error 'protection-contract-error :domain domain
             :message "Cannot release failed or active collector; use ABANDON-PROTECTION"))
    (%release-scoped-protection-unchecked domain owner)))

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
  (let ((slot (find-stop-slot domain owner)))
    (unless slot
      (error 'protection-contract-error :domain domain :message "Collector holds no active stop"))
    (let ((scope (svref (slot-value domain 'stop-scopes) slot)))
      (setf (svref (slot-value domain 'stop-owners) slot) nil
            (svref (slot-value domain 'stop-scopes) slot) nil
            (svref (slot-value domain 'stop-continues) slot) nil)
      (decf (slot-value domain 'stop-count))
      (when (eq scope :all)
        (setf (domain-owner domain) nil)))))

(defun service-in-continue-set-p (service continue-set)
  (cond ((null continue-set) nil)
        ((listp continue-set) (not (null (member service continue-set :test #'eq))))
        ((vectorp continue-set)
         (dotimes (i (length continue-set) nil)
           (when (eq (aref continue-set i) service) (return t))))
        (t nil)))

(defun domain-continue-service-admitted-p (domain service)
  "Return T iff SERVICE is permitted to progress under all currently active stops."
  (let ((owners (slot-value domain 'stop-owners))
        (continues (slot-value domain 'stop-continues)))
    (declare (type simple-vector owners continues))
    (dotimes (i (length owners) t)
      (when (and (svref owners i)
                 (not (service-in-continue-set-p service (svref continues i))))
        (return nil)))))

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
    (declare (type simple-vector actors) (type (simple-array fixnum (*)) depths))
    (dotimes (i (length actors) nil)
      (when (and (plusp (aref depths i)) (eq (svref actors i) actor))
        (return i)))))

(defmethod enter-epoch ((domain epoch-domain) actor)
  (unless actor
    (error 'protection-contract-error :domain domain :message "Epoch reader actor must be non-NIL"))
  (let ((actors (slot-value domain 'reader-actors))
        (epochs (slot-value domain 'reader-epochs))
        (depths (slot-value domain 'reader-depths))
        (existing (find-reader-slot domain actor)))
    (declare (type simple-vector actors)
             (type (simple-array (unsigned-byte 64) (*)) epochs)
             (type (simple-array fixnum (*)) depths))
    (if existing
        (progn
          (incf (aref depths existing))
          (aref epochs existing))
        (let ((free-slot (dotimes (i (length depths) nil)
                           (when (zerop (aref depths i)) (return i)))))
          (unless free-slot
            (error 'protection-contract-error :domain domain :message "Epoch reader table full"))
          (let ((e (current-epoch domain)))
            (setf (svref actors free-slot) actor
                  (aref epochs free-slot) e
                  (aref depths free-slot) 1)
            (incf (slot-value domain 'reader-count))
            e)))))

(defmethod leave-epoch ((domain epoch-domain) actor)
  (let ((slot (find-reader-slot domain actor)))
    (unless slot
      (error 'protection-contract-error :domain domain :message "Actor is not inside an epoch"))
    (let* ((depths (slot-value domain 'reader-depths))
           (new-depth (1- (aref depths slot))))
      (declare (type (simple-array fixnum (*)) depths) (type fixnum new-depth))
      (setf (aref depths slot) new-depth)
      (when (zerop new-depth)
        (setf (svref (slot-value domain 'reader-actors) slot) nil)
        (decf (slot-value domain 'reader-count)))))
  (values))

(defmethod actor-epoch ((domain epoch-domain) actor)
  (let ((slot (find-reader-slot domain actor)))
    (when slot
      (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value domain 'reader-epochs)) slot))))

(defmethod epoch-quiescent-p ((domain epoch-domain) target-epoch)
  (let ((epochs (slot-value domain 'reader-epochs))
        (depths (slot-value domain 'reader-depths)))
    (declare (type (simple-array (unsigned-byte 64) (*)) epochs)
             (type (simple-array fixnum (*)) depths))
    (dotimes (i (length depths) t)
      (when (and (plusp (aref depths i)) (< (aref epochs i) target-epoch))
        (return nil)))))

(defmethod advance-and-await-epoch ((domain epoch-domain) owner
                                    &key space shootdown-base shootdown-bytes)
  (unless owner
    (error 'protection-contract-error :domain domain
           :message "Epoch advance requires a non-NIL owner"))
  (let ((target (1+ (current-epoch domain))))
    (unless (epoch-quiescent-p domain target)
      (error 'epoch-quiescence-error :domain domain :target-epoch target
             :message "Active readers still hold a prior epoch"))
    (when (or shootdown-base shootdown-bytes)
      (unless (and space shootdown-base shootdown-bytes)
        (error 'protection-contract-error :domain domain
               :message "TLB shootdown requires SPACE, SHOOTDOWN-BASE, and SHOOTDOWN-BYTES"))
      (require-capability space 'tlb-shootdown-capability)
      (shootdown-tlb space shootdown-base shootdown-bytes :scope :all))
    (setf (slot-value domain 'epoch) target)))
