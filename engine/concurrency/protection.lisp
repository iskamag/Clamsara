(in-package #:clamsara.concurrency)

;;; Scoped Protection Domains, Continuing Services & Reader-Quiescence Epochs.
;;; Uses CLAMSARA.MEMORY-PROTOCOL atomics/spinlocks exclusively.
;;; Unstopped mutator fast paths take ONE lock-free atomic load (0 spinlocks).

(defconstant +epoch-slot-claiming+ #x3fffffff)
(defconstant +epoch-slot-pinned-idle+ #x40000000)
(defconstant +epoch-slot-max-dynamic+ #x3ffffffe)
(defconstant +epoch-slot-max-pinned+ #x7ffffffe)

(defclass epoch-domain ()
  ((epoch-words :type (simple-array (unsigned-byte 64) (1)) :initarg :epoch-words
                :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (slot-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :slot-lock
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (reader-actors :type simple-vector :initarg :reader-actors)
   (reader-epochs :type (simple-array (unsigned-byte 64) (*)) :initarg :reader-epochs)
   (reader-depths :type (simple-array (unsigned-byte 64) (*)) :initarg :reader-depths)))

(defgeneric current-epoch (domain))
(defmethod current-epoch ((domain epoch-domain))
  (let ((val (aref (the (simple-array (unsigned-byte 64) (1)) (slot-value domain 'epoch-words)) 0)))
    (memory-fence-primitive :acquire)
    val))

(defclass scoped-protection-domain (protection-domain epoch-domain)
  ((stop-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :stop-lock
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (stop-count-word :type (simple-array (unsigned-byte 64) (1)) :initarg :stop-count-word
                    :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (stop-owners :type simple-vector :initarg :stop-owners)
   (stop-scopes :type simple-vector :initarg :stop-scopes)
   (stop-continues :type simple-vector :initarg :stop-continues)))

(defun domain-active-stop-count (domain)
  (let ((val (aref (the (simple-array (unsigned-byte 64) (1)) (slot-value domain 'stop-count-word)) 0)))
    (memory-fence-primitive :acquire)
    val))

(defun make-scoped-protection-domain (&key (max-stops 16) (max-readers 64)
                                           (class 'scoped-protection-domain))
  (unless (and (typep max-stops 'fixnum) (plusp max-stops)
               (typep max-readers 'fixnum) (plusp max-readers))
    (error 'clamsara-error :message "Scoped domain capacities must be positive fixnums"))
  (admit-protection-domain
   (make-instance class
                  :epoch-words (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                  :slot-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                  :stop-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                  :stop-count-word (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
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
      (when (eq (svref owners i) owner) (return i)))))

(defun domain-active-stops (domain)
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (let ((owners (slot-value domain 'stop-owners))
               (scopes (slot-value domain 'stop-scopes))
               (continues (slot-value domain 'stop-continues))
               (result nil))
           (dotimes (i (length owners) (nreverse result))
             (when (svref owners i)
               (push (list (svref owners i) (svref scopes i) (svref continues i)) result))))
      (spin-unlock-u64 lock 0))))

(defun find-stop-slot (domain owner)
  (when (zerop (domain-active-stop-count domain)) (return-from find-stop-slot nil))
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect (%find-stop-slot-unlocked domain owner)
      (spin-unlock-u64 lock 0))))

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
             (when (eql id (aref vb j)) (return-from scopes-conflict-p t)))))))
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
    (spin-lock-u64 lock 0)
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
                  (when (or (eq active-owner owner) (scopes-conflict-p (svref scopes i) scope))
                    (error 'protection-contract-error :domain domain
                           :message "Stop scope conflicts with active stop")))
                 ((null free-slot) (setf free-slot i)))))
           (unless free-slot
             (error 'protection-contract-error :domain domain :message "Scoped protection stop table full"))
           (setf (svref owners free-slot) owner
                 (svref scopes free-slot) scope
                 (svref continues free-slot) continue-set)
           (when (eq scope :all) (setf (domain-owner domain) owner))
           (memory-fence-primitive :release)
           (atomic-inc-u64 (slot-value domain 'stop-count-word) 0)
           owner)
      (spin-unlock-u64 lock 0))))

(defmethod acquire-scoped-protection ((domain scoped-protection-domain) owner scope &key continue-set)
  (%acquire-scoped-protection-4 domain owner scope continue-set))

(defun require-scoped-protection (domain owner)
  (unless (and owner (find-stop-slot domain owner))
    (error 'protection-contract-error :domain domain
           :message "Caller does not hold an active protection stop"))
  owner)

(defmethod domain-access-permitted-p ((domain scoped-protection-domain) owner)
  (when (zerop (domain-active-stop-count domain))
    (return-from domain-access-permitted-p (null owner)))
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (if (null owner)
             (null (domain-owner domain))
             (not (null (%find-stop-slot-unlocked domain owner))))
      (spin-unlock-u64 lock 0))))

(defun entity-stopped-p (domain entity-id)
  (when (zerop (domain-active-stop-count domain))
    (return-from entity-stopped-p nil))
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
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
      (spin-unlock-u64 lock 0))))

(defun require-entity-access (domain entity-id)
  (when (entity-stopped-p domain entity-id)
    (error 'protection-contract-error :domain domain
           :message "Entity is currently stopped by an active protection scope"))
  entity-id)

(defun %release-stop-unlocked (domain owner check-collector-phase-p)
  (let ((slot (%find-stop-slot-unlocked domain owner)))
    (unless slot
      (error 'protection-contract-error :domain domain
             :message "Owner does not hold an active scoped stop"))
    (when (and check-collector-phase-p (not (member (collector-phase owner) '(:idle :complete))))
      (error 'protection-contract-error :domain domain
             :message "Cannot release failed or active collector; use ABANDON-PROTECTION"))
    (let ((scope (svref (slot-value domain 'stop-scopes) slot)))
      (setf (svref (slot-value domain 'stop-owners) slot) nil
            (svref (slot-value domain 'stop-scopes) slot) nil
            (svref (slot-value domain 'stop-continues) slot) nil)
      (when (eq scope :all) (setf (domain-owner domain) nil))
      (memory-fence-primitive :release)
      (atomic-dec-u64 (slot-value domain 'stop-count-word) 0))
    :released))

(defmethod release-scoped-protection ((domain scoped-protection-domain) (owner collector))
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect (%release-stop-unlocked domain owner t) (spin-unlock-u64 lock 0))))

(defmethod release-scoped-protection ((domain scoped-protection-domain) owner)
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect (%release-stop-unlocked domain owner nil) (spin-unlock-u64 lock 0))))

(defmethod acquire-protection ((domain scoped-protection-domain) owner)
  (%acquire-scoped-protection-4 domain owner :all nil))
(defmethod release-protection ((domain scoped-protection-domain) owner)
  (release-scoped-protection domain owner))
(defmethod abandon-protection ((domain scoped-protection-domain) (owner collector))
  (unless (eq (collector-phase owner) :failed)
    (error 'protection-contract-error :domain domain
           :message "Only a :FAILED collector may abandon protection"))
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect (%release-stop-unlocked domain owner nil) (spin-unlock-u64 lock 0))))

(defun service-in-continue-set-p (service continue-set)
  (cond ((null continue-set) nil)
        ((listp continue-set) (not (null (member service continue-set :test #'eq))))
        ((vectorp continue-set)
         (dotimes (i (length continue-set) nil)
           (when (eq (aref continue-set i) service) (return t))))
        (t nil)))

(defun domain-continue-service-admitted-p (domain service)
  (when (zerop (domain-active-stop-count domain))
    (return-from domain-continue-service-admitted-p t))
  (let ((lock (slot-value domain 'stop-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (let ((owners (slot-value domain 'stop-owners))
               (continues (slot-value domain 'stop-continues)))
           (declare (type simple-vector owners continues))
           (dotimes (i (length owners) t)
             (when (and (svref owners i)
                        (not (service-in-continue-set-p service (svref continues i))))
               (return nil))))
      (spin-unlock-u64 lock 0))))

(defun require-continue-service (domain service)
  (unless (domain-continue-service-admitted-p domain service)
    (error 'protection-contract-error :domain domain
           :message "Service is not in the active stop continue-set"))
  service)

;;; Reader-Quiescence / DLG-r / C4 Epoch Protocol
(defgeneric enter-epoch (domain actor))
(defgeneric leave-epoch (domain actor))
(defgeneric actor-epoch (domain actor))
(defgeneric acquire-epoch-slot (domain &optional owner))
(defgeneric release-epoch-slot (domain slot))
(defgeneric enter-epoch-slot (domain slot))
(defgeneric leave-epoch-slot (domain slot))
(defgeneric epoch-slot-epoch (domain slot))
(defgeneric advance-epoch (domain owner))
(defgeneric epoch-quiescent-p (domain target-epoch))
(defgeneric advance-and-await-epoch (domain owner &key space shootdown-base shootdown-bytes max-spins))

(defmethod acquire-epoch-slot ((domain epoch-domain) &optional (owner :epoch-slot))
  (unless owner
    (error 'protection-contract-error :domain domain :message "Epoch slot owner must be non-NIL"))
  (let ((depths (slot-value domain 'reader-depths))
        (actors (slot-value domain 'reader-actors)))
    (declare (type (simple-array (unsigned-byte 64) (*)) depths) (type simple-vector actors))
    (dotimes (i (length depths))
      (when (and (zerop (aref depths i))
                 (zerop (cas-u64-vector depths i 0 +epoch-slot-pinned-idle+)))
        (setf (svref actors i) owner)
        (memory-fence-primitive :release)
        (return-from acquire-epoch-slot i)))
    (error 'protection-contract-error :domain domain :message "Epoch reader table full")))

(defmethod release-epoch-slot ((domain epoch-domain) slot)
  (declare (type fixnum slot))
  (let ((depths (slot-value domain 'reader-depths))
        (actors (slot-value domain 'reader-actors)))
    (declare (type (simple-array (unsigned-byte 64) (*)) depths) (type simple-vector actors))
    (unless (and (<= 0 slot) (< slot (length depths)) (= (aref depths slot) +epoch-slot-pinned-idle+))
      (error 'protection-contract-error :domain domain
             :message "Epoch slot must be persistently owned and quiescent before release"))
    (setf (svref actors slot) nil)
    (memory-fence-primitive :release)
    (unless (= +epoch-slot-pinned-idle+ (cas-u64-vector depths slot +epoch-slot-pinned-idle+ 0))
      (error 'protection-contract-error :domain domain :message "Concurrent modification of epoch slot"))
    (values)))

(defmethod enter-epoch-slot ((domain epoch-domain) slot)
  (declare (type fixnum slot))
  (let ((depths (slot-value domain 'reader-depths))
        (epochs (slot-value domain 'reader-epochs)))
    (declare (type (simple-array (unsigned-byte 64) (*)) depths epochs))
    (let ((cur (aref depths slot)))
      (declare (type (unsigned-byte 64) cur))
      (cond
        ((= cur +epoch-slot-pinned-idle+)
         (cas-u64-vector depths slot +epoch-slot-pinned-idle+ +epoch-slot-claiming+)
         (memory-fence-primitive :seq-cst)
         (let ((e (current-epoch domain)))
           (setf (aref epochs slot) e)
           (memory-fence-primitive :release)
           (cas-u64-vector depths slot +epoch-slot-claiming+ (1+ +epoch-slot-pinned-idle+))
           e))
        ((and (> cur +epoch-slot-pinned-idle+) (< cur +epoch-slot-max-pinned+))
         (setf (aref depths slot) (1+ cur))
         (aref epochs slot))
        (t
         (error 'protection-contract-error :domain domain
                :message "Invalid or unowned persistent epoch slot"))))))

(defmethod leave-epoch-slot ((domain epoch-domain) slot)
  (declare (type fixnum slot))
  (let ((depths (slot-value domain 'reader-depths)))
    (declare (type (simple-array (unsigned-byte 64) (*)) depths))
    (let ((cur (aref depths slot)))
      (declare (type (unsigned-byte 64) cur))
      (unless (> cur +epoch-slot-pinned-idle+)
        (error 'protection-contract-error :domain domain
               :message "Persistent epoch slot is not currently inside an epoch"))
      (if (= cur (1+ +epoch-slot-pinned-idle+))
          (progn (memory-fence-primitive :release)
                 (cas-u64-vector depths slot cur +epoch-slot-pinned-idle+))
          (setf (aref depths slot) (1- cur)))
      (values))))

(defmethod epoch-slot-epoch ((domain epoch-domain) slot)
  (declare (type fixnum slot))
  (let ((d (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value domain 'reader-depths)) slot)))
    (memory-fence-primitive :acquire)
    (when (> d +epoch-slot-pinned-idle+)
      (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value domain 'reader-epochs)) slot))))

(defun %find-dynamic-reader-slot-unlocked (domain actor)
  (let ((actors (slot-value domain 'reader-actors))
        (depths (slot-value domain 'reader-depths)))
    (declare (type simple-vector actors) (type (simple-array (unsigned-byte 64) (*)) depths))
    (dotimes (i (length actors) nil)
      (let ((d (aref depths i)))
        (when (and (plusp d) (< d +epoch-slot-claiming+) (eq (svref actors i) actor))
          (return i))))))

(defmethod enter-epoch ((domain epoch-domain) actor)
  (unless actor
    (error 'protection-contract-error :domain domain :message "Epoch reader actor must be non-NIL"))
  (let ((lock (slot-value domain 'slot-lock)) (actors (slot-value domain 'reader-actors))
        (epochs (slot-value domain 'reader-epochs)) (depths (slot-value domain 'reader-depths)))
    (declare (type simple-vector actors) (type (simple-array (unsigned-byte 64) (*)) epochs depths))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (let ((existing (%find-dynamic-reader-slot-unlocked domain actor)))
           (when existing
             (let ((d (aref depths existing)))
               (when (and (plusp d) (< d +epoch-slot-max-dynamic+)
                          (= d (cas-u64-vector depths existing d (1+ d))))
                 (return-from enter-epoch (aref epochs existing)))))
           (let ((claimed (dotimes (i (length depths) nil)
                            (when (and (zerop (aref depths i))
                                       (zerop (cas-u64-vector depths i 0 +epoch-slot-claiming+)))
                              (return i)))))
             (unless claimed
               (error 'protection-contract-error :domain domain :message "Epoch reader table full"))
             (memory-fence-primitive :seq-cst)
             (let ((e (current-epoch domain)))
               (setf (svref actors claimed) actor (aref epochs claimed) e)
               (memory-fence-primitive :release)
               (cas-u64-vector depths claimed +epoch-slot-claiming+ 1)
               e)))
      (spin-unlock-u64 lock 0))))

(defmethod leave-epoch ((domain epoch-domain) actor)
  (let ((lock (slot-value domain 'slot-lock)) (actors (slot-value domain 'reader-actors))
        (depths (slot-value domain 'reader-depths)))
    (declare (type simple-vector actors) (type (simple-array (unsigned-byte 64) (*)) depths))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (let ((slot (%find-dynamic-reader-slot-unlocked domain actor)))
           (unless slot
             (error 'protection-contract-error :domain domain :message "Actor is not inside an epoch"))
           (let ((cur (aref depths slot)))
             (cond
               ((or (zerop cur) (>= cur +epoch-slot-claiming+))
                (error 'protection-contract-error :domain domain :message "Actor is not inside an epoch"))
               ((= cur 1)
                (memory-fence-primitive :release)
                (cas-u64-vector depths slot 1 +epoch-slot-claiming+)
                (setf (svref actors slot) nil)
                (memory-fence-primitive :seq-cst)
                (cas-u64-vector depths slot +epoch-slot-claiming+ 0))
               (t
                (memory-fence-primitive :release)
                (cas-u64-vector depths slot cur (1- cur))))))
      (spin-unlock-u64 lock 0)))
  (values))

(defmethod actor-epoch ((domain epoch-domain) actor)
  (let ((lock (slot-value domain 'slot-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (let ((slot (%find-dynamic-reader-slot-unlocked domain actor)))
           (when slot
             (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value domain 'reader-epochs)) slot)))
      (spin-unlock-u64 lock 0))))

(defmethod advance-epoch ((domain epoch-domain) owner)
  (unless owner
    (error 'protection-contract-error :domain domain :message "Epoch advance requires a non-NIL owner"))
  (multiple-value-bind (target prev)
      (atomic-inc-u64 (the (simple-array (unsigned-byte 64) (1)) (slot-value domain 'epoch-words)) 0)
    (declare (ignore prev))
    (memory-fence-primitive :seq-cst)
    target))

(defmethod epoch-quiescent-p ((domain epoch-domain) target-epoch)
  (memory-fence-primitive :seq-cst)
  (let ((epochs (slot-value domain 'reader-epochs)) (depths (slot-value domain 'reader-depths)))
    (declare (type (simple-array (unsigned-byte 64) (*)) epochs depths))
    (dotimes (i (length depths) t)
      (let ((d (aref depths i)))
        (memory-fence-primitive :acquire)
        (when (or (= d +epoch-slot-claiming+)
                  (and (plusp d) (/= d +epoch-slot-pinned-idle+) (< (aref epochs i) target-epoch)))
          (return nil))))))

(defmethod advance-and-await-epoch ((domain epoch-domain) owner
                                    &key space shootdown-base shootdown-bytes (max-spins 10000))
  (unless (and owner (typep max-spins 'fixnum) (>= max-spins 0))
    (error 'protection-contract-error :domain domain :message "Invalid epoch advance parameters"))
  (when (or shootdown-base shootdown-bytes)
    (unless (and space shootdown-base shootdown-bytes)
      (error 'protection-contract-error :domain domain
             :message "TLB shootdown requires SPACE, SHOOTDOWN-BASE, and SHOOTDOWN-BYTES"))
    (require-capability space 'tlb-shootdown-capability))
  (let ((target (advance-epoch domain owner)) (quiescent nil))
    (if (epoch-quiescent-p domain target)
        (setf quiescent t)
        (dotimes (i max-spins)
          (declare (ignorable i))
          (spin-loop-hint)
          (when (epoch-quiescent-p domain target) (setf quiescent t) (return))))
    (unless quiescent
      (error 'epoch-quiescence-error :domain domain :target-epoch target
             :message "Active readers still hold a prior epoch"))
    (when (or shootdown-base shootdown-bytes)
      (shootdown-tlb space shootdown-base shootdown-bytes :scope :all))
    target))
