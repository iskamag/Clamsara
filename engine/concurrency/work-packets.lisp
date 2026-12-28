(in-package #:clamsara.concurrency)

;;; Raw u64 Lock-Free ABA-Safe Work-Packet Pool & Producer-Aware Termination.
;;; heads: [0]=empty [1]=full [2]=full-count [3]=empty-count [4]=activity-epoch [5]=overflow

(defconstant +treiber-empty+ #xffffffff)

(defclass work-packet ()
  ((index :type fixnum :initarg :index :initform -1 :reader work-packet-index)
   (words :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader work-packet-words)
   (count :type fixnum :initform 0 :accessor work-packet-count)))

(defun make-work-packet (&optional (capacity 512) (index -1))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "Work packet capacity must be positive"))
  (make-instance 'work-packet :index index
                 :words (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)))

(defun work-packet-capacity (packet) (length (work-packet-words packet)))

(defun work-packet-push (packet word)
  (declare (type work-packet packet) (type (unsigned-byte 64) word))
  (let ((count (work-packet-count packet)) (words (work-packet-words packet)))
    (declare (type fixnum count) (type (simple-array (unsigned-byte 64) (*)) words))
    (when (< count (length words))
      (setf (aref words count) word (work-packet-count packet) (1+ count))
      t)))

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
  (declare (type (simple-array (unsigned-byte 64) (6)) heads)
           (type (simple-array (unsigned-byte 32) (*)) next-links)
           (type fixnum head-idx pkt-idx))
  (loop
    (let* ((old (aref heads head-idx))
           (old-idx (ldb (byte 32 0) old))
           (next-ver (ldb (byte 32 0) (1+ (ldb (byte 32 32) old))))
           (new (the (unsigned-byte 64) (logior (ash next-ver 32) pkt-idx))))
      (setf (aref next-links pkt-idx) old-idx)
      (memory-fence-primitive :release)
      (when (= (cas-u64-vector heads head-idx old new) old) (return pkt-idx))
      (spin-loop-hint))))

(defun %treiber-pop (heads head-idx next-links)
  (declare (type (simple-array (unsigned-byte 64) (6)) heads)
           (type (simple-array (unsigned-byte 32) (*)) next-links) (type fixnum head-idx))
  (loop
    (let* ((old (aref heads head-idx)) (old-idx (ldb (byte 32 0) old)))
      (when (= old-idx +treiber-empty+) (return nil))
      (memory-fence-primitive :acquire)
      (let* ((next-idx (aref next-links old-idx))
             (next-ver (ldb (byte 32 0) (1+ (ldb (byte 32 32) old))))
             (new (the (unsigned-byte 64) (logior (ash next-ver 32) next-idx))))
        (when (= (cas-u64-vector heads head-idx old new) old) (return old-idx))
        (spin-loop-hint)))))

(defclass work-packet-pool (pending-storage)
  ((packet-capacity :type (and fixnum (integer 1 *)) :initarg :packet-capacity
                    :reader work-packet-pool-packet-capacity)
   (total-packets :type (and fixnum (integer 1 *)) :initarg :total-packets)
   (packets :type simple-vector :initarg :packets)
   (next-links :type (simple-array (unsigned-byte 32) (*)) :initarg :next-links)
   (heads :type (simple-array (unsigned-byte 64) (6)) :initarg :heads)
   (local-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :local-lock
               :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (local-packet :type (or null work-packet) :initarg :local-packet :initform nil)
   (total-capacity :type (and fixnum (integer 1 *)) :initarg :total-capacity)))

(defun work-packet-pool-full-count (pool)
  (let ((n (aref (the (simple-array (unsigned-byte 64) (6)) (slot-value pool 'heads)) 2)))
    (memory-fence-primitive :acquire)
    n))

(defun pool-overflow-p (pool)
  (let ((heads (slot-value pool 'heads)))
    (declare (type (simple-array (unsigned-byte 64) (6)) heads))
    (memory-fence-primitive :acquire)
    (not (zerop (aref heads 5)))))

(defun pool-mark-overflow (pool)
  (let ((heads (slot-value pool 'heads)))
    (declare (type (simple-array (unsigned-byte 64) (6)) heads))
    (atomic-inc-u64 heads 4)
    (cas-u64-vector heads 5 0 1)
    (memory-fence-primitive :release))
  t)

(defun pool-clear-overflow (pool)
  (let ((heads (slot-value pool 'heads)))
    (declare (type (simple-array (unsigned-byte 64) (6)) heads))
    (memory-fence-primitive :release)
    (cas-u64-vector heads 5 1 0)
    (memory-fence-primitive :seq-cst))
  nil)

(defun make-work-packet-pool (&key (packet-count 16) (packet-capacity 512))
  (unless (and (typep packet-count 'fixnum) (plusp packet-count)
               (typep packet-capacity 'fixnum) (plusp packet-capacity))
    (error 'clamsara-error :message "Work packet pool requires positive packet count and capacity"))
  (let ((packets (make-array packet-count :initial-element nil))
        (next-links (make-array packet-count :element-type '(unsigned-byte 32) :initial-element +treiber-empty+))
        (heads (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0)))
    (setf (aref heads 0) +treiber-empty+ (aref heads 1) +treiber-empty+)
    (dotimes (i packet-count)
      (setf (svref packets i) (make-work-packet packet-capacity i))
      (%treiber-push heads 0 next-links i)
      (atomic-inc-u64 heads 3))
    (make-instance 'work-packet-pool
                   :packet-capacity packet-capacity :total-packets packet-count
                   :packets packets :next-links next-links :heads heads
                   :local-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                   :local-packet nil :total-capacity (* packet-count packet-capacity))))

(defun %work-packet-pool-index (pool packet)
  (let ((idx (work-packet-index packet)) (packets (slot-value pool 'packets)))
    (declare (type fixnum idx) (type simple-vector packets))
    (unless (and (>= idx 0) (< idx (length packets)) (eq (svref packets idx) packet))
      (error 'clamsara-error :message "Work packet does not belong to this WORK-PACKET-POOL"))
    idx))

(defun claim-empty-packet (pool)
  (let* ((heads (slot-value pool 'heads))
         (idx (%treiber-pop heads 0 (slot-value pool 'next-links))))
    (when idx
      (atomic-dec-u64 heads 3)
      (let ((pkt (the work-packet (svref (the simple-vector (slot-value pool 'packets)) idx))))
        (setf (work-packet-count pkt) 0)
        pkt))))

(defun return-empty-packet (pool packet)
  (unless (typep packet 'work-packet) (error 'clamsara-error :message "Expected a WORK-PACKET"))
  (let ((idx (%work-packet-pool-index pool packet)) (heads (slot-value pool 'heads)))
    (setf (work-packet-count packet) 0)
    (atomic-inc-u64 heads 3)
    (%treiber-push heads 0 (slot-value pool 'next-links) idx))
  (values))

(defun publish-full-packet (pool packet)
  (unless (and (typep packet 'work-packet) (plusp (work-packet-count packet)))
    (error 'clamsara-error :message "Cannot publish an empty or non-packet entry"))
  (let ((idx (%work-packet-pool-index pool packet)) (heads (slot-value pool 'heads)))
    (atomic-inc-u64 heads 4)
    (atomic-inc-u64 heads 2)
    (%treiber-push heads 1 (slot-value pool 'next-links) idx))
  (values))

(defun steal-full-packet (pool)
  (let* ((heads (slot-value pool 'heads))
         (idx (%treiber-pop heads 1 (slot-value pool 'next-links))))
    (when idx
      (atomic-inc-u64 heads 4)
      (atomic-dec-u64 heads 2)
      (the work-packet (svref (the simple-vector (slot-value pool 'packets)) idx)))))

;;; Per-worker thread-safe packet operations (ZERO shared local-packet contention)
(defun pool-push-word-with-packet (pool packet word)
  (declare (type (unsigned-byte 64) word))
  (let ((pkt (or packet (claim-empty-packet pool))))
    (when (and pkt (work-packet-push (the work-packet pkt) word))
      (return-from pool-push-word-with-packet (values pkt t)))
    (when pkt
      (let ((p (the work-packet pkt)))
        (when (plusp (work-packet-count p)) (publish-full-packet pool p))))
    (let ((fresh (claim-empty-packet pool)))
      (if fresh
          (progn (work-packet-push (the work-packet fresh) word) (values fresh t))
          (progn (pool-mark-overflow pool) (values nil nil))))))

(defun pool-pop-word-with-packet (pool packet)
  (when packet
    (let ((p (the work-packet packet)))
      (multiple-value-bind (word ok) (work-packet-pop p)
        (when ok (return-from pool-pop-word-with-packet (values word p t))))
      (return-empty-packet pool p)))
  (loop
    (let ((stolen (steal-full-packet pool)))
      (unless stolen (return (values 0 nil nil)))
      (let ((sp (the work-packet stolen)))
        (multiple-value-bind (word ok) (work-packet-pop sp)
          (if ok (return (values word sp t)) (return-empty-packet pool sp)))))))

(defun pool-flush-packet (pool packet)
  (when packet
    (let ((p (the work-packet packet)))
      (if (plusp (work-packet-count p))
          (publish-full-packet pool p)
          (return-empty-packet pool p))))
  nil)

;;; PENDING-STORAGE protocol (delegates to canonical per-packet helpers under LOCAL-LOCK)
(defmethod pending-capacity ((pool work-packet-pool)) (slot-value pool 'total-capacity))
(defmethod pending-covers-p ((pool work-packet-pool) (allocator allocator))
  (not (null (model-memory-space (allocator-model allocator)))))
(defmethod reset-pending ((pool work-packet-pool))
  (let ((lock (slot-value pool 'local-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (progn
           (loop for pkt = (steal-full-packet pool) while pkt do (return-empty-packet pool pkt))
           (let ((local (slot-value pool 'local-packet)))
             (when local
               (setf (slot-value pool 'local-packet) nil)
               (return-empty-packet pool (the work-packet local))))
           (pool-clear-overflow pool))
      (spin-unlock-u64 lock 0)))
  (values))
(defmethod push-pending ((pool work-packet-pool) reference address)
  (declare (ignore address) (type (unsigned-byte 64) reference))
  (let ((lock (slot-value pool 'local-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (progn
           (atomic-inc-u64 (slot-value pool 'heads) 4)
           (multiple-value-bind (next-pkt ok)
               (pool-push-word-with-packet pool (slot-value pool 'local-packet) reference)
             (setf (slot-value pool 'local-packet) next-pkt)
             ;; Overflow flag stays set (it may belong to a concurrent per-worker producer);
             ;; only RESET-PENDING clears it after the caller recovers.
             (unless ok
               (error 'clamsara-error :message "Work packet pool capacity exhausted"))))
      (spin-unlock-u64 lock 0))))
(defmethod pop-pending ((pool work-packet-pool))
  (let ((lock (slot-value pool 'local-lock)))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (multiple-value-bind (word next-pkt ok)
             (pool-pop-word-with-packet pool (slot-value pool 'local-packet))
           (setf (slot-value pool 'local-packet) next-pkt)
           (if ok (values word t) (values nil nil)))
      (spin-unlock-u64 lock 0))))

;;; Producer-Aware Linearizable Termination Coordinator
(defclass termination-coordinator ()
  ((pool :type work-packet-pool :initarg :pool :reader termination-pool)
   (active-word :type (simple-array (unsigned-byte 64) (1)) :initarg :active-word)
   (satb-buffers :type simple-vector :initarg :satb-buffers)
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
         (n (progn (memory-fence-primitive :acquire)
                   (aref (the (simple-array (unsigned-byte 64) (2)) (slot-value coordinator 'satb-state)) 1)))
         (result nil))
    (dotimes (i n (nreverse result)) (push (svref bufs i) result))))

(defun register-satb-buffer (coordinator buffer)
  (let ((bufs (slot-value coordinator 'satb-buffers)) (st (slot-value coordinator 'satb-state)))
    (declare (type simple-vector bufs) (type (simple-array (unsigned-byte 64) (2)) st))
    (spin-lock-u64 st 0)
    (unwind-protect
         (let ((n (aref st 1)))
           (dotimes (i n) (when (eq (svref bufs i) buffer) (return-from register-satb-buffer buffer)))
           (when (= n (length bufs))
             (error 'clamsara-error :message "Termination coordinator SATB registry full"))
           (setf (svref bufs n) buffer)
           (memory-fence-primitive :release)
           (setf (aref st 1) (1+ n))
           buffer)
      (spin-unlock-u64 st 0))))

(defun worker-enter (coordinator)
  (atomic-inc-u64 (slot-value (termination-pool coordinator) 'heads) 4)
  (nth-value 0 (atomic-inc-u64 (slot-value coordinator 'active-word) 0)))

(defun worker-leave (coordinator)
  (let ((aw (slot-value coordinator 'active-word)))
    (declare (type (simple-array (unsigned-byte 64) (1)) aw))
    (loop
      (let ((old (aref aw 0)))
        (when (zerop old) (error 'clamsara-error :message "Active worker count underflow"))
        (let ((next (the (unsigned-byte 64) (1- old))))
          (when (= old (cas-u64-vector aw 0 old next)) (return next)))
        (spin-loop-hint)))))

(defun %satb-activity-sum (bufs count)
  (declare (type simple-vector bufs) (type fixnum count))
  (let ((sum 0))
    (declare (type (unsigned-byte 64) sum))
    (dotimes (i count sum)
      (setf sum (ldb (byte 64 0) (+ sum (satb-buffer-seq (the satb-buffer (svref bufs i)))))))))

(defun work-terminated-p (coordinator)
  (let* ((pool (termination-pool coordinator))
         (heads (slot-value pool 'heads))
         (bufs (slot-value coordinator 'satb-buffers))
         (satb-st (slot-value coordinator 'satb-state))
         (v1 (aref (the (simple-array (unsigned-byte 64) (6)) heads) 4))
         (n1 (progn (memory-fence-primitive :acquire) (aref satb-st 1)))
         (s1 (%satb-activity-sum bufs n1)))
    (declare (type (simple-array (unsigned-byte 64) (6)) heads)
             (type simple-vector bufs) (type (simple-array (unsigned-byte 64) (2)) satb-st))
    (memory-fence-primitive :seq-cst)
    (and (zerop (termination-active-workers coordinator))
         (not (pool-overflow-p pool))
         (zerop (work-packet-pool-full-count pool))
         (= +treiber-empty+ (ldb (byte 32 0) (aref heads 1)))
         (let ((local (slot-value pool 'local-packet)))
           (or (null local) (zerop (work-packet-count local))))
         (dotimes (i n1 t)
           (unless (satb-buffer-empty-p (the satb-buffer (svref bufs i))) (return nil)))
         (progn
           (memory-fence-primitive :seq-cst)
           (and (= v1 (aref heads 4))
                (not (pool-overflow-p pool))
                (= n1 (aref satb-st 1))
                (= s1 (%satb-activity-sum bufs n1)))))))
