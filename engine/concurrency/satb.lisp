(in-package #:clamsara.concurrency)

;;; SATB / Pre-Write Mutator Barrier Buffer (raw u64 thread-safe ring).
;;; state: [0]=lock [1]=count [2]=flushers [3]=activity-seq [4]=head [5]=tail [6]=reserved
;;; Invariant: count + reserved <= capacity ALWAYS (eliminates TOCTOU & flush-unwind drops).

(defclass satb-buffer ()
  ((words :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader %satb-words)
   (state :type (simple-array (unsigned-byte 64) (7)) :initarg :state :reader %satb-state)))

(defun make-satb-buffer (&optional (capacity 256))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "SATB buffer capacity must be a positive fixnum"))
  (make-instance 'satb-buffer
                 :words (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :state (make-array 7 :element-type '(unsigned-byte 64) :initial-element 0)))

(defun satb-buffer-count (buffer)
  (memory-fence-primitive :acquire)
  (aref (%satb-state buffer) 1))

(defun satb-buffer-seq (buffer)
  (memory-fence-primitive :acquire)
  (aref (%satb-state buffer) 3))

(defun satb-buffer-capacity (buffer)
  (length (%satb-words buffer)))

(defun satb-buffer-empty-p (buffer)
  (let ((st (%satb-state buffer)))
    (declare (type (simple-array (unsigned-byte 64) (7)) st))
    (memory-fence-primitive :acquire)
    (let ((empty (and (zerop (aref st 1)) (zerop (aref st 2)) (zerop (aref st 6)))))
      (memory-fence-primitive :acquire)
      empty)))

(defun %satb-invoke-on-full (buffer st cap seq-before on-full)
  (unless on-full
    (error 'clamsara-error :message "SATB buffer full with no flush callback"))
  (funcall on-full buffer)
  (memory-fence-primitive :acquire)
  (when (and (>= (+ (aref st 1) (aref st 6)) cap) (= (aref st 3) seq-before))
    (error 'clamsara-error :message "SATB flush callback did not drain buffer")))

(defun satb-reserve-slot (buffer &optional on-full)
  (let ((st (%satb-state buffer))
        (cap (satb-buffer-capacity buffer)))
    (declare (type (simple-array (unsigned-byte 64) (7)) st) (type fixnum cap))
    (loop
      (let ((seq 0))
        (declare (type (unsigned-byte 64) seq))
        (with-spin-lock (st 0)
          (let ((count (aref st 1))
                (res (aref st 6)))
            (setf seq (aref st 3))
            (when (< (+ count res) cap)
              (setf (aref st 6) (1+ res)
                    (aref st 3) (ldb (byte 64 0) (1+ seq)))
              (memory-fence-primitive :seq-cst)
              (return-from satb-reserve-slot t))))
        (%satb-invoke-on-full buffer st cap seq on-full)))))

(defun satb-release-reservation (buffer)
  (let ((st (%satb-state buffer)))
    (declare (type (simple-array (unsigned-byte 64) (7)) st))
    (with-spin-lock (st 0)
      (let ((res (aref st 6)))
        (when (plusp res)
          (setf (aref st 6) (1- res)
                (aref st 3) (ldb (byte 64 0) (1+ (aref st 3))))))
      (memory-fence-primitive :seq-cst)))
  (values))

(defun satb-record-reserved (buffer word)
  (declare (type (unsigned-byte 64) word))
  (let* ((words (%satb-words buffer))
         (st (%satb-state buffer))
         (cap (length words)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (7)) st) (type fixnum cap))
    (with-spin-lock (st 0)
      (let* ((res (aref st 6))
             (count (aref st 1))
             (tail (aref st 5))
             (next-tail (if (= (1+ tail) cap) 0 (1+ tail))))
        (unless (plusp res)
          (error 'clamsara-error :message "SATB-RECORD-RESERVED called without an active reservation"))
        (setf (aref st 6) (1- res)
              (aref st 3) (ldb (byte 64 0) (1+ (aref st 3)))
              (aref words tail) word
              (aref st 5) next-tail
              (aref st 1) (1+ count))
        (memory-fence-primitive :seq-cst)
        word))))

(defun satb-record (buffer word &optional on-full)
  (declare (type (unsigned-byte 64) word))
  (let* ((words (%satb-words buffer))
         (st (%satb-state buffer))
         (cap (length words)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (7)) st) (type fixnum cap))
    (loop
      (let ((seq 0))
        (declare (type (unsigned-byte 64) seq))
        (with-spin-lock (st 0)
          (let ((count (aref st 1))
                (res (aref st 6)))
            (setf seq (aref st 3))
            (when (< (+ count res) cap)
              (let* ((tail (aref st 5))
                     (next-tail (if (= (1+ tail) cap) 0 (1+ tail))))
                (setf (aref st 3) (ldb (byte 64 0) (1+ seq))
                      (aref words tail) word
                      (aref st 5) next-tail
                      (aref st 1) (1+ count))
                (memory-fence-primitive :seq-cst)
                (return-from satb-record word)))))
        (%satb-invoke-on-full buffer st cap seq on-full)))))

(defgeneric satb-visit-word (visitor word)
  (:documentation "Zero-closure callback invoked by FLUSH-SATB-BUFFER-TO-VISITOR for each u64 WORD."))

(defun %flush-satb-core (buffer visitor fn-p)
  (let* ((words (%satb-words buffer))
         (st (%satb-state buffer))
         (cap (length words))
         (done 0))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (7)) st) (type fixnum cap done))
    (atomic-inc-u64 st 2)
    (memory-fence-primitive :seq-cst)
    (unwind-protect
         (let ((to-drain (with-spin-lock (st 0) (aref st 1))))
           (declare (type fixnum to-drain))
           (dotimes (i to-drain done)
             (let ((word 0) (have nil))
               (declare (type (unsigned-byte 64) word))
               (with-spin-lock (st 0)
                 (let ((count (aref st 1)))
                   (when (plusp count)
                     (let* ((head (aref st 4))
                            (next (if (= (1+ head) cap) 0 (1+ head))))
                       (setf word (aref words head)
                             (aref st 4) next
                             (aref st 1) (1- count)
                             (aref st 6) (1+ (aref st 6))
                             (aref st 3) (ldb (byte 64 0) (1+ (aref st 3)))
                             have t)))))
               (unless have (return done))
               (let ((ok nil))
                 (unwind-protect
                      (progn
                        (if fn-p (funcall visitor word) (satb-visit-word visitor word))
                        (setf ok t)
                        (incf done))
                   (with-spin-lock (st 0)
                     (when (plusp (aref st 6)) (setf (aref st 6) (1- (aref st 6))))
                     (unless ok
                       (let* ((head (aref st 4))
                              (prev (if (zerop head) (1- cap) (1- head))))
                         (setf (aref words prev) word
                               (aref st 4) prev
                               (aref st 1) (1+ (aref st 1))
                               (aref st 3) (ldb (byte 64 0) (1+ (aref st 3))))))
                     (memory-fence-primitive :seq-cst)))))))
      (atomic-dec-u64 st 2))))

(defun flush-satb-buffer-to-visitor (buffer visitor)
  (%flush-satb-core buffer visitor nil))

(defun flush-satb-buffer (buffer visitor)
  (%flush-satb-core buffer visitor (functionp visitor)))
