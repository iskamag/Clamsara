(in-package #:clamsara.concurrency)

;;; Lock-Free SATB / Pre-Write Mutator Barrier Buffer (ZERO spin-locks!).
;;; words: u64 slots initialized to +SATB-EMPTY+ (#xffffffffffffffff)
;;; state: [0]=packed (reserved << 32) | count  [1]=unused  [2]=flushers  [3]=activity-seq  [4]=probe-cursor
;;; Invariant: count + reserved <= capacity ALWAYS (single-word CAS on state[0] eliminates TOCTOU!).

(defconstant +satb-empty+ #xffffffffffffffff)

(defclass satb-buffer ()
  ((words :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader %satb-words)
   (state :type (simple-array (unsigned-byte 64) (5)) :initarg :state :reader %satb-state)))

(defun make-satb-buffer (&optional (capacity 256))
  (unless (and (typep capacity 'fixnum) (plusp capacity))
    (error 'clamsara-error :message "SATB buffer capacity must be a positive fixnum"))
  (make-instance 'satb-buffer
                 :words (make-array capacity :element-type '(unsigned-byte 64) :initial-element +satb-empty+)
                 :state (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0)))

(declaim (inline %satb-pack %satb-count %satb-reserved))
(defun %satb-pack (reserved count)
  (declare (type (unsigned-byte 32) reserved count))
  (logior (ash (the (unsigned-byte 64) reserved) 32) count))
(defun %satb-count (packed)
  (declare (type (unsigned-byte 64) packed))
  (the fixnum (ldb (byte 32 0) packed)))
(defun %satb-reserved (packed)
  (declare (type (unsigned-byte 64) packed))
  (the fixnum (ldb (byte 32 32) packed)))

(defun satb-buffer-count (buffer)
  (memory-fence-primitive :acquire)
  (%satb-count (aref (%satb-state buffer) 0)))

(defun satb-buffer-seq (buffer)
  (memory-fence-primitive :acquire)
  (aref (%satb-state buffer) 3))

(defun satb-buffer-capacity (buffer)
  (length (%satb-words buffer)))

(defun satb-buffer-empty-p (buffer)
  (let ((st (%satb-state buffer)))
    (declare (type (simple-array (unsigned-byte 64) (5)) st))
    (memory-fence-primitive :acquire)
    (let ((empty (and (zerop (aref st 0)) (zerop (aref st 2)))))
      (memory-fence-primitive :acquire)
      empty)))

(defun %satb-invoke-on-full (buffer st cap seq-before on-full)
  (unless on-full
    (error 'clamsara-error :message "SATB buffer full with no flush callback"))
  (funcall on-full buffer)
  (memory-fence-primitive :acquire)
  (let ((packed (aref st 0)))
    (when (and (>= (+ (%satb-count packed) (%satb-reserved packed)) cap)
               (= (aref st 3) seq-before))
      (error 'clamsara-error :message "SATB flush callback did not drain buffer"))))

(defun %satb-insert-word (words st cap word)
  "Lock-free CAS insertion of WORD into an empty slot of WORDS (guaranteed to exist by st[0] budget)."
  (declare (type (simple-array (unsigned-byte 64) (*)) words)
           (type (simple-array (unsigned-byte 64) (5)) st)
           (type fixnum cap) (type (unsigned-byte 64) word))
  (multiple-value-bind (ncur prev) (atomic-inc-u64 st 4)
    (declare (ignore ncur))
    (let ((start (mod (the fixnum (ldb (byte 32 0) prev)) cap)))
      (declare (type fixnum start))
      (loop
        (dotimes (off cap)
          (let ((idx (let ((s (+ start off))) (if (>= s cap) (- s cap) s))))
            (declare (type fixnum idx))
            (when (and (= (aref words idx) +satb-empty+)
                       (= +satb-empty+ (cas-u64-vector words idx +satb-empty+ word)))
              (atomic-inc-u64 st 3)
              (memory-fence-primitive :seq-cst)
              (return-from %satb-insert-word word))))
        (spin-loop-hint)))))

(defun satb-reserve-slot (buffer &optional on-full)
  (let ((st (%satb-state buffer))
        (cap (satb-buffer-capacity buffer)))
    (declare (type (simple-array (unsigned-byte 64) (5)) st) (type fixnum cap))
    (loop
      (let* ((seq (aref st 3))
             (packed (aref st 0))
             (cnt (%satb-count packed))
             (res (%satb-reserved packed)))
        (declare (type (unsigned-byte 64) seq packed) (type fixnum cnt res))
        (if (< (+ cnt res) cap)
            (when (= packed (cas-u64-vector st 0 packed (%satb-pack (1+ res) cnt)))
              (atomic-inc-u64 st 3)
              (memory-fence-primitive :seq-cst)
              (return t))
            (%satb-invoke-on-full buffer st cap seq on-full))))))

(defun satb-release-reservation (buffer)
  (let ((st (%satb-state buffer)))
    (declare (type (simple-array (unsigned-byte 64) (5)) st))
    (loop
      (let* ((packed (aref st 0))
             (cnt (%satb-count packed))
             (res (%satb-reserved packed)))
        (declare (type (unsigned-byte 64) packed) (type fixnum cnt res))
        (unless (plusp res) (return))
        (when (= packed (cas-u64-vector st 0 packed (%satb-pack (1- res) cnt)))
          (atomic-inc-u64 st 3)
          (memory-fence-primitive :seq-cst)
          (return)))))
  (values))

(defun satb-record-reserved (buffer word)
  (declare (type (unsigned-byte 64) word))
  (let* ((words (%satb-words buffer))
         (st (%satb-state buffer))
         (cap (length words)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (5)) st) (type fixnum cap))
    (loop
      (let* ((packed (aref st 0))
             (cnt (%satb-count packed))
             (res (%satb-reserved packed)))
        (declare (type (unsigned-byte 64) packed) (type fixnum cnt res))
        (unless (plusp res)
          (error 'clamsara-error :message "SATB-RECORD-RESERVED called without an active reservation"))
        (when (= packed (cas-u64-vector st 0 packed (%satb-pack (1- res) (1+ cnt))))
          (return (%satb-insert-word words st cap word)))))))

(defun satb-record (buffer word &optional on-full)
  (declare (type (unsigned-byte 64) word))
  (let* ((words (%satb-words buffer))
         (st (%satb-state buffer))
         (cap (length words)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (5)) st) (type fixnum cap))
    (loop
      (let* ((seq (aref st 3))
             (packed (aref st 0))
             (cnt (%satb-count packed))
             (res (%satb-reserved packed)))
        (declare (type (unsigned-byte 64) seq packed) (type fixnum cnt res))
        (if (< (+ cnt res) cap)
            (when (= packed (cas-u64-vector st 0 packed (%satb-pack res (1+ cnt))))
              (return (%satb-insert-word words st cap word)))
            (%satb-invoke-on-full buffer st cap seq on-full))))))

(defun flush-satb-buffer (buffer fn)
  "Lock-free drain of SATB BUFFER invoking downward lexical closure FN(word) on each buffered word."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((words (%satb-words buffer))
         (st (%satb-state buffer))
         (cap (length words))
         (done 0))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type (simple-array (unsigned-byte 64) (5)) st) (type fixnum cap done))
    ;; Fast O(1) exit when no words are published (count is incremented before insert
    ;; and decremented only after CAS-clearing a word).
    (memory-fence-primitive :acquire)
    (when (zerop (%satb-count (aref st 0)))
      (return-from flush-satb-buffer 0))
    (atomic-inc-u64 st 2)
    (memory-fence-primitive :seq-cst)
    (unwind-protect
         (dotimes (i cap done)
           (let ((w (aref words i)))
             (declare (type (unsigned-byte 64) w))
             (when (and (/= w +satb-empty+)
                        (= w (cas-u64-vector words i w +satb-empty+)))
               ;; Rebind inside WHEN so W is never captured by UNWIND-PROTECT (keeps empty-slot
               ;; +SATB-EMPTY+ scans 100% unboxed with 0 B host consing on SBCL).
               (let ((claimed w))
                 (declare (type (unsigned-byte 64) claimed))
                 ;; Convert 1 count -> 1 reserved during FN so capacity stays protected on unwind!
                 (loop
                   (let* ((packed (aref st 0))
                          (cnt (%satb-count packed))
                          (res (%satb-reserved packed)))
                     (when (zerop cnt) (return))
                     (when (= packed (cas-u64-vector st 0 packed (%satb-pack (1+ res) (1- cnt))))
                       (atomic-inc-u64 st 3)
                       (return))))
                 (let ((ok nil))
                   (unwind-protect
                        (progn
                          (funcall fn claimed)
                          (setf ok t)
                          (incf done))
                     (if ok
                         (satb-release-reservation buffer)
                         (satb-record-reserved buffer claimed))))))))
      (atomic-dec-u64 st 2))))
