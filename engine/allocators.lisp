(in-package #:clamsara)

;;; A dense interval is its own scan inventory; the model advances through it.
;;; A packed SHARED-HOST-BIT-STRATUM answers stale-handle membership exactly and
;;; supports lock-free concurrent TLAB start publication.

(defclass bump-allocator (allocator)
  ((cursor :type (integer 0 #x10000000000000000) :initarg :cursor :reader bump-cursor)
   (starts :type shared-host-bit-stratum :initarg :starts :reader bump-starts-stratum)
   (lock-word :type (simple-array (unsigned-byte 64) (1))
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (quantum-shift :type fixnum :initform -1)
   (quantum-mask :type fixnum :initform 0)))

(defmethod admit-allocator :before ((allocator bump-allocator))
  ;; Direct construction may omit the start stratum; admission is the cold
  ;; boundary that establishes it. Invalid geometry still fails its extent check.
  (let ((quantum (allocation-quantum (allocator-model allocator))))
    (when (and (typep quantum 'fixnum) (power-of-two-p quantum))
      (setf (slot-value allocator 'quantum-shift) (power-of-two-shift quantum)
            (slot-value allocator 'quantum-mask) (1- quantum)))
    (unless (slot-boundp allocator 'starts)
      (let ((base (allocator-base allocator)) (limit (allocator-limit allocator)))
        (when (and (typep base 'address) (typep limit 'address-limit)
                   (< base limit) (<= (- limit base) most-positive-fixnum)
                   (typep quantum 'fixnum) (power-of-two-p quantum)
                   (zerop (logand (- limit base) (1- quantum))))
          (setf (slot-value allocator 'starts)
                (make-host-bit-stratum (allocator-slot-count allocator quantum) :shared-p t)))))))

(defun make-bump-allocator (model base limit &key requests)
  (admit-allocator
   (make-instance 'bump-allocator :model model :base base :limit limit :cursor base
                  :requests (or requests
                                (let ((q (allocation-quantum model)))
                                  (make-quantized-requests q q
                                    (- most-positive-fixnum (mod most-positive-fixnum q))))))))

(defmethod allocator-start-stride ((allocator bump-allocator))
  (allocation-quantum (allocator-model allocator)))
(defmethod allocation-capacity ((allocator bump-allocator))
  (allocator-slot-count allocator (allocator-start-stride allocator)))
(defmethod allocator-tlab-supported-p ((allocator bump-allocator)) t)

(defun in-used-buffer-p (buffer address)
  (declare (type (unsigned-byte 64) address))
  (and (<= (allocator-base buffer) address) (< address (bump-cursor buffer))))
(defun empty-bump-p (allocator)
  "No allocation has been published since construction or the last reset."
  (and (= (bump-cursor allocator) (allocator-base allocator))
       (zerop (allocated-count allocator))))

(defun %bump-start-index (allocator address)
  (declare (type (unsigned-byte 64) address))
  (let ((shift (slot-value allocator 'quantum-shift)))
    (declare (type fixnum shift))
    (if (>= shift 0)
        (exact-shift-index address (allocator-base allocator)
                           shift (slot-value allocator 'quantum-mask))
        (exact-stride-index address (allocator-base allocator)
                            (allocation-quantum (allocator-model allocator))))))

;;; Copying families share one dense destination cursor. Keeping it in a mixin
;;; gives the common scanner a declared slot rather than a cross-file name.
(defclass bump-scanning ()
  ((scan :type (integer 0 #x10000000000000000) :initform 0)))
(defun scan-cursor (collector) (slot-value collector 'scan))
(defun (setf scan-cursor) (value collector) (setf (slot-value collector 'scan) value))

(defun next-bump-scan-object (collector buffer)
  (let ((cursor (scan-cursor collector)) (model (collector-model collector)))
    (if (< cursor (bump-cursor buffer))
        (let ((reference (reference-at model cursor)))
          (setf (scan-cursor collector) (+ cursor (object-span model reference)))
          (values reference t))
        (values nil nil))))

(defmethod reserve ((allocator bump-allocator) bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (unless (eq t (allocation-request-valid-p allocator bytes)) (error "Invalid allocation extent"))
  (let ((bytes bytes))
    (declare (type fixnum bytes))
    (if owner
        ;; Protected collector path (single owner, zero lock overhead).
        (let ((start (bump-cursor allocator)))
          (if (<= bytes (- (allocator-limit allocator) start))
              (progn
                (stratum-atomic-or (slot-value allocator 'starts)
                                   (%bump-start-index allocator start) 1)
                (incf (slot-value allocator 'cursor) bytes)
                (adjust-allocated-count allocator 1)
                (values start t))
              (values nil nil)))
        ;; Mutator path (synchronized with concurrent TLAB leases).
        (let ((lock (slot-value allocator 'lock-word)))
          (declare (type (simple-array (unsigned-byte 64) (1)) lock))
          (spin-lock-u64 lock 0)
          (unwind-protect
               (let ((start (bump-cursor allocator)))
                 (if (<= bytes (- (allocator-limit allocator) start))
                     (progn
                       (stratum-atomic-or (slot-value allocator 'starts)
                                          (%bump-start-index allocator start) 1)
                       (incf (slot-value allocator 'cursor) bytes)
                       (adjust-allocated-count allocator 1)
                       (values start t))
                     (values nil nil)))
            (spin-unlock-u64 lock 0))))))

(defmethod lease-tlab-span ((allocator bump-allocator) min-bytes target-bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (let ((quantum (allocation-quantum (allocator-model allocator)))
        (lock (slot-value allocator 'lock-word)))
    (declare (type (simple-array (unsigned-byte 64) (1)) lock))
    (unless (and (typep min-bytes 'fixnum) (plusp min-bytes)
                 (typep target-bytes 'fixnum) (<= min-bytes target-bytes)
                 (zerop (logand min-bytes (1- quantum)))
                 (zerop (logand target-bytes (1- quantum))))
      (error "Invalid TLAB span request"))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (let* ((start (bump-cursor allocator))
                (avail (- (allocator-limit allocator) start)))
           (if (< avail min-bytes)
               (values 0 0 nil)
               (let ((grant (min target-bytes avail)))
                 (incf (slot-value allocator 'cursor) grant)
                 (values start (+ start grant) t))))
      (spin-unlock-u64 lock 0))))

(defmethod tlab-publish-object ((allocator bump-allocator) address bytes)
  (declare (ignore bytes))
  (stratum-atomic-or (slot-value allocator 'starts)
                     (%bump-start-index allocator address) 1)
  (adjust-allocated-count allocator 1)
  address)

(defmethod retire-tlab-span ((allocator bump-allocator) cursor limit &optional owner)
  (require-access (allocator-domain allocator) owner)
  (let ((lock (slot-value allocator 'lock-word)))
    (declare (type (simple-array (unsigned-byte 64) (1)) lock))
    (spin-lock-u64 lock 0)
    (unwind-protect
         (progn
           (unless (and (<= (allocator-base allocator) cursor limit (bump-cursor allocator)))
             (error "Retired TLAB span lies outside bump allocator"))
           ;; Top-of-bump TLAB rewinds cleanly with zero waste and zero filler needed.
           (when (= limit (bump-cursor allocator))
             (setf (slot-value allocator 'cursor) cursor)))
      (spin-unlock-u64 lock 0)))
  (values))

(defmethod next-allocated ((allocator bump-allocator) cursor)
  (if (< cursor (bump-cursor allocator))
      (let* ((model (allocator-model allocator))
             (reference (reference-at model cursor)))
        (values reference (+ cursor (object-span model reference)) t))
      (values nil cursor nil)))

(defmethod allocator-start-p ((allocator bump-allocator) address)
  (declare (type (unsigned-byte 64) address))
  (and (<= (allocator-base allocator) address)
       (< address (allocator-limit allocator))
       (let ((raw-diff (- address (allocator-base allocator))))
         (when (<= raw-diff most-positive-fixnum)
           (let ((diff raw-diff)
                 (shift (slot-value allocator 'quantum-shift)))
             (declare (type fixnum diff shift))
             (if (>= shift 0)
                 (and (zerop (logand diff (slot-value allocator 'quantum-mask)))
                      (= 1 (stratum-ref (slot-value allocator 'starts) (ash diff (- shift)))))
                 (multiple-value-bind (idx rem)
                     (truncate diff (allocation-quantum (allocator-model allocator)))
                   (and (zerop rem)
                        (= 1 (stratum-ref (slot-value allocator 'starts) idx))))))))))

(defun reset-bump (allocator owner)
  "Bulk retirement after the last source reference has been repaired."
  (require-access (allocator-domain allocator) owner)
  (retire-region (allocator-model allocator) (allocator-base allocator) (bump-cursor allocator))
  (let ((starts (slot-value allocator 'starts)))
    (when (eq (stratum-phase starts) :open)
      (seal-stratum starts))
    (stratum-clear starts))
  (setf (slot-value allocator 'cursor) (allocator-base allocator))
  (%set-allocated-count allocator 0))

(defclass bounded-bump-allocator (bump-allocator) ())

(defun make-bounded-bump-allocator (model base limit object-limit
                                    &key requests (class 'bounded-bump-allocator))
  (unless (and (typep object-limit 'fixnum) (plusp object-limit)
               (zerop (mod object-limit (allocation-quantum model))))
    (error "Invalid young-buffer object limit"))
  (when (and requests (/= object-limit (request-maximum requests)))
    (error "Object limit must be the request language's canonical maximum"))
  (let ((allocator (make-instance class :model model :base base :limit limit
                                  :cursor base :requests (or requests
                                                            (make-quantized-requests
                                                             (allocation-quantum model) (allocation-quantum model)
                                                             object-limit)))))
    (unless (typep allocator 'bounded-bump-allocator)
      (error "Bounded buffer construction requires a bounded bump allocator"))
    (admit-allocator allocator)))

;;; The first concrete nonmoving allocator is a segregated fixed-cell pool.
;;; Its free chain lives in its free cells. Sweep uses this same physical
;;; inventory, not a collector-maintained object bank. Different allocators
;;; can implement NEXT-ALLOCATED/RELEASE-OBJECT without inheriting this format.

(defclass pool-allocator (allocator)
  ((stride :type (and fixnum (integer 1 *)) :initarg :stride :reader pool-stride)
   (stride-shift :type fixnum :initform -1)
   (stride-mask :type fixnum :initform 0)
   (capacity :type (and fixnum (integer 1 *)) :initarg :capacity :reader pool-capacity)
   (free-head :type (or null address) :initarg :free-head)))

(defmethod allocator-start-stride ((allocator pool-allocator)) (pool-stride allocator))
(defmethod allocation-capacity ((allocator pool-allocator)) (pool-capacity allocator))
(defmethod allocator-reclaimable-p ((allocator pool-allocator)) t)

(defmethod admit-allocator :before ((allocator pool-allocator))
  (let ((stride (pool-stride allocator)))
    (when (power-of-two-p stride)
      (setf (slot-value allocator 'stride-shift) (power-of-two-shift stride)
            (slot-value allocator 'stride-mask) (1- stride))))
  (unless (and (slot-boundp allocator 'requests)
               (typep (allocator-requests allocator) 'request-language)
               (<= (request-maximum (allocator-requests allocator)) (pool-stride allocator)))
    (error "Pool request language exceeds its physical cell stride")))

(defun make-pool-allocator (model base limit stride &key (class 'pool-allocator) requests)
  (validate-extent model base limit)
  (unless (and (typep stride 'fixnum) (plusp stride)
               (<= (free-cell-minimum-span model) stride)
               (zerop (mod stride (allocation-quantum model)))
               (zerop (mod (- limit base) stride)))
    (error "Invalid pool cell geometry"))
  (let ((allocator
          (make-instance class :model model :base base :limit limit
                         :stride stride :capacity (exact-stride-index limit base stride) :free-head base
                         :requests (or requests
                                       (make-quantized-requests (allocation-quantum model)
                                                                (allocation-quantum model) stride)))))
    (unless (typep allocator 'pool-allocator) (error "Pool construction requires a pool allocator class"))
    (admit-allocator allocator)
    (loop for address from base below limit by stride
          for next = (+ address stride)
          do (initialize-free-cell model address (if (< next limit) next nil)))
    allocator))

(defmethod prepare-pool-reservation ((allocator pool-allocator) address owner)
  (declare (ignore address owner)))

(defmethod reserve ((allocator pool-allocator) bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (unless (eq t (allocation-request-valid-p allocator bytes))
    (error "Object does not fit this segregated pool"))
  (let ((address (slot-value allocator 'free-head)))
    (if address
        (let ((next (free-cell-next (allocator-model allocator) address)))
          (prepare-pool-reservation allocator address owner)
          (setf (slot-value allocator 'free-head) next)
          (adjust-allocated-count allocator 1)
          (values address t))
        (values nil nil))))

(defun %pool-aligned-offset-p (allocator address)
  (declare (type (unsigned-byte 64) address))
  (let ((raw-diff (- address (allocator-base allocator))))
    (when (<= raw-diff most-positive-fixnum)
      (let ((diff raw-diff)
            (shift (slot-value allocator 'stride-shift)))
        (declare (type fixnum diff shift))
        (zerop (if (>= shift 0)
                   (logand diff (slot-value allocator 'stride-mask))
                   (mod diff (pool-stride allocator))))))))

(defmethod allocator-start-p ((allocator pool-allocator) address)
  (and (in-allocator-p allocator address)
       (%pool-aligned-offset-p allocator address)
       (not (free-cell-p (allocator-model allocator) address))))

(defmethod next-allocated ((allocator pool-allocator) cursor)
  (let ((model (allocator-model allocator)) (stride (pool-stride allocator)))
    (loop for address from cursor below (allocator-limit allocator) by stride
          unless (free-cell-p model address)
            do (return (values (reference-at model address) (+ address stride) t))
          finally (return (values nil (allocator-limit allocator) nil)))))

(defmethod release-object ((allocator pool-allocator) reference owner)
  (require-protection (allocator-domain allocator) owner)
  (multiple-value-bind (address pointer) (reference-address (allocator-model allocator) reference)
    (unless (and pointer
                 (<= (allocator-base allocator) address)
                 (< address (allocator-limit allocator))
                 (%pool-aligned-offset-p allocator address)
                 (not (free-cell-p (allocator-model allocator) address)))
      (error "Not a current cell of this pool"))
    (initialize-free-cell (allocator-model allocator) address
                          (slot-value allocator 'free-head))
    (setf (slot-value allocator 'free-head) address)
    (adjust-allocated-count allocator -1)))
