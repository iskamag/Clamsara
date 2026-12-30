(in-package #:clamsara)

;;; Cold allocator extent/request admission and indexer caching.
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

(defgeneric %request-language-p (x))
(defmethod %request-language-p (x) (declare (ignore x)) nil)
(defmethod %request-language-p ((x request-language)) t)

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

(defmethod admit-allocator ((allocator allocator))
  (validate-extent (allocator-model allocator) (allocator-base allocator) (allocator-limit allocator))
  (let ((domain (allocator-domain allocator)))
    (require-access domain nil)
    (unless (and (slot-boundp allocator 'requests)
                 (%request-language-p (allocator-requests allocator))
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

;;; A dense interval is its own scan inventory; the model advances through it.
;;; A packed SHARED-HOST-BIT-STRATUM answers stale-handle membership exactly and
;;; supports lock-free concurrent TLAB start publication.

(defclass bump-allocator (allocator)
  ((cursor-word   :type (simple-array (unsigned-byte 64) (1))
                  :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                  :reader %bump-cursor-word)
   (starts        :type shared-host-bit-stratum :initarg :starts :accessor bump-starts-stratum)
   (quantum-shift :type fixnum :initform -1 :accessor %bump-quantum-shift)
   (quantum-mask  :type fixnum :initform 0 :accessor %bump-quantum-mask)))

(defmethod initialize-instance :after ((allocator bump-allocator) &key cursor base)
  (let ((init (or cursor base 0)))
    (when (typep init '(unsigned-byte 64))
      (setf (aref (%bump-cursor-word allocator) 0) init))))

(declaim (inline bump-cursor (setf bump-cursor)))
(defun bump-cursor (allocator)
  (let ((v (aref (the (simple-array (unsigned-byte 64) (1)) (%bump-cursor-word allocator)) 0)))
    (memory-fence-primitive :acquire)
    v))
(defun (setf bump-cursor) (value allocator)
  (setf (aref (the (simple-array (unsigned-byte 64) (1)) (%bump-cursor-word allocator)) 0)
        (the (unsigned-byte 64) value))
  (memory-fence-primitive :release)
  value)

(defmethod admit-allocator :before ((allocator bump-allocator))
  ;; Direct construction may omit the start stratum; admission is the cold
  ;; boundary that establishes it. Invalid geometry still fails its extent check.
  (let ((quantum (allocation-quantum (allocator-model allocator))))
    (when (and (typep quantum 'fixnum) (power-of-two-p quantum))
      (setf (%bump-quantum-shift allocator) (power-of-two-shift quantum)
            (%bump-quantum-mask allocator) (1- quantum)))
    (unless (slot-boundp allocator 'starts)
      (let ((base (allocator-base allocator))
            (limit (allocator-limit allocator)))
        (when (and (typep base 'address) (typep limit 'address-limit)
                   (< base limit) (<= (- limit base) most-positive-fixnum)
                   (typep quantum 'fixnum) (power-of-two-p quantum)
                   (zerop (logand (- limit base) (1- quantum))))
          (setf (bump-starts-stratum allocator)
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
  (let ((shift (%bump-quantum-shift allocator)))
    (declare (type fixnum shift))
    (if (>= shift 0)
        (exact-shift-index address (allocator-base allocator) shift (%bump-quantum-mask allocator))
        (exact-stride-index address (allocator-base allocator)
                            (allocation-quantum (allocator-model allocator))))))

;;; Copying families share one dense destination cursor. Keeping it in a mixin
;;; gives the common scanner a declared slot rather than a cross-file name.
(defclass bump-scanning ()
  ((scan :type (integer 0 #x10000000000000000) :initform 0 :accessor scan-cursor)))

(defun next-bump-scan-object (collector buffer)
  (let ((cursor (scan-cursor collector))
        (model (collector-model collector)))
    (if (< cursor (bump-cursor buffer))
        (let ((reference (reference-at model cursor)))
          (setf (scan-cursor collector) (+ cursor (object-span model reference)))
          (values reference t))
        (values nil nil))))

(defun %bump-reserve-cas (allocator bytes)
  (declare (type fixnum bytes))
  (let ((cword (%bump-cursor-word allocator))
        (limit (allocator-limit allocator)))
    (declare (type (simple-array (unsigned-byte 64) (1)) cword))
    (loop
      (let ((start (aref cword 0)))
        (declare (type (unsigned-byte 64) start))
        (when (> bytes (- limit start))
          (return (values nil nil)))
        (let ((next (the (unsigned-byte 64) (+ start bytes))))
          (when (= start (cas-u64-vector cword 0 start next))
            (stratum-atomic-or (bump-starts-stratum allocator) (%bump-start-index allocator start) 1)
            (adjust-allocated-count allocator 1)
            (return (values start t))))))))

(defmethod reserve ((allocator bump-allocator) bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (unless (eq t (allocation-request-valid-p allocator bytes))
    (error "Invalid allocation extent"))
  (%bump-reserve-cas allocator bytes))

(defmethod lease-tlab-span ((allocator bump-allocator) min-bytes target-bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (let ((quantum (allocation-quantum (allocator-model allocator)))
        (cword (%bump-cursor-word allocator))
        (limit (allocator-limit allocator)))
    (declare (type (simple-array (unsigned-byte 64) (1)) cword))
    (unless (and (typep min-bytes 'fixnum) (plusp min-bytes)
                 (typep target-bytes 'fixnum) (<= min-bytes target-bytes)
                 (zerop (logand min-bytes (1- quantum)))
                 (zerop (logand target-bytes (1- quantum))))
      (error "Invalid TLAB span request"))
    (loop
      (let* ((start (aref cword 0))
             (avail (- limit start)))
        (declare (type (unsigned-byte 64) start))
        (when (< avail min-bytes)
          (return (values 0 0 nil)))
        (let* ((grant (min target-bytes avail))
               (next (the (unsigned-byte 64) (+ start grant))))
          (when (= start (cas-u64-vector cword 0 start next))
            (return (values start next t))))))))

(defmethod tlab-publish-object ((allocator bump-allocator) address bytes)
  (declare (ignore bytes))
  (stratum-atomic-or (bump-starts-stratum allocator) (%bump-start-index allocator address) 1)
  (adjust-allocated-count allocator 1)
  address)

(defmethod retire-tlab-span ((allocator bump-allocator) cursor limit &optional owner)
  (require-access (allocator-domain allocator) owner)
  (let ((cword (%bump-cursor-word allocator)))
    (declare (type (simple-array (unsigned-byte 64) (1)) cword))
    (unless (<= (allocator-base allocator) cursor limit (bump-cursor allocator))
      (error "Retired TLAB span lies outside bump allocator"))
    ;; Lock-free top-of-bump TLAB rewind via single CAS!
    (cas-u64-vector cword 0 (the (unsigned-byte 64) limit) (the (unsigned-byte 64) cursor)))
  (values))

(defmethod next-allocated ((allocator bump-allocator) cursor)
  (if (< cursor (bump-cursor allocator))
      (let* ((model (allocator-model allocator))
             (reference (reference-at model cursor)))
        (values reference (+ cursor (object-span model reference)) t))
      (values nil cursor nil)))

(defmethod allocator-start-p ((allocator bump-allocator) address)
  (declare (type (unsigned-byte 64) address))
  (and (in-allocator-p allocator address)
       (let ((raw-diff (- address (allocator-base allocator))))
         (when (<= raw-diff most-positive-fixnum)
           (let ((diff raw-diff)
                 (shift (%bump-quantum-shift allocator)))
             (declare (type fixnum diff shift))
             (if (>= shift 0)
                 (and (zerop (logand diff (%bump-quantum-mask allocator)))
                      (= 1 (stratum-ref (bump-starts-stratum allocator) (ash diff (- shift)))))
                 (multiple-value-bind (idx rem)
                     (truncate diff (allocation-quantum (allocator-model allocator)))
                   (and (zerop rem)
                        (= 1 (stratum-ref (bump-starts-stratum allocator) idx))))))))))

(defun reset-bump (allocator owner)
  "Bulk retirement after the last source reference has been repaired."
  (require-access (allocator-domain allocator) owner)
  (retire-region (allocator-model allocator) (allocator-base allocator) (bump-cursor allocator))
  (reset-shared-stratum (bump-starts-stratum allocator))
  (setf (bump-cursor allocator) (allocator-base allocator))
  (%set-allocated-count allocator 0))

(defclass bounded-bump-allocator (bump-allocator) ())

(defgeneric %require-bounded-bump-allocator (allocator))
(defmethod %require-bounded-bump-allocator ((allocator bounded-bump-allocator)) allocator)
(defmethod %require-bounded-bump-allocator (allocator)
  (declare (ignore allocator))
  (error "Bounded buffer construction requires a bounded bump allocator"))

(defun make-bounded-bump-allocator (model base limit object-limit
                                    &key requests (class 'bounded-bump-allocator))
  (unless (and (typep object-limit 'fixnum) (plusp object-limit)
               (zerop (mod object-limit (allocation-quantum model))))
    (error "Invalid young-buffer object limit"))
  (when (and requests (/= object-limit (request-maximum requests)))
    (error "Object limit must be the request language's canonical maximum"))
  (let ((allocator (make-instance class
                                  :model model :base base :limit limit :cursor base
                                  :requests (or requests
                                                (make-quantized-requests
                                                 (allocation-quantum model)
                                                 (allocation-quantum model)
                                                 object-limit)))))
    (admit-allocator (%require-bounded-bump-allocator allocator))))

;;; ---------------------------------------------------------------------------
;;; Segregated Fixed-Cell Pool Allocator (Free Chain Lives in Free Cells)
;;; ---------------------------------------------------------------------------
(defclass pool-allocator (allocator)
  ((stride       :type (and fixnum (integer 1 *)) :initarg :stride :reader pool-stride)
   (stride-shift :type fixnum :initform -1 :accessor %pool-stride-shift)
   (stride-mask  :type fixnum :initform 0 :accessor %pool-stride-mask)
   (capacity     :type (and fixnum (integer 1 *)) :initarg :capacity :reader pool-capacity)
   (free-head    :type (or null address) :initarg :free-head :accessor %pool-free-head)))

(defmethod allocator-start-stride ((allocator pool-allocator)) (pool-stride allocator))
(defmethod allocation-capacity ((allocator pool-allocator)) (pool-capacity allocator))
(defmethod allocator-reclaimable-p ((allocator pool-allocator)) t)

(defmethod admit-allocator :before ((allocator pool-allocator))
  (let ((stride (pool-stride allocator)))
    (when (power-of-two-p stride)
      (setf (%pool-stride-shift allocator) (power-of-two-shift stride)
            (%pool-stride-mask allocator) (1- stride))))
  (unless (and (slot-boundp allocator 'requests)
               (%request-language-p (allocator-requests allocator))
               (<= (request-maximum (allocator-requests allocator)) (pool-stride allocator)))
    (error "Pool request language exceeds its physical cell stride")))

(defgeneric %require-pool-allocator (allocator))
(defmethod %require-pool-allocator ((allocator pool-allocator)) allocator)
(defmethod %require-pool-allocator (allocator)
  (declare (ignore allocator))
  (error "Pool construction requires a pool allocator class"))

(defun make-pool-allocator (model base limit stride &key (class 'pool-allocator) requests)
  (validate-extent model base limit)
  (unless (and (typep stride 'fixnum) (plusp stride)
               (<= (free-cell-minimum-span model) stride)
               (zerop (mod stride (allocation-quantum model)))
               (zerop (mod (- limit base) stride)))
    (error "Invalid pool cell geometry"))
  (let ((allocator
          (%require-pool-allocator
           (make-instance class
                          :model model :base base :limit limit
                          :stride stride
                          :capacity (exact-stride-index limit base stride)
                          :free-head base
                          :requests (or requests
                                        (make-quantized-requests (allocation-quantum model)
                                                                 (allocation-quantum model) stride))))))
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
  (let ((address (%pool-free-head allocator)))
    (if address
        (let ((next (free-cell-next (allocator-model allocator) address)))
          (prepare-pool-reservation allocator address owner)
          (setf (%pool-free-head allocator) next)
          (adjust-allocated-count allocator 1)
          (values address t))
        (values nil nil))))

(defun %pool-aligned-offset-p (allocator address)
  (declare (type (unsigned-byte 64) address))
  (let ((raw-diff (- address (allocator-base allocator))))
    (when (<= raw-diff most-positive-fixnum)
      (let ((diff raw-diff)
            (shift (%pool-stride-shift allocator)))
        (declare (type fixnum diff shift))
        (zerop (if (>= shift 0)
                   (logand diff (%pool-stride-mask allocator))
                   (mod diff (pool-stride allocator))))))))

(defmethod allocator-start-p ((allocator pool-allocator) address)
  (and (in-allocator-p allocator address)
       (%pool-aligned-offset-p allocator address)
       (not (free-cell-p (allocator-model allocator) address))))

(defmethod next-allocated ((allocator pool-allocator) cursor)
  (let ((model (allocator-model allocator))
        (stride (pool-stride allocator)))
    (loop for address from cursor below (allocator-limit allocator) by stride
          unless (free-cell-p model address)
            do (return (values (reference-at model address) (+ address stride) t))
          finally (return (values nil (allocator-limit allocator) nil)))))

(defmethod release-object ((allocator pool-allocator) reference owner)
  (require-protection (allocator-domain allocator) owner)
  (multiple-value-bind (address pointer) (reference-address (allocator-model allocator) reference)
    (unless (and pointer
                 (in-allocator-p allocator address)
                 (%pool-aligned-offset-p allocator address)
                 (not (free-cell-p (allocator-model allocator) address)))
      (error "Not a current cell of this pool"))
    (initialize-free-cell (allocator-model allocator) address (%pool-free-head allocator))
    (setf (%pool-free-head allocator) address)
    (adjust-allocated-count allocator -1)))
