(in-package #:clamsara)

;;; A dense interval is its own inventory. The model can advance through it;
;;; there is no per-object start, extent, or encoded-reference vector.

(defclass bump-allocator (allocator)
  ((cursor :initarg :cursor :reader bump-cursor)))

(defun make-bump-allocator (model base limit)
  (admit-allocator
   (make-instance 'bump-allocator :model model :base base :limit limit :cursor base)))

(defmethod allocation-capacity ((allocator bump-allocator))
  (/ (- (allocator-limit allocator) (allocator-base allocator))
     (allocation-quantum (allocator-model allocator))))

(defmethod reserve ((allocator bump-allocator) bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (unless (eq t (allocation-request-valid-p allocator bytes)) (error "Invalid allocation extent"))
  (let ((start (bump-cursor allocator)))
    (if (<= bytes (- (allocator-limit allocator) start))
        (progn
          (incf (slot-value allocator 'cursor) bytes)
          (incf (slot-value allocator 'count))
          (values start t))
        (values nil nil))))

(defmethod next-allocated ((allocator bump-allocator) cursor)
  (if (< cursor (bump-cursor allocator))
      (let* ((model (allocator-model allocator))
             (reference (reference-at model cursor)))
        (values reference (+ cursor (object-span model reference)) t))
      (values nil cursor nil)))

(defun reset-bump (allocator owner)
  "Bulk retirement after the last source reference has been repaired."
  (require-access (allocator-domain allocator) owner)
  (retire-region (allocator-model allocator) (allocator-base allocator) (bump-cursor allocator))
  (setf (slot-value allocator 'cursor) (allocator-base allocator)
        (slot-value allocator 'count) 0))

(defclass bounded-bump-allocator (bump-allocator)
  ((object-limit :initarg :object-limit :reader buffer-object-limit)))

(defun make-bounded-bump-allocator (model base limit object-limit)
  (unless (and (typep object-limit 'fixnum) (plusp object-limit)
               (zerop (mod object-limit (allocation-quantum model))))
    (error "Invalid young-buffer object limit"))
  (admit-allocator
   (make-instance 'bounded-bump-allocator :model model :base base :limit limit
                  :cursor base :object-limit object-limit)))

(defmethod allocation-request-valid-p ((allocator bounded-bump-allocator) bytes)
  (let ((valid (call-next-method)))
    (if (eq valid t) (<= bytes (buffer-object-limit allocator)) valid)))

;;; The first concrete nonmoving allocator is a segregated fixed-cell pool.
;;; Its free chain lives in its free cells. Sweep uses this same physical
;;; inventory, not a collector-maintained object bank. Different allocators
;;; can implement NEXT-ALLOCATED/RELEASE-OBJECT without inheriting this format.

(defclass pool-allocator (allocator)
  ((stride :initarg :stride :reader pool-stride)
   (capacity :initarg :capacity :reader pool-capacity)
   (free-head :initarg :free-head)))

(defmethod allocation-capacity ((allocator pool-allocator)) (pool-capacity allocator))

(defun make-pool-allocator (model base limit stride &key (class 'pool-allocator))
  (validate-extent model base limit)
  (unless (and (typep stride 'fixnum) (plusp stride)
               (<= (free-cell-minimum-span model) stride)
               (zerop (mod stride (allocation-quantum model)))
               (zerop (mod (- limit base) stride)))
    (error "Invalid pool cell geometry"))
  (let ((allocator
          (make-instance class :model model :base base :limit limit
                         :stride stride :capacity (/ (- limit base) stride) :free-head base)))
    (unless (typep allocator 'pool-allocator) (error "Pool construction requires a pool allocator class"))
    (admit-allocator allocator)
    (loop for address from base below limit by stride
          for next = (+ address stride)
          do (initialize-free-cell model address (if (< next limit) next nil)))
    allocator))

(defmethod prepare-pool-reservation ((allocator pool-allocator) address owner)
  (declare (ignore address owner)))

(defmethod allocation-request-valid-p ((allocator pool-allocator) bytes)
  (let ((valid (call-next-method)))
    (if (eq valid t) (<= bytes (pool-stride allocator)) valid)))

(defmethod reserve ((allocator pool-allocator) bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (unless (eq t (allocation-request-valid-p allocator bytes))
    (error "Object does not fit this segregated pool"))
  (let ((address (slot-value allocator 'free-head)))
    (if address
        (let ((next (free-cell-next (allocator-model allocator) address)))
          (prepare-pool-reservation allocator address owner)
          (setf (slot-value allocator 'free-head) next)
          (incf (slot-value allocator 'count))
          (values address t))
        (values nil nil))))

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
                 (zerop (mod (- address (allocator-base allocator)) (pool-stride allocator)))
                 (not (free-cell-p (allocator-model allocator) address)))
      (error "Not a current cell of this pool"))
    (initialize-free-cell (allocator-model allocator) address
                          (slot-value allocator 'free-head))
    (setf (slot-value allocator 'free-head) address)
    (decf (slot-value allocator 'count))))
