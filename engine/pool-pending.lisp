(in-package #:clamsara)

;;; One gray bit per actual pool cell, separate from liveness/age marks. The
;;; allocator geometry and model remain stable throughout this cold binding.
(defclass pool-pending (pending-storage)
  ((allocator :type pool-allocator :initarg :allocator)
   (gray :type index-set :initarg :gray)))

(defun make-pool-pending (allocator)
  (unless (typep allocator 'pool-allocator)
    (error "Pool pending storage requires a pool allocator"))
  (require-access (allocator-domain allocator) nil)
  (unless (member allocator (slot-value (allocator-domain allocator) 'allocators))
    (error "Pool pending storage requires an admitted allocator"))
  (make-instance 'pool-pending :allocator allocator
                 :gray (make-index-set (pool-capacity allocator))))

(defmethod pending-capacity ((storage pool-pending))
  (slot-value (slot-value storage 'gray) 'capacity))
(defmethod pending-covers-p ((storage pool-pending) (allocator pool-allocator))
  (and (eq allocator (slot-value storage 'allocator))
       (= (pending-capacity storage) (pool-capacity allocator))))
(defmethod reset-pending ((storage pool-pending))
  (clear-index-set (slot-value storage 'gray)))
(defmethod push-pending ((storage pool-pending) reference address)
  (declare (ignore reference))
  (let ((allocator (slot-value storage 'allocator)))
    (write-index (slot-value storage 'gray)
                 (exact-stride-index address (allocator-base allocator) (pool-stride allocator)) 1)))
(defmethod pop-pending ((storage pool-pending))
  (multiple-value-bind (index present) (pop-first-index (slot-value storage 'gray))
    (if present
        (let ((allocator (slot-value storage 'allocator)))
          (values (reference-at (allocator-model allocator)
                                (+ (allocator-base allocator) (* index (pool-stride allocator)))) t))
        (values nil nil))))

(defmethod make-pending-storage ((allocator pool-allocator))
  (make-pool-pending allocator))
