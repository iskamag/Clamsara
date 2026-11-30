(in-package #:clamsara)

;;; One gray bit per actual pool cell, separate from liveness/age marks. The
;;; allocator identity and geometry remain stable throughout this cold binding.
(defclass pool-pending (region-pending-storage) ())

(defun make-pool-pending (allocator)
  (unless (typep allocator 'pool-allocator)
    (error "Pool pending storage requires a pool allocator"))
  (make-region-pending (vector allocator) :class 'pool-pending))

(defmethod make-pending-storage ((allocator pool-allocator))
  (make-pool-pending allocator))
