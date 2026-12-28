(in-package #:clamsara)

;;; Thin compatibility wrapper over CLAMSARA.STRATA:RADIX-SUMMARY-STRATUM
;;; (64-ary packed bit summary tower, eliminating the duplicate 32-ary tree).
(defconstant +index-word-bits+ 64)

(defclass index-set ()
  ((capacity :type (and fixnum (integer 0 *)) :initarg :capacity)
   (summary :type radix-summary-stratum :initarg :summary :reader index-set-summary)))

(defun make-index-set (capacity)
  (unless (and (typep capacity 'fixnum) (<= 0 capacity))
    (error "Invalid index set capacity"))
  (make-instance 'index-set
                 :capacity capacity
                 :summary (make-radix-summary-stratum
                           (make-host-bit-stratum (max 1 capacity)))))

(defun index-present-p (set index)
  (declare (type fixnum index))
  (and (< index (slot-value set 'capacity))
       (= 1 (stratum-ref (slot-value set 'summary) index))))

(defun index-set-empty-p (set)
  (or (zerop (slot-value set 'capacity))
      (not (nth-value 1 (stratum-next-set-cell (slot-value set 'summary) 0)))))

(defun write-index (set index value)
  (declare (type fixnum index) (type bit value))
  (setf (stratum-ref (slot-value set 'summary) index) value))

(defun pop-first-index (set)
  (let ((cap (slot-value set 'capacity))
        (summary (slot-value set 'summary)))
    (declare (type fixnum cap))
    (when (zerop cap)
      (return-from pop-first-index (values nil nil)))
    (multiple-value-bind (index present) (stratum-next-set-cell summary 0)
      (if (and present (< (the fixnum index) cap))
          (progn
            (setf (stratum-ref summary index) 0)
            (values index t))
          (values nil nil)))))

(defun clear-index-set (set)
  (stratum-clear (slot-value set 'summary))
  (values))
