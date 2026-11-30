(in-package #:clamsara)

;;; A bounded work frontier, independent of the family's discovery facts and
;;; allocation inventory. The family admits provider coverage and owns marks.
(defclass bounded-marking ()
  ((work :type pending-storage :initarg :work)
   (queued :type (and fixnum (integer 0 *)) :initform 0)
   (rescan :type boolean :initform nil)))

(defgeneric rescan-marked-objects (marking)
  (:documentation "Scan every retained marked object in the protected population.
Called when bounded work overflowed; scanning must permit repeated visits.
First discoveries must use ENQUEUE-MARKED, including discoveries in this pass.
The family supplies its authoritative inventory; no second inventory is built."))

(defun reset-marking-work (marking)
  "Discard prior work at a protected phase boundary; the family resets marks."
  (reset-pending (slot-value marking 'work))
  (setf (slot-value marking 'queued) 0 (slot-value marking 'rescan) nil))

(defun enqueue-marked (marking reference address)
  "Schedule a first discovery after its retained mark is published.
Call once per address in this phase. Keep the scan reference valid until the
work closes. Overflow defers scanning; it does not undo or complete the mark."
  (let ((work (slot-value marking 'work)))
    (if (< (slot-value marking 'queued) (pending-capacity work))
        (progn (push-pending work reference address)
               (incf (slot-value marking 'queued)))
        (setf (slot-value marking 'rescan) t))))

(defmethod next-pending-object ((marking bounded-marking))
  (multiple-value-bind (reference present) (pop-pending (slot-value marking 'work))
    (when present (decf (slot-value marking 'queued)))
    (values reference present)))

(defun finish-marking-work (marking)
  "Close queued and deferred tracing before reclamation or source retirement.
Termination requires a finite protected population and monotonic first marks.
Stock families bind work storage for every possible start, so this drains once;
an explicitly smaller provider defers overflowing discoveries to inventory
rescans. No work array is grown and no recursive trace is used."
  (loop
    (drain-pending marking)
    (unless (slot-value marking 'rescan) (return))
    (setf (slot-value marking 'rescan) nil)
    (rescan-marked-objects marking)))
