(in-package #:clamsara)

;;; A bounded work frontier, independent of the family's discovery facts and
;;; allocation inventory. The family admits provider coverage and owns marks.
(defclass bounded-marking ()
  ((work   :type pending-storage :initarg :work :reader marking-work)
   (queued :type (and fixnum (integer 0 *)) :initform 0 :accessor %marking-queued)
   (rescan :type boolean :initform nil :accessor %marking-rescan)))

(defgeneric rescan-marked-objects (marking)
  (:documentation "Scan every retained marked object in the protected population.
Called when bounded work overflowed; scanning must permit repeated visits.
First discoveries must use ENQUEUE-MARKED, including discoveries in this pass.
The family supplies its authoritative inventory; no second inventory is built."))

(defun reset-marking-work (marking)
  "Discard prior work at a protected phase boundary; the family resets marks."
  (reset-pending (marking-work marking))
  (setf (%marking-queued marking) 0
        (%marking-rescan marking) nil))

(defun enqueue-marked (marking reference address)
  "Schedule a first discovery after its retained mark is published.
Call once per address in this phase. Keep the scan reference valid until the
work closes. Overflow defers scanning; it does not undo or complete the mark."
  (let ((work (marking-work marking)))
    (if (< (%marking-queued marking) (pending-capacity work))
        (progn
          (push-pending work reference address)
          (incf (%marking-queued marking)))
        (setf (%marking-rescan marking) t))))

(defmethod next-pending-object ((marking bounded-marking))
  (multiple-value-bind (reference present) (pop-pending (marking-work marking))
    (when present (decf (%marking-queued marking)))
    (values reference present)))

(defun finish-marking-work (marking)
  "Close queued and deferred tracing before reclamation or source retirement.
Termination requires a finite protected population and monotonic first marks.
Stock families bind work storage for every possible start, so this drains once;
an explicitly smaller provider defers overflowing discoveries to inventory
rescans. No work array is grown and no recursive trace is used."
  (loop
    (drain-pending marking)
    (unless (%marking-rescan marking) (return))
    (setf (%marking-rescan marking) nil)
    (rescan-marked-objects marking)))
