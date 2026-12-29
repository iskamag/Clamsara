(in-package #:clamsara)

;;; ---------------------------------------------------------------------------
;;; Off-Heap Forwarding Table & Partial Collection Scopes (Concept 5)
;;;
;;; Core FORWARDING-STORAGE protocol and IN-HEADER-FORWARDING live in
;;; engine/protocol.lisp so moving classic collectors use them directly.
;;; This file provides:
;;;   - OFF-HEAP-FORWARDING-TABLE (nondestructive; atomic CAS over a Stratum;
;;;                                safe for C4 concurrent relocation!)
;;;   - COLLECTION-SCOPE protocol (FULL-HEAP, ALLOCATOR, PREDICATE)
;;; ---------------------------------------------------------------------------

;; Low tag bit 0 marks an installed entry (all object addresses are >= 2-byte aligned,
;; preserving full 64-bit canonical x86-64 high-half kernel VAs like #xffff8000... losslessly!).
(defconstant +forwarding-present-bit+ #x1)
(defconstant +forwarding-addr-mask+   #xfffffffffffffffe)

;;; 2. Off-Heap Forwarding Table (Nondestructive, Atomic CAS over Stratum — C4!)
(defclass off-heap-forwarding-table (forwarding-storage nondestructive-stratum)
  ((model :type object-model :initarg :model :reader %off-heap-model)
   (indexer :type granule-indexer :initarg :indexer :reader forwarding-table-indexer)
   (stratum :type atomic-stratum :initarg :stratum :reader forwarding-table-stratum)))

(defun make-off-heap-forwarding-table (model indexer &optional stratum)
  "Construct a nondestructive atomic off-heap forwarding table over INDEXER.
Defaults to a shared HOST-WORD-STRATUM; callers may pass a VA-WORD-STRATUM or
demand-paged VA-SPARSE-WORD-STRATUM."
  (unless (and (typep model 'object-model) (typep indexer 'granule-indexer))
    (error "OFF-HEAP-FORWARDING-TABLE requires an OBJECT-MODEL and GRANULE-INDEXER"))
  (let ((st (or stratum (make-host-word-stratum (indexer-granule-count indexer) :shared-p t))))
    (unless (and (typep st 'atomic-stratum)
                 (not (stratum-destructive-p st))
                 (= (stratum-cell-count st) (indexer-granule-count indexer)))
      (error "OFF-HEAP-FORWARDING-TABLE requires a matching nondestructive ATOMIC-STRATUM"))
    (make-instance 'off-heap-forwarding-table :model model :indexer indexer :stratum st)))

(defmethod forwarding-destructive-p ((s off-heap-forwarding-table)) nil)
(defmethod forwarding-charge ((s off-heap-forwarding-table))
  (stratum-charge (forwarding-table-stratum s)))

(defmethod forwarding-lookup ((s off-heap-forwarding-table) reference)
  (multiple-value-bind (addr ptr) (reference-address (%off-heap-model s) reference)
    (unless ptr (return-from forwarding-lookup (values nil nil)))
    (multiple-value-bind (idx ok) (indexer-address->index (forwarding-table-indexer s) addr)
      (unless ok (return-from forwarding-lookup (values nil nil)))
      (let ((word (stratum-ref (forwarding-table-stratum s) idx)))
        (declare (type (unsigned-byte 64) word))
        (if (logbitp 0 word)
            (values (logandc2 word +forwarding-present-bit+) t)
            (values nil nil))))))

(defmethod forwarding-try-install ((s off-heap-forwarding-table) reference destination)
  (declare (type (unsigned-byte 64) destination))
  (unless (zerop (logand destination +forwarding-present-bit+))
    (error "Forwarding destination address must be aligned (bit 0 clear)"))
  (multiple-value-bind (addr ptr) (reference-address (%off-heap-model s) reference)
    (unless ptr (error "Cannot forward non-pointer reference"))
    (multiple-value-bind (idx ok) (indexer-address->index (forwarding-table-indexer s) addr)
      (unless ok (error "Source address outside off-heap forwarding table coverage"))
      (let ((encoded (logior +forwarding-present-bit+ destination)))
        (multiple-value-bind (obs won) (stratum-cas (forwarding-table-stratum s) idx 0 encoded)
          (if won
              (values destination t)
              (values (logandc2 obs +forwarding-present-bit+) nil)))))))

(defmethod forwarding-clear ((s off-heap-forwarding-table))
  (let ((st (forwarding-table-stratum s)))
    (when (eq (stratum-phase st) :open)
      (seal-stratum st))
    (when (eq (stratum-phase st) :in-use)
      (retire-stratum st))
    (stratum-clear st))
  s)

(defmethod forwarding-clear-range ((s off-heap-forwarding-table) base limit)
  (let* ((idxr (forwarding-table-indexer s))
         (st (forwarding-table-stratum s))
         (n (stratum-cell-count st)))
    (multiple-value-bind (i0 ok0) (indexer-address->index idxr base)
      (when ok0
        (let ((i1 (multiple-value-bind (e oke) (indexer-address->index idxr limit)
                    (if oke e n))))
          (declare (type fixnum i0 i1))
          (loop for i of-type fixnum from i0 below (min i1 n) do
            (unless (zerop (stratum-ref st i))
              (setf (stratum-ref st i) 0)))))))
  s)

;;; ---------------------------------------------------------------------------
;;; Partial Collection Scope Protocol: (Scope C, Boundary Proof)
;;; ---------------------------------------------------------------------------
(defclass collection-scope () ())

(defgeneric scope-contains-address-p (scope address)
  (:documentation "True iff ADDRESS belongs to the collected subset C."))
(defgeneric scope-boundary-seed (scope fn)
  (:documentation "Invoke downward closure FN(reference) for incoming boundary references from Outside(C) -> C."))
(defmethod scope-boundary-seed ((scope collection-scope) fn)
  (declare (ignore fn)) (values))

(defclass full-heap-scope (collection-scope) ())
(defun make-full-heap-scope () (make-instance 'full-heap-scope))
(defmethod scope-contains-address-p ((scope full-heap-scope) address)
  (declare (ignore address)) t)

(defclass allocator-scope (collection-scope)
  ((allocator :type allocator :initarg :allocator :reader %scope-allocator)
   (boundary-barrier :type (or null dirty-object-barrier) :initarg :boundary :initform nil
                     :reader %scope-boundary-barrier)))

(defun make-allocator-scope (allocator &key boundary)
  (make-instance 'allocator-scope :allocator allocator :boundary boundary))

(defmethod scope-contains-address-p ((scope allocator-scope) address)
  (in-allocator-p (%scope-allocator scope) address))

(defmethod scope-boundary-seed ((scope allocator-scope) fn)
  (let ((b (%scope-boundary-barrier scope)))
    (when b (map-dirty-objects b fn))))

(defclass predicate-scope (collection-scope)
  ((contains-fn :type function :initarg :contains-fn :reader %scope-contains-fn)
   (seed-fn :type (or null function) :initarg :seed-fn :initform nil :reader %scope-seed-fn)))

(defun make-predicate-scope (contains-fn &key seed-fn)
  (make-instance 'predicate-scope :contains-fn contains-fn :seed-fn seed-fn))

(defmethod scope-contains-address-p ((scope predicate-scope) address)
  (funcall (%scope-contains-fn scope) address))

(defmethod scope-boundary-seed ((scope predicate-scope) fn)
  (let ((sfn (%scope-seed-fn scope)))
    (when sfn (funcall sfn fn))))
