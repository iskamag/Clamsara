(in-package #:clamsara)

;;; ---------------------------------------------------------------------------
;;; Pluggable Forwarding Storage & Partial Collection Scopes (Concept 5)
;;;
;;; Forwarding is decoupled from OBJECT-MODEL:
;;;   - IN-HEADER-FORWARDING      (destructive; 0 extra bytes; STW movers)
;;;   - OFF-HEAP-FORWARDING-TABLE (nondestructive; atomic CAS over a Stratum;
;;;                                safe for C4 concurrent relocation!)
;;; ---------------------------------------------------------------------------

;; Low tag bit 0 marks an installed entry (all object addresses are >= 2-byte aligned,
;; preserving full 64-bit canonical x86-64 high-half kernel VAs like #xffff8000... losslessly!).
(defconstant +forwarding-present-bit+ #x1)
(defconstant +forwarding-addr-mask+   #xfffffffffffffffe)

(defclass forwarding-storage () ())

(defgeneric forwarding-lookup (storage reference)
  (:documentation "Return (VALUES target-address T) if REFERENCE is forwarded, else (VALUES NIL NIL)."))
(defgeneric forwarding-try-install (storage reference destination)
  (:documentation "Atomically install DESTINATION for REFERENCE.
Returns (VALUES winner-destination won-p)."))
(defgeneric forwarding-clear (storage)
  (:documentation "Reset forwarding table after epoch grace / retirement."))
(defgeneric forwarding-destructive-p (storage)
  (:documentation "True iff installing forwarding destroys the source object header."))
(defgeneric forwarding-charge (storage)
  (:documentation "Exact physical memory footprint in bytes of this forwarding storage."))

;;; 1. In-Header Forwarding (Destructive, 0 Extra Bytes — Cheney, GenImmix, G1, Iso)
(defclass in-header-forwarding (forwarding-storage destructive-stratum)
  ((model :type object-model :initarg :model :reader %in-header-model)))

(defun make-in-header-forwarding (model)
  (unless (typep model 'object-model)
    (error "IN-HEADER-FORWARDING requires an OBJECT-MODEL"))
  (make-instance 'in-header-forwarding :model model))

(defmethod forwarding-destructive-p ((s in-header-forwarding)) t)
(defmethod forwarding-charge ((s in-header-forwarding)) 0)
(defmethod forwarding-lookup ((s in-header-forwarding) reference)
  (forwarded-address (%in-header-model s) reference))
(defmethod forwarding-try-install ((s in-header-forwarding) reference destination)
  (try-install-forwarding (%in-header-model s) reference destination))
(defmethod forwarding-clear ((s in-header-forwarding)) s)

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

;;; ---------------------------------------------------------------------------
;;; Partial Collection Scope Protocol: (Scope C, Boundary Proof)
;;; ---------------------------------------------------------------------------
(defclass collection-scope () ())

(defgeneric scope-contains-address-p (scope address)
  (:documentation "True iff ADDRESS belongs to the collected subset C."))
(defgeneric scope-boundary-seed (scope visitor)
  (:documentation "Seed incoming boundary references from Outside(C) -> C into VISITOR."))
(defmethod scope-boundary-seed ((scope collection-scope) visitor)
  (declare (ignore visitor)) (values))

(defclass full-heap-scope (collection-scope) ())
(defun make-full-heap-scope () (make-instance 'full-heap-scope))
(defmethod scope-contains-address-p ((scope full-heap-scope) address)
  (declare (ignore address)) t)

(defclass allocator-scope (collection-scope)
  ((allocator :type allocator :initarg :allocator :reader %scope-allocator)
   (boundary-barrier :type (or null dirty-object-barrier) :initarg :boundary :initform nil)))

(defun make-allocator-scope (allocator &key boundary)
  (make-instance 'allocator-scope :allocator allocator :boundary boundary))

(defmethod scope-contains-address-p ((scope allocator-scope) address)
  (in-allocator-p (%scope-allocator scope) address))

(defmethod scope-boundary-seed ((scope allocator-scope) visitor)
  (let ((b (slot-value scope 'boundary-barrier)))
    (when b (map-dirty-objects b visitor))))

(defclass predicate-scope (collection-scope)
  ((contains-fn :type function :initarg :contains-fn)
   (seed-fn :type (or null function) :initarg :seed-fn :initform nil)))

(defun make-predicate-scope (contains-fn &key seed-fn)
  (make-instance 'predicate-scope :contains-fn contains-fn :seed-fn seed-fn))

(defmethod scope-contains-address-p ((scope predicate-scope) address)
  (funcall (slot-value scope 'contains-fn) address))

(defmethod scope-boundary-seed ((scope predicate-scope) visitor)
  (let ((fn (slot-value scope 'seed-fn)))
    (when fn (funcall fn visitor))))
