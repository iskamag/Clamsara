(in-package #:clamsara)

;;; Exact-object epochs and coarse dirty-object remembered storage implementations.
(defclass remembered-storage (write-barrier)
  ((allocator :type allocator :reader remembered-allocator)))
(defmethod barrier-covers-p ((barrier remembered-storage) (allocator allocator))
  (remembered-covers-p barrier allocator))
(defmethod initialize-write-barrier ((barrier remembered-storage))
  (seed-current-cards barrier))
(defgeneric remembered-covers-p (storage allocator)
  (:documentation "Cold exact-T proof of both epochs over ALLOCATOR's current
starts, including starts created by future reservations. Unknown refuses."))
(defmethod remembered-covers-p ((storage remembered-storage) (allocator allocator)) nil)
(defgeneric remembered-p (storage address))
(defgeneric set-remembered (storage address value &optional epoch)
  (:documentation "Set/clear a known start in :ACTIVE (default) or :INCOMING.
Repeated sets coalesce. A clear never changes the other epoch."))
(defgeneric remembered-empty-p (storage epoch))
(defgeneric next-remembered (storage epoch)
  (:documentation "Remove and return one known start, present-p; NIL,NIL when
empty. Entries may name subsequently freed cells; the consumer checks that.
Enumeration visits each remaining entry once; no order is promised."))
(defgeneric clear-remembered (storage epoch))
(defgeneric rotate-remembered (storage)
  (:documentation "Exchange active and incoming; incoming must be empty.
Afterwards incoming is the frozen entry population and active is empty."))
(defgeneric restore-remembered (storage)
  (:documentation "Undo ROTATE-REMEMBERED after an aborted preparation. Active
must be empty; no new evidence may have been recorded."))

(defun forget-reused-card (storage address)
  (set-remembered storage address 0 :active)
  (set-remembered storage address 0 :incoming))

(defun check-remembered-binding (storage allocator collector)
  (unless (and (typep storage 'remembered-storage)
               (eq (remembered-allocator storage) allocator)
               (eq t (remembered-covers-p storage allocator))
               (or (null (slot-value storage 'collector))
                   (eq (slot-value storage 'collector) collector)))
    (error "Remembered storage lacks coverage or belongs to another family")))
(defun bind-remembered-user (storage collector)
  (setf (slot-value storage 'collector) collector))

(defun bind-object-cards (model storage)
  "Install exact-object remembered storage through the common write barrier."
  (unless (typep storage 'remembered-storage) (error "Expected remembered storage"))
  (bind-write-barrier model storage))

(defun seed-current-cards (storage)
  (let* ((allocator (remembered-allocator storage)) (model (allocator-model allocator))
         (cursor (allocator-base allocator)))
    (loop
      (multiple-value-bind (reference next present) (next-allocated allocator cursor)
        (unless present (return))
        (setf cursor next)
        (set-remembered storage (reference-address model reference) 1)))))

;;; Object cards backed by CLAMSARA.STRATA:DOUBLE-BUFFERED-STRATUM-PAIR over
;;; two private RADIX-SUMMARY-STRATUM views (FRONT = :ACTIVE, BACK = :INCOMING).
(defclass object-cards (remembered-storage)
  ((pair :type double-buffered-stratum-pair :initarg :pair :reader object-cards-pair)))

(defun make-object-cards (allocator)
  (require-access (allocator-domain allocator) nil)
  (unless (typep allocator 'pool-allocator) (error "Object cards require pool geometry"))
  (let ((cap (pool-capacity allocator)))
    (make-instance 'object-cards
                   :allocator allocator
                   :pair (make-double-buffered-stratum-pair
                          (make-radix-summary-stratum (make-host-bit-stratum cap))
                          (make-radix-summary-stratum (make-host-bit-stratum cap))))))

(defun card-epoch (storage epoch)
  (let ((pair (slot-value storage 'pair)))
    (ecase epoch
      (:active (pair-front pair))
      (:incoming (pair-back pair)))))

(defun card-index (storage address)
  (let ((allocator (remembered-allocator storage)))
    (exact-stride-index address (allocator-base allocator) (pool-stride allocator))))

(defmethod remembered-covers-p ((storage object-cards) (allocator pool-allocator))
  (let* ((pair (slot-value storage 'pair))
         (front (pair-front pair))
         (back (pair-back pair)))
    (and (eq allocator (remembered-allocator storage))
         (not (eq front back))
         (= (stratum-cell-count front) (pool-capacity allocator))
         (= (stratum-cell-count back) (pool-capacity allocator)))))

(defmethod remembered-p ((storage object-cards) address)
  (= 1 (stratum-ref (card-epoch storage :active) (card-index storage address))))

(defmethod set-remembered ((storage object-cards) address value &optional (epoch :active))
  (setf (stratum-ref (card-epoch storage epoch) (card-index storage address)) value))

(defmethod remembered-empty-p ((storage object-cards) epoch)
  (not (nth-value 1 (stratum-next-set-cell (card-epoch storage epoch) 0))))

(defmethod next-remembered ((storage object-cards) epoch)
  (let ((summary (card-epoch storage epoch)))
    (multiple-value-bind (index present) (stratum-next-set-cell summary 0)
      (if present
          (progn
            (setf (stratum-ref summary index) 0)
            (values (+ (allocator-base (remembered-allocator storage))
                       (* (the fixnum index) (pool-stride (remembered-allocator storage))))
                    t))
          (values nil nil)))))

(defmethod clear-remembered ((storage object-cards) epoch)
  (stratum-clear (card-epoch storage epoch))
  (values))

(defun %reopen-private-summary (summary)
  ;; Private radix-summary-stratum backings can be reopened cleanly after flip-stratum
  ;; seals the previous front so destructive NEXT-REMEMBERED / FORGET-REUSED-CARD remain valid.
  (setf (stratum-phase (summary-backing summary)) :open))

(defmethod rotate-remembered ((storage object-cards))
  (unless (remembered-empty-p storage :incoming)
    (error "Remembered epoch is unsettled"))
  (let ((pair (slot-value storage 'pair)))
    (flip-stratum pair)
    (%reopen-private-summary (pair-back pair)))
  storage)

(defmethod restore-remembered ((storage object-cards))
  (unless (remembered-empty-p storage :active)
    (error "Remembered storage has active evidence"))
  (let ((pair (slot-value storage 'pair)))
    (flip-stratum pair)
    (%reopen-private-summary (pair-back pair)))
  storage)

(defmethod remember-store ((storage object-cards) address)
  (let ((allocator (remembered-allocator storage)))
    (when (in-allocator-p allocator address)
      (let ((diff (- address (allocator-base allocator)))
            (shift (slot-value allocator 'stride-shift)))
        (declare (type fixnum diff shift))
        (setf (stratum-ref (card-epoch storage :active)
                           (if (>= shift 0)
                               (ash diff (- shift))
                               (floor diff (pool-stride allocator))))
              1)))))
