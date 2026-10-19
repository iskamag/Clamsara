(in-package #:clamsara)

;;; This family has no young region. At settled boundaries mark1 means old;
;;; allocator birth and actual pointer writes share sparse incoming evidence.
(defclass sticky-pool-allocator (pool-allocator)
  ((family :initform nil)))
(defclass sticky-mark-sweep (mark-sweep)
  ((cards :initarg :cards :reader sticky-cards)))

(defun make-sticky-mark-sweep (allocator cards
                             &key (marks (make-bit-marks allocator))
                               (pending (make-pending-stack (allocation-capacity allocator))))
  (let ((family (make-instance 'sticky-mark-sweep :domain (allocator-domain allocator)
                               :model (allocator-model allocator) :allocator allocator
                               :marks marks :pending pending :cards cards)))
    (validate-binding family)
    family))

(defmethod validate-binding :before ((family sticky-mark-sweep))
  (let ((allocator (sweep-allocator family)) (model (collector-model family))
        (cards (sticky-cards family)))
    (require-access (collector-domain family) nil)
    (unless (and (typep allocator 'sticky-pool-allocator) (typep model 'remembering-model)
                 (eq allocator (slot-value cards 'allocator)) (eq cards (slot-value model 'cards))
                 (member allocator (slot-value (collector-domain family) 'allocators))
                 (= (slot-value (slot-value cards 'active) 'capacity) (pool-capacity allocator))
                 (= (slot-value (slot-value cards 'incoming) 'capacity) (pool-capacity allocator))
                 (birth-marks-cover-p (mark-storage-of family) allocator)
                 (card-set-empty-p (slot-value cards 'incoming))
                 (or (null (slot-value allocator 'family)) (eq (slot-value allocator 'family) family))
                 (or (null (slot-value cards 'collector)) (eq (slot-value cards 'collector) family)))
      (error "Sticky collection requires its own pool, facts and installed barrier"))
    (check-collection-user allocator family t)
    (check-collection-user (mark-storage-of family) family t)))

(defmethod validate-binding :after ((family sticky-mark-sweep))
  (let ((allocator (sweep-allocator family)) (cards (sticky-cards family)))
    (bind-collection-user allocator family t)
    (bind-collection-user (mark-storage-of family) family t)
    ;; Initial allocations are young, including ones created between card
    ;; attachment and this activation. Revalidation must preserve sticky age.
    (unless (slot-value allocator 'family)
      (clear-marks (mark-storage-of family))
      (seed-current-cards cards))
    (setf (slot-value allocator 'family) family (slot-value cards 'collector) family)))

(defmethod prepare-pool-reservation ((allocator sticky-pool-allocator) address owner)
  (let ((family (slot-value allocator 'family)))
    (unless (and family (null owner))
      (error "Sticky reservations are mutator births outside collection"))
    ;; All effects precede free-chain publication. A provider error may leave
    ;; metadata on this still-free cell, which collection must skip.
    (clear-object-mark (mark-storage-of family) address)
    (forget-reused-card (sticky-cards family) address)
    (set-remembered (sticky-cards family) address 1)))

(defmethod prepare-collection ((family sticky-mark-sweep))
  (let* ((cards (sticky-cards family)) (allocator (sweep-allocator family))
         (model (collector-model family)) (marks (mark-storage-of family)))
    (unless (card-set-empty-p (slot-value cards 'incoming))
      (error "Sticky nursery epoch is unsettled"))
    (prepare-marking family nil)
    ;; Complete the entry-age partition BEFORE any new mark. Old dirty
    ;; sources seed work once; young birth candidates remain for sweep.
    (loop
      (multiple-value-bind (index present) (pop-first-card (slot-value cards 'active))
        (unless present (return))
        (let ((address (+ (allocator-base allocator) (* index (pool-stride allocator)))))
          (unless (free-cell-p model address)
            (if (marked-p marks address)
                (push-pending (pending-storage-of family) (reference-at model address))
                (card-set-write (slot-value cards 'incoming) index 1))))))))

(defmethod finish-collection ((family sticky-mark-sweep))
  (let* ((allocator (sweep-allocator family)) (model (collector-model family))
         (marks (mark-storage-of family)) (young (slot-value (sticky-cards family) 'incoming)))
    (loop
      (multiple-value-bind (index present) (pop-first-card young)
        (unless present (return))
        (let ((address (+ (allocator-base allocator) (* index (pool-stride allocator)))))
          (unless (marked-p marks address)
            (release-object allocator (reference-at model address) family)))))))

(defun empty-card-set (set)
  (loop (unless (nth-value 1 (pop-first-card set)) (return))))

(defmethod collect-major-body ((family sticky-mark-sweep) roots)
  (let ((cards (sticky-cards family)))
    (unless (card-set-empty-p (slot-value cards 'incoming))
      (error "Sticky nursery epoch is unsettled"))
    (prepare-marking family t)
    ;; The full proof ignores dirty/birth sources, including old garbage.
    (map-root-references roots family)
    (drain-pending family)
    (release-unmarked (sweep-allocator family) (mark-storage-of family) family)
    (empty-card-set (slot-value cards 'active))))
