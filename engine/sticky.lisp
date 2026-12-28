(in-package #:clamsara)

;;; This family has no young region. At settled boundaries mark1 means old;
;;; allocator birth and actual pointer writes share sparse incoming evidence.
(defclass sticky-pool-allocator (pool-allocator)
  ((family :type (or null sticky-mark-sweep) :initform nil)))

;;; Preallocated read-only root validator so root-domain / root-provider errors
;;; fail BEFORE BEGIN-COLLECTION-MUTATION and BEFORE any card drain.
(defclass sticky-root-validator ()
  ((family :type sticky-mark-sweep :initarg :family)))
(defmethod visitor-domain ((validator sticky-root-validator))
  (collector-domain (slot-value validator 'family)))
(defmethod visit-reference ((validator sticky-root-validator) owner location)
  (let ((model (collector-model (slot-value validator 'family))))
    (reference-address model (load-reference owner location)))
  nil)

(defclass sticky-mark-sweep (mark-sweep)
  ((cards :type remembered-storage :initarg :cards :reader sticky-cards)
   (root-validator :type sticky-root-validator :initarg :root-validator)))

(defun initialize-sticky (family)
  (let* ((allocator (sweep-allocator family)) (model (collector-model family))
         (marks (mark-storage-of family)) (cards (sticky-cards family)))
    (require-access (collector-domain family) nil)
    (check-admitted-allocator family allocator)
    (unless (and (typep allocator 'sticky-pool-allocator)
                 (typep model 'remembering-model)
                 (eq allocator (remembered-allocator cards)) (eq cards (slot-value model 'cards))
                 (birth-marks-cover-p marks allocator)
                 (remembered-empty-p cards :incoming)
                 (or (null (slot-value allocator 'family)) (eq (slot-value allocator 'family) family)))
      (error "Sticky collection requires its own pool, facts and installed barrier"))
    (check-remembered-binding cards allocator family)
    (check-collection-user allocator family t)
    (check-collection-user marks family t)
    (bind-collection-user allocator family t)
    (bind-collection-user marks family t)
    ;; Revalidation must preserve sticky age instead of reseeding the nursery.
    (unless (slot-value allocator 'family)
      (clear-marks marks)
      (seed-current-cards cards))
    (setf (slot-value allocator 'family) family)
    (bind-remembered-user cards family)))

(defun make-sticky-mark-sweep (allocator cards
                             &key (marks (make-bit-marks allocator))
                               (pending (make-pending-storage allocator)))
  (let ((family (make-instance 'sticky-mark-sweep :domain (allocator-domain allocator)
                               :model (allocator-model allocator) :allocator allocator
                               :marks marks :work pending :cards cards)))
    (setf (slot-value family 'root-validator)
          (make-instance 'sticky-root-validator :family family))
    (validate-binding family)
    (check-mark-sweep family)
    (initialize-sticky family)
    (bind-mark-sweep family)
    family))

(defmethod prepare-pool-reservation ((allocator sticky-pool-allocator) address owner)
  (let ((family (slot-value allocator 'family)))
    (unless (and family (null owner))
      (error "Sticky reservations are mutator births outside collection"))
    ;; All effects precede free-chain publication. A provider error may leave
    ;; metadata on this still-free cell, which collection must skip.
    (clear-object-mark (mark-storage-of family) address)
    (forget-reused-card (sticky-cards family) address)
    (set-remembered (sticky-cards family) address 1)))

(defun %validate-sticky-minor-preconditions (family roots)
  "Validate card epoch, exact sparse pending capacity, and root provider BEFORE chi."
  (let ((cards (sticky-cards family))
        (allocator (sweep-allocator family)))
    (unless (remembered-empty-p cards :incoming)
      (error "Sticky nursery epoch is unsettled"))
    ;; Sticky minor requires full sparse pending capacity so old objects are
    ;; never rescanned via full-heap overflow walk.
    (unless (>= (pending-capacity (pending-storage-of family))
                (allocated-count allocator))
      (error "Pending storage cannot cover the current allocation count"))
    (map-root-references roots (slot-value family 'root-validator))))

(defmethod prepare-collection ((family sticky-mark-sweep))
  (let* ((cards (sticky-cards family))
         (model (collector-model family)) (marks (mark-storage-of family)))
    (unless (remembered-empty-p cards :incoming)
      (error "Sticky nursery epoch is unsettled"))
    (unless (>= (pending-capacity (pending-storage-of family))
                (allocated-count (sweep-allocator family)))
      (error "Pending storage cannot cover the current allocation count"))
    (prepare-marking family nil)
    ;; Card epochs are consumed below; an error after this point is terminal.
    (begin-collection-mutation family)
    ;; Complete the entry-age partition BEFORE any new mark. Old dirty
    ;; sources seed work once; young birth candidates remain for sweep.
    (loop
      (multiple-value-bind (address present) (next-remembered cards :active)
        (unless present (return))
        (unless (free-cell-p model address)
          (if (marked-p marks address)
              (enqueue-marked family (reference-at model address) address)
              (set-remembered cards address 1 :incoming)))))))

(defmethod collect-body ((family sticky-mark-sweep) roots)
  (%validate-sticky-minor-preconditions family roots)
  (prepare-collection family)
  (map-root-references roots family)
  (finish-marking-work family)
  (finish-collection family))

(defmethod finish-collection ((family sticky-mark-sweep))
  (let* ((allocator (sweep-allocator family)) (model (collector-model family))
         (marks (mark-storage-of family)) (young (sticky-cards family)))
    (loop
      (multiple-value-bind (address present) (next-remembered young :incoming)
        (unless present (return))
        (unless (marked-p marks address)
          (release-object allocator (reference-at model address) family))))))

(defmethod collect-major-body ((family sticky-mark-sweep) roots)
  (let ((cards (sticky-cards family)))
    (unless (remembered-empty-p cards :incoming)
      (error "Sticky nursery epoch is unsettled"))
    (when (and (plusp (allocated-count (sweep-allocator family)))
               (zerop (pending-capacity (pending-storage-of family))))
      (error "Pending storage cannot cover the current allocation count"))
    ;; Validate roots BEFORE clearing sticky age marks (chi)!
    (map-root-references roots (slot-value family 'root-validator))
    ;; Clearing age marks is irreversible: a minor's entry-age partition
    ;; depends on them. Any later failure must be terminal.
    (begin-collection-mutation family)
    (prepare-marking family t)
    ;; The full proof ignores dirty/birth sources, including old garbage.
    (map-root-references roots family)
    (finish-marking-work family)
    (reclaim-unmarked (sweep-allocator family) (mark-storage-of family) family)
    (clear-remembered cards :active)))
