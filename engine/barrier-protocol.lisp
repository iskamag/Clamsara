(in-package #:clamsara)

;;; Core write-barrier and remembering-model protocol (shared by all barriered collectors:
;;; Generational, Sticky, GenImmix, G1, Iso+G1, Claimore v2).
(defclass remembering-model (object-model)
  ((cards :type (or null write-barrier) :initform nil :reader model-write-barrier)))
(defclass write-barrier ()
  ((allocator :type (or null allocator) :initform nil :initarg :allocator :reader barrier-allocator)
   (collector :type (or null collector) :initform nil :accessor barrier-collector)))

(defgeneric barrier-covers-p (barrier allocator)
  (:documentation "Cold exact-T coverage of every pointer store in ALLOCATOR."))
(defmethod barrier-covers-p ((barrier write-barrier) (allocator allocator)) nil)

(defgeneric barrier-covers-model-p (barrier model)
  (:documentation "Cold exact-T proof that BARRIER covers mutator pointer stores in MODEL.
Single-allocator barriers check BARRIER-COVERS-P; whole-space barriers (G1, Iso, Claimore)
specialize this directly."))
(defmethod barrier-covers-model-p ((barrier write-barrier) (model object-model))
  (let ((alloc (barrier-allocator barrier)))
    (and alloc
         (eq (allocator-model alloc) model)
         (eq t (barrier-covers-p barrier alloc)))))

(defgeneric barrier-needs-old-value-p (barrier)
  (:documentation "True iff RECORD-REFERENCE-STORE requires the overwritten reference
(e.g., SATB pre-write barriers or RC decrement barriers). Default NIL avoids an extra load."))
(defmethod barrier-needs-old-value-p ((barrier write-barrier)) nil)

(defgeneric remember-store (storage location-address)
  (:documentation "Record barrier-specific evidence for LOCATION-ADDRESS if covered."))

(defgeneric record-reference-pre-store (barrier model location old-value new-value)
  (:documentation "Pre-store barrier hook invoked BEFORE committing a mutator store or CAS.
Enforces admission/isolation invariants and eager publication (e.g., Iso Strong DLG)
before NEW-VALUE can become visible in memory."))
(defmethod record-reference-pre-store ((barrier write-barrier) (model object-model)
                                       location old-value new-value)
  (declare (ignore location old-value new-value))
  (values))

(defgeneric record-reference-post-store (barrier model location old-value new-value)
  (:documentation "Post-store barrier hook invoked AFTER a mutator store or winning CAS commits.
Default delegates to REMEMBER-STORE on the location address; G1 logs SATB and cross-region RSet."))
(defmethod record-reference-post-store ((barrier write-barrier) (model object-model)
                                        location old-value new-value)
  (declare (ignore old-value new-value))
  (remember-store barrier (reference-location-address model location)))

(defgeneric record-reference-store (barrier model location old-value new-value)
  (:documentation "Combined write-barrier hook invoking pre-store then post-store phases."))
(defmethod record-reference-store ((barrier write-barrier) (model object-model)
                                   location old-value new-value)
  (record-reference-pre-store barrier model location old-value new-value)
  (record-reference-post-store barrier model location old-value new-value))

(defgeneric initialize-write-barrier (barrier)
  (:documentation "Cold seeding of existing allocations before first installation."))

(defun bind-write-barrier (model barrier)
  "Install one barrier for this model; seed stores predating installation."
  (require-access (model-domain model) nil)
  (unless (and (typep model 'remembering-model) (typep barrier 'write-barrier)
               (eq t (barrier-covers-model-p barrier model))
               (or (null (slot-value model 'cards)) (eq (slot-value model 'cards) barrier)))
    (error "Write barrier must cover this model's allocator"))
  (unless (slot-value model 'cards) (initialize-write-barrier barrier))
  (setf (slot-value model 'cards) barrier))

(defmethod mutator-store-reference ((model remembering-model) location value)
  (require-access (model-domain model) nil)
  (let ((barrier (slot-value model 'cards)))
    (if barrier
        (let ((old (when (barrier-needs-old-value-p barrier)
                     (load-reference model location))))
          (record-reference-pre-store barrier model location old value)
          (let ((result (store-reference model location value)))
            (record-reference-post-store barrier model location old value)
            result))
        (store-reference model location value))))
