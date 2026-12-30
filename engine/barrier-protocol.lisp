(in-package #:clamsara)

;;; ---------------------------------------------------------------------------
;;; Unified Transactional Read & Write Barrier Protocol (Concept 4)
;;;
;;; Single READ-BARRIER + WRITE-BARRIER protocol shared by every collector:
;;;   Generational, Sticky, GenImmix, G1, Iso+G1, DLG-r, Claimore, C4, LXR.
;;;
;;; Canonical Store / CAS Transaction Order:
;;;   1. barrier-pre-admit (reserve capacity / join epoch guard) -> token
;;;   2. [load-reference] iff barrier-needs-old-value-p (store only; CAS has expected)
;;;   3. barrier-transform-store-value -> (VALUES final-value retry-p)
;;;      (DLG-r stand-in transform, Evha pre-chi retry; rollback & retry before pre-store!)
;;;   4. record-reference-pre-store (or record-reference-pre-store-with-source when
;;;      barrier-needs-source-object-p) with final-value (isolation / Strong DLG / LXR)
;;;   5. COMMIT (chi): sole store-reference / cas-reference
;;;      (when a read-barrier is bound on CAS, cas-reference + healing are framed inside
;;;       barrier-pre-load-admit / barrier-post-load-release)
;;;   6. Win: record-reference-post-store (+ barrier-post-load-heal on CAS iff barrier-heal-cas-win-p)
;;;      Loss / Retry / Unwind: barrier-rollback-store (+ barrier-post-load-heal on CAS loss)
;;;
;;; Load Transaction:
;;;   1. barrier-pre-load-admit -> token
;;;   2. raw load-reference-ordered (:acquire)
;;;   3. barrier-post-load-validate -> valid-p (NIL => discard & retry!)
;;;   4. barrier-post-load-heal -> healed value (C4 LVB / DLG-r foreign trap)
;;;   5. barrier-post-load-release (in unwind-protect)
;;; ---------------------------------------------------------------------------

(defclass read-barrier ()
  ((allocator :type (or null allocator) :initform nil :initarg :allocator :reader barrier-allocator)
   (collector :type (or null collector) :initform nil :accessor barrier-collector)))

(defclass write-barrier ()
  ((allocator :type (or null allocator) :initform nil :initarg :allocator :reader barrier-allocator)
   (collector :type (or null collector) :initform nil :accessor barrier-collector)))

(defclass dirty-object-barrier (write-barrier) ())
(defgeneric map-dirty-objects (barrier visitor)
  (:documentation "Scan current objects covering every store recorded since clear.
May conservatively scan additional objects or repeat scans, but never decode a
stale start. Keep evidence until CLEAR-DIRTY-OBJECTS after successful repair."))
(defgeneric clear-dirty-objects (barrier)
  (:documentation "Discard evidence after all nursery references have been repaired.
The caller holds protection and has retired the entire nursery population."))

(defclass remembering-model (object-model)
  ((cards :type (or null write-barrier) :initform nil :reader model-write-barrier)
   (read-barrier :type (or null read-barrier) :initform nil :reader model-read-barrier)))

(defmethod model-write-barrier ((model object-model)) nil)
(defmethod model-read-barrier ((model object-model)) nil)

;;; ---------------------------------------------------------------------------
;;; Write-Barrier Coverage, Data Requirements & Transactional Hooks
;;; ---------------------------------------------------------------------------
(defgeneric barrier-covers-p (barrier allocator)
  (:documentation "Cold exact-T coverage of every pointer store or load in ALLOCATOR."))
(defmethod barrier-covers-p ((barrier write-barrier) (allocator allocator)) nil)
(defmethod barrier-covers-p ((barrier read-barrier) (allocator allocator)) nil)

(defgeneric barrier-covers-model-p (barrier model)
  (:documentation "Cold exact-T proof that WRITE-BARRIER covers mutator pointer stores in MODEL."))
(defmethod barrier-covers-model-p ((barrier write-barrier) (model object-model))
  (let ((alloc (barrier-allocator barrier)))
    (and alloc
         (eq (allocator-model alloc) model)
         (eq t (barrier-covers-p barrier alloc)))))

(defgeneric barrier-needs-old-value-p (barrier)
  (:documentation "True iff store/CAS requires loading the overwritten old reference (SATB / RC)."))
(defmethod barrier-needs-old-value-p ((barrier write-barrier)) nil)

(defgeneric barrier-needs-source-object-p (barrier)
  (:documentation "True iff store barrier triggers on the enclosing source object (LXR coalescing / Steele)."))
(defmethod barrier-needs-source-object-p ((barrier write-barrier)) nil)

(defgeneric barrier-pre-admit (barrier model location)
  (:documentation "Pre-chi admission / buffer-space reservation / epoch guard join before raw load/store.
Returns an opaque reservation TOKEN passed to BARRIER-ROLLBACK-STORE on CAS loss or retry."))
(defmethod barrier-pre-admit ((barrier write-barrier) (model object-model) location)
  (declare (ignore location)) nil)

(defgeneric barrier-transform-store-value (barrier model location old-value new-value)
  (:documentation "Optional pre-commit value transform or retry signal.
Returns (VALUES final-value retry-p). When RETRY-P is true, rolls back and retries before chi."))
(defmethod barrier-transform-store-value ((barrier write-barrier) (model object-model)
                                          location old-value new-value)
  (declare (ignore location old-value))
  (values new-value nil))

(defgeneric barrier-rollback-store (barrier model location token)
  (:documentation "Release pre-admit reservations when a store retries or a CAS loses before chi."))
(defmethod barrier-rollback-store ((barrier write-barrier) (model object-model) location token)
  (declare (ignore location token)) (values))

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

(defgeneric record-reference-pre-store-with-source (barrier model source-object location old-value new-value)
  (:documentation "Object-aware pre-store barrier hook receiving SOURCE-OBJECT directly
(avoiding backward CONTAINING-OBJECT-START scans on object-coalescing barriers like LXR).
Defaults to RECORD-REFERENCE-PRE-STORE."))
(defmethod record-reference-pre-store-with-source ((barrier write-barrier) (model object-model)
                                                   source-object location old-value new-value)
  (declare (ignore source-object))
  (record-reference-pre-store barrier model location old-value new-value))

(defgeneric record-reference-post-store (barrier model location old-value new-value)
  (:documentation "Post-store barrier hook invoked AFTER a mutator store or winning CAS commits."))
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

(defgeneric record-reference-init-store (barrier model location new-value)
  (:documentation "Post-store hook for initializing a newborn object slot (default: no-op)."))
(defmethod record-reference-init-store ((barrier write-barrier) (model object-model)
                                        location new-value)
  (declare (ignore location new-value)) (values))

(defgeneric initialize-write-barrier (barrier)
  (:documentation "Cold seeding of existing allocations before first installation."))
(defmethod initialize-write-barrier ((barrier write-barrier)) barrier)

(defgeneric bind-write-barrier (model barrier)
  (:documentation "Install one write barrier for MODEL; seed stores predating installation."))
(defmethod bind-write-barrier ((model remembering-model) (barrier write-barrier))
  (require-access (model-domain model) nil)
  (unless (and (eq t (barrier-covers-model-p barrier model))
               (or (null (slot-value model 'cards)) (eq (slot-value model 'cards) barrier)))
    (error "Write barrier must cover this model's allocator"))
  (unless (slot-value model 'cards) (initialize-write-barrier barrier))
  (setf (slot-value model 'cards) barrier))
(defmethod bind-write-barrier (model barrier)
  (declare (ignore model barrier))
  (error "Write barrier must cover this model's allocator"))

;;; ---------------------------------------------------------------------------
;;; Unified Read-Barrier Protocol (Load Transaction: Admit -> Load -> Validate/Retry -> Heal)
;;; ---------------------------------------------------------------------------
(defgeneric read-barrier-covers-model-p (barrier model)
  (:documentation "Cold exact-T proof that READ-BARRIER covers every mutator load in MODEL."))
(defmethod read-barrier-covers-model-p ((barrier read-barrier) (model object-model))
  (let ((alloc (barrier-allocator barrier)))
    (and alloc
         (eq (allocator-model alloc) model)
         (eq t (barrier-covers-p barrier alloc)))))

(defgeneric barrier-pre-load-admit (barrier model location)
  (:documentation "Pre-load admission / epoch entry before sole raw load. Returns opaque TOKEN."))
(defmethod barrier-pre-load-admit ((barrier read-barrier) (model object-model) location)
  (declare (ignore location)) nil)

(defgeneric barrier-post-load-validate (barrier model location raw-value token)
  (:documentation "Validate loaded RAW-VALUE (e.g. Evha sticky exposure check).
Return T to accept, or NIL to discard RAW-VALUE and retry the load transaction."))
(defmethod barrier-post-load-validate ((barrier read-barrier) (model object-model)
                                       location raw-value token)
  (declare (ignore location raw-value token)) t)

(defgeneric barrier-post-load-heal (barrier model location raw-value)
  (:documentation "Heal/transform validated RAW-VALUE (C4 LVB self-healing, DLG-r foreign trap)."))
(defmethod barrier-post-load-heal ((barrier read-barrier) (model object-model)
                                   location raw-value)
  (declare (ignore location)) raw-value)

(defgeneric barrier-post-load-release (barrier model location token)
  (:documentation "Release pre-load reservation / leave epoch after load+validate+heal completes or unwinds."))
(defmethod barrier-post-load-release ((barrier read-barrier) (model object-model)
                                      location token)
  (declare (ignore location token)) (values))

(defgeneric barrier-heal-cas-win-p (barrier)
  (:documentation "True iff a winning CAS must also pass its observed old value through
BARRIER-POST-LOAD-HEAL (e.g., C4 LVB marking/healing stale-colored overwritten references)."))
(defmethod barrier-heal-cas-win-p ((barrier read-barrier)) nil)

(defgeneric barrier-read (barrier model location)
  (:documentation "Execute full read-barrier load transaction from LOCATION."))
(defmethod barrier-read ((barrier null) (model object-model) location)
  (load-reference model location))

(defgeneric bind-read-barrier (model barrier)
  (:documentation "Install one read barrier for MODEL; reject an unrelated or conflicting barrier."))
(defmethod bind-read-barrier ((model remembering-model) (barrier read-barrier))
  (require-access (model-domain model) nil)
  (unless (and (eq t (read-barrier-covers-model-p barrier model))
               (or (null (slot-value model 'read-barrier))
                   (eq (slot-value model 'read-barrier) barrier)))
    (error "Read barrier must cover this model's loads"))
  (setf (slot-value model 'read-barrier) barrier))
(defmethod bind-read-barrier (model barrier)
  (declare (ignore model barrier))
  (error "Read barrier must cover this model's loads"))

;;; ---------------------------------------------------------------------------
;;; Snowgrave-Closable, Zero-Allocation Barrier Pipelines
;;;
;;; A pipeline is a fixed SIMPLE-VECTOR of stages. A lone barrier is executed as
;;; its own one-stage pipeline, so ONE stack-framed engine below runs every
;;; store, field store, CAS and load: admissions nest in stage order, rollback
;;; and release unwind in reverse order, and no token vector is ever consed.
;;; Pipeline stages are admitted by that engine; BARRIER-PRE-ADMIT is never
;;; called on the pipeline object itself.
;;; ---------------------------------------------------------------------------
(defclass barrier-pipeline (write-barrier)
  ((stages :type simple-vector :initarg :stages :reader barrier-pipeline-stages)
   (needs-old :type boolean :initarg :needs-old :reader barrier-needs-old-value-p)
   (needs-source :type boolean :initarg :needs-source :reader barrier-needs-source-object-p)))

(defclass read-barrier-pipeline (read-barrier)
  ((stages :type simple-vector :initarg :stages :reader barrier-pipeline-stages)
   (heal-cas-win :type boolean :initarg :heal-cas-win :reader barrier-heal-cas-win-p)))

(defgeneric write-barrier-p (x))
(defmethod write-barrier-p (x) (declare (ignore x)) nil)
(defmethod write-barrier-p ((x write-barrier)) t)

(defgeneric read-barrier-p (x))
(defmethod read-barrier-p (x) (declare (ignore x)) nil)
(defmethod read-barrier-p ((x read-barrier)) t)

(defun %pipeline-stage-vector (barriers pred label)
  (unless (and barriers (every pred barriers))
    (error "A barrier pipeline requires one or more ~S stages" label))
  (coerce barriers 'simple-vector))

(defun make-barrier-pipeline (&rest barriers)
  "Compose WRITE-BARRIER stages into a fixed-vector, zero-allocation BARRIER-PIPELINE."
  (let ((stages (%pipeline-stage-vector barriers #'write-barrier-p 'write-barrier)))
    (make-instance 'barrier-pipeline
                   :allocator (barrier-allocator (svref stages 0)) :stages stages
                   :needs-old (if (some #'barrier-needs-old-value-p barriers) t nil)
                   :needs-source (if (some #'barrier-needs-source-object-p barriers) t nil))))

(defun make-read-barrier-pipeline (&rest barriers)
  "Compose READ-BARRIER stages into a fixed-vector, zero-allocation READ-BARRIER-PIPELINE."
  (let ((stages (%pipeline-stage-vector barriers #'read-barrier-p 'read-barrier)))
    (make-instance 'read-barrier-pipeline
                   :allocator (barrier-allocator (svref stages 0)) :stages stages
                   :heal-cas-win (if (some #'barrier-heal-cas-win-p barriers) t nil))))

(defgeneric barrier-stage-count (barrier)
  (:documentation "Number of pipeline stages in BARRIER (1 for an atomic barrier)."))
(defmethod barrier-stage-count (barrier)
  (declare (ignore barrier)) 1)
(defmethod barrier-stage-count ((barrier barrier-pipeline))
  (length (the simple-vector (barrier-pipeline-stages barrier))))
(defmethod barrier-stage-count ((barrier read-barrier-pipeline))
  (length (the simple-vector (barrier-pipeline-stages barrier))))

(defgeneric barrier-stage (barrier index)
  (:documentation "Return stage INDEX of BARRIER (BARRIER itself for a single-stage barrier)."))
(defmethod barrier-stage (barrier index)
  (declare (ignore index)) barrier)
(defmethod barrier-stage ((barrier barrier-pipeline) index)
  (svref (the simple-vector (barrier-pipeline-stages barrier)) (the fixnum index)))
(defmethod barrier-stage ((barrier read-barrier-pipeline) index)
  (svref (the simple-vector (barrier-pipeline-stages barrier)) (the fixnum index)))

(defgeneric bind-barriers-if-supported (model write-bar read-bar)
  (:documentation "Bind non-NIL WRITE-BAR / READ-BAR on MODEL if MODEL supports barriers and slots are unbound."))
(defmethod bind-barriers-if-supported ((model object-model) write-bar read-bar)
  (declare (ignore write-bar read-bar)) (values))
(defmethod bind-barriers-if-supported ((model remembering-model) write-bar read-bar)
  (when (and write-bar (null (model-write-barrier model)))
    (bind-write-barrier model write-bar))
  (when (and read-bar (null (model-read-barrier model)))
    (bind-read-barrier model read-bar))
  (values))

(defgeneric barrier-attach-plan (barrier plan)
  (:documentation "Attach owning COLLECTOR-PLAN to BARRIER (and any pipeline stages) via CLOS dispatch."))
(defmethod barrier-attach-plan (barrier plan)
  (declare (ignore barrier plan)) (values))
(defmethod barrier-attach-plan ((barrier write-barrier) plan)
  (setf (barrier-collector barrier) plan) (values))
(defmethod barrier-attach-plan ((barrier read-barrier) plan)
  (setf (barrier-collector barrier) plan) (values))
(defmethod barrier-attach-plan ((barrier barrier-pipeline) plan)
  (setf (barrier-collector barrier) plan)
  (let ((stages (barrier-pipeline-stages barrier)))
    (dotimes (i (length stages))
      (barrier-attach-plan (svref stages i) plan)))
  (values))
(defmethod barrier-attach-plan ((barrier read-barrier-pipeline) plan)
  (setf (barrier-collector barrier) plan)
  (let ((stages (barrier-pipeline-stages barrier)))
    (dotimes (i (length stages))
      (barrier-attach-plan (svref stages i) plan)))
  (values))

(declaim (inline %stage-count %stage))
(defun %stage-count (barrier) (barrier-stage-count barrier))
(defun %stage (barrier index) (barrier-stage barrier index))

;;; Cold proofs and unconditional hooks reduce over the stages in order.
(defmethod barrier-covers-p ((pipeline barrier-pipeline) (allocator allocator))
  (every (lambda (b) (eq t (barrier-covers-p b allocator))) (barrier-pipeline-stages pipeline)))
(defmethod barrier-covers-p ((pipeline read-barrier-pipeline) (allocator allocator))
  (every (lambda (b) (eq t (barrier-covers-p b allocator))) (barrier-pipeline-stages pipeline)))
(defmethod barrier-covers-model-p ((pipeline barrier-pipeline) (model object-model))
  (every (lambda (b) (eq t (barrier-covers-model-p b model))) (barrier-pipeline-stages pipeline)))
(defmethod read-barrier-covers-model-p ((pipeline read-barrier-pipeline) (model object-model))
  (every (lambda (b) (eq t (read-barrier-covers-model-p b model))) (barrier-pipeline-stages pipeline)))
(defmethod initialize-write-barrier ((pipeline barrier-pipeline))
  (map nil #'initialize-write-barrier (barrier-pipeline-stages pipeline))
  pipeline)

(defmethod remember-store ((pipeline barrier-pipeline) location-address)
  (let ((stages (barrier-pipeline-stages pipeline)))
    (declare (type simple-vector stages))
    (dotimes (i (length stages))
      (remember-store (svref stages i) location-address)))
  (values))

(defmethod barrier-transform-store-value ((pipeline barrier-pipeline) (model object-model)
                                          location old-value new-value)
  (let ((stages (barrier-pipeline-stages pipeline))
        (current new-value))
    (declare (type simple-vector stages))
    (dotimes (i (length stages) (values current nil))
      (multiple-value-bind (next retry-p)
          (barrier-transform-store-value (svref stages i) model location old-value current)
        (when retry-p
          (return (values next t)))
        (setf current next)))))

(defmethod record-reference-pre-store ((pipeline barrier-pipeline) (model object-model)
                                       location old-value new-value)
  (let ((stages (barrier-pipeline-stages pipeline)))
    (declare (type simple-vector stages))
    (dotimes (i (length stages))
      (record-reference-pre-store (svref stages i) model location old-value new-value)))
  (values))

(defmethod record-reference-pre-store-with-source ((pipeline barrier-pipeline) (model object-model)
                                                   source-object location old-value new-value)
  ;; Stages without a source hook fall back to RECORD-REFERENCE-PRE-STORE by default.
  (let ((stages (barrier-pipeline-stages pipeline)))
    (declare (type simple-vector stages))
    (dotimes (i (length stages))
      (record-reference-pre-store-with-source (svref stages i) model source-object
                                              location old-value new-value)))
  (values))

(defmethod record-reference-post-store ((pipeline barrier-pipeline) (model object-model)
                                        location old-value new-value)
  (let ((stages (barrier-pipeline-stages pipeline)))
    (declare (type simple-vector stages))
    (dotimes (i (length stages))
      (record-reference-post-store (svref stages i) model location old-value new-value)))
  (values))

(defmethod record-reference-init-store ((pipeline barrier-pipeline) (model object-model)
                                        location new-value)
  (let ((stages (barrier-pipeline-stages pipeline)))
    (declare (type simple-vector stages))
    (dotimes (i (length stages))
      (record-reference-init-store (svref stages i) model location new-value)))
  (values))

(defmethod barrier-post-load-heal ((pipeline read-barrier-pipeline) (model object-model)
                                   location raw-value)
  (let ((stages (barrier-pipeline-stages pipeline))
        (current raw-value))
    (declare (type simple-vector stages))
    (dotimes (i (length stages) current)
      (setf current (barrier-post-load-heal (svref stages i) model location current)))))

;;; ---------------------------------------------------------------------------
;;; The One Stack-Framed Transaction Engine (stores, field stores, CAS, loads)
;;; ---------------------------------------------------------------------------
(defun %load-step (rb n index model location)
  "Admit stage INDEX, run the inner stages (raw load at the bottom), then
validate and heal on the way out. Returns (VALUES value valid-p)."
  (declare (type fixnum n index))
  (if (= index n)
      (values (load-reference-ordered model location :acquire) t)
      (let* ((stage (%stage rb index))
             (token (barrier-pre-load-admit stage model location)))
        (unwind-protect
             (multiple-value-bind (raw valid) (%load-step rb n (1+ index) model location)
               (if (and valid (barrier-post-load-validate stage model location raw token))
                   (values (barrier-post-load-heal stage model location raw) t)
                   (values nil nil)))
          (barrier-post-load-release stage model location token)))))

(defmethod barrier-read ((barrier read-barrier) (model object-model) location)
  (let ((n (%stage-count barrier)))
    (loop
      (multiple-value-bind (value valid) (%load-step barrier n 0 model location)
        (when valid (return value))))))

(defun %read-cas-step (rb n index model location expected new order heal-win)
  "Frame the sole CAS-REFERENCE inside every read stage's admit/release; heal
the observed value on loss, and on win iff HEAL-WIN."
  (declare (type fixnum n index))
  (if (= index n)
      (cas-reference model location expected new order)
      (let* ((stage (%stage rb index))
             (token (barrier-pre-load-admit stage model location)))
        (unwind-protect
             (multiple-value-bind (old won)
                 (%read-cas-step rb n (1+ index) model location expected new order heal-win)
               (values (if (or (not won) heal-win)
                           (barrier-post-load-heal stage model location old)
                           old)
                       won))
          (barrier-post-load-release stage model location token)))))

(defun %framed-cas (rb model location expected new order)
  (if rb
      (%read-cas-step rb (%stage-count rb) 0 model location expected new order
                      (barrier-heal-cas-win-p rb))
      (cas-reference model location expected new order)))

(defun %store-step (wb n index model location value source-p source)
  "Admit stage INDEX, then either recurse or (at the bottom) run
[old-load] -> transform -> pre-store -> chi -> post-store. Every admitted stage
rolls back in reverse order unless the store committed. Returns (VALUES result committed-p)."
  (declare (type fixnum n index))
  (if (= index n)
      (let ((old (when (barrier-needs-old-value-p wb) (load-reference model location))))
        (multiple-value-bind (final retry-p)
            (barrier-transform-store-value wb model location old value)
          (if retry-p
              (values nil nil)
              (progn
                (if source-p
                    (record-reference-pre-store-with-source wb model source location old final)
                    (record-reference-pre-store wb model location old final))
                (let ((result (store-reference model location final)))
                  (record-reference-post-store wb model location old final)
                  (values result t))))))
      (let* ((stage (%stage wb index))
             (token (barrier-pre-admit stage model location))
             (committed nil))
        (unwind-protect
             (multiple-value-bind (result ok)
                 (%store-step wb n (1+ index) model location value source-p source)
               (setf committed ok)
               (values result ok))
          (unless committed (barrier-rollback-store stage model location token))))))

(defun %run-store (wb model location value source-p source)
  (let ((n (%stage-count wb)))
    (loop
      (multiple-value-bind (result committed)
          (%store-step wb n 0 model location value source-p source)
        (when committed (return result))))))

(defun %cas-step (wb n index rb model location expected new order)
  "Like %STORE-STEP for CAS. Returns (VALUES observed won-p finished-p); a loss
or transform retry rolls every admitted stage back."
  (declare (type fixnum n index))
  (if (= index n)
      (multiple-value-bind (final retry-p)
          (barrier-transform-store-value wb model location expected new)
        (if retry-p
            (values nil nil nil)
            (progn
              (record-reference-pre-store wb model location expected final)
              (multiple-value-bind (old won) (%framed-cas rb model location expected final order)
                (when won (record-reference-post-store wb model location old final))
                (values old won t)))))
      (let* ((stage (%stage wb index))
             (token (barrier-pre-admit stage model location))
             (won-p nil))
        (unwind-protect
             (multiple-value-bind (old won finished)
                 (%cas-step wb n (1+ index) rb model location expected new order)
               (setf won-p (and finished won))
               (values old won finished))
          (unless won-p (barrier-rollback-store stage model location token))))))

;;; ---------------------------------------------------------------------------
;;; Mutator Entry Points on REMEMBERING-MODEL
;;; ---------------------------------------------------------------------------
(defmethod mutator-load-reference ((model remembering-model) location)
  (require-access (model-domain model) nil)
  (let ((rb (slot-value model 'read-barrier)))
    (if rb
        (barrier-read rb model location)
        (load-reference model location))))

(defmethod mutator-store-reference ((model remembering-model) location value)
  (require-access (model-domain model) nil)
  (let ((wb (slot-value model 'cards)))
    (if wb
        (%run-store wb model location value nil nil)
        (store-reference model location value))))

(defmethod mutator-store-field ((model remembering-model) source-object slot-offset value)
  (require-access (model-domain model) nil)
  (let ((location (field-reference-location model source-object slot-offset))
        (wb (slot-value model 'cards)))
    (if wb
        (%run-store wb model location value (barrier-needs-source-object-p wb) source-object)
        (store-reference model location value))))

(defun %run-cas (wb rb model location expected new order)
  (require-access (model-domain model) nil)
  (if wb
      (let ((n (%stage-count wb)))
        (loop
          (multiple-value-bind (old won finished)
              (%cas-step wb n 0 rb model location expected new order)
            (when finished (return (values old won))))))
      (%framed-cas rb model location expected new order)))

(defmethod mutator-cas-reference ((model remembering-model) location expected new &optional (order :acq-rel))
  (%run-cas (slot-value model 'cards) (slot-value model 'read-barrier) model location expected new order))

(defmethod mutator-init-store-reference ((model remembering-model) location value)
  (require-access (model-domain model) nil)
  (let ((result (store-reference model location value))
        (wb (slot-value model 'cards)))
    (when wb (record-reference-init-store wb model location value))
    result))
