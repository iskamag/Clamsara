;;;; src/runtime/participants.lisp -- source-indexed movement participants.
;;;;
;;;; Paper contract (chapters/execution.tex, "Tracing and phase state"):
;;;;   "Every installed component with source-indexed facts is a movement
;;;;    participant.  It prepares staged repairs/tombstones from the cycle's
;;;;    move/death enumerators.  All must be ready.  Precommit cancellation of
;;;;    every ready participant is bounded, non-failing and cycle-idempotent;
;;;;    after ready, participant finish is bounded and non-failing."
;;;; and chapters/collectors.tex: "Every movement participant prepares
;;;; tombstones for dead sources."
;;;;
;;;; A participant holds one bounded source-indexed row table: for each distinct
;;;; source start, either its destination (a move) or a tombstone (a death), plus
;;;; a construction-fixed index from the canonical source byte address to its
;;;; row.  Identity is the model's opaque address, never a reference object's
;;;; EQ identity, so a non-interning model deduplicates correctly.  Prepare
;;;; stages the rows from the cycle enumerators without touching any published
;;;; representation, so precommit cancellation is a bounded clear.
(in-package #:clamsara)

(defclass source-directory-participant (movement-participant traversal-visitor)
  ((capacity :initarg :capacity :reader %participant-capacity)
   (resource-id :initform (gensym "MOVEMENT-DIRECTORY-")
                :reader %participant-resource-id)
   (keys :initform nil :accessor %participant-keys)
   (values :initform nil :accessor %participant-values)
   (dead-p :initform nil :accessor %participant-dead-p)
   (count :initform 0 :accessor %participant-count)
   ;; Canonical source byte address -> staged row index.  Preallocated to
   ;; CAPACITY at construction; staging never grows or rehashes it.
   (index :initform nil :accessor %participant-index)
   ;; This owner receives both typed enumerations. Only the model and overflow
   ;; receipt are borrowed during prepare; no callback bank is constructed.
   (enumeration-model :initform nil :accessor %participant-enumeration-model)
   (overflow-p :initform nil :accessor %participant-overflow-p)
   (prepared-p :initform nil :accessor %participant-prepared-p)))

(defun make-source-directory-participant (&key capacity)
  "One source-indexed movement participant with a bounded row table.

CAPACITY bounds distinct sources per cycle: every moved source and every dead
source gets one row, so it must cover the whole source population (moves plus
deaths), not just survivors.  Exhaustion is a precommit failure that retains the
cycle."
  (unless (typep capacity '(integer 1 #.most-positive-fixnum))
    (%runtime-reject :invalid-participant-capacity))
  (make-instance 'source-directory-participant :capacity capacity))

(defmethod component-resources ((participant source-directory-participant))
  (let ((capacity (%participant-capacity participant)))
    (list (make-resource-contribution
           participant (%participant-resource-id participant)
           :runtime-object-vector
           :minimum-physical-bytes (+ 16 (* 8 (* 3 capacity)))
           :logical-entry-bound (* 3 capacity)
           ;; Rows plus the construction-fixed source index, whose backing is
           ;; proportional to the distinct-source bound.
           :auxiliary-bytes (+ 1024 (* 24 capacity))
           :allocation-context :construction-only
           :exhaustion-action :reject-before-publication))))

(defmethod initialize-component ((participant source-directory-participant) context)
  (let ((capacity (%participant-capacity participant)))
    (multiple-value-bind (storage present-p physical entries auxiliary)
        (construction-resource context (%participant-resource-id participant))
      (unless (and present-p (typep storage 'simple-vector)
                   (>= physical (+ 16 (* 8 (* 3 capacity))))
                   (>= entries (* 3 capacity))
                   (>= (length storage) (* 3 capacity))
                   (>= auxiliary (+ 1024 (* 24 capacity))))
        (%runtime-reject :participant-resource-capacity))
      (setf (%participant-keys participant)
            (make-array capacity :displaced-to storage)
            (%participant-values participant)
            (make-array capacity :displaced-to storage
                        :displaced-index-offset capacity)
            (%participant-dead-p participant)
            (make-array capacity :displaced-to storage
                        :displaced-index-offset (* 2 capacity)))
      (dolist (object (list (%participant-keys participant)
                            (%participant-values participant)
                            (%participant-dead-p participant)))
        (%register-resource-auxiliary context (%participant-resource-id participant)
                                      object))
      ;; The source index is fixed at construction.  CAPACITY distinct sources
      ;; can be staged, so SBCL provisions backing for them here and staging
      ;; never rehashes or allocates.  Addresses are integers, so EQL identity
      ;; is exact regardless of whether the model interns references.
      (let ((index (make-hash-table :test #'eql :size capacity
                                    :rehash-threshold 1.0)))
        (setf (%participant-index participant) index)
        (%register-resource-auxiliary context (%participant-resource-id participant)
                                      index))
      (%participant-reset-rows participant)
      (values))))

(defun %participant-reset-rows (participant)
  "Clear staged rows and the source index, leaving the participant unprepared.
Safe before construction initialization."
  (setf (%participant-count participant) 0
        (%participant-prepared-p participant) nil)
  (when (%participant-keys participant)
    (fill (%participant-keys participant) nil)
    (fill (%participant-values participant) nil)
    (fill (%participant-dead-p participant) 0))
  (let ((index (%participant-index participant)))
    (when index (clrhash index)))
  (values))

(defun %participant-find (participant key)
  "Return the staged row index for canonical source byte address KEY, or NIL.
Expected constant-time lookup in the construction-fixed hosted hash index;
no allocation on the collector path. A native binding must prove its own
indexing bound rather than inherit a worst-case claim from GETHASH."
  (gethash key (%participant-index participant)))

(defun %participant-stage-row (participant source value dead)
  (let* ((address (reference-address (%participant-enumeration-model participant) source))
         (index (%participant-find participant address)))
    (cond (index
           (when (and (not dead) (not (eql 1 (aref (%participant-dead-p participant) index))))
             (setf (aref (%participant-values participant) index) value)))
          ((>= (%participant-count participant) (%participant-capacity participant))
           (setf (%participant-overflow-p participant) t))
          (t (let ((index (%participant-count participant)))
               (setf (aref (%participant-keys participant) index) source
                     (aref (%participant-values participant) index) value
                     (aref (%participant-dead-p participant) index) (if dead 1 0)
                     (gethash address (%participant-index participant)) index)
               (incf (%participant-count participant))))))
  (values))

(defmethod visit-cycle-movement ((participant source-directory-participant) source destination)
  (%participant-stage-row participant source destination nil))
(defmethod visit-cycle-death ((participant source-directory-participant) space source)
  (declare (ignore space))
  (%participant-stage-row participant source nil t))

(defmethod prepare-movement-participant
    ((participant source-directory-participant) cycle)
  ;; A second prepare for the same cycle without an intervening finish/cancel is
  ;; an invariant fault, not permission to reuse stale rows.  The driver calls
  ;; prepare once per cycle per participant.
  (when (or (%participant-prepared-p participant) (%participant-enumeration-model participant))
    (%runtime-reject :fatal-invariant))
  ;; Stage from scratch for this cycle.
  (%participant-reset-rows participant)
  (let ((ready nil) (overflow nil))
    (setf (%participant-enumeration-model participant)
          (configuration-object-model (%cycle-configuration cycle))
          (%participant-overflow-p participant) nil)
    (unwind-protect
         (progn
           (map-cycle-movements cycle participant)
           ;; Deaths are staged second so a source that both moved and is
           ;; reported dead keeps the move's destination rather than a
           ;; tombstone.
           (map-cycle-deaths cycle participant)
           ;; Reaching here means both enumerations returned normally.
           (setf overflow (%participant-overflow-p participant) ready (not overflow)))
      ;; Any non-ready exit -- capacity overflow or a signalling enumerator --
      ;; leaves this participant with no staged rows.  It never became ready,
      ;; so the driver's ready-list cancellation cannot reach it.
      (unless ready
        (%participant-reset-rows participant))
      (setf (%participant-enumeration-model participant) nil
            (%participant-overflow-p participant) nil))
    (if overflow
        (values :retained :capacity-exhausted)
        (progn
          (setf (%participant-prepared-p participant) t)
          (values :ready nil)))))

(defmethod cancel-movement-participant
    ((participant source-directory-participant) cycle)
  (declare (ignore cycle))
  ;; Bounded, non-failing, cycle-idempotent clear of staged state.
  (%participant-reset-rows participant)
  (values))

(defmethod finish-movement-participant
    ((participant source-directory-participant) cycle)
  (declare (ignore cycle))
  (unless (%participant-prepared-p participant)
    (%runtime-reject :fatal-invariant))
  ;; Closed commit: bounded, non-failing.  The staged rows become the
  ;; participant's authoritative published directory.
  (setf (%participant-prepared-p participant) nil)
  (values))

;;; Read-only inspection of the committed directory.
(defun participant-directory-count (participant)
  (%participant-count participant))

(defun map-participant-directory (participant function)
  (dotimes (index (%participant-count participant))
    (funcall function (aref (%participant-keys participant) index)
             (aref (%participant-values participant) index)
             (aref (%participant-dead-p participant) index)))
  (values))

;;; Owner-local carried checkpoint state.
(defun %checkpoint-directory-valid-p (participant configuration)
  (let ((count (%participant-count participant)) (capacity (%participant-capacity participant))
        (model (configuration-object-model configuration)))
    (and (not (%participant-prepared-p participant))
         (null (%participant-enumeration-model participant)) (not (%participant-overflow-p participant))
         (%checkpoint-natural-p count capacity)
         (%checkpoint-vector-p (%participant-keys participant) capacity)
         (%checkpoint-vector-p (%participant-values participant) capacity)
         (%checkpoint-vector-p (%participant-dead-p participant) capacity)
         (= count (hash-table-count (%participant-index participant)))
         (loop for i below count for source = (aref (%participant-keys participant) i)
               for dead = (aref (%participant-dead-p participant) i) always
           (and (valid-reference-p model source) (member dead '(0 1) :test #'eql)
                (eql i (gethash (reference-address model source) (%participant-index participant)))
                (if (= dead 1) (null (aref (%participant-values participant) i))
                    (%checkpoint-local-reference-p configuration (aref (%participant-values participant) i))))))))

(%define-settled-checkpoint-owner source-directory-participant)
(defmethod checkpoint-owner-valid-p ((owner source-directory-participant) configuration mode)
  (%checkpoint-valid-result
   (and (eq mode :settled) (%checkpoint-directory-valid-p owner configuration))))
