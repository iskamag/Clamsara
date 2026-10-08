;;;; Optional paper-v14 sequential generational composition.
(in-package #:clamsara)

(defclass generational-nursery-space (copying-space) ())
(defclass generational-mature-space (marksweep-space) ())

(defclass generational-plan (sequential-runtime-plan)
  ((nursery-from :initarg :nursery-from :reader %gen-nursery-from)
   (nursery-to :initarg :nursery-to :reader %gen-nursery-to)
   (mature :initarg :mature :accessor %gen-mature)
   (mature-reserve :initarg :mature-reserve :initform nil
                   :accessor %gen-mature-reserve)
   (state-resource-id :initform (gensym "GENERATIONAL-STATE-")
                      :reader %gen-state-resource-id)
   (source-resource-id :initform (gensym "GENERATIONAL-SOURCES-")
                       :reader %gen-source-resource-id)
   ;; Card bitmap marks over the mature range.  A set card records a
   ;; remembered-set writer whose location intersects it; the word-level
   ;; location is available only from synchronization-aware volatile
   ;; metadata, so this profile is exact at card granularity and is rejected
   ;; at construction when a wider region would be required instead.
   (card-granularity :initform nil :accessor %gen-card-granularity)
   (card-marks :initform nil :accessor %gen-card-marks)
   (card-active-p :initform nil :accessor %gen-card-active-p)
   (card-resource-id :initform (gensym "GENERATIONAL-CARDS-")
                     :reader %gen-card-resource-id)
   (mature-source-starts :initform nil :accessor %gen-mature-source-starts)
   (promotion-addresses :initform nil :accessor %gen-promotion-addresses)
   (promotion-present :initform nil :accessor %gen-promotion-present)
    (mature-object-count :initform 0 :accessor %gen-mature-object-count)
    ;; Nursery objects that reserved a promotion destination this minor.  The
    ;; mature free candidate is built after promotion, so its worst-case
    ;; interval count is bounded by mature PLUS promoted starts.
    (promotion-count :initform 0 :accessor %gen-promotion-count)
   (reservation-failure :initform nil :accessor %gen-reservation-failure)
   ;; A single conservative whole-range fallback used only when this profile
   ;; must retire remembered state without exact card coverage.
   (remembered-dirty-p :initform nil :accessor %gen-remembered-dirty-p)
   (remembered-candidate-p :initform nil
                           :accessor %gen-remembered-candidate-p)
   (barrier-descriptions :initform nil :accessor %gen-barrier-descriptions)
   ;; The exact cycle is ordinary owner state, not inferred from specials.
   (enumeration-cycle :initform nil :accessor %gen-enumeration-cycle)
   (nursery-visitor :initform nil :accessor %gen-nursery-visitor)
   (mature-visitor :initform nil :accessor %gen-mature-visitor)
   (card-visitor :initform nil :accessor %gen-card-visitor)
   (checkpoint-visitor :initform nil :accessor %gen-checkpoint-visitor)))

;; Traversals with the same entry shape have distinct semantic owners. Their
;; method bodies are behavior; instances hold only a plan and validation state.
(defclass generational-visitor (traversal-visitor)
  ((plan :initarg :plan :reader %generational-visitor-plan)))

(defmethod deactivate-component :after ((plan generational-plan) context)
  (declare (ignore context))
  (setf (%gen-card-marks plan) nil (%gen-card-active-p plan) nil
        (%gen-mature-source-starts plan) nil (%gen-promotion-addresses plan) nil
        (%gen-promotion-present plan) nil (%gen-enumeration-cycle plan) nil) (values))
(defclass generational-promotion-visitor (generational-visitor) ())
(defclass generational-mature-visitor (generational-visitor) ())
(defclass generational-card-visitor (generational-visitor) ())
(defclass generational-checkpoint-visitor (generational-visitor)
  ((active-p :initform nil :accessor %gen-checkpoint-active-p)
   (valid-p :initform nil :accessor %gen-checkpoint-valid-p)))

(defmethod visit-metadata-entry ((visitor generational-promotion-visitor) key value)
  (declare (ignore value))
  (%gen-reserve-nursery-start (%generational-visitor-plan visitor) key))
(defmethod visit-metadata-entry ((visitor generational-mature-visitor) key value)
  (declare (ignore value))
  (%gen-snapshot-mature-start (%generational-visitor-plan visitor) key))
(defmethod visit-reference-location ((visitor generational-card-visitor) identity location)
  (let* ((plan (%generational-visitor-plan visitor))
         (model (%space-model (%gen-mature plan)))
         (address (reference-location-object-address model location))
         (index (%gen-mature-card-index plan address)))
    (when (and index (eql 1 (sbit (%gen-card-marks plan) index)))
      (visit-reference-location (%gen-enumeration-cycle plan) identity location))))

(defclass generational-remembered-contribution ()
  ((plan :initarg :plan :reader %gen-contribution-plan)))

(defmethod describe-barrier-contribution
    ((contribution generational-remembered-contribution))
  (values :generational-remembered '(:store :cas) nil nil nil nil nil
          :observe :retry-before-exposure/fatal-after))

(defun make-generational-nursery-space
    (&key name object-start-map forwarding extent packing-quantum role)
  (unless (member role '(:allocation :reserve))
    (%runtime-reject :invalid-space-role))
  (%check-space-extent extent packing-quantum)
  (make-instance 'generational-nursery-space
                 :name name :object-start-map object-start-map
                 :forwarding forwarding :extent extent
                 :packing-quantum packing-quantum :role role))

(defun make-generational-mature-space
    (&key name object-start-map (marks nil marks-p) extent packing-quantum
          descriptor-capacity (mark-kind :epoch))
  "Mature MarkSweep space for the generational profile.

When MARKS is not supplied, the space installs logical epoch marks over the
object-start map's domain, so a major retires marks by advancing an epoch
rather than clearing the range (collectors.tex, MarkSweep mark epoch)."
  (unless (and (typep descriptor-capacity '(integer 1 *))
               (typep extent '(integer 1 *))
               (%positive-power-of-two-p packing-quantum)
               (zerop (mod extent packing-quantum)))
    (%runtime-reject :invalid-marksweep-space))
  (unless marks-p
    (let ((domain (and (typep object-start-map 'metadata)
                       (metadata-domain object-start-map))))
      (unless domain
        (%runtime-reject :invalid-marksweep-space))
      (setf marks (ecase mark-kind
                    (:epoch (make-epoch-marks :domain domain))
                    (:bit (make-side-marks :domain domain))))))
  (make-instance 'generational-mature-space
                 :name name :object-start-map object-start-map :marks marks
                 :extent extent :packing-quantum packing-quantum
                 :descriptor-capacity descriptor-capacity))

(defmethod component-constraints ((plan generational-plan))
  (append
   (list (make-construction-constraint
         plan :equal-extent
         (list (list :placement
                     (%space-placement-id (%gen-nursery-from plan)))
               (list :placement
                     (%space-placement-id (%gen-nursery-to plan))))
         :description "Generational nursery ranges have equal Q capacity"))
   (when (%gen-mature-reserve plan)
     (list (make-construction-constraint
            plan :equal-extent
            (list (list :placement (%space-placement-id (%gen-mature plan)))
                  (list :placement
                        (%space-placement-id (%gen-mature-reserve plan))))
            :description "Generational mature copying ranges have equal Q capacity")))))

(defmethod component-resources ((plan generational-plan))
  (let* ((trace-capacity (%plan-trace-capacity plan))
         (card-cells (if (%gen-card-granularity plan)
                         (ceiling (%space-extent (%gen-mature plan))
                                  (%gen-card-granularity plan))
                         nil))
         (entries (* 2 trace-capacity)))
    (append
     (call-next-method)
     (list (make-resource-contribution
            plan (%gen-state-resource-id plan) :runtime-index-vector
            :minimum-physical-bytes (+ 16 (* 8 entries))
            :logical-entry-bound entries :auxiliary-bytes 8192
            :allocation-context :construction-only
            :exhaustion-action :reject-before-publication)
           (make-resource-contribution
            plan (%gen-source-resource-id plan) :runtime-object-vector
            :minimum-physical-bytes (+ 16 (* 8 trace-capacity))
            :logical-entry-bound trace-capacity :auxiliary-bytes 1024
            :allocation-context :construction-only
            :exhaustion-action :reject-before-publication))
     (when card-cells
       (list (make-resource-contribution
              plan (%gen-card-resource-id plan) :packed-bit-vector
              :minimum-physical-bytes (+ 16 (ceiling card-cells 8))
              :logical-entry-bound card-cells :auxiliary-bytes 512
              :allocation-context :construction-only
              :exhaustion-action :reject-before-publication))))))

(defmethod component-barrier-contributions ((plan generational-plan))
  (%gen-barrier-descriptions plan))

(defmethod map-construction-auxiliary-storage
    ((plan generational-plan) function)
  (call-next-method)
  (dolist (description (%gen-barrier-descriptions plan))
    (funcall function description))
  (%map-construction-cons-storage (%gen-barrier-descriptions plan) function)
  (values))

(defun %gen-entry-count (plan)
  (* 2 (%plan-trace-capacity plan)))

(defmethod initialize-component :after
    ((plan generational-plan) construction)
  (let ((expected (%gen-entry-count plan))
        (trace-capacity (%plan-trace-capacity plan)))
    (multiple-value-bind (storage present-p physical entries auxiliary)
        (construction-resource construction (%gen-state-resource-id plan))
      (unless (and present-p (typep storage 'simple-vector)
                   (>= physical (+ 16 (* 8 expected)))
                   (>= entries expected) (>= (length storage) expected)
                   (>= auxiliary 8192))
        (%runtime-reject :resource-capacity-mismatch))
      (let ((offset 0))
        (labels ((view (count)
                   (prog1 (make-array count :displaced-to storage
                                      :displaced-index-offset offset)
                     (incf offset count))))
          (setf (%gen-promotion-addresses plan) (view trace-capacity)
                (%gen-promotion-present plan) (view trace-capacity)))
        (unless (= offset expected)
          (%runtime-reject :resource-capacity-mismatch)))
      (fill (%gen-promotion-addresses plan) 0)
      (fill (%gen-promotion-present plan) 0)
      (setf (%gen-nursery-visitor plan) (make-instance 'generational-promotion-visitor :plan plan)
            (%gen-mature-visitor plan) (make-instance 'generational-mature-visitor :plan plan)
            (%gen-card-visitor plan) (make-instance 'generational-card-visitor :plan plan)
            (%gen-checkpoint-visitor plan) (make-instance 'generational-checkpoint-visitor :plan plan))
      (dolist (object (list (%gen-promotion-addresses plan)
                            (%gen-promotion-present plan)
                            (%gen-nursery-visitor plan)
                            (%gen-mature-visitor plan)
                            (%gen-card-visitor plan)
                            (%gen-checkpoint-visitor plan)))
        (%register-resource-auxiliary
         construction (%gen-state-resource-id plan) object)))
    (multiple-value-bind (objects present-p physical entries auxiliary)
        (construction-resource construction (%gen-source-resource-id plan))
      (unless (and present-p (typep objects 'simple-vector)
                   (>= physical (+ 16 (* 8 trace-capacity)))
                   (>= entries trace-capacity) (>= (length objects) trace-capacity)
                   (>= auxiliary 1024))
        (%runtime-reject :resource-capacity-mismatch))
      (setf (%gen-mature-source-starts plan)
            (make-array trace-capacity :displaced-to objects))
      (fill (%gen-mature-source-starts plan) nil)
      (%register-resource-auxiliary
       construction (%gen-source-resource-id plan)
       (%gen-mature-source-starts plan)))
    (when (%gen-card-granularity plan)
      (multiple-value-bind (vector present-p physical entries auxiliary)
          (construction-resource construction (%gen-card-resource-id plan))
        (let ((cells (ceiling (%space-extent (%gen-mature plan))
                              (%gen-card-granularity plan))))
          (unless (and present-p (typep vector 'simple-bit-vector)
                       (>= physical (+ 16 (ceiling cells 8)))
                       (>= entries cells) (>= (length vector) cells)
                       (>= auxiliary 512))
            (%runtime-reject :resource-capacity-mismatch))
          (setf (%gen-card-marks plan) vector
                (%gen-card-active-p plan) t)
          (fill vector 0)
          (%register-resource-auxiliary construction (%gen-card-resource-id plan)
                                        vector)))))
  (values))

(defun %valid-generational-spaces-p (from to mature reserve quantum)
  (and (%positive-power-of-two-p quantum)
       (typep from 'copying-space) (typep to 'copying-space)
       (typep mature 'promotion-space)
       (not (eq mature from)) (not (eq mature to))
       (= (%space-extent from) (%space-extent to))
       (= (%space-packing-quantum from) quantum)
       (= (%space-packing-quantum to) quantum)
       (= (%space-packing-quantum mature) quantum)
       (eq (%copying-role from) :allocation)
       (eq (%copying-role to) :reserve)
       (%copying-pair-compatible-p from to)
       (if (typep mature 'copying-space)
           (and (typep reserve 'copying-space)
                (not (eq reserve from)) (not (eq reserve to))
                (= (%space-extent mature) (%space-extent reserve))
                (= (%space-packing-quantum reserve) quantum)
                (eq (%copying-role mature) :allocation)
                (eq (%copying-role reserve) :reserve)
                (%copying-pair-compatible-p mature reserve))
           (null reserve))))

(defmethod validate-component :after
    ((plan generational-plan) configuration)
  (declare (ignore configuration))
  (when (%gen-card-granularity plan)
    (unless (and (%gen-card-granularity plan)
                 (%positive-power-of-two-p (%gen-card-granularity plan))
                 (%gen-card-marks plan))
      (%runtime-reject :invalid-generational-spaces)))
  (unless (%valid-generational-spaces-p
           (%gen-nursery-from plan) (%gen-nursery-to plan)
           (%gen-mature plan) (%gen-mature-reserve plan)
           (%plan-packing-quantum plan))
    (%runtime-reject :invalid-generational-spaces))
  (unless (and (eq (copying-partner (%gen-nursery-from plan)) (%gen-nursery-to plan))
               (eq (copying-partner (%gen-nursery-to plan)) (%gen-nursery-from plan))
               (or (null (%gen-mature-reserve plan))
                   (and (eq (copying-partner (%gen-mature plan)) (%gen-mature-reserve plan))
                        (eq (copying-partner (%gen-mature-reserve plan)) (%gen-mature plan)))))
    (%runtime-reject :invalid-generational-spaces))
  (values))

(defun make-generational-plan
    (&key nursery-from nursery-to mature mature-reserve root-client coordinator diagnostics
          registry trace-capacity conditional-capacity finalizer-capacity
          packing-quantum allocation-routes card-granularity
          movement-participants)
  (unless (%valid-generational-spaces-p
           nursery-from nursery-to mature mature-reserve packing-quantum)
    (%runtime-reject :invalid-generational-spaces))
  (when (and card-granularity
             (not (and (integerp card-granularity) (plusp card-granularity)
                       (zerop (mod (%space-extent mature) card-granularity)))))
    (%runtime-reject :invalid-card-granularity))
  (let ((plan
          (%make-common-plan-instance
           'generational-plan
           :nursery-from nursery-from :nursery-to nursery-to :mature mature
           :mature-reserve mature-reserve
           :root-client root-client :coordinator coordinator
           :diagnostics diagnostics :registry registry
           :spaces (if mature-reserve
                       (list nursery-from nursery-to mature mature-reserve)
                       (list nursery-from nursery-to mature))
           :trace-capacity trace-capacity
           :conditional-capacity conditional-capacity
           :finalizer-capacity finalizer-capacity
           :packing-quantum packing-quantum
           :allocation-routes
           (or allocation-routes
               (list (list :default nursery-from :minor)))
           :movement-participants movement-participants
           :default-algorithm :generational
           :algorithms '(:generational))))
    (setf (%gen-card-granularity plan) card-granularity
          (%gen-barrier-descriptions plan)
          (list (make-instance 'generational-remembered-contribution
                               :plan plan)))
    (%set-copying-pair nursery-from nursery-to)
    (%set-copying-pair nursery-to nursery-from)
    (when mature-reserve
      (%set-copying-pair mature mature-reserve)
      (%set-copying-pair mature-reserve mature))
    plan))

;;; ------------------------------------------------------------------
;;; Fixed conservative remembered-set barrier.

(defmethod barrier-contribution-reserve
    ((contribution generational-remembered-contribution)
     context operation location)
  (declare (ignore context operation location))
  (values contribution :ready))

(defmethod barrier-contribution-admit
    ((contribution generational-remembered-contribution)
     reservation context operation location)
  (declare (ignore context operation location))
  (if (eq reservation contribution) :complete :retry))

(defmethod barrier-contribution-before-exposure
    ((contribution generational-remembered-contribution)
     reservation context operation location old final)
  (declare (ignore contribution reservation context operation location old final))
  (values))

(defun %gen-mature-card-index (plan address)
  ;; Card index over the mature range.  The location address is the byte
  ;; address of the written slot; whole-object card activation is a
  ;; conservative superset of the paper's slot-intersection rule.
  (let* ((mature (%gen-mature plan))
         (base (%space-base mature))
         (granularity (%gen-card-granularity plan)))
    (and (integerp address) granularity
         (<= base address) (< address (%space-limit mature))
         (floor (- address base) granularity))))

(defun %gen-mark-card (plan address)
  (if (%gen-card-active-p plan)
      (let ((index (%gen-mature-card-index plan address)))
        (if index
            (setf (sbit (%gen-card-marks plan) index) 1)
            ;; A location outside the mature range cannot originate an
            ;; old-to-young remembered edge.
            nil))
      (setf (%gen-remembered-dirty-p plan) t))
  (values))

(defun %gen-cards-empty-p (plan)
  (if (%gen-card-active-p plan)
      (not (find 1 (%gen-card-marks plan)))
      (not (%gen-remembered-dirty-p plan))))

(defmethod barrier-contribution-after-exposure
    ((contribution generational-remembered-contribution)
     reservation context operation location old final)
  (declare (ignore operation old final))
  (unless (eq reservation contribution)
    (%runtime-reject :fatal-invariant))
  (let* ((plan (%gen-contribution-plan contribution))
         (model (configuration-object-model (%context-configuration context))))
    (%gen-mark-card plan (reference-location-object-address model location)))
  (values))

(defmethod barrier-contribution-cancel
    ((contribution generational-remembered-contribution) reservation)
  (unless (eq reservation contribution)
    (%runtime-reject :fatal-invariant))
  (values))

;;; ------------------------------------------------------------------
;;; Scope and bounded promotion reservation.

(defmethod %plan-stop-scope ((plan generational-plan) cycle)
  (declare (ignore plan cycle))
  ;; The hosted coordinator currently offers a complete global stop; this is
  ;; a conservative superset of the minor plan's declared mutator coverage.
  :all)

(defmethod %plan-scope-supported-p ((plan generational-plan) scope)
  (declare (ignore plan))
  (member scope '(:minor :all) :test #'eq))

(defmethod %plan-collection-space-p ((plan generational-plan) scope space)
  ;; Mature promotion has its separate provider lifecycle during a minor.
  (or (eq scope :all)
      (and (eq scope :minor)
           (or (eq space (%gen-nursery-from plan))
               (eq space (%gen-nursery-to plan))))))

(defun %gen-active-nursery (plan)
  (let ((from (%gen-nursery-from plan)) (to (%gen-nursery-to plan)))
    (cond ((eq (%copying-role from) :allocation) from)
          ((eq (%copying-role to) :allocation) to)
          (t (%runtime-reject :fatal-invariant)))))

(defmethod %space-in-cycle-scope-p :around ((space copying-space) cycle start)
  (let ((plan (%cycle-plan cycle)))
    (if (and (typep plan 'generational-plan)
             (eq (%cycle-scope cycle) :minor)
             (not (eq space (%gen-active-nursery plan))))
        nil
        (call-next-method))))

(defun %gen-reserve-cell-index (plan source address)
  (let ((index (floor (- address (%space-base source))
                      (%space-packing-quantum source))))
    (and (<= 0 index) (< index (length (%gen-promotion-addresses plan)))
         index)))

(defmethod %plan-allocation-admission-refusal ((plan generational-plan) cycle scope)
  (let ((refusal (call-next-method)))
    (when refusal (return-from %plan-allocation-admission-refusal refusal)))
  ;; Minor collection does not trace mature as a selected space, but its
  ;; promotion provider replaces mature allocator state at commit. Its
  ;; existing unpublished raw claim must settle before that owner is prepared.
  (when (and (eq scope :minor)
             (%allocator-last-valid-p (%space-allocator (%gen-mature plan))))
    (return-from %plan-allocation-admission-refusal :allocation-busy))
  (values))

(defun %gen-reserve-nursery-start (plan address)
  (when (%gen-reservation-failure plan) (return-from %gen-reserve-nursery-start))
  (let* ((source (%gen-active-nursery plan))
         (model (%space-model source))
         (start (reference-from-start model source address))
         (bytes (object-size model start))
         (alignment (object-alignment model start))
         (charged (%align-up bytes (%space-packing-quantum source)))
         (cell (%gen-reserve-cell-index plan source address)))
    (unless (and cell (%positive-power-of-two-p alignment)
                 (<= alignment (%space-packing-quantum source)))
      (setf (%gen-reservation-failure plan) :fatal-invariant)
      (return-from %gen-reserve-nursery-start))
    (multiple-value-bind (destination success-p)
        (reserve-promotion (%gen-mature plan) (%gen-enumeration-cycle plan)
                           charged (%space-packing-quantum source)
                           (object-kind model start))
      (unless success-p
        (setf (%gen-reservation-failure plan) :capacity-exhausted)
        (return-from %gen-reserve-nursery-start))
      (setf (aref (%gen-promotion-addresses plan) cell) destination
            (aref (%gen-promotion-present plan) cell) 1
            (%gen-promotion-count plan) (1+ (%gen-promotion-count plan)))
      ;; The address is now owned by the bounded plan journal. The shadow
      ;; allocator is rolled back as a whole on preflight cancellation; its
      ;; per-call raw receipt must settle before reserving the next address.
      (%commit-raw-allocation (%space-promotion-allocator (%gen-mature plan)))))
  (values))

(defun %gen-snapshot-mature-start (plan address)
  (let ((index (%gen-mature-object-count plan)))
    (when (>= index (length (%gen-mature-source-starts plan)))
      (setf (%gen-reservation-failure plan) :capacity-exhausted)
      (return-from %gen-snapshot-mature-start))
    (let ((mature (%gen-mature plan)))
      (setf (aref (%gen-mature-source-starts plan) index)
            (reference-from-start (%space-model mature) mature address))
      (incf (%gen-mature-object-count plan))))
  (values))

(defun %gen-snapshot-mature-sources (plan cycle)
  (fill (%gen-mature-source-starts plan) nil)
  (setf (%gen-mature-object-count plan) 0
        (%gen-reservation-failure plan) nil
        (%gen-enumeration-cycle plan) cycle)
  (let ((mature (%gen-mature plan)))
    (metadata-map-present (%space-object-start-map mature)
                          (%space-range mature)
                          (%gen-mature-visitor plan)))
  (if (%gen-reservation-failure plan)
      (values :failed (%gen-reservation-failure plan))
      (values :complete nil)))

(defun %gen-reserve-promotions (plan cycle)
  (fill (%gen-promotion-addresses plan) 0)
  (fill (%gen-promotion-present plan) 0)
  (setf (%gen-reservation-failure plan) nil
        (%gen-promotion-count plan) 0
        (%gen-enumeration-cycle plan) cycle)
  (multiple-value-bind (status reason)
      (prepare-promotion-space (%gen-mature plan) cycle)
    (unless (eq status :complete)
      (cancel-promotion-space (%gen-mature plan) cycle)
      (return-from %gen-reserve-promotions (values status reason))))
  (let ((source (%gen-active-nursery plan))
        (mature (%gen-mature plan)))
    (metadata-map-present (%space-object-start-map source) (%space-range source)
                          (%gen-nursery-visitor plan))
    (when (%gen-reservation-failure plan)
      (cancel-promotion-space mature cycle)
      (return-from %gen-reserve-promotions
        (values :failed (%gen-reservation-failure plan))))
    ;; A minor's mature free candidate is built AFTER promotion, so its starts
    ;; are the mature snapshot plus every promoted destination.  Each live start
    ;; can open at most one free interval, so bound the descriptor demand by
    ;; mature PLUS promoted starts, not the mature count alone.
    (unless (promotion-reclamation-admitted-p
             mature cycle (+ (%gen-mature-object-count plan)
                             (%gen-promotion-count plan)))
      (cancel-promotion-space mature cycle)
      (return-from %gen-reserve-promotions
        (values :failed :capacity-exhausted))))
  (values :complete nil))

(defmethod %prepare-cycle-spaces ((plan generational-plan) cycle)
  (call-next-method)
  ;; Cards set by writers since the last cycle remain set for this cycle's scan;
  ;; a card clears only after the scan completes (see %finish-plan-reclamation).
  (unless (%gen-card-active-p plan)
    (setf (%gen-remembered-candidate-p plan) nil))
  (multiple-value-bind (status reason)
      (%gen-snapshot-mature-sources plan cycle)
    (unless (eq status :complete)
      (return-from %prepare-cycle-spaces (values status reason))))
  ;; A major must be able to reclaim mature garbage even when that space
  ;; cannot reserve promotions. Equal nursery extents already reserve enough
  ;; to-space for every young survivor. Only minors require promotion room.
  (if (eq (%cycle-scope cycle) :all)
      ;; Mature reclamation still needs its worst-case free-interval reserve.
      ;; A major adds no promoted mature objects, unlike the minor path below.
      (if (promotion-reclamation-admitted-p
           (%gen-mature plan) cycle (%gen-mature-object-count plan))
          (values :complete nil)
          (values :failed :capacity-exhausted))
      (%gen-reserve-promotions plan cycle)))

(defmethod %cancel-plan-preflight ((plan generational-plan) cycle)
  (when (eq (%cycle-scope cycle) :minor)
    (cancel-promotion-space (%gen-mature plan) cycle))
  (values))

;;; ------------------------------------------------------------------
;;; Promotion and scope.

(defun %gen-promotion-destination (plan source start)
  (let* ((address (reference-address (%space-model source) start))
         (cell (%gen-reserve-cell-index plan source address)))
    (unless (and cell (eql 1 (aref (%gen-promotion-present plan) cell)))
      (%runtime-reject :fatal-invariant))
    (aref (%gen-promotion-addresses plan) cell)))

(defun %reserve-promotion-copy-destination (space cycle start model)
  (let* ((plan (%cycle-plan cycle))
         (destination (%gen-mature plan))
         (bytes (object-size model start))
         (alignment (object-alignment model start))
         (address (%gen-promotion-destination plan space start)))
    (unless (and (typep bytes '(integer 1 *))
                 (%positive-power-of-two-p alignment)
                 (<= alignment (%space-packing-quantum space))
                 (<= (%space-base destination) address)
                 (<= (+ address bytes) (%space-limit destination)))
      (return-from %reserve-promotion-copy-destination
        (values nil nil nil nil :fatal-invariant)))
    ;; The mature provider reserved this Q-charged, aligned address before
    ;; forwarding. No ALLOCATE-RAW runs here: the common action must neither
    ;; commit nor cancel the mature allocator's unrelated native reservation.
    (values destination address bytes nil nil)))

(defmethod reserve-copy-destination
    ((plan generational-plan) (space copying-space) cycle start model)
  (if (and (eq (%cycle-scope cycle) :minor)
           (eq space (%gen-active-nursery plan)))
      (%reserve-promotion-copy-destination space cycle start model)
      (call-next-method)))

;;; ------------------------------------------------------------------
;;; Mature remembered sources and conditional closure.

(defun %gen-scan-card-strong-source (plan start)
  ;; Paper rule (collectors.tex): a set card scans the allocated predecessor
  ;; whose extent overlaps it and every allocated start below its exclusive end,
  ;; with only strong slots that intersect the card.  Since a whole mature
  ;; object activates the card containing its address, every start whose object
  ;; intersects a set card is itself marked; scanning the marked starts and
  ;; pruning slot addresses outside set cards is exactly the three-part rule
  ;; over the authoritative object-start map.
  (let ((model (%space-model (%gen-mature plan))))
    (map-reference-locations model start (%gen-card-visitor plan))
    (values)))

(defun %gen-highest-set-card (plan)
  ;; Exclusive card index one past the highest set card, or NIL when none is
  ;; set.  Every allocated start whose object intersects a set card lies at or
  ;; below the end of that card, so starts above this bound need no scan.
  (when (%gen-card-active-p plan)
    (let ((marks (%gen-card-marks plan)))
      (loop for index downfrom (1- (length marks)) to 0
            when (eql 1 (sbit marks index))
              do (return (1+ index))))))

(defmethod %trace-plan-additional-roots ((plan generational-plan) cycle)
  (when (and (eq (%cycle-scope cycle) :minor)
             (not (%gen-cards-empty-p plan)))
    (setf (%gen-enumeration-cycle plan) cycle)
    (if (%gen-card-active-p plan)
        (let* ((mature (%gen-mature plan))
               (highest (%gen-highest-set-card plan))
               ;; Exclusive byte address of the highest set card.  Every start
               ;; that intersects a set card lies below it; starts above need no
               ;; scan (interior slots are card-pruned by the scanner).
               (end (and highest
                         (+ (%space-base mature)
                            (* highest (%gen-card-granularity plan))))))
          (let ((model (%space-model mature)))
            (dotimes (index (%gen-mature-object-count plan))
              (let ((start (aref (%gen-mature-source-starts plan) index)))
                (when (and end
                           (< (reference-address model start) end))
                  (%gen-scan-card-strong-source plan start))))))
        ;; No exact card coverage: conservatively scan every mature source.
        (dotimes (index (%gen-mature-object-count plan))
          (map-reference-locations
           (%space-model (%gen-mature plan))
           (aref (%gen-mature-source-starts plan) index)
           cycle))))
  (if (%trace-failed-reason (%cycle-trace cycle))
      (values :failed (%trace-failed-reason (%cycle-trace cycle)))
      (values :complete nil)))

(defmethod %map-plan-conditional-sources
    ((plan generational-plan) cycle function)
  (if (eq (%cycle-scope cycle) :minor)
      (progn
        ;; Preexisting mature sources are snapshotted before any promotion, so
        ;; scanning them cannot mutate the metadata traversal being used.
        (dotimes (index (%gen-mature-object-count plan))
          (visit-discovered-object function (%gen-mature plan)
                   (aref (%gen-mature-source-starts plan) index)))
        ;; Promoted destinations are ordinary trace discoveries and are not in
        ;; the preexisting mature snapshot.
        (call-next-method))
      (call-next-method))
  (values))

;;; ------------------------------------------------------------------
;;; Reclamation and closed publication.

(defun %gen-cancel-ready (plan cycle spaces participants)
  (loop for participant in (%plan-movement-participants plan)
        repeat participants do (cancel-movement-participant participant cycle))
  (dotimes (index (min spaces 2))
    (cancel-reclaim-space (aref (%cycle-spaces cycle) index) cycle))
  (when (eq (%cycle-scope cycle) :minor)
    (cancel-promotion-space (%gen-mature plan) cycle))
  (values))

(defmethod %prepare-plan-reclamation ((plan generational-plan) cycle)
  (when (eq (%cycle-scope cycle) :all)
    (multiple-value-bind (status reason) (call-next-method)
      (unless (%gen-card-active-p plan)
        (setf (%gen-remembered-candidate-p plan) (eq status :complete)))
      (return-from %prepare-plan-reclamation (values status reason))))
  (let ((ready-spaces 0)
        (ready-participants 0))
    (loop for space across (%cycle-spaces cycle) while space do
      (multiple-value-bind (status reason) (reclaim-space space cycle)
        (unless (eq status :ready)
          (%gen-cancel-ready plan cycle ready-spaces ready-participants)
          (return-from %prepare-plan-reclamation
            (values :failed (or reason :preflight-failed))))
        (incf ready-spaces)))
    (let ((mature (%gen-mature plan)))
      (multiple-value-bind (status reason)
          (reclaim-promotion-space mature cycle)
        (unless (eq status :ready)
          (%gen-cancel-ready plan cycle ready-spaces ready-participants)
          (return-from %prepare-plan-reclamation
            (values :failed (or reason :preflight-failed))))
        (incf ready-spaces)))
    (dolist (participant (%plan-movement-participants plan))
      (multiple-value-bind (status reason)
          (prepare-movement-participant participant cycle)
        (unless (eq status :ready)
          (%gen-cancel-ready plan cycle ready-spaces ready-participants)
          (return-from %prepare-plan-reclamation
            (values :failed (or reason :preflight-failed))))
        (incf ready-participants)))
    ;; Minors promote every young survivor, leaving no nursery targets.
    ;; The full-cycle arm above stages conservative remembered coverage.
    (unless (%gen-card-active-p plan)
      (setf (%gen-remembered-candidate-p plan) nil))
    (values :complete nil)))

(defmethod %finish-plan-reclamation ((plan generational-plan) cycle)
  (if (eq (%cycle-scope cycle) :all)
      (progn
        (call-next-method)
        (when (%gen-mature-reserve plan)
          (rotatef (%gen-mature plan) (%gen-mature-reserve plan))))
      (progn
        (dolist (participant (%plan-movement-participants plan))
          (finish-movement-participant participant cycle))
        (loop for space across (%cycle-spaces cycle) while space do
          (finish-space space cycle))
        (finish-promotion-space (%gen-mature plan) cycle)))
  (if (%gen-card-active-p plan)
      ;; A minor's scan is the complete rescan for every card it read, so the
      ;; cards clear now.  A major leaves corrected mature slots pointing into
      ;; the surviving nursery without a fresh store, so every card stays set.
      (fill (%gen-card-marks plan) (if (eq (%cycle-scope cycle) :all) 1 0))
      (setf (%gen-remembered-dirty-p plan)
            (%gen-remembered-candidate-p plan)))
  (values :complete nil))

;;; Owner-local carried checkpoint state.
(defmethod visit-reference-location ((visitor generational-checkpoint-visitor) identity location)
  (declare (ignore identity))
  (let* ((plan (%generational-visitor-plan visitor)) (configuration (%plan-configuration plan))
         (model (configuration-object-model configuration)) (value (load-reference model location)))
    (when (valid-reference-p model value)
      (multiple-value-bind (start descriptor) (normalize-reference model value)
        (declare (ignore descriptor))
        (let ((owner (space-of-reference (configuration-layout configuration) model start)))
          (when (or (eq owner (%gen-nursery-from plan)) (eq owner (%gen-nursery-to plan)))
            (unless (if (%gen-card-active-p plan)
                        (let ((index (%gen-mature-card-index plan
                                       (reference-location-object-address model location))))
                          (and index (= 1 (sbit (%gen-card-marks plan) index))))
                        (%gen-remembered-dirty-p plan))
              (setf (%gen-checkpoint-valid-p visitor) nil))))))))
(defun %checkpoint-generational-valid-p (plan)
  (let* ((mature (%gen-mature plan)) (reserve (%gen-mature-reserve plan))
         (from (%gen-nursery-from plan)) (to (%gen-nursery-to plan))
         (visitor (%gen-checkpoint-visitor plan)))
    ;; A nested validator must not overwrite an outer invocation's receipt.
    (when (or (not (typep visitor 'generational-checkpoint-visitor))
              (not (eq (%generational-visitor-plan visitor) plan))
              (not (and (typep (%gen-nursery-visitor plan) 'generational-promotion-visitor)
                        (eq (%generational-visitor-plan (%gen-nursery-visitor plan)) plan)))
              (not (and (typep (%gen-mature-visitor plan) 'generational-mature-visitor)
                        (eq (%generational-visitor-plan (%gen-mature-visitor plan)) plan)))
              (not (and (typep (%gen-card-visitor plan) 'generational-card-visitor)
                        (eq (%generational-visitor-plan (%gen-card-visitor plan)) plan)))
              (%gen-checkpoint-active-p visitor))
      (return-from %checkpoint-generational-valid-p nil))
    (setf (%gen-checkpoint-active-p visitor) t (%gen-checkpoint-valid-p visitor) t)
    (unwind-protect
      (and (eq (copying-partner from) to) (eq (copying-partner to) from)
         (if (typep mature 'copying-space)
             (and reserve (eq (copying-role mature) :allocation)
                  (eq (copying-role reserve) :reserve) (eq (copying-partner mature) reserve))
             (null reserve))
         (or (not (%gen-card-active-p plan))
             (and (%positive-power-of-two-p (%gen-card-granularity plan))
                  (typep (%gen-card-marks plan) 'simple-bit-vector)
                  (= (length (%gen-card-marks plan))
                     (ceiling (%space-extent mature) (%gen-card-granularity plan)))))
         (multiple-value-bind (base limit granularity) (metadata-bounds (%space-object-start-map mature))
           (loop for address from base below limit by granularity do
             (when (eql 1 (metadata-ref (%space-object-start-map mature) address))
               (map-reference-locations (%space-model mature)
                 (reference-from-start (%space-model mature) mature address) visitor)))
           (%gen-checkpoint-valid-p visitor)))
      (setf (%gen-checkpoint-active-p visitor) nil))))

(%define-settled-checkpoint-owner generational-plan)
(%define-settled-checkpoint-owner generational-nursery-space)
(%define-settled-checkpoint-owner generational-mature-space)
(%define-settled-checkpoint-owner generational-remembered-contribution)
(defmethod checkpoint-owner-valid-p ((plan generational-plan) configuration mode)
  (%checkpoint-with-valid-base (%checkpoint-generational-valid-p plan)))
(defmethod checkpoint-owner-valid-p
    ((owner generational-remembered-contribution) configuration mode)
  (%checkpoint-valid-result
   (and (eq mode :settled)
        (eq (%gen-contribution-plan owner) (configuration-plan configuration)))))
