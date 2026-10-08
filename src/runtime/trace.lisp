;;;; Shared sequential reference dispatcher, claims, work and discovery replay.
(in-package #:clamsara)

;;; A plan may exclude a space from tracing even under an admitted scope.  The
;;; required reference plans trust every space under :ALL; NoGC trusts none, so
;;; its objects keep their exact encodings and no reclaim work is generated.
(defgeneric %plan-trusts-space-in-cycle-p (plan space))
(defmethod %plan-trusts-space-in-cycle-p ((plan sequential-runtime-plan) space)
  (declare (ignore plan space)) t)

(defgeneric %space-in-cycle-scope-p (space cycle start))
(defmethod %space-in-cycle-scope-p ((space component) cycle start)
  (declare (ignore start))
  (and (eq (%cycle-scope cycle) :all)
       (%plan-trusts-space-in-cycle-p (%cycle-plan cycle) space)))

(defun %trace-maximum-generation (context)
  (min (floor (floor (- most-positive-fixnum 2) 2) (%trace-capacity context))
       (floor most-positive-fixnum 4)))

(defun %require-next-trace-generation (context)
  (when (>= (%trace-generation context) (%trace-maximum-generation context))
    (%runtime-reject :generation-exhausted))
  (values))

(defun %trace-cell-state (context index)
  (let ((encoded (aref (%trace-states context) index)))
    (cond ((null encoded) nil)
          ((not (typep encoded '(integer 0 #.most-positive-fixnum))) :invalid)
          ((/= (floor encoded 4) (%trace-generation context)) nil)
          (t (case (mod encoded 4)
               (1 :claimed) (2 :committed) (3 :abandoned) (otherwise :invalid))))))

(defun (setf %trace-cell-state) (state context index)
  (setf (aref (%trace-states context) index)
        (+ (* 4 (%trace-generation context))
           (ecase state (:claimed 1) (:committed 2) (:abandoned 3))))
  state)

(defun %reset-trace-context (context scope)
  (%require-next-trace-generation context)
  (incf (%trace-generation context))
  ;; The source state carries its generation. Work is a count-bounded prefix.
  ;; Old addresses and plan-owned space references need no capacity-wide wipe.
  (setf (%trace-scope context) scope (%trace-reserved-count context) 0
        (%trace-committed-count context) 0 (%trace-take-index context) 0
        (%trace-active-index context) nil (%trace-failed-reason context) nil)
  context)

(defmethod begin-trace-context ((cycle sequential-cycle) scope work-capacity)
  (let ((context (%cycle-trace cycle)))
    (unless (and (typep work-capacity '(integer 0 *))
                 (<= work-capacity (%trace-capacity context)))
      (%runtime-reject :capacity-exhausted))
    ;; The required sequential plan always admits discovery.  A zero bound can
    ;; only be used with an empty/noncollecting scope, which this plan does not
    ;; claim.
    (when (zerop work-capacity) (%runtime-reject :capacity-exhausted))
    (%reset-trace-context context scope)))

(defmethod trace-scope-contains-p ((context sequential-trace-context) space start)
  (let ((cycle (trace-context-cycle context)))
    (and (%cycle-space-selected-p cycle space)
         (%space-in-cycle-scope-p space cycle start))))

(defun %trace-index-in-space (context offset space address)
  (let ((quantum (%space-packing-quantum space)))
    (when (and (<= (%space-base space) address) (< address (%space-limit space))
               (zerop (mod (- address (%space-base space)) quantum)))
      (let ((index (+ offset (floor (- address (%space-base space)) quantum))))
        (and (< index (%trace-capacity context)) index)))))

(defgeneric %trace-plan-direct-index (plan context space address))
(defmethod %trace-plan-direct-index ((plan sequential-runtime-plan) context space address)
  (let ((offset 0))
    (dolist (candidate (%plan-spaces plan))
      (let* ((quantum (%space-packing-quantum candidate))
             (cells (ceiling (%space-extent candidate) quantum)))
        (when (eq candidate space)
          (return-from %trace-plan-direct-index (%trace-index-in-space context offset candidate address)))
        (incf offset cells)))
    nil))

(defun %trace-direct-index (context space address)
  (%trace-plan-direct-index (%cycle-plan (trace-context-cycle context)) context space address))

(defun %trace-source-address (context start)
  (reference-address
   (configuration-object-model
    (%cycle-configuration (trace-context-cycle context)))
   start))

(defun %trace-relative-space-bounds (space)
  (let ((base (%space-base space)) (limit (%space-limit space))
        (extent (%space-extent space)))
    ;; Validate every arithmetic operand first. Matching resolved FIXNUM
    ;; geometry proves BASE + CODE - 1 remains below the admitted LIMIT.
    (unless (and (typep base '(integer 0 #.most-positive-fixnum))
                 (typep limit '(integer 1 #.most-positive-fixnum))
                 (typep extent '(integer 1 #.most-positive-fixnum))
                 (<= extent 4294967295) (< base limit)
                 (= extent (- limit base)))
      (%runtime-reject :fatal-invariant))
    (values base limit)))

(defun %trace-recorded-address (spaces offsets index)
  (let ((space (%runtime-space-ref spaces index)) (code (aref offsets index)))
    (when space
      (unless (typep code '(integer 1 #.most-positive-fixnum))
        (%runtime-reject :fatal-invariant))
      (multiple-value-bind (base limit) (%trace-relative-space-bounds space)
        (unless (<= code (- limit base)) (%runtime-reject :fatal-invariant))
        (+ base (1- code))))))

(defun (setf %trace-recorded-address) (address spaces offsets index)
  (let ((space (%runtime-space-ref spaces index)))
    (unless (and space (typep address '(integer 0 #.most-positive-fixnum)))
      (%runtime-reject :fatal-invariant))
    (multiple-value-bind (base limit) (%trace-relative-space-bounds space)
      (unless (<= base address (1- limit)) (%runtime-reject :fatal-invariant))
      (setf (aref offsets index) (1+ (- address base)))))
  address)

(defgeneric %trace-source-address-at (context index))
(defgeneric (setf %trace-source-address-at) (address context index))
(defgeneric %trace-work-address-at (context index))
(defgeneric (setf %trace-work-address-at) (address context index))
(defmethod %trace-source-address-at ((context sequential-trace-context) index)
  (aref (%trace-source-addresses context) index))
(defmethod (setf %trace-source-address-at) (address (context sequential-trace-context) index)
  (setf (aref (%trace-source-addresses context) index) address))
(defmethod %trace-work-address-at ((context sequential-trace-context) index)
  (aref (%trace-work-addresses context) index))
(defmethod (setf %trace-work-address-at) (address (context sequential-trace-context) index)
  (setf (aref (%trace-work-addresses context) index) address))
(defmethod %trace-source-address-at ((context relative-address-trace-context) index)
  (%trace-recorded-address (%trace-source-spaces context)
                           (%trace-source-addresses context) index))
(defmethod (setf %trace-source-address-at) (address (context relative-address-trace-context) index)
  (setf (%trace-recorded-address (%trace-source-spaces context)
                                (%trace-source-addresses context) index) address))
(defmethod %trace-work-address-at ((context relative-address-trace-context) index)
  (%trace-recorded-address (%trace-work-spaces context)
                           (%trace-work-addresses context) index))
(defmethod (setf %trace-work-address-at) (address (context relative-address-trace-context) index)
  (setf (%trace-recorded-address (%trace-work-spaces context)
                                (%trace-work-addresses context) index) address))

(defun %trace-work-start (context space address)
  ;; Rebuild the canonical destination reference at the model boundary.
  (reference-from-start
   (configuration-object-model
    (%cycle-configuration (trace-context-cycle context)))
   space address))

(defun %trace-source-index (context space start)
  (let* ((address (%trace-source-address context start))
         (index (%trace-direct-index context space address)))
    (when (and index
               (%trace-cell-state context index)
               (eq space (%runtime-space-ref (%trace-source-spaces context) index))
               (eql address (%trace-source-address-at context index))
               (not (eq :abandoned (%trace-cell-state context index))))
      index)))

(defun %make-trace-capability (context index kind)
  ;; Immutable bounded fixnum: [generation | direct source index | kind].
  (+ (* 2 (+ index (* (%trace-generation context)
                      (%trace-capacity context))))
     kind))

(defun %decode-trace-capability (context token expected-kind)
  (when (typep token '(integer 1 #.most-positive-fixnum))
    (let* ((kind (mod token 2))
           (payload (floor token 2))
           (capacity (%trace-capacity context))
           (index (mod payload capacity))
           (generation (floor payload capacity)))
      (when (and (= kind expected-kind)
                 (= generation (%trace-generation context))
                 (< index capacity)
                 (eq :claimed (%trace-cell-state context index)))
        index))))

(defmethod trace-claim-object ((context sequential-trace-context) space start)
  (when (%trace-failed-reason context)
    (return-from trace-claim-object (values :failed nil nil)))
  (let* ((address (%trace-source-address context start))
         (direct-index (%trace-direct-index context space address)))
    (unless direct-index
      (trace-fail context :fatal-invariant)
      (return-from trace-claim-object (values :failed nil nil)))
    (let ((state (%trace-cell-state context direct-index)))
      (when state
        (unless (and (eq space (%runtime-space-ref (%trace-source-spaces context) direct-index))
                     (eql address
                          (%trace-source-address-at context direct-index)))
          (trace-fail context :fatal-invariant)
          (return-from trace-claim-object (values :failed nil nil)))
        (return-from trace-claim-object
          (case state
            (:committed (values :seen nil nil))
            (:claimed
             (trace-fail context :fatal-invariant)
             (values :failed nil nil))
            (otherwise
             (trace-fail context :fatal-invariant)
             (values :failed nil nil)))))
      (when (>= (%trace-reserved-count context) (%trace-capacity context))
        (trace-fail context :capacity-exhausted)
        (return-from trace-claim-object (values :failed nil nil)))
      (setf (%runtime-space-ref (%trace-source-spaces context) direct-index) space
            (%trace-source-address-at context direct-index) address
            (%trace-cell-state context direct-index) :claimed)
      (incf (%trace-reserved-count context))
      (values :first
              (%make-trace-capability context direct-index 0)
              (%make-trace-capability context direct-index 1)))))

(defmethod trace-await-claim ((context sequential-trace-context) space start)
  (let ((index (%trace-source-index context space start)))
    (cond ((null index) :failed)
          ((eq :committed (%trace-cell-state context index)) :complete)
          (t :failed))))

(defmethod trace-commit-object ((context sequential-trace-context)
                                claim reservation work-space work-start)
  (let ((claim-index (%decode-trace-capability context claim 0))
        (reservation-index (%decode-trace-capability context reservation 1)))
    (unless (and claim-index reservation-index
                 (= claim-index reservation-index))
      (trace-fail context :fatal-invariant)
      (return-from trace-commit-object :not-owner))
    (when (%trace-failed-reason context)
      (return-from trace-commit-object :failed))
    (let ((work-index (%trace-committed-count context)))
      (when (>= work-index (%trace-capacity context))
        (trace-fail context :capacity-exhausted)
        (return-from trace-commit-object :failed))
      (setf (%runtime-space-ref (%trace-work-spaces context) work-index) work-space
            (%trace-work-address-at context work-index)
            (%trace-source-address context work-start)
            (%trace-cell-state context claim-index) :committed)
      (incf (%trace-committed-count context))
      (%cycle-counter-incf (trace-context-cycle context) :objects-discovered)
      :complete)))

(defmethod trace-abandon-object ((context sequential-trace-context)
                                 claim reservation reason)
  (let ((claim-index (%decode-trace-capability context claim 0))
        (reservation-index (%decode-trace-capability context reservation 1)))
    (if (and claim-index reservation-index (= claim-index reservation-index))
        (setf (%trace-cell-state context claim-index) :abandoned)
        (setf reason :fatal-invariant)))
  (trace-fail context reason)
  (values))

(defmethod trace-take-work ((context sequential-trace-context) worker)
  (declare (ignore worker))
  (cond
    ((%trace-failed-reason context) (values nil nil :failed))
    ((%trace-active-index context) (values nil nil :wait))
    ((< (%trace-take-index context) (%trace-committed-count context))
     (let ((index (%trace-take-index context)))
       (setf (%trace-active-index context) index)
       (values (%runtime-space-ref (%trace-work-spaces context) index)
               (%trace-work-start context
                                  (%runtime-space-ref (%trace-work-spaces context) index)
                                  (%trace-work-address-at context index))
               :work)))
    ((< (%trace-committed-count context) (%trace-reserved-count context))
     (values nil nil :wait))
    (t (values nil nil :quiescent))))

(defmethod trace-finish-work ((context sequential-trace-context) worker space start)
  (declare (ignore worker))
  (let ((index (%trace-active-index context)))
    (unless (and index
                 (eq space (%runtime-space-ref (%trace-work-spaces context) index))
                 (eql (%trace-source-address context start)
                      (%trace-work-address-at context index)))
      (trace-fail context :fatal-invariant)
      (return-from trace-finish-work (values)))
    (setf (%trace-active-index context) nil
          (%trace-take-index context) (1+ index))
    (values)))

(defmethod trace-fail ((context sequential-trace-context) reason)
  (unless (%trace-failed-reason context)
    (setf (%trace-failed-reason context) reason))
  (values))

(defmethod finish-trace-context ((context sequential-trace-context))
  (cond ((%trace-failed-reason context)
         (values :failed (%trace-failed-reason context)))
        ((and (= (%trace-take-index context) (%trace-committed-count context))
              (= (%trace-committed-count context)
                 (%trace-reserved-count context))
              (null (%trace-active-index context)))
         (values :complete nil))
        (t (values :failed :fatal-invariant))))

(defmethod map-trace-discoveries ((context sequential-trace-context) function)
  (dotimes (index (%trace-committed-count context))
    (visit-discovered-object function
             (%runtime-space-ref (%trace-work-spaces context) index)
             (%trace-work-start context
                                (%runtime-space-ref (%trace-work-spaces context) index)
                                (%trace-work-address-at context index))))
  (values))

(defun %metadata-present-p (metadata key)
  (let ((value (metadata-ref metadata key)))
    (and value (not (eql value 0)))))

(defmethod trace-reference ((context sequential-trace-context) reference)
  (let* ((cycle (trace-context-cycle context))
         (configuration (%cycle-configuration cycle))
         (model (configuration-object-model configuration)))
    (unless (valid-reference-p model reference)
      (return-from trace-reference reference))
    (multiple-value-bind (start descriptor) (normalize-reference model reference)
      (let ((space (space-of-reference (configuration-layout configuration) model start)))
        (unless space
          (trace-fail context :fatal-invariant)
          (return-from trace-reference reference))
        (unless (%metadata-present-p (%space-object-start-map space)
                                    (reference-address model start))
          (trace-fail context :fatal-invariant)
          (return-from trace-reference reference))
        (unless (trace-scope-contains-p context space start)
          ;; Preserve the exact original encoding outside explicit scope.
          (return-from trace-reference reference))
        (let ((new-start (trace-object space context start)))
          (if (%trace-failed-reason context)
              reference
              (rebuild-reference model new-start descriptor)))))))

(defgeneric %trace-plan-root-location (plan cycle root-client location))
(defmethod %trace-plan-root-location ((plan sequential-runtime-plan) cycle root-client location)
  (declare (ignore plan))
  (let ((roots (%plan-root-client (%cycle-plan cycle))))
    (unless (eq root-client roots)
      (trace-fail (%cycle-trace cycle) :fatal-invariant)
      (return-from %trace-plan-root-location (values)))
    (let* ((old (load-root roots location))
           (new (trace-reference (%cycle-trace cycle) old)))
      (unless (%trace-failed-reason (%cycle-trace cycle))
        (store-root roots location new)))))

(defun %trace-root-location (cycle root-client location)
  (%trace-plan-root-location (%cycle-plan cycle) cycle root-client location))

(defmethod visit-root-snapshot ((cycle sequential-cycle) snapshot) (map-root-locations snapshot cycle))
(defmethod visit-root-location ((cycle sequential-cycle) client location) (%trace-root-location cycle client location))
(defmethod visit-reference-location ((cycle sequential-cycle) identity location)
  (declare (ignore identity)) (%trace-strong-location cycle location))

(defgeneric %trace-plan-strong-location (plan cycle location))
(defmethod %trace-plan-strong-location ((plan sequential-runtime-plan) cycle location)
  (declare (ignore plan))
  (let* ((model (configuration-object-model (%cycle-configuration cycle)))
         (old (load-reference model location))
         (new (trace-reference (%cycle-trace cycle) old)))
    (unless (%trace-failed-reason (%cycle-trace cycle))
      (store-reference-raw model location new))))

(defun %trace-strong-location (cycle location)
  (%trace-plan-strong-location (%cycle-plan cycle) cycle location))

(defun %drain-strong-work (cycle)
  (let ((context (%cycle-trace cycle))
        (model (configuration-object-model (%cycle-configuration cycle))))
    (loop
      (multiple-value-bind (space start status)
          (trace-take-work context cycle)
        (case status
          (:work
           ;; Unknown client exits belong to the outer cycle owner.  An active
           ;; scan or raw store has no effect-free cancellation receipt.
           (map-reference-locations model start cycle)
           (trace-finish-work context cycle space start))
          (:quiescent (return (values :complete nil)))
          (:failed (return (values :failed (%trace-failed-reason context))))
          (:wait
           ;; No concurrent producer exists in this profile.  WAIT therefore
           ;; denotes an invariant fault rather than a spin or mutator wait.
           (trace-fail context :fatal-invariant)
           (return (values :failed (%trace-failed-reason context)))))))))

(defun %record-cycle-movement (cycle old new)
  (let ((index (%cycle-movement-count cycle)))
    (when (>= index (length (%cycle-movement-old cycle)))
      (trace-fail (%cycle-trace cycle) :capacity-exhausted)
      (return-from %record-cycle-movement nil))
    (setf (aref (%cycle-movement-old cycle) index) old
          (aref (%cycle-movement-new cycle) index) new)
    (incf (%cycle-movement-count cycle))
    (%cycle-counter-incf cycle :objects-moved)
    t))

(defun %record-cycle-death (cycle space start)
  (let ((index (%cycle-death-count cycle)))
    (when (>= index (length (%cycle-death-starts cycle)))
      (return-from %record-cycle-death nil))
    (setf (%runtime-space-ref (%cycle-death-spaces cycle) index) space
          (aref (%cycle-death-starts cycle) index) start)
    (incf (%cycle-death-count cycle))
    (%cycle-counter-incf cycle :objects-dead)
    t))

(defmethod map-cycle-movements ((cycle sequential-cycle) function)
  (dotimes (index (%cycle-movement-count cycle))
    (visit-cycle-movement function (aref (%cycle-movement-old cycle) index)
             (aref (%cycle-movement-new cycle) index)))
  (values))

(defmethod map-cycle-deaths ((cycle sequential-cycle) function)
  (dotimes (index (%cycle-death-count cycle))
    (visit-cycle-death function (%runtime-space-ref (%cycle-death-spaces cycle) index)
             (aref (%cycle-death-starts cycle) index)))
  (values))
