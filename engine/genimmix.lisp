(in-package #:clamsara)

;;; A copying nursery with direct promotion into mark-region mature storage.
;;; Unlike region-age copying-generation, there is no survivor semispace or
;;; cell-count promotion contract. The allocator proves free RUN capacity.
(defclass genimmix (precise-collector bounded-marking)
  ((nursery :type bounded-bump-allocator :initarg :nursery :reader genimmix-nursery)
   (mature :type immix-allocator :initarg :mature :reader genimmix-mature)
   (barrier :type dirty-object-barrier :initarg :barrier :reader genimmix-barrier)
   (mature-marks :type mark-storage :initarg :mature-marks :reader genimmix-mature-marks)
   (nursery-marks :type mark-storage :initarg :nursery-marks :reader genimmix-nursery-marks)
   (forwarding :type forwarding-storage :initarg :forwarding :reader collector-forwarding)
   (promoted-blocks :type host-bit-stratum :initarg :promoted-blocks :reader %genimmix-promoted-blocks)
   ;; This public option accepts generalized booleans.
   (defragment :type t :initarg :defragment :reader genimmix-defragment)
   (mode :type (member :mark :minor-mark :minor :major) :initform :mark
         :accessor genimmix-mode)
   (stats :type (simple-array (unsigned-byte 64) (2))
          :initform (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
          :reader %genimmix-stats)))

(define-atomic-counters (%genimmix-stats 2 :inc %genimmix-stat-inc)
  (genimmix-minor-count :const +genimmix-stat-minor+)
  (genimmix-major-count :const +genimmix-stat-major+))

(defun make-immix-pending (nursery mature)
  "Exact-capacity work provider: one gray bit per possible Immix or nursery start."
  (make-region-pending (vector nursery mature)))

(defun make-genimmix (nursery mature barrier &key (class 'genimmix)
                                               (work (make-work-buffer 1024))
                                               (mature-marks (make-bit-marks mature))
                                               (nursery-marks (make-bit-marks nursery))
                                               (defragment t)
                                               forwarding)
  (let* ((model (allocator-model nursery))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (pblocks (make-host-bit-stratum
                   (if (typep mature 'immix-allocator)
                       (exact-stride-index (allocator-limit mature) (allocator-base mature)
                                           (immix-block-size mature))
                       1)))
         (family (make-instance class :domain (allocator-domain nursery)
                                :model model :nursery nursery :mature mature
                                :barrier barrier :work work :mature-marks mature-marks
                                :nursery-marks nursery-marks :defragment defragment
                                :forwarding fwd :promoted-blocks pblocks))
         (domain (collector-domain family)))
    (unless (typep family 'genimmix)
      (error "GenImmix construction requires a genimmix class"))
    (validate-binding family)
    (check-admitted-allocator family nursery)
    (check-admitted-allocator family mature)
    (unless (and (typep nursery 'bounded-bump-allocator)
                 (typep mature 'immix-allocator)
                 (typep model 'remembering-model)
                 (typep fwd 'forwarding-storage)
                 (eq t (allocation-route-covers-p nursery mature))
                 (typep barrier 'dirty-object-barrier)
                 (eq t (barrier-covers-p barrier mature))
                 (eq barrier (model-write-barrier model))
                 (or (null (barrier-collector barrier))
                     (eq family (barrier-collector barrier))))
      (error "Incompatible GenImmix nursery, mature storage, barrier, or tracing providers"))
    (check-pending-role family work (list nursery mature) :minimum 1)
    (check-mark-storage family nursery-marks nursery)
    (check-mark-storage family mature-marks mature)
    (unless (or (not defragment) (eq t (moving-marks-cover-p mature-marks mature)))
      (error "GenImmix defragmentation requires movable mature marks"))
    ;; No partial ownership publication if a component refuses admission.
    (bind-collection-users (list nursery mature nursery-marks mature-marks) family t)
    (clear-marks mature-marks)
    (setf (barrier-collector barrier) family
          (pending-domain work) domain
          (mark-storage-domain nursery-marks) domain
          (mark-storage-domain mature-marks) domain)
    family))

(defmethod collector-admits-size-p ((family genimmix) bytes)
  (eq t (allocation-request-valid-p (genimmix-nursery family) bytes)))
(defmethod collector-reserve ((family genimmix) bytes &optional owner)
  (reserve (genimmix-nursery family) bytes owner))
(defmethod collector-minor-count ((family genimmix))
  (genimmix-minor-count family))
(defmethod collector-major-count ((family genimmix))
  (genimmix-major-count family))

(defun genimmix-mark (family value address marks)
  (when (first-mark-p marks address) (enqueue-marked family value address))
  value)

(defun promote-immix-object (family value)
  (let* ((model (collector-model family)) (bytes (object-span model value)))
    (unless (evacuation-permitted-p model value) (error "Pinned nursery object cannot promote"))
    (multiple-value-bind (address present) (reserve (genimmix-mature family) bytes family)
      (unless present (error "Admitted GenImmix promotion exhausted"))
      (values (evacuate-object model value address family (collector-forwarding family)) address))))

(defun trace-immix-mature (family value address)
  (let* ((model (collector-model family)) (mature (genimmix-mature family))
         (marks (genimmix-mature-marks family))
         (fwd (collector-forwarding family)))
    (unless (immix-current-start-p mature address) (error "Reference is not a current Immix start"))
    (multiple-value-bind (forward forwarded) (forwarding-lookup fwd value)
      (when forwarded (return-from trace-immix-mature (rebuild-reference model value forward))))
    (unless (marked-p marks address)
      (when (and (evacuation-candidate-p mature address)
                 (evacuation-permitted-p model value))
        (multiple-value-bind (target present) (reserve mature (object-span model value) family)
          ;; Opportunistic failure retains the source. It never invalidates
          ;; the whole collection and never consumes promotion capacity.
          (when present
            (setf value (evacuate-object model value target family fwd) address target))))
      (genimmix-mark family value address marks))
    value))

(defmethod trace-reference ((family genimmix) value)
  (let ((model (collector-model family)) (nursery (genimmix-nursery family))
        (mature (genimmix-mature family)) (mode (genimmix-mode family))
        (fwd (collector-forwarding family)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (unless pointer (return-from trace-reference value))
      (cond
        ((in-used-buffer-p nursery address)
         (ecase mode
           ((:mark :minor-mark)
            (let ((marks (genimmix-nursery-marks family)))
              (unless (marked-p marks address)
                (unless (evacuation-permitted-p model value) (error "Pinned nursery object cannot promote"))
                (genimmix-mark family value address marks)))
            value)
           ((:minor :major)
            (multiple-value-bind (target forwarded) (forwarding-lookup fwd value)
              (let ((new (if forwarded (rebuild-reference model value target)
                             (error "Repair reached an unproved nursery object"))))
                (if (eq mode :major)
                    (trace-immix-mature family new (reference-address model new))
                    (genimmix-mark family new (reference-address model new)
                                   (genimmix-mature-marks family))))))))
        ((in-allocator-p mature address)
         (ecase mode
           (:mark
            (unless (immix-current-start-p mature address) (error "Reference is not a current Immix start"))
            (genimmix-mark family value address (genimmix-mature-marks family)))
           ((:minor :minor-mark) value)
           (:major (trace-immix-mature family value address))))
        (t value)))))

(defmethod rescan-marked-objects ((family genimmix))
  ;; Only retained destinations carry marks during copying. Forwarded source
  ;; payload is never scanned as an ordinary object, even after queue overflow.
  (when (member (genimmix-mode family) '(:mark :minor-mark))
    (rescan-marked-region family (genimmix-nursery family) (genimmix-nursery-marks family)))
  (unless (eq (genimmix-mode family) :minor-mark)
    (rescan-marked-region family (genimmix-mature family) (genimmix-mature-marks family))))

(defmethod abort-collection ((family genimmix))
  ;; Clear marks left by an aborted major :MARK pass so promoting minors
  ;; can keep relying on clean MATURE-MARKS between collections.
  (when (eq (genimmix-mode family) :mark)
    (clear-marks (genimmix-mature-marks family)))
  (reset-marking-work family))

(defmethod finish-collection ((family genimmix))
  ;; Every nursery survivor is now mature; no old-to-young edge remains.
  (reset-bump (genimmix-nursery family) family)
  (forwarding-clear (collector-forwarding family))
  (clear-dirty-objects (genimmix-barrier family)))

(defmethod collect-body ((family genimmix) roots)
  ;; Read-only young closure uses old dirty objects as incoming roots. Exact
  ;; placement follows inventory order, independently of graph/worklist order.
  (setf (genimmix-mode family) :minor-mark)
  (clear-marks (genimmix-nursery-marks family))
  (reset-marking-work family)
  (map-root-references roots family)
  (map-dirty-objects (genimmix-barrier family) family)
  (finish-marking-work family)
  (if (not (immix-promotion-fits-p (genimmix-mature family) (genimmix-nursery family)
                                  (genimmix-nursery-marks family) family))
      (collect-major-body family roots)
      (progn
        ;; The read-only pass is sufficient when nothing was promoted. There
        ;; are then no changed addresses to repair and no old-to-young edges
        ;; left live, even if the nursery contains unreachable allocations.
        ;; MATURE-MARKS stays clean between collections so promoting minors
        ;; clear only the promoted span rather than the entire mature bitmap.
        (multiple-value-bind (promoted min-target max-target)
            (promote-marked-nursery family)
          (when (plusp promoted)
            (setf (genimmix-mode family) :minor)
            (reset-marking-work family)
            (map-root-references roots family)
            (map-dirty-objects (genimmix-barrier family) family)
            (finish-marking-work family)
            (clear-marks-range (genimmix-mature-marks family) min-target max-target)))
        (finish-collection family)
        (%genimmix-stat-inc family +genimmix-stat-minor+))))

(defun promote-marked-nursery (family &optional record-blocks)
  (let* ((nursery (genimmix-nursery family))
         (mature (genimmix-mature family))
         (marks (genimmix-nursery-marks family))
         (promoted-blocks (when record-blocks (%genimmix-promoted-blocks family)))
         (cursor (allocator-base nursery))
         (promoted 0) (min-target 0) (max-target 0))
    (declare (type fixnum promoted)
             (type (unsigned-byte 64) min-target max-target))
    (when promoted-blocks (stratum-clear promoted-blocks))
    ;; Packed marks replace decoding every dead nursery allocation twice.
    ;; Ascending set-bit order equals nursery allocation order.
    (loop
      (multiple-value-bind (reference address next present)
          (next-marked-object marks nursery cursor)
        (declare (ignore address))
        (unless present (return (values promoted min-target max-target)))
        (setf cursor next)
        (multiple-value-bind (rebuilt target) (promote-immix-object family reference)
          (declare (ignore rebuilt) (type (unsigned-byte 64) target))
          (when promoted-blocks
            (setf (stratum-ref promoted-blocks (immix-block-index mature target)) 1))
          (if (zerop promoted)
              (setf min-target target max-target target)
              (setf min-target (min min-target target)
                    max-target (max max-target target)))
          (incf promoted))))))

(defmethod collect-major-body ((family genimmix) roots)
  (let* ((mature (genimmix-mature family)) (marks (genimmix-mature-marks family)))
    ;; Read-only closure proves live nursery demand and the actual free line
    ;; runs after reclamation. Dirty mature garbage is not a major root.
    (setf (genimmix-mode family) :mark)
    (clear-marks marks)
    (clear-marks (genimmix-nursery-marks family))
    (reset-marking-work family)
    (map-root-references roots family)
    (finish-marking-work family)
    (unless (immix-promotion-fits-p mature (genimmix-nursery family)
                                    (genimmix-nursery-marks family) family marks)
      (error "Live GenImmix promotion does not fit the available line runs"))
    (begin-collection-mutation family)
    (reclaim-unmarked mature marks family)
    ;; Mandatory promotion completes before optional evacuation can consume a
    ;; destination. Exclude freshly promoted blocks from evacuation candidates
    ;; so promoted nursery objects are NEVER copied twice in one pause!
    (let* ((promoted (promote-marked-nursery family t))
           (evacuating (and (genimmix-defragment family)
                            (plusp (select-evacuation-candidates mature family))
                            (if (plusp promoted)
                                (plusp (immix-exclude-candidates
                                        mature (%genimmix-promoted-blocks family)))
                                t))))
      (cond
        ;; Moved old objects require every retained incoming edge to be traced
        ;; again before their source blocks can be reclaimed.
        (evacuating
         (clear-marks marks)
         (reset-marking-work family)
         (setf (genimmix-mode family) :major)
         (map-root-references roots family)
         (finish-marking-work family)
         (reclaim-unmarked mature marks family))
        ;; No old object moved, so the first closure and sweep remain final.
        ;; Roots and dirty old objects are the only locations that can still
        ;; hold a forwarded nursery source; draining repairs the promoted
        ;; destinations' copied young fields. Re-marking the old heap and
        ;; sweeping it a second time would prove nothing new.
        ((plusp promoted)
         (reset-marking-work family)
         (setf (genimmix-mode family) :major)
         (map-root-references roots family)
         (map-dirty-objects (genimmix-barrier family) family)
         (finish-marking-work family))))
    (clear-marks marks)
    (finish-collection family)
    (%genimmix-stat-inc family +genimmix-stat-major+)))

(defmethod collector-contains-start-p ((family genimmix) address)
  (or (allocator-start-p (genimmix-nursery family) address)
      (allocator-start-p (genimmix-mature family) address)))
(defmethod collector-live-count ((family genimmix))
  (+ (allocated-count (genimmix-nursery family))
     (allocated-count (genimmix-mature family))))
