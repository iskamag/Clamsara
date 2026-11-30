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
   ;; This public option accepts generalized booleans.
   (defragment :type t :initarg :defragment :reader genimmix-defragment)
   (mode :type (member :mark :minor-mark :minor :major) :initform :mark
         :accessor genimmix-mode)))

(defun make-immix-pending (nursery mature)
  "Exact-capacity work provider: one gray bit per possible Immix or nursery start."
  (make-region-pending (vector nursery mature)))

(defun make-genimmix (nursery mature barrier &key (work (make-immix-pending nursery mature))
                                               (mature-marks (make-bit-marks mature))
                                               (nursery-marks (make-bit-marks nursery))
                                               (defragment t))
  (let ((family (make-instance 'genimmix :domain (allocator-domain nursery)
                               :model (allocator-model nursery) :nursery nursery :mature mature
                               :barrier barrier :work work :mature-marks mature-marks
                               :nursery-marks nursery-marks :defragment defragment)))
    (validate-binding family)
    family))

(defmethod validate-binding :after ((family genimmix))
  (let* ((nursery (genimmix-nursery family)) (mature (genimmix-mature family))
         (model (collector-model family)) (domain (collector-domain family))
         (barrier (genimmix-barrier family)) (work (slot-value family 'work))
         (young-marks (genimmix-nursery-marks family)) (old-marks (genimmix-mature-marks family)))
    (unless (and (typep nursery 'bounded-bump-allocator) (typep mature 'immix-allocator)
                 (typep model 'remembering-model) (eq model (allocator-model mature))
                 (member nursery (slot-value domain 'allocators))
                 (member mature (slot-value domain 'allocators))
                 (eq t (allocation-route-covers-p nursery mature))
                 (typep barrier 'dirty-object-barrier)
                 (eq t (barrier-covers-p barrier mature))
                 (eq barrier (slot-value model 'cards))
                 (or (null (slot-value barrier 'collector)) (eq family (slot-value barrier 'collector)))
                 (typep work 'pending-storage) (plusp (pending-capacity work))
                 (eq t (pending-covers-p work nursery)) (eq t (pending-covers-p work mature))
                 (or (null (slot-value work 'domain)) (eq domain (slot-value work 'domain)))
                 (marks-cover-p young-marks nursery) (marks-cover-p old-marks mature)
                 (or (not (genimmix-defragment family))
                     (eq t (moving-marks-cover-p old-marks mature)))
                 (or (null (slot-value young-marks 'domain)) (eq domain (slot-value young-marks 'domain)))
                 (or (null (slot-value old-marks 'domain)) (eq domain (slot-value old-marks 'domain))))
      (error "Incompatible GenImmix nursery, mature storage, barrier, or tracing providers"))
    ;; No partial ownership publication if a component refuses admission.
    (bind-collection-users (list nursery mature young-marks old-marks) family t)
    (clear-marks old-marks)
    (setf (slot-value barrier 'collector) family
          (slot-value work 'domain) domain
          (slot-value young-marks 'domain) domain (slot-value old-marks 'domain) domain)))

(defun genimmix-mark (family value address marks)
  (when (first-mark-p marks address) (enqueue-marked family value address))
  value)

(defun promote-immix-object (family value)
  (let* ((model (collector-model family)) (bytes (object-span model value)))
    (unless (evacuation-permitted-p model value) (error "Pinned nursery object cannot promote"))
    (multiple-value-bind (address present) (reserve (genimmix-mature family) bytes family)
      (unless present (error "Admitted GenImmix promotion exhausted"))
      (values (evacuate-object model value address) address))))

(defun trace-immix-mature (family value address)
  (let* ((model (collector-model family)) (mature (genimmix-mature family))
         (marks (genimmix-mature-marks family)))
    (unless (immix-current-start-p mature address) (error "Reference is not a current Immix start"))
    (multiple-value-bind (forward forwarded) (forwarded-address model value)
      (when forwarded (return-from trace-immix-mature (rebuild-reference model value forward))))
    (unless (marked-p marks address)
      (when (and (evacuation-candidate-p mature address)
                 (evacuation-permitted-p model value))
        (multiple-value-bind (target present) (reserve mature (object-span model value) family)
          ;; Opportunistic failure retains the source. It never invalidates
          ;; the whole collection and never consumes promotion capacity.
          (when present
            (setf value (evacuate-object model value target) address target))))
      (genimmix-mark family value address marks))
    value))

(defmethod trace-reference ((family genimmix) value)
  (let ((model (collector-model family)) (nursery (genimmix-nursery family))
        (mature (genimmix-mature family)) (mode (genimmix-mode family)))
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
            (multiple-value-bind (target forwarded) (forwarded-address model value)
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

(defun finish-genimmix (family)
  ;; Every nursery survivor is now mature; no old-to-young edge remains.
  (reset-bump (genimmix-nursery family) family)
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
        (finish-genimmix family))))

(defun promote-marked-nursery (family)
  (let* ((nursery (genimmix-nursery family))
         (marks (genimmix-nursery-marks family))
         (promoted 0) (min-target 0) (max-target 0))
    (declare (type fixnum promoted min-target max-target))
    ;; Packed marks replace decoding every dead nursery allocation twice. Each
    ;; source is forwarded after its start is read, and objects never overlap.
    (map-marked-objects marks nursery
      (lambda (reference address)
        (declare (ignore address))
        (multiple-value-bind (rebuilt target) (promote-immix-object family reference)
          (declare (ignore rebuilt) (type fixnum target))
          (if (zerop promoted)
              (setf min-target target max-target target)
              (setf min-target (min min-target target)
                    max-target (max max-target target)))
          (incf promoted))))
    (values promoted min-target max-target)))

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
    (reclaim-unmarked mature marks family)
    ;; Mandatory promotion completes before optional evacuation can consume a
    ;; destination. No fixed reserve or second nursery semispace is required.
    (let* ((promoted (promote-marked-nursery family))
           (evacuating (and (genimmix-defragment family)
                            (plusp (select-evacuation-candidates mature family)))))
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
    (finish-genimmix family)))
