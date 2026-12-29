(in-package #:clamsara)

;;; Full marking is a borrowed visitor, not another lifecycle collector. It
;;; never changes references or cards. The same held family owns all phases.
(defclass generation-marking (bounded-marking)
  ((family          :type full-copying-generation :initarg :family :reader %gm-family)
   (eden-marks      :type mark-storage :initarg :eden-marks :reader %gm-eden-marks)
   (survivor-a      :type bounded-bump-allocator :initarg :survivor-a :reader %gm-survivor-a)
   (survivor-a-marks :type mark-storage :initarg :survivor-a-marks :reader %gm-survivor-a-marks)
   (survivor-b      :type bounded-bump-allocator :initarg :survivor-b :reader %gm-survivor-b)
   (survivor-b-marks :type mark-storage :initarg :survivor-b-marks :reader %gm-survivor-b-marks)
   (mature-marks    :type mark-storage :initarg :mature-marks :reader %gm-mature-marks)
   (old-live        :type (and fixnum (integer 0 *)) :initform 0 :accessor %gm-old-live)
   (survivor-live   :type (and fixnum (integer 0 *)) :initform 0 :accessor %gm-survivor-live)))

(defclass full-copying-generation (copying-generation)
  ((marking :type generation-marking :initarg :marking :accessor %full-gen-marking)))

(defmethod major-collection-supported-p ((family full-copying-generation)) t)

(defun generation-major-old-live (family) (%gm-old-live (%full-gen-marking family)))
(defun generation-major-survivor-live (family) (%gm-survivor-live (%full-gen-marking family)))

(defun generation-mark-providers (marking)
  (list (%gm-eden-marks marking) (%gm-survivor-a-marks marking)
        (%gm-survivor-b-marks marking) (%gm-mature-marks marking)))

(defun generation-survivor-marks (marking)
  ;; The family rotates which physical region is the current survivor.
  (if (eq (generation-survivor (%gm-family marking)) (%gm-survivor-a marking))
      (%gm-survivor-a-marks marking)
      (%gm-survivor-b-marks marking)))

(defun initialize-full-generation (family)
  (let* ((marking (%full-gen-marking family))
         (domain (collector-domain family))
         (a (%gm-survivor-a marking))
         (b (%gm-survivor-b marking))
         (work (marking-work marking)))
    (check-pending-role family work
                        (list (generation-eden family) a b (generation-mature family)))
    (unless (and (eq (%gm-family marking) family)
                 (or (and (eq a (generation-survivor family)) (eq b (generation-spare family)))
                     (and (eq b (generation-survivor family)) (eq a (generation-spare family)))))
      (error "Major marking is bound to a different family or survivor pair"))
    (check-mark-storage family (%gm-eden-marks marking) (generation-eden family))
    (check-mark-storage family (%gm-survivor-a-marks marking) a)
    (check-mark-storage family (%gm-survivor-b-marks marking) b)
    (check-mark-storage family (%gm-mature-marks marking) (generation-mature family))
    (dolist (marks (generation-mark-providers marking))
      (check-collection-user marks family))
    (setf (pending-domain work) domain)
    (dolist (marks (generation-mark-providers marking))
      (bind-collection-user marks family)
      (setf (mark-storage-domain marks) domain))))

(defun make-full-copying-generation (eden survivor spare mature cards
                                    &key pending marking-work (mature-marks (make-bit-marks mature))
                                         forwarding)
  ;; Promotion and full marking have different frontiers. The minor queues
  ;; mature destinations only; the major's gray set spans every physical young
  ;; and mature start, so no discovery overflows it. Explicit legacy PENDING
  ;; remains usable for both phases, serialized.
  (let* ((model (allocator-model eden))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (work (or marking-work pending (make-generation-pending eden survivor spare mature)))
         (family (make-instance 'full-copying-generation
                                :domain (allocator-domain eden) :model model
                                :eden eden :survivor survivor :spare spare
                                :mature mature :cards cards
                                :pending (or pending (make-pool-pending mature))
                                :forwarding fwd)))
    (setf (%full-gen-marking family)
          (make-instance 'generation-marking :family family :work work
                         :eden-marks (make-bit-marks eden)
                         :survivor-a survivor :survivor-a-marks (make-bit-marks survivor)
                         :survivor-b spare :survivor-b-marks (make-bit-marks spare)
                         :mature-marks mature-marks))
    (validate-binding family)
    (check-copying-generation family)
    (initialize-full-generation family)
    (bind-copying-generation family)
    family))

(defmethod visitor-domain ((marking generation-marking))
  (collector-domain (%gm-family marking)))

(defmethod trace-reference ((marking generation-marking) value)
  (let* ((family (%gm-family marking))
         (model (collector-model family))
         (survivor (generation-survivor family))
         (mature (generation-mature family)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (when pointer
        (let* ((eden-p (in-used-buffer-p (generation-eden family) address))
               (survivor-p (in-used-buffer-p survivor address))
               (mature-p (in-allocator-p mature address))
               (marks (cond (eden-p (%gm-eden-marks marking))
                            (survivor-p (generation-survivor-marks marking))
                            (mature-p (%gm-mature-marks marking)))))
          (when (and marks (first-mark-p marks address))
            (when (and (or eden-p survivor-p)
                       (not (evacuation-permitted-p model value)))
              (error "Pinned young object cannot evacuate from copying generation"))
            ;; A provider can cover several disjoint regions (e.g. one
            ;; model-owned header plane). Its identity does not name a route.
            (cond (mature-p (incf (%gm-old-live marking)))
                  (survivor-p (incf (%gm-survivor-live marking))))
            (enqueue-marked marking value address))))))
  value)

(defmethod visit-reference ((marking generation-marking) owner location)
  (trace-reference marking (load-reference owner location)))

(defmethod scan-object ((marking generation-marking) reference)
  ;; Do not invoke the copying family's scanner: it maintains cards for an
  ;; evacuation destination, which is empty throughout this nonmoving proof.
  (map-object-references (collector-model (%gm-family marking)) reference marking))

(defun prepare-major-marking (family)
  (let ((marking (%full-gen-marking family)))
    (unless (and (plusp (pending-capacity (marking-work marking)))
                 (empty-bump-p (generation-spare family))
                 (remembered-empty-p (generation-cards family) :incoming))
      (error "Major collection lacks work capacity or a settled young epoch"))
    (dolist (marks (generation-mark-providers marking)) (clear-marks marks))
    (reset-marking-work marking)
    (setf (%gm-old-live marking) 0
          (%gm-survivor-live marking) 0)))

(defmethod rescan-marked-objects ((marking generation-marking))
  (let ((family (%gm-family marking)))
    (rescan-marked-region marking (generation-eden family) (%gm-eden-marks marking))
    (rescan-marked-region marking (generation-survivor family) (generation-survivor-marks marking))
    (rescan-marked-region marking (generation-mature family) (%gm-mature-marks marking))))

(defmethod collect-major-body ((family full-copying-generation) roots)
  (let ((marking (%full-gen-marking family)))
    (prepare-major-marking family)
    ;; Dirty old objects are NOT roots of a full collection. Only externally
    ;; rooted reachability may keep an old/young garbage cycle alive.
    (map-root-references roots marking)
    (finish-marking-work marking)
    (let ((survivor-live (%gm-survivor-live marking)))
      ;; Prove BOTH mature cell capacity AND promotion pending capacity BEFORE chi!
      (unless (and (>= (- (pool-capacity (generation-mature family)) (%gm-old-live marking))
                       survivor-live)
                   (>= (pending-capacity (generation-pending family)) survivor-live))
        (error "The live mature and promoting populations exceed mature or pending capacity")))
    (begin-collection-mutation family)
    (reclaim-unmarked (generation-mature family) (%gm-mature-marks marking) family)
    ;; After sweeping, only live old sources can supply incoming roots. The
    ;; exact live-S proof replaces the minor's conservative gross-S bound.
    (prepare-young-evacuation family (%gm-survivor-live marking))
    (map-root-references roots family)
    (scan-remembered-objects family)
    (drain-pending family)
    (finish-collection family)))

(defmethod collect-body ((family full-copying-generation) roots)
  ;; Choose before the minor rotates cards or changes any heap/root location.
  ;; A minor must prove both mature cells and pending work for its complete
  ;; survivor bound; a major proves the live promotion bound and reclaims dead
  ;; mature cells. It cannot recover from a partially executed minor.
  (if (promotion-capacity-covers-p family
                                   (allocated-count (generation-survivor family)))
      (call-next-method)
      (collect-major-body family roots)))
