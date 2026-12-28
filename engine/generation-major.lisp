(in-package #:clamsara)

;;; Full marking is a borrowed visitor, not another lifecycle collector. It
;;; never changes references or cards. The same held family owns all phases.
(defclass generation-marking (bounded-marking)
  ((family :type full-copying-generation :initarg :family)
   (eden-marks :type mark-storage :initarg :eden-marks)
   (survivor-a :type bounded-bump-allocator :initarg :survivor-a)
   (survivor-a-marks :type mark-storage :initarg :survivor-a-marks)
   (survivor-b :type bounded-bump-allocator :initarg :survivor-b)
   (survivor-b-marks :type mark-storage :initarg :survivor-b-marks)
   (mature-marks :type mark-storage :initarg :mature-marks)
   (old-live :type (and fixnum (integer 0 *)) :initform 0)
   (survivor-live :type (and fixnum (integer 0 *)) :initform 0)))

(defclass full-copying-generation (copying-generation)
  ((marking :type generation-marking :initarg :marking)))

(defmethod major-collection-supported-p ((family full-copying-generation)) t)

(defun generation-major-old-live (family) (slot-value (slot-value family 'marking) 'old-live))
(defun generation-major-survivor-live (family) (slot-value (slot-value family 'marking) 'survivor-live))

(defun generation-mark-providers (marking)
  (list (slot-value marking 'eden-marks) (slot-value marking 'survivor-a-marks)
        (slot-value marking 'survivor-b-marks) (slot-value marking 'mature-marks)))
(defun generation-survivor-marks (marking)
  ;; The family rotates which physical region is the current survivor.
  (if (eq (generation-survivor (slot-value marking 'family)) (slot-value marking 'survivor-a))
      (slot-value marking 'survivor-a-marks)
      (slot-value marking 'survivor-b-marks)))

(defun initialize-full-generation (family)
  (let* ((marking (slot-value family 'marking)) (domain (collector-domain family))
         (a (slot-value marking 'survivor-a)) (b (slot-value marking 'survivor-b))
         (work (slot-value marking 'work)))
    (check-pending-role family work
                        (list (generation-eden family) a b (generation-mature family)))
    (unless (and (eq (slot-value marking 'family) family)
                 (or (and (eq a (generation-survivor family)) (eq b (generation-spare family)))
                     (and (eq b (generation-survivor family)) (eq a (generation-spare family)))))
      (error "Major marking is bound to a different family or survivor pair"))
    (check-mark-storage family (slot-value marking 'eden-marks) (generation-eden family))
    (check-mark-storage family (slot-value marking 'survivor-a-marks) a)
    (check-mark-storage family (slot-value marking 'survivor-b-marks) b)
    (check-mark-storage family (slot-value marking 'mature-marks) (generation-mature family))
    (dolist (marks (generation-mark-providers marking))
      (check-collection-user marks family))
    (setf (slot-value (slot-value marking 'work) 'domain) domain)
    (dolist (marks (generation-mark-providers marking))
      (bind-collection-user marks family)
      (setf (slot-value marks 'domain) domain))))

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
         (family (make-instance 'full-copying-generation :domain (allocator-domain eden)
                                 :model model :eden eden :survivor survivor
                                 :spare spare :mature mature :cards cards
                                 :pending (or pending (make-pool-pending mature))
                                 :forwarding fwd)))
    (setf (slot-value family 'marking)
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
  (collector-domain (slot-value marking 'family)))

(defmethod trace-reference ((marking generation-marking) value)
  (let* ((family (slot-value marking 'family)) (model (collector-model family))
         (survivor (generation-survivor family)) (mature (generation-mature family)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (when pointer
        (let* ((eden-p (in-used-buffer-p (generation-eden family) address))
               (survivor-p (in-used-buffer-p survivor address))
               (mature-p (in-allocator-p mature address))
               (marks (cond (eden-p (slot-value marking 'eden-marks))
                            (survivor-p (generation-survivor-marks marking))
                            (mature-p (slot-value marking 'mature-marks)))))
          (when (and marks (first-mark-p marks address))
            (when (and (or eden-p survivor-p)
                       (not (evacuation-permitted-p model value)))
              (error "Pinned young object cannot evacuate from copying generation"))
            ;; A provider can cover several disjoint regions (e.g. one
            ;; model-owned header plane). Its identity does not name a route.
            (cond (mature-p (incf (slot-value marking 'old-live)))
                  (survivor-p (incf (slot-value marking 'survivor-live))))
            (enqueue-marked marking value address))))))
  value)

(defmethod visit-reference ((marking generation-marking) owner location)
  (trace-reference marking (load-reference owner location)))
(defmethod scan-object ((marking generation-marking) reference)
  ;; Do not invoke the copying family's scanner: it maintains cards for an
  ;; evacuation destination, which is empty throughout this nonmoving proof.
  (map-object-references (collector-model (slot-value marking 'family)) reference marking))

(defun prepare-major-marking (family)
  (let* ((marking (slot-value family 'marking)) (spare (generation-spare family))
         (work (slot-value marking 'work)))
    (unless (and (plusp (pending-capacity work))
                 (empty-bump-p spare)
                 (remembered-empty-p (generation-cards family) :incoming))
      (error "Major collection lacks work capacity or a settled young epoch"))
    (dolist (marks (generation-mark-providers marking)) (clear-marks marks))
    (reset-marking-work marking)
    (setf (slot-value marking 'old-live) 0 (slot-value marking 'survivor-live) 0)))

(defmethod rescan-marked-objects ((marking generation-marking))
  (let* ((family (slot-value marking 'family)) (survivor (generation-survivor family)))
    (rescan-marked-region marking (generation-eden family) (slot-value marking 'eden-marks))
    (rescan-marked-region marking survivor (generation-survivor-marks marking))
    (rescan-marked-region marking (generation-mature family) (slot-value marking 'mature-marks))))

(defmethod collect-major-body ((family full-copying-generation) roots)
  (let ((marking (slot-value family 'marking)))
    (prepare-major-marking family)
    ;; Dirty old objects are NOT roots of a full collection. Only externally
    ;; rooted reachability may keep an old/young garbage cycle alive.
    (map-root-references roots marking)
    (finish-marking-work marking)
    (let ((survivor-live (slot-value marking 'survivor-live)))
      ;; Prove BOTH mature cell capacity AND promotion pending capacity BEFORE chi!
      (unless (and (>= (- (pool-capacity (generation-mature family)) (slot-value marking 'old-live))
                       survivor-live)
                   (>= (pending-capacity (generation-pending family)) survivor-live))
        (error "The live mature and promoting populations exceed mature or pending capacity")))
    (begin-collection-mutation family)
    (reclaim-unmarked (generation-mature family) (slot-value marking 'mature-marks) family)
    ;; After sweeping, only live old sources can supply incoming roots. The
    ;; exact live-S proof replaces the minor's conservative gross-S bound.
    (prepare-young-evacuation family (slot-value marking 'survivor-live))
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
