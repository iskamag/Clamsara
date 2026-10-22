(in-package #:clamsara)

;;; Full marking is a borrowed visitor, not another lifecycle collector. It
;;; never changes references or cards. The same held family owns all phases.
(defclass generation-marking ()
  ((family :initarg :family)
   (eden-marks :initarg :eden-marks)
   (survivor-a :initarg :survivor-a) (survivor-a-marks :initarg :survivor-a-marks)
   (survivor-b :initarg :survivor-b) (survivor-b-marks :initarg :survivor-b-marks)
   (mature-marks :initarg :mature-marks)
   (old-live :initform 0) (survivor-live :initform 0)))

(defclass full-copying-generation (copying-generation)
  ((marking :initarg :marking)))

(defun make-full-copying-generation (eden survivor spare mature cards
                                    &key pending (mature-marks (make-bit-marks mature)))
  (let* ((work (or pending
                   (make-pending-stack (+ (allocation-capacity eden)
                                          (max (allocation-capacity survivor) (allocation-capacity spare))
                                          (allocation-capacity mature)))))
         (family (make-instance 'full-copying-generation :domain (allocator-domain eden)
                                 :model (allocator-model eden) :eden eden :survivor survivor
                                 :spare spare :mature mature :cards cards :pending work)))
    (setf (slot-value family 'marking)
          (make-instance 'generation-marking :family family :eden-marks (make-bit-marks eden)
                         :survivor-a survivor :survivor-a-marks (make-bit-marks survivor)
                         :survivor-b spare :survivor-b-marks (make-bit-marks spare)
                         :mature-marks mature-marks))
    (validate-binding family)
    family))

(defun generation-major-old-live (family) (slot-value (slot-value family 'marking) 'old-live))
(defun generation-major-survivor-live (family) (slot-value (slot-value family 'marking) 'survivor-live))

(defmethod validate-binding :before ((family full-copying-generation))
  (let* ((marking (slot-value family 'marking)) (domain (collector-domain family))
         (a (slot-value marking 'survivor-a)) (b (slot-value marking 'survivor-b)))
    (unless (and (typep (generation-pending family) 'pending-storage)
                 (every (lambda (allocator) (eq t (pending-covers-p (generation-pending family) allocator)))
                        (list (generation-eden family) a b (generation-mature family))))
      (error "Major pending storage must cover every region across survivor role swaps"))
    (unless (and (eq (slot-value marking 'family) family)
                 (or (and (eq a (generation-survivor family)) (eq b (generation-spare family)))
                     (and (eq b (generation-survivor family)) (eq a (generation-spare family)))))
      (error "Major marking is bound to a different family or survivor pair"))
    (flet ((check-marks (marks allocator)
             (unless (and (marks-cover-p marks allocator)
                          (or (null (slot-value marks 'domain)) (eq (slot-value marks 'domain) domain)))
               (error "Major marks lack coverage or share another protection domain"))))
      (check-marks (slot-value marking 'eden-marks) (generation-eden family))
      (check-marks (slot-value marking 'survivor-a-marks) a)
      (check-marks (slot-value marking 'survivor-b-marks) b)
      (check-marks (slot-value marking 'mature-marks) (generation-mature family)))
    (dolist (marks (list (slot-value marking 'eden-marks) (slot-value marking 'survivor-a-marks)
                        (slot-value marking 'survivor-b-marks) (slot-value marking 'mature-marks)))
      (check-collection-user marks family))))

(defmethod validate-binding :after ((family full-copying-generation))
  (let ((marking (slot-value family 'marking)) (domain (collector-domain family)))
    (dolist (marks (list (slot-value marking 'eden-marks) (slot-value marking 'survivor-a-marks)
                        (slot-value marking 'survivor-b-marks) (slot-value marking 'mature-marks)))
      (bind-collection-user marks family)
      (setf (slot-value marks 'domain) domain))))

(defmethod visitor-domain ((marking generation-marking))
  (collector-domain (slot-value marking 'family)))

(defmethod trace-reference ((marking generation-marking) value)
  (let* ((family (slot-value marking 'family)) (model (collector-model family))
         (survivor (generation-survivor family)) (mature (generation-mature family)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (when pointer
        (let* ((survivor-p (in-used-buffer-p survivor address))
               (mature-p (and (<= (allocator-base mature) address) (< address (allocator-limit mature))))
               (marks (cond ((in-used-buffer-p (generation-eden family) address)
                            (slot-value marking 'eden-marks))
                           (survivor-p
                            (if (eq survivor (slot-value marking 'survivor-a))
                                (slot-value marking 'survivor-a-marks)
                                (slot-value marking 'survivor-b-marks)))
                           (mature-p
                            (slot-value marking 'mature-marks)))))
          (when (and marks (first-mark-p marks address))
            ;; A provider can cover several disjoint regions (e.g. one
            ;; model-owned header plane). Its identity does not name a route.
            (cond (mature-p (incf (slot-value marking 'old-live)))
                  (survivor-p (incf (slot-value marking 'survivor-live))))
            (push-pending (generation-pending family) value address))))))
  value)

(defmethod visit-reference ((marking generation-marking) owner location)
  (trace-reference marking (load-reference owner location)))
(defmethod next-pending-object ((marking generation-marking))
  (pop-pending (generation-pending (slot-value marking 'family))))
(defmethod scan-object ((marking generation-marking) reference)
  ;; Do not invoke the copying family's scanner: it maintains cards for an
  ;; evacuation destination, which is empty throughout this nonmoving proof.
  (map-object-references (collector-model (slot-value marking 'family)) reference marking))

(defun prepare-major-marking (family)
  (let* ((marking (slot-value family 'marking)) (spare (generation-spare family))
         (needed (+ (allocated-count (generation-eden family))
                    (allocated-count (generation-survivor family))
                    (allocated-count (generation-mature family)))))
    (unless (and (>= (pending-capacity (generation-pending family)) needed)
                 (= (bump-cursor spare) (allocator-base spare)) (zerop (allocated-count spare))
                 (index-set-empty-p (slot-value (generation-cards family) 'incoming)))
      (error "Major collection lacks work capacity or a settled young epoch"))
    (clear-marks (slot-value marking 'eden-marks))
    (clear-marks (slot-value marking 'survivor-a-marks))
    (clear-marks (slot-value marking 'survivor-b-marks))
    (clear-marks (slot-value marking 'mature-marks))
    (reset-pending (generation-pending family))
    (setf (slot-value marking 'old-live) 0 (slot-value marking 'survivor-live) 0)))

(defmethod collect-major-body ((family full-copying-generation) roots)
  (let ((marking (slot-value family 'marking)))
    (prepare-major-marking family)
    ;; Dirty old objects are NOT roots of a full collection. Only externally
    ;; rooted reachability may keep an old/young garbage cycle alive.
    (map-root-references roots marking)
    (drain-pending marking)
    (unless (>= (- (pool-capacity (generation-mature family)) (slot-value marking 'old-live))
                (slot-value marking 'survivor-live))
      (error "The live mature and promoting populations exceed mature capacity"))
    (release-unmarked (generation-mature family) (slot-value marking 'mature-marks) family)
    ;; After sweeping, only live old sources can supply incoming roots. The
    ;; exact live-S proof replaces the minor's conservative gross-S bound.
    (prepare-young-evacuation family (slot-value marking 'survivor-live))
    (map-root-references roots family)
    (scan-remembered-objects family)
    (drain-pending family)
    (finish-collection family)))

(defmethod collect-body ((family full-copying-generation) roots)
  ;; Choose before the minor rotates cards or changes any heap/root location.
  ;; A major proves the live promotion bound and reclaims dead mature cells;
  ;; it cannot recover from a partially executed minor.
  (let ((mature (generation-mature family)))
    (if (>= (- (pool-capacity mature) (allocated-count mature))
            (allocated-count (generation-survivor family)))
        (call-next-method)
        (collect-major-body family roots))))
