(in-package #:clamsara)

;;; This family uses region age, not a universal object-age field: Eden
;;; survivors enter survivor-to; previous survivor-from objects promote.

(defclass copying-generation (precise-collector bump-scanning)
  ((eden :type bounded-bump-allocator :initarg :eden :reader generation-eden)
   (survivor :type bounded-bump-allocator :initarg :survivor :reader generation-survivor)
   (spare :type bounded-bump-allocator :initarg :spare :reader generation-spare)
   (mature :type pool-allocator :initarg :mature :reader generation-mature)
   (cards :type remembered-storage :initarg :cards :reader generation-cards)
   (pending :type pending-storage :initarg :pending :reader generation-pending)
   (forwarding :type forwarding-storage :initarg :forwarding :reader collector-forwarding)
   (cards-rotated :type boolean :initform nil)
   (scanning-mature :type (or null address) :initform nil)))

(defun check-copying-generation (collector)
  (let ((model (collector-model collector))
        (eden (generation-eden collector)) (survivor (generation-survivor collector))
        (spare (generation-spare collector)) (mature (generation-mature collector))
        (cards (generation-cards collector)) (pending (generation-pending collector)))
    (unless (and (typep model 'remembering-model)
                 (typep eden 'bounded-bump-allocator)
                 (typep survivor 'bounded-bump-allocator)
                 (typep spare 'bounded-bump-allocator)
                 (typep mature 'pool-allocator)
                 (typep (collector-forwarding collector) 'forwarding-storage)
                 (eq mature (remembered-allocator cards)) (eq cards (slot-value model 'cards))
                 (not (eq eden survivor)) (not (eq eden spare)) (not (eq survivor spare)))
      (error "Incompatible copying-generation roles or uninstalled write barrier"))
    (check-remembered-binding cards mature collector)
    (dolist (buffer (list eden survivor spare))
      (check-admitted-allocator collector buffer))
    (check-admitted-allocator collector mature)
    (check-pending-role collector pending (list mature))
    (dolist (component (list eden survivor spare mature))
      (check-collection-user component collector))
    (unless (and (= (- (allocator-limit survivor) (allocator-base survivor))
                    (- (allocator-limit spare) (allocator-base spare)))
                 (eq t (allocation-route-covers-p eden survivor))
                 (eq t (allocation-route-covers-p eden spare))
                 (eq t (allocation-route-covers-p survivor mature))
                 (eq t (allocation-route-covers-p spare mature))
                 (>= (- (allocator-limit spare) (allocator-base spare))
                     (- (allocator-limit eden) (allocator-base eden))))
      (error "Invalid survivor geometry"))))

(defun bind-copying-generation (collector)
  (let ((domain (collector-domain collector)))
    (bind-collection-users (list (generation-eden collector) (generation-survivor collector)
                                 (generation-spare collector) (generation-mature collector))
                           collector)
    (setf (slot-value (generation-pending collector) 'domain) domain)
    (bind-remembered-user (generation-cards collector) collector)))

(defun make-copying-generation (eden survivor spare mature cards
                               &key (pending (make-pending-storage mature)) forwarding)
  (let* ((model (allocator-model eden))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (collector (make-instance 'copying-generation :domain (allocator-domain eden)
                                   :model model :eden eden :survivor survivor
                                   :spare spare :mature mature :cards cards :pending pending
                                   :forwarding fwd)))
    (validate-binding collector)
    (check-copying-generation collector)
    (bind-copying-generation collector)
    collector))

(defmethod collector-reserve ((collector copying-generation) bytes &optional owner)
  (reserve (generation-eden collector) bytes owner))

(defun promotion-capacity-covers-p (collector bound)
  "Both mature cells and promotion work can hold BOUND survivor promotions."
  (let ((mature (generation-mature collector)))
    (and (>= (- (pool-capacity mature) (allocated-count mature)) bound)
         (>= (pending-capacity (generation-pending collector)) bound))))

(defun prepare-young-evacuation (collector promotion-bound)
  ;; Only the minor's complete-source bound or the major's just-proved live
  ;; count may enter here. This is not a public caller-supplied budget API.
  (let ((spare (generation-spare collector)))
    ;; These bounds are route-specific. Eden never consumes promotion cells;
    ;; prior survivors never consume survivor-to bytes in this family.
    (unless (and (empty-bump-p spare)
                 (promotion-capacity-covers-p collector promotion-bound)
                 (remembered-empty-p (generation-cards collector) :incoming))
      (error "Minor collection lacks empty survivor space or promotion capacity"))
    (rotate-remembered (generation-cards collector))
    (setf (slot-value collector 'cards-rotated) t)
    (reset-pending (generation-pending collector))
    (setf (scan-cursor collector) (allocator-base spare)
          (slot-value collector 'scanning-mature) nil)))

(defmethod prepare-collection ((collector copying-generation))
  (prepare-young-evacuation collector (allocated-count (generation-survivor collector))))

(defmethod major-collection-supported-p ((collector copying-generation)) nil)
(defmethod collect-major-body ((collector copying-generation) roots)
  (declare (ignore roots))
  (error "The minor-only copying generation has no major collection"))

(defmethod abort-collection ((collector copying-generation))
  (when (slot-value collector 'cards-rotated)
    (restore-remembered (generation-cards collector))
    (setf (slot-value collector 'cards-rotated) nil)))

(defmethod trace-reference ((collector copying-generation) value)
  (let ((model (collector-model collector))
        (fwd (collector-forwarding collector)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (let ((eden-p (and pointer (in-used-buffer-p (generation-eden collector) address)))
            (survivor-p (and pointer (in-used-buffer-p (generation-survivor collector) address))))
        (if (or eden-p survivor-p)
            (multiple-value-bind (target forwarded) (forwarding-lookup fwd value)
              (if forwarded
                  (rebuild-reference model value target)
                  (progn
                    (unless (evacuation-permitted-p model value)
                      (error "Pinned young object cannot evacuate from copying generation"))
                    (multiple-value-bind (new present)
                        (reserve (if eden-p (generation-spare collector) (generation-mature collector))
                                 (object-span model value) collector)
                      (unless present (error "Admitted young route exhausted"))
                      (begin-collection-mutation collector)
                      (when survivor-p (forget-reused-card (generation-cards collector) new))
                      (let ((rebuilt (evacuate-object model value new collector fwd)))
                        (when survivor-p
                          (push-pending (generation-pending collector) (reference-at model new) new))
                        rebuilt)))))
            value)))))

(defmethod next-pending-object ((collector copying-generation))
  (multiple-value-bind (reference present)
      (next-bump-scan-object collector (generation-spare collector))
    (if present
        (values reference t)
        (pop-pending (generation-pending collector)))))

(defmethod scan-object :around ((collector copying-generation) reference)
  (let* ((address (reference-address (collector-model collector) reference))
         (mature (generation-mature collector))
         (old-context (slot-value collector 'scanning-mature))
         (mature-p (in-allocator-p mature address)))
    (setf (slot-value collector 'scanning-mature) (when mature-p address))
    (when mature-p (set-remembered (generation-cards collector) address 0))
    (multiple-value-prog1 (call-next-method)
      (setf (slot-value collector 'scanning-mature) old-context))))

(defmethod visit-reference ((collector copying-generation) owner location)
  (declare (ignore owner location))
  (let ((new (call-next-method)) (source (slot-value collector 'scanning-mature)))
    (when source
      (multiple-value-bind (address pointer) (reference-address (collector-model collector) new)
        (when (and pointer (in-used-buffer-p (generation-spare collector) address))
          (set-remembered (generation-cards collector) source 1))))
    new))

(defun scan-remembered-objects (collector)
  (let* ((cards (generation-cards collector))
         (model (collector-model collector)))
    (loop
      (multiple-value-bind (address present) (next-remembered cards :incoming)
        (unless present (return))
        (unless (free-cell-p model address)
          (scan-object collector (reference-at model address)))))))

(defmethod collect-body ((collector copying-generation) roots)
  (prepare-collection collector)
  (map-root-references roots collector)
  ;; No promoted object is scanned/remembered until this old population pass
  ;; ends. Consuming the incoming epoch is irreversible, so errors from here
  ;; are terminal even before the first copy.
  (begin-collection-mutation collector)
  (scan-remembered-objects collector)
  (drain-pending collector)
  (finish-collection collector))

(defmethod finish-collection ((collector copying-generation))
  (let ((old-survivor (generation-survivor collector)))
    (reset-bump (generation-eden collector) collector)
    (reset-bump old-survivor collector)
    (forwarding-clear (collector-forwarding collector))
    (setf (slot-value collector 'survivor) (generation-spare collector)
          (slot-value collector 'spare) old-survivor
          (slot-value collector 'cards-rotated) nil)))

(defmethod collector-contains-start-p ((collector copying-generation) address)
  (or (allocator-start-p (generation-eden collector) address)
      (allocator-start-p (generation-survivor collector) address)
      (allocator-start-p (generation-mature collector) address)))
(defmethod collector-live-count ((collector copying-generation))
  (+ (allocated-count (generation-eden collector))
     (allocated-count (generation-survivor collector))
     (allocated-count (generation-mature collector))))
