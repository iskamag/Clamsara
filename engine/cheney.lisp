(in-package #:clamsara)

(defclass cheney (precise-collector)
  ((source :type bump-allocator :initarg :source :reader cheney-source)
   (destination :type bump-allocator :initarg :destination :reader cheney-destination)
   (scan :type (and fixnum (integer 0 *)) :initform 0)))

(defun check-cheney (collector)
  (let ((source (cheney-source collector)) (destination (cheney-destination collector)))
    (check-admitted-allocator collector source 'bump-allocator)
    (check-admitted-allocator collector destination 'bump-allocator)
    (unless (and (or (<= (allocator-limit source) (allocator-base destination))
                     (<= (allocator-limit destination) (allocator-base source)))
                 ;; Both directions must work after swapping roles.
                 (= (- (allocator-limit source) (allocator-base source))
                    (- (allocator-limit destination) (allocator-base destination)))
                 (eq t (allocation-route-covers-p source destination))
                 (eq t (allocation-route-covers-p destination source)))
      (error "Cheney requires disjoint equal-size dense semispaces of one model")))
  collector)

(defun bind-cheney (collector)
  (bind-collection-users (list (cheney-source collector) (cheney-destination collector))
                         collector)
  collector)

(defun make-cheney (source destination &key (class 'cheney))
  (let ((collector (make-instance class :model (allocator-model source)
                                  :domain (allocator-domain source)
                                  :source source :destination destination)))
    (validate-binding collector)
    (check-cheney collector)
    (bind-cheney collector)
    collector))

(defmethod prepare-collection ((collector cheney))
  (let ((destination (cheney-destination collector)))
    (unless (empty-bump-p destination) (error "Cheney destination is not empty"))
    ;; The entire source interval fits. No inventory scan or per-object
    ;; reservation estimate is needed; copying preserves the dense format.
    (setf (slot-value collector 'scan) (allocator-base destination))))

(defmethod trace-reference ((collector cheney) value)
  (let ((model (collector-model collector)) (source (cheney-source collector)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (if (and pointer (in-used-buffer-p source address))
          (multiple-value-bind (destination forwarded) (forwarded-address model value)
            (if forwarded
                (rebuild-reference model value destination)
                (let ((span (object-span model value)))
                  (multiple-value-bind (target present)
                      (reserve (cheney-destination collector) span collector)
                    (unless present (error "Admitted Cheney destination exhausted"))
                    (evacuate-object model value target)))))
          value))))

(defmethod next-pending-object ((collector cheney))
  (next-bump-scan-object collector (cheney-destination collector)))

(defmethod finish-collection ((collector cheney))
  (let ((old-source (cheney-source collector)))
    (reset-bump old-source collector)
    (setf (slot-value collector 'source) (cheney-destination collector)
          (slot-value collector 'destination) old-source)))
