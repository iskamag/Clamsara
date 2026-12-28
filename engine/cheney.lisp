(in-package #:clamsara)

(defclass cheney (precise-collector bump-scanning)
  ((source :type bump-allocator :initarg :source :reader cheney-source)
   (destination :type bump-allocator :initarg :destination :reader cheney-destination)
   (forwarding :type forwarding-storage :initarg :forwarding :reader collector-forwarding)))

(defun make-cheney (source destination &key (class 'cheney) forwarding)
  (let* ((model (allocator-model source))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (collector (make-instance class :model model
                                   :domain (allocator-domain source)
                                   :source source :destination destination
                                   :forwarding fwd)))
    (validate-binding collector)
    (check-admitted-allocator collector source)
    (check-admitted-allocator collector destination)
    (unless (and (typep source 'bump-allocator)
                 (typep destination 'bump-allocator)
                 (typep fwd 'forwarding-storage)
                 (or (<= (allocator-limit source) (allocator-base destination))
                     (<= (allocator-limit destination) (allocator-base source)))
                 ;; Both directions must work after swapping roles.
                 (= (- (allocator-limit source) (allocator-base source))
                    (- (allocator-limit destination) (allocator-base destination)))
                 (eq t (allocation-route-covers-p source destination))
                 (eq t (allocation-route-covers-p destination source)))
      (error "Cheney requires disjoint equal-size dense semispaces of one model"))
    (bind-collection-users (list source destination) collector)
    collector))

(defmethod collector-reserve ((collector cheney) bytes &optional owner)
  (reserve (cheney-source collector) bytes owner))

(defmethod prepare-collection ((collector cheney))
  (let ((destination (cheney-destination collector)))
    (unless (empty-bump-p destination) (error "Cheney destination is not empty"))
    ;; The entire source interval fits. No inventory scan or per-object
    ;; reservation estimate is needed; copying preserves the dense format.
    (setf (scan-cursor collector) (allocator-base destination))))

(defmethod trace-reference ((collector cheney) value)
  (let ((model (collector-model collector))
        (source (cheney-source collector))
        (fwd (collector-forwarding collector)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (if (and pointer (in-used-buffer-p source address))
          (multiple-value-bind (destination forwarded) (forwarding-lookup fwd value)
            (if forwarded
                (rebuild-reference model value destination)
                (progn
                  (unless (evacuation-permitted-p model value)
                    (error "Pinned object cannot evacuate from Cheney semispace"))
                  (let ((span (object-span model value)))
                    (multiple-value-bind (target present)
                        (reserve (cheney-destination collector) span collector)
                      (unless present (error "Admitted Cheney destination exhausted"))
                      (evacuate-object model value target collector fwd))))))
          value))))

(defmethod next-pending-object ((collector cheney))
  (next-bump-scan-object collector (cheney-destination collector)))

(defmethod finish-collection ((collector cheney))
  (let ((old-source (cheney-source collector)))
    (reset-bump old-source collector)
    (forwarding-clear (collector-forwarding collector))
    (setf (slot-value collector 'source) (cheney-destination collector)
          (slot-value collector 'destination) old-source)))

(defmethod collector-contains-start-p ((collector cheney) address)
  (allocator-start-p (cheney-source collector) address))
(defmethod collector-live-count ((collector cheney))
  (allocated-count (cheney-source collector)))
