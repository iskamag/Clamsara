(in-package #:clamsara)

;;; Cold MOP admission for the cells that publish lifecycle state. These are
;;; representation requirements, not a resource graph or a runtime slot walk.
;;; A closed/native target must additionally admit its actual slot realization.

(defun require-stock-cell (object name)
  (let ((class (class-of object)))
    (unless (eq (class-of class) (find-class 'standard-class))
      (error "Lifecycle state requires a stock standard-class metaclass"))
    (closer-mop:finalize-inheritance class)
    (let ((slot (find name (closer-mop:class-slots class)
                      :key #'closer-mop:slot-definition-name)))
      (unless (and slot
                   (eq (class-of slot) (find-class 'closer-mop:standard-effective-slot-definition))
                   (eq (closer-mop:slot-definition-allocation slot) :instance)
                   (eq (closer-mop:slot-definition-type slot) t)
                   (slot-boundp object name))
        (error "Lifecycle field ~S requires a bound stock instance cell of type T" name))))
  object)
