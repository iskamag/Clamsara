;;;; Static ordinary MOP composition of live grace and retained nursery cuts.
(in-package #:clamsara)

(defclass publication-retained-reference-plan
    (claimore-publication-plan-mixin retained-view-reference-plan) ())
(defclass publication-retained-sliding-plan
    (claimore-publication-plan-mixin retained-view-sliding-plan) ())

(defmethod bind-claimore-publication ((plan retained-view-plan-mixin) atomics publishers readers)
  (unless (member (class-of plan)
                  (list (find-class 'retained-view-reference-plan)
                        (find-class 'retained-view-sliding-plan)))
    (%runtime-reject :invalid-mgc-binding))
  (let ((binding (%make-claimore-collection-publication plan atomics publishers readers)))
    (change-class plan (if (typep plan 'claimore-sliding-plan)
                          'publication-retained-sliding-plan 'publication-retained-reference-plan)
                  :publication binding)))

(defmethod bind-retained-nursery-capture ((plan claimore-publication-plan-mixin) capture)
  (unless (member (class-of plan)
                  (list (find-class 'publication-reference-plan) (find-class 'publication-sliding-plan)))
    (%runtime-reject :retained-view-plan-composition-required))
  (%require-retained-nursery-binding plan capture)
  (change-class plan (if (typep plan 'claimore-sliding-plan)
                        'publication-retained-sliding-plan 'publication-retained-reference-plan)
                :retained-capture capture))
