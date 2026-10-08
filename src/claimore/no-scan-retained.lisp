;;;; Static cold composition preserves the actual sparse input owners.
(in-package #:clamsara)
(defclass retained-view-no-scan-plan (retained-view-plan-mixin claimore-no-scan-plan) ())
(defclass retained-view-no-scan-sliding-plan
    (retained-view-no-scan-plan claimore-no-scan-sliding-plan) ())
(defmethod bind-retained-nursery-capture ((plan claimore-no-scan-plan) capture)
  (%require-retained-nursery-binding plan capture)
  (unless (or (eq (class-of plan) (find-class 'claimore-no-scan-plan))
              (eq (class-of plan) (find-class 'claimore-no-scan-sliding-plan)))
    (%runtime-reject :retained-view-plan-composition-required))
  (change-class plan (if (eq (class-of plan) (find-class 'claimore-no-scan-sliding-plan))
                        'retained-view-no-scan-sliding-plan 'retained-view-no-scan-plan)
                :retained-capture capture))
