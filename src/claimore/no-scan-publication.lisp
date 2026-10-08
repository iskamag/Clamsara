;;;; Cold static combinations retain the actual sparse, publication and cut owners.
(in-package #:clamsara)

(defclass publication-no-scan-plan
    (claimore-publication-plan-mixin claimore-no-scan-plan) ())
(defclass publication-no-scan-sliding-plan
    (publication-no-scan-plan claimore-no-scan-sliding-plan) ())
(defclass required-retained-no-scan-plan
    (required-retained-view-plan-mixin retained-view-no-scan-plan) ())
(defclass required-retained-no-scan-sliding-plan
    (required-retained-no-scan-plan retained-view-no-scan-sliding-plan) ())
(defclass publication-retained-no-scan-plan
    (claimore-publication-plan-mixin retained-view-no-scan-plan) ())
(defclass publication-retained-no-scan-sliding-plan
    (publication-retained-no-scan-plan retained-view-no-scan-sliding-plan) ())
(defclass publication-required-no-scan-plan
    (claimore-publication-plan-mixin required-retained-no-scan-plan) ())
(defclass publication-required-no-scan-sliding-plan
    (publication-required-no-scan-plan required-retained-no-scan-sliding-plan) ())

(defmethod bind-retained-nursery-capture
    ((plan claimore-no-scan-plan) (capture required-retained-nursery-capture))
  (%require-retained-nursery-binding plan capture)
  (unless (member (class-of plan)
                  (list (find-class 'claimore-no-scan-plan)
                        (find-class 'claimore-no-scan-sliding-plan)))
    (%runtime-reject :retained-view-plan-composition-required))
  (change-class plan (if (typep plan 'claimore-no-scan-sliding-plan)
                        'required-retained-no-scan-sliding-plan
                        'required-retained-no-scan-plan)
                :retained-capture capture))

(defmethod bind-claimore-publication ((plan claimore-no-scan-plan) atomics publishers readers)
  (unless (member (class-of plan)
                  (list (find-class 'claimore-no-scan-plan)
                        (find-class 'claimore-no-scan-sliding-plan)))
    (%runtime-reject :invalid-mgc-binding))
  (let ((binding (%make-claimore-collection-publication plan atomics publishers readers)))
    (change-class plan (if (typep plan 'claimore-no-scan-sliding-plan)
                          'publication-no-scan-sliding-plan 'publication-no-scan-plan)
                  :publication binding)))

(defmethod bind-claimore-publication ((plan retained-view-no-scan-plan) atomics publishers readers)
  (unless (member (class-of plan)
                  (list (find-class 'retained-view-no-scan-plan)
                        (find-class 'retained-view-no-scan-sliding-plan)
                        (find-class 'required-retained-no-scan-plan)
                        (find-class 'required-retained-no-scan-sliding-plan)))
    (%runtime-reject :invalid-mgc-binding))
  (let ((binding (%make-claimore-collection-publication plan atomics publishers readers)))
    (change-class plan
      (if (typep plan 'required-retained-view-plan-mixin)
          (if (typep plan 'claimore-no-scan-sliding-plan)
              'publication-required-no-scan-sliding-plan 'publication-required-no-scan-plan)
          (if (typep plan 'claimore-no-scan-sliding-plan)
              'publication-retained-no-scan-sliding-plan 'publication-retained-no-scan-plan))
      :publication binding)))

(defmethod bind-retained-nursery-capture ((plan publication-no-scan-plan) capture)
  (%require-retained-nursery-binding plan capture)
  (unless (member (class-of plan)
                  (list (find-class 'publication-no-scan-plan)
                        (find-class 'publication-no-scan-sliding-plan)))
    (%runtime-reject :retained-view-plan-composition-required))
  (change-class plan
    (if (typep plan 'claimore-no-scan-sliding-plan)
        'publication-retained-no-scan-sliding-plan 'publication-retained-no-scan-plan)
    :retained-capture capture))

(defmethod bind-retained-nursery-capture
    ((plan publication-no-scan-plan) (capture required-retained-nursery-capture))
  (%require-retained-nursery-binding plan capture)
  (unless (member (class-of plan)
                  (list (find-class 'publication-no-scan-plan)
                        (find-class 'publication-no-scan-sliding-plan)))
    (%runtime-reject :retained-view-plan-composition-required))
  (change-class plan
    (if (typep plan 'claimore-no-scan-sliding-plan)
        'publication-required-no-scan-sliding-plan 'publication-required-no-scan-plan)
    :retained-capture capture))
