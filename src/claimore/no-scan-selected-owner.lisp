;;;; Static maintained-input composition with the actual selected Threst actor.
(in-package #:clamsara)

(defclass maintained-threst-owner-root-client
    (threst-owner-root-client maintained-nursery-root-client) ())
(defun make-maintained-threst-owner-root-client
    (&key (provider-capacity 4) (root-capacity 32))
  (make-simulator-root-client :class 'maintained-threst-owner-root-client
    :provider-capacity provider-capacity :root-capacity root-capacity))

(defclass selected-owner-no-scan-plan
    (selected-owner-plan-mixin publication-required-no-scan-plan) ())
(defclass selected-owner-no-scan-sliding-plan
    (selected-owner-no-scan-plan publication-required-no-scan-sliding-plan) ())

(defmethod bind-selected-claimore-owner
    ((plan claimore-no-scan-plan) (capture required-retained-nursery-capture)
     atomics publishers readers)
  ;; These cold stock combinations preserve the maintained input and query.
  ;; An extension with additional roles supplies its ordinary composed method.
  (unless (and (member (class-of plan)
                       (list (find-class 'claimore-no-scan-plan)
                             (find-class 'claimore-no-scan-sliding-plan)))
               (%selected-owner-cold-binding-valid-p plan)
               (typep (%plan-root-client plan) 'maintained-threst-owner-root-client))
    (%runtime-reject :invalid-mgc-binding))
  (%require-retained-nursery-binding plan capture)
  (let ((publication (%make-claimore-collection-publication plan atomics publishers readers)))
    (unless (%selected-owner-cold-binding-valid-p plan) (%runtime-reject :invalid-mgc-binding))
    ;; Physical stop precedes seal/drain. Required capture is armed only by
    ;; an explicit CHECKPOINT request, before the shared sparse collector.
    (change-class plan (if (typep plan 'claimore-no-scan-sliding-plan)
                          'selected-owner-no-scan-sliding-plan
                          'selected-owner-no-scan-plan)
                  :publication publication :retained-capture capture)))
