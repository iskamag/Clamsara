(in-package #:clamsara.g1)

(defun build-g1 (components)
  (let ((space (component components :space))
        (barrier (component components :barrier)))
    (install-declared-write-barrier (allocator-model space) barrier)
    (make-g1-collector space barrier
                       :conditionals (optional-component components :conditionals)
                       :max-eden-regions (component-option components :max-eden-regions 2)
                       :tenuring-threshold (component-option components :tenuring-threshold 2)
                       :ihop-percent (component-option components :ihop-percent 45)
                       :mixed-cset-max (component-option components :mixed-cset-max 4)
                       :mixed-live-percent (component-option components :mixed-live-percent 85)
                       :pause-budget-bytes (component-option components :pause-budget-bytes 0)
                       :work-capacity (component-option components :work-capacity 4096))))

(deffamily g1-family
  structure-regions metadata-side reclamation-trace
  moving-stw-evacuate barriers-satb-pre barriers-card
  scope-global concurrency-concurrent-mark)
(defbuilder g1-family build-g1)

(defun make-family-g1 (space barrier &key conditionals max-eden-regions
                                          tenuring-threshold ihop-percent
                                          mixed-cset-max mixed-live-percent
                                          pause-budget-bytes work-capacity host)
  (call-with-family
   'g1-family
   (family-role-components :space space :barrier barrier :conditionals conditionals
                           :max-eden-regions max-eden-regions
                           :tenuring-threshold tenuring-threshold
                           :ihop-percent ihop-percent :mixed-cset-max mixed-cset-max
                           :mixed-live-percent mixed-live-percent
                           :pause-budget-bytes pause-budget-bytes
                           :work-capacity work-capacity)
   host))
