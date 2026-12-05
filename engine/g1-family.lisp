(in-package #:clamsara.g1)

(defun build-g1 (declaration components)
  (declare (ignore declaration))
  (let ((space (component components 'space))
        (barrier (component components 'barrier)))
    (install-declared-write-barrier (allocator-model space) barrier)
    (make-g1-collector space barrier
                       :conditionals (family-components-conditionals components)
                       :max-eden-regions (component-option components :max-eden-regions 2)
                       :tenuring-threshold (component-option components :tenuring-threshold 2)
                       :ihop-percent (component-option components :ihop-percent 45)
                       :mixed-cset-max (component-option components :mixed-cset-max 4)
                       :mixed-live-percent (component-option components :mixed-live-percent 85)
                       :pause-budget-bytes (component-option components :pause-budget-bytes 0)
                       :work-capacity (component-option components :work-capacity 4096))))

(deffamily g1
    (:structure :regions :metadata :side :reclamation :trace
     :moving :stw-evacuate :barriers (:satb-pre :card) :scope :global
     :concurrency :concurrent-mark :metadata-storage :contiguous)
  :builder build-g1)
