(in-package #:clamsara.claimore)

(defun build-claimore (declaration components)
  (declare (ignore declaration))
  (let ((space (component components 'space))
        (barrier (component components 'barrier)))
    (install-declared-write-barrier (allocator-model space) barrier)
    (let ((family (make-claimore-collector
                   space barrier
                   :conditionals (family-components-conditionals components)
                   :work-capacity (component-option components :work-capacity 4096)
                   :tenuring-threshold (component-option components :tenuring-threshold 2)
                   :query-mode (component-option components :query-mode :reach)
                   :peel-pass-limit (component-option components :peel-pass-limit 256))))
      (let ((nursery (component components 'nursery)))
        (when nursery (claimore-register-nursery family nursery)))
      family)))

(deffamily claimore
    (:structure (:sliding :superblock) :metadata (:side :off-heap-table)
     :reclamation (:rc :trace) :moving :sliding
     :barriers (:publication :field-log) :scope (:private :global)
     :concurrency :concurrent-mark :metadata-storage :contiguous)
  :builder build-claimore)
