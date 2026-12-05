(in-package #:clamsara.claimore)

(defun build-claimore (components)
  (let ((space (component components :space))
        (barrier (component components :barrier)))
    (install-declared-write-barrier (allocator-model space) barrier)
    (let ((family (make-claimore-collector
                   space barrier
                   :conditionals (optional-component components :conditionals)
                   :work-capacity (component-option components :work-capacity 4096)
                   :tenuring-threshold (component-option components :tenuring-threshold 2)
                   :query-mode (component-option components :query-mode :reach)
                   :peel-pass-limit (component-option components :peel-pass-limit 256))))
      (let ((nursery (optional-component components :nursery)))
        (when nursery (claimore-register-nursery family nursery)))
      family)))

(deffamily claimore-family
  structure-sliding structure-superblock
  metadata-side metadata-off-heap-table
  reclamation-rc reclamation-trace moving-sliding
  barriers-publication barriers-field-log
  scope-private scope-global concurrency-concurrent-mark)
(defbuilder claimore-family build-claimore)
