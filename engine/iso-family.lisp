(in-package #:clamsara.iso)

(defun build-iso-g1 (components)
  (let ((space (component components :space))
        (barrier (component components :barrier)))
    (install-declared-write-barrier (allocator-model space) barrier)
    (let ((family (make-iso-g1-collector
                   space barrier
                   :conditionals (optional-component components :conditionals)
                   :max-eden-regions (component-option components :max-eden-regions 2)
                   :tenuring-threshold (component-option components :tenuring-threshold 2)
                   :mixed-cset-max (component-option components :mixed-cset-max 4)
                   :work-capacity (component-option components :work-capacity 4096))))
      (dolist (actor (getf (components-options components) :actors))
        (iso-register-actor family actor))
      family)))

(deffamily iso-g1-family
  structure-regions metadata-side reclamation-trace
  moving-stw-evacuate barriers-satb-pre barriers-card barriers-publication
  scope-private concurrency-concurrent-mark)
(defbuilder iso-g1-family build-iso-g1)
