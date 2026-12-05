(in-package #:clamsara.iso)

(defun build-iso-g1 (declaration components)
  (declare (ignore declaration))
  (let ((space (component components 'space))
        (barrier (component components 'barrier)))
    (install-declared-write-barrier (allocator-model space) barrier)
    (let ((family (make-iso-g1-collector space barrier
                                         :conditionals (family-components-conditionals components)
                                         :max-eden-regions (component-option components :max-eden-regions 2)
                                         :tenuring-threshold (component-option components :tenuring-threshold 2)
                                         :mixed-cset-max (component-option components :mixed-cset-max 4)
                                         :work-capacity (component-option components :work-capacity 4096))))
      (dolist (actor (getf (family-components-options components) :actors))
        (iso-register-actor family actor))
      family)))

(deffamily iso-g1
    (:structure :regions :metadata :side :reclamation :trace
     :moving :stw-evacuate :barriers (:satb-pre :card :publication)
     :scope :private :concurrency :concurrent-mark :metadata-storage :contiguous)
  :builder build-iso-g1)
