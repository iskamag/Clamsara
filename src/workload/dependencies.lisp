;;;; This optional adapter needs an actual VM client hook, never a global patch.
(in-package #:clamsara)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (multiple-value-bind (entry status)
      (find-symbol "LISTIFY-REST-ARGS" :maclina.vm-cross)
    (unless (and (eq status :external) (fboundp entry)
                 (typep (fdefinition entry) 'generic-function))
      (error "Clamsara workloads require Maclina's client-owned LISTIFY-REST-ARGS hook. Apply tools/maclina-client-rest.patch to the dependency; see src/workload/README.md."))))
