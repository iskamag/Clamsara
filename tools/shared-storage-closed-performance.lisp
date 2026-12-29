;;; Configured mark/sweep and sticky collections using the shared sparse index.
;;; Reuse the configured timing and selector-poisoning harness. SBCL diagnostic.
(require :asdf)
(setf (uiop:getenv "CLAMSARA_PERF_LIBRARY") "1")
(load (asdf:system-relative-pathname :clamsara "tools/genimmix-closed-performance.lisp"))
(load (asdf:system-relative-pathname :clamsara "tools/shared-storage-performance-entry.lisp"))
(in-package :clamsara.closed-performance)
(let* ((entries '(clamsara.shared-entry::make-case clamsara.shared-entry::run-case clamsara.shared-entry::verify-case))
       (files (append (list (asdf:system-relative-pathname :clamsara "memory/package.lisp")
                            (asdf:system-relative-pathname :clamsara "memory/protocol.lisp"))
                      (source-files (asdf:find-system :clamsara/strata-protocol))
                      (source-files (asdf:find-system :clamsara/strata))
                      (source-files (asdf:find-system :clamsara))
                      (source-files (asdf:find-system :clamsara/word-memory)) (list (asdf:system-relative-pathname :clamsara "tools/shared-storage-performance-entry.lisp"))))
       (unit (snowgrave:close-source-unit (list :forms (read-forms files))
               :unit-name :shared-storage :entries entries
               :universe '(null)
               :external-operations '(clamsara.memory-protocol:cas-u64-vector
                                      clamsara.memory-protocol:memory-fence-primitive)
               :external-domains '((clamsara.shared-entry::make-case (boolean))
                                   (clamsara.shared-entry::run-case (clamsara:mark-sweep clamsara:vector-roots boolean))
                                   (clamsara.shared-entry::verify-case (clamsara:mark-sweep clamsara:vector-roots)))))
       (roles (append *roles*
                      '((clamsara:mark-sweep clamsara::allocator clamsara::marks clamsara::work)
                        (clamsara:sticky-mark-sweep clamsara::cards clamsara::root-validator)
                        (clamsara::sticky-root-validator clamsara::family)
                        (clamsara:object-cards clamsara::pair)
                        (clamsara.strata:double-buffered-stratum-pair
                         (clamsara.strata::front clamsara.strata::back))))))
  (dolist (sticky '(nil t))
    (multiple-value-bind (family roots)
        (funcall (snowgrave:unit-function unit 'clamsara.shared-entry::make-case) sticky)
      (let ((run (snowgrave:bind-entry unit 'clamsara.shared-entry::run-case (list family roots sticky) :roles roles))
            (verify (snowgrave:bind-entry unit 'clamsara.shared-entry::verify-case (list family roots) :roles roles)))
        (format t "~&CASE ~A~%" (if sticky "sticky" "sweep"))
        (snowgrave:call-with-poisoned-selectors unit
          (lambda () (bench run verify "configured" 1048576 4096 t nil)))))))
