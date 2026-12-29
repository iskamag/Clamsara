(in-package #:clamsara.memory-protocol)

;;; ---------------------------------------------------------------------------
;;; Cold-Time MOP Capability Verification (Separate from Hot Closed Units)
;;; Verifies BOTH capability mixin membership AND concrete primary method
;;; existence via COMPUTE-APPLICABLE-METHODS (rejects hollow marker classes).
;;; ---------------------------------------------------------------------------

(defun %has-primary-method-p (gf sample-args)
  (some (lambda (m) (null (method-qualifiers m)))
        (compute-applicable-methods gf sample-args)))

(defun %capability-protocol-specs (capability-class)
  (cond
    ((eq capability-class 'atomic-memory)
     (list (list #'mem-cas-u64 0 0 0 :seq-cst)
           (list #'mem-fetch-add-u64 0 1 :seq-cst)
           (list #'mem-atomic-or-u64 0 1 :seq-cst)
           (list #'mem-atomic-and-u64 0 1 :seq-cst)
           (list #'mem-fence :seq-cst)))
    ((eq capability-class 'paged-memory-capability)
     (list (list #'page-size)
           (list #'commit-pages 0 4096)
           (list #'decommit-pages 0 4096)))
    ((eq capability-class 'page-protection-capability)
     (list (list #'protect-pages 0 4096 :rw)))
    ((eq capability-class 'wired-memory-capability)
     (list (list #'wire-pages 0 4096)
           (list #'unwire-pages 0 4096)))
    ((eq capability-class 'pte-access-bits-capability)
     (list (list #'page-dirty-p 0)
           (list #'clear-page-dirty 0)
           (list #'page-accessed-p 0)
           (list #'clear-page-accessed 0)))
    ((eq capability-class 'va-remap-capability)
     (list (list #'remap-pages 0 0 4096)
           (list #'map-frame-alias 0 0 4096)
           (list #'unmap-alias 0 4096)))
    ((eq capability-class 'tlb-shootdown-capability)
     (list (list #'shootdown-tlb 0 4096)
           (list #'tlb-epoch)))
    (t nil)))

(defun verify-capability-methods (space capability-class)
  "Cold MOP proof that SPACE implements concrete primary methods for CAPABILITY-CLASS."
  (unless (typep space capability-class)
    (error 'memory-capability-error :space space :capability capability-class))
  (dolist (spec (%capability-protocol-specs capability-class) space)
    (unless (%has-primary-method-p (first spec) (cons space (rest spec)))
      (error 'memory-capability-error :space space :capability capability-class))))

(defmethod validate-component progn (component host)
  (declare (ignore component host))
  nil)
