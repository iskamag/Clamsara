(in-package #:clamsara.engine-tests)

(defun run-slot-types ()
  (let ((*checks* 0))
    ;; Owners are opaque authority tokens, not necessarily collector objects.
    (let ((domain (make-local-domain)) (token (cons :external :authority)))
      (acquire-protection domain token)
      (check (eq (clamsara::domain-owner domain) token))
      (require-protection domain token))
    ;; Existing rank-one provider backings may be adjustable. Their element
    ;; values and references remain representation-owned, not host word types.
    (let* ((domain (make-local-domain))
           (backing (make-array 4 :adjustable t :fill-pointer 1 :initial-element nil))
           (roots (make-vector-roots domain backing))
           (value (list :client :reference)))
      (check (eq backing (root-values roots)))
      (store-reference roots 0 value)
      (check (eq (load-reference roots 0) value)))
    (pending-stack-adjustable-backing)
    ;; Lifetime instrumentation can grow beyond MOST-POSITIVE-FIXNUM; it is
    ;; unrelated to the finite number of simultaneous live objects.
    (let* ((domain (make-local-domain))
           (memory (make-headered-memory domain 256))
           (source (make-bump-allocator memory 0 128))
           (destination (make-bump-allocator memory 128 256))
           (reference (allocate-node source #()))
           (target (reserve destination 16)))
      (setf (slot-value memory 'clamsara.word-memory::copies) most-positive-fixnum
            (slot-value memory 'clamsara.word-memory::scans) most-positive-fixnum)
      (copy-object memory reference target)
      (map-object-references memory reference nil)
      (check (= (memory-copy-count memory) (1+ most-positive-fixnum)))
      (check (= (memory-scan-count memory) (1+ most-positive-fixnum))))
    ;; The public flag keeps ordinary Lisp generalized-boolean semantics.
    (multiple-value-bind (domain model nursery mature family)
        (genimmix-fixture :headered :defragment :enabled)
      (declare (ignore domain model nursery mature))
      (check (eq (slot-value family 'clamsara::defragment) :enabled)))
    (format t "~&Clamsara slot type boundaries: ~D checks passed.~%" *checks*)
    t))
