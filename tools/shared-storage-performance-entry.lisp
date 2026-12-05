;;; Cold construction and configured runtime entries for shared pool storage.
(defpackage #:clamsara.shared-entry (:use #:cl #:clamsara #:clamsara.word-memory))
(in-package #:clamsara.shared-entry)
(defun make-case (sticky)
  (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain 1048576))
         (pool (make-pool-allocator model 0 1048576 32
                  :class (if sticky 'sticky-pool-allocator 'pool-allocator)))
         (cards (when sticky (make-object-cards pool))))
    (when cards (bind-object-cards model cards))
    (let ((family (if sticky
                      (construct-family
                       'sticky-mark-sweep-family
                       (make-family-components
                        :allocator pool :cards cards
                        :host (make-host-capabilities :write-barrier t)))
                      (construct-family
                       'mark-sweep-family
                       (make-family-components
                        :allocator pool
                        :host (make-host-capabilities)))))
          (head nil))
      (dotimes (i 4096) (setf head (allocate-node pool (vector head (- (1+ i))))))
      (values family (make-vector-roots domain (vector head))))))
(defun run-case (family roots major)
  (acquire-protection (collector-domain family) family)
  (if major (collect-major family roots) (collect family roots))
  (release-protection (collector-domain family) family)
  (values (memory-scan-count (collector-model family)) (memory-copy-count (collector-model family))))
(defun verify-case (family roots)
  (assert (= (allocated-count (sweep-allocator family)) 4096))
  (let ((value (aref (root-values roots) 0)) (model (collector-model family)))
    (loop for i from 4096 downto 1 do
      (assert (= (reference-field model value 1) (- i)))
      (setf value (reference-field model value 0)))
    (assert (null value))))
