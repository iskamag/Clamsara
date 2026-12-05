;;; Constructor and runtime entries are separate so BIND-ENTRY can specialize
;;; the actual live component graph. No escaping closures hide the runtime.
(defpackage #:clamsara.performance-entry (:use #:cl #:clamsara #:clamsara.word-memory)
  (:export #:make-case #:run-major #:run-minor #:verify-case))
(in-package #:clamsara.performance-entry)
(defun make-case (heap count defragment)
  (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain heap))
         (young (/ heap 8))
         (nursery (make-bounded-bump-allocator model 0 young 32
                    :requests (make-quantized-requests 16 16 32)))
         (mature (make-immix-allocator model young heap))
         (barrier (make-immix-line-barrier mature)) (head nil)
         (bitmap (make-array 3 :element-type 'bit :initial-element 0)))
    (setf (sbit bitmap 0) 1 (sbit bitmap 1) 1)
    (bind-write-barrier model barrier)
    (dotimes (i count)
      (setf head (allocate-node mature (vector head (- (1+ i))))))
    (values (construct-family
             'genimmix-family
             (make-family-components
              :nursery nursery :mature mature :barrier barrier
              :defragment defragment
              :host (make-host-capabilities :write-barrier t)))
            (clamsara.stream-roots-test:make-mapped-roots domain (vector head -91 head) bitmap))))

(defun run-major (family roots)
  (acquire-protection (collector-domain family) family)
  (collect-major family roots)
  (release-protection (collector-domain family) family)
  (values (memory-scan-count (collector-model family))
          (memory-copy-count (collector-model family))))
(defun run-minor (family roots)
  (acquire-protection (collector-domain family) family)
  (collect family roots)
  (release-protection (collector-domain family) family)
  (values (memory-scan-count (collector-model family))
          (memory-copy-count (collector-model family))))
(defun verify-case (family roots count)
  (assert (= (allocated-count (genimmix-mature family)) count))
  (let ((reference (aref (clamsara.stream-roots-test:root-words roots) 0)) (model (collector-model family)))
    (loop for id from count downto 1 do
      (assert (= (reference-field model reference 1) (- id)))
      (setf reference (reference-field model reference 0)))
    (assert (null reference))))
