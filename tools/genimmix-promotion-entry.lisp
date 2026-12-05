;;; Promotion workloads shared by hosted CLOS and configured execution.
(defpackage #:clamsara.promotion-entry
  (:use #:cl #:clamsara #:clamsara.word-memory))
(in-package #:clamsara.promotion-entry)

(defun make-case (heap resident-bytes)
  (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain heap))
         (young (/ heap 8))
         (nursery (make-bounded-bump-allocator model 0 young 128
                    :requests (make-quantized-requests 16 16 128)))
         (mature (make-immix-allocator model young heap))
         (barrier (make-immix-line-barrier mature))
         (input (vector nil -1)) (block-payload (make-array 4092 :initial-element -71)))
    (bind-write-barrier model barrier)
    ;; Large old objects occupy a dense prefix without making old graph work
    ;; proportional to bytes. Allocation, setup and reclamation are untimed.
    (dotimes (i (/ resident-bytes 32768))
      (setf (aref input 1) (- (1+ i))
            (aref input 0) (allocate-node mature input block-payload)))
    (values (construct-family
             'genimmix-family
             (make-family-components
              :nursery nursery :mature mature :barrier barrier
              :defragment nil
              :host (make-host-capabilities :write-barrier t)))
            (make-vector-roots domain (vector (aref input 0) nil nil))
            input (make-array 12 :initial-element -73))))

(defun prepare (family roots input payload count mixed)
  (setf (aref input 0) nil)
  (dotimes (i count)
    (setf (aref input 1) (- (1+ i))
          (aref input 0) (allocate-node (genimmix-nursery family) input
                                      (if (and mixed (oddp i)) payload #()))))
  (setf (aref (root-values roots) 1) (aref input 0)
        (aref (root-values roots) 2) (logior (reference-address (collector-model family) (aref input 0)) 5)))

(defun run (family roots major-p)
  (when major-p
    (setf (aref (root-values roots) 1) nil (aref (root-values roots) 2) nil))
  (acquire-protection (collector-domain family) family)
  (if major-p (collect-major family roots) (collect family roots))
  (release-protection (collector-domain family) family)
  (values (memory-scan-count (collector-model family)) (memory-copy-count (collector-model family))))

(defun verify (family roots resident-bytes count mixed)
  (let* ((model (collector-model family)) (mature (genimmix-mature family))
         (reference (aref (root-values roots) 1))
         (old-count (/ resident-bytes 32768)))
    (assert (= (allocated-count mature) (+ old-count count)))
    (assert (zerop (allocated-count (genimmix-nursery family))))
    (assert (= (aref (root-values roots) 2) (logior (reference-address model reference) 5)))
    (loop for id from count downto 1 do
      (assert (immix-current-start-p mature (reference-address model reference)))
      (assert (= (object-span model reference) (if (and mixed (evenp id)) 128 32)))
      (assert (= (reference-field model reference 1) (- id)))
      (setf reference (reference-field model reference 0)))
    (assert (null reference))
    (setf reference (aref (root-values roots) 0))
    (loop for id from old-count downto 1 do
      (assert (= (object-span model reference) 32768))
      (assert (= (reference-field model reference 1) (- id)))
      (setf reference (reference-field model reference 0)))
    (assert (null reference))))
