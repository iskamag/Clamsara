(require :asdf)
(asdf:load-system :clamsara/word-memory)
(defpackage #:clamsara.sticky-bench
  (:use #:cl #:clamsara #:clamsara.word-memory))
(in-package #:clamsara.sticky-bench)

(defun cycle-once (family roots)
  (acquire-protection (collector-domain family) family)
  (collect family roots)
  (release-protection (collector-domain family) family))

(defun bench (cells dirty-p rounds)
  (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain (* cells 64)))
         (allocator (make-pool-allocator model 0 (* cells 64) 64 :class 'sticky-pool-allocator))
         (cards (make-object-cards allocator)) (head nil))
    (bind-object-cards model cards)
    (let ((family (make-sticky-mark-sweep allocator cards)))
      (dotimes (i (1- cells)) (setf head (allocate-node allocator (vector head nil))))
      (let ((roots (make-vector-roots domain (vector head))))
        (cycle-once family roots)
        ;; Each dirty round writes one old object and allocates one dead,
        ;; pointer-free young object. Minor reclamation recycles that cell.
        (dotimes (i 30)
          (when dirty-p
            (allocate-node allocator #())
            (setf (reference-field model head 1) -1))
          (cycle-once family roots))
        #+sbcl (sb-ext:gc :full t)
        (let ((start (get-internal-real-time))
              (before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
              (scans (memory-scan-count model)) (copies (memory-copy-count model)))
          (dotimes (i rounds)
            (when dirty-p
              (allocate-node allocator #())
              (setf (reference-field model head 1) -1))
            (cycle-once family roots))
          (let ((seconds (/ (- (get-internal-real-time) start)
                            (float internal-time-units-per-second 1d0)))
                (bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
            (format t "~&cells=~D dirty+birth=~S rounds=~D us/minor=~,3F host-bytes/minor=~,2F scans/minor=~D copies/minor=~D current-allocations=~D~%"
                    cells dirty-p rounds (* 1000000 (/ seconds rounds)) (/ bytes rounds)
                    (/ (- (memory-scan-count model) scans) rounds)
                    (/ (- (memory-copy-count model) copies) rounds) (allocated-count allocator))))))))

(dolist (dirty-p '(nil t))
  (dolist (cells '(128 8192 131072)) (bench cells dirty-p 20000)))
