;;; Sustained mutator workload through actual hosted allocation/refill.
;;; Register this checkout and Threst, then run with SBCL --script.
(require :asdf)
(asdf:load-system :clamsara/threst-hosted-allocation)

(defpackage #:clamsara.generation-workload
  (:use #:cl #:clamsara #:clamsara.word-memory #:clamsara.threst-hosted))
(in-package #:clamsara.generation-workload)

(defclass counted-generation (full-copying-generation)
  ((collections :initform 0 :accessor collections)
   (majors :initform 0 :accessor majors)))
(defmethod collect-body :before ((family counted-generation) roots)
  (declare (ignore roots))
  (incf (collections family)))
(defmethod collect-major-body :before ((family counted-generation) roots)
  (declare (ignore roots))
  (incf (majors family)))

(defun fixture (format)
  (let* ((domain (make-hosted-domain :class 'allocation-domain))
         (stride (ecase format (:pair 16) (:headered 32)))
         (young (* stride 16))
         (end (+ (* young 3) (* stride 64)))
         (memory (ecase format
                   (:pair (make-remembered-pair-memory domain end))
                   (:headered (make-remembered-headered-memory domain end))))
         (eden (make-bounded-bump-allocator memory 0 young stride))
         (a (make-bounded-bump-allocator memory young (* young 2) stride))
         (b (make-bounded-bump-allocator memory (* young 2) (* young 3) stride))
         (mature (make-pool-allocator memory (* young 3) end stride))
         (cards (make-object-cards mature)))
    (bind-object-cards memory cards)
    (let ((family (make-full-copying-generation eden a b mature cards)))
      (change-class family 'counted-generation)
      (values (make-hosted-allocation-context family (vector nil nil)) family memory end))))

(defun allocate (format context slot inputs)
  (assert (nth-value 1
            (ecase format
              (:pair (allocate-hosted-pair context slot inputs))
              (:headered (allocate-hosted-node context slot inputs))))))

(defun verify-window (memory bank serial length)
  ;; Independent value oracle: the list must contain the latest LENGTH
  ;; consecutive negative sequence numbers, with no extra tail or cycle.
  (assert (= (reference-field memory (aref bank 0) 1) -777))
  (let ((node (reference-field memory (aref bank 0) 0)))
    (dotimes (offset length)
      (assert node)
      (assert (= (reference-field memory node 1) (- offset serial)))
      (setf node (reference-field memory node 0)))
    (assert (null node))))

(defun run (format &optional (rounds 20000))
  (multiple-value-bind (context family memory heap-bytes) (fixture format)
    (let* ((bank (root-values (allocation-roots context)))
           (inputs (vector nil -777))
           ;; Longer than one nursery fill so objects survive into mature
           ;; storage; shorter than total live capacity so pressure is garbage.
           (window 24))
      (allocate format context 0 inputs)
      (loop for serial from 1 to rounds do
        (setf (aref inputs 0) (reference-field memory (aref bank 0) 0)
              (aref inputs 1) (- serial))
        ;; Any refill repairs both the persistent anchor and these inputs.
        (allocate format context 1 inputs)
        (setf (reference-field memory (aref bank 0) 0) (aref bank 1)
              (aref bank 1) nil)
        ;; The mature anchor is now the ONLY root path to the new head.
        ;; Pruning also exercises mature writes and leaves dead old garbage.
        (let ((tail (reference-field memory (aref bank 0) 0)))
          (dotimes (i (1- (min serial window)))
            (setf tail (reference-field memory tail 0)))
          (setf (reference-field memory tail 0) nil))
        (verify-window memory bank serial (min serial window))
        (assert (eq :idle (hosted-state (collector-domain family))))
        (assert (null (domain-owner (collector-domain family)))))
      ;; These counts precede the explicit final collection: majors here must
      ;; have been selected by promotion pressure, never by this driver.
      (let ((automatic-majors (majors family))
            (minors (- (collections family) (majors family))))
        (assert (> automatic-majors 10))
        (assert (> minors automatic-majors))
        (assert (plusp (memory-copy-count memory)))
        ;; Full collection must keep exactly the anchor and live window.
        (collect-hosted family :major t)
        (verify-window memory bank rounds window)
        (assert (= (1+ window)
                   (+ (allocated-count (generation-eden family))
                      (allocated-count (generation-survivor family))
                      (allocated-count (generation-spare family))
                      (allocated-count (generation-mature family)))))
        ;; End the workload's last root lifetime and require total reclamation.
        (fill bank nil)
        (fill inputs nil)
        (collect-hosted family :major t)
        (dolist (allocator (list (generation-eden family) (generation-survivor family)
                                (generation-spare family) (generation-mature family)))
          (assert (zerop (allocated-count allocator))))
        (format t "~&GENERATION-WORKLOAD-PASS format=~A allocations=~D heap-bytes=~D automatic-minors=~D automatic-majors=~D copies=~D final-live=0~%"
                format (1+ rounds) heap-bytes minors automatic-majors
                (memory-copy-count memory))))))

(run :pair)
(run :headered)
