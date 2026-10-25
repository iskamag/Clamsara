;;; Retained physical data and warmed hosted collection costs; not native proof.
(require :asdf)
(asdf:load-system :clamsara/word-memory)
(asdf:load-system :clamsara/storage-audit)
(defpackage #:clamsara.genimmix-bench
  (:use #:cl #:clamsara #:clamsara.word-memory #:clamsara.storage-audit))
(in-package #:clamsara.genimmix-bench)

(defun make-profile (heap &optional (grain 16))
  (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain heap))
         (young-size (/ heap 8))
         (young (make-bounded-bump-allocator model 0 young-size 1024
                  :requests (make-quantized-requests grain grain 1024)))
         (old (make-immix-allocator model young-size heap :grain grain))
         (barrier (make-immix-block-barrier old)))
    (bind-write-barrier model barrier)
    (values (make-genimmix young old barrier) model)))

(dolist (heap '(1048576 16777216))
  (dolist (grain '(8 16))
    (multiple-value-bind (family model) (make-profile heap grain)
      (declare (ignore model))
      (let* ((roots (make-vector-roots (collector-domain family) #(nil)))
             (auxiliary (- (retained-bytes family roots) heap)))
        (format t "~&grain=~D heap=~D auxiliary=~D percent=~,4F% retained-data-pass=~S reserve=0~%"
                grain heap auxiliary (* 100d0 (/ auxiliary heap))
                (nth-value 1 (check-budget heap auxiliary)))))))

(defun major (family roots)
  (acquire-protection (collector-domain family) family)
  (collect-major family roots)
  (release-protection (collector-domain family) family))

(multiple-value-bind (family model) (make-profile 1048576)
  (let ((roots (make-vector-roots (collector-domain family) (make-array 128))))
    (dotimes (i 128)
      (let* ((child (allocate-node (genimmix-nursery family) #(nil nil)))
             (parent (allocate-node (genimmix-nursery family) (vector child child))))
        (setf (reference-field model child 0) parent
              (aref (root-values roots) i) parent)))
    (dotimes (i 20) (major family roots))
    #+sbcl (sb-ext:gc :full t)
    (let ((bytes #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
          (start (get-internal-real-time)))
      (dotimes (i 100) (major family roots))
      (let ((elapsed (- (get-internal-real-time) start))
            (allocated #+sbcl (- (sb-ext:get-bytes-consed) bytes) #-sbcl 0))
        (format t "~&100 warmed majors / 256 cyclic objects: ~,3F ms/major, ~D host bytes allocated.~%"
                (* 1000d0 (/ elapsed internal-time-units-per-second 100)) allocated)))
    (assert (= (allocated-count (genimmix-mature family)) 256))))
