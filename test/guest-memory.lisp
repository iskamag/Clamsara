(defpackage #:clamsara.guest-memory-tests
  (:use #:cl #:clamsara #:clamsara.guest-memory)
  (:export #:run))
(in-package #:clamsara.guest-memory-tests)

(defun run ()
  (let* ((domain (make-local-domain)) (memory (make-guest-memory domain 4096))
         (nursery (make-bounded-bump-allocator memory 0 1024 256))
         (mature (make-immix-allocator memory 1024 4096 :block-size 1024 :line-size 64))
         (barrier (make-immix-block-barrier mature))
         (family (progn (bind-write-barrier memory barrier) (make-genimmix nursery mature barrier)))
         (roots (make-vector-roots domain (make-array 3 :initial-element nil))))
    (labels ((allocate (kind bytes)
               (multiple-value-bind (address present) (reserve nursery bytes)
                 (assert present) (initialize-object memory address kind bytes)))
             (collection (major)
               (acquire-protection domain family)
               (if major (collect-major family roots) (collect family roots))
               (release-protection domain family)))
      (let ((pair (allocate +cons+ 32)) (vector (allocate +vector+ 64))
            (string (allocate +string+ 48)) (function (allocate +function+ 48))
            (record (allocate +record+ 48)) (ht (allocate +hash-table+ 48)))
        (setf (aref (root-values roots) 0) function
              (aref (root-values roots) 1) string
              (aref (root-values roots) 2) ht
              (field memory pair 16) pair
              (field memory pair 24) -113
              (word-at memory (+ (reference-offset vector) 16)) 4
              (field memory vector 24) pair (field memory vector 32) function
              (field memory vector 40) #\X (field memory vector 48) record
              ;; Record of length 1: +16=1, +24=tag(pair), +32=slot0(string), +40=untraced padding
              (word-at memory (+ (reference-offset record) 16)) 1
              (field memory record 24) pair
              (field memory record 32) string
              (word-at memory (+ (reference-offset record) 40)) 4093
              ;; Hash table: +16=count, +24=test, +32=epoch, +40=buckets(vector)
              (word-at memory (+ (reference-offset ht) 16)) 5
              (word-at memory (+ (reference-offset ht) 24)) 2
              (word-at memory (+ (reference-offset ht) 32)) 9
              (field memory ht 40) vector
              (word-at memory (+ (reference-offset function) 16)) 17
              (field memory function 24) vector
              (field memory function 32) string
              (word-at memory (+ (reference-offset string) 16)) 3
              ;; Pointer-shaped bits in raw string storage must not be traced.
              (word-at memory (+ (reference-offset string) 24)) 4093)
        (dolist (forbidden (list '(1 2) "host string" 'host-symbol (lambda () 1) #(1 2) 1.5d0))
          (assert (handler-case (progn (setf (field memory pair 24) forbidden) nil)
                    (error () t))))
        (collection nil)
        (let* ((function (aref (root-values roots) 0))
               (vector (field memory function 24)) (pair (field memory vector 24))
               (record (field memory vector 48)) (ht (aref (root-values roots) 2)))
          (assert (= 17 (word-at memory (+ (reference-offset function) 16))))
          (assert (eq function (field memory vector 32)))
          (assert (eq pair (field memory pair 16)))
          (assert (= -113 (field memory pair 24)))
          (assert (char= #\X (field memory vector 40)))
          (assert (= 1 (word-at memory (+ (reference-offset record) 16))))
          (assert (eq pair (field memory record 24)))
          (assert (eq (aref (root-values roots) 1) (field memory record 32)))
          (assert (= 4093 (word-at memory (+ (reference-offset record) 40))))
          (assert (= 5 (word-at memory (+ (reference-offset ht) 16))))
          (assert (= 2 (word-at memory (+ (reference-offset ht) 24))))
          (assert (= 9 (word-at memory (+ (reference-offset ht) 32))))
          (assert (eq vector (field memory ht 40)))
          (assert (= 4093 (word-at memory (+ (reference-offset (field memory function 32)) 24))))
          ;; A mature function/array edge must remember a young cell.
          (let ((cell (allocate +cell+ 32)))
            (setf (field memory cell 16) 77 (field memory vector 40) cell)))
        (collection nil)
        (collection t)
        (assert (= 77 (field memory (field memory (field memory (aref (root-values roots) 0) 24) 40) 16)))
        (assert (eq (field memory (aref (root-values roots) 0) 24)
                    (field memory (aref (root-values roots) 2) 40)))
        (fill (root-values roots) nil)
        (collection t)
        (assert (zerop (allocated-count nursery)))
        (assert (zerop (allocated-count mature)))
        ;; Colored references (0..7), rebuild-reference color preservation, and atomic cas-reference
        (provision-color-banks memory '(1 2 3))
        (let ((cell (allocate +cons+ 32)))
          (dotimes (c 8)
            (let ((colored (with-reference-color memory cell c)))
              (assert (= c (reference-color memory colored)))
              (assert (= (reference-offset cell) (reference-offset colored)))
              (assert (eq colored (with-reference-color memory cell c)))
              (let ((rebuilt (rebuild-reference memory colored 64)))
                (assert (= c (reference-color memory rebuilt)))
                (assert (= 64 (reference-offset rebuilt))))
              (setf (field memory cell 16) colored)
              (assert (eq colored (field memory cell 16)))))
          (let ((c1 (with-reference-color memory cell 1))
                (c2 (with-reference-color memory cell 2))
                (loc (+ (reference-offset cell) 24)))
            (store-reference-ordered memory loc c1 :release)
            (assert (eq c1 (load-reference-ordered memory loc :acquire)))
            (multiple-value-bind (obs won) (cas-reference memory loc c2 cell :acq-rel)
              (assert (and (not won) (eq obs c1))))
            (multiple-value-bind (obs won) (cas-reference memory loc c1 c2 :acq-rel)
              (assert (and won (eq obs c1))))
            (assert (eq c2 (load-reference-ordered memory loc :acquire))))))))
  (format t "~&GUEST-MEMORY unsigned words, colored refs, CAS, rejected host payload, cycles, minor/major repair PASS~%")
  t)
