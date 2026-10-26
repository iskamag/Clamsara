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
            (string (allocate +string+ 48)) (function (allocate +function+ 48)))
        (setf (aref (root-values roots) 0) function
              (aref (root-values roots) 1) string
              (field memory pair 16) pair
              (field memory pair 24) -113
              (word-at memory (+ (reference-offset vector) 16)) 3
              (field memory vector 24) pair (field memory vector 32) function
              (field memory vector 40) #\X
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
               (vector (field memory function 24)) (pair (field memory vector 24)))
          (assert (= 17 (word-at memory (+ (reference-offset function) 16))))
          (assert (eq function (field memory vector 32)))
          (assert (eq pair (field memory pair 16)))
          (assert (= -113 (field memory pair 24)))
          (assert (char= #\X (field memory vector 40)))
          (assert (= 4093 (word-at memory (+ (reference-offset (field memory function 32)) 24))))
          ;; A mature function/array edge must remember a young cell.
          (let ((cell (allocate +cell+ 32)))
            (setf (field memory cell 16) 77 (field memory vector 40) cell)))
        (collection nil)
        (collection t)
        (assert (= 77 (field memory (field memory (field memory (aref (root-values roots) 0) 24) 40) 16)))
        (fill (root-values roots) nil)
        (collection t)
        (assert (zerop (allocated-count nursery)))
        (assert (zerop (allocated-count mature))))))
  (format t "~&GUEST-MEMORY unsigned words, rejected host payload, cycles, minor/major repair PASS~%")
  t)
