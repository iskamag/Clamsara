(defpackage #:clamsara.maclina-gabriel-tests
  (:use #:cl #:clamsara.maclina)
  (:local-nicknames (#:audit #:clamsara.lisp-client-tests)
                    (#:lisp #:clamsara.lisp-client))
  (:export #:run))
(in-package #:clamsara.maclina-gabriel-tests)

(defparameter *programs*
  '(("tak" "TESTTAK" ("(tak 18 12 6)" 7))
    ("takr" "TESTTAKR" ("(tak0 18 12 6)" 7))
    ("takl" "TESTTAKL" ("(mas 18l 12l 6l)" (7 6 5 4 3 2 1)))
    ("ctak" "TESTCTAK" ("(ctak 18 12 6)" 7))
    ("stak" "TESTSTAK" ("(stak 18 12 6)" 7))
    ("div2" "TESTDIV2" ("(length (iterative-div2 ll))" 100)
                           ("(length (recursive-div2 ll))" 100))
    ("destru" "TESTDESTRU")
    ("deriv" "TESTDERIV" ("(deriv '(+ x 3))" (+ 1 0)))))

(defun program-path (name)
  (asdf:system-relative-pathname :clamsara (format nil "bench/gabriel/reference/~A.cl" name)))

(defun call-program (client entry)
  (let ((*standard-output* (make-broadcast-stream))
        (*trace-output* (make-broadcast-stream)))
    (lisp:export-value client (lisp:evaluate-form client (list entry)))))

(defun check-program (client forms)
  (dolist (check forms)
    (assert (equal (cdr check) (lisp:export-value client (lisp:evaluate-form client (car check)))))))

(defun run-managed (name entry forms expected expected-audit kind)
  (let* ((client (make-cons-runtime :collector kind :nursery-pairs 128 :mature-pairs 8192
                              :client-class 'audit:audited-runtime))
         (family (runtime-family client)))
    (load-program client (program-path name))
    (audit:reset-audit client)
    (let* ((before (allocation-count client))
           (actual (call-program client entry))
           (allocated (- (allocation-count client) before))
           (observations (audit:audit-result client)))
      (assert (equal expected actual))
      (assert (equal expected-audit observations))
      (check-program client forms)
      (when (member name '("div2" "destru" "deriv") :test #'string=)
        (assert (> allocated 10000))
        (assert (plusp (minor-count family))))
      (format t "~&GABRIEL ~A ~A result=~S conses=~D minors=~D majors=~D copies=~D observations=~S~%"
              name kind actual allocated (minor-count family) (major-count family)
              (copy-count (runtime-memory client)) observations)
      ;; Recheck surviving data after a full major as well as automatic minors.
      (release-results client)
      (collect-runtime client)
      (check-program client forms))))

(defun run ()
  (dolist (program *programs*)
    (destructuring-bind (name entry &rest checks) program
      (let* ((*package* (make-package (gensym "GABRIEL-") :use '(:cl)))
             (entry (intern entry))
             (forms (mapcar (lambda (check) (cons (read-from-string (first check)) (second check))) checks))
             (expected nil))
        (unwind-protect
             (progn
               ;; Same file, same TEST* call, three independent storage paths:
               ;; native Lisp; Maclina with host conses; Maclina with each heap.
               (let ((*standard-output* (make-broadcast-stream))
                     (*trace-output* (make-broadcast-stream)))
                 (load (program-path name))
                 (setf expected (funcall entry))
                 (dolist (check forms) (assert (equal (eval (car check)) (cdr check)))))
               (let ((host (audit:make-host-client)))
                 (lisp:load-source host (program-path name))
                 (audit:reset-audit host)
                 (assert (equal expected (call-program host entry)))
                 (let ((observations (audit:audit-result host)))
                   (check-program host forms)
                   (dolist (kind '(:generation :genimmix))
                     (run-managed name entry forms expected observations kind)))))
          (delete-package *package*)))))
  t)
