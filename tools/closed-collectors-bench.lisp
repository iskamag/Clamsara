;;;; Full 10-system Snowgrave closure + native vs closed collector benchmark
;;;; Covers: memory-protocol, core, raw-metadata, concurrency, memory-sim,
;;;; raw-word-model, regions, g1, iso, and claimore.
(require :asdf)
(dolist (sys '(:clamsara/memory-protocol :clamsara :clamsara/raw-metadata
               :clamsara/concurrency :clamsara/memory-sim :clamsara/raw-word-model
               :clamsara/regions :clamsara/g1 :clamsara/iso :clamsara/claimore
               :snowgrave))
  (asdf:load-system sys))

(load (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp"))

(defpackage #:clamsara.closed-bench-driver
  (:use #:cl))
(in-package #:clamsara.closed-bench-driver)

(defun source-files (component)
  (if (typep component 'asdf:cl-source-file)
      (list (asdf:component-pathname component))
      (when (typep component 'asdf:parent-component)
        (mapcan #'source-files (asdf:component-children component)))))

(defun read-forms (files)
  (let ((*package* *package*) (*read-eval* nil) (forms nil))
    (dolist (file files)
      (with-open-file (input file)
        (loop for form = (read input nil input) until (eq form input) do
          (case (first form)
            (defpackage (unless (find-package (second form)) (eval form)))
            (in-package (setf *package* (find-package (second form))))
            (otherwise (push form forms))))))
    (nreverse forms)))

(defun run-closed-suite-benchmark ()
  (let* ((systems '(:clamsara/memory-protocol :clamsara :clamsara/raw-metadata
                    :clamsara/concurrency :clamsara/memory-sim :clamsara/raw-word-model
                    :clamsara/regions :clamsara/g1 :clamsara/iso :clamsara/claimore))
         (files (append (mapcan (lambda (s) (source-files (asdf:find-system s))) systems)
                        (list (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp"))))
         (forms (read-forms files))
         (entries '(clamsara.closed-suite:g1-suite-entry
                    clamsara.closed-suite:iso-suite-entry
                    clamsara.closed-suite:claimore-suite-entry))
         (rounds 50))
    (format t "~&Closing ~D systems (~D forms) via Snowgrave...~%" (length systems) (length forms))
    (finish-output)
    (let* ((unit (snowgrave:close-source-unit
                  (list :forms forms)
                  :unit-name :clamsara-all-collectors
                  :entries entries
                  :external-operations
                  '(sb-ext:get-bytes-consed
                    sb-vm:%read-barrier
                    sb-vm:%write-barrier
                    sb-vm:%memory-barrier
                    (sb-ext:cas aref))
                  :external-domains
                  '((clamsara.closed-suite:g1-suite-entry (fixnum))
                    (clamsara.closed-suite:iso-suite-entry (fixnum))
                    (clamsara.closed-suite:claimore-suite-entry (fixnum)))))
           (closed-path "/tmp/clamsara-all-collectors-closed.lisp"))
      (with-open-file (out closed-path :direction :output :if-exists :supersede)
        (snowgrave:write-unit-source unit out))
      (multiple-value-bind (fasl warnings-p failure-p)
          (compile-file closed-path :verbose nil :print nil)
        (format t "~&Snowgrave compile-file: fasl=~A warnings=~S failure=~S~%" fasl warnings-p failure-p)
        (assert (and fasl (not failure-p))))
      (format t "~&~%=== Native CLOS vs Snowgrave Source-Core Closure (256L/512D, ~D pauses) ===~%" rounds)
      (format t "~&(Note: UNIT-FUNCTION exercises the unconfigured source-core intermediate;~%")
      (format t "~& use SNOWGRAVE:BIND-ENTRY with :ROLES as in genimmix-closed-performance.lisp~%")
      (format t "~& for zero-selector, zero-allocation configured execution.)~%")
      (let ((results nil))
        ;; 1. Run native CLOS before poisoning generics.
        (dolist (entry entries)
          (funcall entry 3) ; warmup
          #+sbcl (sb-ext:gc :full t)
          (multiple-value-bind (live ticks consed) (funcall entry rounds)
            (push (list entry live ticks consed) results)))
        (setf results (nreverse results))
        ;; 2. Poison ALL original engine defgeneric bindings to prove closed unit is 100% self-contained!
        (let ((originals nil))
          (dolist (form forms)
            (when (eq (first form) 'defgeneric)
              (let ((name (second form)))
                (when (fboundp name)
                  (push (cons name (fdefinition name)) originals)
                  (setf (fdefinition name)
                        (lambda (&rest args) (declare (ignore args))
                          (error "Original generic ~S reached from Snowgrave-closed unit!" name)))))))
          (unwind-protect
               (dolist (row results)
                 (destructuring-bind (entry nat-live nat-ticks nat-consed) row
                   (let ((fn (snowgrave:unit-function unit entry)))
                     (funcall fn 3) ; warmup
                     #+sbcl (sb-ext:gc :full t)
                     (multiple-value-bind (cls-live cls-ticks cls-consed) (funcall fn rounds)
                       (assert (= nat-live cls-live))
                       (let ((nat-us (/ (* nat-ticks 1d6) internal-time-units-per-second rounds))
                             (cls-us (/ (* cls-ticks 1d6) internal-time-units-per-second rounds))
                             (nat-b (/ (float nat-consed 1d0) rounds))
                             (cls-b (/ (float cls-consed 1d0) rounds)))
                         (format t "~&~24A  live=~3D  native=~6,1F us (~,1F B)  closed=~6,1F us (~,1F B)  speedup=~,2Fx~%"
                                 (symbol-name entry) cls-live nat-us nat-b cls-us cls-b
                                 (if (plusp cls-us) (/ nat-us cls-us) 0d0)))))))
            (dolist (pair originals)
              (setf (fdefinition (car pair)) (cdr pair))))))
      (format t "~&All 3 collectors closed, compiled, poisoned-verified, and benchmarked cleanly!~%"))))

(run-closed-suite-benchmark)
