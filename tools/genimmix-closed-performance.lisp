;;; Compare authored CLOS and BIND-ENTRY configured execution, not the
;;; source-core intermediate returned by UNIT-FUNCTION. SBCL diagnostic.
(require :asdf)
(require :sb-sprof)
(asdf:load-system :clamsara/word-memory)
(asdf:load-system :snowgrave)
(load (asdf:system-relative-pathname :clamsara "test/stream-roots.lisp"))
(load (asdf:system-relative-pathname :clamsara "tools/genimmix-performance-entry.lisp"))
(defpackage #:clamsara.closed-performance (:use #:cl))
(in-package #:clamsara.closed-performance)

(defun source-files (component)
  (if (typep component 'asdf:cl-source-file) (list (asdf:component-pathname component))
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

(defparameter *roles*
  '((clamsara:collector clamsara::domain)
    (clamsara:precise-collector clamsara::model)
    (clamsara:genimmix clamsara::nursery clamsara::mature clamsara::barrier
                       clamsara::mature-marks clamsara::nursery-marks clamsara::forwarding
                       clamsara::promoted-blocks)
    (clamsara:bounded-marking clamsara::work)
    (clamsara:region-pending-storage clamsara::allocators clamsara::strata)
    (clamsara.strata:radix-summary-stratum clamsara.strata::backing
                                           clamsara.strata::leaf
                                           clamsara.strata::root)
    (clamsara.strata:bounded-active-stratum clamsara.strata::backing)
    (clamsara.strata:count-summary-stratum clamsara.strata::backing)
    (clamsara.strata:versioned-seal-stratum clamsara.strata::dirty clamsara.strata::seal)
    (clamsara.strata::radix-summary-level clamsara.strata::parent clamsara.strata::child)
    (clamsara:in-header-forwarding clamsara::model)
    (clamsara:bit-marks clamsara.strata-protocol:stratum)
    (clamsara:bump-allocator clamsara::starts)
    (clamsara:immix-allocator clamsara::alloc-state
                              clamsara::starts-stratum clamsara::lines-stratum
                              clamsara::live-lines-stratum clamsara::candidates-stratum
                              clamsara::line-counts)
    (clamsara::immix-region-barrier clamsara::dirty)
    (clamsara:allocator clamsara::model clamsara::requests clamsara::indexer)
    (clamsara:object-model clamsara::domain)
    (clamsara:write-barrier clamsara:allocator clamsara:collector)
    (clamsara:remembering-model clamsara::cards clamsara:read-barrier)))

(defun sample (run rounds &optional require-zero-allocation)
  (multiple-value-bind (scans copies) (funcall run)
    (let ((start (get-internal-real-time)) (bytes (sb-ext:get-bytes-consed)))
      (dotimes (i rounds) (funcall run))
      (let ((ticks (- (get-internal-real-time) start))
            (allocated (- (sb-ext:get-bytes-consed) bytes)))
        ;; Assert exact batch totals before division or CSV rounding can hide
        ;; a rare allocation in the fast configured path.
        (when require-zero-allocation (assert (zerop allocated)))
        (multiple-value-bind (new-scans new-copies) (funcall run)
          (values (/ (* ticks 1d6) internal-time-units-per-second rounds)
                  (/ allocated rounds) (/ (- new-scans scans) (1+ rounds))
                  (/ (- new-copies copies) (1+ rounds))))))))
(defun bench (run verify label heap count major-p defragment)
  (dotimes (i 20) (funcall run))
  (funcall verify)
  (sb-ext:gc :full t)
  (let* ((pilot (loop for rounds = 10 then (* rounds 10)
                      for us = (sample run rounds)
                      ;; A single nonzero clock tick is too coarse for short
                      ;; operations. Calibrate over at least 10 milliseconds.
                      when (>= (* us rounds) 10000) return us))
         (rounds (max 3 (min 1000000 (ceiling 150000 (max pilot 0.1d0)))))
         (samples (make-array 5)))
    (dotimes (i 5)
      (multiple-value-bind (us bytes scans copies)
          (sample run rounds (string= label "configured"))
        (setf (aref samples i) us)
        (when (= i 4)
          (sort samples #'<)
          (format t "~&~A,~D,~D,~A,~A,~,3F,~,3F,~,3F,~,2F,~,2F,~,2F~%"
                  label heap count (if major-p "major" "minor-empty") (if defragment "on" "off")
                  (aref samples 0) (aref samples 2) (aref samples 4) bytes scans copies)
          (finish-output)))))
  (funcall verify)
  (when (and (string= label "configured") (uiop:getenv "CLAMSARA_PERF_PROFILE"))
    (format t "~&PROFILE configured heap=~D objects=~D major=~S defrag=~S~%"
            heap count major-p defragment)
    ;; Profiling is separate from latency/allocation samples. Selectors remain
    ;; poisoned here too, and the graph is checked after profiling.
    (sb-sprof:with-profiling (:max-samples 3000 :sample-interval 0.001
                             :reset t :loop t :report :flat)
      (dotimes (i (if major-p 100 10000)) (funcall run)))
    (funcall verify)))

(defun call-with-poisoned-selectors (unit thunk)
  (snowgrave:call-with-poisoned-selectors unit thunk))

(defun run-case (unit heap count major-p defragment)
  (let ((entry (if major-p 'clamsara.performance-entry:run-major 'clamsara.performance-entry:run-minor)))
    (multiple-value-bind (family roots) (clamsara.performance-entry:make-case heap count defragment)
      (clamsara.performance-entry:run-major family roots)
      (bench (lambda () (funcall entry family roots))
             (lambda () (clamsara.performance-entry:verify-case family roots count))
             "native" heap count major-p defragment))
    (multiple-value-bind (family roots)
        (funcall (snowgrave:unit-function unit 'clamsara.performance-entry:make-case) heap count defragment)
      ;; Cold source-core execution constructs and settles the component graph;
      ;; it is not part of the configured runtime measurement.
      (funcall (snowgrave:unit-function unit 'clamsara.performance-entry:run-major) family roots)
      ;; Missing component facts must reject, never retain a runtime selector.
      (assert (handler-case
                  (progn (snowgrave:bind-entry unit entry (list family roots)) nil)
                (snowgrave:snowgrave-error (condition)
                  (eq (snowgrave:error-feature condition) :configuration-dispatch))))
      (let ((run (snowgrave:bind-entry unit entry (list family roots) :roles *roles*))
            (verify (snowgrave:bind-entry unit 'clamsara.performance-entry:verify-case
                                          (list family roots count) :roles *roles*)))
        (snowgrave:call-with-poisoned-selectors unit
          (lambda () (bench run verify "configured" heap count major-p defragment)))))))

(defun main ()
  (let* ((entries '(clamsara.performance-entry:make-case clamsara.performance-entry:run-major
                    clamsara.performance-entry:run-minor clamsara.performance-entry:verify-case))
         (files (append (list (asdf:system-relative-pathname :clamsara "memory/package.lisp")
                              (asdf:system-relative-pathname :clamsara "memory/protocol.lisp"))
                        (source-files (asdf:find-system :clamsara/strata-protocol))
                        (source-files (asdf:find-system :clamsara/strata))
                        (source-files (asdf:find-system :clamsara))
                        (source-files (asdf:find-system :clamsara/word-memory))
                        (list (asdf:system-relative-pathname :clamsara "test/stream-roots.lisp")
                              (asdf:system-relative-pathname :clamsara "tools/genimmix-performance-entry.lisp"))))
         (unit (snowgrave:close-source-unit (list :forms (read-forms files))
                :unit-name :clamsara-performance :entries entries
                :universe '(null)
                :external-operations '(clamsara.memory-protocol:cas-u64-vector
                                       clamsara.memory-protocol:memory-fence-primitive)
                :external-domains
                '((clamsara.performance-entry:make-case (fixnum fixnum boolean))
                  (clamsara.performance-entry:run-major (clamsara:genimmix clamsara.stream-roots-test:mapped-roots))
                  (clamsara.performance-entry:run-minor (clamsara:genimmix clamsara.stream-roots-test:mapped-roots))
                  (clamsara.performance-entry:verify-case (clamsara:genimmix clamsara.stream-roots-test:mapped-roots fixnum))))))
    (format t "path,heap_bytes,objects,operation,defrag,min_us,median_us,max_us,host_bytes_per_op,scans_per_op,copies_per_op~%")
    (run-case unit 1048576 4096 t nil)
    (run-case unit 16777216 256 t t)
    (run-case unit 16777216 4096 nil nil)))

(unless (uiop:getenv "CLAMSARA_PERF_LIBRARY") (main))
