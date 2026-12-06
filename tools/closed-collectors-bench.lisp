;;;; Snowgrave BIND-ENTRY Configured Closure Verification & Benchmark
;;;; Covers: G1, Iso+G1, Claimore v2 (MGC + OVC)
;;;; Closes each collector with ONLY its exact minimal protocol + flat-memory substrate
;;;; (zero legacy collectors, zero hosted VM simulator — Mezzano kernel-image style!),
;;;; then binds & verifies EVERY pause via SNOWGRAVE:BIND-ENTRY with poisoned
;;;; source-core selectors and strict 0-host-byte allocation assertions!
(require :asdf)
(dolist (sys '(:clamsara/memory-protocol :clamsara :clamsara/raw-metadata
               :clamsara/concurrency :clamsara/memory-sim :clamsara/raw-word-model
               :clamsara/regions :clamsara/g1 :clamsara/iso :clamsara/claimore
               :snowgrave))
  (asdf:load-system sys))

(load (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp"))

(defpackage #:clamsara.closed-bench-driver
  (:use #:cl)
  (:export #:run-closed-suite-benchmark))
(in-package #:clamsara.closed-bench-driver)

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

(defparameter *external-ops*
  '(sb-ext:get-bytes-consed
    clamsara.memory-protocol:cas-u64-vector
    clamsara.memory-protocol:memory-fence-primitive))

(defparameter *core-files*
  '("memory/package.lisp"
    "memory/protocol.lisp"
    "memory/flat-memory.lisp"
    "strata/protocol-package.lisp"
    "strata/protocol.lisp"
    "strata/package.lisp"
    "strata/indexers.lisp"
    "strata/backings.lisp"
    "strata/summaries.lisp"
    "engine/package.lisp"
    "engine/admission.lisp"
    "engine/requests.lisp"
    "engine/protocol.lisp"
    "engine/barrier-protocol.lisp"
    "engine/pending.lisp"
    "engine/forwarding.lisp"
    "engine/concurrency-core.lisp"
    "engine/conditionals.lisp"
    "examples/raw-word-model.lisp"))

(defparameter *core-roles*
  '((clamsara:collector clamsara::domain)
    (clamsara:precise-collector clamsara::model)
    (clamsara:allocator clamsara::model clamsara::requests)
    (clamsara:object-model clamsara::domain)
    (clamsara:remembering-model clamsara::cards clamsara::read-barrier)
    (clamsara:write-barrier clamsara::allocator)
    (clamsara.raw-word-model:raw-word-model clamsara.raw-word-model::space)))

(defparameter *g1-roles*
  (append *core-roles*
          '((clamsara.g1:g1-barrier clamsara.g1::space clamsara.g1::dirty-cards
                                    clamsara.g1::owner-collector)
            (clamsara.g1:g1-collector clamsara.g1::space clamsara.g1::barrier
                                      clamsara.g1::rset-builder clamsara.g1::mark-visitor
                                      clamsara.g1::mark-pool clamsara.g1::mark-termination)
            (clamsara.g1::g1-rset-builder clamsara.g1::rspace clamsara.g1::model)
            (clamsara.g1::g1-mark-visitor clamsara.g1::family))))

(defparameter *iso-roles*
  (append *g1-roles*
          '((clamsara.iso:iso-g1-barrier clamsara.iso::publish-visitor)
            (clamsara.iso::iso-publish-visitor clamsara.iso::rspace clamsara.iso::model
                                               clamsara.iso::barrier)
            (clamsara.iso::iso-local-gc-visitor clamsara.iso::family clamsara.iso::actor)
            (clamsara.iso:iso-actor clamsara.iso::local-visitor)
            (clamsara.iso:iso-g1-collector clamsara.iso::dlg-verifier))))

(defparameter *claimore-roles*
  (append *core-roles*
          '((clamsara.claimore:claimore-barrier clamsara.claimore::space)
            (clamsara.claimore:claimore-collector clamsara.claimore::space clamsara.claimore::barrier
                                                  clamsara.claimore::edge-builder
                                                  clamsara.claimore::rc-dec-visitor
                                                  clamsara.claimore::root-marker
                                                  clamsara.claimore::mark-visitor
                                                  clamsara.claimore::ovc-visitor)
            (clamsara.claimore::claimore-edge-builder clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-rc-dec-visitor clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-root-marker clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-mark-visitor clamsara.claimore::family)
            (clamsara.claimore::claimore-ovc-visitor clamsara.claimore::family))))

(defun call-with-poisoned-selectors (unit thunk)
  "Poison EVERY Snowgrave source-core generic AND slot selector to prove configured
BIND-ENTRY closures execute with 0 dynamic dispatch and 0 selector calls."
  (let* ((plan (snowgrave::closed-unit-plan unit))
         (names (remove-duplicates
                 (append (mapcar #'snowgrave::generic-plan-name (snowgrave::unit-plan-generics plan))
                         (mapcar #'snowgrave::slot-plan-name (snowgrave::unit-plan-slots plan)))
                 :test #'equal))
         (originals (mapcar (lambda (name) (cons name (fdefinition name))) names)))
    (unwind-protect
         (progn
           (dolist (name names)
             (setf (fdefinition name)
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error "Configured execution reached source-core selector ~S!" name))))
           (funcall thunk))
      (dolist (pair originals)
        (setf (fdefinition (car pair)) (cdr pair))))))

(defun measure-native-loop (refill-fn pause-fn verify-fn rounds)
  (dotimes (i 3)
    (funcall refill-fn)
    (funcall pause-fn)
    (funcall verify-fn))
  #+sbcl (sb-ext:gc :full t)
  (let ((ticks 0) (bytes 0) (live 0))
    (dotimes (r rounds)
      (funcall refill-fn)
      (let ((t0 (get-internal-real-time))
            (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
        (setf live (funcall pause-fn))
        (incf ticks (- (get-internal-real-time) t0))
        (incf bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0)))
      (funcall verify-fn))
    (values live
            (/ (* ticks 1d6) internal-time-units-per-second rounds)
            (/ (float bytes 1d0) rounds))))

(defun close-minimal-collector (unit-name extra-files entries external-domains)
  (let* ((files (mapcar (lambda (p) (asdf:system-relative-pathname :clamsara p))
                        (append *core-files* extra-files)))
         (entry-file (list (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp")))
         (entry-forms (remove-if-not (lambda (form)
                                       (and (eq (first form) 'defun)
                                            (member (second form) entries :test #'eq)))
                                     (read-forms entry-file)))
         (forms (append (read-forms files) entry-forms))
         (t0 (get-internal-real-time))
         (unit (handler-bind ((style-warning #'muffle-warning))
                 (snowgrave:close-source-unit
                  (list :forms forms)
                  :unit-name unit-name
                  :entries entries
                  :universe '(null)
                  :external-operations *external-ops*
                  :external-domains external-domains))))
    (format t "~&Closed ~A (~D classes, ~D forms) in ~,2Fs.~%"
            unit-name
            (count 'defclass forms :key #'first)
            (length forms)
            (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second)))
    (finish-output)
    unit))

(defun run-closed-suite-benchmark (&key (rounds 40) (live 256) (dead 512))
  (format t "~&=== Native CLOS vs Snowgrave BIND-ENTRY Configured (0-selector, 0-byte verified!) ===~%")
  (format t "~&Workload: ~D live + ~D dead chain per pause, ~D pauses~%~%" live dead rounds)

  ;; 1. G1
  (let ((unit (close-minimal-collector
               :clamsara-g1-closed
               '("engine/regions-package.lisp" "engine/regions.lisp"
                 "engine/g1-package.lisp" "engine/g1.lisp")
               '(clamsara.closed-suite:make-g1-case
                 clamsara.closed-suite:refill-g1-case
                 clamsara.closed-suite:run-g1-pause)
               '((clamsara.closed-suite:make-g1-case ())
                 (clamsara.closed-suite:refill-g1-case (clamsara.g1:g1-collector clamsara:vector-roots fixnum fixnum))
                 (clamsara.closed-suite:run-g1-pause (clamsara.g1:g1-collector clamsara:vector-roots))))))
    (multiple-value-bind (nat-g1 nat-roots) (clamsara.closed-suite:make-g1-case)
      (multiple-value-bind (nat-live nat-us nat-b)
          (measure-native-loop
           (lambda () (clamsara.closed-suite:refill-g1-case nat-g1 nat-roots live dead))
           (lambda () (clamsara.closed-suite:run-g1-pause nat-g1 nat-roots))
           (lambda () (clamsara.closed-suite:verify-chain-closed
                       (clamsara:collector-model nat-g1) (aref (clamsara:root-values nat-roots) 0) live #x1000))
           rounds)
        (multiple-value-bind (cls-g1 cls-roots)
            (funcall (snowgrave:unit-function unit 'clamsara.closed-suite:make-g1-case))
          (let ((refill (snowgrave:unit-function unit 'clamsara.closed-suite:refill-g1-case))
                (pause (handler-bind ((style-warning #'muffle-warning))
                         (snowgrave:bind-entry unit 'clamsara.closed-suite:run-g1-pause
                                               (list cls-g1 cls-roots) :roles *g1-roles*))))
            (let ((ticks 0) (bytes 0) (cls-live 0))
              (dotimes (i 3)
                (funcall refill cls-g1 cls-roots live dead)
                (call-with-poisoned-selectors unit (lambda () (funcall pause))))
              #+sbcl (sb-ext:gc :full t)
              (dotimes (r rounds)
                (funcall refill cls-g1 cls-roots live dead)
                (call-with-poisoned-selectors
                 unit
                 (lambda ()
                   (let ((t0 (get-internal-real-time))
                         (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
                     (setf cls-live (funcall pause))
                     (incf ticks (- (get-internal-real-time) t0))
                     (incf bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0))))))
              (assert (= nat-live cls-live))
              (assert (zerop bytes))
              (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                        "G1-YOUNG-PAUSE" cls-live nat-us nat-b cls-us
                        (/ (float bytes 1d0) rounds)
                        (/ nat-us (max 0.001d0 cls-us)))
                (finish-output))))))))

  ;; 2. Iso+G1
  (let ((unit (close-minimal-collector
               :clamsara-iso-closed
               '("engine/regions-package.lisp" "engine/regions.lisp"
                 "engine/g1-package.lisp" "engine/g1.lisp"
                 "engine/iso-package.lisp" "engine/iso.lisp")
               '(clamsara.closed-suite:make-iso-case
                 clamsara.closed-suite:refill-iso-case
                 clamsara.closed-suite:run-iso-pause)
               '((clamsara.closed-suite:make-iso-case ())
                 (clamsara.closed-suite:refill-iso-case (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots fixnum fixnum))
                 (clamsara.closed-suite:run-iso-pause (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots))))))
    (multiple-value-bind (nat-iso nat-actor nat-roots) (clamsara.closed-suite:make-iso-case)
      (multiple-value-bind (nat-live nat-us nat-b)
          (measure-native-loop
           (lambda () (clamsara.closed-suite:refill-iso-case nat-iso nat-actor nat-roots live dead))
           (lambda () (clamsara.closed-suite:run-iso-pause nat-iso nat-actor nat-roots))
           (lambda () (clamsara.closed-suite:verify-chain-closed
                       (clamsara:collector-model nat-iso) (aref (clamsara:root-values nat-roots) 0) live #x1000))
           rounds)
        (multiple-value-bind (cls-iso cls-actor cls-roots)
            (funcall (snowgrave:unit-function unit 'clamsara.closed-suite:make-iso-case))
          (let ((refill (snowgrave:unit-function unit 'clamsara.closed-suite:refill-iso-case))
                (pause (handler-bind ((style-warning #'muffle-warning))
                         (snowgrave:bind-entry unit 'clamsara.closed-suite:run-iso-pause
                                               (list cls-iso cls-actor cls-roots) :roles *iso-roles*))))
            (let ((ticks 0) (bytes 0) (cls-live 0))
              (dotimes (i 3)
                (funcall refill cls-iso cls-actor cls-roots live dead)
                (call-with-poisoned-selectors unit (lambda () (funcall pause))))
              #+sbcl (sb-ext:gc :full t)
              (dotimes (r rounds)
                (funcall refill cls-iso cls-actor cls-roots live dead)
                (call-with-poisoned-selectors
                 unit
                 (lambda ()
                   (let ((t0 (get-internal-real-time))
                         (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
                     (setf cls-live (funcall pause))
                     (incf ticks (- (get-internal-real-time) t0))
                     (incf bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0))))))
              (assert (= nat-live cls-live))
              (assert (zerop bytes))
              (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                        "ISO-G1-LOCAL-PAUSE" cls-live nat-us nat-b cls-us
                        (/ (float bytes 1d0) rounds)
                        (/ nat-us (max 0.001d0 cls-us)))
                (finish-output))))))))

  ;; 3 & 4. Claimore v2 (MGC Peel & OVC Compaction)
  (let ((unit (close-minimal-collector
               :clamsara-claimore-closed
               '("engine/claimore-package.lisp" "engine/claimore.lisp")
               '(clamsara.closed-suite:make-claimore-case
                 clamsara.closed-suite:refill-claimore-case
                 clamsara.closed-suite:run-claimore-mgc-pause
                 clamsara.closed-suite:run-claimore-ovc-pause)
               '((clamsara.closed-suite:make-claimore-case ())
                 (clamsara.closed-suite:refill-claimore-case (clamsara.claimore:claimore-collector clamsara.claimore:claimore-nursery clamsara:vector-roots fixnum fixnum))
                 (clamsara.closed-suite:run-claimore-mgc-pause (clamsara.claimore:claimore-collector clamsara.claimore:claimore-nursery clamsara:vector-roots))
                 (clamsara.closed-suite:run-claimore-ovc-pause (clamsara.claimore:claimore-collector clamsara.claimore:claimore-nursery clamsara:vector-roots))))))
    (dolist (spec '(("CLAIMORE-MGC-PEEL" clamsara.closed-suite:run-claimore-mgc-pause)
                    ("CLAIMORE-OVC-COMPACT" clamsara.closed-suite:run-claimore-ovc-pause)))
      (destructuring-bind (label entry) spec
        (multiple-value-bind (nat-clm nat-nurs nat-roots) (clamsara.closed-suite:make-claimore-case)
          (multiple-value-bind (nat-live nat-us nat-b)
              (measure-native-loop
               (lambda () (clamsara.closed-suite:refill-claimore-case nat-clm nat-nurs nat-roots live dead))
               (lambda () (funcall entry nat-clm nat-nurs nat-roots))
               (lambda () (clamsara.closed-suite:verify-chain-closed
                           (clamsara:collector-model nat-clm) (aref (clamsara:root-values nat-roots) 0) live #x1000))
               rounds)
            (multiple-value-bind (cls-clm cls-nurs cls-roots)
                (funcall (snowgrave:unit-function unit 'clamsara.closed-suite:make-claimore-case))
              (let ((refill (snowgrave:unit-function unit 'clamsara.closed-suite:refill-claimore-case))
                    (pause (handler-bind ((style-warning #'muffle-warning))
                             (snowgrave:bind-entry unit entry
                                                   (list cls-clm cls-nurs cls-roots) :roles *claimore-roles*))))
                (let ((ticks 0) (bytes 0) (cls-live 0))
                  (dotimes (i 3)
                    (funcall refill cls-clm cls-nurs cls-roots live dead)
                    (call-with-poisoned-selectors unit (lambda () (funcall pause))))
                  #+sbcl (sb-ext:gc :full t)
                  (dotimes (r rounds)
                    (funcall refill cls-clm cls-nurs cls-roots live dead)
                    (call-with-poisoned-selectors
                     unit
                     (lambda ()
                       (let ((t0 (get-internal-real-time))
                             (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
                         (setf cls-live (funcall pause))
                         (incf ticks (- (get-internal-real-time) t0))
                         (incf bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0))))))
                  (assert (= nat-live cls-live))
                  (assert (zerop bytes))
                  (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                    (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                            label cls-live nat-us nat-b cls-us
                            (/ (float bytes 1d0) rounds)
                            (/ nat-us (max 0.001d0 cls-us)))
                    (finish-output))))))))))

  (format t "~&~%ALL 4 BIND-ENTRY CONFIGURED PAUSES VERIFIED: 0 SELECTORS REACHED, 0 HOST BYTES CONSED!~%"))

(unless (uiop:getenv "CLAMSARA_BENCH_LIBRARY")
  (run-closed-suite-benchmark :rounds 200))
