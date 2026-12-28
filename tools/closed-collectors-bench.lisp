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
               :clamsara/c4 :clamsara/lxr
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
    "engine/concurrency/conditions.lisp"
    "engine/concurrency/protection.lisp"
    "engine/concurrency/satb.lisp"
    "engine/concurrency/work-packets.lisp"
    "engine/concurrency/conditionals.lisp"
    "examples/raw-word-model.lisp"))

(defparameter *core-roles*
  '((clamsara:collector clamsara::domain)
    (clamsara:precise-collector clamsara::model)
    (clamsara:allocator clamsara::model clamsara::requests)
    (clamsara:object-model clamsara::domain)
    (clamsara:remembering-model clamsara::cards clamsara::read-barrier)
    (clamsara:write-barrier clamsara::allocator)
    (clamsara:in-header-forwarding clamsara::model)
    (clamsara.concurrency:termination-coordinator clamsara.concurrency::pool)
    (clamsara.raw-word-model:raw-word-model clamsara.raw-word-model::space)))

(defparameter *region-roles*
  '((clamsara.strata:double-buffered-stratum-pair (clamsara.strata::front clamsara.strata::back))
    (clamsara.strata:two-tier-rset-stratum clamsara.strata::coarse)
    (clamsara.regions:heap-region clamsara.regions::starts clamsara.regions::public-bits
                                  clamsara.regions::rset)
    (clamsara.regions:region-space clamsara.regions::regions
                                   clamsara.regions::region-indexer clamsara.regions::card-indexer
                                   clamsara.regions::grain-indexer clamsara.regions::in-free-stack
                                   clamsara.regions::mark-pair)))

(defparameter *g1-roles*
  (append *core-roles* *region-roles*
          '((clamsara.g1:g1-barrier clamsara.g1::space clamsara.g1::dirty-cards
                                    clamsara.g1::satb-buffer clamsara.g1::rset-builder
                                    clamsara.g1::owner-collector)
            (clamsara.g1:g1-collector clamsara.g1::space clamsara.g1::barrier
                                      clamsara.g1::forwarding clamsara.g1::conditionals
                                      clamsara.g1::rset-builder clamsara.g1::mark-visitor
                                      clamsara.g1::satb-visitor clamsara.g1::humongous-pinner
                                      clamsara.g1::evac-failed-bits clamsara.g1::humongous-referenced
                                      clamsara.g1::mark-pool clamsara.g1::mark-termination)
            (clamsara.g1::g1-rset-builder clamsara.g1::rspace clamsara.g1::model)
            (clamsara.g1::g1-mark-visitor clamsara.g1::family)
            (clamsara.g1::g1-satb-visitor clamsara.g1::family)
            (clamsara.g1::g1-humongous-pin-visitor clamsara.g1::rspace clamsara.g1::href))))

(defparameter *iso-roles*
  (append *g1-roles*
          '((clamsara.iso::iso-publish-support clamsara.iso::publish-visitor)
            (clamsara.iso::iso-publish-visitor clamsara.iso::rspace clamsara.iso::model
                                               clamsara.iso::barrier)
            (clamsara.iso::iso-local-gc-visitor clamsara.iso::family clamsara.iso::actor)
            (clamsara.iso:iso-actor clamsara.iso::local-visitor clamsara.iso::evac-failed-bits)
            (clamsara.iso:iso-g1-collector clamsara.iso::dlg-verifier clamsara.iso::dlg-r-roots))))

(defparameter *dlgr-roles*
  (append *iso-roles*
          '((clamsara.iso:dlg-r-published-roots clamsara.iso::active)
            (clamsara.iso:dlg-r-write-barrier clamsara.iso::space clamsara.iso::published-roots)
            (clamsara.iso:dlg-r-read-barrier clamsara.iso::space clamsara.iso::published-roots
                                             clamsara.iso::child-visitor)
            (clamsara.iso::dlg-r-child-guard-visitor clamsara.iso::rspace clamsara.iso::model
                                                     clamsara.iso::table))))

(defparameter *c4-roles*
  (append *core-roles* *region-roles*
          '((clamsara:read-barrier clamsara::allocator)
            (clamsara.c4:c4-lvb-barrier clamsara.c4::space clamsara.c4::owner-collector)
            (clamsara.c4:c4-collector clamsara.c4::space clamsara.c4::barrier
                                      clamsara.c4::forwarding clamsara.c4::conditionals
                                      clamsara.c4::participants
                                      clamsara.c4::mark-bits clamsara.c4::relocating-regions
                                      clamsara.c4::dead-regions clamsara.c4::region-live-bytes
                                      clamsara.c4::mark-pool clamsara.c4::mark-termination
                                      clamsara.c4::mark-visitor clamsara.c4::remap-visitor)
            (clamsara.c4::c4-mark-visitor clamsara.c4::collector)
            (clamsara.c4::c4-remap-visitor clamsara.c4::collector)
            (clamsara:off-heap-forwarding-table clamsara::model clamsara::indexer clamsara::stratum))))

(defparameter *lxr-roles*
  (append *core-roles*
          '((clamsara.strata:double-buffered-stratum-pair (clamsara.strata::front clamsara.strata::back))
            (clamsara:immix-allocator clamsara::starts-stratum clamsara::lines-stratum
                                      clamsara::live-lines-stratum clamsara::candidates-stratum)
            (clamsara.lxr:lxr-coalescing-barrier clamsara.lxr::space clamsara.lxr::logged-bits
                                                 clamsara.lxr::snapshot-visitor)
            (clamsara.lxr::lxr-snapshot-visitor clamsara.lxr::barrier clamsara.lxr::model)
            (clamsara.lxr:lxr-collector clamsara.lxr::space clamsara.lxr::barrier
                                        clamsara.lxr::conditionals clamsara.lxr::rc-stratum
                                        clamsara.lxr::root-pins clamsara.lxr::mark-bits
                                        clamsara.lxr::trace-pool clamsara.lxr::trace-term
                                        clamsara.lxr::inc-visitor clamsara.lxr::dec-visitor
                                        clamsara.lxr::pin-visitor clamsara.lxr::trace-visitor)
            (clamsara.lxr::lxr-inc-visitor clamsara.lxr::collector)
            (clamsara.lxr::lxr-dec-visitor clamsara.lxr::collector)
            (clamsara.lxr::lxr-root-pin-visitor clamsara.lxr::collector)
            (clamsara.lxr::lxr-trace-visitor clamsara.lxr::collector))))

(defparameter *claimore-roles*
  (append *core-roles*
          '((clamsara.strata:versioned-seal-stratum clamsara.strata::dirty clamsara.strata::seal)
            (clamsara.claimore:claimore-space clamsara.claimore::block-indexer
                                              clamsara.claimore::grain-indexer
                                              clamsara.claimore::starts
                                              clamsara.claimore::block-rc
                                              clamsara.claimore::block-cross-mb-out
                                              clamsara.claimore::block-cross-sb-out
                                              clamsara.claimore::sb-rc
                                              clamsara.claimore::seals
                                              clamsara.claimore::pte-dirty
                                              clamsara.claimore::block-flags
                                              clamsara.claimore::mb-dirty
                                              clamsara.claimore::in-free-stack)
            (clamsara.claimore:claimore-block clamsara.claimore::space
                                              clamsara.claimore::occupied-lines)
            (clamsara.claimore:claimore-metablock clamsara.claimore::space
                                                  clamsara.claimore::occupied-blocks
                                                  clamsara.claimore::points-to)
            (clamsara.claimore:claimore-superblock clamsara.claimore::space
                                                   clamsara.claimore::occupied-mbs
                                                   clamsara.claimore::points-to)
            (clamsara.claimore:claimore-barrier clamsara.claimore::space)
            (clamsara.claimore::claimore-scratch clamsara.claimore::peel-init
                                                 clamsara.claimore::peel-roots
                                                 clamsara.claimore::peel-out
                                                 clamsara.claimore::peel-scratch
                                                 clamsara.claimore::ovc-pool)
            (clamsara.claimore:claimore-nursery clamsara.claimore::owned-block-roots
                                                clamsara.claimore::scratch
                                                clamsara.claimore::edge-builder
                                                clamsara.claimore::rc-dec-visitor
                                                clamsara.claimore::root-marker
                                                clamsara.claimore::ovc-visitor
                                                clamsara.claimore::ovc-driver)
            (clamsara.claimore:claimore-collector clamsara.claimore::space clamsara.claimore::barrier
                                                  clamsara.claimore::forwarding
                                                  clamsara.claimore::conditionals
                                                  clamsara.claimore::scratch
                                                  clamsara.claimore::mark-bits
                                                  clamsara.claimore::mark-pool
                                                  clamsara.claimore::mark-termination
                                                  clamsara.claimore::evac-failed-bits
                                                  clamsara.claimore::block-roots
                                                  clamsara.claimore::mb-roots
                                                  clamsara.claimore::sb-roots
                                                  clamsara.claimore::edge-builder
                                                  clamsara.claimore::rc-dec-visitor
                                                  clamsara.claimore::root-marker
                                                  clamsara.claimore::mark-visitor
                                                  clamsara.claimore::ovc-visitor
                                                  clamsara.claimore::ovc-driver
                                                  clamsara.claimore::remap-fwd
                                                  clamsara.claimore::remap-visitor)
            (clamsara.claimore::claimore-ovc-visitor clamsara.claimore::family clamsara.claimore::scratch clamsara.claimore::nursery)
            (clamsara.claimore::claimore-ovc-driver clamsara.claimore::family clamsara.claimore::scratch clamsara.claimore::nursery clamsara.claimore::visitor)
            (clamsara.claimore::claimore-edge-builder clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-rc-dec-visitor clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-root-marker clamsara.claimore::space clamsara.claimore::model
                                                     clamsara.claimore::family
                                                     clamsara.claimore::target-nursery
                                                     clamsara.claimore::block-roots
                                                     clamsara.claimore::mb-roots
                                                     clamsara.claimore::sb-roots)
            (clamsara.claimore::claimore-mark-visitor clamsara.claimore::family)
            (clamsara.claimore::claimore-remap-forwarding clamsara.claimore::model)
            (clamsara.claimore::claimore-remap-visitor clamsara.claimore::family clamsara.claimore::fwd))))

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
  (setf *print-circle* t *print-level* 4 *print-length* 8)
  (format t "~&=== Native CLOS vs Snowgrave BIND-ENTRY Configured (0-selector, 0-byte verified!) ===~%")
  (format t "~&Workload: ~D live + ~D dead chain per pause, ~D pauses~%~%" live dead rounds)

  ;; 1. G1
  (let ((unit (close-minimal-collector
               :clamsara-g1-closed
               '("engine/regions-package.lisp" "engine/regions.lisp"
                 "engine/g1-package.lisp" "engine/g1/barriers.lisp"
                 "engine/g1/evacuation.lisp" "engine/g1/marking.lisp"
                 "engine/g1/full-gc.lisp")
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
              (assert (= nat-live cls-live live))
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
                 "engine/g1-package.lisp" "engine/g1/barriers.lisp"
                 "engine/g1/evacuation.lisp" "engine/g1/marking.lisp"
                 "engine/g1/full-gc.lisp"
                 "engine/iso-package.lisp" "engine/iso/publication.lisp"
                 "engine/iso/actor.lisp" "engine/iso/local-gc.lisp"
                 "engine/iso/verify.lisp")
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
              (assert (= nat-live cls-live live))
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
               '("engine/claimore-package.lisp"
                 "engine/claimore/geometry.lisp"
                 "engine/claimore/space-ops.lisp"
                 "engine/claimore/barriers.lisp"
                 "engine/claimore/nursery.lisp"
                 "engine/claimore/mgc.lisp"
                 "engine/claimore/ovc.lisp"
                 "engine/claimore/vm-compact.lisp"
                 "engine/claimore/collector.lisp")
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
                  (assert (= nat-live cls-live live))
                  (assert (zerop bytes))
                  (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                    (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                            label cls-live nat-us nat-b cls-us
                            (/ (float bytes 1d0) rounds)
                            (/ nat-us (max 0.001d0 cls-us)))
                    (finish-output))))))))))

  ;; 5. Iso + DLG-r
  (let ((unit (close-minimal-collector
               :clamsara-dlgr-closed
               '("engine/regions-package.lisp" "engine/regions.lisp"
                 "engine/g1-package.lisp" "engine/g1/barriers.lisp"
                 "engine/g1/evacuation.lisp" "engine/g1/marking.lisp"
                 "engine/g1/full-gc.lisp"
                 "engine/iso-package.lisp" "engine/iso/publication.lisp"
                 "engine/iso/actor.lisp" "engine/iso/local-gc.lisp"
                 "engine/iso/dlg-r.lisp" "engine/iso/verify.lisp")
               '(clamsara.closed-suite:make-dlgr-case
                 clamsara.closed-suite:refill-dlgr-case
                 clamsara.closed-suite:run-dlgr-pause)
               '((clamsara.closed-suite:make-dlgr-case ())
                 (clamsara.closed-suite:refill-dlgr-case (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots fixnum fixnum))
                 (clamsara.closed-suite:run-dlgr-pause (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots))))))
    (multiple-value-bind (nat-iso nat-actor nat-roots) (clamsara.closed-suite:make-dlgr-case)
      (multiple-value-bind (nat-live nat-us nat-b)
          (measure-native-loop
           (lambda () (clamsara.closed-suite:refill-dlgr-case nat-iso nat-actor nat-roots live dead))
           (lambda () (clamsara.closed-suite:run-dlgr-pause nat-iso nat-actor nat-roots))
           (lambda () (clamsara.closed-suite:verify-chain-closed
                       (clamsara:collector-model nat-iso) (aref (clamsara:root-values nat-roots) 0) live #x1000))
           rounds)
        (multiple-value-bind (cls-iso cls-actor cls-roots)
            (funcall (snowgrave:unit-function unit 'clamsara.closed-suite:make-dlgr-case))
          (let ((refill (snowgrave:unit-function unit 'clamsara.closed-suite:refill-dlgr-case))
                (pause (handler-bind ((style-warning #'muffle-warning))
                         (snowgrave:bind-entry unit 'clamsara.closed-suite:run-dlgr-pause
                                               (list cls-iso cls-actor cls-roots) :roles *dlgr-roles*))))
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
              (assert (= nat-live cls-live live))
              (assert (zerop bytes))
              (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                        "ISO-DLGR-LOCAL-PAUSE" cls-live nat-us nat-b cls-us
                        (/ (float bytes 1d0) rounds)
                        (/ nat-us (max 0.001d0 cls-us)))
                (finish-output))))))))

  ;; 6. C4 (Concurrent Marking + Concurrent Relocating + Epoch Grace)
  (let ((unit (close-minimal-collector
               :clamsara-c4-closed
               '("engine/regions-package.lisp" "engine/regions.lisp"
                 "engine/c4-package.lisp" "engine/c4.lisp")
               '(clamsara.closed-suite:make-c4-case
                 clamsara.closed-suite:refill-c4-case
                 clamsara.closed-suite:run-c4-pause)
               '((clamsara.closed-suite:make-c4-case ())
                 (clamsara.closed-suite:refill-c4-case (clamsara.c4:c4-collector clamsara:vector-roots fixnum fixnum))
                 (clamsara.closed-suite:run-c4-pause (clamsara.c4:c4-collector clamsara:vector-roots))))))
    (multiple-value-bind (nat-c4 nat-roots) (clamsara.closed-suite:make-c4-case)
      (multiple-value-bind (nat-live nat-us nat-b)
          (measure-native-loop
           (lambda () (clamsara.closed-suite:refill-c4-case nat-c4 nat-roots live dead))
           (lambda () (clamsara.closed-suite:run-c4-pause nat-c4 nat-roots))
           (lambda () (clamsara.closed-suite:verify-chain-closed
                       (clamsara:collector-model nat-c4) (aref (clamsara:root-values nat-roots) 0) live #x1000))
           rounds)
        (multiple-value-bind (cls-c4 cls-roots)
            (funcall (snowgrave:unit-function unit 'clamsara.closed-suite:make-c4-case))
          (let ((refill (snowgrave:unit-function unit 'clamsara.closed-suite:refill-c4-case))
                (pause (handler-bind ((style-warning #'muffle-warning))
                         (snowgrave:bind-entry unit 'clamsara.closed-suite:run-c4-pause
                                               (list cls-c4 cls-roots) :roles *c4-roles*))))
            (let ((ticks 0) (bytes 0) (cls-live 0))
              (dotimes (i 3)
                (funcall refill cls-c4 cls-roots live dead)
                (call-with-poisoned-selectors unit (lambda () (funcall pause))))
              #+sbcl (sb-ext:gc :full t)
              (dotimes (r rounds)
                (funcall refill cls-c4 cls-roots live dead)
                (call-with-poisoned-selectors
                 unit
                 (lambda ()
                   (let ((t0 (get-internal-real-time))
                         (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
                     (setf cls-live (funcall pause))
                     (incf ticks (- (get-internal-real-time) t0))
                     (incf bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0))))))
              (assert (= nat-live cls-live live))
              (assert (zerop bytes))
              (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                        "C4-FULL-CYCLE" cls-live nat-us nat-b cls-us
                        (/ (float bytes 1d0) rounds)
                        (/ nat-us (max 0.001d0 cls-us)))
                (finish-output))))))))

  ;; 7 & 8. LXR (Coalescing 2-Bit RC Pause + SATB Backup Cycle Trace)
  (let ((unit (close-minimal-collector
               :clamsara-lxr-closed
               '("engine/index-set.lisp" "engine/allocators.lisp"
                 "engine/tracing-work.lisp" "engine/region-pending.lisp"
                 "engine/mark-sweep.lisp" "engine/immix.lisp" "engine/geometry.lisp"
                 "engine/lxr-package.lisp" "engine/lxr.lisp")
               '(clamsara.closed-suite:make-lxr-case
                 clamsara.closed-suite:refill-lxr-case
                 clamsara.closed-suite:run-lxr-rc-pause
                 clamsara.closed-suite:run-lxr-trace-pause)
               '((clamsara.closed-suite:make-lxr-case ())
                 (clamsara.closed-suite:refill-lxr-case (clamsara.lxr:lxr-collector clamsara:vector-roots fixnum fixnum))
                 (clamsara.closed-suite:run-lxr-rc-pause (clamsara.lxr:lxr-collector clamsara:vector-roots))
                 (clamsara.closed-suite:run-lxr-trace-pause (clamsara.lxr:lxr-collector clamsara:vector-roots))))))
    (dolist (spec '(("LXR-RC-PAUSE" clamsara.closed-suite:run-lxr-rc-pause)
                    ("LXR-BACKUP-TRACE" clamsara.closed-suite:run-lxr-trace-pause)))
      (destructuring-bind (label entry) spec
        (multiple-value-bind (nat-lxr nat-roots) (clamsara.closed-suite:make-lxr-case)
          (multiple-value-bind (nat-live nat-us nat-b)
              (measure-native-loop
               (lambda () (clamsara.closed-suite:refill-lxr-case nat-lxr nat-roots live dead))
               (lambda () (funcall entry nat-lxr nat-roots))
               (lambda () (clamsara.closed-suite:verify-chain-closed
                           (clamsara:collector-model nat-lxr) (aref (clamsara:root-values nat-roots) 0) live #x1000))
               rounds)
            (multiple-value-bind (cls-lxr cls-roots)
                (funcall (snowgrave:unit-function unit 'clamsara.closed-suite:make-lxr-case))
              (let ((refill (snowgrave:unit-function unit 'clamsara.closed-suite:refill-lxr-case))
                    (pause (handler-bind ((style-warning #'muffle-warning))
                             (snowgrave:bind-entry unit entry
                                                   (list cls-lxr cls-roots) :roles *lxr-roles*))))
                (let ((ticks 0) (bytes 0) (cls-live 0))
                  (dotimes (i 3)
                    (funcall refill cls-lxr cls-roots live dead)
                    (call-with-poisoned-selectors unit (lambda () (funcall pause))))
                  #+sbcl (sb-ext:gc :full t)
                  (dotimes (r rounds)
                    (funcall refill cls-lxr cls-roots live dead)
                    (call-with-poisoned-selectors
                     unit
                     (lambda ()
                       (let ((t0 (get-internal-real-time))
                             (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
                         (setf cls-live (funcall pause))
                         (incf ticks (- (get-internal-real-time) t0))
                         (incf bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0))))))
                  (assert (= nat-live cls-live live))
                  (assert (zerop bytes))
                  (let ((cls-us (/ (* ticks 1d6) internal-time-units-per-second rounds)))
                    (format t "~&~22A  live=~3D  native=~6,2F us (~,1F B)  bind-entry=~6,2F us (~,1F B)  speedup=~,2Fx~%"
                            label cls-live nat-us nat-b cls-us
                            (/ (float bytes 1d0) rounds)
                            (/ nat-us (max 0.001d0 cls-us)))
                    (finish-output))))))))))

  (format t "~&~%ALL 8 BIND-ENTRY CONFIGURED PAUSES VERIFIED: 0 SELECTORS REACHED, 0 HOST BYTES CONSED!~%"))

(unless (uiop:getenv "CLAMSARA_BENCH_LIBRARY")
  (run-closed-suite-benchmark :rounds 200))
