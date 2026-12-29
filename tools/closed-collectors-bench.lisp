;;;; Data-Driven Snowgrave BIND-ENTRY Closed Verification & Benchmark Harness
;;;; Closes each collector with ONLY its minimal protocol + flat-memory substrate,
;;;; binds pause + heap verification + mutator fast paths via SNOWGRAVE:BIND-ENTRY
;;;; (including direct &KEY entry specialization!), and verifies EVERY run under
;;;; SNOWGRAVE:CALL-WITH-POISONED-SELECTORS with monotonic ns timing & 0-byte checks.
(require :asdf)
(dolist (sys '(:clamsara/memory-protocol :clamsara :clamsara/raw-metadata
               :clamsara/concurrency :clamsara/memory-sim :clamsara/raw-word-model
               :clamsara/regions :clamsara/g1 :clamsara/iso :clamsara/claimore
               :clamsara/c4 :clamsara/lxr :snowgrave))
  (asdf:load-system sys))

(load (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp"))

(defpackage #:clamsara.closed-bench-driver
  (:use #:cl)
  (:export #:run-closed-suite-benchmark))
(in-package #:clamsara.closed-bench-driver)

(defun monotonic-ns ()
  #+sbcl
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* sec 1000000000) nsec))
  #-sbcl
  (round (* (get-internal-real-time) 1000000000) internal-time-units-per-second))

(defun host-bytes-consed ()
  #+sbcl (sb-ext:get-bytes-consed)
  #-sbcl 0)

(defun read-forms (files)
  (let ((*package* *package*) (*read-eval* nil) (forms nil))
    (dolist (file files (nreverse forms))
      (with-open-file (input file)
        (loop for form = (read input nil input) until (eq form input) do
          (case (and (consp form) (first form))
            (defpackage (unless (find-package (second form)) (eval form)))
            (in-package (setf *package* (find-package (second form))))
            (otherwise (push form forms))))))))

(defparameter *external-ops*
  '(sb-ext:get-bytes-consed
    clamsara.memory-protocol:cas-u64-vector
    clamsara.memory-protocol:memory-fence-primitive))

(defparameter *core-files*
  '("memory/package.lisp" "memory/protocol.lisp" "memory/flat-memory.lisp"
    "strata/protocol-package.lisp" "strata/protocol.lisp" "strata/package.lisp"
    "strata/indexers.lisp" "strata/backings.lisp" "strata/summaries.lisp"
    "engine/package.lisp" "engine/admission.lisp" "engine/requests.lisp"
    "engine/protocol.lisp" "engine/barrier-protocol.lisp" "engine/pending.lisp"
    "engine/forwarding.lisp" "engine/concurrency/conditions.lisp"
    "engine/concurrency/protection.lisp" "engine/concurrency/satb.lisp"
    "engine/concurrency/work-packets.lisp" "engine/concurrency/conditionals.lisp"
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
                                      clamsara.g1::full-mark-visitor clamsara.g1::satb-visitor
                                      clamsara.g1::humongous-pinner clamsara.g1::evac-failed-bits
                                      clamsara.g1::humongous-referenced clamsara.g1::mark-pool
                                      clamsara.g1::mark-termination)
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
            (clamsara.c4:c4-lvb-barrier clamsara.c4::space clamsara.c4::domain clamsara.c4::owner-collector)
            (clamsara.c4:c4-collector clamsara.c4::space clamsara.c4::barrier
                                      clamsara.c4::forwarding clamsara.c4::conditionals
                                      clamsara.c4::participants clamsara.c4::mark-bits
                                      clamsara.c4::relocating-regions clamsara.c4::dead-regions
                                      clamsara.c4::region-live-bytes clamsara.c4::mark-pool
                                      clamsara.c4::mark-termination clamsara.c4::mark-visitor
                                      clamsara.c4::remap-visitor)
            (clamsara.c4::c4-heal-visitor clamsara.c4::collector)
            (clamsara:off-heap-forwarding-table clamsara::model clamsara::indexer clamsara::stratum))))

(defparameter *lxr-roles*
  (append *core-roles*
          '((clamsara.strata:double-buffered-stratum-pair (clamsara.strata::front clamsara.strata::back))
            (clamsara:immix-allocator clamsara::starts-stratum clamsara::lines-stratum
                                      clamsara::live-lines-stratum clamsara::candidates-stratum)
            (clamsara.lxr:lxr-coalescing-barrier clamsara.lxr::space clamsara::collector
                                                 clamsara.lxr::logged-bits clamsara.lxr::satb-buffer
                                                 clamsara.lxr::snapshot-visitor)
            (clamsara.lxr::lxr-snapshot-visitor clamsara.lxr::barrier clamsara.lxr::model)
            (clamsara.lxr:lxr-collector clamsara.lxr::space clamsara.lxr::barrier
                                        clamsara.lxr::conditionals clamsara.lxr::rc-stratum
                                        clamsara.lxr::root-pins clamsara.lxr::mark-bits
                                        clamsara.lxr::trace-pool clamsara.lxr::trace-term
                                        clamsara.lxr::inc-visitor clamsara.lxr::dec-visitor
                                        clamsara.lxr::pin-visitor clamsara.lxr::trace-visitor)
            (clamsara.lxr::lxr-collector-visitor clamsara.lxr::collector))))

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
            (clamsara.claimore:claimore-block clamsara.claimore::space clamsara.claimore::occupied-lines)
            (clamsara.claimore:claimore-metablock clamsara.claimore::space clamsara.claimore::occupied-blocks
                                                  clamsara.claimore::points-to)
            (clamsara.claimore:claimore-superblock clamsara.claimore::space clamsara.claimore::occupied-mbs
                                                   clamsara.claimore::points-to)
            (clamsara.claimore:claimore-barrier clamsara.claimore::space)
            (clamsara.claimore::claimore-scratch clamsara.claimore::peel-init clamsara.claimore::peel-roots
                                                 clamsara.claimore::peel-out clamsara.claimore::peel-scratch
                                                 clamsara.claimore::ovc-pool)
            (clamsara.claimore:claimore-nursery clamsara.claimore::owned-block-roots clamsara.claimore::scratch
                                                clamsara.claimore::edge-builder clamsara.claimore::rc-dec-visitor
                                                clamsara.claimore::root-marker clamsara.claimore::ovc-visitor
                                                clamsara.claimore::ovc-driver)
            (clamsara.claimore:claimore-collector clamsara.claimore::space clamsara.claimore::barrier
                                                  clamsara.claimore::forwarding clamsara.claimore::conditionals
                                                  clamsara.claimore::scratch clamsara.claimore::mark-bits
                                                  clamsara.claimore::mark-pool clamsara.claimore::mark-termination
                                                  clamsara.claimore::evac-failed-bits clamsara.claimore::block-roots
                                                  clamsara.claimore::mb-roots clamsara.claimore::sb-roots
                                                  clamsara.claimore::edge-builder clamsara.claimore::rc-dec-visitor
                                                  clamsara.claimore::root-marker clamsara.claimore::mark-visitor
                                                  clamsara.claimore::ovc-visitor clamsara.claimore::ovc-driver
                                                  clamsara.claimore::remap-fwd clamsara.claimore::remap-visitor)
            (clamsara.claimore::claimore-ovc-visitor clamsara.claimore::family clamsara.claimore::scratch
                                                     clamsara.claimore::nursery)
            (clamsara.claimore::claimore-ovc-driver clamsara.claimore::family clamsara.claimore::scratch
                                                    clamsara.claimore::nursery clamsara.claimore::visitor)
            (clamsara.claimore::claimore-edge-builder clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-rc-dec-visitor clamsara.claimore::space clamsara.claimore::model)
            (clamsara.claimore::claimore-root-marker clamsara.claimore::space clamsara.claimore::model
                                                     clamsara.claimore::family clamsara.claimore::target-nursery
                                                     clamsara.claimore::block-roots clamsara.claimore::mb-roots
                                                     clamsara.claimore::sb-roots)
            (clamsara.claimore::claimore-mark-visitor clamsara.claimore::family)
            (clamsara.claimore::claimore-remap-forwarding clamsara.claimore::model)
            (clamsara.claimore::claimore-remap-visitor clamsara.claimore::family clamsara.claimore::fwd))))

(defparameter *g1-files*
  '("engine/regions-package.lisp" "engine/regions.lisp"
    "engine/g1-package.lisp" "engine/g1/barriers.lisp"
    "engine/g1/evacuation.lisp" "engine/g1/marking.lisp" "engine/g1/full-gc.lisp"))

(defparameter *iso-files*
  (append *g1-files*
          '("engine/iso-package.lisp" "engine/iso/publication.lisp"
            "engine/iso/actor.lisp" "engine/iso/local-gc.lisp" "engine/iso/verify.lisp")))

(defparameter *dlgr-files*
  (append *g1-files*
          '("engine/iso-package.lisp" "engine/iso/publication.lisp"
            "engine/iso/actor.lisp" "engine/iso/local-gc.lisp"
            "engine/iso/dlg-r.lisp" "engine/iso/verify.lisp")))

(defparameter *claimore-files*
  '("engine/claimore-package.lisp" "engine/claimore/geometry.lisp"
    "engine/claimore/space-ops.lisp" "engine/claimore/barriers.lisp"
    "engine/claimore/nursery.lisp" "engine/claimore/mgc.lisp"
    "engine/claimore/ovc.lisp" "engine/claimore/vm-compact.lisp"
    "engine/claimore/collector.lisp"))

(defparameter *c4-files*
  '("engine/regions-package.lisp" "engine/regions.lisp"
    "engine/c4-package.lisp" "engine/c4.lisp"))

(defparameter *lxr-files*
  '("engine/index-set.lisp" "engine/allocators.lisp" "engine/tracing-work.lisp"
    "engine/region-pending.lisp" "engine/mark-sweep.lisp" "engine/immix.lisp"
    "engine/geometry.lisp" "engine/lxr-package.lisp" "engine/lxr.lisp"))

(defparameter *collector-specs*
  `((:unit-name :clamsara-g1-closed
     :files ,*g1-files* :roles *g1-roles*
     :make clamsara.closed-suite:make-g1-case
     :refill clamsara.closed-suite:refill-g1-case
     :verify clamsara.closed-suite:verify-g1-case
     :mutator clamsara.closed-suite:run-g1-mutator
     :entries (clamsara.closed-suite:make-g1-case
               clamsara.closed-suite:refill-g1-case
               clamsara.closed-suite:run-g1-pause
               clamsara.closed-suite:verify-g1-case
               clamsara.closed-suite:run-g1-mutator)
     :domains ((clamsara.closed-suite:make-g1-case ())
               (clamsara.closed-suite:refill-g1-case (clamsara.g1:g1-collector clamsara:vector-roots fixnum fixnum))
               (clamsara.closed-suite:run-g1-pause (clamsara.g1:g1-collector clamsara:vector-roots))
               (clamsara.closed-suite:verify-g1-case (clamsara.g1:g1-collector clamsara:vector-roots fixnum))
               (clamsara.closed-suite:run-g1-mutator (clamsara.g1:g1-collector clamsara:vector-roots)))
     :pauses ((:label "G1-YOUNG+RSET+SATB" :entry clamsara.closed-suite:run-g1-pause :extra nil
               :metric "cards-refined" :live-offset 64)))
    (:unit-name :clamsara-iso-closed
     :files ,*iso-files* :roles *iso-roles*
     :make clamsara.closed-suite:make-iso-case
     :refill clamsara.closed-suite:refill-iso-case
     :verify clamsara.closed-suite:verify-iso-case
     :entries (clamsara.closed-suite:make-iso-case
               clamsara.closed-suite:refill-iso-case
               clamsara.closed-suite:run-iso-pause
               clamsara.closed-suite:verify-iso-case)
     :domains ((clamsara.closed-suite:make-iso-case ())
               (clamsara.closed-suite:refill-iso-case (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots fixnum fixnum))
               (clamsara.closed-suite:run-iso-pause (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots))
               (clamsara.closed-suite:verify-iso-case (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots fixnum)))
     :pauses ((:label "ISO-G1-LOCAL-PAUSE" :entry clamsara.closed-suite:run-iso-pause :extra nil
               :metric "actor-scoped" :live-offset 0)))
    (:unit-name :clamsara-dlgr-closed
     :files ,*dlgr-files* :roles *dlgr-roles*
     :make clamsara.closed-suite:make-dlgr-case
     :refill clamsara.closed-suite:refill-dlgr-case
     :verify clamsara.closed-suite:verify-dlgr-case
     :entries (clamsara.closed-suite:make-dlgr-case
               clamsara.closed-suite:refill-dlgr-case
               clamsara.closed-suite:run-dlgr-pause
               clamsara.closed-suite:verify-dlgr-case)
     :domains ((clamsara.closed-suite:make-dlgr-case ())
               (clamsara.closed-suite:refill-dlgr-case (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots fixnum fixnum))
               (clamsara.closed-suite:run-dlgr-pause (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots))
               (clamsara.closed-suite:verify-dlgr-case (clamsara.iso:iso-g1-collector clamsara.iso:iso-actor clamsara:vector-roots fixnum)))
     :pauses ((:label "ISO-DLGR-PUB+RB" :entry clamsara.closed-suite:run-dlgr-pause :extra nil
               :metric "pub-roots" :live-offset 1)))
    (:unit-name :clamsara-claimore-closed
     :files ,*claimore-files* :roles *claimore-roles*
     :make clamsara.closed-suite:make-claimore-case
     :refill clamsara.closed-suite:refill-claimore-case
     :verify clamsara.closed-suite:verify-claimore-case
     :entries (clamsara.closed-suite:make-claimore-case
               clamsara.closed-suite:refill-claimore-case
               clamsara.closed-suite:run-claimore-pause
               clamsara.closed-suite:verify-claimore-case)
     :domains ((clamsara.closed-suite:make-claimore-case ())
               (clamsara.closed-suite:refill-claimore-case (clamsara.claimore:claimore-collector clamsara.claimore:claimore-nursery clamsara:vector-roots fixnum fixnum))
               (clamsara.closed-suite:run-claimore-pause (clamsara.claimore:claimore-collector clamsara.claimore:claimore-nursery clamsara:vector-roots))
               (clamsara.closed-suite:verify-claimore-case (clamsara.claimore:claimore-collector clamsara.claimore:claimore-nursery clamsara:vector-roots fixnum)))
     :pauses ((:label "CLAIMORE-MGC-PEEL" :entry clamsara.closed-suite:run-claimore-pause :extra (:mode :mgc)
               :metric "blocks-freed" :live-offset 0)
              (:label "CLAIMORE-OVC-COMPACT" :entry clamsara.closed-suite:run-claimore-pause :extra (:mode :ovc)
               :metric "blocks-freed" :live-offset 0)))
    (:unit-name :clamsara-c4-closed
     :files ,*c4-files* :roles *c4-roles*
     :make clamsara.closed-suite:make-c4-case
     :refill clamsara.closed-suite:refill-c4-case
     :verify clamsara.closed-suite:verify-c4-case
     :entries (clamsara.closed-suite:make-c4-case
               clamsara.closed-suite:refill-c4-case
               clamsara.closed-suite:run-c4-pause
               clamsara.closed-suite:verify-c4-case)
     :domains ((clamsara.closed-suite:make-c4-case ())
               (clamsara.closed-suite:refill-c4-case (clamsara.c4:c4-collector clamsara:vector-roots fixnum fixnum))
               (clamsara.closed-suite:run-c4-pause (clamsara.c4:c4-collector clamsara:vector-roots))
               (clamsara.closed-suite:verify-c4-case (clamsara.c4:c4-collector clamsara:vector-roots fixnum)))
     :pauses ((:label "C4-CYCLE+LVB-HEAL" :entry clamsara.closed-suite:run-c4-pause :extra nil
               :metric "lvb-heals" :live-offset 0)))
    (:unit-name :clamsara-lxr-closed
     :files ,*lxr-files* :roles *lxr-roles*
     :make clamsara.closed-suite:make-lxr-case
     :refill clamsara.closed-suite:refill-lxr-case
     :verify clamsara.closed-suite:verify-lxr-case
     :mutator clamsara.closed-suite:run-lxr-mutator
     :entries (clamsara.closed-suite:make-lxr-case
               clamsara.closed-suite:refill-lxr-case
               clamsara.closed-suite:run-lxr-pause
               clamsara.closed-suite:verify-lxr-case
               clamsara.closed-suite:run-lxr-mutator)
     :domains ((clamsara.closed-suite:make-lxr-case ())
               (clamsara.closed-suite:refill-lxr-case (clamsara.lxr:lxr-collector clamsara:vector-roots fixnum fixnum))
               (clamsara.closed-suite:run-lxr-pause (clamsara.lxr:lxr-collector clamsara:vector-roots))
               (clamsara.closed-suite:verify-lxr-case (clamsara.lxr:lxr-collector clamsara:vector-roots fixnum))
               (clamsara.closed-suite:run-lxr-mutator (clamsara.lxr:lxr-collector clamsara:vector-roots)))
     :pauses ((:label "LXR-RC-PAUSE" :entry clamsara.closed-suite:run-lxr-pause :extra (:mode :rc)
               :metric "acyclic-freed" :live-offset 128)
              (:label "LXR-CYCLE-TRACE" :entry clamsara.closed-suite:run-lxr-pause :extra (:mode :trace)
               :metric "cycles-freed" :live-offset 0)))))

(defun close-minimal-collector (spec)
  (let* ((unit-name (getf spec :unit-name))
         (entries (getf spec :entries))
         (files (mapcar (lambda (p) (asdf:system-relative-pathname :clamsara p))
                        (append *core-files* (getf spec :files))))
         (entry-file (list (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp")))
         (needed (append entries '(clamsara.closed-suite:verify-chain-closed
                                   clamsara.closed-suite::link-raw-node)))
         (entry-forms (remove-if-not
                       (lambda (form)
                         (or (member (first form) '(defconstant defmacro) :test #'eq)
                             (and (eq (first form) 'defun)
                                  (member (second form) needed :test #'eq))))
                       (read-forms entry-file)))
         (forms (append (read-forms files) entry-forms))
         (t0 (monotonic-ns))
         (unit (handler-bind ((style-warning #'muffle-warning))
                 (snowgrave:close-source-unit
                  (list :forms forms)
                  :unit-name unit-name
                  :entries entries
                  :universe '(null)
                  :external-operations *external-ops*
                  :external-domains (getf spec :domains)))))
    (format t "~&Closed ~A (~D classes, ~D forms, ~D selectors) in ~,2Fs.~%"
            unit-name
            (count 'defclass forms :key #'first)
            (length forms)
            (length (snowgrave:unit-selector-names unit))
            (/ (- (monotonic-ns) t0) 1d9))
    (finish-output)
    unit))

(defun measure-loop (refill-fn pause-fn verify-fn rounds &key unit require-zero-bytes)
  (flet ((call-checked (fn)
           (if unit (snowgrave:call-with-poisoned-selectors unit fn) (funcall fn))))
    (dotimes (i 3)
      (funcall refill-fn)
      (call-checked (lambda () (funcall pause-fn) (funcall verify-fn))))
    #+sbcl (sb-ext:gc :full t)
    (let ((ns 0) (bytes 0) (live 0) (metric 0))
      (dotimes (r rounds)
        (funcall refill-fn)
        (call-checked
         (lambda ()
           (let ((t0 (monotonic-ns)) (b0 (host-bytes-consed)))
             (multiple-value-bind (lv mt) (funcall pause-fn)
               (incf ns (- (monotonic-ns) t0))
               (incf bytes (- (host-bytes-consed) b0))
               (setf live lv metric mt)))
           (funcall verify-fn))))
      (when require-zero-bytes (assert (zerop bytes)))
      (values live metric (/ ns 1000d0 rounds) (/ (float bytes 1d0) rounds)))))

(defun verify-closed-mutator (unit spec roles live dead)
  (let ((mut-entry (getf spec :mutator)))
    (when mut-entry
      (let* ((cls-args (multiple-value-list (funcall (snowgrave:unit-function unit (getf spec :make)))))
             (refill (snowgrave:unit-function unit (getf spec :refill)))
             (mut-fn (handler-bind ((style-warning #'muffle-warning))
                       (snowgrave:bind-entry unit mut-entry (append cls-args '(:count 64)) :roles roles))))
        (apply refill (append cls-args (list live dead)))
        (snowgrave:call-with-poisoned-selectors
         unit
         (lambda ()
           (funcall mut-fn)
           #+sbcl (sb-ext:gc :full t)
           ;; Discard SBCL's one-time post-GC TLAB charge, then require strict 0 bytes.
           (funcall mut-fn)
           (let ((t0 (monotonic-ns)) (b0 (host-bytes-consed)) (n 0))
             (setf n (funcall mut-fn))
             (let ((ns (- (monotonic-ns) t0)) (bytes (- (host-bytes-consed) b0)))
               (assert (= n 64))
               (assert (zerop bytes))
               (format t "~&~22A  alloc=~3D  bind-entry=~6,2F us (0.0 B)  [0-selector mutator fast path!]~%"
                       (symbol-name mut-entry) n (/ ns 1000d0))
               (finish-output)))))))))

(defun run-collector-spec (spec rounds live dead)
  (let ((unit (close-minimal-collector spec))
        (roles (symbol-value (getf spec :roles))))
    (dolist (pause-spec (getf spec :pauses))
      (let* ((label (getf pause-spec :label))
             (entry (getf pause-spec :entry))
             (extra (getf pause-spec :extra))
             (metric-name (getf pause-spec :metric))
             (expected-live (+ live (getf pause-spec :live-offset)))
             (nat-args (multiple-value-list (funcall (getf spec :make))))
             (cls-args (multiple-value-list (funcall (snowgrave:unit-function unit (getf spec :make)))))
             (cls-refill (snowgrave:unit-function unit (getf spec :refill)))
             (cls-pause (handler-bind ((style-warning #'muffle-warning))
                          (snowgrave:bind-entry unit entry (append cls-args extra) :roles roles)))
             (cls-verify (handler-bind ((style-warning #'muffle-warning))
                           (snowgrave:bind-entry unit (getf spec :verify) (append cls-args (list live)) :roles roles))))
        (multiple-value-bind (nat-live nat-metric nat-us nat-b)
            (measure-loop (lambda () (apply (getf spec :refill) (append nat-args (list live dead))))
                          (lambda () (apply entry (append nat-args extra)))
                          (lambda () (apply (getf spec :verify) (append nat-args (list live))))
                          rounds)
          (multiple-value-bind (cls-live cls-metric cls-us cls-b)
              (measure-loop (lambda () (apply cls-refill (append cls-args (list live dead))))
                            cls-pause cls-verify rounds
                            :unit unit :require-zero-bytes t)
            (assert (= nat-live cls-live expected-live))
            (assert (plusp cls-metric))
            (format t "~&~22A  live=~3D  ~A=~4D  native=~7,2F us (~5,1F B)  bind-entry=~7,2F us (~3,1F B)  speedup=~5,2Fx~%"
                    label cls-live metric-name cls-metric nat-us nat-b cls-us cls-b
                    (/ nat-us (max 0.001d0 cls-us)))
            (finish-output)))))
    (verify-closed-mutator unit spec roles live dead)))

(defun run-closed-suite-benchmark (&key (rounds 40) (live 256) (dead 512))
  (setf *print-circle* t *print-level* 4 *print-length* 8)
  (format t "~&=== Native CLOS vs Snowgrave BIND-ENTRY (0-selector, 0-byte, Closed Heap Verified!) ===~%")
  (format t "~&Workload: ~D live + ~D dead (+ old anchors / multi-block / DLG-r pub / C4 LVB / LXR cycles), ~D rounds~%~%"
          live dead rounds)
  (dolist (spec *collector-specs*)
    (run-collector-spec spec rounds live dead))
  (format t "~&~%ALL 8 CLOSED PAUSES + CLOSED HEAP VERIFIERS + MUTATOR FAST PATHS VERIFIED: 0 SELECTORS, 0 HOST BYTES!~%"))

(unless (uiop:getenv "CLAMSARA_BENCH_LIBRARY")
  (run-closed-suite-benchmark :rounds 50))
