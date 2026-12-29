;;; Data-driven Snowgrave closed-unit verification & nanosecond benchmark for
;;; all 7 modern Clamsara v21 composable collectors (G1, Iso+G1, Iso+DLG-r,
;;; Real Claimore v21, Claimore+DLG-r, C4, LXR).
;;; Uses ONLY public Snowgrave APIs (zero internal Snowgrave pokes), poisons ALL
;;; closed selectors, verifies 0.0 B host consing and closed heap integrity.
(require :asdf)
(dolist (sys '(:snowgrave :clamsara/memory-sim :clamsara/raw-word-model
               :clamsara/g1 :clamsara/iso :clamsara/claimore
               :clamsara/c4 :clamsara/lxr))
  (handler-bind ((style-warning #'muffle-warning))
    (asdf:load-system sys)))

(load (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp"))

(defpackage #:clamsara.closed-collectors-bench
  (:use #:cl))
(in-package #:clamsara.closed-collectors-bench)

(declaim (inline now-ns))
(defun now-ns ()
  #+sbcl
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (the fixnum (+ (the fixnum (* (the fixnum sec) 1000000000))
                   (the fixnum nsec))))
  #-sbcl
  (* (get-internal-real-time)
     (floor 1000000000 internal-time-units-per-second)))

(defun host-bytes-consed ()
  #+sbcl (sb-ext:get-bytes-consed)
  #+ccl (ccl::total-bytes-allocated)
  #-(or sbcl ccl) 0)

(defun read-forms-from-files (files)
  (let ((*package* (find-package :cl-user)) (*read-eval* nil) (forms nil))
    (dolist (file files)
      (with-open-file (in file)
        (loop for form = (read in nil in) until (eq form in) do
          (case (and (consp form) (first form))
            (defpackage (unless (find-package (second form)) (eval form)))
            (in-package (setf *package* (find-package (second form))))
            (otherwise (push form forms))))))
    (nreverse forms)))

(defparameter *v21-runtime-files*
  (mapcar (lambda (p) (asdf:system-relative-pathname :clamsara p))
          '("memory/protocol.lisp" "memory/flat-memory.lisp"
            "strata/protocol.lisp" "strata/indexers.lisp" "strata/backings.lisp" "strata/summaries.lisp"
            "engine/admission.lisp" "engine/requests.lisp" "engine/protocol.lisp"
            "engine/barrier-protocol.lisp" "engine/allocators.lisp" "engine/pending.lisp"
            "engine/tracing-work.lisp" "engine/marks.lisp" "engine/spaces.lisp"
            "engine/immix.lisp" "engine/geometry.lisp" "engine/forwarding.lisp"
            "engine/classic.lisp"
            "engine/raw-metadata.lisp"
            "engine/concurrency/conditions.lisp" "engine/concurrency/protection.lisp"
            "engine/concurrency/satb.lisp" "engine/concurrency/work-packets.lisp"
            "engine/concurrency/mark-coordinator.lisp" "engine/concurrency/conditionals.lisp"
            "engine/concurrency/tlab.lisp"
            "engine/regions.lisp" "engine/publication.lisp"
            "engine/g1.lisp" "engine/iso.lisp"
            "engine/claimore/space.lisp" "engine/claimore/barrier.lisp"
            "engine/claimore/nursery.lisp" "engine/claimore/mature.lisp"
            "engine/c4.lisp" "engine/lxr.lisp"
            "examples/raw-word-model.lisp"
            "tools/closed-collectors-entry.lisp")))

(defparameter *v21-roles*
  '((clamsara.closed-collectors-entry:collector-bench-state
     clamsara.closed-collectors-entry::plan
     clamsara.closed-collectors-entry::roots
     clamsara.closed-collectors-entry::aux
     clamsara.closed-collectors-entry::extra)
    (clamsara:collector clamsara::domain)
    (clamsara:precise-collector clamsara::model)
    (clamsara:collector-plan clamsara::nursery clamsara::mature clamsara::large
                             clamsara::barriers clamsara::coordination
                             clamsara::forwarding clamsara::conditionals
                             clamsara::policy clamsara::stats)
    (clamsara:allocator clamsara::model clamsara::requests clamsara::indexer)
    (clamsara:object-model clamsara::domain)
    (clamsara:remembering-model clamsara::cards clamsara:read-barrier)
    (clamsara:write-barrier clamsara:allocator clamsara:collector)
    (clamsara:read-barrier clamsara:allocator clamsara:collector)
    (clamsara:barrier-pipeline clamsara::stages)
    (clamsara:read-barrier-pipeline clamsara::stages)
    (clamsara:in-header-forwarding clamsara::model)
    (clamsara:off-heap-forwarding-table clamsara::model clamsara::indexer
                                        clamsara.strata-protocol:stratum)
    (clamsara.raw-word-model:raw-word-model space)
    (clamsara.concurrency:concurrent-mark-coordinator clamsara.concurrency::pool
                                                      clamsara.concurrency::termination
                                                      clamsara.concurrency::satb)
    (clamsara.concurrency:termination-coordinator clamsara.concurrency::pool)
    (clamsara.concurrency:work-packet-pool clamsara.concurrency::packets)
    ;; Strata & Immix
    (clamsara.strata:radix-summary-stratum clamsara.strata::backing
                                           clamsara.strata::leaf
                                           clamsara.strata::root)
    (clamsara.strata:bounded-active-stratum clamsara.strata::backing)
    (clamsara.strata:count-summary-stratum clamsara.strata::backing)
    (clamsara.strata:double-buffered-stratum-pair (clamsara.strata::front clamsara.strata::back))
    (clamsara.strata:two-tier-rset-stratum clamsara.strata::coarse)
    (clamsara:immix-allocator clamsara::alloc-state
                              clamsara::starts-stratum clamsara::lines-stratum
                              clamsara::live-lines-stratum clamsara::candidates-stratum
                              clamsara::line-counts)
    ;; Regions / G1 / Iso / Publication
    (clamsara.regions:region-space clamsara.regions::geometry clamsara.regions::free-pool
                                   clamsara.regions::regions clamsara.regions::region-indexer
                                   clamsara.regions::card-indexer clamsara.regions::grain-indexer
                                   clamsara.regions::mark-pair)
    (clamsara.regions::region-free-pool clamsara.regions::in-free-stack)
    (clamsara.regions:heap-region clamsara.regions::starts clamsara.regions::public-bits
                                  clamsara.regions::rset)
    (clamsara.g1:g1-barrier space clamsara.g1::dirty-cards clamsara.g1::dirty-queue clamsara.g1::coord)
    (clamsara.g1:g1-policy clamsara.g1::evac-failed clamsara.g1::humongous-ref
                           clamsara.g1::evac-work)
    (clamsara.iso:iso-actor clamsara.iso::cset-bits clamsara.iso::evac-failed
                            clamsara.iso::evac-work)
    (clamsara.iso:iso-policy clamsara.iso::published-roots clamsara:read-barrier)
    (clamsara.publication:strong-dlg-barrier space)
    (clamsara.publication:dlg-r-published-roots clamsara.publication::active)
    (clamsara.publication:dlg-r-guard-barrier space clamsara.publication::roots)
    (clamsara.publication:dlg-r-read-barrier space clamsara.publication::roots
                                             clamsara.publication::domain)
    ;; Claimore v21 (Lock-Free, Per-SB Sharded, STW-Free)
    (clamsara.claimore:superblock-space clamsara.claimore::geometry clamsara.claimore::free-pool
                                        clamsara.claimore::superblocks
                                        clamsara.claimore::metablocks
                                        clamsara.claimore::blocks
                                        clamsara.claimore::sb-rc
                                        clamsara.claimore::nursery-matrices)
    (clamsara.claimore::claimore-free-pool clamsara.claimore::bm-pool
                                           clamsara.claimore::bm-in-use
                                           clamsara.claimore::active-policy)
    (clamsara.claimore:claimore-superblock clamsara.claimore::mb-occupied
                                           clamsara.claimore::fine-metablocks
                                           clamsara.claimore::mb-points-to
                                           clamsara.claimore::mb-points-to-foreign
                                           clamsara.claimore::free-blocks)
    (clamsara.claimore:claimore-metablock clamsara.claimore::blk-occupied
                                          clamsara.claimore::blk-points-to
                                          clamsara.claimore::blk-points-to-foreign
                                          clamsara.claimore::blk-points-forward
                                          clamsara.claimore::blk-dirty-gen)
    (clamsara.claimore:claimore-block clamsara.claimore::starts
                                      clamsara.claimore::lines
                                      clamsara.claimore::public-bits)
    (clamsara.claimore:claimore-source-barrier space)
    (clamsara.claimore:claimore-nursery clamsara.claimore::owned-blocks
                                        clamsara.claimore::mgc-out
                                        clamsara.claimore::mgc-scratch
                                        clamsara.claimore::mgc-roots
                                        clamsara.claimore::ovc-cset)
    (clamsara.claimore:claimore-policy clamsara.claimore::published-roots
                                       clamsara:read-barrier
                                       clamsara.claimore::coord
                                       clamsara.claimore::live-mbs
                                       clamsara.claimore::live-blks
                                       clamsara.claimore::scanned-blks
                                       clamsara.claimore::born-live-blks)
    ;; C4
    (clamsara.c4:c4-policy clamsara.c4::mark-bits clamsara.c4::relocating-regions
                           clamsara.c4::dead-regions clamsara.c4::pinned-regions
                           clamsara.regions:region-live-bytes)
    (clamsara.c4:c4-lvb-barrier space clamsara.c4::plan)
    ;; LXR
    (clamsara.lxr:lxr-coalescing-barrier space clamsara.lxr::logged-bits
                                         clamsara.lxr::coord)
    (clamsara.lxr:lxr-policy clamsara.lxr::rc-stratum clamsara.lxr::root-pins
                             clamsara.lxr::mark-bits clamsara.lxr::born-bits)))

(defparameter *bench-specs*
  '((:name "G1 Young Evac"
     :make clamsara.closed-collectors-entry:make-g1-case
     :prepare clamsara.closed-collectors-entry:prepare-g1-case
     :run clamsara.closed-collectors-entry:run-g1-young
     :verify clamsara.closed-collectors-entry:verify-g1-case
     :rounds 60)
    (:name "G1 SATB Mark+Cleanup"
     :make clamsara.closed-collectors-entry:make-g1-case
     :prepare clamsara.closed-collectors-entry:prepare-g1-case
     :run clamsara.closed-collectors-entry:run-g1-mark-cycle
     :verify clamsara.closed-collectors-entry:verify-g1-case
     :rounds 60)
    (:name "Iso+G1 Local Actor GC"
     :make clamsara.closed-collectors-entry:make-iso-g1-case
     :prepare clamsara.closed-collectors-entry:prepare-iso-g1-case
     :run clamsara.closed-collectors-entry:run-iso-g1-local
     :verify clamsara.closed-collectors-entry:verify-iso-g1-case
     :rounds 60)
    (:name "Iso+DLG-r Guarded+Local"
     :make clamsara.closed-collectors-entry:make-iso-dlgr-case
     :prepare clamsara.closed-collectors-entry:prepare-iso-dlgr-case
     :run clamsara.closed-collectors-entry:run-iso-dlgr-local
     :verify clamsara.closed-collectors-entry:verify-iso-dlgr-case
     :rounds 60)
    (:name "Claimore v21 MGC Peel"
     :make clamsara.closed-collectors-entry:make-claimore-case
     :prepare clamsara.closed-collectors-entry:prepare-claimore-case
     :run clamsara.closed-collectors-entry:run-claimore-mgc
     :verify clamsara.closed-collectors-entry:verify-claimore-case
     :rounds 60)
    (:name "Claimore v21 OVC Compact"
     :make clamsara.closed-collectors-entry:make-claimore-case
     :prepare clamsara.closed-collectors-entry:prepare-claimore-case
     :run clamsara.closed-collectors-entry:run-claimore-ovc
     :verify clamsara.closed-collectors-entry:verify-claimore-case
     :rounds 60)
    (:name "Claimore+DLG-r MGC"
     :make clamsara.closed-collectors-entry:make-claimore-dlgr-case
     :prepare clamsara.closed-collectors-entry:prepare-claimore-dlgr-case
     :run clamsara.closed-collectors-entry:run-claimore-dlgr-mgc
     :verify clamsara.closed-collectors-entry:verify-claimore-dlgr-case
     :rounds 60)
    (:name "C4 LVB + Relocate Cycle"
     :make clamsara.closed-collectors-entry:make-c4-case
     :prepare clamsara.closed-collectors-entry:prepare-c4-case
     :run clamsara.closed-collectors-entry:run-c4-cycle
     :verify clamsara.closed-collectors-entry:verify-c4-case
     :rounds 40)
    (:name "LXR Coalescing RC Pause"
     :make clamsara.closed-collectors-entry:make-lxr-case
     :prepare clamsara.closed-collectors-entry:prepare-lxr-case
     :run clamsara.closed-collectors-entry:run-lxr-rc
     :verify clamsara.closed-collectors-entry:verify-lxr-case
     :rounds 60)
    (:name "LXR SATB Cycle Backup"
     :make clamsara.closed-collectors-entry:make-lxr-case
     :prepare clamsara.closed-collectors-entry:prepare-lxr-case
     :run clamsara.closed-collectors-entry:run-lxr-backup
     :verify clamsara.closed-collectors-entry:verify-lxr-case
     :rounds 40)))

(defun median-and-p99-us (samples-ns)
  (let* ((sorted (sort (copy-seq samples-ns) #'<))
         (n (length sorted)))
    (values (/ (aref sorted (floor n 2)) 1000.0d0)
            (/ (aref sorted (min (1- n) (floor (* 99 n) 100))) 1000.0d0))))

(defun measure-spec (unit spec)
  (destructuring-bind (&key name make prepare run verify rounds) spec
    ;; Open oracle check first!
    (let* ((open-state (funcall make))
           (open-before (funcall prepare open-state))
           (open-after (funcall run open-state))
           (open-ver (funcall verify open-state)))
      (declare (ignore open-before))
      ;; Closed state + bound hot entries!
      (let* ((state (funcall (snowgrave:unit-function unit make)))
             (prep-fn (snowgrave:unit-function unit prepare))
             (closed-before (funcall prep-fn state))
             (bound-run (handler-bind ((style-warning #'muffle-warning))
                          (snowgrave:bind-entry unit run (list state) :roles *v21-roles*)))
             (bound-verify (handler-bind ((style-warning #'muffle-warning))
                             (snowgrave:bind-entry unit verify (list state) :roles *v21-roles*)))
             (bound-barrier (handler-bind ((style-warning #'muffle-warning))
                              (snowgrave:bind-entry unit 'clamsara.closed-collectors-entry:mutator-barrier-burst
                                                    (list state 64) :roles *v21-roles*))))
        (declare (ignore closed-before))
        ;; Verify exact open-vs-closed equivalence inside poisoned selectors!
        (snowgrave:call-with-poisoned-selectors
         unit
         (lambda ()
           (let ((closed-after (funcall bound-run))
                 (closed-ver (funcall bound-verify)))
             (assert (eql open-after closed-after) ()
                     "~A open/closed result mismatch: open=~S closed=~S" name open-after closed-after)
             (assert (eql open-ver closed-ver) ()
                     "~A open/closed verify mismatch: open=~S closed=~S" name open-ver closed-ver))
           (funcall bound-barrier)))
        ;; Warmup
        (dotimes (i 5)
          (funcall prep-fn state)
          (snowgrave:call-with-poisoned-selectors unit bound-run))
        #+sbcl (sb-ext:gc :full t)
        ;; Timed rounds (monotonic ns, 0 selectors, 0 B host consing!)
        (let ((samples (make-array rounds :element-type 'fixnum :initial-element 0))
              (total-bytes 0)
              (bar-bytes 0))
          (dotimes (r rounds)
            (funcall prep-fn state)
            (snowgrave:call-with-poisoned-selectors
             unit
             (lambda ()
               (let ((b0 (host-bytes-consed))
                     (t0 (now-ns)))
                 (funcall bound-run)
                 (let ((dt (- (now-ns) t0))
                       (db (- (host-bytes-consed) b0)))
                   (setf (aref samples r) dt)
                   (incf total-bytes db)))
               (let ((bb0 (host-bytes-consed)))
                 (funcall bound-barrier)
                 (incf bar-bytes (- (host-bytes-consed) bb0)))
               (funcall bound-verify))))
          (assert (zerop total-bytes) ()
                  "~A consed ~D host bytes across ~D rounds (expected 0)!" name total-bytes rounds)
          (assert (zerop bar-bytes) ()
                  "~A mutator barrier burst consed ~D host bytes (expected 0)!" name bar-bytes)
          (multiple-value-bind (p50 p99) (median-and-p99-us samples)
            (format t "| ~26A | ~4D | ~8,2F | ~8,2F | ~6D B | ~6D B | PASS |~%"
                    name rounds p50 p99 total-bytes bar-bytes)
            (finish-output)))))))

(defun main ()
  (let* ((entries
           (remove-duplicates
            (cons 'clamsara.closed-collectors-entry:mutator-barrier-burst
                  (loop for spec in *bench-specs*
                        append (list (getf spec :make) (getf spec :prepare)
                                     (getf spec :run) (getf spec :verify))))))
         (domains
           (cons '(clamsara.closed-collectors-entry:mutator-barrier-burst
                   (clamsara.closed-collectors-entry:collector-bench-state fixnum))
                 (loop for e in (remove 'clamsara.closed-collectors-entry:mutator-barrier-burst entries)
                       collect (if (search "MAKE-" (symbol-name e))
                                   (list e nil)
                                   (list e '(clamsara.closed-collectors-entry:collector-bench-state))))))
         (t0 (now-ns))
         (unit (handler-bind ((style-warning #'muffle-warning))
                 (snowgrave:close-source-unit
                  (list :forms (read-forms-from-files *v21-runtime-files*))
                  :unit-name :clamsara-v21-collectors
                  :entries entries
                  :external-domains domains
                  :universe '(null)
                  :external-operations '(clamsara.memory-protocol:cas-u64-vector
                                         clamsara.memory-protocol:memory-fence-primitive))))
         (close-sec (/ (- (now-ns) t0) 1.0d9))
         (report (snowgrave:unit-report unit))
         (sel-count (length (snowgrave:unit-selector-names unit))))
    (format t "~&=== CLAMSARA v21 CLOSED COLLECTORS BENCHMARK ===~%")
    (format t "Closed ~D source files in ~,2Fs (~D classes, ~D GFs, ~D selectors poisoned)~%~%"
            (length *v21-runtime-files*) close-sec
            (getf report :classes) (getf report :generics) sel-count)
    (format t "| ~26A | ~4A | ~8A | ~8A | ~8A | ~8A | ~4A |~%"
            "Collector Workload" "N" "p50 us" "p99 us" "GC Cons" "Bar Cons" "Ver")
    (format t "|~A|~A|~A|~A|~A|~A|~A|~%"
            (make-string 28 :initial-element #\-) (make-string 6 :initial-element #\-)
            (make-string 10 :initial-element #\-) (make-string 10 :initial-element #\-)
            (make-string 10 :initial-element #\-) (make-string 10 :initial-element #\-)
            (make-string 6 :initial-element #\-))
    (dolist (spec *bench-specs*)
      (measure-spec unit spec))
    (format t "~&ALL ~D CLOSED v21 COLLECTOR WORKLOADS PASSED (0 selectors, 0.0 B host consing)!~%"
            (length *bench-specs*))))

(main)
