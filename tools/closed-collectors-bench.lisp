;;; Data-driven Snowgrave closed-unit verification & nanosecond benchmark for
;;; Clamsara v21 composable collectors (G1, Iso+G1, Iso+DLG-r, Claimore,
;;; Claimore+DLG-r, C4, LXR).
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
  (append (snowgrave:asdf-source-files
           '(:clamsara/memory-protocol :clamsara/memory-sim
             :clamsara/strata-protocol :clamsara/strata
             :clamsara :clamsara/raw-metadata :clamsara/concurrency
             :clamsara/regions :clamsara/publication
             :clamsara/g1 :clamsara/iso :clamsara/claimore
             :clamsara/c4 :clamsara/lxr :clamsara/raw-word-model)
           :exclude '("memory/package" "memory/host-atomics" "memory/admission" "memory/simulator"
                      "strata/protocol-package" "strata/package"
                      "engine/package" "engine/regions-package" "engine/publication-package"
                      "engine/g1-package" "engine/iso-package" "engine/claimore-package"
                      "engine/c4-package" "engine/lxr-package"))
          (list (asdf:system-relative-pathname :clamsara "tools/closed-collectors-entry.lisp"))))

;;; Only mutable/paired/cross-class-mutated/vector roles need explicit declaration —
;;; ~170 immutable record & typed-array :reader slots across all 7 collectors are auto-inferred!
(defparameter *v21-roles*
  '((clamsara:collector clamsara::domain)
    (clamsara:object-model clamsara::domain)
    (clamsara:allocator clamsara::indexer)
    (clamsara:off-heap-forwarding-table clamsara::indexer)
    (clamsara:vector-roots clamsara::domain)
    (clamsara:remembering-model clamsara::cards clamsara:read-barrier)
    (clamsara:write-barrier clamsara:collector)
    (clamsara:read-barrier clamsara:collector)
    (clamsara:barrier-pipeline clamsara::stages)
    (clamsara.strata:double-buffered-stratum-pair (clamsara.strata::front clamsara.strata::back))
    (clamsara.concurrency:work-packet-pool clamsara.concurrency::packets)
    (clamsara.concurrency:termination-coordinator clamsara.concurrency::satb-buffers)
    (clamsara.regions:region-space clamsara.regions::regions)
    (clamsara.regions:heap-region clamsara.regions::starts clamsara.regions::public-bits
                                  clamsara.regions::rset)
    (clamsara.g1:g1-policy clamsara.g1::evac-failed clamsara.g1::humongous-ref
                           clamsara.g1::evac-work)
    (clamsara.iso:iso-actor clamsara.iso::cset-bits clamsara.iso::evac-failed
                            clamsara.iso::evac-work)
    (clamsara.claimore:superblock-space clamsara.claimore::superblocks
                                        clamsara.claimore::metablocks
                                        clamsara.claimore::blocks
                                        clamsara.claimore::nursery-matrices)
    (clamsara.claimore::claimore-free-pool clamsara.claimore::bm-pool
                                           clamsara.claimore::active-policy)
    (clamsara.claimore:claimore-nursery clamsara.claimore::owned-blocks
                                        clamsara.claimore::mgc-out
                                        clamsara.claimore::mgc-scratch
                                        clamsara.claimore::mgc-roots
                                        clamsara.claimore::ovc-cset
                                        clamsara.claimore::ovc-dsts)
    (clamsara.claimore:claimore-policy clamsara.claimore::live-mbs
                                       clamsara.claimore::live-blks
                                       clamsara.claimore::scanned-blks
                                       clamsara.claimore::cycle-occupied
                                       clamsara.claimore::cycle-dirty
                                       clamsara.claimore::shaded-blks)
    (clamsara.c4:c4-lvb-barrier clamsara.c4::plan)))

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
