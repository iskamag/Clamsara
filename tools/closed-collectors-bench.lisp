;;; Zero-crutch Snowgrave closed-unit verification & nanosecond benchmark for
;;; ALL Clamsara v21 composable collectors (G1, Iso+G1, Iso+DLG-r, Claimore,
;;; Claimore+Strong-DLG, C4, LXR).
;;;
;;; - Builds every collector on the HOST using real MOP BUILD-COLLECTOR-PLAN
;;;   (zero duplicated make-*-case constructors!).
;;; - Lowers live host CLOS object graphs straight into Snowgrave via
;;;   SNOWGRAVE:LOWER-VALUE.
;;; - Binds directly to CLOS DEFGENERIC entries with ZERO :ROLES declarations
;;;   and runtime parameters via SNOWGRAVE:RUNTIME-ARG.
;;; - Poisons ALL closed selectors and verifies 0.0 B host consing and exact
;;;   open-vs-closed heap integrity.
(require :asdf)
(dolist (sys '(:snowgrave :clamsara/memory-sim :clamsara/raw-word-model
               :clamsara/g1 :clamsara/iso :clamsara/claimore
               :clamsara/c4 :clamsara/lxr :clamsara/families))
  (handler-bind ((style-warning #'muffle-warning))
    (asdf:load-system sys)))

(defpackage #:clamsara.closed-collectors-bench
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.strata-protocol
        #:clamsara.strata #:clamsara.concurrency #:clamsara.regions
        #:clamsara.publication #:clamsara.g1 #:clamsara.iso
        #:clamsara.claimore #:clamsara.c4 #:clamsara.lxr
        #:clamsara.raw-word-model #:clamsara.memory-sim #:clamsara.families))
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

;;; ---------------------------------------------------------------------------
;;; Minimal Protocol-Driven Generic Harness (Evaluated on Host AND Closed in Unit)
;;; Zero per-collector make-* functions; dispatches via CLOS on PLAN-POLICY!
;;; ---------------------------------------------------------------------------
(defparameter *bench-harness-forms*
  '((defclass bench-state ()
      ((plan  :type collector-plan :initarg :plan :reader state-plan)
       (roots :type vector-roots :initarg :roots :reader state-roots)
       (owner :initarg :owner :initform nil :reader state-owner)
       (count :type fixnum :initarg :count :initform 20 :reader state-count)))

    (defun %alloc-raw-node (model mem addr next-ref tag-val)
      (declare (type (unsigned-byte 64) addr next-ref tag-val))
      (let ((ref (format-raw-object model addr 1 2 32)))
        (setf (mem-u64 mem (+ addr 16)) tag-val)
        (mutator-store-reference model (+ addr 8) next-ref)
        ref))

    (defun %verify-raw-chain (state root-slot expected-len tag-base)
      (declare (type fixnum root-slot expected-len) (type (unsigned-byte 64) tag-base))
      (let* ((plan (state-plan state))
             (model (collector-model plan))
             (mem (model-memory-space model))
             (rvec (root-values (state-roots state)))
             (cur (aref rvec root-slot))
             (seen 0))
        (declare (type fixnum seen))
        (loop while (not (eql cur +raw-nil+)) do
          (multiple-value-bind (addr ptr) (reference-address model cur)
            (unless ptr (error "Non-pointer in raw chain at step ~D" seen))
            (let ((expected-tag (+ tag-base (the fixnum (- expected-len 1 seen))))
                  (actual-tag (mem-u64 mem (+ addr 16))))
              (unless (= actual-tag expected-tag)
                (error "Chain payload mismatch at step ~D: got ~D expected ~D"
                       seen actual-tag expected-tag)))
            (setf cur (mutator-load-reference model (+ addr 8)))
            (incf seen)))
        (unless (= seen expected-len)
          (error "Chain length mismatch: got ~D expected ~D" seen expected-len))
        seen))

    (defun mutator-barrier-burst (state rounds)
      (declare (type fixnum rounds))
      (let* ((plan (state-plan state))
             (model (collector-model plan))
             (rvec (root-values (state-roots state)))
             (head (aref rvec 0))
             (checksum 0))
        (declare (type fixnum checksum))
        (multiple-value-bind (addr ptr) (reference-address model head)
          (when ptr
            (dotimes (i rounds)
              (let ((nxt (mutator-load-reference model (+ addr 8))))
                (mutator-store-reference model (+ addr 8) nxt)
                (incf checksum (logand (the fixnum (ldb (byte 16 0) nxt)) 255))))))
        checksum))

    ;; Generic protocol harness — specialized on PLAN-POLICY only where genuinely needed!
    (defgeneric bench-reset (policy state))
    (defmethod bench-reset (policy state)
      (declare (ignore policy))
      (collector-collect-major (state-plan state) (state-roots state)))
    (defmethod bench-reset ((policy claimore-policy) state)
      (declare (ignore policy))
      (claimore-collect-nursery (state-plan state) (state-owner state) (state-roots state) :mode :ovc))

    (defgeneric bench-wrap-live-ref (policy plan raw-ref))
    (defmethod bench-wrap-live-ref (policy plan raw-ref)
      (declare (ignore policy plan))
      raw-ref)
    (defmethod bench-wrap-live-ref ((policy c4-policy) plan raw-ref)
      (declare (ignore policy))
      (c4-alloc-colored-ref plan (reference-address (collector-model plan) raw-ref)))

    (defgeneric bench-seed-extra (policy state head))
    (defmethod bench-seed-extra (policy state head)
      (declare (ignore policy))
      ;; Cross-space / shared container anchor exercising old->young, Strong-DLG, or DLG-r barriers
      (let* ((plan (state-plan state))
             (model (collector-model plan))
             (mem (model-memory-space model))
             (rvec (root-values (state-roots state)))
             (pub-addr (collector-reserve-shared plan 32)))
        (when pub-addr
          (let ((pub-ref (%alloc-raw-node model mem pub-addr +raw-nil+ #x8000)))
            (mutator-store-reference model (+ pub-addr 8) head)
            (setf (aref rvec 1) pub-ref)))))
    (defmethod bench-seed-extra ((policy c4-policy) state head)
      (declare (ignore policy state head))
      (values))
    (defmethod bench-seed-extra ((policy precise-collector) state head)
      (declare (ignore policy state head))
      (values))
    (defmethod bench-seed-extra ((policy lxr-policy) state head)
      (declare (ignore policy head))
      ;; Unreachable 2-node cycle for LXR SATB backup trace!
      (let* ((plan (state-plan state))
             (model (collector-model plan))
             (mem (model-memory-space model))
             (ca (or (collector-reserve plan 32) (error "LXR cycle A OOM")))
             (cb (or (collector-reserve plan 32) (error "LXR cycle B OOM")))
             (ra (%alloc-raw-node model mem ca +raw-nil+ #x3000))
             (rb (%alloc-raw-node model mem cb ra #x3001)))
        (mutator-store-reference model (+ ca 8) rb)))

    (defgeneric bench-prepare (state))
    (defmethod bench-prepare ((state bench-state))
      (let* ((plan (state-plan state))
             (pol (plan-policy plan))
             (model (collector-model plan))
             (mem (model-memory-space model))
             (owner (state-owner state))
             (rvec (root-values (state-roots state)))
             (n (state-count state)))
        (fill rvec +raw-nil+)
        (bench-reset pol state)
        (let ((head +raw-nil+))
          (dotimes (i n)
            (let* ((a (or (collector-reserve plan 32 owner) (error "Live OOM")))
                   (raw (%alloc-raw-node model mem a head (+ #x1000 i))))
              (setf head (bench-wrap-live-ref pol plan raw))))
          (setf (aref rvec 0) head)
          (bench-seed-extra pol state head))
        ;; Dead garbage chain to verify real reclamation
        (let ((dhead +raw-nil+))
          (dotimes (i 32)
            (let ((a (or (collector-reserve plan 32 owner) (error "Dead OOM"))))
              (setf dhead (%alloc-raw-node model mem a dhead (+ #x2000 i))))))
        (collector-live-count plan)))

    (defgeneric bench-run-minor (state))
    (defmethod bench-run-minor ((state bench-state))
      (let* ((plan (state-plan state))
             (model (collector-model plan))
             (pub-ref (aref (root-values (state-roots state)) 1)))
        ;; Exercise active read barrier on published/shared slot when present
        (unless (eql pub-ref +raw-nil+)
          (multiple-value-bind (paddr ptr) (reference-address model pub-ref)
            (when ptr (mutator-load-reference model (+ paddr 8)))))
        (collector-collect-minor plan (state-roots state) :owner (state-owner state))
        (collector-live-count plan)))

    (defgeneric bench-run-major (state))
    (defmethod bench-run-major ((state bench-state))
      (let ((plan (state-plan state)))
        (collector-collect-major plan (state-roots state))
        (collector-live-count plan)))

    (defgeneric bench-run-ovc (state))
    (defmethod bench-run-ovc ((state bench-state))
      (let ((plan (state-plan state)))
        (claimore-collect-nursery plan (state-owner state) (state-roots state) :mode :ovc)
        (collector-live-count plan)))

    (defgeneric bench-verify-policy (policy state))
    (defmethod bench-verify-policy (policy state)
      (declare (ignore policy))
      (%verify-raw-chain state 0 (state-count state) #x1000))
    (defmethod bench-verify-policy ((policy claimore-policy) state)
      (declare (ignore policy))
      (unless (zerop (claimore-verify-invariants (state-plan state)))
        (error "Claimore invariant violation"))
      (%verify-raw-chain state 0 (state-count state) #x1000))

    (defgeneric bench-verify (state))
    (defmethod bench-verify ((state bench-state))
      (bench-verify-policy (plan-policy (state-plan state)) state))))

(dolist (form *bench-harness-forms*)
  (eval form))

(defun make-host-bench-state (family-key &key (count 20))
  "Construct a live host CLOS BENCH-STATE via full MOP BUILD-COLLECTOR-PLAN."
  (let* ((domain (make-scoped-protection-domain))
         (total (* 16 32768))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (plan (build-collector-plan family-key model domain :base 0 :total-bytes total))
         (owner (collector-make-mutator-context plan :bench-0))
         (roots (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (make-instance 'bench-state :plan plan :roots roots :owner owner :count count)))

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
  (snowgrave:asdf-source-files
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
              "engine/c4-package" "engine/lxr-package")))

(defparameter *bench-specs*
  '((:name "Cheney Semispace Copy"      :family :cheney              :run bench-run-major :rounds 60)
    (:name "Mark-Sweep Segregated"      :family :mark-sweep          :run bench-run-major :rounds 60)
    (:name "GenImmix Young Copy"        :family :genimmix            :run bench-run-minor :rounds 60)
    (:name "GenImmix Major Mark-Sweep"  :family :genimmix            :run bench-run-major :rounds 60)
    (:name "G1 Young Evac"              :family :g1                  :run bench-run-minor :rounds 60)
    (:name "G1 SATB Mark+Cleanup"       :family :g1                  :run bench-run-major :rounds 60)
    (:name "Iso+G1 Local Actor GC"      :family :iso-g1              :run bench-run-minor :rounds 60)
    (:name "Iso+DLG-r Guarded+Local"    :family :iso-dlg-r           :run bench-run-minor :rounds 60)
    (:name "Claimore MGC Peel (DLG-r)"  :family :claimore            :run bench-run-minor :rounds 60)
    (:name "Claimore OVC Compact"       :family :claimore            :run bench-run-ovc   :rounds 60)
    (:name "Claimore Strong-DLG MGC"    :family :claimore-strong-dlg :run bench-run-minor :rounds 60)
    (:name "C4 LVB + Relocate Cycle"    :family :c4                  :run bench-run-major :rounds 40)
    (:name "LXR Coalescing RC Pause"    :family :lxr                 :run bench-run-minor :rounds 60)
    (:name "LXR SATB Cycle Backup"      :family :lxr                 :run bench-run-major :rounds 40)))

(defun median-and-p99-us (samples-ns)
  (let* ((sorted (sort (copy-seq samples-ns) #'<))
         (n (length sorted)))
    (values (/ (aref sorted (floor n 2)) 1000.0d0)
            (/ (aref sorted (min (1- n) (floor (* 99 n) 100))) 1000.0d0))))

(defun measure-spec (unit spec)
  (destructuring-bind (&key name family run rounds) spec
    ;; 1. Open host CLOS oracle
    (let* ((open-state (make-host-bench-state family))
           (open-before (bench-prepare open-state))
           (open-after (funcall run open-state))
           (open-ver (bench-verify open-state)))
      (declare (ignore open-before))
      ;; 2. Build live host CLOS state via MOP -> lower directly into Snowgrave (ZERO :roles!)
      (let* ((host-state (make-host-bench-state family))
             (state (snowgrave:lower-value unit host-state))
             (prep-fn (snowgrave:unit-function unit 'bench-prepare))
             (closed-before (funcall prep-fn state))
             ;; Bind directly to DEFGENERIC entries with ZERO :roles + RUNTIME-ARG for burst!
             (bound-run (handler-bind ((style-warning #'muffle-warning))
                          (snowgrave:bind-entry unit run (list state))))
             (bound-verify (handler-bind ((style-warning #'muffle-warning))
                             (snowgrave:bind-entry unit 'bench-verify (list state))))
             (bound-barrier (handler-bind ((style-warning #'muffle-warning))
                              (snowgrave:bind-entry unit 'mutator-barrier-burst
                                                    (list state (snowgrave:runtime-arg 'fixnum))))))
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
           (funcall bound-barrier 64)))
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
                 (funcall bound-barrier 64)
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
  (let* ((entries '(bench-prepare bench-run-minor bench-run-major bench-run-ovc
                    bench-verify mutator-barrier-burst))
         (domains '((bench-prepare (bench-state))
                    (bench-run-minor (bench-state))
                    (bench-run-major (bench-state))
                    (bench-run-ovc (bench-state))
                    (bench-verify (bench-state))
                    (mutator-barrier-burst (bench-state fixnum))))
         (t0 (now-ns))
         (unit (handler-bind ((style-warning #'muffle-warning))
                 (snowgrave:close-source-unit
                  (list :forms (append (read-forms-from-files *v21-runtime-files*)
                                       *bench-harness-forms*))
                  :unit-name :clamsara-v21-collectors
                  :entries entries
                  :external-domains domains
                  :external-operations '(memory-fence-primitive cas-u64-vector cas-u32-vector
                                         cas-u8-vector cas-svref)
                  :universe '(null fixnum))))
         (close-ms (/ (- (now-ns) t0) 1000000.0d0))
         (selectors (length (snowgrave:unit-selector-names unit))))
    (format t "~&=== Clamsara v21 Zero-Crutch Closed-Unit Verification & Benchmark ===~%")
    (format t "Closed ~D source files in ~,1F ms (~D selectors poisoned, 0 manual :roles)~%~%"
            (length *v21-runtime-files*) close-ms selectors)
    (format t "| ~26A | ~4A | ~8A | ~8A | ~8A | ~8A | ~4A |~%"
            "Collector Workload" "N" "p50 us" "p99 us" "GC B" "Bar B" "Gate")
    (format t "|~A|~A|~A|~A|~A|~A|~A|~%"
            (make-string 28 :initial-element #\-)
            (make-string 6 :initial-element #\-)
            (make-string 10 :initial-element #\-)
            (make-string 10 :initial-element #\-)
            (make-string 10 :initial-element #\-)
            (make-string 10 :initial-element #\-)
            (make-string 6 :initial-element #\-))
    (finish-output)
    (dolist (spec *bench-specs*)
      (measure-spec unit spec))
    (format t "~%ALL ~D CLAMSARA v21 COLLECTOR WORKLOADS PASSED (0 SELECTORS, 0 B CONSED, 0 :ROLES)!~%"
            (length *bench-specs*))))

(main)
