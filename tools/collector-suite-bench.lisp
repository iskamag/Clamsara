;;;; Unified Clamsara collector benchmark comparing GenImmix, G1, Iso+G1, and Claimore v2
;;;; on connected 64-bit raw-word object graphs with live write-barrier traffic, symmetric
;;;; protection timing, OOM assertions, and post-GC integrity & invariant verification.
(require :asdf)
(dolist (sys '(:clamsara :clamsara/memory-sim :clamsara/raw-word-model
               :clamsara/regions :clamsara/g1 :clamsara/iso :clamsara/claimore))
  (asdf:load-system sys))

(defpackage #:clamsara.suite-bench
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.regions #:clamsara.g1
        #:clamsara.iso #:clamsara.claimore #:clamsara.raw-word-model)
  (:export #:run-benchmarks))
(in-package #:clamsara.suite-bench)

(defun link-chain (model mem reserve-fn count tag-base)
  "Allocate a connected chain of COUNT 32-byte raw objects linked via MUTATOR-STORE-REFERENCE."
  (let ((head +raw-nil+))
    (dotimes (i count head)
      (let* ((a (or (funcall reserve-fn 32) (error "Benchmark OOM at node ~D" i)))
             (obj (format-raw-object model a 1 2 32)))
        (setf (mem-u64 mem (+ a 16)) (+ tag-base i))
        (mutator-store-reference model (+ a 8) head)
        (setf head obj)))))

(defun verify-chain (model head count tag-base)
  "Walk a live chain and assert exact length and payload checksum."
  (let ((cur head) (seen 0))
    (loop while (/= cur +raw-nil+) do
      (assert (= (raw-payload-word model cur 0) (+ tag-base (- count 1 seen))))
      (setf cur (raw-ref-slot model cur 0))
      (incf seen))
    (assert (= seen count))))

(defun now-usec ()
  #+sbcl
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ (* sec 1000000) usec))
  #-sbcl
  (round (* (get-internal-real-time) 1000000) internal-time-units-per-second))

(defun measure-pause (label warmup rounds setup-fn pause-fn &optional verify-fn)
  (dotimes (i warmup)
    (funcall setup-fn)
    (funcall pause-fn)
    (when verify-fn (funcall verify-fn)))
  #+sbcl (sb-ext:gc :full t)
  (let ((samples (make-array 5 :initial-element 0d0))
        (total-consed 0))
    (dotimes (s 5)
      (let ((usec 0) (consed 0))
        (dotimes (i rounds)
          (funcall setup-fn)
          (let ((t0 (now-usec))
                (b0 #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
            (funcall pause-fn)
            (incf usec (- (now-usec) t0))
            (incf consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 b0)))
          (when verify-fn (funcall verify-fn)))
        (setf (aref samples s) (/ (float usec 1d0) rounds)
              total-consed (+ total-consed consed))))
    (sort samples #'<)
    (format t "~&~36A  min=~7,1F us  med=~7,1F us  max=~7,1F us  host-consed=~,1F B/pause~%"
            label (aref samples 0) (aref samples 2) (aref samples 4)
            (/ (float total-consed 1d0) (* 5 rounds)))
    (finish-output)
    (values (aref samples 2) (/ (float total-consed 1d0) (* 5 rounds)))))

(defun bench-genimmix (&key (live 512) (dead 1024) (rounds 50))
  (let* ((domain (make-local-domain))
         (nursery-bytes 65536)
         (mature-bytes (* 16 32768))
         (total (+ nursery-bytes mature-bytes))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (nursery (make-bounded-bump-allocator model 0 nursery-bytes 32768))
         (mature (make-immix-allocator model nursery-bytes total :block-size 32768 :line-size 128 :grain 8))
         (barrier (make-immix-line-barrier mature))
         (_ (bind-write-barrier model barrier))
         (family (construct-family
                  'genimmix-family
                  (make-family-components
                   :nursery nursery :mature mature :barrier barrier
                   :host (make-host-capabilities :write-barrier t))))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (declare (ignore _))
    (measure-pause
     "GenImmix minor (512L/1024D chain)" 5 rounds
     (lambda ()
       (fill rvec +raw-nil+)
       (acquire-protection domain family)
       (collect-major family roots)
       (release-protection domain family)
       (setf (aref rvec 0) (link-chain model mem (lambda (n) (reserve nursery n)) live #x10000))
       (link-chain model mem (lambda (n) (reserve nursery n)) dead #x20000))
     (lambda ()
       (acquire-protection domain family)
       (collect family roots)
       (release-protection domain family))
     (lambda ()
       (verify-chain model (aref rvec 0) live #x10000)))))

(defun bench-g1 (&key (live 512) (dead 1024) (rounds 50))
  (let* ((domain (make-scoped-protection-domain))
         (rsize 32768) (rcount 32) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-g1-barrier rspace))
         (_ (bind-write-barrier model barrier))
         (g1 (construct-family
              'g1-family
              (make-family-components
               :space rspace :barrier barrier
               :max-eden-regions 4 :tenuring-threshold 2 :ihop-percent 95
               :host (make-host-capabilities :write-barrier t))))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (declare (ignore _))
    (measure-pause
     "G1 young pause (512L/1024D chain)" 5 rounds
     (lambda ()
       (fill rvec +raw-nil+)
       (acquire-protection domain g1)
       (collect-major g1 roots)
       (release-protection domain g1)
       (setf (aref rvec 0) (link-chain model mem (lambda (n) (g1-reserve g1 n)) live #x10000))
       (link-chain model mem (lambda (n) (g1-reserve g1 n)) dead #x20000))
     (lambda ()
       (acquire-protection domain g1)
       (collect g1 roots)
       (release-protection domain g1))
     (lambda ()
       (verify-chain model (aref rvec 0) live #x10000)))))

(defun bench-iso-g1 (&key (live 512) (dead 1024) (rounds 50))
  (let* ((domain (make-scoped-protection-domain))
         (rsize 32768) (rcount 32) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (_ (bind-write-barrier model barrier))
         (iso (construct-family
               'iso-g1-family
               (make-family-components
                :space rspace :barrier barrier
                :max-eden-regions 4 :tenuring-threshold 2
                :host (make-host-capabilities
                       :write-barrier t :atomic-side-metadata t :scoped-stop t))))
         (actor (iso-register-actor iso (make-iso-actor :a1 :max-local-regions 4)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (declare (ignore _))
    (measure-pause
     "Iso+G1 actor-local (512L/1024D)" 5 rounds
     (lambda ()
       (fill rvec +raw-nil+)
       (iso-collect-local iso actor roots)
       (setf (aref rvec 0) (link-chain model mem (lambda (n) (iso-reserve iso actor n)) live #x10000))
       (link-chain model mem (lambda (n) (iso-reserve iso actor n)) dead #x20000))
     (lambda () (iso-collect-local iso actor roots))
     (lambda ()
       (verify-chain model (aref rvec 0) live #x10000)))
    (assert (zerop (iso-verify-strong-dlg iso :actor-roots (list (cons actor roots)))))))

(defun bench-claimore (&key (live 512) (dead 1024) (rounds 50))
  (let* ((domain (make-scoped-protection-domain))
         (bsize 32768) (bcount 32) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (cspace (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 8))
         (barrier (make-claimore-barrier cspace))
         (_ (bind-write-barrier model barrier))
         (clm (construct-family
               'claimore-family
               (make-family-components
                :space cspace :barrier barrier
                :host (make-host-capabilities
                       :write-barrier t :atomic-side-metadata t :off-heap-table t :scoped-stop t))))
         (nursery (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 6)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (declare (ignore _))
    (flet ((populate ()
             (fill rvec +raw-nil+)
             (claimore-collect-nursery clm nursery roots :mode :ovc)
             ;; Live chain (512) + dead chain (1024) spanning multiple blocks with real bitmatrix edges!
             (setf (aref rvec 0)
                   (link-chain model mem (lambda (n) (claimore-reserve clm nursery n :allow-grow t))
                               live #x10000))
             (link-chain model mem (lambda (n) (claimore-reserve clm nursery n :allow-grow t))
                         dead #x20000)))
      (measure-pause
       "Claimore v2 MGC (512L/1024D)" 5 rounds
       #'populate
       (lambda () (claimore-collect-nursery clm nursery roots :mode :mgc))
       (lambda () (verify-chain model (aref rvec 0) live #x10000)))
      (assert (zerop (claimore-verify-invariants clm :check-exact-rc t)))
      (measure-pause
       "Claimore v2 OVC compact (512L/1024D)" 5 rounds
       #'populate
       (lambda () (claimore-collect-nursery clm nursery roots :mode :ovc))
       (lambda () (verify-chain model (aref rvec 0) live #x10000)))
      (assert (zerop (claimore-verify-invariants clm :check-exact-rc t))))))

(defun run-benchmarks (&key (rounds 50))
  (format t "~&=== Clamsara Unified 64-bit Connected-Graph Benchmark (native CLOS, ~D rounds/sample) ===~%" rounds)
  (bench-genimmix :rounds rounds)
  (bench-g1 :rounds rounds)
  (bench-iso-g1 :rounds rounds)
  (bench-claimore :rounds rounds)
  (values))

(unless (uiop:getenv "CLAMSARA_BENCH_LIBRARY")
  (run-benchmarks :rounds 50))
