(defpackage #:clamsara.mt-stress-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.strata-protocol #:clamsara.concurrency
        #:clamsara.publication #:clamsara.regions
        #:clamsara.g1 #:clamsara.iso #:clamsara.claimore
        #:clamsara.c4 #:clamsara.lxr #:clamsara.families
        #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.mt-stress-tests)

;;; ---------------------------------------------------------------------------
;;; Portable OS-Thread Helpers (Live SBCL + CCL OS threads, ZERO spin-locks!)
;;; ---------------------------------------------------------------------------
(defun spawn-thread (name fn)
  #+sbcl (sb-thread:make-thread fn :name name)
  #+ccl (let ((sem (ccl:make-semaphore))
              (box (cons nil nil)))
          (ccl:process-run-function name
            (lambda ()
              (unwind-protect
                   (handler-case (setf (car box) (funcall fn))
                     (error (e) (setf (cdr box) e)))
                (ccl:signal-semaphore sem))))
          (cons sem box))
  #-(or sbcl ccl)
  (progn (declare (ignore name)) (funcall fn) nil))

(defun join-thread (thr)
  #+sbcl (sb-thread:join-thread thr)
  #+ccl (progn
          (ccl:wait-on-semaphore (car thr))
          (when (cddr thr) (error (cddr thr)))
          (cadr thr))
  #-(or sbcl ccl)
  (declare (ignore thr)))

(defun flag-load (v) (atomic-add-u64 v 0 0))
(defun flag-set (v val)
  (loop for cur = (flag-load v)
        until (= cur (cas-u64-vector v 0 cur val))))

(defun run-parallel (specs)
  "Spawn each (NAME . THUNK) on its own OS thread, join all, propagate any error."
  (let ((threads (mapcar (lambda (s) (spawn-thread (car s) (cdr s))) specs)))
    (mapcar #'join-thread threads)))

;;; ---------------------------------------------------------------------------
;;; 1. Hardware Atomics + Lock-Free Forwarding + Work-Packet Pool Contention
;;; ---------------------------------------------------------------------------
(defun test-mt-atomics-forwarding-and-work-packets ()
  (let* ((nthreads 4)
         (iters 2000)
         (mem (make-flat-memory-space 65536 :base 0))
         (domain (make-scoped-protection-domain))
         (model (make-raw-word-model domain mem 0 65536))
         (pool (make-work-packet-pool :packet-count 64 :packet-capacity 32))
         (wins (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)))
    (let ((objs (make-array 64)))
      (dotimes (i 64)
        (setf (aref objs i) (format-raw-object model (+ 4096 (* i 64)) 1 1 64)))
      (run-parallel
       (loop for tid below nthreads
             collect
             (let ((id tid))
               (cons (format nil "atomic-~D" id)
                     (lambda ()
                       (dotimes (k iters)
                         (mem-fetch-add-u64 mem 0 1 :acq-rel)
                         (loop for old = (mem-atomic-load-u64 mem 8 :acquire)
                               until (nth-value 1 (mem-cas-u64 mem 8 old (1+ old) :acq-rel))))
                       (mem-atomic-or-u64 mem 16 (ash 1 id) :release)
                       (dotimes (i 64)
                         (let ((dst (+ 32768 (* id 8192) (* i 64))))
                           (multiple-value-bind (winner won) (try-install-forwarding model (aref objs i) dst)
                             (when won
                               (check (= winner dst))
                               (atomic-add-u64 wins i 1)))))
                       (dotimes (p 40)
                         (let ((pkt (claim-empty-packet pool)))
                           (when pkt
                             (work-packet-push pkt (+ (* id 1000) p))
                             (publish-full-packet pool pkt)))
                         (let ((stolen (steal-full-packet pool)))
                           (when stolen
                             (loop while (nth-value 1 (work-packet-pop stolen)))
                             (return-empty-packet pool stolen)))))))))
      (check (= (* nthreads iters) (mem-atomic-load-u64 mem 0 :acquire)))
      (check (= (* nthreads iters) (mem-atomic-load-u64 mem 8 :acquire)))
      (check (= (1- (ash 1 nthreads)) (mem-atomic-load-u64 mem 16 :acquire)))
      (dotimes (i 64)
        (check (= 1 (aref wins i))))
      (loop for stolen = (steal-full-packet pool)
            while stolen do
              (loop while (nth-value 1 (work-packet-pop stolen)))
              (return-empty-packet pool stolen)))))

;;; ---------------------------------------------------------------------------
;;; 2. Real Canonical G1: Parallel Marking + Parallel Concurrent Refinement
;;; ---------------------------------------------------------------------------
(defun test-mt-g1-parallel-mark-and-concurrent-refinement ()
  (let* ((domain (make-scoped-protection-domain))
         (total 524288)
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :g1 model domain :base 0 :total-bytes total
                                     :region-size 16384 :card-size 256 :grain 16))
         (bar (plan-barriers plan))
         (rvec (make-array 128 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec))
         (done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
         (refined-total (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    ;; Seed a live ring of 128 objects across multiple old regions
    (dotimes (i 128)
      (multiple-value-bind (a ok) (g1-reserve-shared plan 32)
        (assert ok)
        (let ((r (format-raw-object model a 1 1 32)))
          (setf (raw-payload-word model r 0) (+ 100 i)
                (aref rvec i) r))))
    (dotimes (i 128)
      (setf (raw-ref-slot model (aref rvec i) 0) (aref rvec (mod (1+ i) 128))))
    ;; Start concurrent SATB mark
    (with-protection (domain plan)
      (g1-start-concurrent-mark plan roots))
    ;; Run 1 mutator + 2 PARALLEL G1 markers + 2 PARALLEL G1 refinement threads concurrently!
    (run-parallel
     (list
      (cons "g1-mutator"
            (lambda ()
              (dotimes (k 500)
                (let* ((idx (mod k 128))
                       (nxt (mod (+ k 17) 128)))
                  (setf (raw-ref-slot model (aref rvec idx) 0) (aref rvec nxt))))
              (flag-set done 1)))
      (cons "g1-marker-0"
            (lambda ()
              (loop until (and (= 1 (flag-load done))
                               (zerop (g1-concurrent-mark-step plan :budget 32)))
                    do (g1-concurrent-mark-step plan :budget 32))))
      (cons "g1-marker-1"
            (lambda ()
              (loop until (and (= 1 (flag-load done))
                               (zerop (g1-concurrent-mark-step plan :budget 32)))
                    do (g1-concurrent-mark-step plan :budget 32))))
      (cons "g1-refiner-0"
            (lambda ()
              (loop until (= 1 (flag-load done))
                    do (let ((n (g1-refine-step bar :budget 16)))
                         (when (plusp n) (atomic-add-u64 refined-total 0 n))))))
      (cons "g1-refiner-1"
            (lambda ()
              (loop until (= 1 (flag-load done))
                    do (let ((n (g1-refine-step bar :budget 16)))
                         (when (plusp n) (atomic-add-u64 refined-total 0 n))))))))
    (g1-refine-dirty-cards bar)
    (with-protection (domain plan)
      (g1-remark plan roots)
      (g1-cleanup plan)
      (g1-collect-mixed plan roots :max-old-regions 2))
    ;; Verify every live root survived intact!
    (dotimes (i 128)
      (check (= (+ 100 i) (raw-payload-word model (aref rvec i) 0))))
    (collector-collect-major plan roots)
    (dotimes (i 128)
      (check (= (+ 100 i) (raw-payload-word model (aref rvec i) 0))))))

;;; ---------------------------------------------------------------------------
;;; 3. Lock-Free Concurrent Multi-Actor Iso+G1 & Iso+DLG-r (ZERO gc-lock!)
;;; ---------------------------------------------------------------------------
(defun test-mt-iso-g1-and-dlg-r-actors ()
  (dolist (fam '(:iso-g1 :iso-dlg-r))
    (let* ((domain (make-scoped-protection-domain))
           (total 524288)
           (mem (make-flat-memory-space total :base 0))
           (model (if (eq fam :iso-dlg-r)
                      (make-colored-raw-word-model domain mem 0 total)
                      (make-raw-word-model domain mem 0 total)))
           (plan (build-collector-plan fam model domain :base 0 :total-bytes total
                                       :region-size 16384 :card-size 256 :grain 16))
           (nactors 3)
           (actors (loop for i below nactors
                         collect (collector-make-mutator-context plan (intern (format nil "A~D" i) :keyword))))
           (rvecs (loop repeat nactors collect (make-array 8 :initial-element +raw-nil+)))
           (root-objs (mapcar (lambda (v) (make-vector-roots domain v)) rvecs))
           (mbox-addr (iso-reserve-shared plan 64))
           (mbox (format-raw-object model mbox-addr nactors 1 64)))
      (dolist (v rvecs) (setf (aref v 0) mbox))
      ;; All 3 actors allocate, churn, publish, AND call iso-collect-actor SIMULTANEOUSLY with 0 locks!
      (run-parallel
       (loop for idx below nactors
             for act in actors
             for rv in rvecs
             for ro in root-objs
             collect
             (let ((i idx) (actor act) (rvec rv) (roots ro))
               (cons (format nil "iso-~A-~D" fam i)
                     (lambda ()
                       (dotimes (round 15)
                         (multiple-value-bind (a ok) (iso-reserve plan actor 32)
                           (assert ok)
                           (let ((keep (format-raw-object model a 1 1 32)))
                             (setf (raw-payload-word model keep 0) (+ (* i 1000) round)
                                   (aref rvec 1) keep)))
                         (dotimes (g 20)
                           (multiple-value-bind (ga gok) (iso-reserve plan actor 32)
                             (when gok (format-raw-object model ga 1 1 32))))
                         (when (zerop (mod round 5))
                           (multiple-value-bind (pa pok) (iso-reserve plan actor 32)
                             (assert pok)
                             (let ((pub (format-raw-object model pa 1 1 32)))
                               (setf (raw-payload-word model pub 0) (+ 7000 (* i 100) round))
                               (setf (raw-ref-slot model mbox i) pub))))
                         ;; ZERO locks! True parallel actor-local GC!
                         (iso-collect-actor plan actor roots)))))))
      (dotimes (i nactors)
        (let ((val (raw-ref-slot model mbox i)))
          (check (raw-pointer-p val))
          (check (= (+ 7000 (* i 100) 10) (raw-payload-word model val 0)))))
      (check (= 0 (iso-verify-invariants plan))))))

;;; ---------------------------------------------------------------------------
;;; 4. STW-Free Concurrent + Parallel Claimore & Claimore+DLG-r Torture Test!
;;;    - 0 gc-lock, 0 global STW!
;;;    - 3 mutator threads running parallel lock-free nursery MGC/OVC +
;;;      deliberate Dijkstra/Steele cross-SB pointer-hiding swaps
;;;    - SIMULTANEOUSLY with 2 parallel Claimore mature GC worker threads
;;;      reclaiming dead cross-SB cycles across 4+ live Superblocks!
;;; ---------------------------------------------------------------------------
(defun %alloc-claimore-mature (space model mb nrefs payload)
  (let* ((blk (clamsara.claimore::acquire-claimore-block space :role :mature :preferred-mb mb))
         (bytes (* 16 (ceiling (+ 8 (* 8 nrefs) 8) 16))))
    (assert blk () "Failed to acquire mature block in MB ~D" (mb-index mb))
    (multiple-value-bind (addr ok) (clamsara.claimore::block-reserve-bytes space blk bytes)
      (assert ok)
      (let ((ref (format-raw-object model addr nrefs 1 bytes)))
        (setf (raw-payload-word model ref 0) payload)
        (values ref blk)))))

(defun test-mt-claimore-stw-free-concurrent-parallel-and-dlg-r ()
  (dolist (fam '(:claimore :claimore-strong-dlg))
    (let* ((domain (make-scoped-protection-domain))
           (bsize 8192) (bpm 4) (mps 4) (nsb 4)
           (total (* bsize bpm mps nsb))
           (mem (make-flat-memory-space total :base 0))
           (model (if (eq fam :claimore)
                      (make-colored-raw-word-model domain mem 0 total)
                      (make-raw-word-model domain mem 0 total)))
           (plan (build-collector-plan fam model domain :base 0 :total-bytes total
                                       :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
           (space (plan-mature plan))
           (mbs (sb-space-metablocks space))
           (nthr 3)
           (nurseries (loop for i below nthr
                            collect (collector-make-mutator-context plan (intern (format nil "CLM-~D" i) :keyword))))
           (rvecs (loop repeat nthr collect (make-array 8 :initial-element +raw-nil+)))
           (root-objs (mapcar (lambda (v) (make-vector-roots domain v)) rvecs))
           (shared-addr (collector-reserve-shared plan 64))
           (shared-box (format-raw-object model shared-addr nthr 1 64))
           (done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
      ;; Seed 4-SB live chain (S0.M0 -> S1.M0 -> S2.M0 -> S3.M0) so ALL 4 SBs stay LIVE,
      ;; PLUS Dijkstra/Steele pointer-hiding objects (holder-a in S0.M1, holder-b in S3.M1 -> victim in S2.M1),
      ;; PLUS dead 3-SB cycles across S1.M2 <-> S2.M2 <-> S3.M2!
      (multiple-value-bind (l0 _b0) (%alloc-claimore-mature space model (svref mbs 0) 2 1001)
        (declare (ignore _b0))
        (multiple-value-bind (l1 _b1) (%alloc-claimore-mature space model (svref mbs 4) 1 2001)
          (declare (ignore _b1))
          (multiple-value-bind (l2 _b2) (%alloc-claimore-mature space model (svref mbs 8) 1 3001)
            (declare (ignore _b2))
            (multiple-value-bind (l3 _b3) (%alloc-claimore-mature space model (svref mbs 12) 1 4001)
              (declare (ignore _b3))
              (multiple-value-bind (holder-a _ba) (%alloc-claimore-mature space model (svref mbs 1) 2 5001)
                (declare (ignore _ba))
                (multiple-value-bind (holder-b _bb) (%alloc-claimore-mature space model (svref mbs 13) 2 5002)
                  (declare (ignore _bb))
                  (multiple-value-bind (victim _bv) (%alloc-claimore-mature space model (svref mbs 9) 1 5555)
                    (declare (ignore _bv))
                    (multiple-value-bind (c1 bc1) (%alloc-claimore-mature space model (svref mbs 6) 1 9001)
                      (multiple-value-bind (c2 bc2) (%alloc-claimore-mature space model (svref mbs 10) 1 9002)
                        (multiple-value-bind (c3 bc3) (%alloc-claimore-mature space model (svref mbs 14) 1 9003)
                          (setf (raw-ref-slot model l0 0) l1
                                (raw-ref-slot model l1 0) l2
                                (raw-ref-slot model l2 0) l3
                                (raw-ref-slot model l0 1) holder-a
                                (raw-ref-slot model l3 0) holder-b
                                (raw-ref-slot model holder-b 0) victim
                                ;; Dead 3-SB cycle across LIVE SBs!
                                (raw-ref-slot model c1 0) c2
                                (raw-ref-slot model c2 0) c3
                                (raw-ref-slot model c3 0) c1)
                          (let* ((mature-roots (make-vector-roots domain (vector shared-box l0)))
                                 (sink0 (claimore-make-worker-edge-sink))
                                 (sink1 (claimore-make-worker-edge-sink)))
                            (dolist (v rvecs) (setf (aref v 0) shared-box))
                            ;; Start STW-FREE concurrent mature Claimore cycle (NO with-protection!)
                            (claimore-start-concurrent-mature plan mature-roots)
                            ;; Run 3 mutator threads (parallel nurseries + Dijkstra/Steele swap!)
                            ;; SIMULTANEOUSLY with 2 parallel Claimore mature GC workers — ZERO LOCKS, ZERO STW!
                            (run-parallel
                             (append
                              (loop for idx below nthr
                                    for nur in nurseries
                                    for rv in rvecs
                                    for ro in root-objs
                                    collect
                                    (let ((i idx) (nursery nur) (rvec rv) (roots ro))
                                      (cons (format nil "claimore-mut-~A-~D" fam i)
                                            (lambda ()
                                              (dotimes (round 10)
                                                (multiple-value-bind (a ok) (claimore-reserve plan nursery 32)
                                                  (assert ok)
                                                  (let ((live (format-raw-object model a 1 1 32)))
                                                    (setf (raw-payload-word model live 0) (+ 500 (* i 100) round)
                                                          (aref rvec 1) live)))
                                                (dotimes (g 12)
                                                  (multiple-value-bind (ga gok) (claimore-reserve plan nursery 32)
                                                    (when gok (format-raw-object model ga 1 1 32))))
                                                ;; Thread 0 performs deliberate Dijkstra/Steele pointer-hiding swap
                                                ;; mid-cycle: hide victim in S0 holder-a and erase from S3 holder-b!
                                                (when (and (= i 0) (= round 4))
                                                  (setf (raw-ref-slot model holder-a 0) victim
                                                        (raw-ref-slot model holder-b 0) +raw-nil+))
                                                (when (= round 9)
                                                  (setf (raw-ref-slot model shared-box i) (aref rvec 1)))
                                                ;; ZERO locks! True parallel lock-free nursery MGC/OVC!
                                                (claimore-collect-nursery plan nursery roots
                                                                          :mode (if (evenp round) :mgc :ovc)))
                                              (when (= i 0) (flag-set done 1))))))
                              (list
                               (cons (format nil "claimore-gc-0-~A" fam)
                                     (lambda ()
                                       (loop until (and (= 1 (flag-load done))
                                                        (zerop (claimore-mature-worker-step plan :budget 8 :edge-sink sink0)))
                                             do (claimore-mature-worker-step plan :budget 8 :edge-sink sink0))))
                               (cons (format nil "claimore-gc-1-~A" fam)
                                     (lambda ()
                                       (loop until (and (= 1 (flag-load done))
                                                        (zerop (claimore-mature-worker-step plan :budget 8 :edge-sink sink1)))
                                             do (claimore-mature-worker-step plan :budget 8 :edge-sink sink1)))))))
                            ;; STW-free finish: merge parallel worker edges + final drain + epoch grace + reclaim!
                            (let ((free-sb3-before-finish (sb-space-sb-free-count space 3)))
                              (multiple-value-bind (dead-mbs dead-blks merged-leg)
                                  (claimore-finish-concurrent-mature plan mature-roots
                                                                     :worker-edges (list sink0 sink1))
                                (declare (ignore dead-blks merged-leg))
                                ;; Dead 3-SB cycle reclaimed across LIVE superblocks!
                                (check (>= dead-mbs 3))
                                (check (eq (block-role bc1) :free))
                                (check (eq (block-role bc2) :free))
                                (check (eq (block-role bc3) :free))
                                (check (> (sb-space-sb-free-count space 3) free-sb3-before-finish))))
                            ;; Dijkstra/Steele hidden victim SURVIVED 100% intact!
                            (let ((found-victim (raw-ref-slot model holder-a 0)))
                              (check (raw-pointer-p found-victim))
                              (check (= 5555 (raw-payload-word model found-victim 0))))
                            ;; Entire 4-SB live chain intact!
                            (check (= 1001 (raw-payload-word model l0 0)))
                            (check (= 2001 (raw-payload-word model l1 0)))
                            (check (= 3001 (raw-payload-word model l2 0)))
                            (check (= 4001 (raw-payload-word model l3 0)))
                            ;; All 3 threads' shared-box published objects intact (triggers DLG-r read trap on :claimore)!
                            (dotimes (i nthr)
                              (let ((v (raw-ref-slot model shared-box i)))
                                (check (raw-pointer-p v))
                                (check (= (+ 500 (* i 100) 9) (raw-payload-word model v 0)))))
                            ;; Zero invariant errors!
                            (check (= 0 (claimore-verify-invariants plan)))))))))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. C4 Concurrent LVB Self-Healing + Cooperative Relocation on Live Threads
;;; ---------------------------------------------------------------------------
(defun test-mt-c4-concurrent-lvb-and-relocate ()
  (let* ((domain (make-scoped-protection-domain))
         (total 524288)
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :c4 model domain :base 0 :total-bytes total
                                     :region-size 16384 :card-size 256 :grain 16))
         (rvec (make-array 64 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec))
         (done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    (dotimes (i 64)
      (multiple-value-bind (a ok) (c4-reserve plan 32)
        (assert ok)
        (let ((r (format-raw-object model a 1 1 32)))
          (setf (raw-payload-word model r 0) (+ 2000 i)
                (aref rvec i) (c4-alloc-colored-ref plan a))))
      (dotimes (d 8)
        (multiple-value-bind (da dok) (c4-reserve plan 32)
          (when dok (format-raw-object model da 1 1 32)))))
    (dotimes (i 64)
      (setf (raw-ref-slot model (aref rvec i) 0) (aref rvec (mod (1+ i) 64))))
    (c4-start-mark plan roots)
    (run-parallel
     (list
      (cons "c4-reader-1"
            (lambda ()
              (dotimes (k 300)
                (let* ((obj (aref rvec (mod k 64)))
                       (nxt (raw-ref-slot model obj 0)))
                  (check (raw-pointer-p nxt))))
              (flag-set done 1)))
      (cons "c4-marker"
            (lambda ()
              (loop until (and (= 1 (flag-load done))
                               (zerop (c4-mark-step plan :budget 32)))
                    do (c4-mark-step plan :budget 32))))))
    (c4-finish-mark plan roots)
    (flag-set done 0)
    (run-parallel
     (list
      (cons "c4-reloc-reader"
            (lambda ()
              (dotimes (k 300)
                (let* ((obj (aref rvec (mod k 64)))
                       (nxt (raw-ref-slot model obj 0)))
                  (check (raw-pointer-p nxt))))
              (flag-set done 1)))
      (cons "c4-relocator"
            (lambda ()
              (loop until (and (= 1 (flag-load done))
                               (zerop (c4-relocate-step plan :budget 16)))
                    do (c4-relocate-step plan :budget 16))))))
    (c4-finish-relocate plan roots)
    (dotimes (i 64)
      (check (= (+ 2000 i) (raw-payload-word model (aref rvec i) 0))))))

;;; ---------------------------------------------------------------------------
;;; 6. LXR Concurrent Coalescing Barrier Writes + RC + SATB Cycle Backup Trace
;;; ---------------------------------------------------------------------------
(defun test-mt-lxr-coalescing-and-backup-trace ()
  (let* ((domain (make-scoped-protection-domain))
         (total 262144)
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :lxr model domain :base 0 :total-bytes total
                                     :block-size 4096 :line-size 256 :grain 16))
         (rvec (make-array 64 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (let ((leaves (make-array 64)))
      (dotimes (i 64)
        (let ((h (format-raw-object model (lxr-reserve plan 32) 1 1 32))
              (lf (format-raw-object model (lxr-reserve plan 32) 1 1 32)))
          (setf (raw-payload-word model h 0) (+ 3000 i)
                (raw-payload-word model lf 0) (+ 4000 i)
                (aref rvec i) h
                (aref leaves i) lf)))
      (run-parallel
       (loop for tid below 4
             collect
             (let ((id tid))
               (cons (format nil "lxr-mut-~D" id)
                     (lambda ()
                       (dotimes (round 50)
                         (loop for idx from (* id 16) below (* (1+ id) 16) do
                           (setf (raw-ref-slot model (aref rvec idx) 0) (aref leaves idx))
                           (setf (raw-ref-slot model (aref rvec idx) 0) +raw-nil+)))
                       (loop for idx from (* id 16) below (* (1+ id) 16) do
                         (setf (raw-ref-slot model (aref rvec idx) 0) (aref leaves idx))))))))
      (dotimes (k 30)
        (let ((a (format-raw-object model (lxr-reserve plan 32) 1 1 32))
              (b (format-raw-object model (lxr-reserve plan 32) 1 1 32)))
          (setf (raw-ref-slot model a 0) b
                (raw-ref-slot model b 0) a)))
      (collector-collect-minor plan roots)
      (collector-collect-major plan roots)
      (check (= 128 (collector-live-count plan)))
      (dotimes (i 64)
        (check (= (+ 3000 i) (raw-payload-word model (aref rvec i) 0)))
        (check (= (+ 4000 i) (raw-payload-word model (raw-ref-slot model (aref rvec i) 0) 0)))))))

(defun run ()
  (let ((*checks* 0))
    (test-mt-atomics-forwarding-and-work-packets)
    (test-mt-g1-parallel-mark-and-concurrent-refinement)
    (test-mt-iso-g1-and-dlg-r-actors)
    (test-mt-claimore-stw-free-concurrent-parallel-and-dlg-r)
    (test-mt-c4-concurrent-lvb-and-relocate)
    (test-mt-lxr-coalescing-and-backup-trace)
    (report "Clamsara v21+ Lock-Free & STW-Free Multi-Threaded OS-Thread Stress Suite")))
