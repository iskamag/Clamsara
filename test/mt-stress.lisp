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
;;; Portable OS-Thread Helpers (Live SBCL + CCL OS threads!)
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
;;; 1. Hardware Atomics + Lock-Free Forwarding + Work-Packet Ring Contention
;;; ---------------------------------------------------------------------------
(defun test-mt-atomics-forwarding-and-work-packets ()
  (let* ((nthreads 4)
         (iters 2000)
         (mem (make-flat-memory-space 65536 :base 0))
         (domain (make-scoped-protection-domain))
         (model (make-raw-word-model domain mem 0 65536))
         (pool (make-work-packet-pool :packet-count 64 :packet-capacity 32))
         (wins (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)))
    ;; Allocate 64 objects for lock-free forwarding races
    (let ((objs (make-array 64)))
      (dotimes (i 64)
        (setf (aref objs i) (format-raw-object model (+ 4096 (* i 64)) 1 1 64)))
      (run-parallel
       (loop for tid below nthreads
             collect
             (let ((id tid))
               (cons (format nil "atomic-~D" id)
                     (lambda ()
                       ;; Contended fetch-add on word 0 + CAS loop on word 8 + atomic-or on word 16
                       (dotimes (k iters)
                         (mem-fetch-add-u64 mem 0 1 :acq-rel)
                         (loop for old = (mem-atomic-load-u64 mem 8 :acquire)
                               until (nth-value 1 (mem-cas-u64 mem 8 old (1+ old) :acq-rel))))
                       (mem-atomic-or-u64 mem 16 (ash 1 id) :release)
                       ;; Contended lock-free forwarding race across all 64 objects
                       (dotimes (i 64)
                         (let ((dst (+ 32768 (* id 8192) (* i 64))))
                           (multiple-value-bind (winner won) (try-install-forwarding model (aref objs i) dst)
                             (when won
                               (check (= winner dst))
                               (atomic-add-u64 wins i 1)))))
                       ;; Work-packet pool claim/publish/steal/return contention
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
      ;; Exactly ONE thread won each of the 64 forwarding slots!
      (dotimes (i 64)
        (check (= 1 (aref wins i))))
      (loop for stolen = (steal-full-packet pool)
            while stolen do
              (loop while (nth-value 1 (work-packet-pop stolen)))
              (return-empty-packet pool stolen)))))

;;; ---------------------------------------------------------------------------
;;; 2. G1 Concurrent SATB Marking + Card Refinement + Young Evacuation
;;; ---------------------------------------------------------------------------
(defun test-mt-g1-concurrent-mark-and-refinement ()
  (let* ((domain (make-scoped-protection-domain))
         (total 524288)
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :g1 model domain :base 0 :total-bytes total
                                     :region-size 16384 :card-size 256 :grain 16))
         (rvec (make-array 128 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec))
         (done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    ;; Seed a live ring of 128 objects in old space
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
    ;; Run concurrent mutator + concurrent marker + concurrent refiner threads!
    (run-parallel
     (list
      (cons "g1-mutator"
            (lambda ()
              (dotimes (k 400)
                (let* ((idx (mod k 128))
                       (nxt (mod (+ k 7) 128)))
                  (setf (raw-ref-slot model (aref rvec idx) 0) (aref rvec nxt))))
              (flag-set done 1)))
      (cons "g1-marker"
            (lambda ()
              (loop until (and (= 1 (flag-load done))
                               (zerop (g1-concurrent-mark-step plan :budget 32)))
                    do (g1-concurrent-mark-step plan :budget 32))))
      (cons "g1-refiner"
            (lambda ()
              (let ((bar (plan-barriers plan)))
                (loop until (= 1 (flag-load done))
                      do (g1-refine-dirty-cards bar)))))))
    (with-protection (domain plan)
      (g1-remark plan roots)
      (g1-cleanup plan))
    ;; Verify every live root survived intact!
    (dotimes (i 128)
      (check (= (+ 100 i) (raw-payload-word model (aref rvec i) 0))))
    (collector-collect-major plan roots)
    (dotimes (i 128)
      (check (= (+ 100 i) (raw-payload-word model (aref rvec i) 0))))))

;;; ---------------------------------------------------------------------------
;;; 3. Iso+G1 & Iso+DLG-r Multi-Actor Concurrent Allocation + Local GCs + Publish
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
           ;; Shared mailbox object for cross-actor publication
           (mbox-addr (iso-reserve-shared plan 64))
           (mbox (format-raw-object model mbox-addr nactors 1 64))
           (gc-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
      (dolist (v rvecs) (setf (aref v 0) mbox))
      ;; Each actor thread allocates private objects, churns garbage, publishes into its own
      ;; mbox slot, and runs scoped actor-local GCs while sibling actors concurrently mutate!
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
                         ;; Private garbage
                         (dotimes (g 20)
                           (multiple-value-bind (ga gok) (iso-reserve plan actor 32)
                             (when gok (format-raw-object model ga 1 1 32))))
                         ;; Publish every 5 rounds into mbox[i]
                         (when (zerop (mod round 5))
                           (multiple-value-bind (pa pok) (iso-reserve plan actor 32)
                             (assert pok)
                             (let ((pub (format-raw-object model pa 1 1 32)))
                               (setf (raw-payload-word model pub 0) (+ 7000 (* i 100) round))
                               (setf (raw-ref-slot model mbox i) pub))))
                         ;; Scoped actor-local GC (siblings keep allocating & mutating concurrently!)
                         (with-spin-lock (gc-lock)
                           (iso-collect-actor plan actor roots))))))))
      ;; Verify sibling reads of mbox slots + zero isolation violations!
      (dotimes (i nactors)
        (let ((val (raw-ref-slot model mbox i)))
          (check (raw-pointer-p val))
          (check (= (+ 7000 (* i 100) 10) (raw-payload-word model val 0)))))
      (check (= 0 (iso-verify-invariants plan))))))

;;; ---------------------------------------------------------------------------
;;; 4. Claimore & Claimore+DLG-r Multi-Thread Nurseries + Cross-SB Barrier + Mature
;;; ---------------------------------------------------------------------------
(defun test-mt-claimore-and-dlg-r ()
  (dolist (fam '(:claimore :claimore-dlg-r))
    (let* ((domain (make-scoped-protection-domain))
           (bsize 8192) (bpm 4) (mps 2) (nsb 4)
           (total (* bsize bpm mps nsb))
           (mem (make-flat-memory-space total :base 0))
           (model (if (eq fam :claimore-dlg-r)
                      (make-colored-raw-word-model domain mem 0 total)
                      (make-raw-word-model domain mem 0 total)))
           (plan (build-collector-plan fam model domain :base 0 :total-bytes total
                                       :block-size bsize :blocks-per-mb bpm :mbs-per-sb mps))
           (nthr 3)
           (nurseries (loop for i below nthr
                            collect (collector-make-mutator-context plan (intern (format nil "CLM-~D" i) :keyword))))
           (rvecs (loop repeat nthr collect (make-array 8 :initial-element +raw-nil+)))
           (root-objs (mapcar (lambda (v) (make-vector-roots domain v)) rvecs))
           (shared-addr (collector-reserve-shared plan 64))
           (shared-box (format-raw-object model shared-addr nthr 1 64))
           (gc-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
      (dolist (v rvecs) (setf (aref v 0) shared-box))
      ;; 3 threads allocate concurrently in their own Claimore nurseries, mutate shared-box
      ;; (triggering source-local Claimore barrier + DLG-r guard barrier), and run scoped MGC/OVC!
      (run-parallel
       (loop for idx below nthr
             for nur in nurseries
             for rv in rvecs
             for ro in root-objs
             collect
             (let ((i idx) (nursery nur) (rvec rv) (roots ro))
               (cons (format nil "claimore-~A-~D" fam i)
                     (lambda ()
                       (dotimes (round 10)
                         (multiple-value-bind (a ok) (claimore-reserve plan nursery 32)
                           (assert ok)
                           (let ((live (format-raw-object model a 1 1 32)))
                             (setf (raw-payload-word model live 0) (+ 500 (* i 100) round)
                                   (aref rvec 1) live)))
                         (dotimes (g 15)
                           (multiple-value-bind (ga gok) (claimore-reserve plan nursery 32)
                             (when gok (format-raw-object model ga 1 1 32))))
                         ;; Store into shared-box[i] (for :claimore-dlg-r guards lazily!)
                         (when (= round 9)
                           (setf (raw-ref-slot model shared-box i) (aref rvec 1)))
                         ;; Scoped nursery MGC/OVC while sibling threads keep mutating concurrently!
                         (with-spin-lock (gc-lock)
                           (claimore-collect-nursery plan nursery roots
                                                     :mode (if (evenp round) :mgc :ovc)))))))))
      ;; Cross-thread read of every shared-box[i] (triggers DLG-r lazy promotion for :claimore-dlg-r!)
      (dotimes (i nthr)
        (let ((v (raw-ref-slot model shared-box i)))
          (check (raw-pointer-p v))
          (check (= (+ 500 (* i 100) 9) (raw-payload-word model v 0)))))
      ;; Combined global root vector -> mature Claimore collection + full invariant audit!
      (let* ((all-roots (make-vector-roots domain (vector shared-box))))
        (collector-collect-major plan all-roots)
        (check (= 0 (claimore-verify-invariants plan)))
        (dotimes (i nthr)
          (let ((v (raw-ref-slot model (aref (root-values all-roots) 0) i)))
            (check (= (+ 500 (* i 100) 9) (raw-payload-word model v 0)))))))))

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
    ;; Allocate 64 live objects across multiple regions with sparse dead neighbors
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
    ;; Start C4 mark -> run concurrent LVB mutators + concurrent marker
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
    ;; Concurrent cooperative relocation + live reader LVB healing!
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
    ;; Every single live object intact after concurrent C4 mark + relocate!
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
    ;; Pre-allocate 64 persistent holders and 64 leaves
    (let ((leaves (make-array 64)))
      (dotimes (i 64)
        (let ((h (format-raw-object model (lxr-reserve plan 32) 1 1 32))
              (lf (format-raw-object model (lxr-reserve plan 32) 1 1 32)))
          (setf (raw-payload-word model h 0) (+ 3000 i)
                (raw-payload-word model lf 0) (+ 4000 i)
                (aref rvec i) h
                (aref leaves i) lf)))
      ;; 4 threads concurrently hammer LXR coalescing write barrier across disjoint holder partitions!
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
                       ;; Re-attach final live leaf
                       (loop for idx from (* id 16) below (* (1+ id) 16) do
                         (setf (raw-ref-slot model (aref rvec idx) 0) (aref leaves idx))))))))
      ;; Create unreachable cycles too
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
    (test-mt-g1-concurrent-mark-and-refinement)
    (test-mt-iso-g1-and-dlg-r-actors)
    (test-mt-claimore-and-dlg-r)
    (test-mt-c4-concurrent-lvb-and-relocate)
    (test-mt-lxr-coalescing-and-backup-trace)
    (report "Clamsara v21 Live Multi-Threaded OS-Thread Stress Suite (Gate 7.2)")))
