(defpackage #:clamsara.mt-stress-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.raw-metadata #:clamsara.concurrency #:clamsara.regions
        #:clamsara.g1 #:clamsara.iso #:clamsara.claimore
        #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.mt-stress-tests)

#+sb-thread
(defun run-parallel (nthreads worker-fn)
  "Launch NTHREADS real OS threads synchronized at an atomic start gate and join all results."
  (let* ((sync (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
         (errors nil)
         (err-lock (sb-thread:make-mutex :name "mt-err-lock"))
         (results (make-array nthreads :initial-element nil))
         (threads nil))
    (declare (type (simple-array (unsigned-byte 64) (2)) sync))
    (dotimes (tid nthreads)
      (let ((id tid))
        (push (sb-thread:make-thread
               (lambda ()
                 (loop
                   (let* ((old (aref sync 0))
                          (prev (sb-ext:cas (aref sync 0) old (1+ old))))
                     (when (= prev old) (return))))
                 (loop
                   (sb-thread:barrier (:memory))
                   (when (= 1 (aref sync 1)) (return))
                   (sb-thread:thread-yield))
                 (handler-case
                     (setf (svref results id) (funcall worker-fn id))
                   (error (e)
                     (sb-thread:with-mutex (err-lock)
                       (push (cons id (princ-to-string e)) errors)))))
               :name (format nil "clamsara-mt-~D" id))
              threads)))
    (loop
      (sb-thread:barrier (:memory))
      (when (= (aref sync 0) nthreads) (return))
      (sb-thread:thread-yield))
    (sb-ext:cas (aref sync 1) 0 1)
    (sb-thread:barrier (:memory))
    (dolist (th threads) (sb-thread:join-thread th))
    (when errors
      (error "Multi-threaded worker failure(s): ~S" errors))
    results))

#+sb-thread
(defun test-mt-forwarding-cas-storm ()
  "8 OS threads racing TRY-INSTALL-FORWARDING (hardware lock cmpxchg) on 4,096 shared objects."
  (let* ((nthreads 8)
         (nobjects 4096)
         (span 32)
         (src-bytes (* nobjects span))
         (slab-bytes (* nobjects span))
         (total (+ src-bytes (* nthreads slab-bytes)))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base #x100000000))
         (model (make-raw-word-model domain mem #x100000000 (+ #x100000000 total)))
         (refs (make-array nobjects :element-type '(unsigned-byte 64) :initial-element 0))
         (observed (make-array (list nthreads nobjects) :element-type '(unsigned-byte 64) :initial-element 0)))
    (dotimes (i nobjects)
      (let* ((addr (+ #x100000000 (* i span)))
             (ref (format-raw-object model addr 1 2 span)))
        (setf (mem-u64 mem (+ addr 16)) (+ #xbeef0000 i)
              (aref refs i) ref)))
    (let ((wins (run-parallel
                 nthreads
                 (lambda (tid)
                   (let ((slab-base (+ #x100000000 src-bytes (* tid slab-bytes)))
                         (my-wins 0))
                     ;; Permute visitation order slightly per thread to maximize contention!
                     (dotimes (k nobjects my-wins)
                       (let* ((i (mod (+ k (* tid 509)) nobjects))
                              (ref (aref refs i))
                              (dest (+ slab-base (* i span))))
                         (copy-object model ref dest)
                         (multiple-value-bind (winner won) (try-install-forwarding model ref dest)
                           (setf (aref observed tid i) winner)
                           (when won (incf my-wins))))))))))
      ;; Sum of winners across all 8 threads MUST be EXACTLY nobjects!
      (let ((total-wins 0))
        (dotimes (tid nthreads) (incf total-wins (svref wins tid)))
        (check (= total-wins nobjects)))
      ;; Every thread MUST agree on the exact canonical winning destination & payload!
      (dotimes (i nobjects)
        (let ((canon (aref observed 0 i)))
          (check (>= canon (+ #x100000000 src-bytes)))
          (check (= (mem-u64 mem (+ canon 16)) (+ #xbeef0000 i)))
          (dotimes (tid nthreads)
            (check (= (aref observed tid i) canon))))))))

#+sb-thread
(defun test-mt-raw-bit-marks-claim-storm ()
  "8 OS threads racing TRACE-CLAIM-OBJECT (hardware CAS bit-plane-atomic-set) on 16,384 objects."
  (let* ((nthreads 8)
         (nobjects 16384)
         (grain 16)
         (heap-bytes (* nobjects grain))
         (meta-bytes (* 4 (ceiling nobjects 8)))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space (+ heap-bytes meta-bytes) :base 0))
         (model (make-raw-word-model domain mem 0 heap-bytes))
         (alloc (make-bump-allocator model 0 heap-bytes))
         (marks (make-raw-bit-marks mem heap-bytes alloc)))
    (clear-marks marks)
    (let ((claims (run-parallel
                   nthreads
                   (lambda (tid)
                     (let ((my-firsts 0))
                       (dotimes (k nobjects my-firsts)
                         (let* ((i (mod (+ k (* tid 2053)) nobjects))
                                (addr (* i grain)))
                           (when (eq (trace-claim-object marks addr) :first)
                             (incf my-firsts)))))))))
      (let ((total-firsts 0))
        (dotimes (tid nthreads) (incf total-firsts (svref claims tid)))
        ;; EXACTLY ONE :FIRST claim per object across all 8 threads!
        (check (= total-firsts nobjects)))
      (dotimes (i nobjects)
        (check (marked-p marks (* i grain)))))))

#+sb-thread
(defun test-mt-barrier-cas-and-healing-storm ()
  "8 OS threads racing BARRIER-CAS-REFERENCE + HEALING-READ-BARRIER + real VA-CARD-BARRIER & SATB."
  (let* ((nthreads 8)
         (iters 5000)
         (domain (make-scoped-protection-domain))
         (heap-bytes 4096)
         (card-bytes 64)
         (mem (make-flat-memory-space (+ heap-bytes card-bytes) :base 0))
         (model (make-raw-word-model domain mem 0 heap-bytes))
         (alloc (make-bump-allocator model 0 heap-bytes))
         (card-barrier (make-va-card-barrier mem heap-bytes alloc :card-size 64))
         (read-barrier (make-instance 'healing-read-barrier :space mem))
         (counter-addr 64)
         (heal-src (format-raw-object model 128 1 1 32))
         (heal-dst (format-raw-object model 192 1 1 32))
         (other-obj (format-raw-object model 320 1 1 32))
         (heal-slot 256)
         (fail-cas-slot 384))
    (bind-write-barrier model card-barrier)
    (clear-dirty-objects card-barrier)
    (setf (mem-u64 mem counter-addr) (encode-raw-fixnum 0)
          (mem-u64 mem (+ 192 16)) #x9ea1ed01
          (mem-u64 mem heal-slot) heal-src
          (mem-u64 mem fail-cas-slot) heal-src)
    (try-install-forwarding model heal-src 192)
    ;; Verify failed BARRIER-CAS-REFERENCE heals forwarded observed pointer & NEVER triggers SATB/card!
    (let ((satb (make-satb-buffer 16)))
      (multiple-value-bind (observed won)
          (barrier-cas-reference card-barrier model fail-cas-slot other-obj other-obj
                                 :order :acq-rel :satb-buffer satb :read-barrier read-barrier)
        (check (not won))
        (check (= observed heal-dst))
        (check (= (mem-u64 mem fail-cas-slot) heal-dst))
        (check (zerop (satb-buffer-count satb)))
        (check (zerop (mem-u8 mem (+ heap-bytes (ash fail-cas-slot -6)))))))
    ;; 8 threads concurrently increment the tagged fixnum counter via barrier-cas-reference
    ;; WITH a live VA-CARD-BARRIER AND race to heal heal-slot via healing-read-barrier!
    (let ((results (run-parallel
                    nthreads
                    (lambda (tid)
                      (declare (ignore tid))
                      (let ((healed (barrier-read read-barrier model heal-slot))
                            (wins 0))
                        (dotimes (k iters (cons wins healed))
                          (loop
                            (let* ((cur (mem-atomic-load-u64 mem counter-addr :acquire))
                                   (next (encode-raw-fixnum (1+ (decode-raw-fixnum cur)))))
                              (multiple-value-bind (old won)
                                  (barrier-cas-reference card-barrier model counter-addr cur next
                                                         :order :acq-rel :read-barrier read-barrier)
                                (declare (ignore old))
                                (when won
                                  (incf wins)
                                  (return)))))))))))
      ;; Exact linearizable counter total: 8 * 5000 = 40,000, and card dirtied!
      (check (= (decode-raw-fixnum (mem-u64 mem counter-addr)) (* nthreads iters)))
      (check (= 1 (mem-u8 mem (+ heap-bytes (ash counter-addr -6)))))
      ;; Slot healed to canonical destination!
      (check (= (mem-u64 mem heal-slot) heal-dst))
      (dotimes (tid nthreads)
        (check (= (car (svref results tid)) iters))
        (check (= (cdr (svref results tid)) heal-dst))))))

#+sb-thread
(defun test-mt-subword-no-tearing-and-sim-atomics ()
  "8 OS threads writing adjacent bytes in shared 64-bit words (C2.1) + simulated-memory-space
hardware CAS/fetch-add on high-half VA #xFFFF800000000000 (C2.2)."
  (let* ((nthreads 8)
         (nwords 512)
         (mem (make-flat-memory-space (* nwords 8) :base 0)))
    ;; Thread tid owns byte lane `tid` (0..7) in EVERY 64-bit word! Zero tearing allowed!
    (run-parallel
     nthreads
     (lambda (tid)
       (dotimes (pass 4)
         (dotimes (w nwords)
           (setf (mem-u8 mem (+ (* w 8) tid)) (logand (+ (* 17 tid) w pass 1) #xff))))))
    (dotimes (w nwords)
      (dotimes (tid nthreads)
        (check (= (mem-u8 mem (+ (* w 8) tid)) (logand (+ (* 17 tid) w 3 1) #xff))))))
  ;; High-half simulated-memory-space hardware atomics (fetch-add + adjacent-byte writes)!
  (let* ((nthreads 8)
         (iters 2000)
         (va #xffff800000000000)
         (sim (make-simulated-memory-space :page-size 4096)))
    (reserve-va-range sim va 4096)
    (commit-pages sim va 4096 :protection :rw)
    (run-parallel
     nthreads
     (lambda (tid)
       (dotimes (k iters)
         (mem-fetch-add-u64 sim va 1 :acq-rel))
       (setf (mem-u8 sim (+ va 64 tid)) (+ #xa0 tid))))
    (check (= (mem-atomic-load-u64 sim va :acquire) (* nthreads iters)))
    (dotimes (tid nthreads)
      (check (= (mem-u8 sim (+ va 64 tid)) (+ #xa0 tid))))))

#+sb-thread
(defun test-mt-parallel-work-packet-trace ()
  "4 OS threads tracing a 8,192-node cyclic/DAG graph in parallel using WORK-PACKET-POOL
and lock-free hardware atomic RAW-BIT-MARKS claiming."
  (let* ((nthreads 4)
         (nnodes 8192)
         (span 32)
         (heap-bytes (* nnodes span))
         (meta-bytes (* 4 (ceiling nnodes 8)))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space (+ heap-bytes meta-bytes) :base 0))
         (model (make-raw-word-model domain mem 0 heap-bytes))
         (alloc (make-bump-allocator model 0 heap-bytes))
         (marks (make-raw-bit-marks mem heap-bytes alloc))
         (pool (make-work-packet-pool :packet-count 512 :packet-capacity 64))
         (coord (make-termination-coordinator pool))
         (pool-lock (sb-thread:make-mutex :name "work-packet-pool-lock")))
    (clear-marks marks)
    ;; Build a connected graph of all 8,192 nodes (each node i -> (i+1) mod N and (i*3+7) mod N).
    (dotimes (i nnodes)
      (let* ((addr (* i span))
             (next1 (tag-raw-pointer (* (mod (1+ i) nnodes) span)))
             (next2 (tag-raw-pointer (* (mod (+ (* i 3) 7) nnodes) span))))
        (format-raw-object model addr 2 1 span)
        (setf (mem-u64 mem (+ addr 8)) next1
              (mem-u64 mem (+ addr 16)) next2)))
    ;; Seed root 0 into one full packet.
    (let ((seed-pkt (claim-empty-packet pool)))
      (trace-claim-object marks 0)
      (work-packet-push seed-pkt 0)
      (publish-full-packet pool seed-pkt))
    (let ((counts (run-parallel
                   nthreads
                   (lambda (tid)
                     (declare (ignore tid))
                     (let ((scanned 0)
                           (out-pkt nil))
                       (loop
                         (let ((in-pkt (sb-thread:with-mutex (pool-lock)
                                         (let ((p (steal-full-packet pool)))
                                           (when p (worker-enter coord))
                                           p))))
                           (if (null in-pkt)
                               (progn
                                 (when (sb-thread:with-mutex (pool-lock)
                                         (and (null out-pkt) (work-terminated-p coord)))
                                   (return scanned))
                                 (when out-pkt
                                   (sb-thread:with-mutex (pool-lock)
                                     (if (plusp (work-packet-count out-pkt))
                                         (publish-full-packet pool out-pkt)
                                         (return-empty-packet pool out-pkt))
                                     (setf out-pkt nil)))
                                 (sb-thread:thread-yield))
                               (progn
                                 (loop
                                   (multiple-value-bind (addr ok) (work-packet-pop in-pkt)
                                     (unless ok (return))
                                     (incf scanned)
                                     (dotimes (s 2)
                                       (let ((child-word (mem-u64 mem (+ addr 8 (ash s 3)))))
                                         (multiple-value-bind (caddr ptr) (reference-address model child-word)
                                           (when (and ptr (eq (trace-claim-object marks caddr) :first))
                                             (unless out-pkt
                                               (setf out-pkt (sb-thread:with-mutex (pool-lock)
                                                               (claim-empty-packet pool))))
                                             (unless (work-packet-push out-pkt caddr)
                                               (sb-thread:with-mutex (pool-lock)
                                                 (publish-full-packet pool out-pkt)
                                                 (setf out-pkt (claim-empty-packet pool)))
                                               (work-packet-push out-pkt caddr))))))))
                                 (sb-thread:with-mutex (pool-lock)
                                   (return-empty-packet pool in-pkt)
                                   (when (and out-pkt (plusp (work-packet-count out-pkt)))
                                     (publish-full-packet pool out-pkt)
                                     (setf out-pkt nil))
                                   (worker-leave coord)))))))))))
      ;; Every single one of the 8,192 nodes MUST be scanned EXACTLY ONCE across all 4 threads!
      (let ((total-scanned 0))
        (dotimes (tid nthreads) (incf total-scanned (svref counts tid)))
        (check (= total-scanned nnodes)))
      (dotimes (i nnodes)
        (check (marked-p marks (* i span)))))))

#+sb-thread
(defun test-mt-concurrent-iso-actors ()
  "4 OS threads (4 Iso+G1 actors) running concurrently: Actor 0 runs 40 scoped iso-collect-local
pauses while Actors 1..3 concurrently allocate and mutate private chains in their own :LOCAL regions!"
  (let* ((nthreads 4)
         (rsize 4096)
         (rcount 64)
         (total (* rsize rcount))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (_ (bind-write-barrier model barrier))
         (iso (make-iso-g1-collector rspace barrier :max-eden-regions 2))
         (actors (make-array nthreads))
         (root-objs (make-array nthreads))
         ;; Mutex serializes shared region-space reservation & stop-table updates;
         ;; object formatting, payload mutation, and private chaining run concurrently across OS threads!
         (region-lock (sb-thread:make-mutex :name "iso-region-lock")))
    (declare (ignore _))
    (dotimes (i nthreads)
      (setf (svref actors i) (iso-register-actor iso (make-iso-actor i :max-local-regions 4))
            (svref root-objs i) (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    ;; Pre-seed each actor with its own starting :LOCAL region so bump allocs run lock-free.
    (dotimes (i nthreads)
      (let ((a (iso-reserve iso (svref actors i) 32)))
        (setf (aref (root-values (svref root-objs i)) 0) (format-raw-object model a 1 1 32))))
    (run-parallel
     nthreads
     (lambda (tid)
       (let ((actor (svref actors tid))
             (roots (svref root-objs tid)))
         (dotimes (round 40)
           (setf (aref (root-values roots) 0) +raw-nil+)
           (dotimes (j 20)
             (let ((addr (sb-thread:with-mutex (region-lock)
                           (or (iso-reserve iso actor 32)
                               (progn
                                 (iso-collect-local iso actor roots)
                                 (iso-reserve iso actor 32 :allow-grow t))))))
               (let ((obj (format-raw-object model addr 1 1 32))
                     (prev-head (aref (root-values roots) 0)))
                 (setf (mem-u64 mem (+ addr 16)) (+ (* tid 100000) (* round 100) j))
                 (mutator-store-reference model (+ addr 8) prev-head)
                 (setf (aref (root-values roots) 0) obj))))
           ;; Actor 0 aggressively runs independent scoped local GC every round!
           (when (zerop tid)
             (sb-thread:with-mutex (region-lock)
               (iso-collect-local iso actor roots)))))))
    ;; Verify every actor's final 20-node private chain AND Strong DLG = 0!
    (dotimes (tid nthreads)
      (let ((cur (aref (root-values (svref root-objs tid)) 0))
            (cnt 0))
        (loop while (/= cur +raw-nil+) do
          (check (= (raw-payload-word model cur 0) (+ (* tid 100000) (* 39 100) (- 19 cnt))))
          (setf cur (raw-ref-slot model cur 0))
          (incf cnt))
        (check (= cnt 20))))
    (check (zerop (iso-verify-strong-dlg iso
                    :actor-roots (loop for i below nthreads
                                       collect (cons (svref actors i) (svref root-objs i))))))))

(defun run ()
  (let ((*checks* 0))
    #+sb-thread
    (progn
      (test-mt-forwarding-cas-storm)
      (test-mt-raw-bit-marks-claim-storm)
      (test-mt-barrier-cas-and-healing-storm)
      (test-mt-subword-no-tearing-and-sim-atomics)
      (test-mt-parallel-work-packet-trace)
      (test-mt-concurrent-iso-actors))
    (report "Clamsara live multi-threaded SBCL hardware-atomic stress suite")))
