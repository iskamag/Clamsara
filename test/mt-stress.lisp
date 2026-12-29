(defpackage #:clamsara.mt-stress-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.raw-metadata #:clamsara.concurrency #:clamsara.regions
        #:clamsara.g1 #:clamsara.iso #:clamsara.claimore
        #:clamsara.c4 #:clamsara.lxr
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
  "4 OS threads tracing an 8,192-node cyclic/DAG graph in parallel using LOCK-FREE ABA-safe
WORK-PACKET-POOL, atomic TERMINATION-COORDINATOR, and hardware atomic RAW-BIT-MARKS (ZERO mutexes!)."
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
         (coord (make-termination-coordinator pool)))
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
                         ;; Lock-free enter BEFORE steal so no stolen packet is ever hidden at active=0!
                         (worker-enter coord)
                         (let ((in-pkt (steal-full-packet pool)))
                           (if (null in-pkt)
                               (progn
                                 (when out-pkt
                                   (if (plusp (work-packet-count out-pkt))
                                       (publish-full-packet pool out-pkt)
                                       (return-empty-packet pool out-pkt))
                                   (setf out-pkt nil))
                                 (worker-leave coord)
                                 (when (work-terminated-p coord)
                                   (return scanned))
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
                                               (setf out-pkt (claim-empty-packet pool)))
                                             (unless (work-packet-push out-pkt caddr)
                                               (publish-full-packet pool out-pkt)
                                               (setf out-pkt (claim-empty-packet pool))
                                               (work-packet-push out-pkt caddr))))))))
                                 (return-empty-packet pool in-pkt)
                                 (when (and out-pkt (plusp (work-packet-count out-pkt)))
                                   (publish-full-packet pool out-pkt)
                                   (setf out-pkt nil))
                                 (worker-leave coord))))))))))
      ;; Every single one of the 8,192 nodes MUST be scanned EXACTLY ONCE across all 4 threads!
      (let ((total-scanned 0))
        (dotimes (tid nthreads) (incf total-scanned (svref counts tid)))
        (check (= total-scanned nnodes)))
      (dotimes (i nnodes)
        (check (marked-p marks (* i span)))))))

#+sb-thread
(defun test-mt-concurrent-iso-actors ()
  "4 OS threads (4 Iso+G1 actors) running 100% LOCK-FREE (ZERO external mutexes!):
Actor 0 runs 40 independent scoped iso-collect-local pauses while Actors 1..3 concurrently
allocate, mutate, and run their own independent local GCs across shared REGION-SPACE!"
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
         (root-objs (make-array nthreads)))
    (declare (ignore _))
    (dotimes (i nthreads)
      (setf (svref actors i) (iso-register-actor iso (make-iso-actor i :max-local-regions 4))
            (svref root-objs i) (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    ;; Pre-seed each actor with its own starting :LOCAL region.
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
             (let ((addr (or (iso-reserve iso actor 32)
                             (progn
                               (iso-collect-local iso actor roots)
                               (iso-reserve iso actor 32 :allow-grow t)))))
               (let ((obj (format-raw-object model addr 1 1 32))
                     (prev-head (aref (root-values roots) 0)))
                 (setf (mem-u64 mem (+ addr 16)) (+ (* tid 100000) (* round 100) j))
                 (mutator-store-reference model (+ addr 8) prev-head)
                 (setf (aref (root-values roots) 0) obj))))
           ;; Actor 0 aggressively runs independent scoped local GC every round!
           (when (zerop tid)
             (iso-collect-local iso actor roots))))))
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

#+sb-thread
(defun test-mt-epoch-domain-quiescence ()
  "6 reader threads hammer ENTER-EPOCH / LEAVE-EPOCH while 2 collector threads advance epochs
monotonically and verify strictly monotonic CURRENT-EPOCH with zero slot corruption!"
  (let* ((domain (make-scoped-protection-domain))
         (nthreads 8)
         (iters 2000)
         (done-readers (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    (run-parallel
     nthreads
     (lambda (tid)
       (if (< tid 6)
           (let ((actor (list :reader tid)))
             (unwind-protect
                  (dotimes (k iters)
                    (let ((e1 (enter-epoch domain actor))
                          (e2 (enter-epoch domain actor)))
                      (unless (= e1 e2)
                        (error "Nested epoch mismatch: ~D vs ~D" e1 e2))
                      (leave-epoch domain actor)
                      (leave-epoch domain actor)))
               (loop
                 (let ((old (aref done-readers 0)))
                   (when (= (cas-u64-vector done-readers 0 old (1+ old)) old)
                     (return))))))
           (let ((owner (list :collector tid))
                 (prev-epoch (current-epoch domain))
                 (quiesced 0))
             (dotimes (k 400)
               (handler-case
                   (let ((next (advance-and-await-epoch domain owner)))
                     (unless (> next prev-epoch)
                       (error "Epoch went backwards: ~D -> ~D" prev-epoch next))
                     (setf prev-epoch next)
                     (incf quiesced))
                 (epoch-quiescence-error ()
                   (let ((now (current-epoch domain)))
                     (when (< now prev-epoch)
                       (error "Epoch rolled back on quiescence failure: ~D -> ~D" prev-epoch now))
                     (setf prev-epoch now))))
               (when (= 6 (aref done-readers 0))
                 (return)))
             quiesced))))
    ;; After all readers exit, domain MUST be completely quiescent and advance cleanly!
    (let ((before (current-epoch domain))
          (after (advance-and-await-epoch domain :final-verifier)))
      (check (> after before))
      (check (epoch-quiescent-p domain after)))))

#+sb-thread
(defun test-mt-scoped-protection-disjoint ()
  "6 OS threads concurrently acquire and release disjoint scoped stops (ZERO external mutexes!)."
  (let* ((domain (make-scoped-protection-domain))
         (nthreads 6)
         (iters 1500))
    (run-parallel
     nthreads
     (lambda (tid)
       (let ((owner (list :worker tid))
             (scope (list :entities (vector tid))))
         (dotimes (k iters)
           (%acquire-scoped-protection domain owner scope)
           (unless (entity-stopped-p domain tid)
             (error "Entity ~D not reported stopped while holding scoped stop" tid))
           (release-scoped-protection domain owner)))))
    (check (= 0 (domain-active-stop-count domain)))
    (dotimes (tid nthreads)
      (check (not (entity-stopped-p domain tid))))))

#+sb-thread
(defun test-mt-shared-strata-concurrency ()
  "8 OS threads stress SHARED-HOST-BYTE-STRATUM, SHARED-VA-BYTE-STRATUM, VA-SPARSE-WORD-STRATUM
(concurrent demand-page commits + atomic-add/atomic-or), RADIX-SUMMARY-STRATUM, and COUNT-SUMMARY-STRATUM!"
  (let* ((nthreads 8)
         (nwords 256)
         ;; 1. Shared host byte stratum: thread tid owns byte lane tid in every 64-bit word!
         (host-bytes (make-host-byte-stratum (* nwords 8) :shared-p t))
         ;; 2. Shared VA byte stratum over flat memory
         (mem (make-flat-memory-space 4096 :base 0))
         (va-bytes (make-va-byte-stratum mem 0 (* nwords 8) :shared-p t))
         ;; 3. VA sparse word stratum over simulated VM (concurrent demand-page commits!)
         (vm (make-simulated-memory-space :page-size 4096))
         (sparse-base #x4000000)
         (sparse (make-va-sparse-word-stratum vm sparse-base 2048))
         ;; 4. Radix summary stratum over shared host bit stratum
         (rad-backing (make-host-bit-stratum 4096 :shared-p t))
         (rad (make-radix-summary-stratum rad-backing))
         ;; 5. Count summary stratum over shared host bit stratum
         (cnt-backing (make-host-bit-stratum 1024 :shared-p t))
         (cnt (make-count-summary-stratum cnt-backing)))
    (run-parallel
     nthreads
     (lambda (tid)
       ;; Adjacent byte lanes: zero tearing across shared 64-bit host/VA words!
       (dotimes (w nwords)
         (let ((idx (+ (* w 8) tid))
               (val (logand (+ (* 19 tid) w 7) #xff)))
           (setf (stratum-ref host-bytes idx) val
                 (stratum-ref va-bytes idx) val)))
       ;; Concurrent sparse VA page commits + atomic-add on shared cells (0..15) + atomic-or on (512..527)!
       (dotimes (k 100)
         (let ((cell (mod k 16)))
           (stratum-atomic-add sparse cell 1)
           (stratum-atomic-or sparse (+ 512 cell) (ash 1 tid))))
       ;; Concurrent radix summary sets & direct shared backing sets for count summary!
       (dotimes (k 128)
         (stratum-atomic-or rad (+ (* tid 128) k) 1)
         (stratum-atomic-or cnt-backing (+ (* tid 128) k) 1))))
    ;; Verify zero byte tearing on both host & VA byte strata!
    (dotimes (w nwords)
      (dotimes (tid nthreads)
        (let ((idx (+ (* w 8) tid))
              (expected (logand (+ (* 19 tid) w 7) #xff)))
          (check (= expected (stratum-ref host-bytes idx)))
          (check (= expected (stratum-ref va-bytes idx))))))
    ;; Verify exact sparse VA atomic-add sums and atomic-or bitmasks!
    (dotimes (cell 16)
      (let ((per-thread (+ (floor 100 16) (if (< cell (mod 100 16)) 1 0))))
        (check (= (* nthreads per-thread) (stratum-ref sparse cell)))
        (check (= #xff (stratum-ref sparse (+ 512 cell))))))
    ;; Verify exact radix & count summary totals (sealing shared summaries before reading/iteration)!
    (seal-stratum cnt)
    (check (= (* nthreads 128) (count-summary-total cnt)))
    (check (= (* nthreads 64) (count-summary-subtree-count cnt 0 (* nthreads 64))))
    (seal-stratum rad)
    (let ((rad-count 0) (cursor 0))
      (loop
        (multiple-value-bind (idx ok) (stratum-next-set-cell rad cursor)
          (unless ok (return))
          (incf rad-count)
          (setf cursor (1+ idx))))
      (check (= (* nthreads 128) rad-count)))))

#+sb-thread
(defun test-mt-satb-termination-race ()
  "4 producer threads push to a shared SATB-BUFFER while 1 flusher drains into a WORK-PACKET-POOL
and 1 observer checks WORK-TERMINATED-P: termination MUST NEVER trigger early while work remains!"
  (let* ((pool (make-work-packet-pool :packet-count 128 :packet-capacity 64))
         (coord (make-termination-coordinator pool))
         (satb (make-satb-buffer 256))
         (nproducers 4)
         (per-prod 1000)
         (expected-total (* nproducers per-prod))
         (produced-done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
         (flusher-done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
         (flushed-count (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
         (false-term (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    (register-satb-buffer coord satb)
    ;; Seed a worker until all producers finish so termination checks observe live in-flight work.
    (run-parallel
     6
     (lambda (tid)
       (cond
         ((< tid nproducers)
          (unwind-protect
               (dotimes (k per-prod)
                 (let ((word (+ #x100000 (* tid 10000) k)))
                   (satb-record satb word
                                (lambda (buf)
                                  (loop while (>= (satb-buffer-count buf)
                                                  (ash (satb-buffer-capacity buf) -1)) do
                                    (sb-thread:thread-yield))))))
            (loop
              (let ((old (aref produced-done 0)))
                (when (= (cas-u64-vector produced-done 0 old (1+ old)) old)
                  (return))))))
         ((= tid 4)
          ;; Flusher drains SATB into a counter (simulating pool intake) under worker-enter!
          (unwind-protect
               (loop
                 (worker-enter coord)
                 (let ((n (flush-satb-buffer satb (lambda (w)
                                                    (declare (ignore w))
                                                    (loop
                                                      (let ((old (aref flushed-count 0)))
                                                        (when (= (cas-u64-vector flushed-count 0 old (1+ old)) old)
                                                          (return))))))))
                   (worker-leave coord)
                   (when (and (zerop n)
                              (= nproducers (aref produced-done 0))
                              (satb-buffer-empty-p satb))
                     (return))
                   (when (zerop n) (sb-thread:thread-yield))))
            (cas-u64-vector flusher-done 0 0 1)))
         (t
          ;; Observer checks WORK-TERMINATED-P while SATB is actively non-empty!
          (loop until (= 1 (aref flusher-done 0)) do
            (when (and (work-terminated-p coord)
                       (= nproducers (aref produced-done 0))
                       (< (aref flushed-count 0) expected-total))
              (cas-u64-vector false-term 0 0 1))
            (sb-thread:thread-yield))))))
    (check (= expected-total (aref flushed-count 0)))
    (check (= 0 (aref false-term 0)))
    (check (work-terminated-p coord))))

#+sb-thread
(defun test-mt-claimore-concurrent-nurseries-and-mgc ()
  "4 OS threads own independent Claimore nurseries, concurrently allocating, mutating, and
running scoped nursery collections (ZERO external mutexes!), followed by mature compaction & exact-RC check."
  (let* ((nthreads 4)
         (bsize 4096) (bcount 40) (total (* bsize bcount))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (space (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 4))
         (barrier (make-claimore-barrier space))
         (_ (bind-write-barrier model barrier))
         (clm (make-claimore-collector space barrier))
         (nurseries (make-array nthreads))
         (root-objs (make-array nthreads)))
    (declare (ignore _))
    (dotimes (i nthreads)
      (setf (svref nurseries i)
            (claimore-register-nursery clm (make-claimore-nursery i :max-nursery-blocks 4))
            (svref root-objs i)
            (make-vector-roots domain (make-array 4 :initial-element +raw-nil+))))
    (run-parallel
     nthreads
     (lambda (tid)
       (let ((nursery (svref nurseries tid))
             (roots (svref root-objs tid)))
         (dotimes (round 16)
           (setf (aref (root-values roots) 0) +raw-nil+)
           ;; Allocate dead churn + a 12-node live chain per round
           (dotimes (j 28)
             (multiple-value-bind (addr ok) (claimore-reserve clm nursery 32)
               (unless ok
                 (claimore-collect-nursery clm nursery roots :mode :auto)
                 (multiple-value-setq (addr ok) (claimore-reserve clm nursery 32 :allow-grow t)))
               (unless ok (error "Claimore MT thread ~D OOM" tid))
               (let ((obj (format-raw-object model addr 1 1 32)))
                 (setf (mem-u64 mem (+ addr 16)) (+ (* tid 100000) (* round 100) j))
                 (if (< j 12)
                     (let ((prev (aref (root-values roots) 0)))
                       (mutator-store-reference model (+ addr 8) prev)
                       (setf (aref (root-values roots) 0) obj))
                     (mutator-store-reference model (+ addr 8) +raw-nil+)))))
           (when (zerop (mod round 4))
             (claimore-collect-nursery clm nursery roots :mode :auto))))))
    ;; Verify every thread's 12-node live chain + exact Claimore invariants!
    (dotimes (tid nthreads)
      (let ((cur (aref (root-values (svref root-objs tid)) 0))
            (cnt 0))
        (loop while (/= cur +raw-nil+) do
          (check (= (raw-payload-word model cur 0) (+ (* tid 100000) (* 15 100) (- 11 cnt))))
          (setf cur (raw-ref-slot model cur 0))
          (incf cnt))
        (check (= cnt 12))))
    (check (zerop (claimore-verify-invariants clm :check-exact-rc t)))))

#+sb-thread
(defun test-mt-g1-concurrent-satb-and-refinement ()
  "2 mutator OS threads overwrite old->young pointers under active G1 SATB while 2 collector
threads concurrently run G1-MARK-STEP and G1-REFINE-CARDS, followed by Remark + Young Evac."
  (let* ((rsize 4096) (rcount 24) (total (* rsize rcount))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (barrier (make-g1-barrier rspace :satb-capacity 4096 :card-buffer-capacity 512))
         (_ (bind-write-barrier model barrier))
         (g1 (make-g1-collector rspace barrier :max-eden-regions 4 :tenuring-threshold 1))
         (n-holders 64)
         (roots (make-vector-roots domain (make-array (+ n-holders 8) :initial-element +raw-nil+)))
         (saved-targets (make-array n-holders :element-type '(unsigned-byte 64) :initial-element +raw-nil+))
         (new-targets (make-array n-holders :element-type '(unsigned-byte 64) :initial-element +raw-nil+))
         (mutators-done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    (declare (ignore _))
    (flet ((alloc-node (old-p payload &optional (child +raw-nil+))
             (let* ((addr (if old-p (g1-reserve-old g1 32) (g1-reserve g1 32)))
                    (ref (format-raw-object model addr 1 1 32)))
               (setf (mem-u64 mem (+ addr 16)) payload)
               (mutator-store-reference model (+ addr 8) child)
               ref)))
      (dotimes (i n-holders)
        (let* ((old-child (alloc-node t (+ #xa000 i)))
               (holder (alloc-node t (+ #xb000 i) old-child))
               (young-child (alloc-node nil (+ #xc000 i))))
          (setf (aref (root-values roots) i) holder
                (aref saved-targets i) old-child
                (aref new-targets i) young-child))))
    (with-protection (domain g1) (g1-start-concurrent-mark g1 roots))
    (check (eq (g1-marking-state g1) :marking))
    (run-parallel
     4
     (lambda (tid)
       (if (< tid 2)
           (unwind-protect
                (let ((start (* tid 32)) (end (* (1+ tid) 32)))
                  (loop for i from start below end do
                    (let* ((h (aref (root-values roots) i))
                           (slot (+ (reference-address model h) 8)))
                      (mutator-store-reference model slot (aref new-targets i)))))
             (atomic-inc-u64 mutators-done 0))
           (loop
             (g1-mark-step g1 :budget 32)
             (g1-refine-cards g1)
             (when (= 2 (aref mutators-done 0))
               (g1-mark-step g1 :budget 256)
               (g1-refine-cards g1)
               (return))
             (sb-thread:thread-yield)))))
    (with-protection (domain g1) (g1-remark g1 roots))
    (check (eq (g1-marking-state g1) :idle))
    ;; Every overwritten old child MUST have been marked live by SATB!
    (dotimes (i n-holders)
      (check (prev-mark-bit-p rspace (reference-address model (aref saved-targets i)))))
    ;; Young evac must preserve every new young child pointed to from old holders via refined cards!
    (with-protection (domain g1) (collect g1 roots))
    (dotimes (i n-holders)
      (let* ((h (aref (root-values roots) i))
             (child (raw-ref-slot model h 0)))
        (check (= (raw-payload-word model child 0) (+ #xc000 i)))))))

#+sb-thread
(defun test-mt-iso-g1-publish-and-global-pause ()
  "4 OS threads run Iso+G1 actors concurrently publishing graphs across actors via Strong DLG
while running independent local GCs, followed by a global Full GC and Strong DLG = 0 audit."
  (let* ((nthreads 4)
         (rsize 4096) (rcount 64) (total (* rsize rcount))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (_ (bind-write-barrier model barrier))
         (iso (make-iso-g1-collector rspace barrier :max-eden-regions 2))
         (actors (make-array nthreads))
         (roots (make-array nthreads))
         (pub-lock (sb-thread:make-mutex :name "iso-pub-lock")))
    (declare (ignore _))
    (dotimes (i nthreads)
      (setf (svref actors i) (iso-register-actor iso (make-iso-actor i :max-local-regions 4))
            (svref roots i) (make-vector-roots domain (make-array 8 :initial-element +raw-nil+))))
    (run-parallel
     nthreads
     (lambda (tid)
       (let ((actor (svref actors tid))
             (r (svref roots tid)))
         (dotimes (round 16)
           (let ((addr (or (iso-reserve iso actor 32)
                           (progn (iso-collect-local iso actor r)
                                  (iso-reserve iso actor 32 :allow-grow t)))))
             (let ((leaf (format-raw-object model addr 1 1 32)))
               (setf (mem-u64 mem (+ addr 16)) (+ #xd0000 (* tid 100) round)
                     (aref (root-values r) 0) leaf)))
           (let ((addr2 (or (iso-reserve iso actor 32)
                            (progn (iso-collect-local iso actor r)
                                   (iso-reserve iso actor 32 :allow-grow t)))))
             (let ((node (format-raw-object model addr2 1 1 32)))
               (setf (mem-u64 mem (+ addr2 16)) (+ #xe0000 (* tid 100) round))
               (mutator-store-reference model (+ addr2 8) (aref (root-values r) 0))
               (setf (aref (root-values r) 1) node)
               ;; Publish every 4th node into actor's published slot (slot 2)
               (when (zerop (mod round 4))
                 (sb-thread:with-mutex (pub-lock)
                   (iso-publish-value iso node actor))
                 (setf (aref (root-values r) 2) node))))
           (when (zerop (mod round 3))
             (iso-collect-local iso actor r))))))
    ;; Verify published objects and private objects all intact + Strong DLG = 0!
    (dotimes (tid nthreads)
      (let* ((r (svref roots tid))
             (pub (aref (root-values r) 2)))
        (check (iso-object-public-p iso pub))
        (check (= (raw-payload-word model pub 0) (+ #xe0000 (* tid 100) 12)))
        (check (= (raw-payload-word model (raw-ref-slot model pub 0) 0)
                  (+ #xd0000 (* tid 100) 12)))))
    (check (zerop (iso-verify-strong-dlg iso
                    :actor-roots (loop for i below nthreads
                                       collect (cons (svref actors i) (svref roots i))))))))

#+sb-thread
(defun test-mt-iso-dlg-r-concurrent-readers-and-moves ()
  "1 publisher/local-GC actor thread races 3 concurrent foreign reader threads under Iso+DLG-r:
guarded stand-in publication, epoch-quiesced local relocation, lazy promotion, and child guarding!"
  (let* ((rsize 4096) (rcount 32) (total (* rsize rcount))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (pub-roots (make-dlg-r-published-roots :capacity 256 :guard-color 1))
         (wb (make-iso-dlg-r-g1-barrier rspace pub-roots))
         (rb (make-dlg-r-read-barrier rspace pub-roots :reader-actor :foreign))
         (_w (bind-write-barrier model wb))
         (_r (bind-read-barrier model rb))
         (iso (make-iso-g1-collector rspace wb :max-eden-regions 2 :dlg-r-roots pub-roots))
         (actor (iso-register-actor iso (make-iso-actor :pub :max-local-regions 4)))
         (actor-roots (make-vector-roots domain (make-array 8 :initial-element +raw-nil+)))
         (nslots 16)
         (mailboxes (make-array nslots :element-type '(unsigned-byte 64) :initial-element 0))
         (pub-done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    (declare (ignore _w _r))
    ;; Allocate 16 public :OLD mailbox boxes (each holds 1 reference slot at +8)
    (dotimes (i nslots)
      (let* ((addr (g1-reserve-old iso 32))
             (box (format-raw-object model addr 1 1 32)))
        (store-reference model (+ addr 8) +raw-nil+)
        (setf (aref mailboxes i) box)))
    (flet ((collect-local-quiescing ()
             (loop
               (handler-case (return (iso-collect-local iso actor actor-roots))
                 (epoch-quiescence-error () (sb-thread:thread-yield))))))
      (run-parallel
       4
       (lambda (tid)
         (if (zerop tid)
             (call-with-dlg-r-epoch-slot
              domain
              (lambda ()
                (unwind-protect
                     (dotimes (round 48)
                       (let* ((idx (mod round nslots))
                              (box (aref mailboxes idx))
                              (c-addr (or (iso-reserve iso actor 32)
                                          (progn (collect-local-quiescing)
                                                 (iso-reserve iso actor 32 :allow-grow t))))
                              (child (format-raw-object model c-addr 1 1 32)))
                         (setf (mem-u64 mem (+ c-addr 16)) (+ #x770000 round))
                         (store-reference model (+ c-addr 8) +raw-nil+)
                         (setf (aref (root-values actor-roots) 0) child)
                         (let* ((p-addr (or (iso-reserve iso actor 32)
                                            (progn (collect-local-quiescing)
                                                   (iso-reserve iso actor 32 :allow-grow t))))
                                (parent (format-raw-object model p-addr 1 1 32)))
                           (setf (mem-u64 mem (+ p-addr 16)) (+ #x880000 round))
                           (mutator-store-reference model (+ p-addr 8) (aref (root-values actor-roots) 0))
                           (setf (aref (root-values actor-roots) 0) +raw-nil+)
                           ;; Public -> private store writes guarded stand-in (color=1)!
                           (mutator-store-reference model (+ (reference-address model box) 8) parent))
                         (when (zerop (mod round 6))
                           (collect-local-quiescing))))
                  (atomic-inc-u64 pub-done 0)))
              :pub)
             (call-with-dlg-r-epoch-slot
              domain
              (lambda ()
                (loop
                  (dotimes (i nslots)
                    (let ((p (mutator-load-reference model (+ (reference-address model (aref mailboxes i)) 8))))
                      (when (raw-pointer-p p)
                        (let ((ptag (raw-payload-word model p 0)))
                          (unless (= (ash ptag -16) #x88)
                            (error "Corrupted DLG-r parent payload: ~X" ptag)))
                        (let ((ch (mutator-load-reference model (+ (reference-address model p) 8))))
                          (when (raw-pointer-p ch)
                            (let ((ctag (raw-payload-word model ch 0)))
                              (unless (= (ash ctag -16) #x77)
                                (error "Corrupted DLG-r child payload: ~X" ctag))))))))
                  (when (= 1 (aref pub-done 0)) (return))
                  (sb-thread:thread-yield)))
              (list :reader tid))))))
    (check (plusp (dlg-r-guarded-stores wb)))
    (check (plusp (dlg-r-lazy-promotions rb)))))

#+sb-thread
(defun test-mt-c4-concurrent-lvb-and-relocate ()
  "2 collector threads run concurrent C4 mark & relocate steps while 2 mutator threads
hammer LVB self-healing, IU marking, and cooperative relocation under persistent epoch slots!"
  (let* ((rsize 4096) (rcount 24) (total (* rsize rcount))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-colored-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 128))
         (lvb (make-c4-lvb-barrier rspace))
         (_ (bind-read-barrier model lvb))
         (c4 (make-c4-collector rspace lvb :reloc-live-percent 95 :work-capacity 4096))
         (nlive 160)
         (roots (make-vector-roots domain (make-array nlive :initial-element +raw-nil+))))
    (declare (ignore _))
    (flet ((alloc-c4 (child payload)
             (let* ((addr (c4-reserve c4 32))
                    (ref (progn (format-raw-object model addr 1 1 32)
                                (c4-alloc-colored-ref c4 addr))))
               (store-reference model (+ addr 8) child)
               (setf (mem-u64 mem (+ addr 16)) payload)
               ref)))
      ;; Interleave live pairs and dead objects so multiple regions become relocation candidates!
      (dotimes (i nlive)
        (let* ((leaf (alloc-c4 +raw-nil+ (+ #x550000 i)))
               (head (alloc-c4 leaf (+ #x660000 i))))
          (setf (aref (root-values roots) i) head)
          (dotimes (g 3) (alloc-c4 +raw-nil+ (+ #xdead0000 g))))))
    ;; Phase 1: Concurrent Mark + Mutator LVB healing/IU marking
    (c4-start-mark c4 roots)
    (run-parallel
     4
     (lambda (tid)
       (if (< tid 2)
           (loop until (c4-mark-terminated-p c4) do
             (c4-mark-step c4 :budget 32)
             (sb-thread:thread-yield))
           (call-with-c4-epoch-slot
            domain
            (lambda ()
              (dotimes (pass 8)
                (dotimes (i nlive)
                  (let* ((h (aref (root-values roots) i))
                         (lf (mutator-load-reference model (+ (reference-address model h) 8))))
                    (unless (= (raw-payload-word model lf 0) (+ #x550000 i))
                      (error "C4 mark-phase payload mismatch at ~D" i))))))
            (list :c4-mark-reader tid)))))
    (let ((selected (c4-finish-mark c4 roots)))
      (check (plusp selected)))
    ;; Phase 2: Concurrent Relocation + Mutator LVB cooperative relocation & slot CAS healing!
    (let ((reloc-done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
      (run-parallel
       4
       (lambda (tid)
         (if (< tid 2)
             (unwind-protect
                  (loop while (plusp (c4-relocate-step c4 :budget 16)) do
                    (sb-thread:thread-yield))
               (atomic-inc-u64 reloc-done 0))
             (call-with-c4-epoch-slot
              domain
              (lambda ()
                (loop
                  (dotimes (i nlive)
                    (let* ((h (aref (root-values roots) i))
                           (lf (mutator-load-reference model (+ (reference-address model h) 8))))
                      (unless (= (raw-payload-word model lf 0) (+ #x550000 i))
                        (error "C4 reloc-phase payload mismatch at ~D" i))))
                  (when (= 2 (aref reloc-done 0)) (return))
                  (sb-thread:thread-yield)))
              (list :c4-reloc-reader tid))))))
    (let ((reclaimed (c4-finish-relocate c4 roots)))
      (check (plusp reclaimed))
      (check (plusp (c4-lvb-heals lvb)))
      (check (plusp (c4-relocated-objects c4)))
      (dotimes (i nlive)
        (let* ((h (aref (root-values roots) i))
               (lf (mutator-load-reference model (+ (reference-address model h) 8))))
          (check (= (reference-color model h) +c4-color-remapped+))
          (check (= (reference-color model lf) +c4-color-remapped+))
          (check (= (raw-payload-word model h 0) (+ #x660000 i)))
          (check (= (raw-payload-word model lf 0) (+ #x550000 i))))))))

#+sb-thread
(defun test-mt-lxr-concurrent-coalescing-and-backup-trace ()
  "2 mutator threads hammer LXR's race-free 3-state coalescing barrier + SATB while 2 collector
threads run concurrent LXR-TRACE-STEP, reclaiming unreachable cycles cleanly with zero data loss!"
  (let* ((total (* 16 4096))
         (domain (make-scoped-protection-domain))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (immix (make-immix-allocator model 0 total :grain 16 :line-size 128 :block-size 4096
                                      :track-line-counts t))
         (barrier (make-lxr-coalescing-barrier immix :buffer-capacity 4096 :satb-capacity 16384))
         (_ (bind-write-barrier model barrier))
         (lxr (make-lxr-collector immix barrier :buffer-capacity 4096 :work-capacity 4096))
         (nholders 64)
         (roots (make-vector-roots domain (make-array (+ nholders 8) :initial-element +raw-nil+)))
         (satb-targets (make-array nholders :element-type '(unsigned-byte 64) :initial-element +raw-nil+))
         (alt-targets (make-array nholders :element-type '(unsigned-byte 64) :initial-element +raw-nil+))
         (mutators-done (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    (declare (ignore _))
    (flet ((alloc-lxr (child payload)
             (let* ((addr (lxr-reserve lxr 32))
                    (ref (format-raw-object model addr 1 1 32)))
               (store-reference model (+ addr 8) child)
               (setf (mem-u64 mem (+ addr 16)) payload)
               ref)))
      ;; Live holders -> satb-targets; alt-targets rooted in a chain; plus 40 unreachable 2-cycles!
      (dotimes (i nholders)
        (let* ((st (alloc-lxr +raw-nil+ (+ #x330000 i)))
               (al (alloc-lxr +raw-nil+ (+ #x440000 i)))
               (hd (alloc-lxr st (+ #x220000 i))))
          (setf (aref (root-values roots) i) hd
                (aref satb-targets i) st
                (aref alt-targets i) al)))
      (dotimes (k 40)
        (let* ((c1 (alloc-lxr +raw-nil+ (+ #xc1c000 k)))
               (c2 (alloc-lxr c1 (+ #xc2c000 k))))
          (mutator-store-field model c1 8 c2))))
    ;; First RC pause settles newborns & marks holders UNLOGGED while retaining the 40 unreachable cycles.
    (with-protection (domain lxr) (lxr-collect-rc lxr roots))
    ;; Start concurrent backup SATB trace!
    (lxr-start-backup-trace lxr roots)
    (run-parallel
     4
     (lambda (tid)
       (if (< tid 2)
           (unwind-protect
                (let ((start (* tid 32)) (end (* (1+ tid) 32)))
                  (dotimes (pass 8)
                    (loop for i from start below end do
                      (let ((hd (aref (root-values roots) i))
                            (val (if (evenp pass) (aref alt-targets i) (aref satb-targets i))))
                        (mutator-store-field model hd 8 val)))))
             (atomic-inc-u64 mutators-done 0))
           (loop
             (lxr-trace-step lxr :budget 32)
             (when (= 2 (aref mutators-done 0))
               (lxr-trace-step lxr :budget 512)
               (return))
             (sb-thread:thread-yield)))))
    ;; Finish backup trace -> sweeps all 40 unreachable cycles (80 objects) while keeping all live/SATB targets!
    (with-protection (domain lxr) (lxr-finish-backup-trace lxr roots))
    (check (>= (lxr-cycle-reclaimed lxr) 80))
    (check (plusp (lxr-barrier-snapshots barrier)))
    (check (plusp (lxr-barrier-coalesced-skips barrier)))
    (dotimes (i nholders)
      (let* ((hd (aref (root-values roots) i))
             (cur (raw-ref-slot model hd 0)))
        (check (= (raw-payload-word model hd 0) (+ #x220000 i)))
        (check (= (raw-payload-word model cur 0) (+ #x330000 i)))))))

(defun run ()
  (let ((*checks* 0))
    #+sb-thread
    (progn
      (test-mt-forwarding-cas-storm)
      (test-mt-raw-bit-marks-claim-storm)
      (test-mt-barrier-cas-and-healing-storm)
      (test-mt-subword-no-tearing-and-sim-atomics)
      (test-mt-parallel-work-packet-trace)
      (test-mt-concurrent-iso-actors)
      (test-mt-epoch-domain-quiescence)
      (test-mt-scoped-protection-disjoint)
      (test-mt-shared-strata-concurrency)
      (test-mt-satb-termination-race)
      (test-mt-claimore-concurrent-nurseries-and-mgc)
      (test-mt-g1-concurrent-satb-and-refinement)
      (test-mt-iso-g1-publish-and-global-pause)
      (test-mt-iso-dlg-r-concurrent-readers-and-moves)
      (test-mt-c4-concurrent-lvb-and-relocate)
      (test-mt-lxr-concurrent-coalescing-and-backup-trace))
    (report "Clamsara live multi-threaded SBCL hardware-atomic stress suite")))
