(defpackage #:clamsara.maclina-iso-g1-tests
  (:use #:cl #:clamsara.test-harness)
  (:local-nicknames (#:adapter #:clamsara.maclina)
                    (#:guest #:clamsara.maclina-guest)
                    (#:language #:clamsara.lisp-client)
                    (#:regions #:clamsara.regions)
                    (#:g1 #:clamsara.g1)
                    (#:iso #:clamsara.iso)
                    (#:c4 #:clamsara.c4)
                    (#:lxr #:clamsara.lxr)
                    (#:gm #:clamsara.guest-memory)
                    (#:mem #:clamsara.memory-protocol)
                    (#:msim #:clamsara.memory-sim)
                    (#:raw #:clamsara.raw-word-model))
  (:export #:run))
(in-package #:clamsara.maclina-iso-g1-tests)

(defun test-maclina-g1-hash-tables-satb-and-humongous ()
  "Run real compiled Lisp workloads on Maclina + G1:
  - Managed hash tables with multiple rehashes + deletions + SATB overwrites
  - Managed records & closures under young/mixed pauses
  - Multi-region humongous arrays (> region-size) + eager reclamation"
  (let* ((client (guest:make-guest-runtime :collector :g1 :region-size 16384 :region-count 32))
         (family (adapter:runtime-family client))
         (rspace (g1:g1-space family))
         (domain (clamsara:collector-domain family)))
    ;; 1. Managed hash table + record workload with heavy rehashing and GC pressure.
    (adapter:evaluate client
      '(progn
         (defvar *ht* (make-hash-table :size 8))
         (defun fill-table (n)
           (dotimes (i n (hash-table-count *ht*))
             (setf (gethash i *ht*) (cons i (guest:make-record 'entry 2 (* i 10))))))
         (defun verify-table (n)
           (let ((ok t))
             (dotimes (i n ok)
               (let ((v (gethash i *ht*)))
                 (unless (and (consp v)
                              (= (car v) i)
                              (guest:record-p (cdr v))
                              (eq (guest:record-tag (cdr v)) 'entry)
                              (= (guest:record-ref (cdr v) 0) (* i 10)))
                   (setq ok nil))))))))
    (check (= 250 (adapter:evaluate client '(fill-table 250))))
    (check (adapter:evaluate client '(verify-table 250)))
    (check (plusp (g1:g1-young-pauses family)))
    ;; 2. Interleaved G1 SATB concurrent marking while Lisp code mutates the hash table!
    (clamsara:acquire-protection domain family)
    (g1:g1-start-concurrent-mark family domain)
    (clamsara:release-protection domain family)
    (check (eq (g1:g1-marking-state family) :marking))
    ;; Delete even keys and overwrite odd keys while SATB is active, saving one deleted value in *saved*!
    (adapter:evaluate client
      '(progn
         (defvar *saved* (gethash 42 *ht*))
         (dotimes (i 250)
           (if (evenp i)
               (remhash i *ht*)
               (setf (gethash i *ht*) (cons i (+ i 1000)))))
         (dotimes (i 1500) (cons i nil))
         (hash-table-count *ht*)))
    ;; Advance incremental mark steps and finish with STW Remark!
    (loop while (plusp (g1:g1-mark-step family :budget 32)))
    (clamsara:acquire-protection domain family)
    (g1:g1-remark family domain)
    (clamsara:release-protection domain family)
    (check (eq (g1:g1-marking-state family) :idle))
    (check (= 125 (adapter:evaluate client '(hash-table-count *ht*))))
    (check (adapter:evaluate client '(and (consp *saved*) (= (car *saved*) 42)
                                          (= (guest:record-ref (cdr *saved*) 0) 420))))
    (check (adapter:evaluate client '(= 1099 (cdr (gethash 99 *ht*)))))
    ;; 3. Multi-region Humongous guest vector (2500 elements = ~20 KiB > 16 KiB region -> 2 regions!)
    (let ((humongous (adapter:evaluate client
                       '(progn
                          (defvar *big* (make-array 2500 :initial-element nil))
                          (setf (aref *big* 0) (cons 111 222))
                          (setf (aref *big* 2499) (cons 333 444))
                          (dotimes (i 1000) (cons i nil))
                          *big*))))
      (let* ((addr (gm:reference-offset humongous))
             (reg (regions:region-of rspace addr)))
        (check (eq (regions:region-role reg) :humongous-start))
        (check (= (regions:region-humongous-span reg) 2))
        ;; Survives young pause stationary with repaired element pointers!
        (adapter:evaluate client '(dotimes (i 1500) (cons i nil)))
        (check (= addr (gm:reference-offset (adapter:evaluate client '*big*))))
        (check (adapter:evaluate client '(and (= 111 (car (aref *big* 0)))
                                              (= 444 (cdr (aref *big* 2499))))))))
    ;; Drop humongous root -> Young/Full GC reclaims it cleanly!
    (adapter:release-results client)
    (adapter:evaluate client '(progn (clrhash *ht*) (setq *saved* nil *big* nil)))
    (adapter:collect-runtime client :major t)
    (check (plusp (g1:g1-humongous-reclaimed family)))))

(defun test-maclina-iso-g1-multi-actor-cluster ()
  "Run a real multi-actor Maclina Lisp cluster on Iso+G1:
  - Actor 1 and Actor 2 run independent compiled Lisp programs in isolated :LOCAL regions
  - Heavy cons churn triggers independent actor-local GCs without stopping the sibling actor
  - Cross-actor message passing publishes deep cyclic/record/hash graphs under Strong DLG
  - Interleaved G1 SATB marking + Global GC preserves every invariant (iso-verify-strong-dlg == 0)"
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:producer :consumer)
                                                  :region-size 16384 :region-count 32
                                                  :max-local-regions 2))
         (family (guest:cluster-family cluster))
         (p (guest:cluster-actor cluster :producer))
         (c (guest:cluster-actor cluster :consumer)))
    ;; Producer builds a private graph + hash table + heavy local churn (triggers local GCs!).
    (adapter:evaluate p
      '(progn
         (defvar *p-priv* (cons 'private-p (make-string 12 :initial-element #\p)))
         (defun build-payload ()
           (dotimes (i 1200) (cons i (cons i nil))) ; triggers producer-local GC!
           (let ((ht (make-hash-table :size 8))
                 (cyc (cons 'cycle-head nil)))
             (setf (cdr cyc) cyc)
             (setf (gethash 'alpha ht) (cons 100 "hello-iso"))
             (setf (gethash 'beta ht) (guest:make-record 'packet 2 777))
             (setf (gethash 'loop ht) cyc)
             ht))))
    ;; Consumer builds its own independent private state & churns independently.
    (adapter:evaluate c
      '(progn
         (defvar *c-priv* (cons 'private-c (make-array 10 :initial-element 9)))
         (defun consumer-churn ()
           (dotimes (i 1200) (cons i nil))
           (aref (cdr *c-priv*) 5))))
    (check (= 9 (adapter:evaluate c '(consumer-churn))))
    (check (plusp (iso:iso-actor-local-collections (guest:guest-actor c))))
    (check (zerop (iso:iso-verify-strong-dlg family)))
    ;; Producer builds complex message (triggering producer-local GC) and sends to Consumer!
    (let ((msg (adapter:evaluate p '(build-payload))))
      (check (plusp (iso:iso-actor-local-collections (guest:guest-actor p))))
      (check (not (iso:iso-object-public-p family msg)))
      (guest:iso-send-value p c msg)
      (check (iso:iso-object-public-p family msg))
      (check (zerop (iso:iso-verify-strong-dlg family))))
    ;; Consumer reads the published message directly in compiled Lisp bytecode,
    ;; verifying symbol EQ, string=, cyclic structure, record slot, and hash table lookup!
    (check (adapter:evaluate c
             '(let* ((m (guest:recv-inbox))
                     (a (gethash 'alpha m))
                     (b (gethash 'beta m))
                     (lp (gethash 'loop m)))
                (and (hash-table-p m)
                     (= 3 (hash-table-count m))
                     (= 100 (car a))
                     (string= (cdr a) "hello-iso")
                     (guest:record-p b)
                     (eq (guest:record-tag b) 'packet)
                     (= 777 (guest:record-ref b 0))
                     (eq (car lp) 'cycle-head)
                     (eq lp (cdr lp))))))
    ;; Producer runs another independent local GC: published message stays STATIONARY while
    ;; producer's private state compacts cleanly!
    (let ((msg-addr-before (gm:reference-offset (aref (guest:guest-inbox c) 0))))
      (guest:cluster-collect-actor cluster :producer)
      (check (= msg-addr-before (gm:reference-offset (aref (guest:guest-inbox c) 0))))
      (check (adapter:evaluate p '(and (eq (car *p-priv*) 'private-p)
                                       (char= #\p (char (cdr *p-priv*) 3)))))
      (check (zerop (iso:iso-verify-strong-dlg family))))
    ;; Global G1 SATB Mark + Remark + Full GC across BOTH actors!
    (let ((domain (guest:cluster-domain cluster)))
      (clamsara:acquire-protection domain family)
      (g1:g1-start-concurrent-mark family domain)
      (clamsara:release-protection domain family)
      (loop while (plusp (g1:g1-mark-step family :budget 64)))
      (clamsara:acquire-protection domain family)
      (g1:g1-remark family domain)
      (clamsara:release-protection domain family))
    (guest:cluster-collect-global cluster :major t)
    (check (zerop (iso:iso-verify-strong-dlg family)))
    (check (adapter:evaluate c
             '(let ((m (guest:recv-inbox)))
                (and (= 100 (car (gethash 'alpha m)))
                     (= 777 (guest:record-ref (gethash 'beta m) 0))
                     (= 9 (aref (cdr *c-priv*) 5))))))))

(defun test-maclina-iso-dlg-r-multi-actor-cluster ()
  "Run a real multi-actor Maclina Lisp cluster on Iso+DLG-r (lazy guarded publication):
  - Producer builds a private graph (parent -> child -> leaf) in :LOCAL regions
  - Sending to Consumer's public :OLD mailbox writes a color-1 guarded stand-in (NOT eager promote!)
  - Producer runs independent local GC relocating guarded objects & repairing mailbox slot
  - Consumer reads inbox & traverses graph in compiled Lisp bytecode, triggering lazy promotion!"
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:producer :consumer)
                                                  :mode :dlg-r
                                                  :region-size 16384 :region-count 32
                                                  :max-local-regions 2))
         (family (guest:cluster-family cluster))
         (memory (guest:cluster-memory cluster))
         (wb (clamsara:model-write-barrier memory))
         (rb (clamsara:model-read-barrier memory))
         (pub-roots (iso:iso-dlg-r-roots family))
         (p (guest:cluster-actor cluster :producer))
         (c (guest:cluster-actor cluster :consumer)))
    (adapter:evaluate p
      '(defun build-lazy-chain ()
         (dotimes (i 900) (cons i nil))
         (let* ((leaf (guest:make-record 'leaf 2 909))
                (child (cons "lazy-child" leaf)))
           (cons 'lazy-parent child))))
    (let* ((msg (adapter:evaluate p '(build-lazy-chain)))
           (child-before (language:cdr-value p msg)))
      ;; Private before send!
      (check (not (iso:iso-object-public-p family msg)))
      (check (not (iso:iso-object-public-p family child-before)))
      ;; Send stores color-1 guarded stand-in into Consumer's :OLD mailbox WITHOUT eager promotion!
      (guest:iso-send-value p c msg)
      (check (plusp (iso:dlg-r-guarded-stores wb)))
      (check (plusp (iso:dlg-r-published-count pub-roots)))
      (check (not (iso:iso-object-public-p family msg)))
      (check (not (iso:iso-object-public-p family child-before)))
      ;; Independent Producer local GC relocates private guarded objects & repairs mailbox!
      (guest:cluster-collect-actor cluster :producer)
      (check (plusp (iso:iso-actor-local-collections (guest:guest-actor p))))
      ;; Consumer reads inbox & traverses parent -> child -> leaf in compiled Lisp bytecode!
      (check (adapter:evaluate c
               '(let* ((top (guest:recv-inbox))
                       (ch (cdr top))
                       (lf (cdr ch)))
                  (and (eq (car top) 'lazy-parent)
                       (string= (car ch) "lazy-child")
                       (guest:record-p lf)
                       (eq (guest:record-tag lf) 'leaf)
                       (= 909 (guest:record-ref lf 0))))))
      (check (>= (iso:dlg-r-lazy-promotions rb) 3))
      ;; Global Full GC across both actors preserves the lazily promoted graph!
      (guest:cluster-collect-global cluster :major t)
      (check (adapter:evaluate c
               '(let* ((top (guest:recv-inbox))
                       (ch (cdr top))
                       (lf (cdr ch)))
                  (and (eq (car top) 'lazy-parent)
                       (string= (car ch) "lazy-child")
                       (= 909 (guest:record-ref lf 0)))))))))

(defun test-maclina-c4-and-lxr-deep-workloads ()
  "Run real compiled Lisp workloads on Maclina + C4 (colored LVB self-healing + relocation)
and Maclina + LXR (coalescing RC + SATB backup trace cycle reclamation)!"
  ;; 1. C4: closures, :test 'equal/'eq hash tables, numeric tower, cycles, multiple C4 cycles + live LVB heals!
  (let* ((client (guest:make-guest-runtime :collector :c4 :region-size 16384 :region-count 24))
         (family (adapter:runtime-family client))
         (lvb (c4:c4-barrier family)))
    (adapter:evaluate client
      '(progn
         (defvar *c4-ht* (make-hash-table :test 'equal))
         (defvar *c4-cyc* (cons 'c4-head nil))
         (setf (cdr *c4-cyc*) *c4-cyc*)
         (defvar *c4-fn*
           (let ((acc (expt 2 70)))
             (lambda (delta) (+ acc delta))))
         (dotimes (i 180)
           (setf (gethash (cons i "c4") *c4-ht*)
                 (guest:make-record 'c4-rec 2 (+ i 1000))))
         ;; Heavy cons churn forces multiple full C4 mark + relocate cycles!
         (dotimes (i 12000) (cons i (cons i nil)))))
    (check (>= (c4:c4-cycles family) 2))
    (check (plusp (c4:c4-relocated-objects family)))
    (check (plusp (c4:c4-reclaimed-regions family)))
    ;; Incremental C4 mark + live Lisp mutator LVB healing while :MARKING is active!
    (maclina.vm-cross:call-with-execution
     (adapter:runtime-execution client)
     (lambda () (c4:c4-start-mark family (clamsara:collector-domain family))))
    (check (eq (c4:c4-cycle-phase family) :marking))
    (check (adapter:evaluate client
             '(and (= 180 (hash-table-count *c4-ht*))
                   (eq *c4-cyc* (cdr *c4-cyc*))
                   (= (+ (expt 2 70) 5) (funcall *c4-fn* 5))
                   (= 1099 (guest:record-ref (gethash (cons 99 "c4") *c4-ht*) 0)))))
    (check (plusp (c4:c4-lvb-heals lvb)))
    (check (plusp (c4:c4-lvb-slot-cas-heals lvb)))
    ;; Finish incremental cycle cleanly!
    (maclina.vm-cross:call-with-execution
     (adapter:runtime-execution client)
     (lambda ()
       (let ((dom (clamsara:collector-domain family)))
         (c4:c4-finish-mark family dom)
         (c4:c4-finish-relocate family dom))))
    (check (eq (c4:c4-cycle-phase family) :idle))
    (check (adapter:evaluate client
             '(and (= 180 (hash-table-count *c4-ht*))
                   (eq *c4-cyc* (cdr *c4-cyc*))
                   (= 1150 (guest:record-ref (gethash (cons 150 "c4") *c4-ht*) 0))))))

  ;; 2. LXR: immediate acyclic RC reclamation + unreachable cyclic graph reclamation via SATB backup trace!
  (let* ((client (guest:make-guest-runtime :collector :lxr :region-size 16384 :region-count 24))
         (family (adapter:runtime-family client)))
    (adapter:evaluate client
      '(progn
         (defvar *lxr-live* (make-hash-table :test 'equal))
         (dotimes (i 120)
           (setf (gethash (cons i "lxr") *lxr-live*) (guest:make-record 'lxr-rec 2 (* i 7))))
         ;; Heavy acyclic churn triggers automatic LXR coalescing RC pauses!
         (dotimes (i 9000) (cons i nil))
         ;; Build 300 unreachable cyclic 2-node graphs (cannot be reclaimed by RC alone!).
         (dotimes (i 300)
           (let ((a (cons i nil)) (b (cons (+ i 1000) nil)))
             (setf (cdr a) b (cdr b) a)))))
    (adapter:collect-runtime client :major nil)
    (check (plusp (lxr:lxr-rc-pauses family)))
    (check (plusp (lxr:lxr-rc-reclaimed family)))
    ;; Now run LXR SATB backup trace (major): must reclaim the 600 unreachable cyclic conses!
    (adapter:collect-runtime client :major t)
    (check (plusp (lxr:lxr-backup-traces family)))
    (check (>= (lxr:lxr-cycle-reclaimed family) 600))
    (check (adapter:evaluate client
             '(and (= 120 (hash-table-count *lxr-live*))
                   (= 700 (guest:record-ref (gethash (cons 100 "lxr") *lxr-live*) 0)))))))

(defun test-maclina-gabriel-across-all-7-collectors ()
  "Run real unmodified Gabriel benchmarks (takl, div2, destru, deriv, dderiv, frpoly)
across ALL 7 collectors (:genimmix, :g1, :iso-g1, :iso-dlg-r, :claimore, :c4, :lxr)!"
  (dolist (collector '(:genimmix :g1 :iso-g1 :iso-dlg-r :claimore :c4 :lxr))
    (dolist (program '(("takl" "TESTTAKL") ("div2" "TESTDIV2")
                       ("destru" "TESTDESTRU") ("deriv" "TESTDERIV")
                       ("dderiv" "TESTDDERIV") ("frpoly" "TESTFRPOLY-1")))
      (destructuring-bind (name entry-name) program
        (let* ((*package* (make-package (gensym "ALL7-GABRIEL-") :use '(:cl)))
               (entry (intern entry-name))
               (path (asdf:system-relative-pathname :clamsara (format nil "bench/gabriel/reference/~A.cl" name)))
               (client (guest:make-guest-runtime :collector collector
                                                 :mature-bytes (* 16 32768)
                                                 :region-size 16384 :region-count 32))
               (expected
                 (let ((*standard-output* (make-broadcast-stream)) (*trace-output* (make-broadcast-stream)))
                   (load path) (funcall entry))))
          (unwind-protect
               (progn
                 (adapter:load-program client path)
                 (let ((actual (let ((*standard-output* (make-broadcast-stream))
                                     (*trace-output* (make-broadcast-stream)))
                                 (adapter:evaluate client (list entry)))))
                   (check (clamsara.guest-runtime-tests:matches-host-value-p client actual expected))
                   (when (eq collector :iso-g1)
                     (check (zerop (iso:iso-verify-strong-dlg (adapter:runtime-family client)))))
                   (when (and (eq collector :iso-dlg-r) (string= name "dderiv"))
                     (let ((mem (adapter:runtime-memory client)))
                       (check (plusp (iso:dlg-r-guarded-stores (clamsara:model-write-barrier mem))))
                       (check (plusp (iso:dlg-r-lazy-promotions (clamsara:model-read-barrier mem))))))
                   (when (eq collector :claimore)
                     (check (zerop (clamsara.claimore:claimore-verify-invariants
                                    (adapter:runtime-family client) :check-exact-rc t))))))
            (delete-package *package*)))))))

(defun test-maclina-adversarial-regressions ()
  "Regression tests for Maclina hash-table GC-move safety (C6), uninterned symbol isolation (C7),
and Iso+G1 foreign-send rejection (M1) + post-Full-GC privacy preservation (H1)."
  ;; 1. C6: Guest hash-table EQUAL lookup on cons keys AND record identity keys across ALL 7 collectors!
  (dolist (collector '(:genimmix :g1 :iso-g1 :iso-dlg-r :claimore :c4 :lxr))
    (let ((client (guest:make-guest-runtime :collector collector :region-size 16384 :region-count 24)))
      (adapter:evaluate client '(defun churn-ht () (dotimes (i 2500) (cons i (cons i nil)))))
      (adapter:evaluate client '(defvar *ht* (make-hash-table :test 'equal)))
      (adapter:evaluate client '(defvar *rec-key* (guest:make-record 'key-rec 2 42)))
      ;; Structural cons key EQUAL lookup
      (adapter:evaluate client '(setf (gethash (cons 10 (cons 20 "hi")) *ht*) 'cons-ok))
      (check (adapter:evaluate client '(eq 'cons-ok (gethash (cons 10 (cons 20 "hi")) *ht*))))
      ;; Record identity key survives heavy moving GC!
      (adapter:evaluate client '(setf (gethash *rec-key* *ht*) 999))
      (adapter:evaluate client '(churn-ht))
      (check (= 999 (adapter:evaluate client '(gethash *rec-key* *ht*))))
      (check (adapter:evaluate client '(eq 'cons-ok (gethash (cons 10 (cons 20 "hi")) *ht*))))
      (check (= 2 (adapter:evaluate client '(hash-table-count *ht*))))))

  ;; 2. C7 + M1 + H1: Uninterned symbols stay actor-private (no cross-actor leak!),
  ;;    foreign-actor send is rejected, and actor privacy survives global Full GC!
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:a :b :c)
                                                  :region-size 16384 :region-count 32))
         (a (guest:cluster-actor cluster :a))
         (b (guest:cluster-actor cluster :b))
         (c (guest:cluster-actor cluster :c))
         (family (guest:cluster-family cluster))
         (uninterned (make-symbol "SECRET-GENSYM")))
    ;; Actor A and Actor B both import the same host uninterned symbol -> must NOT share A's private object!
    (adapter:evaluate a `(defvar *ua* ',uninterned))
    (adapter:evaluate b `(defvar *ub* ',uninterned))
    (let ((sym-a (adapter:evaluate a '*ua*))
          (sym-b (adapter:evaluate b '*ub*)))
      (check (not (eq sym-a sym-b)))
      (check (not (iso:iso-object-public-p family sym-a)))
      (check (not (iso:iso-object-public-p family sym-b)))
      ;; Actor A local GC moves sym-a cleanly without breaking Actor B!
      (guest:cluster-collect-actor cluster :a)
      (check (adapter:evaluate b '(string= (symbol-name *ub*) "SECRET-GENSYM")))
      ;; M1: Actor B CANNOT send Actor A's private object to Actor C!
      (let ((a-priv (adapter:evaluate a '(progn (defvar *a-only* (cons 1 2)) *a-only*))))
        (check (not (iso:iso-object-public-p family a-priv)))
        (check (handler-case (progn (guest:iso-send-value b c a-priv) nil)
                 (error () t))))
      ;; H1: Global Full GC preserves Actor A's purely private objects as private!
      (guest:cluster-collect-global cluster :major t)
      (check (not (iso:iso-object-public-p family (adapter:evaluate a '*a-only*))))
      (check (zerop (iso:iso-verify-strong-dlg family))))))

(defun test-maclina-livelock-free-rehash-across-collectors ()
  "Regression (P0-3): 2,000-entry record-key hash table survives moving GCs across ALL 7
collectors (:genimmix, :g1, :iso-g1, :iso-dlg-r, :claimore, :c4, :lxr) with 0-alloc in-place rehash."
  (dolist (collector '(:genimmix :g1 :iso-g1 :iso-dlg-r :claimore :c4 :lxr))
    (let ((client (guest:make-guest-runtime :collector collector
                                            :nursery-bytes 32768 :mature-bytes (* 32 32768)
                                            :region-size 32768 :region-count 48)))
      (check (adapter:evaluate client
               '(let ((ht (make-hash-table :test 'eq :size 16))
                      (keys (make-array 2000 :initial-element nil)))
                  (dotimes (i 2000)
                    (let ((rec (guest:make-record 'rk 2 i)))
                      (setf (aref keys i) rec
                            (gethash rec ht) (+ i 50000))))
                  ;; Force multiple moving GCs while 2,000 identity-hashed keys are live!
                  (dotimes (i 5000) (cons i nil))
                  (let ((ok (= 2000 (hash-table-count ht))))
                    (dotimes (i 2000 ok)
                      (unless (eql (gethash (aref keys i) ht) (+ i 50000))
                        (setq ok nil))))))))))

(defun test-colored-raw-word-model-high-half-va ()
  "Regression (P1-4): colored-raw-word-model supports canonical Mezzano/x86-64 high-half
virtual addresses (#xFFFF800000000000), shares object-model methods with raw-word-model
via reference-address, returns destination consistently from copy-object, and rejects
non-canonical extents."
  (let* ((domain (clamsara:make-local-domain))
         (vm (msim:make-simulated-memory-space :page-size 4096))
         (base #xffff800000000000)
         (bytes (* 4 4096))
         (limit (+ base bytes)))
    (mem:reserve-va-range vm base bytes)
    (mem:commit-pages vm base bytes :protection :rw)
    (let* ((model (raw:make-colored-raw-word-model domain vm base limit))
           (alloc (clamsara:make-bump-allocator model base limit))
           (obj (raw:allocate-raw-object alloc (vector raw:+raw-nil+) (vector #x1122334455667788)))
           (dst (clamsara:reserve alloc 32)))
      ;; Fresh reference starts at color 0 and decodes back to exact canonical high-half VA!
      (check (= 0 (clamsara:reference-color model obj)))
      (multiple-value-bind (addr ptr) (clamsara:reference-address model obj)
        (check ptr)
        (check (= addr base)))
      ;; Every color 0..7 round-trips cleanly without corrupting canonical high-half address!
      (dotimes (c 8)
        (let ((colored (clamsara:with-reference-color model obj c)))
          (check (= c (clamsara:reference-color model colored)))
          (multiple-value-bind (addr ptr) (clamsara:reference-address model colored)
            (check ptr)
            (check (= addr base)))
          (check (= 24 (clamsara:object-span model colored)))
          (check (= 1 (raw:raw-ref-count model colored)))
          (check (= #x1122334455667788 (raw:raw-payload-word model colored 0)))
          (let ((rebuilt (clamsara:rebuild-reference model colored dst)))
            (check (= c (clamsara:reference-color model rebuilt)))
            (check (= dst (clamsara:reference-address model rebuilt))))))
      ;; copy-object returns destination consistently and copies full payload!
      (let* ((colored (clamsara:with-reference-color model obj 6))
             (ret (clamsara:copy-object model colored dst)))
        (check (= ret dst))
        (check (= #x1122334455667788 (raw:raw-payload-word model (clamsara:reference-at model dst) 0)))
        ;; Atomic forwarding on colored high-half reference returns canonical high-half dst!
        (multiple-value-bind (win won) (raw:try-install-forwarding model colored dst)
          (check (and won (= win dst))))
        (multiple-value-bind (found ok) (clamsara:forwarded-address model colored)
          (check (and ok (= found dst))))))
    ;; Non-canonical & hole-crossing extents must be rejected!
    (rejects (raw:make-colored-raw-word-model domain vm #x0200000000000000 #x0200000000001000))
    (rejects (raw:make-colored-raw-word-model domain vm #x0100000000000000 #x0100000000001000))
    (rejects (raw:make-colored-raw-word-model domain vm #x00fffffffffff000 #xff00000000001000))
    ;; Uncolored raw-word-model copy-object also returns destination consistently!
    (let* ((flat (msim:make-flat-memory-space 4096 :base 0))
           (plain (raw:make-raw-word-model domain flat 0 4096))
           (alloc (clamsara:make-bump-allocator plain 0 4096))
           (obj (raw:allocate-raw-object alloc (vector raw:+raw-nil+) (vector #xabcdef)))
           (dst (clamsara:reserve alloc 32)))
      (check (= dst (clamsara:copy-object plain obj dst))))))

(defun run ()
  (let ((*checks* 0))
    (test-maclina-g1-hash-tables-satb-and-humongous)
    (test-maclina-iso-g1-multi-actor-cluster)
    (test-maclina-iso-dlg-r-multi-actor-cluster)
    (test-maclina-c4-and-lxr-deep-workloads)
    (test-maclina-gabriel-across-all-7-collectors)
    (test-maclina-adversarial-regressions)
    (test-maclina-livelock-free-rehash-across-collectors)
    (test-colored-raw-word-model-high-half-va)
    (report "Maclina real-workload simulator across all 7 collectors")))
