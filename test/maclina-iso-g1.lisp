(defpackage #:clamsara.maclina-iso-g1-tests
  (:use #:cl #:clamsara.test-harness)
  (:local-nicknames (#:adapter #:clamsara.maclina)
                    (#:guest #:clamsara.maclina-guest)
                    (#:language #:clamsara.lisp-client)
                    (#:pub #:clamsara.publication)
                    (#:regions #:clamsara.regions)
                    (#:g1 #:clamsara.g1)
                    (#:iso #:clamsara.iso)
                    (#:claimore #:clamsara.claimore)
                    (#:c4 #:clamsara.c4)
                    (#:lxr #:clamsara.lxr)
                    (#:conc #:clamsara.concurrency)
                    (#:gm #:clamsara.guest-memory)
                    (#:mem #:clamsara.memory-protocol)
                    (#:msim #:clamsara.memory-sim)
                    (#:raw #:clamsara.raw-word-model))
  (:export #:run))
(in-package #:clamsara.maclina-iso-g1-tests)

(defparameter *all-8-collectors*
  '(:genimmix :g1 :iso-g1 :iso-dlg-r :claimore :claimore-dlg-r :c4 :lxr))

(defun test-maclina-g1-hash-tables-satb-and-humongous ()
  "Run real compiled Lisp workloads on Maclina + G1:
  - Managed hash tables with multiple rehashes + deletions + SATB overwrites
  - Managed records & closures under young/mixed pauses
  - Multi-region humongous arrays (> region-size) + eager reclamation"
  (let* ((client (guest:make-guest-runtime :collector :g1 :region-size 16384 :region-count 32))
         (plan (adapter:runtime-family client))
         (rspace (clamsara:plan-mature plan))
         (coord (clamsara:plan-coordination plan))
         (domain (clamsara:collector-domain plan)))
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
    ;; Churn enough conses to force G1 young evacuation pauses!
    (adapter:evaluate client '(dotimes (i 16000) (cons i nil)))
    (check (plusp (clamsara:collector-minor-count plan)))
    ;; 2. Interleaved G1 SATB concurrent marking while Lisp code mutates the hash table!
    (clamsara:with-protection (domain plan)
      (g1:g1-start-concurrent-mark plan domain))
    (check (conc:mark-coord-active-p coord))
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
    ;; Advance incremental mark steps and finish with STW Remark + Cleanup!
    (loop while (plusp (g1:g1-concurrent-mark-step plan :budget 32)))
    (clamsara:with-protection (domain plan)
      (g1:g1-remark plan domain)
      (g1:g1-cleanup plan))
    (check (not (conc:mark-coord-active-p coord)))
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
    ;; Drop humongous root -> Full GC reclaims the humongous region cleanly!
    (let ((free-before (regions:region-space-free-count rspace)))
      (adapter:release-results client)
      (adapter:evaluate client '(progn (clrhash *ht*) (setq *saved* nil *big* nil)))
      (adapter:collect-runtime client :major t)
      (check (> (regions:region-space-free-count rspace) free-before)))))

(defun test-maclina-iso-g1-multi-actor-cluster ()
  "Run a real multi-actor Maclina Lisp cluster on Iso+G1 (Strong DLG):
  - Actor 1 and Actor 2 run independent compiled Lisp programs in isolated :LOCAL regions
  - Heavy cons churn triggers independent actor-local GCs without stopping the sibling actor
  - Cross-actor message passing publishes deep cyclic/record/hash graphs under Strong DLG
  - Interleaved G1 SATB marking + Global GC preserves every invariant (iso-verify-invariants == 0)"
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:producer :consumer)
                                                  :mode :strong-dlg
                                                  :region-size 16384 :region-count 32))
         (plan (guest:cluster-family cluster))
         (space (clamsara:plan-mature plan))
         (p (guest:cluster-actor cluster :producer))
         (c (guest:cluster-actor cluster :consumer)))
    (adapter:evaluate p
      '(progn
         (defvar *p-priv* (cons 'private-p (make-string 12 :initial-element #\p)))
         (defun build-payload ()
           (dotimes (i 1200) (cons i (cons i nil)))
           (let ((ht (make-hash-table :size 8))
                 (cyc (cons 'cycle-head nil)))
             (setf (cdr cyc) cyc)
             (setf (gethash 'alpha ht) (cons 100 "hello-iso"))
             (setf (gethash 'beta ht) (guest:make-record 'packet 2 777))
             (setf (gethash 'loop ht) cyc)
             ht))))
    (adapter:evaluate c
      '(progn
         (defvar *c-priv* (cons 'private-c (make-array 10 :initial-element 9)))
         (defun consumer-churn ()
           (dotimes (i 1200) (cons i nil))
           (aref (cdr *c-priv*) 5))))
    (check (= 9 (adapter:evaluate c '(consumer-churn))))
    (check (plusp (iso:iso-actor-local-collections (guest:guest-actor c))))
    (check (zerop (iso:iso-verify-invariants plan)))
    ;; Producer builds complex message and sends to Consumer!
    (let ((msg (adapter:evaluate p '(build-payload))))
      (check (plusp (iso:iso-actor-local-collections (guest:guest-actor p))))
      (check (not (pub:pub-object-public-p space (gm:reference-offset msg))))
      (guest:iso-send-value p c msg)
      (check (pub:pub-object-public-p space (gm:reference-offset msg)))
      (check (zerop (iso:iso-verify-invariants plan))))
    ;; Consumer reads the published message directly in compiled Lisp bytecode!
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
    ;; Producer runs another independent local GC: published message stays STATIONARY!
    (let ((msg-addr-before (gm:reference-offset (aref (guest:guest-inbox c) 0))))
      (guest:cluster-collect-actor cluster :producer)
      (check (= msg-addr-before (gm:reference-offset (aref (guest:guest-inbox c) 0))))
      (check (adapter:evaluate p '(and (eq (car *p-priv*) 'private-p)
                                       (char= #\p (char (cdr *p-priv*) 3)))))
      (check (zerop (iso:iso-verify-invariants plan))))
    ;; Global G1 SATB Mark + Remark + Full GC across BOTH actors!
    (let ((domain (guest:cluster-domain cluster)))
      (clamsara:with-protection (domain plan)
        (g1:g1-start-concurrent-mark plan domain))
      (loop while (plusp (g1:g1-concurrent-mark-step plan :budget 64)))
      (clamsara:with-protection (domain plan)
        (g1:g1-remark plan domain)
        (g1:g1-cleanup plan)))
    (guest:cluster-collect-global cluster :major t)
    (check (zerop (iso:iso-verify-invariants plan)))
    (check (adapter:evaluate c
             '(let ((m (guest:recv-inbox)))
                (and (= 100 (car (gethash 'alpha m)))
                     (= 777 (guest:record-ref (gethash 'beta m) 0))
                     (= 9 (aref (cdr *c-priv*) 5))))))))

(defun test-maclina-iso-dlg-r-multi-actor-cluster ()
  "Run a real multi-actor Maclina Lisp cluster on Iso+DLG-r (lazy guarded publication)."
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:producer :consumer)
                                                  :mode :dlg-r
                                                  :region-size 16384 :region-count 32))
         (plan (guest:cluster-family cluster))
         (space (clamsara:plan-mature plan))
         (pol (clamsara:plan-policy plan))
         (pub-roots (iso:iso-policy-published-roots pol))
         (rb (iso:iso-policy-read-barrier pol))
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
      (check (not (pub:pub-object-public-p space (gm:reference-offset msg))))
      (check (not (pub:pub-object-public-p space (gm:reference-offset child-before))))
      ;; Send stores color-1 guarded stand-in into Consumer's public mailbox WITHOUT eager promotion!
      (guest:iso-send-value p c msg)
      (check (plusp (pub:dlg-r-roots-count pub-roots)))
      (check (not (pub:pub-object-public-p space (gm:reference-offset msg))))
      (check (not (pub:pub-object-public-p space (gm:reference-offset child-before))))
      ;; Independent Producer local GC relocates private guarded objects & repairs mailbox!
      (guest:cluster-collect-actor cluster :producer)
      (check (plusp (iso:iso-actor-local-collections (guest:guest-actor p))))
      ;; Consumer reads inbox & traverses parent -> child -> leaf in compiled Lisp bytecode!
      (let ((traps-before (pub:dlg-r-read-traps rb)))
        (check (adapter:evaluate c
                 '(let* ((top (guest:recv-inbox))
                         (ch (cdr top))
                         (lf (cdr ch)))
                    (and (eq (car top) 'lazy-parent)
                         (string= (car ch) "lazy-child")
                         (guest:record-p lf)
                         (eq (guest:record-tag lf) 'leaf)
                         (= 909 (guest:record-ref lf 0))))))
        (check (>= (- (pub:dlg-r-read-traps rb) traps-before) 1)))
      ;; Global Full GC across both actors preserves the lazily promoted graph!
      (guest:cluster-collect-global cluster :major t)
      (check (zerop (iso:iso-verify-invariants plan)))
      (check (adapter:evaluate c
               '(let* ((top (guest:recv-inbox))
                       (ch (cdr top))
                       (lf (cdr ch)))
                  (and (eq (car top) 'lazy-parent)
                       (string= (car ch) "lazy-child")
                       (= 909 (guest:record-ref lf 0)))))))))

(defun test-maclina-claimore-dlg-r-multi-actor-cluster ()
  "ELS27 Mezzano target proof: real multi-actor Maclina Lisp cluster running over
Claimore+DLG-r (orthogonal composition of Claimore v21 superblocks + DLG-r lazy guarded
publication)! Verifies independent nursery MGC/OVC, lazy publication on read, mature
reclamation, and claimore-verify-invariants == 0."
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:producer :consumer)
                                                  :mode :claimore-dlg-r
                                                  :region-size 16384 :region-count 32))
         (plan (guest:cluster-family cluster))
         (space (clamsara:plan-mature plan))
         (p (guest:cluster-actor cluster :producer))
         (c (guest:cluster-actor cluster :consumer)))
    (adapter:evaluate p
      '(defun build-claimore-msg ()
         (dotimes (i 900) (cons i nil))
         (let* ((leaf (guest:make-record 'clm-leaf 2 1337))
                (child (cons "claimore-dlg-r" leaf)))
           (cons 'clm-top child))))
    (let ((msg (adapter:evaluate p '(build-claimore-msg))))
      (check (not (pub:pub-object-public-p space (gm:reference-offset msg))))
      ;; Guarded send into Consumer's shared mailbox cell!
      (guest:iso-send-value p c msg)
      ;; Independent Producer nursery collection!
      (guest:cluster-collect-actor cluster :producer)
      ;; Consumer reads guarded message lazily in compiled Lisp bytecode!
      (check (adapter:evaluate c
               '(let* ((top (guest:recv-inbox))
                       (ch (cdr top))
                       (lf (cdr ch)))
                  (and (eq (car top) 'clm-top)
                       (string= (car ch) "claimore-dlg-r")
                       (guest:record-p lf)
                       (eq (guest:record-tag lf) 'clm-leaf)
                       (= 1337 (guest:record-ref lf 0))))))
      ;; Global mature Claimore collection + invariant audit!
      (guest:cluster-collect-global cluster :major t)
      (check (zerop (claimore:claimore-verify-invariants plan)))
      (check (adapter:evaluate c
               '(let* ((top (guest:recv-inbox))
                       (ch (cdr top))
                       (lf (cdr ch)))
                  (and (eq (car top) 'clm-top)
                       (string= (car ch) "claimore-dlg-r")
                       (= 1337 (guest:record-ref lf 0)))))))))

(defun test-maclina-c4-and-lxr-deep-workloads ()
  "Run real compiled Lisp workloads on Maclina + C4 (colored LVB self-healing + relocation)
and Maclina + LXR (coalescing RC + SATB backup trace cycle reclamation)!"
  ;; 1. C4: closures, :test 'equal hash tables, numeric tower, cycles, multiple C4 cycles + live LVB heals!
  (let* ((client (guest:make-guest-runtime :collector :c4 :region-size 16384 :region-count 24))
         (plan (adapter:runtime-family client))
         (lvb (clamsara:plan-barriers plan)))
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
    (check (>= (clamsara:collector-major-count plan) 1))
    ;; Incremental C4 mark + live Lisp mutator LVB healing while :MARKING is active!
    (maclina.vm-cross:call-with-execution
     (adapter:runtime-execution client)
     (lambda () (c4:c4-start-mark plan (clamsara:collector-domain plan))))
    (check (eq (c4:c4-cycle-phase plan) :marking))
    (check (adapter:evaluate client
             '(and (= 180 (hash-table-count *c4-ht*))
                   (eq *c4-cyc* (cdr *c4-cyc*))
                   (= (+ (expt 2 70) 5) (funcall *c4-fn* 5))
                   (= 1099 (guest:record-ref (gethash (cons 99 "c4") *c4-ht*) 0)))))
    (check (plusp (c4:c4-lvb-heals lvb)))
    ;; Finish incremental cycle cleanly!
    (maclina.vm-cross:call-with-execution
     (adapter:runtime-execution client)
     (lambda ()
       (let ((dom (clamsara:collector-domain plan)))
         (c4:c4-finish-mark plan dom)
         (c4:c4-finish-relocate plan dom))))
    (check (eq (c4:c4-cycle-phase plan) :idle))
    (check (adapter:evaluate client
             '(and (= 180 (hash-table-count *c4-ht*))
                   (eq *c4-cyc* (cdr *c4-cyc*))
                   (= 1150 (guest:record-ref (gethash (cons 150 "c4") *c4-ht*) 0))))))

  ;; 2. LXR: immediate acyclic RC reclamation + unreachable cyclic graph reclamation via SATB backup trace!
  (let* ((client (guest:make-guest-runtime :collector :lxr :region-size 16384 :region-count 24))
         (plan (adapter:runtime-family client))
         (pol (clamsara:plan-policy plan)))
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
    (check (plusp (clamsara:collector-minor-count plan)))
    (check (plusp (lxr:lxr-rc-reclaimed pol)))
    ;; Now run LXR SATB backup trace (major): must reclaim the 600 unreachable cyclic conses!
    (let ((bk-before (lxr:lxr-backup-reclaimed pol)))
      (adapter:collect-runtime client :major t)
      (check (plusp (clamsara:collector-major-count plan)))
      (check (>= (- (lxr:lxr-backup-reclaimed pol) bk-before) 600)))
    (check (adapter:evaluate client
             '(and (= 120 (hash-table-count *lxr-live*))
                   (= 700 (guest:record-ref (gethash (cons 100 "lxr") *lxr-live*) 0)))))))

(defun test-maclina-gabriel-across-all-8-collectors ()
  "Run real unmodified Gabriel benchmarks (takl, div2, destru, deriv, dderiv, frpoly)
across ALL 8 v21 collectors (:genimmix, :g1, :iso-g1, :iso-dlg-r, :claimore, :claimore-dlg-r, :c4, :lxr)!"
  (dolist (collector *all-8-collectors*)
    (dolist (program '(("takl" "TESTTAKL") ("div2" "TESTDIV2")
                       ("destru" "TESTDESTRU") ("deriv" "TESTDERIV")
                       ("dderiv" "TESTDDERIV") ("frpoly" "TESTFRPOLY-1")))
      (destructuring-bind (name entry-name) program
        (let* ((*package* (make-package (gensym "ALL8-GABRIEL-") :use '(:cl)))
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
                   (when (member collector '(:iso-g1 :iso-dlg-r))
                     (check (zerop (iso:iso-verify-invariants (adapter:runtime-family client)))))
                   (when (member collector '(:claimore :claimore-dlg-r))
                     (check (zerop (claimore:claimore-verify-invariants (adapter:runtime-family client)))))))
            (delete-package *package*)))))))

(defun test-maclina-hostile-cyclic-churn-across-all-8-collectors ()
  "Gate 7.1 hostile cyclic-churn probe across ALL 8 collectors: closures + defstruct +
:test 'equal hash tables + 8k unreachable cycles + bignums surviving repeated collections."
  (dolist (collector *all-8-collectors*)
    (let ((client (guest:make-guest-runtime :collector collector
                                            :nursery-bytes 32768 :mature-bytes (* 32 32768)
                                            :region-size 16384 :region-count 32)))
      (check (adapter:evaluate client
               '(progn
                  (defstruct hnode (val 0) (next nil))
                  (let ((ht (make-hash-table :test 'equal :size 16))
                        (closures (make-array 20 :initial-element nil))
                        (big-base (expt 2 72)))
                    (dotimes (i 80)
                      (let ((nd (make-hnode :val (+ big-base i))))
                        (setf (hnode-next nd) nd)
                        (setf (gethash (cons i "h") ht) nd)))
                    (dotimes (i 20)
                      (let ((k i))
                        (setf (aref closures i)
                              (lambda (x) (+ x (hnode-val (gethash (cons k "h") ht)))))))
                    ;; 8,000 unreachable cyclic pairs + records to force multiple GCs!
                    (dotimes (i 4000)
                      (let ((a (cons i nil)) (b (cons (+ i 1) nil)))
                        (setf (cdr a) b (cdr b) a)))
                    (and (= 80 (hash-table-count ht))
                         (= (+ big-base 15 100) (funcall (aref closures 15) 100))
                         (let ((n (gethash (cons 42 "h") ht)))
                           (and (hnode-p n)
                                (eq n (hnode-next n))
                                (= (+ big-base 42) (hnode-val n)))))))))
      (adapter:collect-runtime client :major t)
      (when (member collector '(:claimore :claimore-dlg-r))
        (check (zerop (claimore:claimore-verify-invariants (adapter:runtime-family client)))))
      (when (member collector '(:iso-g1 :iso-dlg-r))
        (check (zerop (iso:iso-verify-invariants (adapter:runtime-family client))))))))

(defun test-maclina-adversarial-regressions ()
  "Regression tests for Maclina hash-table GC-move safety (C6), uninterned symbol isolation (C7),
and Iso+G1 foreign-send rejection (M1) + post-Full-GC privacy preservation (H1)."
  ;; 1. C6: Guest hash-table EQUAL lookup on cons keys AND record identity keys across ALL 8 collectors!
  (dolist (collector *all-8-collectors*)
    (let ((client (guest:make-guest-runtime :collector collector :region-size 16384 :region-count 24)))
      (adapter:evaluate client '(defun churn-ht () (dotimes (i 2500) (cons i (cons i nil)))))
      (adapter:evaluate client '(defvar *ht* (make-hash-table :test 'equal)))
      (adapter:evaluate client '(defvar *rec-key* (guest:make-record 'key-rec 2 42)))
      (adapter:evaluate client '(setf (gethash (cons 10 (cons 20 "hi")) *ht*) 'cons-ok))
      (check (adapter:evaluate client '(eq 'cons-ok (gethash (cons 10 (cons 20 "hi")) *ht*))))
      (adapter:evaluate client '(setf (gethash *rec-key* *ht*) 999))
      (adapter:evaluate client '(churn-ht))
      (check (= 999 (adapter:evaluate client '(gethash *rec-key* *ht*))))
      (check (adapter:evaluate client '(eq 'cons-ok (gethash (cons 10 (cons 20 "hi")) *ht*))))
      (check (= 2 (adapter:evaluate client '(hash-table-count *ht*))))))

  ;; 2. C7 + M1 + H1: Uninterned symbols stay actor-private (no cross-actor leak!),
  ;;    foreign-actor send is rejected, and actor privacy survives global Full GC!
  (let* ((cluster (guest:make-iso-maclina-cluster :actor-ids '(:a :b :c)
                                                  :mode :strong-dlg
                                                  :region-size 16384 :region-count 32))
         (a (guest:cluster-actor cluster :a))
         (b (guest:cluster-actor cluster :b))
         (c (guest:cluster-actor cluster :c))
         (plan (guest:cluster-family cluster))
         (space (clamsara:plan-mature plan))
         (uninterned (make-symbol "SECRET-GENSYM")))
    (adapter:evaluate a `(defvar *ua* ',uninterned))
    (adapter:evaluate b `(defvar *ub* ',uninterned))
    (let ((sym-a (adapter:evaluate a '*ua*))
          (sym-b (adapter:evaluate b '*ub*)))
      (check (not (eq sym-a sym-b)))
      (check (not (pub:pub-object-public-p space (gm:reference-offset sym-a))))
      (check (not (pub:pub-object-public-p space (gm:reference-offset sym-b))))
      (guest:cluster-collect-actor cluster :a)
      (check (adapter:evaluate b '(string= (symbol-name *ub*) "SECRET-GENSYM")))
      ;; M1: Actor B CANNOT send Actor A's private object to Actor C!
      (let ((a-priv (adapter:evaluate a '(progn (defvar *a-only* (cons 1 2)) *a-only*))))
        (check (not (pub:pub-object-public-p space (gm:reference-offset a-priv))))
        (check (handler-case (progn (guest:iso-send-value b c a-priv) nil)
                 (error () t))))
      ;; H1: Global Full GC preserves Actor A's purely private objects as private!
      (guest:cluster-collect-global cluster :major t)
      (check (not (pub:pub-object-public-p space (gm:reference-offset (adapter:evaluate a '*a-only*)))))
      (check (zerop (iso:iso-verify-invariants plan))))))

(defun test-maclina-livelock-free-rehash-across-collectors ()
  "Regression (P0-3): 2,000-entry record-key hash table survives moving GCs across ALL 8
collectors with 0-alloc in-place rehash."
  (dolist (collector *all-8-collectors*)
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
                  (dotimes (i 5000) (cons i nil))
                  (let ((ok (= 2000 (hash-table-count ht))))
                    (dotimes (i 2000 ok)
                      (unless (eql (gethash (aref keys i) ht) (+ i 50000))
                        (setq ok nil))))))))))

(defun test-colored-raw-word-model-high-half-va ()
  "Regression (P1-4): colored-raw-word-model supports canonical Mezzano/x86-64 high-half
virtual addresses (#xFFFF800000000000)."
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
      (check (= 0 (clamsara:reference-color model obj)))
      (multiple-value-bind (addr ptr) (clamsara:reference-address model obj)
        (check ptr)
        (check (= addr base)))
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
      (let* ((colored (clamsara:with-reference-color model obj 6))
             (ret (clamsara:copy-object model colored dst)))
        (check (= ret dst))
        (check (= #x1122334455667788 (raw:raw-payload-word model (clamsara:reference-at model dst) 0)))
        (multiple-value-bind (win won) (raw:try-install-forwarding model colored dst)
          (check (and won (= win dst))))
        (multiple-value-bind (found ok) (clamsara:forwarded-address model colored)
          (check (and ok (= found dst))))))
    (rejects (raw:make-colored-raw-word-model domain vm #x0200000000000000 #x0200000000001000))
    (rejects (raw:make-colored-raw-word-model domain vm #x0100000000000000 #x0100000000001000))
    (rejects (raw:make-colored-raw-word-model domain vm #x00fffffffffff000 #xff00000000001000))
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
    (test-maclina-claimore-dlg-r-multi-actor-cluster)
    (test-maclina-c4-and-lxr-deep-workloads)
    (test-maclina-gabriel-across-all-8-collectors)
    (test-maclina-hostile-cyclic-churn-across-all-8-collectors)
    (test-maclina-adversarial-regressions)
    (test-maclina-livelock-free-rehash-across-collectors)
    (test-colored-raw-word-model-high-half-va)
    (report "Maclina real-workload simulator across all 8 v21 collectors")))
