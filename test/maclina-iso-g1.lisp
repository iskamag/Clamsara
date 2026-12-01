(defpackage #:clamsara.maclina-iso-g1-tests
  (:use #:cl #:clamsara.test-harness)
  (:local-nicknames (#:adapter #:clamsara.maclina)
                    (#:guest #:clamsara.maclina-guest)
                    (#:language #:clamsara.lisp-client)
                    (#:regions #:clamsara.regions)
                    (#:g1 #:clamsara.g1)
                    (#:iso #:clamsara.iso)
                    (#:gm #:clamsara.guest-memory))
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

(defun test-maclina-gabriel-on-g1-and-iso ()
  "Run real Gabriel benchmarks (div2, destru, deriv, takl) on BOTH G1 and Iso+G1!"
  (dolist (collector '(:g1 :iso-g1))
    (dolist (program '(("takl" "TESTTAKL") ("div2" "TESTDIV2")
                       ("destru" "TESTDESTRU") ("deriv" "TESTDERIV")))
      (destructuring-bind (name entry-name) program
        (let* ((*package* (make-package (gensym "G1-GABRIEL-") :use '(:cl)))
               (entry (intern entry-name))
               (path (asdf:system-relative-pathname :clamsara (format nil "bench/gabriel/reference/~A.cl" name)))
               (client (guest:make-guest-runtime :collector collector :region-size 16384 :region-count 32))
               (expected
                 (let ((*standard-output* (make-broadcast-stream)) (*trace-output* (make-broadcast-stream)))
                   (load path) (funcall entry))))
          (unwind-protect
               (progn
                 (adapter:load-program client path)
                 (let ((actual (let ((*standard-output* (make-broadcast-stream))
                                     (*trace-output* (make-broadcast-stream)))
                                 (adapter:evaluate client (list entry)))))
                   (check (clamsara.guest-runtime-tests::matches-host-value-p client actual expected))
                   (when (eq collector :iso-g1)
                     (check (zerop (iso:iso-verify-strong-dlg (adapter:runtime-family client)))))))
            (delete-package *package*)))))))

(defun run ()
  (let ((*checks* 0))
    (test-maclina-g1-hash-tables-satb-and-humongous)
    (test-maclina-iso-g1-multi-actor-cluster)
    (test-maclina-gabriel-on-g1-and-iso)
    (report "Maclina real-workload simulator on G1 and Iso+G1")))
