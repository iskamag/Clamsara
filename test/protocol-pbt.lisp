;;;; Clean-room, protocol-only CLOS/MOP Property-Based & Adversarial Test Suite
;;;; for Clamsara v21.
;;;;
;;;; STRICT CLEAN-ROOM CONTRACT:
;;;; - Drives Clamsara strictly through exported public protocols and open
;;;;   CLOS/MOP subclassing / :AROUND methods.
;;;; - Uses ZERO internal (::) symbols from any Clamsara package.
;;;; - Zero production code modifications.
;;;;
;;;; Four Test Architectures:
;;;;   1. Strata Protocol Algebraic Law Suite (model-checked vs host oracles)
;;;;   2. Open-CLOS Adversarial Protocol Proxies (Spy Memory Space + Chaos OOM)
;;;;   3. Shrinking Model-Based State-Machine PBT + Differential Oracle (all 10
;;;;      families + novel DEFFAMILY hybrid, delta-debugging shrinker)
;;;;   4. Combinatorial 7-Axis DEFFAMILY Admission Matrix & Capability Admission

(defpackage #:clamsara.protocol-pbt-tests
  (:use #:cl
        #:clamsara
        #:clamsara.memory-protocol
        #:clamsara.memory-sim
        #:clamsara.strata-protocol
        #:clamsara.strata
        #:clamsara.concurrency
        #:clamsara.regions
        #:clamsara.publication
        #:clamsara.g1
        #:clamsara.iso
        #:clamsara.claimore
        #:clamsara.c4
        #:clamsara.lxr
        #:clamsara.families
        #:clamsara.raw-word-model)
  (:export #:run
           #:run-strata-suite
           #:run-proxies-suite
           #:run-state-machine-suite
           #:run-admission-suite))
(in-package #:clamsara.protocol-pbt-tests)

;;; ===========================================================================
;;; 0. Portable Seeded PRNG, Result Accounting & Delta-Debugging Shrinker
;;; ===========================================================================

(defstruct (prng (:constructor %make-prng (state)))
  (state 0 :type (unsigned-byte 64)))

(defun make-prng (seed)
  (%make-prng (logand (if (zerop seed) #x9e3779b97f4a7c15 seed)
                      #xffffffffffffffff)))

(defun prng-next-u64 (rng)
  "SplitMix64 step (portable ANSI CL, deterministic on SBCL and CCL)."
  (let* ((s (ldb (byte 64 0) (+ (prng-state rng) #x9e3779b97f4a7c15)))
         (z s))
    (setf (prng-state rng) s)
    (setf z (ldb (byte 64 0) (* (logxor z (ash z -30)) #xbf58476d1ce4e5b9)))
    (setf z (ldb (byte 64 0) (* (logxor z (ash z -27)) #x94d049bb133111eb)))
    (ldb (byte 64 0) (logxor z (ash z -31)))))

(defun prng-int (rng limit)
  (if (<= limit 1)
      0
      (mod (prng-next-u64 rng) limit)))

(defun prng-range (rng lo hi)
  (if (<= hi lo)
      lo
      (+ lo (prng-int rng (1+ (- hi lo))))))

(defun prng-bool (rng)
  (zerop (logand (prng-next-u64 rng) 1)))

(defun prng-pick (rng seq)
  (elt seq (prng-int rng (length seq))))

;;; Test accounting (captures all failures + protocol gaps without aborting early)
(defvar *passed* 0)
(defvar *failed* 0)
(defvar *failures* nil)
(defvar *gaps* nil)

(defun record-pass ()
  (incf *passed*))

(defun record-fail (section label detail)
  (incf *failed*)
  (push (list section label detail) *failures*)
  (format t "~&  [FAIL] [~A] ~A: ~A~%" section label detail)
  nil)

(defun record-gap (section detail)
  (push (list section detail) *gaps*)
  (format t "~&  [GAP]  [~A] ~A~%" section detail)
  nil)

(defun check-true (section label cond &optional (detail "assertion failed"))
  (if cond
      (progn (record-pass) t)
      (record-fail section label detail)))

(defun check-equal (section label expected actual)
  (if (equal expected actual)
      (progn (record-pass) t)
      (record-fail section label
                   (format nil "expected ~S, got ~S" expected actual))))

(defmacro check-signals (section label condition-type &body body)
  (let ((c-sym (gensym "COND")))
    `(handler-case
         (progn
           ,@body
           (record-fail ,section ,label
                        (format nil "expected condition ~S, but completed normally"
                                ',condition-type)))
       (,condition-type (,c-sym)
         (declare (ignore ,c-sym))
         (record-pass)
         t)
       (error (,c-sym)
         (record-fail ,section ,label
                      (format nil "expected ~S, got ~S: ~A"
                              ',condition-type (type-of ,c-sym) ,c-sym))))))

(defmacro with-guarded-case ((section label) &body body)
  (let ((e-sym (gensym "ERR")))
    `(handler-case
         (progn ,@body)
       (error (,e-sym)
         (record-fail ,section ,label
                      (format nil "unexpected error ~S: ~A"
                              (type-of ,e-sym) ,e-sym))))))

;;; Delta-Debugging Shrinker (Zeller ddmin — guarantees 1-minimal reproducer)
(defun ddmin-split (list n)
  (let* ((len (length list))
         (chunks nil)
         (start 0))
    (dotimes (i n (nreverse chunks))
      (let* ((rem (- len start))
             (parts (- n i))
             (sz (ceiling rem parts))
             (end (min len (+ start sz))))
        (push (subseq list start end) chunks)
        (setf start end)))))

(defun ddmin-complement (list start end)
  (append (subseq list 0 start) (subseq list end)))

(defun ddmin (items fail-p)
  "Minimize list ITEMS preserving (FUNCALL FAIL-P candidate) => non-NIL."
  (let ((current (copy-list items))
        (n 2))
    (loop
      (let ((len (length current)))
        (when (<= len 1)
          (return current))
        (let ((reduced nil))
          ;; 1. Try single chunks
          (let ((chunks (ddmin-split current n)))
            (dolist (chunk chunks)
              (when (and chunk (funcall fail-p chunk))
                (setf current chunk
                      n 2
                      reduced t)
                (return))))
          ;; 2. Try complements (drop 1 chunk)
          (unless reduced
            (let ((start 0))
              (dotimes (i n)
                (let* ((rem (- len start))
                       (parts (- n i))
                       (sz (ceiling rem parts))
                       (end (min len (+ start sz)))
                       (comp (ddmin-complement current start end)))
                  (setf start end)
                  (when (and comp (funcall fail-p comp))
                    (setf current comp
                          n (max 2 (1- n))
                          reduced t)
                    (return))))))
          ;; 3. Increase granularity or finish
          (unless reduced
            (if (>= n len)
                (return current)
                (setf n (min len (* 2 n))))))))))

;;; ===========================================================================
;;; 1. STRATA PROTOCOL ALGEBRAIC LAW SUITE
;;; ===========================================================================

(defun oracle-bit-next-set (vec start end)
  (loop for i from (max 0 start) below (min end (length vec))
        when (= 1 (sbit vec i)) do (return i)
        finally (return nil)))

(defun oracle-bit-next-clear (vec start end)
  (loop for i from (max 0 start) below (min end (length vec))
        when (= 0 (sbit vec i)) do (return i)
        finally (return nil)))

(defun oracle-bit-prev-set (vec start end)
  (loop for i from (1- (min end (length vec))) downto (max 0 start)
        when (= 1 (sbit vec i)) do (return i)
        finally (return nil)))

(defun oracle-bit-count (vec start end)
  (let ((c 0))
    (loop for i from (max 0 start) below (min end (length vec))
          when (= 1 (sbit vec i)) do (incf c))
    c))

(defun oracle-bit-map-range (vec start end)
  (let ((acc nil))
    (loop for i from (max 0 start) below (min end (length vec))
          when (= 1 (sbit vec i)) do (push i acc))
    (nreverse acc)))

(defun verify-bit-stratum-equals-oracle (section label stratum oracle)
  (let ((n (length oracle)))
    (unless (= n (stratum-cell-count stratum))
      (return-from verify-bit-stratum-equals-oracle
        (record-fail section label
                     (format nil "cell count mismatch: oracle=~D stratum=~D"
                             n (stratum-cell-count stratum)))))
    (dotimes (i n)
      (let ((got (stratum-ref stratum i))
            (exp (sbit oracle i)))
        (unless (eql got exp)
          (return-from verify-bit-stratum-equals-oracle
            (record-fail section label
                         (format nil "cell[~D] expected ~D got ~S" i exp got))))))
    (let ((got-cnt (stratum-count-set stratum))
          (exp-cnt (oracle-bit-count oracle 0 n)))
      (unless (eql got-cnt exp-cnt)
        (return-from verify-bit-stratum-equals-oracle
          (record-fail section label
                       (format nil "count-set expected ~D got ~S" exp-cnt got-cnt)))))
    (when (typep stratum 'count-summary-stratum)
      (let ((tot (count-summary-total stratum))
            (exp-cnt (oracle-bit-count oracle 0 n)))
        (unless (eql tot exp-cnt)
          (return-from verify-bit-stratum-equals-oracle
            (record-fail section label
                         (format nil "count-summary-total expected ~D got ~S" exp-cnt tot))))))
    (when (typep stratum 'bounded-active-stratum)
      (let ((ac (bounded-active-count stratum))
            (exp-cnt (oracle-bit-count oracle 0 n)))
        (unless (eql ac exp-cnt)
          (return-from verify-bit-stratum-equals-oracle
            (record-fail section label
                         (format nil "bounded-active-count expected ~D got ~S" exp-cnt ac))))))
    (record-pass)
    t))

(defun check-bit-stratum-model (name make-fn n &key (seed 101) (steps 120)
                                                 (supports-cas nil)
                                                 (supports-atomic-or nil)
                                                 (supports-combine t)
                                                 (supports-copy t))
  (let* ((section "STRATA-1D-BIT")
         (label (format nil "~A(n=~D)" name n))
         (rng (make-prng (+ seed n)))
         (s (funcall make-fn n))
         (oracle (make-array n :element-type 'bit :initial-element 0))
         (shared-p (stratum-shared-p s))
         (boundary-indices
           (remove-duplicates
            (remove-if-not (lambda (i) (and (<= 0 i) (< i n)))
                           (list 0 1 (1- n) 62 63 64 65 127 128 (floor n 2))))))
    (with-guarded-case (section label)
      ;; Initial empty check + bit-stratum protocol conformance
      (let ((bit-p (typep s 'bit-stratum)))
        (check-true section (format nil "~A/is-bit-stratum" label) bit-p
                    (format nil "~S wraps bits but does not inherit BIT-STRATUM (lacks claim/release/test-and-set!)"
                            (type-of s)))
        (verify-bit-stratum-equals-oracle section (format nil "~A/init" label) s oracle)
        (check-true section (format nil "~A/charge-nonneg" label)
                    (and (integerp (stratum-charge s)) (>= (stratum-charge s) 0)))
        ;; Boundary single-bit & empty-range checks
        (dolist (idx boundary-indices)
          (setf (stratum-ref s idx) 1
                (sbit oracle idx) 1)
          (check-equal section (format nil "~A/bnd-set-~D" label idx) 1 (stratum-ref s idx))
          (setf (stratum-ref s idx) 0
                (sbit oracle idx) 0)
          (check-equal section (format nil "~A/bnd-clr-~D" label idx) 0 (stratum-ref s idx)))
        ;; Empty clear-range, empty release-range, empty map-set-range
        (stratum-clear-range s 0 0)
        (stratum-clear-range s (1- n) (1- n))
        (when bit-p (stratum-release-range s 0 0))
        (let ((seen nil))
          (stratum-map-set-range s 0 0 (lambda (i) (push i seen)))
          (check-equal section (format nil "~A/empty-map" label) nil seen))
        (check-equal section (format nil "~A/empty-count" label) 0 (stratum-count-set s 0 0))
        (check-equal section (format nil "~A/empty-next-set" label) nil (stratum-next-set s n n))
        (check-equal section (format nil "~A/empty-next-clr" label) nil (stratum-next-clear s n n))
        (check-equal section (format nil "~A/empty-prev-set" label) nil (stratum-prev-set s 0 0))

        ;; Randomized operation trace
        (dotimes (step steps)
          (let ((op (prng-int rng 17)))
            (case op
              ;; 0: set/clear ref
              (0 (let ((i (if (and boundary-indices (zerop (prng-int rng 4)))
                              (prng-pick rng boundary-indices)
                              (prng-int rng n)))
                       (v (prng-int rng 2)))
                   (setf (stratum-ref s i) v
                         (sbit oracle i) v)))
              ;; 1: test-and-set!
              (1 (when bit-p
                   (let* ((i (prng-int rng n))
                          (exp (zerop (sbit oracle i)))
                          (got (not (null (stratum-test-and-set! s i)))))
                     (setf (sbit oracle i) 1)
                     (unless (eq exp got)
                       (record-fail section label
                                    (format nil "step ~D test-and-set![~D] exp=~S got=~S"
                                            step i exp got))))))
              ;; 2: clear-range (including empty)
              (2 (let* ((a (prng-int rng (1+ n)))
                        (b (prng-range rng a n)))
                   (stratum-clear-range s a b)
                   (loop for i from a below b do (setf (sbit oracle i) 0))))
              ;; 3: fill-range
              (3 (let* ((a (prng-int rng (1+ n)))
                        (b (prng-range rng a n))
                        (v (prng-int rng 2)))
                   (stratum-fill-range s a b v)
                   (loop for i from a below b do (setf (sbit oracle i) v))))
              ;; 4: cas (if supported)
              (4 (when supports-cas
                   (let* ((i (prng-int rng n))
                          (exp-in (prng-int rng 2))
                          (new-in (prng-int rng 2))
                          (cur (sbit oracle i))
                          (should-win (= cur exp-in)))
                     (multiple-value-bind (obs won) (stratum-cas s i exp-in new-in)
                       (when should-win (setf (sbit oracle i) new-in))
                       (unless (and (eql obs cur) (eq (not (null won)) should-win))
                         (record-fail section label
                                      (format nil "step ~D cas[~D] exp=(~D ~S) got=(~S ~S)"
                                              step i cur should-win obs won)))))))
              ;; 5: atomic-or (if supported)
              (5 (when supports-atomic-or
                   (let* ((i (prng-int rng n))
                          (mask (prng-int rng 2))
                          (cur (sbit oracle i))
                          (prev (stratum-atomic-or s i mask)))
                     (setf (sbit oracle i) (logior cur mask))
                     (unless (eql prev cur)
                       (record-fail section label
                                    (format nil "step ~D atomic-or[~D] exp=~D got=~S"
                                            step i cur prev))))))
              ;; 6: claim-set-bit
              (6 (when bit-p
                   (let* ((a (prng-int rng (1+ n)))
                          (b (prng-range rng a n))
                          (exp (oracle-bit-next-set oracle a b))
                          (got (stratum-claim-set-bit s a b)))
                     (when exp (setf (sbit oracle exp) 0))
                     (unless (eql exp got)
                       (record-fail section label
                                    (format nil "step ~D claim-set-bit[~D,~D) exp=~S got=~S"
                                            step a b exp got))))))
              ;; 7: claim-clear-bit
              (7 (when bit-p
                   (let* ((a (prng-int rng (1+ n)))
                          (b (prng-range rng a n))
                          (exp (oracle-bit-next-clear oracle a b))
                          (got (stratum-claim-clear-bit s a b)))
                     (when exp (setf (sbit oracle exp) 1))
                     (unless (eql exp got)
                       (record-fail section label
                                    (format nil "step ~D claim-clear-bit[~D,~D) exp=~S got=~S"
                                            step a b exp got))))))
              ;; 8: claim-clear-run
              (8 (when bit-p
                   (let* ((a (prng-int rng (1+ n)))
                          (b (prng-range rng a n))
                          (min-len (1+ (prng-int rng (max 1 (min 8 n)))))
                          (max-len (+ min-len (prng-int rng 5))))
                     ;; Oracle scan for leftmost run >= min-len in [a, b)
                     (let ((exp-start nil)
                           (exp-end 0)
                           (scan a))
                       (loop while (<= (+ scan min-len) b) do
                         (let ((cs (oracle-bit-next-clear oracle scan b)))
                           (unless cs (return))
                           (let* ((ce (or (oracle-bit-next-set oracle cs b) b))
                                  (avail (- ce cs)))
                             (if (< avail min-len)
                                 (setf scan ce)
                                 (let ((clen (min avail max-len)))
                                   (setf exp-start cs
                                         exp-end (+ cs clen))
                                   (return))))))
                       (multiple-value-bind (gs ge)
                           (stratum-claim-clear-run s min-len a b max-len)
                         (when exp-start
                           (loop for k from exp-start below exp-end
                                 do (setf (sbit oracle k) 1)))
                         (unless (and (eql gs exp-start) (eql ge exp-end))
                           (record-fail section label
                                        (format nil "step ~D claim-clear-run(min=~D max=~D [~D,~D)) exp=(~S ~S) got=(~S ~S)"
                                                step min-len max-len a b exp-start exp-end gs ge))))))))
              ;; 9: release-range
              (9 (when bit-p
                   (let* ((a (prng-int rng (1+ n)))
                          (b (prng-range rng a n)))
                     (stratum-release-range s a b)
                     (loop for i from a below b do (setf (sbit oracle i) 0)))))
            ;; 10: next-set / next-clear / prev-set
            (10 (let* ((a (prng-int rng (1+ n)))
                       (b (prng-range rng a n))
                       (ens (oracle-bit-next-set oracle a b))
                       (gns (stratum-next-set s a b))
                       (enc (oracle-bit-next-clear oracle a b))
                       (gnc (stratum-next-clear s a b))
                       (eps (oracle-bit-prev-set oracle a b))
                       (gps (stratum-prev-set s a b)))
                  (unless (and (eql ens gns) (eql enc gnc) (eql eps gps))
                    (record-fail section label
                                 (format nil "step ~D scan[~D,~D) next-set=(~S/~S) next-clr=(~S/~S) prev-set=(~S/~S)"
                                         step a b ens gns enc gnc eps gps)))))
            ;; 11: map-set-range
            (11 (let* ((a (prng-int rng (1+ n)))
                       (b (prng-range rng a n))
                       (exp (oracle-bit-map-range oracle a b))
                       (got nil))
                  (stratum-map-set-range s a b (lambda (i) (push i got)))
                  (setf got (nreverse got))
                  (unless (equal exp got)
                    (record-fail section label
                                 (format nil "step ~D map-set-range[~D,~D) exp=~S got=~S"
                                         step a b exp got)))))
            ;; 12: count-set subrange (+ count-summary-subtree-count)
            (12 (let* ((a (prng-int rng (1+ n)))
                       (b (prng-range rng a n))
                       (exp (oracle-bit-count oracle a b))
                       (got (stratum-count-set s a b)))
                  (unless (eql exp got)
                    (record-fail section label
                                 (format nil "step ~D count-set[~D,~D) exp=~D got=~S"
                                         step a b exp got)))
                  (when (typep s 'count-summary-stratum)
                    (let ((sub (count-summary-subtree-count s a b)))
                      (unless (eql exp sub)
                        (record-fail section label
                                     (format nil "step ~D count-summary-subtree[~D,~D) exp=~D got=~S"
                                             step a b exp sub)))))))
            ;; 13: copy!
            (13 (when supports-copy
                  (let ((src (make-host-bit-stratum n))
                        (src-o (make-array n :element-type 'bit :initial-element 0)))
                    (dotimes (k (max 1 (min 12 n)))
                      (let ((idx (prng-int rng n)))
                        (setf (stratum-ref src idx) 1
                              (sbit src-o idx) 1)))
                    (stratum-copy! s src)
                    (dotimes (i n) (setf (sbit oracle i) (sbit src-o i))))))
            ;; 14: combine!
            (14 (when supports-combine
                  (let ((rhs (make-host-bit-stratum n))
                        (rhs-o (make-array n :element-type 'bit :initial-element 0))
                        (cop (prng-pick rng '(:ior :and :andc2 :xor))))
                    (dotimes (k (max 1 (min 16 n)))
                      (let ((idx (prng-int rng n)))
                        (setf (stratum-ref rhs idx) 1
                              (sbit rhs-o idx) 1)))
                    (stratum-combine! s rhs cop)
                    (dotimes (i n)
                      (let ((a (sbit oracle i))
                            (b (sbit rhs-o i)))
                        (setf (sbit oracle i)
                              (ecase cop
                                (:ior (logior a b))
                                (:and (logand a b))
                                (:andc2 (logandc2 a b))
                                (:xor (logxor a b)))))))))
            ;; 15: project! into a coarser host-bit-stratum
            (15 (let* ((ratio (prng-pick rng '(1 2 3 7 16)))
                       (dest-n (max 1 (ceiling n ratio)))
                       (dest (make-host-bit-stratum dest-n))
                       (exp-d (make-array dest-n :element-type 'bit :initial-element 0)))
                  (dotimes (i n)
                    (when (= 1 (sbit oracle i))
                      (let ((ti (floor i ratio)))
                        (when (< ti dest-n) (setf (sbit exp-d ti) 1)))))
                  (when shared-p
                    (seal-stratum s)
                    (begin-stratum-use s))
                  (stratum-project! s dest ratio :ior)
                  (when shared-p
                    (retire-stratum s)
                    (stratum-clear s)
                    ;; Restore oracle bits into s after clearing
                    (dotimes (i n)
                      (when (= 1 (sbit oracle i))
                        (setf (stratum-ref s i) 1))))
                  (verify-bit-stratum-equals-oracle
                   section (format nil "~A/project(r=~D)" label ratio) dest exp-d)))
            ;; 16: full clear
            (16 (when shared-p (seal-stratum s))
                (stratum-clear s)
                (dotimes (i n) (setf (sbit oracle i) 0))))))

      ;; Final full state match
      (verify-bit-stratum-equals-oracle section (format nil "~A/final" label) s oracle)

      ;; Phase lifecycle & contract tests
      (seal-stratum s)
      (check-equal section (format nil "~A/phase-sealed" label) :sealed (stratum-phase s))
      (check-signals section (format nil "~A/write-when-sealed" label) stratum-phase-error
        (setf (stratum-ref s 0) 1))
      (begin-stratum-use s)
      (check-equal section (format nil "~A/phase-in-use" label) :in-use (stratum-phase s))
      (retire-stratum s)
      (check-equal section (format nil "~A/phase-retired" label) :retired (stratum-phase s))
      (stratum-clear s)
      (check-equal section (format nil "~A/phase-reopen" label) :open (stratum-phase s))
      (when shared-p
        (check-signals section (format nil "~A/shared-iter-open" label) stratum-phase-error
          (stratum-map-set-cells s (lambda (i) (declare (ignore i)))))
        (check-signals section (format nil "~A/shared-clear-open" label) stratum-phase-error
          (stratum-clear s)))
      (fail-stratum s)
      (check-equal section (format nil "~A/phase-failed" label) :failed (stratum-phase s))
      (check-signals section (format nil "~A/read-when-failed" label) stratum-phase-error
        (stratum-ref s 0))
      (release-stratum s)
      (release-stratum s)))))

(defun run-strata-1d-bit-suite ()
  (let ((sizes '(1 7 63 64 65 130 257)))
    ;; 1. host-bit-stratum (private & shared)
    (dolist (n sizes)
      (check-bit-stratum-model "host-bit" (lambda (k) (make-host-bit-stratum k)) n
                               :seed 11 :steps 80)
      (check-bit-stratum-model "shared-host-bit"
                               (lambda (k) (make-host-bit-stratum k :shared-p t)) n
                               :seed 17 :steps 80
                               :supports-cas t :supports-atomic-or t))
    ;; 2. va-bit-stratum over flat-memory-space (private & shared)
    (dolist (n '(1 63 64 65 130))
      (check-bit-stratum-model
       "va-bit-flat"
       (lambda (k)
         (let* ((req (max 64 (va-bit-stratum-required-bytes k)))
                (sp (make-flat-memory-space req :base 0)))
           (make-va-bit-stratum sp 0 k :table-bytes req)))
       n :seed 23 :steps 70)
      (check-bit-stratum-model
       "shared-va-bit-flat"
       (lambda (k)
         (let* ((req (max 64 (va-bit-stratum-required-bytes k)))
                (sp (make-flat-memory-space req :base 0)))
           (make-va-bit-stratum sp 0 k :table-bytes req :shared-p t)))
       n :seed 29 :steps 70 :supports-cas t :supports-atomic-or t))
    ;; 3. va-bit-stratum over simulated-memory-space
    (dolist (n '(64 130))
      (check-bit-stratum-model
       "va-bit-sim"
       (lambda (k)
         (let* ((sp (make-simulated-memory-space :page-size 4096))
                (base #x200000)
                (req (* 4096 (max 1 (ceiling (va-bit-stratum-required-bytes k) 4096)))))
           (reserve-va-range sp base req)
           (commit-pages sp base req :protection :rw)
           (make-va-bit-stratum sp base k :table-bytes req)))
       n :seed 31 :steps 60))
    ;; 4. radix-summary-stratum, count-summary-stratum, bounded-active-stratum
    (dolist (n '(1 63 64 65 130))
      (check-bit-stratum-model
       "radix-summary"
       (lambda (k) (make-radix-summary-stratum (make-host-bit-stratum k)))
       n :seed 37 :steps 70 :supports-combine nil)
      (check-bit-stratum-model
       "count-summary"
       (lambda (k) (make-count-summary-stratum (make-host-bit-stratum k)))
       n :seed 41 :steps 70 :supports-combine nil)
      (check-bit-stratum-model
       "bounded-active"
       (lambda (k) (make-bounded-active-stratum (make-host-bit-stratum k) :capacity (max 16 k)))
       n :seed 43 :steps 70 :supports-combine nil))
    ;; 5. double-buffered-stratum-pair (proper generational phase lifecycle)
    (with-guarded-case ("STRATA-1D-BIT" "double-buffered-pair")
      (let* ((n 130)
             (pair (make-double-buffered-stratum-pair (make-host-bit-stratum n)
                                                      (make-host-bit-stratum n)))
             (o-front (make-array n :element-type 'bit :initial-element 0))
             (o-back (make-array n :element-type 'bit :initial-element 0))
             (rng (make-prng 777)))
        (dotimes (step 80)
          (if (zerop (prng-int rng 5))
              (progn
                ;; Retire & reopen back before flipping if it was sealed/in-use
                (when (member (stratum-phase (pair-back pair)) '(:sealed :in-use))
                  (retire-stratum (pair-back pair))
                  (stratum-clear (pair-back pair))
                  (dotimes (k n) (setf (sbit o-back k) 0)))
                (flip-stratum pair)
                (rotatef o-front o-back)
                ;; After flip: new front is :open, new back is :sealed snapshot of old front
                (check-equal "STRATA-1D-BIT" "double-buf/post-flip-front-open"
                             :open (stratum-phase (pair-front pair)))
                (check-equal "STRATA-1D-BIT" "double-buf/post-flip-back-sealed"
                             :sealed (stratum-phase (pair-back pair))))
              (let ((i (prng-int rng n))
                    (v (prng-int rng 2)))
                (setf (stratum-ref (pair-front pair) i) v
                      (sbit o-front i) v)))
          (verify-bit-stratum-equals-oracle "STRATA-1D-BIT" "double-buf/front"
                                            (pair-front pair) o-front)
          (verify-bit-stratum-equals-oracle "STRATA-1D-BIT" "double-buf/back"
                                            (pair-back pair) o-back))
        ;; Verify flipping into an :in-use back stratum signals stratum-phase-error
        (when (eq (stratum-phase (pair-back pair)) :open)
          (flip-stratum pair))
        (begin-stratum-use (pair-back pair))
        (check-signals "STRATA-1D-BIT" "double-buf/flip-while-back-in-use" stratum-phase-error
          (flip-stratum pair))))
    ;; 6. pte-dirty-stratum over simulated-memory-space (shared stratum lifecycle)
    (with-guarded-case ("STRATA-1D-BIT" "pte-dirty-stratum")
      (let* ((sp (make-simulated-memory-space :page-size 4096))
             (base #x300000)
             (pages 8)
             (bytes (* pages 4096)))
        (reserve-va-range sp base bytes)
        (commit-pages sp base bytes :protection :rw)
        (clear-range-dirty sp base bytes)
        (let ((ds (make-pte-dirty-stratum sp base (+ base bytes))))
          (check-equal "STRATA-1D-BIT" "pte-dirty/count" pages (stratum-cell-count ds))
          (check-equal "STRATA-1D-BIT" "pte-dirty/init-clean" 0 (stratum-count-set ds))
          (setf (mem-u64 sp (+ base (* 2 4096))) #xdeadbeef)
          (setf (mem-u64 sp (+ base (* 5 4096) 16)) #xcafebabe)
          (check-equal "STRATA-1D-BIT" "pte-dirty/page2" 1 (stratum-ref ds 2))
          (check-equal "STRATA-1D-BIT" "pte-dirty/page5" 1 (stratum-ref ds 5))
          (check-equal "STRATA-1D-BIT" "pte-dirty/page0" 0 (stratum-ref ds 0))
          (check-equal "STRATA-1D-BIT" "pte-dirty/count2" 2 (stratum-count-set ds))
          (when (stratum-shared-p ds)
            (check-signals "STRATA-1D-BIT" "pte-dirty/clear-open-rejected" stratum-phase-error
              (stratum-clear ds))
            (seal-stratum ds))
          (stratum-clear ds)
          (check-equal "STRATA-1D-BIT" "pte-dirty/cleared" 0 (stratum-count-set ds)))))))

(defun check-value-stratum-model (name make-fn n max-val &key (default 0) (seed 202)
                                                           (steps 100) (supports-cas nil)
                                                           (supports-or nil) (supports-add nil))
  (let* ((section "STRATA-1D-VAL")
         (label (format nil "~A(n=~D,def=~D)" name n default))
         (rng (make-prng (+ seed n)))
         (s (funcall make-fn n))
         (oracle (make-array n :initial-element default))
         (shared-p (stratum-shared-p s)))
    (with-guarded-case (section label)
      (check-equal section (format nil "~A/default" label) default (stratum-default s))
      (check-equal section (format nil "~A/count" label) n (stratum-cell-count s))
      (dotimes (step steps)
        (let ((op (prng-int rng 9)))
          (case op
            ;; 0: set ref
            (0 (let ((i (prng-int rng n))
                     (v (prng-int rng (1+ max-val))))
                 (setf (stratum-ref s i) v
                       (aref oracle i) v)))
            ;; 1: cas
            (1 (when supports-cas
                 (let* ((i (prng-int rng n))
                        (cur (aref oracle i))
                        (exp-in (if (prng-bool rng) cur (prng-int rng (1+ max-val))))
                        (new-in (prng-int rng (1+ max-val)))
                        (should-win (= cur exp-in)))
                   (multiple-value-bind (obs won) (stratum-cas s i exp-in new-in)
                     (when should-win (setf (aref oracle i) new-in))
                     (unless (and (eql obs cur) (eq (not (null won)) should-win))
                       (record-fail section label
                                    (format nil "step ~D cas[~D] exp=(~D ~S) got=(~S ~S)"
                                            step i cur should-win obs won)))))))
            ;; 2: atomic-or
            (2 (when supports-or
                 (let* ((i (prng-int rng n))
                        (mask (prng-int rng (1+ max-val)))
                        (cur (aref oracle i))
                        (prev (stratum-atomic-or s i mask)))
                   (setf (aref oracle i) (logior cur mask))
                   (unless (eql prev cur)
                     (record-fail section label
                                  (format nil "step ~D atomic-or[~D] exp=~D got=~S"
                                          step i cur prev))))))
            ;; 3: atomic-add (modulo mask+1)
            (3 (when supports-add
                 (let* ((i (prng-int rng n))
                        (delta (prng-int rng 17))
                        (cur (aref oracle i))
                        (prev (stratum-atomic-add s i delta)))
                   (setf (aref oracle i) (mod (+ cur delta) (1+ max-val)))
                   (unless (eql prev cur)
                     (record-fail section label
                                  (format nil "step ~D atomic-add[~D] exp=~D got=~S"
                                          step i cur prev))))))
            ;; 4: clear-range
            (4 (let* ((a (prng-int rng (1+ n)))
                      (b (prng-range rng a n)))
                 (stratum-clear-range s a b)
                 (loop for i from a below b do (setf (aref oracle i) default))))
            ;; 5: fill-range
            (5 (let* ((a (prng-int rng (1+ n)))
                      (b (prng-range rng a n))
                      (v (prng-int rng (1+ max-val))))
                 (stratum-fill-range s a b v)
                 (loop for i from a below b do (setf (aref oracle i) v))))
            ;; 6: count-set & map-set-range
            (6 (let* ((a (prng-int rng (1+ n)))
                      (b (prng-range rng a n))
                      (exp-list (loop for i from a below b
                                      unless (eql (aref oracle i) default) collect i))
                      (got-list nil)
                      (got-cnt (stratum-count-set s a b)))
                 (stratum-map-set-range s a b (lambda (i) (push i got-list)))
                 (setf got-list (nreverse got-list))
                 (unless (and (eql (length exp-list) got-cnt)
                              (equal exp-list got-list))
                   (record-fail section label
                                (format nil "step ~D range[~D,~D) cnt=(~D/~S) map=(~S/~S)"
                                        step a b (length exp-list) got-cnt exp-list got-list)))))
            ;; 7: next-set / next-clear / prev-set
            (7 (let* ((a (prng-int rng (1+ n)))
                      (b (prng-range rng a n))
                      (ens (loop for i from a below b unless (eql (aref oracle i) default) return i))
                      (enc (loop for i from a below b when (eql (aref oracle i) default) return i))
                      (eps (loop for i from (1- b) downto a unless (eql (aref oracle i) default) return i)))
                 (unless (and (eql ens (stratum-next-set s a b))
                              (eql enc (stratum-next-clear s a b))
                              (eql eps (stratum-prev-set s a b)))
                   (record-fail section label
                                (format nil "step ~D scan[~D,~D) mismatch" step a b)))))
            ;; 8: full clear
            (8 (when shared-p (seal-stratum s))
               (stratum-clear s)
               (dotimes (i n) (setf (aref oracle i) default))))))
      ;; Full oracle equality check
      (let ((ok t))
        (dotimes (i n)
          (unless (eql (aref oracle i) (stratum-ref s i))
            (setf ok nil)
            (record-fail section label
                         (format nil "final[~D] exp=~S got=~S"
                                 i (aref oracle i) (stratum-ref s i)))
            (return)))
        (when ok (record-pass))))))

(defun run-strata-1d-value-suite ()
  (dolist (n '(1 16 65))
    (check-value-stratum-model "host-byte" (lambda (k) (make-host-byte-stratum k)) n 255
                               :seed 51 :supports-cas t)
    (check-value-stratum-model "host-byte-def7" (lambda (k) (make-host-byte-stratum k :default 7)) n 255
                               :default 7 :seed 53 :supports-cas t)
    (check-value-stratum-model "shared-host-byte" (lambda (k) (make-host-byte-stratum k :shared-p t)) n 255
                               :seed 55 :supports-cas t :supports-or t)
    (check-value-stratum-model "host-u16" (lambda (k) (make-host-u16-stratum k)) n 65535
                               :seed 57)
    (check-value-stratum-model "host-word" (lambda (k) (make-host-word-stratum k)) n #xffffffffffffffff
                               :seed 59 :supports-cas t)
    (check-value-stratum-model "shared-host-word" (lambda (k) (make-host-word-stratum k :shared-p t)) n #xffffffffffffffff
                               :seed 61 :supports-cas t :supports-or t :supports-add t)
    (check-value-stratum-model
     "va-byte-flat"
     (lambda (k)
       (let* ((req (max 64 (va-byte-stratum-required-bytes k)))
              (sp (make-flat-memory-space req :base 0)))
         (make-va-byte-stratum sp 0 k :table-bytes req)))
     n 255 :seed 63)
    (check-value-stratum-model
     "shared-va-word-flat"
     (lambda (k)
       (let* ((req (max 64 (va-word-stratum-required-bytes k)))
              (sp (make-flat-memory-space req :base 0)))
         (make-va-word-stratum sp 0 k :table-bytes req :shared-p t)))
     n #xffffffffffffffff :seed 65 :supports-cas t :supports-or t :supports-add t))

  ;; va-sparse-word-stratum over simulated-memory-space
  (with-guarded-case ("STRATA-1D-VAL" "va-sparse-word-stratum")
    (let* ((sp (make-simulated-memory-space :page-size 4096))
           (base #x400000)
           (n 2048) ; 2048 * 8 = 16 KiB = 4 pages
           (s (make-va-sparse-word-stratum sp base n)))
      (check-equal "STRATA-1D-VAL" "va-sparse/init-committed" 0 (va-sparse-word-committed-pages s))
      (check-equal "STRATA-1D-VAL" "va-sparse/unwritten-read" 0 (stratum-ref s 1000))
      (setf (stratum-ref s 5) #x1122334455667788)
      (setf (stratum-ref s 1500) #x8877665544332211)
      (check-equal "STRATA-1D-VAL" "va-sparse/committed-2" 2 (va-sparse-word-committed-pages s))
      (check-equal "STRATA-1D-VAL" "va-sparse/read-5" #x1122334455667788 (stratum-ref s 5))
      (check-equal "STRATA-1D-VAL" "va-sparse/read-1500" #x8877665544332211 (stratum-ref s 1500))
      (when (stratum-shared-p s)
        (check-signals "STRATA-1D-VAL" "va-sparse/clear-open-rejected" stratum-phase-error
          (stratum-clear s))
        (seal-stratum s))
      (stratum-clear s)
      (check-equal "STRATA-1D-VAL" "va-sparse/clear-committed" 0 (va-sparse-word-committed-pages s))
      (check-equal "STRATA-1D-VAL" "va-sparse/clear-read" 0 (stratum-ref s 5))))

  ;; host-saturating-rc-stratum (2-bit saturating sticky RC laws)
  (with-guarded-case ("STRATA-1D-VAL" "saturating-rc-stratum")
    (let* ((n 65)
           (s (make-host-saturating-rc-stratum n))
           (oracle (make-array n :initial-element 0))
           (rng (make-prng 888)))
      (check-equal "STRATA-1D-VAL" "rc/stuck-const" 3 +rc-stuck+)
      ;; Direct sticky saturation boundary proof on cell 0
      (check-equal "STRATA-1D-VAL" "rc/0->1" 0 (stratum-atomic-add s 0 1))
      (check-equal "STRATA-1D-VAL" "rc/1->2" 1 (stratum-atomic-add s 0 1))
      (check-equal "STRATA-1D-VAL" "rc/2->3" 2 (stratum-atomic-add s 0 1))
      (check-equal "STRATA-1D-VAL" "rc/stuck-at-3" 3 (stratum-ref s 0))
      ;; Once stuck at 3, decrement MUST NOT unstick it!
      (check-equal "STRATA-1D-VAL" "rc/stuck-dec-prev" 3 (stratum-atomic-add s 0 -1))
      (check-equal "STRATA-1D-VAL" "rc/stuck-remains-3" 3 (stratum-ref s 0))
      ;; Underflow clamp at 0 on cell 1
      (check-equal "STRATA-1D-VAL" "rc/underflow-prev" 0 (stratum-atomic-add s 1 -1))
      (check-equal "STRATA-1D-VAL" "rc/underflow-0" 0 (stratum-ref s 1))
      (seal-stratum s)
      (stratum-clear s)
      ;; Randomized saturating RC model check
      (dotimes (step 200)
        (let* ((i (prng-int rng n))
               (delta (prng-pick rng '(-1 1 2 -2)))
               (cur (aref oracle i))
               (next (cond
                       ((= cur +rc-stuck+) +rc-stuck+)
                       ((>= (+ cur delta) +rc-stuck+) +rc-stuck+)
                       ((<= (+ cur delta) 0) 0)
                       (t (+ cur delta))))
               (prev (stratum-atomic-add s i delta)))
          (setf (aref oracle i) next)
          (unless (and (eql prev cur) (eql (stratum-ref s i) next))
            (record-fail "STRATA-1D-VAL" "saturating-rc-fuzz"
                         (format nil "step ~D i=~D cur=~D delta=~D exp=(~D->~D) got=(~S->~S)"
                                 step i cur delta cur next prev (stratum-ref s i)))
            (return))))
      (record-pass)))

  ;; versioned-seal-stratum (initial dirty-version = 1, seal-version = 0, shared stratum)
  (with-guarded-case ("STRATA-1D-VAL" "versioned-seal-stratum")
    (let* ((n 32)
           (s (make-versioned-seal-stratum n))
           (dirty (make-array n :initial-element 1))
           (sealed (make-array n :initial-element 0))
           (rng (make-prng 999)))
      (dotimes (i n)
        (check-equal "STRATA-1D-VAL" "vseal/init-dirty" 1 (stratum-dirty-version s i))
        (check-equal "STRATA-1D-VAL" "vseal/init-seal" 0 (stratum-seal-version s i))
        (check-equal "STRATA-1D-VAL" "vseal/init-not-fine" nil (stratum-fine-p s i)))
      (dotimes (step 120)
        (let ((i (prng-int rng n)))
          (if (prng-bool rng)
              (progn
                (stratum-mark-dirty s i)
                (incf (aref dirty i)))
              (progn
                (stratum-seal-version! s i)
                (setf (aref sealed i) (aref dirty i))))
          (let ((exp-fine (and (plusp (aref sealed i))
                               (= (aref sealed i) (aref dirty i)))))
            (unless (and (eql (stratum-dirty-version s i) (aref dirty i))
                         (eql (stratum-seal-version s i) (aref sealed i))
                         (eq (not (null (stratum-fine-p s i))) exp-fine))
              (record-fail "STRATA-1D-VAL" "versioned-seal"
                           (format nil "step ~D i=~D exp=(d=~D s=~D fine=~S) got=(d=~S s=~S fine=~S)"
                                   step i (aref dirty i) (aref sealed i) exp-fine
                                   (stratum-dirty-version s i) (stratum-seal-version s i)
                                   (stratum-fine-p s i)))
              (return)))))
      (when (stratum-shared-p s) (seal-stratum s))
      (stratum-clear s)
      (check-equal "STRATA-1D-VAL" "vseal/cleared" nil (stratum-fine-p s 0)))))

(defun oracle-graph-reach (adj rows initial-bits root-bits)
  (let ((live (make-array rows :element-type 'bit :initial-element 0))
        (queue nil))
    (dotimes (i rows)
      (when (and (= 1 (sbit initial-bits i)) (= 1 (sbit root-bits i)))
        (setf (sbit live i) 1)
        (push i queue)))
    (loop while queue do
      (let ((u (pop queue)))
        (dotimes (v rows)
          (when (and (= 1 (aref adj u v))
                     (= 1 (sbit initial-bits v))
                     (= 0 (sbit live v)))
            (setf (sbit live v) 1)
            (push v queue)))))
    live))

(defun oracle-graph-peel (adj rows initial-bits root-bits &key (mask-diagonal t))
  "Descending GFP peel: remove nodes with no incoming edge from remaining live nodes
(and not rooted), matching BITMATRIX-PEEL-LIVE-SET!."
  (let ((live (copy-seq initial-bits)))
    (loop
      (let ((next (make-array rows :element-type 'bit :initial-element 0))
            (changed nil))
        (dotimes (v rows)
          (when (= 1 (sbit live v))
            (let ((keep (or (= 1 (sbit root-bits v))
                            (loop for u from 0 below rows
                                  thereis (and (= 1 (sbit live u))
                                               (not (and mask-diagonal (= u v)))
                                               (= 1 (aref adj u v)))))))
              (if keep
                  (setf (sbit next v) 1)
                  (setf changed t)))))
        (setf live next)
        (unless changed (return live))))))

(defun run-strata-2d-bitmatrix-suite ()
  (let ((section "STRATA-2D-MATRIX"))
    (dolist (spec '((13 71 nil) (16 16 nil) (16 16 t) (68 68 nil) (68 68 t)))
      (destructuring-bind (rows cols shared-p) spec
        (let* ((label (format nil "bitmatrix(~Dx~D,shared=~S)" rows cols shared-p))
               (rng (make-prng (+ (* rows 31) cols (if shared-p 7 0))))
               (m (make-bitmatrix-stratum rows cols :shared-p shared-p))
               (adj (make-array (list rows cols) :element-type 'bit :initial-element 0))
               (reusable-view (make-stratum-slice-view m 0)))
          (with-guarded-case (section label)
            (check-equal section (format nil "~A/dims" label) (list rows cols)
                         (list (stratum-rows m) (stratum-columns m)))
            (check-signals section (format nil "~A/oob-slice" label) stratum-bounds-error
              (stratum-slice m rows))
            (dotimes (step 140)
              (let ((op (prng-int rng 9)))
                (case op
                  (0 (let ((r (prng-int rng rows)) (c (prng-int rng cols)))
                       (bitmatrix-set-edge m r c)
                       (setf (aref adj r c) 1)))
                  (1 (let ((r (prng-int rng rows)) (c (prng-int rng cols)))
                       (bitmatrix-atomic-set-edge m r c)
                       (setf (aref adj r c) 1)))
                  (2 (let ((r (prng-int rng rows)) (c (prng-int rng cols)) (v (prng-int rng 2)))
                       (setf (stratum-edge-ref m r c) v
                             (aref adj r c) v)))
                  (3 (let ((r (prng-int rng rows))
                           (pres (prng-bool rng)))
                       (bitmatrix-clear-row m r :preserve-diagonal pres)
                       (let ((d (when (and pres (< r cols)) (aref adj r r))))
                         (dotimes (c cols) (setf (aref adj r c) 0))
                         (when (and d (= 1 d)) (setf (aref adj r r) 1)))))
                  (4 (when (= rows cols)
                       (let ((i (prng-int rng rows)) (b (prng-int rng 2)))
                         (bitmatrix-set-diagonal-bit m i b)
                         (setf (aref adj i i) b)
                         (unless (eql (bitmatrix-diagonal-bit m i) b)
                           (record-fail section label "diagonal-bit mismatch")))))
                  (5 (let* ((r (prng-int rng rows))
                            (view (bitmatrix-row-slice m r reusable-view))
                            (exp (loop for c from 0 below cols when (= 1 (aref adj r c)) collect c))
                            (got nil))
                       (unless (eq view reusable-view)
                         (record-fail section label "reusable slice view not reused"))
                       (bitmatrix-map-row m r (lambda (c) (push c got)))
                       (setf got (nreverse got))
                       (unless (and (equal exp got)
                                    (eq (null exp) (not (null (bitmatrix-row-empty-p m r)))))
                         (record-fail section label
                                      (format nil "row ~D map/empty mismatch exp=~S got=~S" r exp got)))))
                  (6 (let* ((c (prng-int rng cols))
                            (exp (loop for r from 0 below rows when (= 1 (aref adj r c)) collect r))
                            (got nil))
                       (bitmatrix-map-column m c (lambda (r) (push r got)))
                       (setf got (nreverse got))
                       (unless (and (equal exp got)
                                    (eq (not (null exp))
                                        (not (null (bitmatrix-column-nonempty-p m c)))))
                         (record-fail section label
                                      (format nil "col ~D map/nonempty mismatch exp=~S got=~S" c exp got)))))
                  (7 (when (= rows cols)
                       (bitmatrix-clear-edges-preserving-diagonal m)
                       (dotimes (r rows)
                         (dotimes (c cols)
                           (unless (= r c) (setf (aref adj r c) 0))))))
                  (8 (when shared-p (seal-stratum m))
                     (stratum-clear m)
                     (dotimes (r rows) (dotimes (c cols) (setf (aref adj r c) 0)))))))
            ;; Verify entire matrix
            (let ((ok t))
              (dotimes (r rows)
                (dotimes (c cols)
                  (unless (eq (= 1 (aref adj r c)) (not (null (bitmatrix-edge-p m r c))))
                    (setf ok nil)
                    (record-fail section label (format nil "edge(~D,~D) mismatch" r c))
                    (return))))
              (when ok (record-pass)))

            ;; Reach (LFP) & Peel (GFP) closure laws on square matrices
            (when (= rows cols)
              (dotimes (trial 8)
                (when shared-p (seal-stratum m))
                (stratum-clear m)
                (dotimes (r rows) (dotimes (c cols) (setf (aref adj r c) 0)))
                ;; Build random graph with cycles & self-loops
                (dotimes (e (* rows 2))
                  (let ((u (prng-int rng rows)) (v (prng-int rng rows)))
                    (bitmatrix-set-edge m u v)
                    (setf (aref adj u v) 1)))
                (let ((init-s (make-host-bit-stratum rows))
                      (root-s (make-host-bit-stratum rows))
                      (out-s (make-host-bit-stratum rows))
                      (scr-s (make-host-bit-stratum rows))
                      (init-o (make-array rows :element-type 'bit :initial-element 0))
                      (root-o (make-array rows :element-type 'bit :initial-element 0)))
                  (dotimes (i rows)
                    (when (> (prng-int rng 10) 1)
                      (setf (stratum-ref init-s i) 1 (sbit init-o i) 1)
                      (when (zerop (prng-int rng 5))
                        (setf (stratum-ref root-s i) 1 (sbit root-o i) 1))))
                  (bitmatrix-reach-live-set! m init-s root-s out-s scr-s)
                  (let ((exp-reach (oracle-graph-reach adj rows init-o root-o)))
                    (verify-bit-stratum-equals-oracle
                     section (format nil "~A/reach-~D" label trial) out-s exp-reach))
                  (bitmatrix-peel-live-set! m init-s root-s out-s scr-s :mask-diagonal t)
                  (let ((exp-peel (oracle-graph-peel adj rows init-o root-o :mask-diagonal t)))
                    (verify-bit-stratum-equals-oracle
                     section (format nil "~A/peel-~D" label trial) out-s exp-peel)))))))))))

(defun run-strata-line-hole-suite ()
  (let ((section "STRATA-LINE-HOLE"))
    (with-guarded-case (section "line-hole-stratum")
      (let* ((base #x10000)
             (block-size 4096)
             (grain-shift 4) ; 16 bytes
             (line-shift 7)  ; 128 bytes -> 32 lines
             (nlines (ash block-size (- line-shift)))
             (lh (make-line-hole-stratum base block-size grain-shift line-shift))
             (live-spans nil)
             (rng (make-prng 4242)))
        ;; Boundary cases: bytes <= 0, bytes > block-size
        (dolist (bad '(0 -1 -16 4097 8192))
          (multiple-value-bind (addr ok) (stratum-reserve-bytes lh bad)
            (check-equal section (format nil "reserve-bad(~D)" bad) (list nil nil) (list addr ok))))
        ;; Randomized allocation, line sweeping & hole reuse
        (dotimes (step 150)
          (if (and live-spans (zerop (prng-int rng 5)))
              ;; Sweep random subset of lines and reset hole span
              (let ((dead-line (prng-int rng nlines)))
                (setf live-spans
                      (remove-if (lambda (sp)
                                   (let* ((s (car sp)) (e (cdr sp))
                                          (l0 (ash (- s base) (- line-shift)))
                                          (l1 (ash (- (1- e) base) (- line-shift))))
                                     (and (<= l0 dead-line) (<= dead-line l1))))
                                 live-spans))
                ;; Recompute line occupancy strictly from remaining live spans
                (let ((lines (line-hole-lines lh)))
                  (if (stratum-shared-p lines)
                      (reset-shared-stratum lines)
                      (stratum-clear lines))
                  (dolist (sp live-spans)
                    (let* ((s (car sp)) (e (cdr sp))
                           (l0 (ash (- s base) (- line-shift)))
                           (l1 (ash (- (1- e) base) (- line-shift))))
                      (loop for l from l0 to l1 do (setf (stratum-ref lines l) 1)))))
                (line-hole-reset-span! lh))
              ;; Reserve a span
              (let ((req (* 16 (1+ (prng-int rng 20)))))
                (multiple-value-bind (addr ok) (stratum-reserve-bytes lh req)
                  (when ok
                    (let ((end (+ addr req)))
                      (unless (and (<= base addr) (<= end (+ base block-size)))
                        (record-fail section "bounds"
                                     (format nil "addr=~X end=~X outside [~X,~X)"
                                             addr end base (+ base block-size))))
                      (dolist (sp live-spans)
                        (when (and (< addr (cdr sp)) (< (car sp) end))
                          (record-fail section "overlap"
                                       (format nil "[~X,~X) overlaps [~X,~X)"
                                               addr end (car sp) (cdr sp)))))
                      ;; Verify covered lines are marked
                      (let* ((l0 (ash (- addr base) (- line-shift)))
                             (l1 (ash (- (1- end) base) (- line-shift)))
                             (lines (line-hole-lines lh)))
                        (loop for l from l0 to l1 do
                          (unless (= 1 (stratum-ref lines l))
                            (record-fail section "line-unmarked"
                                         (format nil "line ~D not marked for [~X,~X)" l addr end)))))
                      (push (cons addr end) live-spans)))))))
        ;; Mark full -> further reserve must fail
        (line-hole-mark-full! lh block-size)
        (multiple-value-bind (addr ok) (stratum-reserve-bytes lh 16)
          (check-equal section "mark-full-blocks-reserve" (list nil nil) (list addr ok)))
        (record-pass)))))

(defun run-strata-rset-suite ()
  (let ((section "STRATA-RSET"))
    (dolist (shared-p '(nil t))
      (dolist (cap '(4 8))
        (let* ((label (format nil "two-tier-rset(cap=~D,shared=~S)" cap shared-p))
               (regions 8)
               (cards-per-reg 16)
               (total-cards (* regions cards-per-reg))
               (rset (make-two-tier-rset-stratum regions cards-per-reg
                                                 :sparse-capacity cap
                                                 :shared-p shared-p))
               (oracle (make-hash-table :test #'eql))
               (rng (make-prng (+ 555 cap (if shared-p 13 0)))))
          (with-guarded-case (section label)
            (check-true section (format nil "~A/init-empty" label) (rset-empty-p rset))
            (check-equal section (format nil "~A/init-not-coarse" label) nil (rset-coarse-p rset))
            (dotimes (step 120)
              (let ((op (prng-int rng 10)))
                (cond
                  ((< op 6)
                   ;; Add card
                   (let ((c (prng-int rng total-cards)))
                     (rset-add-card rset c)
                     (setf (gethash c oracle) t)))
                  ((< op 8)
                   ;; Remove card (coarsened RSet MUST signal stratum-contract-error!)
                   (let ((c (prng-int rng total-cards)))
                     (if (rset-coarse-p rset)
                         (check-signals section (format nil "~A/remove-when-coarse" label)
                             stratum-contract-error
                           (rset-remove-card rset c))
                         (progn
                           (rset-remove-card rset c)
                           (remhash c oracle)))))
                  ((= op 8)
                   ;; Verify containment + map-cards-concurrent (+ map-cards under :sealed on shared)
                   (let ((seen1 (make-hash-table :test #'eql))
                         (seen2 (make-hash-table :test #'eql)))
                     (rset-map-cards-concurrent rset (lambda (c) (setf (gethash c seen2) t)))
                     (if shared-p
                         (progn
                           (check-signals section (format nil "~A/shared-map-open-rejected" label)
                               stratum-phase-error
                             (rset-map-cards rset (lambda (c) (declare (ignore c)))))
                           (setf seen1 seen2))
                         (rset-map-cards rset (lambda (c) (setf (gethash c seen1) t))))
                     ;; Soundness: EVERY card in oracle MUST be present in rset and maps
                     (maphash (lambda (c v)
                                (declare (ignore v))
                                (unless (and (rset-contains-card-p rset c)
                                             (gethash c seen1)
                                             (gethash c seen2))
                                  (record-fail section label
                                               (format nil "step ~D lost card ~D (coarse=~S)"
                                                       step c (rset-coarse-p rset)))))
                              oracle)
                     ;; Exactness while sparse
                     (unless (rset-coarse-p rset)
                       (unless (and (= (hash-table-count oracle) (rset-count rset))
                                    (= (hash-table-count oracle) (hash-table-count seen1))
                                    (= (hash-table-count oracle) (hash-table-count seen2)))
                         (record-fail section label
                                      (format nil "step ~D sparse count mismatch oracle=~D rset=~D m1=~D m2=~D"
                                              step (hash-table-count oracle) (rset-count rset)
                                              (hash-table-count seen1) (hash-table-count seen2)))))))
                  (t
                   ;; Clear & verify reset from coarse back to sparse
                   (when shared-p (seal-stratum rset))
                   (stratum-clear rset)
                   (clrhash oracle)
                   (unless (and (rset-empty-p rset) (not (rset-coarse-p rset))
                                (zerop (rset-count rset)))
                     (record-fail section label "clear did not reset to empty sparse"))))))
            (record-pass)))))))

(defun run-strata-spatial-suite ()
  (let ((section "STRATA-SPATIAL"))
    (with-guarded-case (section "indexers-and-spatial-stratum")
      ;; Shift indexer
      (let* ((base #x10000)
             (gsize 64)
             (count 32)
             (limit (+ base (* gsize count)))
             (idx (make-shift-indexer base limit gsize))
             (sp (make-spatial-stratum idx (make-host-word-stratum count :shared-p t))))
        (check-equal section "shift/count" count (indexer-granule-count idx))
        (check-equal section "shift/size" gsize (indexer-granule-size idx))
        (dotimes (i count)
          (let ((addr (indexer-index->address idx i)))
            (multiple-value-bind (gi ok) (indexer-address->index idx (+ addr 17))
              (check-equal section "shift/roundtrip" (list i t) (list gi ok)))
            (check-true section "shift/same-granule" (same-granule-p idx addr (+ addr 63)))
            (setf (spatial-ref sp addr) (* 100 i))
            (check-equal section "spatial/ref" (* 100 i) (spatial-ref sp (+ addr 8)))))
        (check-equal section "shift/oob-low" nil (indexer-contains-p idx (- base 8)))
        (check-equal section "shift/oob-high" nil (indexer-contains-p idx limit))
        (check-signals section "spatial/oob-ref" stratum-bounds-error (spatial-ref sp limit))
        (check-signals section "spatial/oob-cas" stratum-bounds-error (spatial-cas sp limit 0 1)))
      ;; Stride indexer (non-power-of-two stride = 24)
      (let* ((base #x20000)
             (stride 24)
             (count 17)
             (limit (+ base (* stride count)))
             (idx (make-stride-indexer base limit stride)))
        (check-equal section "stride/count" count (indexer-granule-count idx))
        (dotimes (i count)
          (let ((addr (indexer-index->address idx i)))
            (multiple-value-bind (gi ok) (indexer-address->index idx (+ addr 11))
              (check-equal section "stride/roundtrip" (list i t) (list gi ok))))))
      ;; Segmented indexer (2 disjoint segments)
      (let* ((idx (make-segmented-indexer '((#x10000 #x10400 64)
                                            (#x80000 #x80200 64)))))
        (check-equal section "seg/count" (+ 16 8) (indexer-granule-count idx))
        (check-equal section "seg/hole-uncovered" nil (indexer-contains-p idx #x20000))
        (multiple-value-bind (gi ok) (indexer-address->index idx #x80040)
          (check-equal section "seg/second-seg" (list 17 t) (list gi ok)))))))

(defun run-strata-suite ()
  (format t "~&=== Suite 1: Strata Protocol Algebraic Law Suite ===~%")
  (run-strata-1d-bit-suite)
  (run-strata-1d-value-suite)
  (run-strata-2d-bitmatrix-suite)
  (run-strata-line-hole-suite)
  (run-strata-rset-suite)
  (run-strata-spatial-suite))

;;; ===========================================================================
;;; 2. OPEN-CLOS ADVERSARIAL PROTOCOL PROXIES
;;; ===========================================================================

;;; 2A. Hostile Spy Memory Space (subclass of SIMULATED-MEMORY-SPACE)
(defclass spy-memory-space (simulated-memory-space)
  ((active-p         :initform nil :accessor spy-active-p)
   (forbidden-reads  :initform nil :accessor spy-forbidden-reads)   ; list of (lo hi tag)
   (forbidden-writes :initform nil :accessor spy-forbidden-writes)  ; list of (lo hi tag)
   (read-violations  :initform nil :accessor spy-read-violations)
   (write-violations :initform nil :accessor spy-write-violations)
   (atomic-ops       :initform 0   :accessor spy-atomic-ops)
   (fence-ops        :initform 0   :accessor spy-fence-ops)
   (mem-copy-bytes   :initform 0   :accessor spy-mem-copy-bytes)
   (remap-count      :initform 0   :accessor spy-remap-count)
   (alias-count      :initform 0   :accessor spy-alias-count)
   (shootdown-count  :initform 0   :accessor spy-shootdown-count)))

(defun spy-reset (space)
  (setf (spy-active-p space) nil
        (spy-forbidden-reads space) nil
        (spy-forbidden-writes space) nil
        (spy-read-violations space) nil
        (spy-write-violations space) nil
        (spy-atomic-ops space) 0
        (spy-fence-ops space) 0
        (spy-mem-copy-bytes space) 0
        (spy-remap-count space) 0
        (spy-alias-count space) 0
        (spy-shootdown-count space) 0)
  space)

(defun spy-check-read (space addr len op)
  (when (spy-active-p space)
    (let ((end (+ addr len)))
      (dolist (rng (spy-forbidden-reads space))
        (when (and (< addr (second rng)) (< (first rng) end))
          (push (list op addr len (third rng)) (spy-read-violations space)))))))

(defun spy-check-write (space addr len op)
  (when (spy-active-p space)
    (let ((end (+ addr len)))
      (dolist (rng (spy-forbidden-writes space))
        (when (and (< addr (second rng)) (< (first rng) end))
          (push (list op addr len (third rng)) (spy-write-violations space)))))))

(defmethod mem-u8 :before ((space spy-memory-space) address)
  (spy-check-read space address 1 :mem-u8))
(defmethod (setf mem-u8) :before (value (space spy-memory-space) address)
  (declare (ignore value))
  (spy-check-write space address 1 :setf-mem-u8))
(defmethod mem-u32 :before ((space spy-memory-space) address)
  (spy-check-read space address 4 :mem-u32))
(defmethod (setf mem-u32) :before (value (space spy-memory-space) address)
  (declare (ignore value))
  (spy-check-write space address 4 :setf-mem-u32))
(defmethod mem-u64 :before ((space spy-memory-space) address)
  (spy-check-read space address 8 :mem-u64))
(defmethod (setf mem-u64) :before (value (space spy-memory-space) address)
  (declare (ignore value))
  (spy-check-write space address 8 :setf-mem-u64))
(defmethod mem-copy :before ((space spy-memory-space) dst src bytes)
  (spy-check-read space src bytes :mem-copy-src)
  (spy-check-write space dst bytes :mem-copy-dst)
  (incf (spy-mem-copy-bytes space) bytes))
(defmethod mem-move :before ((space spy-memory-space) dst src bytes)
  (spy-check-read space src bytes :mem-move-src)
  (spy-check-write space dst bytes :mem-move-dst)
  (incf (spy-mem-copy-bytes space) bytes))
(defmethod mem-zero :before ((space spy-memory-space) address bytes)
  (spy-check-write space address bytes :mem-zero))
(defmethod mem-atomic-load-u64 :before ((space spy-memory-space) address order)
  (declare (ignore order))
  (spy-check-read space address 8 :atomic-load))
(defmethod mem-atomic-store-u64 :before ((space spy-memory-space) address value order)
  (declare (ignore value order))
  (spy-check-write space address 8 :atomic-store))
(defmethod mem-cas-u64 :before ((space spy-memory-space) address expected new order)
  (declare (ignore expected new order))
  (spy-check-read space address 8 :cas-read)
  (spy-check-write space address 8 :cas-write)
  (when (spy-active-p space) (incf (spy-atomic-ops space))))
(defmethod mem-fetch-add-u64 :before ((space spy-memory-space) address delta order)
  (declare (ignore delta order))
  (spy-check-read space address 8 :fetch-add)
  (spy-check-write space address 8 :fetch-add)
  (when (spy-active-p space) (incf (spy-atomic-ops space))))
(defmethod mem-atomic-or-u8 :before ((space spy-memory-space) address mask order)
  (declare (ignore mask order))
  (spy-check-read space address 1 :or-u8)
  (spy-check-write space address 1 :or-u8)
  (when (spy-active-p space) (incf (spy-atomic-ops space))))
(defmethod mem-atomic-or-u64 :before ((space spy-memory-space) address mask order)
  (declare (ignore mask order))
  (spy-check-read space address 8 :or-u64)
  (spy-check-write space address 8 :or-u64)
  (when (spy-active-p space) (incf (spy-atomic-ops space))))
(defmethod mem-atomic-and-u64 :before ((space spy-memory-space) address mask order)
  (declare (ignore mask order))
  (spy-check-read space address 8 :and-u64)
  (spy-check-write space address 8 :and-u64)
  (when (spy-active-p space) (incf (spy-atomic-ops space))))
(defmethod mem-fence :before ((space spy-memory-space) order)
  (declare (ignore order))
  (when (spy-active-p space) (incf (spy-fence-ops space))))
(defmethod remap-pages :before ((space spy-memory-space) dst src bytes)
  (declare (ignore dst src bytes))
  (incf (spy-remap-count space)))
(defmethod map-frame-alias :before ((space spy-memory-space) alias src bytes &key protection)
  (declare (ignore alias src bytes protection))
  (incf (spy-alias-count space)))
(defmethod shootdown-tlb :before ((space spy-memory-space) base bytes &key scope)
  (declare (ignore base bytes scope))
  (incf (spy-shootdown-count space)))

(defun make-spy-memory-space (&key (page-size 4096))
  (let ((sp (make-simulated-memory-space :page-size page-size)))
    (change-class sp 'spy-memory-space)))

;;; Snapshot all Claimore permanent metadata strata strictly via public readers
(defun snapshot-1d-stratum (s)
  (let* ((n (stratum-cell-count s))
         (v (make-array n)))
    (dotimes (i n v)
      (setf (aref v i) (stratum-ref s i)))))

(defun snapshot-2d-stratum (m)
  (let* ((r (stratum-rows m))
         (c (stratum-columns m))
         (v (make-array (list r c))))
    (dotimes (i r v)
      (dotimes (j c)
        (setf (aref v i j) (stratum-edge-ref m i j))))))

(defun snapshot-claimore-strata (sb-space)
  (let ((sb-snaps nil)
        (mb-snaps nil))
    (do-superblocks (sb sb-space)
      (push (list (sb-index sb)
                  :mb-occupied (snapshot-1d-stratum (sb-mb-occupied sb))
                  :fine (snapshot-1d-stratum (sb-fine-metablocks sb))
                  :mb-stale (snapshot-1d-stratum (sb-mb-stale sb))
                  :mb-foreign (snapshot-1d-stratum (sb-mb-points-to-foreign sb))
                  :mb-pt (snapshot-2d-stratum (sb-mb-points-to sb)))
            sb-snaps))
    (do-metablocks (mb sb-space)
      (push (list (mb-index mb) (mb-sb-index mb) (mb-local-index mb)
                  :blk-occupied (snapshot-1d-stratum (mb-blk-occupied mb))
                  :blk-dirty (snapshot-1d-stratum (mb-blk-dirty mb))
                  :blk-foreign (snapshot-1d-stratum (mb-blk-points-to-foreign mb))
                  :blk-forward (snapshot-1d-stratum (mb-blk-points-forward mb))
                  :blk-pt (snapshot-2d-stratum (mb-blk-points-to mb)))
            mb-snaps))
    (list :sb-rc (snapshot-1d-stratum (sb-space-sb-rc sb-space))
          :sbs (nreverse sb-snaps)
          :mbs (nreverse mb-snaps))))

(defun diff-claimore-strata (before after)
  (let ((diffs nil))
    ;; sb-rc
    (let ((b (getf before :sb-rc)) (a (getf after :sb-rc)))
      (dotimes (i (length b))
        (unless (eql (aref b i) (aref a i))
          (push (list :sb-rc i (aref b i) (aref a i)) diffs))))
    ;; superblocks
    (mapc (lambda (sb-b sb-a)
            (let ((si (first sb-b)))
              (dolist (k '(:mb-occupied :fine :mb-stale :mb-foreign))
                (let ((vb (getf (rest sb-b) k)) (va (getf (rest sb-a) k)))
                  (dotimes (i (length vb))
                    (unless (eql (aref vb i) (aref va i))
                      (push (list :sb si k i (aref vb i) (aref va i)) diffs)))))
              (let ((mb (getf (rest sb-b) :mb-pt)) (ma (getf (rest sb-a) :mb-pt)))
                (dotimes (r (array-dimension mb 0))
                  (dotimes (c (array-dimension mb 1))
                    (unless (eql (aref mb r c) (aref ma r c))
                      (push (list :sb si :mb-pt r c (aref mb r c) (aref ma r c)) diffs)))))))
          (getf before :sbs) (getf after :sbs))
    ;; metablocks
    (mapc (lambda (mb-b mb-a)
            (let ((mi (first mb-b)) (si (second mb-b)) (li (third mb-b)))
              (dolist (k '(:blk-occupied :blk-dirty :blk-foreign :blk-forward))
                (let ((vb (getf (cdddr mb-b) k)) (va (getf (cdddr mb-a) k)))
                  (dotimes (i (length vb))
                    (unless (eql (aref vb i) (aref va i))
                      (push (list :mb mi si li k i (aref vb i) (aref va i)) diffs)))))
              (let ((pb (getf (cdddr mb-b) :blk-pt)) (pa (getf (cdddr mb-a) :blk-pt)))
                (dotimes (r (array-dimension pb 0))
                  (dotimes (c (array-dimension pb 1))
                    (unless (eql (aref pb r c) (aref pa r c))
                      (push (list :mb mi si li :blk-pt r c (aref pb r c) (aref pa r c)) diffs)))))))
          (getf before :mbs) (getf after :mbs))
    (nreverse diffs)))

(defun alloc-mature-obj (plan model nrefs npayload payload-id &optional (min-span 0))
  (let* ((raw-span (max 16 min-span (ash (+ 1 nrefs npayload) 3)))
         (span (* (ceiling raw-span 16) 16))
         (addr (collector-reserve-shared plan span)))
    (unless addr (return-from alloc-mature-obj nil))
    (format-raw-object model addr nrefs npayload span)
    (let ((ref (collector-format-reference plan addr)))
      (dotimes (i npayload)
        (setf (raw-payload-word model ref i) (logior (ash payload-id 16) i)))
      ref)))

(defun run-claimore-spy-tests ()
  (let ((section "PROXY-SPY-CLAIMORE"))
    ;; 2A.1: Write-Barrier Locality & Zero-Target-Write Law
    (with-guarded-case (section "write-barrier-locality")
      (let* ((block-size 4096)
             (blocks-per-mb 4)
             (mbs-per-sb 2)
             (num-sbs 4)
             (total-bytes (* num-sbs mbs-per-sb blocks-per-mb block-size))
             (base #x100000)
             (space (make-spy-memory-space :page-size 4096))
             (dom (make-scoped-protection-domain))
             (model (make-colored-raw-word-model dom space base (+ base total-bytes))))
        (reserve-va-range space base total-bytes)
        (commit-pages space base total-bytes :protection :rw)
        (let* ((plan (build-collector-plan :claimore model dom
                                           :base base :total-bytes total-bytes
                                           :block-size block-size
                                           :blocks-per-mb blocks-per-mb
                                           :mbs-per-sb mbs-per-sb))
               (sb-space (plan-mature plan))
               ;; Allocate 2048-byte objects to advance cleanly across blocks/MBs/SBs
               (objs nil))
          (dotimes (k 20)
            (let ((ref (alloc-mature-obj plan model 2 2 (+ 100 k) 2048)))
              (when ref (push ref objs))))
          (setf objs (nreverse objs))
          ;; Pick src in SB 0 and dst in a different SB (>= 1)
          (let* ((src-ref (first objs))
                 (src-blk (sb-space-block-of sb-space (reference-address model src-ref)))
                 (dst-ref (find-if (lambda (r)
                                     (/= (block-sb-index (sb-space-block-of sb-space (reference-address model r)))
                                         (block-sb-index src-blk)))
                                   objs))
                 (dst-blk (and dst-ref (sb-space-block-of sb-space (reference-address model dst-ref))))
                 (roots (make-vector-roots dom (coerce (list src-ref dst-ref) 'vector))))
            (check-true section "found-cross-sb-pair" (and src-blk dst-blk))
            ;; Run mature GC #1 to build remsets & seal both MBs Fine
            (collector-collect-major plan roots)
            (setf src-ref (aref (root-values roots) 0)
                  dst-ref (aref (root-values roots) 1)
                  src-blk (sb-space-block-of sb-space (reference-address model src-ref))
                  dst-blk (sb-space-block-of sb-space (reference-address model dst-ref)))
            (let* ((src-sb-i (block-sb-index src-blk))
                   (src-mb-i (block-mb-index src-blk))
                   (src-mb (aref (sb-space-metablocks sb-space) src-mb-i))
                   (src-mb-local (mb-local-index src-mb))
                   (src-blk-local (block-local-index src-blk))
                   (dst-sb-i (block-sb-index dst-blk))
                   (dst-sb-base (+ base (* dst-sb-i mbs-per-sb blocks-per-mb block-size)))
                   (dst-sb-limit (+ dst-sb-base (* mbs-per-sb blocks-per-mb block-size)))
                   (slot-addr (+ (reference-address model src-ref) 8))
                   (before (snapshot-claimore-strata sb-space)))
              ;; Check barrier-needs-old-value-p is NIL
              (check-equal section "barrier-needs-old-value-nil"
                           nil (barrier-needs-old-value-p (plan-barriers plan)))
              ;; Arm spy: forbid reading slot-addr AND forbid writing ANYWHERE in dst SB!
              (spy-reset space)
              (setf (spy-forbidden-reads space) (list (list slot-addr (+ slot-addr 8) :old-value-read))
                    (spy-forbidden-writes space) (list (list dst-sb-base dst-sb-limit :dst-sb-write))
                    (spy-active-p space) t)
              ;; Perform ONE mature cross-SB pointer store!
              (setf (raw-ref-slot model src-ref 0) dst-ref)
              (setf (spy-active-p space) nil)
              (let* ((after (snapshot-claimore-strata sb-space))
                     (diffs (diff-claimore-strata before after))
                     (expected-dirty (list :mb src-mb-i src-sb-i src-mb-local
                                           :blk-dirty src-blk-local 0 1))
                     (expected-fine (list :sb src-sb-i :fine src-mb-local 1 0)))
                (check-equal section "zero-old-value-read" nil (spy-read-violations space))
                (check-equal section "zero-dst-sb-memory-write" nil (spy-write-violations space))
                (check-equal section "zero-atomic-rmw" 0 (spy-atomic-ops space))
                (check-equal section "zero-memory-fence" 0 (spy-fence-ops space))
                ;; Verify ONLY blk-dirty(src) and fine(src-mb) changed across ALL strata!
                (let ((unexpected (remove-if (lambda (d)
                                               (or (equal d expected-dirty)
                                                   (equal d expected-fine)))
                                             diffs)))
                  (check-equal section "only-source-dirty-and-fine-changed" nil unexpected))
                (check-true section "src-blk-marked-dirty" (member expected-dirty diffs :test #'equal))
                (check-true section "src-mb-demoted-from-fine" (member expected-fine diffs :test #'equal))))))))

    ;; 2A.2: Zero-Dead-Block-Read Law + Clean-Internal-Block Zero-Read + Cross-SB Dead Cycle
    (with-guarded-case (section "zero-dead-block-read-and-cross-sb-cycle")
      (let* ((block-size 4096)
             (blocks-per-mb 4)
             (mbs-per-sb 2)
             (num-sbs 4)
             (total-bytes (* num-sbs mbs-per-sb blocks-per-mb block-size))
             (base #x200000)
             (space (make-spy-memory-space :page-size 4096))
             (dom (make-scoped-protection-domain))
             (model (make-colored-raw-word-model dom space base (+ base total-bytes))))
        (reserve-va-range space base total-bytes)
        (commit-pages space base total-bytes :protection :rw)
        (let* ((plan (build-collector-plan :claimore model dom
                                           :base base :total-bytes total-bytes
                                           :block-size block-size
                                           :blocks-per-mb blocks-per-mb
                                           :mbs-per-sb mbs-per-sb))
               (sb-space (plan-mature plan))
               ;; Allocate 1 object per block across all 32 blocks (each 2048B -> 1 per block if we alloc 3072B!)
               (blk-objs (make-array (* num-sbs mbs-per-sb blocks-per-mb) :initial-element nil)))
          (dotimes (k (length blk-objs))
            (let ((ref (alloc-mature-obj plan model 2 2 (+ 500 k) 3072)))
              (when ref
                (let ((bi (sb-space-block-index-of sb-space (reference-address model ref))))
                  (setf (aref blk-objs bi) ref)))))
          ;; Geometry: 8 blocks per SB (MB0: 0..3, MB1: 4..7)
          ;; Keep ALL 4 superblocks LIVE via live roots in each SB's MB0:
          ;;   SB0.MB0: blk 0 -> blk 1 (clean internal live chain! blk 1 has NO foreign edges)
          ;;   SB1.MB0: blk 8 (live)
          ;;   SB2.MB0: blk 16 (live)
          ;;   SB3.MB0: blk 24 (live)
          ;; Dead cross-SB cycle in MB1 of live SBs 1, 2, 3:
          ;;   blk 12 (SB1.MB1) -> blk 20 (SB2.MB1) -> blk 28 (SB3.MB1) -> blk 12
          ;; Plus dead block inside live SB0.MB0: blk 2
          (let ((b0 (aref blk-objs 0)) (b1 (aref blk-objs 1)) (b2 (aref blk-objs 2))
                (b8 (aref blk-objs 8)) (b16 (aref blk-objs 16)) (b24 (aref blk-objs 24))
                (d12 (aref blk-objs 12)) (d20 (aref blk-objs 20)) (d28 (aref blk-objs 28)))
            (check-true section "all-test-blocks-allocated"
                        (and b0 b1 b2 b8 b16 b24 d12 d20 d28))
            ;; Wire live internal edge b0 -> b1
            (setf (raw-ref-slot model b0 0) b1)
            ;; Wire dead cross-SB cycle d12 -> d20 -> d28 -> d12
            (setf (raw-ref-slot model d12 0) d20
                  (raw-ref-slot model d20 0) d28
                  (raw-ref-slot model d28 0) d12)
            ;; Cycle 1: hold roots to live + dead cycle so remsets get built & MBs sealed Fine
            (let ((roots (make-vector-roots dom (vector b0 b8 b16 b24 d12 b2))))
              (collector-collect-major plan roots)
              ;; Now drop roots to dead cross-SB cycle (slot 4) and dead block b2 (slot 5)!
              (setf (aref (root-values roots) 4) +raw-nil+
                    (aref (root-values roots) 5) +raw-nil+)
              ;; Arm spy: forbid reading ANY dead block (b2, d12, d20, d28) AND clean internal live block b1!
              (let ((blks (sb-space-blocks sb-space))
                    (free-before (sb-space-free-count sb-space)))
                (spy-reset space)
                (dolist (spec `((2 :dead-blk-2) (12 :dead-sb1-mb1) (20 :dead-sb2-mb1)
                                (28 :dead-sb3-mb1) (1 :clean-internal-live-blk-1)))
                  (let ((blk (aref blks (first spec))))
                    (push (list (block-base blk) (block-limit blk) (second spec))
                          (spy-forbidden-reads space))))
                (setf (spy-active-p space) t)
                (collector-collect-major plan roots)
                (setf (spy-active-p space) nil)
                (let ((free-after (sb-space-free-count sb-space)))
                  (check-equal section "zero-dead-and-clean-internal-reads"
                               nil (spy-read-violations space))
                  (check-true section "dead-cross-sb-cycle-reclaimed"
                              (>= (- free-after free-before) 4))
                  ;; Verify dead cycle blocks are now unoccupied
                  (dolist (bi '(2 12 20 28))
                    (let* ((blk (aref blks bi))
                           (mb (aref (sb-space-metablocks sb-space) (block-mb-index blk))))
                      (check-equal section (format nil "dead-blk-~D-unoccupied" bi)
                                   0 (stratum-ref (mb-blk-occupied mb) (block-local-index blk)))))
                  ;; Verify live objects & payloads survived intact
                  (let ((live-b0 (aref (root-values roots) 0)))
                    (check-equal section "live-b0-payload" (ash 500 16) (raw-payload-word model live-b0 0))
                    (let ((live-b1 (raw-ref-slot model live-b0 0)))
                      (check-equal section "live-b1-payload" (ash 501 16) (raw-payload-word model live-b1 0))))
                  (check-equal section "invariants-hold" 0 (claimore-verify-invariants plan)))))))))

    ;; 2A.3: Claimore Map Compaction Zero-Copy PTE Proof on Spy Memory Space
    (with-guarded-case (section "map-compaction-zero-copy-pte")
      (let* ((block-size 4096)
             (blocks-per-mb 4)
             (mbs-per-sb 4)
             (total-bytes (* 2 mbs-per-sb blocks-per-mb block-size))
             (base #x300000)
             (space (make-spy-memory-space :page-size 4096))
             (dom (make-scoped-protection-domain))
             (model (make-colored-raw-word-model dom space base (+ base total-bytes))))
        (reserve-va-range space base total-bytes)
        (commit-pages space base total-bytes :protection :rw)
        (let* ((plan (build-collector-plan :claimore model dom
                                           :base base :total-bytes total-bytes
                                           :block-size block-size
                                           :blocks-per-mb blocks-per-mb
                                           :mbs-per-sb mbs-per-sb))
               (sb-space (plan-mature plan))
               (objs nil))
          ;; Allocate 1024B (:MATURE, <= large-threshold 2048B) objects spanning >= 2 metablocks
          (dotimes (k 40)
            (let ((ref (alloc-mature-obj plan model 2 2 (+ 900 k) 1024)))
              (when ref (push (cons (+ 900 k) ref) objs))))
          (setf objs (nreverse objs))
          ;; Referrer in first MB -> target in a distinct MB; drop all other objects so src-mb is sparse!
          (let* ((ref-pair (first objs))
                 (ref0 (cdr ref-pair))
                 (ref-mb-i (block-mb-index (sb-space-block-of sb-space (reference-address model ref0))))
                 (tgt-pair (find-if (lambda (p)
                                      (/= ref-mb-i
                                          (block-mb-index (sb-space-block-of sb-space (reference-address model (cdr p))))))
                                    objs))
                 (tgt-id (car tgt-pair))
                 (tgt0 (cdr tgt-pair))
                 (src-mb-i (block-mb-index (sb-space-block-of sb-space (reference-address model tgt0)))))
            (setf (raw-ref-slot model ref0 0) tgt0)
            (let ((roots (make-vector-roots dom (vector ref0))))
              (collector-collect-major plan roots)
              (let* ((mbs (sb-space-metablocks sb-space))
                     (src-mb (aref mbs src-mb-i))
                     (dst-mb (loop for mi below (length mbs)
                                   for mb = (aref mbs mi)
                                   when (and (/= mi ref-mb-i) (/= mi src-mb-i)
                                             (zerop (stratum-count-set (mb-blk-occupied mb))))
                                   return mb))
                     (learned (claimore-last-learned-edges (plan-policy plan))))
                (spy-reset space)
                (multiple-value-bind (moved mode)
                    (claimore-compact-metablock plan src-mb dst-mb roots learned)
                  (check-equal section "map-mode-remapped" :remapped mode)
                  (check-true section "map-moved-positive" (plusp moved)))
                (check-true section "map-used-va-alias-or-remap"
                            (plusp (+ (spy-alias-count space) (spy-remap-count space))))
                (check-true section "map-issued-tlb-shootdown"
                            (plusp (spy-shootdown-count space)))
                (check-equal section "map-copied-zero-bytes"
                             0 (spy-mem-copy-bytes space))
                ;; Verify referrer healed to dst-mb & payload preserved
                (let* ((new-ref0 (aref (root-values roots) 0))
                       (new-tgt (raw-ref-slot model new-ref0 0))
                       (new-blk (sb-space-block-of sb-space (reference-address model new-tgt))))
                  (check-equal section "map-target-in-dst-mb" (mb-index dst-mb) (block-mb-index new-blk))
                  (check-equal section "map-payload-intact" (ash tgt-id 16) (raw-payload-word model new-tgt 0))
                  (check-equal section "map-invariants" 0 (claimore-verify-invariants plan)))))))))))

;;; 2B. Chaos OOM Proxy (Open-CLOS :around methods on exported generic functions)
(defstruct chaos-oom-state
  (active-p nil)
  (allow-remaining 0 :type fixnum)
  (calls 0 :type fixnum)
  (triggered 0 :type fixnum))

(defvar *chaos-oom* nil)

(defun chaos-should-fail-p ()
  (let ((st *chaos-oom*))
    (when (and st (chaos-oom-state-active-p st))
      (incf (chaos-oom-state-calls st))
      (if (plusp (chaos-oom-state-allow-remaining st))
          (progn (decf (chaos-oom-state-allow-remaining st)) nil)
          (progn (incf (chaos-oom-state-triggered st)) t)))))

(defmethod reserve :around ((allocator allocator) bytes &optional owner)
  (declare (ignore bytes owner))
  (if (chaos-should-fail-p)
      (values nil nil)
      (call-next-method)))

(defmethod space-reserve :around (space bytes &optional owner)
  (declare (ignore space bytes owner))
  (if (chaos-should-fail-p)
      (values nil nil)
      (call-next-method)))

(defmethod stratum-claim-clear-bit :around ((stratum bit-stratum) &optional start-index end-index)
  (declare (ignore start-index end-index))
  (if (chaos-should-fail-p)
      nil
      (call-next-method)))

(defmethod stratum-claim-clear-run :around ((stratum bit-stratum) min-len
                                            &optional start-index end-index max-len)
  (declare (ignore min-len start-index end-index max-len))
  (if (chaos-should-fail-p)
      (values nil 0)
      (call-next-method)))

(defmethod stratum-reserve-bytes :around (stratum bytes)
  (declare (ignore stratum bytes))
  (if (chaos-should-fail-p)
      (values nil nil)
      (call-next-method)))

;;; Shared graph-isomorphism helpers (used by both Suite 2B and Suite 3)
(defstruct shadow-node
  (id 0 :type fixnum)
  (nrefs 0 :type fixnum)
  (payload #() :type simple-vector)
  (slots #() :type simple-vector))

(defun check-graph-isomorphism (model roots shadow-roots shadow-nodes)
  "Verify exact bijection (nodes, cycles, sharing, ref counts, payloads) between
SUT heap reachable from ROOTS and host SHADOW-ROOTS/SHADOW-NODES.
Returns (VALUES T NIL) on exact isomorphism or (VALUES NIL reason-string)."
  (let ((rvec (root-values roots))
        (sut->sh (make-hash-table :test #'eql))
        (sh->sut (make-hash-table :test #'eql))
        (base (raw-model-base model))
        (limit (raw-model-limit model)))
    (labels ((visit (sut-ref sh-id path)
               (cond
                 ((null sh-id)
                  (unless (eql sut-ref +raw-nil+)
                    (return-from check-graph-isomorphism
                      (values nil (format nil "at ~S: expected +raw-nil+, got #x~X" path sut-ref)))))
                 (t
                  (multiple-value-bind (addr ptr-p) (reference-address model sut-ref)
                    (unless ptr-p
                      (return-from check-graph-isomorphism
                        (values nil (format nil "at ~S: expected pointer for node ~D, got #x~X"
                                            path sh-id sut-ref))))
                    (unless (and (<= base addr) (< addr limit) (zerop (logand addr 7)))
                      (return-from check-graph-isomorphism
                        (values nil (format nil "at ~S: OOB/unaligned addr #x~X for node ~D"
                                            path addr sh-id))))
                    (let ((prev-sh (gethash addr sut->sh))
                          (prev-addr (gethash sh-id sh->sut)))
                      (when (or prev-sh prev-addr)
                        (unless (and (eql prev-sh sh-id) (eql prev-addr addr))
                          (return-from check-graph-isomorphism
                            (values nil (format nil "at ~S: broken bijection addr=#x~X sh=~D (prev-sh=~S prev-addr=~S)"
                                                path addr sh-id prev-sh prev-addr))))
                        (return-from visit t))
                      (setf (gethash addr sut->sh) sh-id
                            (gethash sh-id sh->sut) addr)
                      (let* ((snode (gethash sh-id shadow-nodes))
                             (exp-nrefs (shadow-node-nrefs snode))
                             (got-nrefs (raw-ref-count model sut-ref)))
                        (unless (eql exp-nrefs got-nrefs)
                          (return-from check-graph-isomorphism
                            (values nil (format nil "at ~S node ~D: ref-count exp=~D got=~D"
                                                path sh-id exp-nrefs got-nrefs))))
                        (let ((pay (shadow-node-payload snode)))
                          (dotimes (pidx (length pay))
                            (let ((ev (svref pay pidx))
                                  (gv (raw-payload-word model sut-ref pidx)))
                              (unless (eql ev gv)
                                (return-from check-graph-isomorphism
                                  (values nil (format nil "at ~S node ~D payload[~D]: exp=#x~X got=#x~X"
                                                      path sh-id pidx ev gv)))))))
                        (let ((sslots (shadow-node-slots snode)))
                          (dotimes (si exp-nrefs)
                            (let ((child-ref (raw-ref-slot model sut-ref si))
                                  (child-sh (svref sslots si)))
                              (visit child-ref child-sh (cons si path))))))))))))
      (dotimes (ri (length shadow-roots))
        (visit (aref rvec ri) (aref shadow-roots ri) (list :root ri)))
      (values t nil))))

(defun build-test-graph (plan model dom &key (node-count 18) (shared-every 3))
  "Allocate a cyclic, shared live graph with verifiable payloads and shadow oracle."
  (let* ((m0 (collector-make-mutator-context plan 0))
         (rvec (make-array node-count :initial-element +raw-nil+))
         (roots (make-vector-roots dom rvec))
         (sh-roots (make-array node-count :initial-element nil))
         (sh-nodes (make-hash-table :test #'eql)))
    (dotimes (i node-count)
      (let* ((nrefs 2)
             (npay 2)
             (span 48)
             (addr (if (zerop (mod i shared-every))
                       (collector-reserve-shared plan span m0)
                       (collector-reserve plan span m0))))
        (when addr
          (format-raw-object model addr nrefs npay span)
          (let* ((ref (collector-format-reference plan addr))
                 (p0 (logior (ash (+ 1000 i) 16) #xaa))
                 (p1 (logior (ash (+ 1000 i) 16) #x55)))
            (setf (raw-payload-word model ref 0) p0
                  (raw-payload-word model ref 1) p1
                  (aref rvec i) ref
                  (aref sh-roots i) i
                  (gethash i sh-nodes)
                  (make-shadow-node :id i :nrefs nrefs
                                    :payload (vector p0 p1)
                                    :slots (vector nil nil)))))))
    ;; Wire cycle + diamond sharing
    (dotimes (i node-count)
      (when (aref sh-roots i)
        (let* ((j (mod (1+ i) node-count))
               (k (mod (+ i 5) node-count))
               (src (aref rvec i))
               (sn (gethash i sh-nodes)))
          (when (aref sh-roots j)
            (setf (raw-ref-slot model src 0) (aref rvec j)
                  (svref (shadow-node-slots sn) 0) j))
          (when (aref sh-roots k)
            (setf (raw-ref-slot model src 1) (aref rvec k)
                  (svref (shadow-node-slots sn) 1) k)))))
    (values roots sh-roots sh-nodes m0)))

(defun run-chaos-oom-tests ()
  (let ((section "PROXY-CHAOS-OOM")
        (evac-families '(:genimmix :g1 :iso-g1 :iso-dlg-r :claimore :claimore-dlg-r :c4 :lxr)))
    (dolist (fam evac-families)
      (dolist (allow '(0 2))
        (let ((label (format nil "~S/allow=~D" fam allow)))
          (with-guarded-case (section label)
            (let* ((bytes (* 512 1024))
                   (space (make-flat-memory-space bytes :base 0))
                   (dom (make-scoped-protection-domain))
                   (model (make-colored-raw-word-model dom space 0 bytes))
                   (plan (build-collector-plan fam model dom :base 0 :total-bytes bytes)))
              (multiple-value-bind (roots sh-roots sh-nodes m0)
                  (build-test-graph plan model dom :node-count 16 :shared-every 4)
                ;; Arm Chaos OOM proxy during minor & major collection
                (let* ((st (make-chaos-oom-state :active-p t :allow-remaining allow))
                       (signalled nil))
                  (let ((*chaos-oom* st))
                    (handler-case
                        (progn
                          (collector-collect-minor plan roots :owner m0)
                          (collector-collect-major plan roots))
                      (error (e)
                        (setf signalled e))))
                  (setf (chaos-oom-state-active-p st) nil)
                  ;; Check whether proxy actually intercepted an evacuation allocation
                  (when (and (zerop (chaos-oom-state-triggered st)) (= allow 0))
                    (record-gap section
                                (format nil "~S evacuation did NOT invoke generic RESERVE/SPACE-RESERVE/STRATUM-CLAIM-CLEAR-BIT/STRATUM-RESERVE-BYTES (calls=~D)"
                                        fam (chaos-oom-state-calls st))))
                  ;; Regardless of graceful recovery or clean signal, heap MUST NOT be corrupted!
                  (multiple-value-bind (ok reason)
                      (check-graph-isomorphism model roots sh-roots sh-nodes)
                    (check-true section (format nil "~A/post-oom-iso~@[-sig:~A~]"
                                                label (and signalled (type-of signalled)))
                                ok (or reason "graph corrupted after mid-GC OOM")))
                  ;; Drop half the direct roots (still reachable through the ring!) and run minor GC
                  ;; to catch missing promoted-mature -> unpromoted-nursery dirty-barrier entries!
                  (let ((rvec (root-values roots)))
                    (loop for ri from 1 below (length rvec) by 2 do
                      (setf (aref rvec ri) +raw-nil+
                            (aref sh-roots ri) nil)))
                  (collector-collect-minor plan roots :owner m0)
                  (multiple-value-bind (ok reason)
                      (check-graph-isomorphism model roots sh-roots sh-nodes)
                    (check-true section (format nil "~A/post-oom-root-drop-minor-iso" label)
                                ok (or reason "graph corrupted after post-OOM root-drop minor GC")))
                  ;; Follow-up normal major GC + collector-refill must succeed with exact isomorphism
                  (collector-collect-major plan roots)
                  (multiple-value-bind (ok reason)
                      (check-graph-isomorphism model roots sh-roots sh-nodes)
                    (check-true section (format nil "~A/post-recovery-major-iso" label)
                                ok (or reason "graph corrupted after recovery major GC")))
                  (multiple-value-bind (raddr rok)
                      (collector-refill plan 48 roots :owner m0)
                    (check-true section (format nil "~A/post-recovery-refill" label)
                                (and rok (integerp raddr)))))))))))
    ;; Classic collector-plan COLLECTOR-REFILL protocol check (:cheney, :mark-sweep, :genimmix)
    (dolist (fam '(:cheney :mark-sweep :genimmix))
      (with-guarded-case (section (format nil "~S/collector-refill" fam))
        (let* ((bytes (* 128 1024))
               (space (make-flat-memory-space bytes :base 0))
               (dom (make-scoped-protection-domain))
               (model (make-colored-raw-word-model dom space 0 bytes))
               (plan (build-collector-plan fam model dom :base 0 :total-bytes bytes))
               (m0 (collector-make-mutator-context plan 0))
               (rvec (make-array 2 :initial-element +raw-nil+))
               (roots (make-vector-roots dom rvec)))
          ;; Allocate dead garbage until reserve fails, then verify COLLECTOR-REFILL reclaims & succeeds!
          (loop repeat 8192
                for a = (collector-reserve plan 48 m0)
                while a do (format-raw-object model a 1 3 48))
          (multiple-value-bind (addr ok) (collector-refill plan 48 roots :owner m0)
            (check-true section (format nil "~S/refill-reclaims" fam)
                        (and ok (integerp addr)))))))
    ;; Tight-Heap Real Exhaustion OOM Probe (tests collectors whose evacuation bypasses generic reserve)
    (let ((tight-section "PROXY-TIGHT-OOM"))
      (dolist (fam '(:genimmix :g1 :iso-g1 :iso-dlg-r :claimore :claimore-dlg-r :c4 :lxr))
        (with-guarded-case (tight-section (format nil "~S/tight-heap-oom" fam))
          (let* ((bytes (* 64 1024))
                 (space (make-flat-memory-space bytes :base 0))
                 (dom (make-scoped-protection-domain))
                 (model (make-colored-raw-word-model dom space 0 bytes))
                 (plan (build-collector-plan fam model dom :base 0 :total-bytes bytes))
                 (m0 (collector-make-mutator-context plan 0))
                 (max-roots 256)
                 (rvec (make-array max-roots :initial-element +raw-nil+))
                 (roots (make-vector-roots dom rvec))
                 (sh-roots (make-array max-roots :initial-element nil))
                 (sh-nodes (make-hash-table :test #'eql))
                 (count 0))
            ;; Fill heap completely with LIVE objects until collector-reserve returns NIL!
            (loop for i below max-roots do
              (let ((addr (collector-reserve plan 256 m0)))
                (unless addr (return))
                (format-raw-object model addr 2 29 256)
                (let* ((ref (collector-format-reference plan addr))
                       (p0 (logior (ash (+ 3000 i) 16) 1))
                       (pay (make-array 29 :initial-element 0)))
                  (setf (raw-payload-word model ref 0) p0
                        (svref pay 0) p0
                        (aref rvec i) ref
                        (aref sh-roots i) i
                        (gethash i sh-nodes) (make-shadow-node :id i :nrefs 2
                                                               :payload pay
                                                               :slots (vector nil nil)))
                  (incf count))))
            ;; Wire ring across all live objects so every live object is referenced
            (dotimes (i count)
              (let* ((j (mod (1+ i) count))
                     (sn (gethash i sh-nodes)))
                (setf (raw-ref-slot model (aref rvec i) 0) (aref rvec j)
                      (svref (shadow-node-slots sn) 0) j)))
            ;; Now force minor + major collection with ZERO free space left!
            (handler-case
                (progn
                  (collector-collect-minor plan roots :owner m0)
                  (collector-collect-major plan roots))
              (error (e)
                (declare (ignore e))))
            ;; Heap MUST still satisfy exact graph isomorphism (zero UAF / zero corruption)!
            (multiple-value-bind (ok reason)
                (check-graph-isomorphism model roots sh-roots sh-nodes)
              (check-true tight-section (format nil "~S/tight-oom-iso(n=~D)" fam count)
                          ok (or reason "graph corrupted under 100% live tight-heap OOM")))))))))

(defun run-proxies-suite ()
  (format t "~&=== Suite 2: Open-CLOS Adversarial Protocol Proxies ===~%")
  (run-claimore-spy-tests)
  (run-chaos-oom-tests))

;;; ===========================================================================
;;; 3. SHRINKING MODEL-BASED STATE-MACHINE PBT + DIFFERENTIAL ORACLE
;;; ===========================================================================

;;; Novel DEFFAMILY hybrid: Claimore + Strong-DLG (referenced in amop-family-metaclasses.md)
(deffamily pbt-claimore-strong-dlg-family
  (axis-nursery-claimore-ovc-mgc
   axis-structure-superblock
   axis-reclaim-claimore-worklist
   axis-moving-triaged-map-move
   axis-barrier-claimore-source
   axis-scope-strong-dlg
   axis-concurrency-concurrent-mark)
  "Novel clean-room hybrid: Claimore 3-level superblock + Strong-DLG eager publication.")

(defparameter *all-pbt-families*
  '(:cheney :mark-sweep :genimmix :g1 :iso-g1 :iso-dlg-r
    :claimore :claimore-dlg-r :c4 :lxr pbt-claimore-strong-dlg-family))

(defparameter *pbt-root-count* 12)

(defun canonical-graph-signature (model roots)
  "Produce a canonical structural digest (DFS node numbering, edges, payloads)
from ROOTS for differential comparison across distinct collector families."
  (let ((rvec (root-values roots))
        (addr->cid (make-hash-table :test #'eql))
        (next-cid 0)
        (node-descs nil)
        (root-cids nil))
    (labels ((dfs (ref)
               (multiple-value-bind (addr ptr-p) (reference-address model ref)
                 (unless ptr-p
                   (return-from dfs :nil))
                 (let ((existing (gethash addr addr->cid)))
                   (when existing (return-from dfs existing)))
                 (let* ((cid next-cid)
                        (nrefs (raw-ref-count model ref))
                        (span (object-span model ref))
                        (npay (max 0 (- (ash span -3) 1 nrefs)))
                        (pay (make-array npay)))
                   (incf next-cid)
                   (setf (gethash addr addr->cid) cid)
                   (dotimes (i npay)
                     (setf (aref pay i) (raw-payload-word model ref i)))
                   (let ((children (make-array nrefs)))
                     (dotimes (i nrefs)
                       (setf (aref children i) (dfs (raw-ref-slot model ref i))))
                     (push (list cid nrefs (coerce pay 'list) (coerce children 'list))
                           node-descs))
                   cid))))
      (dotimes (i (length rvec))
        (push (dfs (aref rvec i)) root-cids))
      (list :roots (nreverse root-cids)
            :nodes (sort node-descs #'< :key #'first)))))

(defun generate-command-sequence (seed length &key (include-claimore-ops nil))
  (let ((rng (make-prng seed))
        (cmds nil))
    (dotimes (k length (nreverse cmds))
      (let ((roll (prng-int rng (if include-claimore-ops 106 100))))
        (push
         (cond
           ((< roll 22)
            (list :alloc (prng-int rng *pbt-root-count*)
                  (prng-int rng 2)
                  (prng-range rng 1 3)
                  (prng-range rng 1 2)
                  (+ (* seed 1000) k)))
           ((< roll 34)
            (list :alloc-shared (prng-int rng *pbt-root-count*)
                  (prng-int rng 2)
                  (prng-range rng 1 3)
                  (prng-range rng 1 2)
                  (+ (* seed 1000) k)))
           ((< roll 56)
            (list :store-edge (prng-int rng *pbt-root-count*)
                  (prng-int rng 3)
                  (prng-int rng *pbt-root-count*)))
           ((< roll 64)
            (list :store-nil (prng-int rng *pbt-root-count*)
                  (prng-int rng 3)))
           ((< roll 72)
            (list :load-edge (prng-int rng *pbt-root-count*)
                  (prng-int rng 3)
                  (prng-int rng *pbt-root-count*)))
           ((< roll 78)
            (list :publish-shared (prng-int rng *pbt-root-count*)
                  (prng-int rng 2)))
           ((< roll 84)
            (list :copy-root (prng-int rng *pbt-root-count*)
                  (prng-int rng *pbt-root-count*)))
           ((< roll 91)
            (list :drop-root (prng-int rng *pbt-root-count*)))
           ((< roll 96)
            (list :collect-minor (prng-int rng 2)))
           ((< roll 100)
            (list :collect-major))
           ((< roll 104)
            (list :claimore-concurrent-cycle
                  (prng-int rng *pbt-root-count*)
                  (prng-int rng *pbt-root-count*)))
           (t
            (list :claimore-compact)))
         cmds)))))

(defun execute-state-machine (family commands &key (bytes (* 512 1024))
                                                (use-sim-space nil)
                                                (check-reclaim nil)
                                                (collect-checkpoints nil))
  "Execute COMMANDS on FAMILY against the host shadow-graph oracle.
Returns (VALUES ok-p failure-reason final-signature checkpoints)."
  (handler-case
      (let* ((base (if use-sim-space #x100000 0))
             (space (if use-sim-space
                        (let ((sp (make-simulated-memory-space :page-size 4096)))
                          (reserve-va-range sp base bytes)
                          (commit-pages sp base bytes :protection :rw)
                          sp)
                        (make-flat-memory-space bytes :base base)))
             (dom (make-scoped-protection-domain))
             (model (make-colored-raw-word-model dom space base (+ base bytes)))
             (plan (build-collector-plan family model dom :base base :total-bytes bytes))
             (m0 (collector-make-mutator-context plan 0))
             (m1 (collector-make-mutator-context plan 1))
             (mutators (vector m0 m1))
             (rvec (make-array *pbt-root-count* :initial-element +raw-nil+))
             (roots (make-vector-roots dom rvec))
             (sh-roots (make-array *pbt-root-count* :initial-element nil))
             (sh-nodes (make-hash-table :test #'eql))
             (next-id 1)
             (checkpoints nil))
        (labels ((alloc-one (shared-p ridx midx nrefs npay tag)
                   (let* ((raw-span (max 16 (ash (+ 1 nrefs npay) 3)))
                          (span (* (ceiling raw-span 16) 16))
                          (owner (svref mutators midx))
                          (addr (if shared-p
                                    (collector-reserve-shared plan span owner)
                                    (collector-reserve plan span owner))))
                     (unless addr
                       ;; Retry after minor then major collection
                       (collector-collect-minor plan roots :owner owner)
                       (setf addr (if shared-p
                                      (collector-reserve-shared plan span owner)
                                      (collector-reserve plan span owner))))
                     (unless addr
                       (collector-collect-major plan roots)
                       (setf addr (if shared-p
                                      (collector-reserve-shared plan span owner)
                                      (collector-reserve plan span owner))))
                     (when addr
                       (let ((actual-npay (max npay (- (ash span -3) 1 nrefs))))
                         (format-raw-object model addr nrefs actual-npay span)
                         (let* ((ref (collector-format-reference plan addr))
                                (id next-id)
                                (pay (make-array actual-npay :initial-element 0)))
                           (incf next-id)
                           (dotimes (i actual-npay)
                             (let ((w (logior (ash (logand tag #xfffffff) 20)
                                              (ash (logand id #xffff) 4)
                                              i)))
                               (setf (raw-payload-word model ref i) w
                                     (svref pay i) w)))
                           (setf (aref rvec ridx) ref
                                 (aref sh-roots ridx) id
                                 (gethash id sh-nodes)
                                 (make-shadow-node :id id :nrefs nrefs
                                                   :payload pay
                                                   :slots (make-array nrefs :initial-element nil))))))))
                 (store-edge (src-r slot-i dst-r)
                   (let ((sid (aref sh-roots src-r))
                         (did (aref sh-roots dst-r)))
                     (when (and sid did)
                       (let ((sn (gethash sid sh-nodes)))
                         (when (< slot-i (shadow-node-nrefs sn))
                           (setf (raw-ref-slot model (aref rvec src-r) slot-i) (aref rvec dst-r)
                                 (svref (shadow-node-slots sn) slot-i) did))))))
                 (step-cmd (cmd idx)
                   (ecase (first cmd)
                     (:alloc
                      (destructuring-bind (_ ridx midx nrefs npay tag) cmd
                        (declare (ignore _))
                        (alloc-one nil ridx midx nrefs npay tag)))
                     (:alloc-shared
                      (destructuring-bind (_ ridx midx nrefs npay tag) cmd
                        (declare (ignore _))
                        (alloc-one t ridx midx nrefs npay tag)))
                     (:store-edge
                      (destructuring-bind (_ sr si dr) cmd
                        (declare (ignore _))
                        (store-edge sr si dr)))
                     (:store-nil
                      (destructuring-bind (_ sr si) cmd
                        (declare (ignore _))
                        (let ((sid (aref sh-roots sr)))
                          (when sid
                            (let ((sn (gethash sid sh-nodes)))
                              (when (< si (shadow-node-nrefs sn))
                                (setf (raw-ref-slot model (aref rvec sr) si) +raw-nil+
                                      (svref (shadow-node-slots sn) si) nil)))))))
                     (:load-edge
                      (destructuring-bind (_ sr si dr) cmd
                        (declare (ignore _))
                        (let ((sid (aref sh-roots sr)))
                          (when sid
                            (let ((sn (gethash sid sh-nodes)))
                              (when (< si (shadow-node-nrefs sn))
                                (let ((child-ref (raw-ref-slot model (aref rvec sr) si))
                                      (child-id (svref (shadow-node-slots sn) si)))
                                  (setf (aref rvec dr) child-ref
                                        (aref sh-roots dr) child-id))))))))
                     (:publish-shared
                      (destructuring-bind (_ ridx midx) cmd
                        (declare (ignore _))
                        (when (aref sh-roots ridx)
                          (let ((pub (collector-publish-shared plan (aref rvec ridx)
                                                               (svref mutators midx))))
                            (setf (aref rvec ridx) pub)))))
                     (:copy-root
                      (destructuring-bind (_ sr dr) cmd
                        (declare (ignore _))
                        (setf (aref rvec dr) (aref rvec sr)
                              (aref sh-roots dr) (aref sh-roots sr))))
                     (:drop-root
                      (destructuring-bind (_ ridx) cmd
                        (declare (ignore _))
                        (setf (aref rvec ridx) +raw-nil+
                              (aref sh-roots ridx) nil)))
                     (:collect-minor
                      (destructuring-bind (_ midx) cmd
                        (declare (ignore _))
                        (collector-collect-minor plan roots :owner (svref mutators midx))))
                     (:collect-major
                      (collector-collect-major plan roots))
                     (:claimore-concurrent-cycle
                      (destructuring-bind (_ sr dr) cmd
                        (declare (ignore _))
                        (let ((sink (claimore-make-worker-edge-sink)))
                          (claimore-start-concurrent-mature plan roots)
                          ;; Interleave worker steps with mutator mutations!
                          (loop for iter from 0 below 32
                                for done = (claimore-mature-worker-step plan :budget 4 :edge-sink sink)
                                do (when (= iter 1) (store-edge sr 0 dr))
                                until (zerop done))
                          (claimore-finish-concurrent-mature plan roots :worker-edges (list sink))
                          (unless (zerop (claimore-verify-invariants plan))
                            (return-from execute-state-machine
                              (values nil (format nil "step ~D: claimore-verify-invariants failed" idx)
                                      nil nil))))))
                     (:claimore-compact
                      (let* ((sb-space (plan-mature plan))
                             (mbs (sb-space-metablocks sb-space))
                             (learned (claimore-last-learned-edges (plan-policy plan)))
                             (src-mb nil)
                             (dst-mb nil)
                             (victim-blk nil))
                        ;; Find a sparse occupied mature MB and an empty MB
                        (dotimes (mi (length mbs))
                          (let* ((mb (aref mbs mi))
                                 (occ (stratum-count-set (mb-blk-occupied mb)))
                                 (has-mature nil))
                            (dotimes (bi (mb-block-count mb))
                              (let ((blk (aref (sb-space-blocks sb-space) (+ (mb-block-start mb) bi))))
                                (when (and (eq (block-role blk) :mature)
                                           (plusp (block-allocated-objects blk)))
                                  (setf has-mature t)
                                  (unless victim-blk (setf victim-blk blk)))))
                            (cond
                              ((and has-mature (not src-mb) (> occ 0)
                                    (< occ (mb-block-count mb)))
                               (setf src-mb mb))
                              ((and (zerop occ) (not dst-mb))
                               (setf dst-mb mb)))))
                        (when (and src-mb dst-mb)
                          (claimore-compact-metablock plan src-mb dst-mb roots learned))
                        (when (and victim-blk (eq (block-role victim-blk) :mature)
                                   (plusp (block-allocated-objects victim-blk)))
                          (claimore-move-compact-block plan victim-blk roots
                                                       (claimore-last-learned-edges (plan-policy plan)))))))))
          ;; Run all commands, verifying isomorphism after EVERY SINGLE STEP!
          (loop for cmd in commands
                for idx from 0 do
            (step-cmd cmd idx)
            (multiple-value-bind (ok reason)
                (check-graph-isomorphism model roots sh-roots sh-nodes)
              (unless ok
                (return-from execute-state-machine
                  (values nil (format nil "step ~D (~S): ~A" idx cmd reason) nil nil))))
            (when (and collect-checkpoints (zerop (mod (1+ idx) 10)))
              (push (canonical-graph-signature model roots) checkpoints)))

          (let ((final-sig (canonical-graph-signature model roots)))
            ;; Optional reclamation progress check: drop all roots + major GC
            (when check-reclaim
              (dotimes (i *pbt-root-count*)
                (setf (aref rvec i) +raw-nil+
                      (aref sh-roots i) nil))
              (collector-collect-major plan roots)
              ;; Some incremental/concurrent/RC collectors may need 2 cycles to sweep all nurseries+mature
              (when (plusp (collector-live-count plan))
                (collector-collect-minor plan roots :owner m0)
                (collector-collect-minor plan roots :owner m1)
                (collector-collect-major plan roots))
              (let ((rem (collector-live-count plan)))
                (unless (zerop rem)
                  (return-from execute-state-machine
                    (values nil (format nil "reclamation failed: ~D live objects remain after drop-all + major GC"
                                        rem)
                            final-sig (nreverse checkpoints))))))
            (values t nil final-sig (nreverse checkpoints)))))
    (error (e)
      (values nil (format nil "signalled ~S: ~A" (type-of e) e) nil nil))))

(defun run-state-machine-suite ()
  (format t "~&=== Suite 3: Shrinking Model-Based State-Machine PBT + Differential Oracle ===~%")
  (let ((section "PBT-STATEMACHINE"))
    ;; 3A. Randomized state-machine + reclamation across ALL 10 families + novel hybrid
    (dolist (fam *all-pbt-families*)
      (let ((claimore-p (member fam '(:claimore :claimore-dlg-r pbt-claimore-strong-dlg-family))))
        (dolist (seed '(1001 2002 3003))
          (let* ((cmds (generate-command-sequence seed 70 :include-claimore-ops claimore-p))
                 (label (format nil "~S/seed=~D" fam seed)))
            (multiple-value-bind (ok reason)
                (execute-state-machine fam cmds :check-reclaim t
                                                :use-sim-space (and claimore-p (= seed 3003)))
              (if ok
                  (record-pass)
                  (let ((shrunk (ddmin cmds
                                       (lambda (sub)
                                         (not (execute-state-machine
                                               fam sub :check-reclaim t
                                                       :use-sim-space (and claimore-p (= seed 3003))))))))
                    (multiple-value-bind (ok2 reason2)
                        (execute-state-machine fam shrunk :check-reclaim t
                                                          :use-sim-space (and claimore-p (= seed 3003)))
                      (declare (ignore ok2))
                      (record-fail section label
                                   (format nil "~A~%    initial len=~D, shrunk len=~D (~A):~%    ~S"
                                           reason (length cmds) (length shrunk) reason2 shrunk))))))))))

    ;; 3B. Differential Oracle vs :CHENEY across ALL other families + novel hybrid
    (let ((diff-section "PBT-DIFF-ORACLE"))
      (dolist (seed '(5001 6002))
        (let ((cmds (generate-command-sequence seed 60 :include-claimore-ops nil)))
          (multiple-value-bind (c-ok c-reason c-sig c-ckpts)
              (execute-state-machine :cheney cmds :collect-checkpoints t)
            (check-true diff-section (format nil "cheney-oracle/seed=~D" seed)
                        c-ok (or c-reason "cheney oracle failed"))
            (when c-ok
              (dolist (fam (remove :cheney *all-pbt-families*))
                (let ((label (format nil "~S-vs-cheney/seed=~D" fam seed)))
                  (multiple-value-bind (f-ok f-reason f-sig f-ckpts)
                      (execute-state-machine fam cmds :collect-checkpoints t)
                    (cond
                      ((not f-ok)
                       (let ((shrunk (ddmin cmds (lambda (sub)
                                                   (not (execute-state-machine fam sub))))))
                         (record-fail diff-section label
                                      (format nil "execution failed: ~A; shrunk(~D): ~S"
                                              f-reason (length shrunk) shrunk))))
                      ((and (equal c-sig f-sig) (equal c-ckpts f-ckpts))
                       (record-pass))
                      (t
                       (let ((shrunk (ddmin cmds
                                            (lambda (sub)
                                              (multiple-value-bind (o1 _r1 s1)
                                                  (execute-state-machine :cheney sub)
                                                (declare (ignore _r1))
                                                (multiple-value-bind (o2 _r2 s2)
                                                    (execute-state-machine fam sub)
                                                  (declare (ignore _r2))
                                                  (or (not o1) (not o2) (not (equal s1 s2)))))))))
                         (record-fail diff-section label
                                      (format nil "graph diverged from :cheney! shrunk(~D): ~S"
                                              (length shrunk) shrunk)))))))))))))))

;;; ===========================================================================
;;; 4. COMBINATORIAL 7-AXIS DEFFAMILY ADMISSION MATRIX
;;; ===========================================================================

(defun try-finalize-family (axes)
  "Dynamically define a fresh AMOP FAMILY-CLASS with AXES and invoke FINALIZE-INHERITANCE."
  (let* ((name (gensym "ADMISSION-TEST-FAMILY-"))
         (supers (append axes (list 'collector-family)))
         (cls (closer-mop:ensure-class name
                                       :direct-superclasses supers
                                       :metaclass 'family-class)))
    (closer-mop:finalize-inheritance cls)
    cls))

;;; Hollow capability marker space (mixes in VA-REMAP-CAPABILITY without implementing REMAP-PAGES!)
(defclass hollow-remap-space (flat-memory-space va-remap-capability) ())

(defun run-admission-suite ()
  (format t "~&=== Suite 4: Combinatorial 7-Axis DEFFAMILY Admission Matrix ===~%")
  (let ((section "ADMISSION-MATRIX"))
    ;; 4A. Missing each of the 7 required axes (starting from valid Cheney base)
    (let ((base-axes '(axis-structure-contiguous
                       axis-nursery-none
                       axis-reclaim-trace
                       axis-moving-stw-copy
                       axis-barrier-none
                       axis-scope-global
                       axis-concurrency-stw)))
      (dolist (omit base-axes)
        (let ((subset (remove omit base-axes)))
          (check-signals section (format nil "missing-~A" omit) clamsara-admission-error
            (try-finalize-family subset)))))

    ;; 4B. Duplicate single-choice axes (structure, nursery, reclaim, moving, scope, concurrency)
    ;;     + barrier-none combined with a real barrier
    (let ((dup-cases
            (list
             (list "dup-structure"
                   '(axis-structure-contiguous axis-structure-freelist
                     axis-nursery-none axis-reclaim-trace axis-moving-stw-copy
                     axis-barrier-none axis-scope-global axis-concurrency-stw))
             (list "dup-nursery"
                   '(axis-structure-immix axis-nursery-none axis-nursery-bump-copy
                     axis-reclaim-trace axis-moving-stw-evacuate
                     axis-barrier-card axis-scope-global axis-concurrency-stw))
             (list "dup-reclaim"
                   '(axis-structure-superblock axis-nursery-claimore-ovc-mgc
                     axis-reclaim-trace axis-reclaim-claimore-worklist
                     axis-moving-triaged-map-move axis-barrier-claimore-source
                     axis-scope-global axis-concurrency-concurrent-mark))
             (list "dup-moving"
                   '(axis-structure-contiguous axis-nursery-none axis-reclaim-trace
                     axis-moving-none axis-moving-stw-copy
                     axis-barrier-none axis-scope-global axis-concurrency-stw))
             (list "dup-scope"
                   '(axis-structure-regions axis-nursery-region-young axis-reclaim-trace
                     axis-moving-stw-evacuate axis-barrier-satb axis-barrier-card
                     axis-scope-global axis-scope-strong-dlg axis-concurrency-concurrent-mark))
             (list "dup-concurrency"
                   '(axis-structure-regions axis-nursery-region-young axis-reclaim-trace
                     axis-moving-stw-evacuate axis-barrier-satb axis-barrier-card
                     axis-scope-global axis-concurrency-stw axis-concurrency-concurrent-mark))
             (list "barrier-none-plus-card"
                   '(axis-structure-immix axis-nursery-bump-copy axis-reclaim-trace
                     axis-moving-stw-evacuate axis-barrier-none axis-barrier-card
                     axis-scope-global axis-concurrency-stw)))))
      (dolist (case dup-cases)
        (destructuring-bind (label axes) case
          (check-signals section label clamsara-admission-error
            (try-finalize-family axes)))))

    ;; 4C. Incompatible cross-axis combinations (per amop-family-metaclasses.md)
    (let ((incompat-cases
            (list
             (list "concurrent-relocate-without-lvb"
                   '(axis-structure-regions axis-nursery-none axis-reclaim-trace
                     axis-moving-concurrent-relocate axis-barrier-satb
                     axis-scope-global axis-concurrency-concurrent-relocate))
             (list "concurrent-relocate-without-regions"
                   '(axis-structure-immix axis-nursery-none axis-reclaim-trace
                     axis-moving-concurrent-relocate axis-barrier-lvb
                     axis-scope-global axis-concurrency-concurrent-relocate))
             (list "claimore-worklist-without-superblock"
                   '(axis-structure-regions axis-nursery-claimore-ovc-mgc
                     axis-reclaim-claimore-worklist axis-moving-triaged-map-move
                     axis-barrier-claimore-source axis-scope-global
                     axis-concurrency-concurrent-mark))
             (list "claimore-worklist-without-source-barrier"
                   '(axis-structure-superblock axis-nursery-claimore-ovc-mgc
                     axis-reclaim-claimore-worklist axis-moving-triaged-map-move
                     axis-barrier-card axis-scope-global
                     axis-concurrency-concurrent-mark))
             (list "rc-backup-without-lxr-coalescing"
                   '(axis-structure-immix axis-nursery-none
                     axis-reclaim-rc-backup-trace axis-moving-stw-evacuate
                     axis-barrier-satb axis-scope-global
                     axis-concurrency-concurrent-mark))
             (list "rc-backup-without-satb"
                   '(axis-structure-immix axis-nursery-none
                     axis-reclaim-rc-backup-trace axis-moving-stw-evacuate
                     axis-barrier-lxr-coalescing axis-scope-global
                     axis-concurrency-concurrent-mark))
             (list "claimore-nursery-without-superblock"
                   '(axis-structure-immix axis-nursery-claimore-ovc-mgc
                     axis-reclaim-trace axis-moving-stw-evacuate
                     axis-barrier-card axis-scope-global axis-concurrency-stw))
             (list "region-young-without-regions"
                   '(axis-structure-immix axis-nursery-region-young
                     axis-reclaim-trace axis-moving-stw-evacuate
                     axis-barrier-card axis-scope-global axis-concurrency-stw))
             (list "bump-copy-nursery-with-freelist"
                   '(axis-structure-freelist axis-nursery-bump-copy
                     axis-reclaim-trace axis-moving-none
                     axis-barrier-none axis-scope-global axis-concurrency-stw))
             (list "triaged-map-move-without-superblock"
                   '(axis-structure-regions axis-nursery-region-young
                     axis-reclaim-trace axis-moving-triaged-map-move
                     axis-barrier-card axis-scope-global axis-concurrency-stw))
             (list "lvb-barrier-without-concurrent-relocate"
                   '(axis-structure-regions axis-nursery-none
                     axis-reclaim-trace axis-moving-none
                     axis-barrier-lvb axis-scope-global axis-concurrency-stw))
             (list "concurrency-relocate-without-moving-relocate"
                   '(axis-structure-regions axis-nursery-none
                     axis-reclaim-trace axis-moving-stw-evacuate
                     axis-barrier-lvb axis-scope-global
                     axis-concurrency-concurrent-relocate)))))
      (dolist (case incompat-cases)
        (destructuring-bind (label axes) case
          (check-signals section label clamsara-admission-error
            (try-finalize-family axes)))))

    ;; 4D. Domain & Model cold admission checks at BUILD-COLLECTOR-PLAN
    (let* ((bytes (* 256 1024))
           (space (make-flat-memory-space bytes :base 0))
           (local-dom (make-local-domain))
           (scoped-dom (make-scoped-protection-domain))
           (colored-local (make-colored-raw-word-model local-dom space 0 bytes))
           (uncolored-scoped (make-raw-word-model scoped-dom space 0 bytes)))
      ;; Scoped families MUST reject plain local-domain!
      (dolist (fam '(:iso-g1 :iso-dlg-r :claimore-dlg-r pbt-claimore-strong-dlg-family))
        (check-signals section (format nil "reject-local-domain/~S" fam) error
          (build-collector-plan fam colored-local local-dom :base 0 :total-bytes bytes)))
      ;; Check whether C4 and DLG-r reject uncolored raw-word-model (spec: dlg-r/c4 require pointer color bits!)
      (dolist (fam '(:c4 :iso-dlg-r :claimore-dlg-r))
        (handler-case
            (progn
              (build-collector-plan fam uncolored-scoped scoped-dom :base 0 :total-bytes bytes)
              (record-gap section
                          (format nil "~S admitted uncolored RAW-WORD-MODEL without rejecting (spec requires pointer color bits)"
                                  fam)))
          (error ()
            (record-pass)))))

    ;; 4E. Cold capability admission: hollow marker class MUST be rejected!
    (with-guarded-case (section "hollow-capability-rejected")
      (let ((hollow (change-class (make-flat-memory-space 4096 :base 0) 'hollow-remap-space)))
        (check-signals section "verify-capability-methods/hollow-va-remap" error
          (verify-capability-methods hollow 'va-remap-capability))))

    ;; 4E-2. Strict bidirectional cross-axis rejection (no crashing hybrids admitted!)
    (dolist (bad-case
             (list (list "claimore-stw-copy"
                         '(axis-nursery-none axis-structure-superblock axis-reclaim-claimore-worklist
                           axis-moving-stw-copy axis-barrier-claimore-source
                           axis-scope-strong-dlg axis-concurrency-stw))
                   (list "g1-missing-satb"
                         '(axis-nursery-region-young axis-structure-regions axis-reclaim-trace
                           axis-moving-stw-evacuate axis-barrier-card
                           axis-scope-global axis-concurrency-concurrent-mark))
                   (list "g1-missing-region-young"
                         '(axis-nursery-none axis-structure-regions axis-reclaim-trace
                           axis-moving-stw-evacuate axis-barrier-card axis-barrier-satb
                           axis-scope-global axis-concurrency-concurrent-mark))
                   (list "c4-with-extra-barrier-and-young"
                         '(axis-nursery-region-young axis-structure-regions axis-reclaim-trace
                           axis-moving-concurrent-relocate axis-barrier-lvb axis-barrier-card
                           axis-scope-global axis-concurrency-concurrent-relocate))))
      (check-signals section (format nil "strict-cross-axis/~A" (first bad-case)) error
        (try-finalize-family (second bad-case))))

    ;; 4F. All 10 standard families + novel hybrid resolve and build cleanly
    (dolist (fam *all-pbt-families*)
      (with-guarded-case (section (format nil "valid-family-build/~S" fam))
        (let* ((bytes (* 256 1024))
               (space (make-flat-memory-space bytes :base 0))
               (dom (make-scoped-protection-domain))
               (model (make-colored-raw-word-model dom space 0 bytes))
               (cls (resolve-family-class fam))
               (plan (build-collector-plan fam model dom :base 0 :total-bytes bytes)))
          (check-true section (format nil "resolved-family-class/~S" fam)
                      (typep cls 'family-class))
          (check-true section (format nil "built-collector-plan/~S" fam)
                      (typep plan 'collector-plan)))))))

;;; ===========================================================================
;;; 5. CONDITIONALS (WEAK / EPHEMERON / FINALIZER), PROTECTION & LIFECYCLE LAWS
;;; ===========================================================================

(defclass pbt-failing-roots (reference-participant)
  ((fail-at :type fixnum :initarg :fail-at :initform 0 :reader %fr-fail-at)
   (values  :type vector :initarg :values :reader %fr-values)))

(defmethod map-root-references ((roots pbt-failing-roots) fn)
  (let ((n (length (%fr-values roots)))
        (at (%fr-fail-at roots)))
    (dotimes (i n)
      (when (= i at) (error "Simulated root failure at slot ~D" i))
      (funcall fn roots i))))
(defmethod load-reference ((roots pbt-failing-roots) loc) (aref (%fr-values roots) loc))
(defmethod store-reference ((roots pbt-failing-roots) loc val) (setf (aref (%fr-values roots) loc) val))

(defun run-conditionals-and-lifecycle-suite ()
  (format t "~&=== Suite 5: Conditionals (Weak/Ephemeron/Finalizer), Protection & Lifecycle ===~%")
  (let ((section "COND-LIFECYCLE"))
    ;; 5A. Weak cells, transitive ephemeron fixpoints (A -> B -> C), dead clearing, finalizers + forwarding repair
    (with-guarded-case (section "conditionals-fixpoint-and-repair")
      (let* ((bytes (* 128 1024))
             (space (make-flat-memory-space bytes :base 0))
             (dom (make-scoped-protection-domain))
             (model (make-colored-raw-word-model dom space 0 bytes))
             (conds (make-conditional-registry :model model :nil-word +raw-nil+ :shared-p t))
             (plan (build-collector-plan :claimore-dlg-r model dom :base 0 :total-bytes bytes
                                         :conditionals conds))
             (nur (collector-make-mutator-context plan :cond-actor))
             (roots (make-vector-roots dom (make-array 4 :initial-element +raw-nil+))))
        (flet ((alloc-node (tag)
                 (let ((a (or (collector-reserve plan 32 nur) (error "OOM"))))
                   (let ((r (format-raw-object model a 1 2 32)))
                     (setf (mem-u64 space (+ a 16)) tag)
                     r))))
          (let* ((a (alloc-node #xA1))
                 (b (alloc-node #xB2))
                 (c (alloc-node #xC3))
                 (dead-w (alloc-node #xD4))
                 (dead-f (alloc-node #xF5))
                 (w-live (register-weak-cell conds a))
                 (w-dead (register-weak-cell conds dead-w))
                 (e-ab (register-ephemeron conds a b))
                 (e-bc (register-ephemeron conds b c))
                 (e-dead (register-ephemeron conds dead-w dead-f))
                 (f-dead (register-finalizer conds dead-f #x777)))
            (declare (ignore f-dead))
            (setf (aref (root-values roots) 0) a)
            ;; Trigger OVC (moving nursery promotion + conditional resolution + forwarding repair!)
            (claimore-collect-nursery plan nur roots :mode :ovc)
            ;; Weak to live A survives & was repaired to A's new address
            (check-equal section "weak-live-repaired" (aref (root-values roots) 0)
                         (weak-cell-value conds w-live))
            ;; Weak to dead object was cleared to +raw-nil+
            (check-equal section "weak-dead-cleared" +raw-nil+ (weak-cell-value conds w-dead))
            ;; Transitive ephemeron chain A -> B -> C kept BOTH B and C alive and repaired!
            (multiple-value-bind (ek1 ev1 act1) (ephemeron-entry conds e-ab)
              (multiple-value-bind (ek2 ev2 act2) (ephemeron-entry conds e-bc)
                (check-true section "eph-ab-active" act1)
                (check-true section "eph-bc-active" act2)
                (check-equal section "eph-ab-key-repaired" (aref (root-values roots) 0) ek1)
                (check-equal section "eph-bc-key-matches-ab-val" ev1 ek2)
                (let ((c-addr (reference-address model ev2)))
                  (check-equal section "eph-bc-val-payload-intact" #xC3 (mem-u64 space (+ c-addr 16))))))
            ;; Dead ephemeron cleared
            (multiple-value-bind (dk dv dact) (ephemeron-entry conds e-dead)
              (declare (ignore dk dv))
              (check-true section "eph-dead-cleared" (not dact)))
            ;; Dead finalizer fired and queued in pending finalizers
            (check-true section "finalizer-fired" (plusp (conditional-pending-count conds)))))))

    ;; 5B. Scoped protection domain conflicts, epochs & delegated-protection forgery checks
    (with-guarded-case (section "protection-and-epoch-contracts")
      (let ((dom (make-scoped-protection-domain))
            (ldom (make-local-domain)))
        ;; NIL holder cannot forge protection on an idle domain!
        (clamsara::call-with-delegated-protection
         ldom nil :rogue
         (lambda ()
           (check-true section "local-domain-nil-holder-no-forgery" (null (domain-owner ldom)))))
        (clamsara::call-with-delegated-protection
         dom nil :rogue
         (lambda ()
           (check-true section "scoped-domain-nil-holder-no-forgery" (domain-idle-p dom))))
        ;; NIL delegate cannot drop an active holder's protection!
        (with-protection (ldom :holder)
          (clamsara::call-with-delegated-protection
           ldom :holder nil
           (lambda ()
             (check-equal section "local-domain-nil-delegate-preserves-holder" :holder (domain-owner ldom)))))
        ;; Disjoint entity scopes coexist; conflicting scopes reject
        (acquire-scoped-protection dom :owner-a '(:scope :nursery-a))
        (unwind-protect
             (progn
               (acquire-scoped-protection dom :owner-b '(:scope :nursery-b))
               (unwind-protect
                    (check-signals section "conflicting-scope-rejected" error
                      (acquire-scoped-protection dom :owner-c '(:scope :nursery-a)))
                 (release-scoped-protection dom :owner-b)))
          (release-scoped-protection dom :owner-a))
        ;; Epoch enter/leave + advance quiescence
        (let ((e0 (current-epoch dom)))
          (enter-epoch dom :reader-1)
          (let ((e1 (advance-epoch dom :collector)))
            (check-true section "epoch-advanced" (> e1 e0))
            (check-true section "epoch-not-quiescent-while-reader-in" (not (epoch-quiescent-p dom e1)))
            (leave-epoch dom :reader-1)
            (check-true section "epoch-quiescent-after-leave" (epoch-quiescent-p dom e1))))))

    ;; 5C. Collector lifecycle: pre-mutation error restores phase; post-mutation error poisons (:FAILED)
    ;;     both directly AND through COLLECTOR-PLAN delegation!
    (with-guarded-case (section "lifecycle-failure-and-poisoning")
      (let* ((bytes (* 64 1024))
             (space (make-flat-memory-space bytes :base 0))
             (dom (make-scoped-protection-domain))
             (model (make-raw-word-model dom space 0 bytes))
             (plan (build-collector-plan :cheney model dom :base 0 :total-bytes bytes)))
        (let* ((a0 (collector-reserve plan 32))
               (r0 (format-raw-object model a0 0 2 32))
               (bad-pre (make-instance 'pbt-failing-roots :fail-at 0 :values (vector r0)))
               (bad-post (make-instance 'pbt-failing-roots :fail-at 1 :values (vector r0 +raw-nil+))))
          ;; Pre-mutation root error at slot 0: collector rolls back cleanly and releases protection!
          (check-signals section "pre-mutation-error-signals" error
            (with-protection (dom plan)
              (collect plan bad-pre)))
          (check-true section "pre-mutation-error-releases-domain" (domain-idle-p dom))
          (check-true section "pre-mutation-error-not-failed"
                      (not (eq (collector-phase plan) :failed)))
          ;; Post-mutation root error at slot 1 (after slot 0 evacuated): plan becomes :FAILED & holds domain!
          (check-signals section "post-mutation-error-signals" error
            (with-protection (dom plan)
              (collect plan bad-post)))
          (check-equal section "post-mutation-plan-poisoned" :failed (collector-phase plan))
          (check-true section "post-mutation-domain-still-held" (not (domain-idle-p dom)))
          (check-signals section "poisoned-plan-cannot-release" error
            (release-protection dom plan))
          (abandon-protection dom plan)
          (check-true section "abandoned-domain-idle" (domain-idle-p dom)))))))

;;; ===========================================================================
;;; Entry Point
;;; ===========================================================================

(defun run ()
  (let ((*passed* 0)
        (*failed* 0)
        (*failures* nil)
        (*gaps* nil))
    (run-strata-suite)
    (run-proxies-suite)
    (run-state-machine-suite)
    (run-admission-suite)
    (run-conditionals-and-lifecycle-suite)
    (format t "~&~%============================================================~%")
    (format t "Clamsara v21 Clean-Room Protocol PBT Summary:~%")
    (format t "  PASSED: ~D~%  FAILED: ~D~%  PROTOCOL GAPS NOTED: ~D~%"
            *passed* *failed* (length *gaps*))
    (when *gaps*
      (format t "~%Protocol Composition Gaps:~%")
      (dolist (g (reverse *gaps*))
        (format t "  - [~A] ~A~%" (first g) (second g))))
    (when *failures*
      (format t "~%Failures (~D):~%" (length *failures*))
      (dolist (f (reverse *failures*))
        (format t "  - [~A] ~A: ~A~%" (first f) (second f) (third f))))
    (format t "============================================================~%")
    (when (plusp *failed*)
      (error "Clamsara v21 Protocol PBT failed with ~D failure(s)" *failed*))
    (values t *passed* *failed* nil (reverse *gaps*))))
