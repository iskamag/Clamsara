(defpackage #:clamsara.raw-concurrency-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.raw-metadata #:clamsara.concurrency
        #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.raw-concurrency-tests)

(defun collect-once (collector roots)
  (let ((domain (collector-domain collector)))
    (acquire-protection domain collector)
    (collect collector roots)
    (release-protection domain collector)))

(defun collect-major-once (collector roots)
  (let ((domain (collector-domain collector)))
    (acquire-protection domain collector)
    (collect-major collector roots)
    (release-protection domain collector)))

(defun test-genimmix-raw-va-metadata (mode)
  "Full GenImmix using 64-bit raw-word-model, VA side-table raw-bit-marks,
Tier-1 va-card-barrier, and raw UB64 work-packet-pool.
MODE is :FLAT, :PAGED-57BIT, or :HIGH-HALF-64BIT (#xffff800000000000)."
  (let* ((domain (make-scoped-protection-domain))
         (heap-base (ecase mode
                      (:flat 0)
                      (:paged-57bit #x0001000000000000)
                      (:high-half-64bit #xffff800000000000)))
         (meta-base (ecase mode
                      (:flat (* 64 1024))
                      (:paged-57bit #x0002000000000000)
                      (:high-half-64bit #xffff900000000000)))
         (nursery-bytes 4096)
         (mature-bytes (* 32 1024))
         (space (if (eq mode :flat)
                    (make-flat-memory-space (* 80 1024) :base 0)
                    (let ((s (make-simulated-memory-space :page-size 4096)))
                      (reserve-va-range s heap-base (* 64 1024))
                      (commit-pages s heap-base (* 64 1024))
                      (reserve-va-range s meta-base (* 16 1024))
                      (commit-pages s meta-base (* 16 1024))
                      s)))
         (model (make-raw-word-model domain space heap-base (+ heap-base nursery-bytes mature-bytes)))
         (nursery (make-bounded-bump-allocator model heap-base (+ heap-base nursery-bytes) 256
                    :requests (make-quantized-requests 16 16 256)))
         (mature (make-immix-allocator model (+ heap-base nursery-bytes)
                                       (+ heap-base nursery-bytes mature-bytes)
                                       :grain 16 :line-size 256 :block-size 4096))
         (nmarks-bytes (raw-bit-marks-required-bytes nursery))
         (mmarks-bytes (raw-bit-marks-required-bytes mature))
         (cards-bytes (va-card-barrier-required-bytes mature 256))
         (nmarks (make-raw-bit-marks space meta-base nursery))
         (mmarks (make-raw-bit-marks space (+ meta-base nmarks-bytes) mature))
         (barrier (make-va-card-barrier space (+ meta-base nmarks-bytes mmarks-bytes) mature :card-size 256))
         (pool (make-work-packet-pool :packet-count 4 :packet-capacity 32)))
    (declare (ignore cards-bytes))
    (check (eq (barrier-tier barrier) :inline))
    (check (eq (getf (barrier-fast-spec barrier) :kind) :card-byte-store))
    (bind-write-barrier model barrier)
    (let* ((family (make-genimmix nursery mature barrier
                                  :work pool :nursery-marks nmarks :mature-marks mmarks :defragment t))
           (old (allocate-raw-object mature (vector +raw-nil+ (encode-raw-fixnum -77))))
           (a (allocate-raw-object nursery (vector +raw-nil+ +raw-nil+)))
           (b (allocate-raw-object nursery (vector a old) (vector #xdeadbeefcafebabe)))
           (dead-y (allocate-raw-object nursery (vector +raw-nil+)))
           (dead-o (allocate-raw-object mature (vector dead-y)))
           (aliased-a (tag-raw-pointer (reference-address model a) 5))
           (roots (make-vector-roots domain (vector a aliased-a old))))
      (declare (ignore dead-o))
      (setf (raw-ref-slot model a 0) b
            (raw-ref-slot model a 1) a
            (raw-ref-slot model old 0) b)
      ;; Minor promotes live young cycle (a, b) + conservatively keeps dead-y via dirty dead-o.
      (collect-once family roots)
      (check (zerop (allocated-count nursery)))
      (let* ((na (aref (root-values roots) 0))
             (nb (raw-ref-slot model na 0))
             (nold (aref (root-values roots) 2)))
        (check (= (logand (aref (root-values roots) 1) 7) 5))
        (check (= (reference-address model (aref (root-values roots) 1))
                  (reference-address model na)))
        (check (= (raw-ref-slot model na 1) na))
        (check (= (raw-ref-slot model nb 0) na))
        (check (= (raw-ref-slot model nb 1) nold))
        (check (= (raw-payload-word model nb 0) #xdeadbeefcafebabe))
        (check (= (decode-raw-fixnum (raw-ref-slot model nold 1)) -77)))
      ;; Major reclaims dead-o and dead-y and evacuates sparse block!
      (collect-major-once family roots)
      (check (= (allocated-count mature) 3))
      (let* ((na (aref (root-values roots) 0))
             (nb (raw-ref-slot model na 0))
             (nold (aref (root-values roots) 2)))
        (check (= (logand (aref (root-values roots) 1) 7) 5))
        (check (= (raw-ref-slot model nb 0) na))
        (check (= (raw-payload-word model nb 0) #xdeadbeefcafebabe))
        (check (= (decode-raw-fixnum (raw-ref-slot model nold 1)) -77)))
      ;; Fresh old->young edge after barrier clear tests Tier-1 VA card store.
      (let ((fresh (allocate-raw-object nursery (vector (encode-raw-fixnum 123456789)))))
        (setf (raw-ref-slot model (aref (root-values roots) 2) 0)
              (tag-raw-pointer (reference-address model fresh) 3))
        (collect-once family roots)
        (let ((promoted (raw-ref-slot model (aref (root-values roots) 2) 0)))
          (check (= (logand promoted 7) 3))
          (check (= (decode-raw-fixnum (raw-ref-slot model promoted 0)) 123456789))))
      ;; Drop all roots -> major reclaims everything.
      (fill (root-values roots) +raw-nil+)
      (collect-major-once family roots)
      (check (zerop (allocated-count mature)))
      (check (zerop (allocated-count nursery))))))

(defun test-tier0-pte-dirty-barrier ()
  "Zero-RAM Tier-0 hardware PTE dirty barrier driving GenImmix minor collection."
  (let* ((domain (make-scoped-protection-domain))
         (base #x0010000000000000)
         (space (make-simulated-memory-space :page-size 4096)))
    (reserve-va-range space base (* 36 1024))
    (commit-pages space base (* 36 1024))
    (let* ((model (make-raw-word-model domain space base (+ base (* 36 1024))))
           (nursery (make-bounded-bump-allocator model base (+ base 4096) 256
                      :requests (make-quantized-requests 16 16 256)))
           (mature (make-immix-allocator model (+ base 4096) (+ base (* 36 1024))
                                         :grain 16 :line-size 256 :block-size 4096))
           (barrier (make-pte-dirty-barrier space mature)))
      (check (eq (barrier-tier barrier) :hardware))
      (check (eq (getf (barrier-fast-spec barrier) :kind) :pte-dirty-page))
      (bind-write-barrier model barrier)
      (let* ((family (make-genimmix nursery mature barrier :defragment nil))
             (old (allocate-raw-object mature (vector +raw-nil+)))
             (roots (make-vector-roots domain (vector old))))
        ;; First minor clears initial-dirty and PTE dirty bits.
        (collect-once family roots)
        (check (not (page-dirty-p space (+ base 4096))))
        ;; Mutate old->young directly: hardware PTE dirty bit catches it with zero card table!
        (let ((young (allocate-raw-object nursery (vector (encode-raw-fixnum 999)))))
          (setf (raw-ref-slot model old 0) young)
          (check (page-dirty-p space (+ base 4096)))
          (collect-once family roots)
          (let ((promoted (raw-ref-slot model old 0)))
            (check (allocator-start-p mature (reference-address model promoted)))
            (check (= (decode-raw-fixnum (raw-ref-slot model promoted 0)) 999))
            (check (not (page-dirty-p space (+ base 4096))))))))))

(defun test-tlab-fastpath-and-refill ()
  "TLAB inline bump, prefix-offset alignment, rollback/filler retirement, and refill escalation."
  (let* ((domain (make-local-domain))
         (space (make-flat-memory-space 4096 :base 0))
         (model (make-raw-word-model domain space 0 4096))
         (from (make-bump-allocator model 0 2048))
         (to (make-bump-allocator model 2048 4096))
         (cheney (make-cheney from to))
         (mutator (make-mutator-context :chunk-bytes 256))
         (roots (make-vector-roots domain (vector +raw-nil+))))
    ;; Prefix-offset alignment: (start + 8) mod 32 = 0 => start mod 32 = 24.
    (let ((addr1 (allocate-via-tlab cheney mutator 32 :alignment 32 :offset 8 :roots roots)))
      (check (zerop (logand (+ addr1 8) 31)))
      (let ((ref1 (format-raw-object model addr1 1 2)))
        (setf (aref (root-values roots) 0) ref1)))
    ;; Fast-path hit without refill.
    (multiple-value-bind (addr2 hit) (mutator-tlab-bump mutator 32)
      (check hit)
      (format-raw-object model addr2 1 2))
    ;; Top-of-bump rollback leaves zero wasted gap when retiring TLAB.
    (let ((expected-cursor (mutator-tlab-cursor mutator)))
      (retire-tlab cheney mutator)
      (check (= (bump-cursor (cheney-source cheney)) expected-cursor)))
    ;; Allocate until nursery fills and automatic refill triggers Cheney collection!
    (dotimes (i 120)
      (let ((addr (allocate-via-tlab cheney mutator 32 :roots roots)))
        (format-raw-object model addr 1 2)))
    (retire-tlab cheney mutator)
    ;; Rooted object survived across automatic TLAB refill collections.
    (let ((survived (aref (root-values roots) 0)))
      (check (raw-pointer-p survived))
      (check (allocator-start-p (cheney-source cheney) (reference-address model survived))))
    ;; Oversized request triggers pure CL HEAP-EXHAUSTED-ERROR condition.
    (check (handler-case
               (progn (allocate-via-tlab cheney mutator 4096 :roots roots) nil)
             (heap-exhausted-error (c)
               (and (eq (heap-exhausted-family c) cheney)
                    (= (heap-exhausted-bytes c) 4096)))))
    ;; Unleased TLAB returns (NIL NIL), never (0 T); non-positive bytes rejected.
    (let ((fresh-mutator (make-mutator-context :chunk-bytes 256)))
      (multiple-value-bind (addr hit) (mutator-tlab-bump fresh-mutator 16)
        (check (and (null addr) (not hit))))
      (check (handler-case (progn (mutator-tlab-bump fresh-mutator 0) nil)
               (clamsara-error () t)))
      (check (handler-case (progn (mutator-tlab-bump fresh-mutator -16) nil)
               (clamsara-error () t)))))
  ;; Verify TLAB on Immix allocator + GenImmix bounded nursery (chunk > object-limit) + pool rejection.
  (let* ((domain (make-local-domain))
         (space (make-flat-memory-space (* 72 1024) :base 0))
         (model (make-raw-word-model domain space 0 (* 72 1024)))
         (nursery (make-bounded-bump-allocator model 0 4096 64
                    :requests (make-quantized-requests 16 16 64)))
         (mature (make-immix-allocator model 4096 (+ 4096 (* 32 1024))
                                       :grain 16 :line-size 256 :block-size 4096))
         (immix2 (make-immix-allocator model (+ 4096 (* 32 1024)) (+ 4096 (* 64 1024))
                                       :grain 16 :line-size 256 :block-size 4096))
         (pool (make-pool-allocator model (+ 4096 (* 64 1024)) (* 72 1024) 64))
         (barrier (make-immix-line-barrier mature))
         (roots (make-vector-roots domain (vector +raw-nil+))))
    (bind-write-barrier model barrier)
    (let* ((family (make-genimmix nursery mature barrier :defragment nil))
           (ms-pool (make-mark-sweep pool))
           (ms-immix (make-mark-sweep immix2))
           ;; Chunk size 512 > nursery object-limit 64 (must NOT fail on request-maximum clamp!).
           (nmut (make-mutator-context :chunk-bytes 512))
           (imut (make-mutator-context :chunk-bytes 512)))
      ;; Pool allocator rejects TLAB leasing cleanly.
      (check (not (allocator-tlab-supported-p pool)))
      (check (handler-case (progn (allocate-via-tlab ms-pool (make-mutator-context :chunk-bytes 128) 32) nil)
               (clamsara-error () t)))
      ;; GenImmix bounded nursery TLAB with alignment filler must NOT inflate allocated-count!
      (let ((a1 (allocate-via-tlab family nmut 32 :alignment 32 :offset 16 :roots roots)))
        (format-raw-object model a1 1 2)
        (check (= (allocated-count nursery) 1))
        (check (allocator-start-p nursery a1))
        (when (> a1 0) (check (not (allocator-start-p nursery 0))))
        (setf (aref (root-values roots) 0) (reference-at model a1)))
      (retire-tlab family nmut)
      (collect-once family roots)
      (check (= (allocated-count mature) 1))
      ;; Immix allocator TLAB allocates valid starts, maintains count, and sweeps cleanly!
      (let* ((i1 (allocate-via-tlab ms-immix imut 32 :roots roots))
             (i2 (allocate-via-tlab ms-immix imut 32 :roots roots))
             (r1 (format-raw-object model i1 1 2))
             (r2 (format-raw-object model i2 1 2)))
        (declare (ignore r2))
        (check (allocator-start-p immix2 i1))
        (check (allocator-start-p immix2 i2))
        (check (= (allocated-count immix2) 2))
        (retire-tlab ms-immix imut)
        (setf (aref (root-values roots) 0) r1)
        (collect-once ms-immix roots)
        (check (= (allocated-count immix2) 1))))))

(defun test-cas-healing-and-satb ()
  "Atomic CAS barrier law (failed CAS never logs/dirties), healing read barrier, and SATB flush."
  (let* ((domain (make-local-domain))
         (space (make-flat-memory-space 8192 :base 0))
         (model (make-raw-word-model domain space 0 8192))
         (pool (make-pool-allocator model 0 4096 32))
         (barrier (make-va-card-barrier space 4096 pool :card-size 256))
         (satb (make-satb-buffer 4)))
    (bind-write-barrier model barrier)
    (let* ((a (allocate-raw-object pool (vector +raw-nil+)))
           (b (allocate-raw-object pool (vector +raw-nil+)))
           (c (allocate-raw-object pool (vector +raw-nil+)))
           (slot-loc (+ (reference-address model a) 8)))
      (setf (raw-ref-slot model a 0) b)
      (clear-dirty-objects barrier)
      ;; Failed CAS: must NOT dirty card or record SATB!
      (multiple-value-bind (old won)
          (barrier-cas-reference barrier model slot-loc c b :satb-buffer satb)
        (check (and (= old b) (not won)))
        (check (satb-buffer-empty-p satb))
        (check (zerop (mem-u8 space 4096))))
      ;; Winning CAS: MUST record overwritten pointer B in SATB and dirty card!
      (multiple-value-bind (old won)
          (barrier-cas-reference barrier model slot-loc b c :satb-buffer satb)
        (check (and (= old b) won))
        (check (= (satb-buffer-count satb) 1))
        (check (= (mem-u8 space 4096) 1)))
      ;; Flush SATB and check captured pointer.
      (let ((seen nil))
        (flush-satb-buffer satb (lambda (w) (push w seen)))
        (check (equal seen (list b)))
        (check (satb-buffer-empty-p satb)))
      ;; Healing read barrier atomically repairs forwarded slot & single-word CAS forwarding.
      (let ((healer (make-instance 'healing-read-barrier :allocator pool :space space))
            (dest (reserve pool 32))
            (dest2 (reserve pool 32)))
        (check (not (typep healer 'write-barrier)))
        (copy-object model c dest)
        (multiple-value-bind (winner won) (try-install-forwarding model c dest)
          (check (and (= winner dest) won)))
        ;; Second concurrent worker loses forwarding CAS and sees DEST.
        (multiple-value-bind (winner won) (try-install-forwarding model c dest2)
          (check (and (= winner dest) (not won))))
        ;; Failed CAS with READ-BARRIER heals forwarded observed pointer WITHOUT dirtying/SATB.
        (clear-dirty-objects barrier)
        (multiple-value-bind (obs won)
            (barrier-cas-reference barrier model slot-loc a b
                                   :satb-buffer satb :read-barrier healer)
          (check (and (not won) (= (reference-address model obs) dest)))
          (check (= (load-reference model slot-loc) obs))
          (check (satb-buffer-empty-p satb))
          (check (zerop (mem-u8 space 4096)))))
      ;; Pre-CAS SATB capacity guard: full SATB without flush fails BEFORE mutating slot!
      (let ((tiny-satb (make-satb-buffer 1)))
        (satb-record tiny-satb a)
        (let ((before (load-reference model slot-loc)))
          (check (handler-case
                     (progn (barrier-cas-reference barrier model slot-loc before b :satb-buffer tiny-satb) nil)
                   (clamsara-error () t)))
          (check (= (load-reference model slot-loc) before))))
      ;; Verify VA-CARD-BARRIER on POOL-ALLOCATOR scans all dirty objects cleanly without stride drift
      ;; and rejects card-size < stride.
      (let* ((pool2 (make-pool-allocator model 5120 7168 32))
             (barrier2 (make-va-card-barrier space 7168 pool2 :card-size 256))
             (collector (make-mark-sweep pool2)))
        (check (handler-case (progn (make-va-card-barrier space 7168 pool2 :card-size 16) nil)
                 (error () t)))
        (let* ((p0 (allocate-raw-object pool2 (vector +raw-nil+)))
               (p1 (allocate-raw-object pool2 (vector p0)))
               (p2 (allocate-raw-object pool2 (vector p1))))
          (clear-dirty-objects barrier2)
          (remember-store barrier2 (reference-address model p1))
          (remember-store barrier2 (reference-address model p2))
          (acquire-protection domain collector)
          (prepare-collection collector)
          (map-dirty-objects barrier2
                             (lambda (obj)
                               (map-object-references model obj
                                 (lambda (loc)
                                   (trace-reference collector (load-reference model loc))))))
          (release-protection domain collector)
          (check (marked-p (mark-storage-of collector) (reference-address model p0)))
          (check (marked-p (mark-storage-of collector) (reference-address model p1))))))))

(defun test-scoped-protection-epochs-and-termination ()
  "Scoped stops, continuing services, DLG-r reader epochs + TLB shootdown, atomic claim, and termination."
  (let* ((domain (make-scoped-protection-domain))
         (space (make-simulated-memory-space :page-size 4096))
         (base #x0001000000000000))
    (reserve-va-range space base 4096)
    (commit-pages space base 4096)
    ;; Disjoint :ENTITIES stops coexist; overlapping ones reject.
    (acquire-scoped-protection domain :gc-1 '(:entities #(1 2)) :continue-set '(:pager :irq))
    (acquire-scoped-protection domain :gc-2 '(:entities #(3 4)) :continue-set '(:pager))
    (check (domain-continue-service-admitted-p domain :pager))
    (check (not (domain-continue-service-admitted-p domain :irq)))
    (check (handler-case (progn (require-continue-service domain :irq) nil)
             (protection-contract-error () t)))
    (check (handler-case
               (progn (acquire-scoped-protection domain :gc-3 '(:entities #(2 5))) nil)
             (protection-contract-error () t)))
    (check (handler-case
               (progn (acquire-scoped-protection domain :gc-4 :all) nil)
             (protection-contract-error () t)))
    (release-scoped-protection domain :gc-1)
    (release-scoped-protection domain :gc-2)
    ;; Reader-quiescence epochs (including nesting & non-leaking failure) + TLB shootdown.
    (check (= (current-epoch domain) 0))
    (check (= (enter-epoch domain :reader-a) 0))
    (check (= (enter-epoch domain :reader-a) 0))
    (check (handler-case
               (progn (advance-and-await-epoch domain :gc-1 :space space
                                               :shootdown-base base :shootdown-bytes 4096)
                      nil)
             (epoch-quiescence-error (c) (= (epoch-error-target c) 1))))
    ;; Monotonic epochs: failed advance MUST keep current-epoch at 1 (never roll back!)
    ;; so new readers enter epoch 1 and cannot starve epoch 0 drainage or cause ABA!
    (check (= (current-epoch domain) 1))
    (check (= (enter-epoch domain :reader-b) 1))
    ;; Inner leave must NOT make domain quiescent while outer enter is active!
    (leave-epoch domain :reader-a)
    (check (not (epoch-quiescent-p domain 1)))
    (leave-epoch domain :reader-a)
    ;; Domain IS quiescent for target=1 even while :reader-b holds epoch 1!
    (check (epoch-quiescent-p domain 1))
    (leave-epoch domain :reader-b)
    ;; Requesting shootdown on non-TLB-capable space must signal MEMORY-CAPABILITY-ERROR.
    (let ((flat (make-flat-memory-space 4096 :base 0)))
      (check (handler-case
                 (progn (advance-and-await-epoch domain :gc-1 :space flat
                                                 :shootdown-base 0 :shootdown-bytes 4096)
                        nil)
               (memory-capability-error () t))))
    (check (= (advance-and-await-epoch domain :gc-1 :space space
                                       :shootdown-base base :shootdown-bytes 4096)
              2))
    (check (= (tlb-epoch space) 1))
    ;; Atomic trace-claim-object, bit-63 raw-bit-marks clear/scan, and producer-aware termination.
    (let* ((model (make-raw-word-model domain space base (+ base 4096)))
           (alloc (make-bump-allocator model base (+ base 2048)))
           (marks (make-raw-bit-marks space (+ base 2048) alloc))
           (pool (make-work-packet-pool :packet-count 4 :packet-capacity 4))
           (satb (make-satb-buffer 8))
           (coord (make-termination-coordinator pool)))
      ;; Bit-63 edge cases on raw-bit-marks (zero 65-bit/127-bit bignum regressions).
      (let ((bit63-addr (+ base (* 63 8)))
            (bit64-addr (+ base (* 64 8))))
        (check (first-mark-p marks bit63-addr))
        (check (first-mark-p marks bit64-addr))
        (check (marked-p marks bit63-addr))
        (check (marked-p marks bit64-addr))
        (check (= (bit-plane-next-set marks 63) 63))
        (clear-marks-range marks bit63-addr bit63-addr)
        (check (not (marked-p marks bit63-addr)))
        (check (marked-p marks bit64-addr))
        (clear-marks-range marks base bit64-addr)
        (check (not (marked-p marks bit64-addr))))
      ;; Reject empty packet publication.
      (check (handler-case (progn (publish-full-packet pool (make-work-packet 4)) nil)
               (clamsara-error () t)))
      (register-satb-buffer coord satb)
      (check (eq (trace-claim-object marks base) :first))
      (check (eq (trace-claim-object marks base) :seen))
      (check (work-terminated-p coord))
      ;; Active worker blocks termination.
      (worker-enter coord)
      (check (not (work-terminated-p coord)))
      (worker-leave coord)
      (check (work-terminated-p coord))
      ;; Queued packet work (spanning multiple packets) blocks termination.
      (dotimes (i 6) (push-pending pool (tag-raw-pointer (+ base (* i 16))) (+ base (* i 16))))
      (check (= (work-packet-pool-full-count pool) 1))
      (check (not (work-terminated-p coord)))
      ;; Non-empty SATB buffer blocks termination even after packets drain & DURING flush!
      (satb-record satb (tag-raw-pointer base))
      (satb-record satb (tag-raw-pointer (+ base 16)))
      (dotimes (i 6) (check (nth-value 1 (pop-pending pool))))
      (check (not (work-terminated-p coord)))
      ;; Mid-flush error preserves unvisited second entry!
      (handler-case
          (flush-satb-buffer satb (lambda (w)
                                    (check (not (work-terminated-p coord)))
                                    (when (= w (tag-raw-pointer (+ base 16)))
                                      (error "abort-second"))))
        (error () nil))
      (check (= (satb-buffer-count satb) 1))
      (check (not (work-terminated-p coord)))
      (flush-satb-buffer satb (lambda (w)
                                (check (= w (tag-raw-pointer (+ base 16))))
                                (check (not (work-terminated-p coord)))))
      (check (work-terminated-p coord)))))

;;; ---------------------------------------------------------------------------
;;; Adversarial Wave 2B Regression & Multi-Threaded Concurrency Tests
;;; ---------------------------------------------------------------------------
(defclass %test-rollback-barrier (write-barrier)
  ((admits :initform 0 :accessor %rb-admits)
   (rollbacks :initform 0 :accessor %rb-rollbacks)
   (fail-in :initarg :fail-in :initform :pre-store :accessor %rb-fail-in)
   (seen-pre-new :initform nil :accessor %rb-seen-pre-new)))

(defmethod barrier-covers-model-p ((b %test-rollback-barrier) (m object-model)) t)
(defmethod barrier-pre-admit ((b %test-rollback-barrier) (m object-model) loc)
  (declare (ignore m loc))
  (incf (%rb-admits b))
  :rb-tok)
(defmethod barrier-transform-store-value ((b %test-rollback-barrier) (m object-model) loc old new)
  (declare (ignore m loc old))
  (when (eq (%rb-fail-in b) :transform)
    (error 'clamsara-error :message "transform-boom"))
  (values (logior new 8) nil))
(defmethod record-reference-pre-store ((b %test-rollback-barrier) (m object-model) loc old new)
  (declare (ignore m loc old))
  (setf (%rb-seen-pre-new b) new)
  (when (eq (%rb-fail-in b) :pre-store)
    (error 'clamsara-error :message "pre-store-boom"))
  (values))
(defmethod barrier-rollback-store ((b %test-rollback-barrier) (m object-model) loc token)
  (declare (ignore m loc))
  (assert (eq token :rb-tok))
  (incf (%rb-rollbacks b))
  (values))

(defun test-unstopped-fastpath-zero-spinlock ()
  "Adversarial proof: SCOPED-PROTECTION-DOMAIN unstopped fast path takes ZERO spinlocks!"
  (let* ((domain (make-scoped-protection-domain))
         (lock (slot-value domain 'clamsara.concurrency::stop-lock)))
    ;; Deliberately hold stop-lock externally: if DOMAIN-ACCESS-PERMITTED-P or
    ;; ENTITY-STOPPED-P tried to acquire stop-lock when stop-count==0, this would deadlock!
    (check (= 0 (cas-u64-vector lock 0 0 1)))
    (unwind-protect
         (progn
           (check (zerop (domain-active-stop-count domain)))
           (check (domain-access-permitted-p domain nil))
           (check (not (domain-access-permitted-p domain :some-gc)))
           (check (not (entity-stopped-p domain 42)))
           (check (domain-continue-service-admitted-p domain :pager)))
      (cas-u64-vector lock 0 1 0))))

(defun test-satb-reservation-visitor-and-full-unwind ()
  "Verify SATB-RESERVE-SLOT prevents TOCTOU, held-slot prevents drop on unwind under refill,
and FLUSH-SATB-BUFFER-TO-VISITOR drains with zero closures."
  (let ((satb (make-satb-buffer 2)))
    ;; Reservation occupies capacity and blocks SATB-BUFFER-EMPTY-P.
    (check (satb-buffer-empty-p satb))
    (check (satb-reserve-slot satb))
    (check (not (satb-buffer-empty-p satb)))
    (check (satb-reserve-slot satb))
    ;; Now 2/2 reserved -> 3rd reserve or record must fail without flush callback!
    (check (handler-case (progn (satb-reserve-slot satb) nil) (clamsara-error () t)))
    (check (handler-case (progn (satb-record satb #x1111) nil) (clamsara-error () t)))
    ;; Release one reservation, commit the other.
    (satb-release-reservation satb)
    (satb-record-reserved satb #x1000)
    (check (= (satb-buffer-count satb) 1))
    ;; Record second word -> ring is now 2/2 full!
    (satb-record satb #x2000)
    (check (= (satb-buffer-count satb) 2))
    ;; During flush of #x1000, a mutator trying to refill MUST see ring full (held slot!),
    ;; and when visitor unwinds, #x1000 MUST be restored so BOTH #x1000 and #x2000 survive!
    (let ((refill-blocked nil))
      (handler-case
          (flush-satb-buffer
           satb
           (lambda (w)
             (when (= w #x1000)
               (setf refill-blocked
                     (handler-case (progn (satb-record satb #x9999) nil)
                       (clamsara-error () t)))
               (error "unwind-first"))))
        (error () nil))
      (check refill-blocked)
      (check (= (satb-buffer-count satb) 2)))
    ;; Downward closure flush drains entries in FIFO order and preserves unvisited entries on unwind!
    (let ((seen nil)
          (fail-on #x2000))
      (handler-case
          (flush-satb-buffer satb (lambda (word)
                                    (when (and fail-on (= word fail-on))
                                      (error "planned-satb-closure-unwind"))
                                    (push word seen)))
        (error () nil))
      (check (equal seen (list #x1000)))
      (check (= (satb-buffer-count satb) 1))
      (setf fail-on nil)
      (check (= 1 (flush-satb-buffer satb (lambda (word) (push word seen)))))
      (check (equal seen (list #x2000 #x1000)))
      (check (satb-buffer-empty-p satb)))))

(defun test-barrier-cas-rollback-and-tlab-alignment ()
  "Verify BARRIER-CAS-REFERENCE rolls back on pre-store/transform error & releases SATB,
and REFILL-TLAB rejects stride-incompatible alignment/offset BEFORE running GC."
  (let* ((domain (make-local-domain))
         (space (make-flat-memory-space 4096 :base 0))
         (model (make-raw-word-model domain space 0 4096))
         (wb (make-instance '%test-rollback-barrier :fail-in :pre-store))
         (satb (make-satb-buffer 2)))
    (bind-write-barrier model wb)
    (setf (mem-u64 space 64) #x100)
    ;; Error inside record-reference-pre-store MUST invoke barrier-rollback-store AND release SATB!
    ;; Also verifies barrier-transform-store-value ran BEFORE record-reference-pre-store!
    (check (handler-case
               (progn (barrier-cas-reference wb model 64 #x100 #x200 :satb-buffer satb) nil)
             (clamsara-error () t)))
    (check (= (%rb-admits wb) 1))
    (check (= (%rb-rollbacks wb) 1))
    (check (= (%rb-seen-pre-new wb) (logior #x200 8)))
    (check (satb-buffer-empty-p satb))
    (check (= (mem-u64 space 64) #x100))
    ;; Error inside barrier-transform-store-value MUST also roll back cleanly!
    (setf (%rb-fail-in wb) :transform)
    (check (handler-case
               (progn (barrier-cas-reference wb model 64 #x100 #x300 :satb-buffer satb) nil)
             (clamsara-error () t)))
    (check (= (%rb-admits wb) 2))
    (check (= (%rb-rollbacks wb) 2))
    (check (satb-buffer-empty-p satb)))
  ;; REFILL-TLAB alignment/offset check BEFORE GC:
  ;; bounded-bump-allocator has start-stride=8, so alignment=32 offset=4 is impossible!
  (let* ((domain (make-local-domain))
         (space (make-flat-memory-space 8192 :base 0))
         (model (make-raw-word-model domain space 0 8192))
         (nursery (make-bounded-bump-allocator model 0 4096 64
                    :requests (make-quantized-requests 16 16 64)))
         (mature (make-immix-allocator model 4096 8192 :grain 16 :line-size 256 :block-size 4096))
         (barrier (make-immix-line-barrier mature))
         (roots (make-vector-roots domain (vector +raw-nil+))))
    (bind-write-barrier model barrier)
    (let* ((family (make-genimmix nursery mature barrier :defragment nil))
           (mut (make-mutator-context :chunk-bytes 256))
           (obj (allocate-raw-object nursery (vector +raw-nil+))))
      (declare (ignore obj))
      (check (= (allocated-count nursery) 1))
      (check (handler-case
                 (progn (allocate-via-tlab family mut 32 :alignment 32 :offset 4 :roots roots) nil)
               (clamsara-error () t)))
      ;; Nursery MUST still hold the uncollected object (no wasted GC triggered!).
      (check (= (allocated-count nursery) 1)))))

(defun test-epoch-slots-and-work-packet-overflow ()
  "Verify persistent epoch slots, non-blocking ADVANCE-EPOCH, and work-packet per-worker API + overflow."
  (let ((domain (make-scoped-protection-domain :max-readers 8)))
    (let ((s1 (acquire-epoch-slot domain :worker-1))
          (s2 (acquire-epoch-slot domain :worker-2)))
      (check (/= s1 s2))
      (check (epoch-quiescent-p domain 1))
      (check (= 0 (enter-epoch-slot domain s1)))
      (check (= 0 (enter-epoch-slot domain s1)))
      (check (= 0 (epoch-slot-epoch domain s1)))
      (let ((target (advance-epoch domain :gc)))
        (check (= target 1))
        (check (not (epoch-quiescent-p domain target)))
        (check (= 1 (enter-epoch-slot domain s2)))
        (leave-epoch-slot domain s1)
        (check (not (epoch-quiescent-p domain target)))
        (leave-epoch-slot domain s1)
        (check (null (epoch-slot-epoch domain s1)))
        (check (epoch-quiescent-p domain target))
        (leave-epoch-slot domain s2))
      (release-epoch-slot domain s1)
      (release-epoch-slot domain s2)))
  ;; Per-worker packet push/pop/flush + overflow flag & termination coordination
  (let* ((pool (make-work-packet-pool :packet-count 2 :packet-capacity 2))
         (coord (make-termination-coordinator pool))
         (pkt nil))
    (check (work-terminated-p coord))
    ;; Push 4 words (fills both packets of capacity 2)
    (dotimes (i 4)
      (multiple-value-bind (p ok) (pool-push-word-with-packet pool pkt (+ #x1000 i))
        (check ok)
        (setf pkt p)))
    ;; 5th word overflows pool -> sets atomic overflow flag and blocks termination!
    (multiple-value-bind (p ok) (pool-push-word-with-packet pool pkt #x9999)
      (check (and (null p) (not ok)))
      (setf pkt p))
    (check (pool-overflow-p pool))
    (check (not (work-terminated-p coord)))
    ;; Drain all 4 queued words using per-worker pop
    (let ((popped nil))
      (loop
        (multiple-value-bind (w next-pkt ok) (pool-pop-word-with-packet pool pkt)
          (setf pkt next-pkt)
          (unless ok (return))
          (push w popped)))
      (setf pkt (pool-flush-packet pool pkt))
      (check (= (length popped) 4)))
    ;; Still NOT terminated while overflow flag is set!
    (check (not (work-terminated-p coord)))
    (pool-clear-overflow pool)
    (check (not (pool-overflow-p pool)))
    (check (work-terminated-p coord))))

#+sb-thread
(defun test-mt-epoch-zombie-hammer-and-work-packets ()
  "Multi-threaded SBCL OS-thread hammer:
  1. Reproduces & proves fixed P0-6 zombie-slot & duplicate-slot races in EPOCH-DOMAIN
     (both dynamic shared-actor ENTER/LEAVE and persistent per-thread slots) while a
     collector thread spins ADVANCE-AND-AWAIT-EPOCH concurrently!
  2. 4 OS threads pushing & stealing 16,384 unique words via POOL-PUSH/POP-WORD-WITH-PACKET."
  (let* ((domain (make-scoped-protection-domain :max-readers 32))
         (stop-flag (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
         (err-box (list nil))
         (n-dyn 4)
         (n-slot 4)
         (iters 4000)
         (threads nil))
    ;; 4 threads hammering dynamic enter-epoch/leave-epoch with the SAME actor token (P0-6!)
    (dotimes (tid n-dyn)
      (let ((id tid))
        (push (sb-thread:make-thread
               (lambda ()
                 (handler-case
                     (dotimes (k iters)
                       (let ((actor (if (evenp id) :shared-actor :actor-b)))
                         (enter-epoch domain actor)
                         (when (zerop (logand k 7))
                           (enter-epoch domain actor)
                           (leave-epoch domain actor))
                         (leave-epoch domain actor)))
                   (error (e) (setf (car err-box) e)))))
              threads)))
    ;; 4 threads hammering persistent per-reader slots concurrently!
    (dotimes (tid n-slot)
      (let ((slot (acquire-epoch-slot domain tid)))
        (push (sb-thread:make-thread
               (lambda ()
                 (unwind-protect
                      (handler-case
                          (dotimes (k iters)
                            (enter-epoch-slot domain slot)
                            (leave-epoch-slot domain slot))
                        (error (e) (setf (car err-box) e)))
                   (release-epoch-slot domain slot))))
              threads)))
    ;; Collector thread advancing & awaiting epochs with real spin-wait concurrently!
    (let ((advances 0))
      (push (sb-thread:make-thread
             (lambda ()
               (handler-case
                   (loop while (zerop (aref stop-flag 0)) do
                     (advance-and-await-epoch domain :gc-thread :max-spins 200000)
                     (incf advances))
                 (error (e) (setf (car err-box) e)))))
            threads)
      ;; Wait for all reader threads (all except the collector thread at head of list)
      (dolist (th (rest threads))
        (sb-thread:join-thread th))
      (cas-u64-vector stop-flag 0 0 1)
      (sb-thread:join-thread (first threads))
      (check (null (car err-box)))
      (check (plusp advances))
      ;; Domain MUST be completely quiescent with zero zombie slots!
      (let ((final-e (advance-and-await-epoch domain :gc-final :max-spins 1000)))
        (check (plusp final-e))
        (check (epoch-quiescent-p domain final-e)))))
  ;; Multi-threaded per-worker work-packet-pool push + steal integrity test
  (let* ((nthreads 4)
         (per-thread 4096)
         (total (* nthreads per-thread))
         (pool (make-work-packet-pool :packet-count 1024 :packet-capacity 32))
         (coord (make-termination-coordinator pool))
         (seen (make-array total :element-type '(unsigned-byte 64) :initial-element 0))
         (err-box (list nil))
         (producers nil)
         (consumers nil))
    (dotimes (tid nthreads)
      (let ((id tid))
        (push (sb-thread:make-thread
               (lambda ()
                 (worker-enter coord)
                 (unwind-protect
                      (handler-case
                          (let ((pkt nil)
                                (base (* id per-thread)))
                            (dotimes (k per-thread)
                              (multiple-value-bind (p ok)
                                  (pool-push-word-with-packet pool pkt (+ base k))
                                (unless ok (error "unexpected pool overflow"))
                                (setf pkt p)))
                            (pool-flush-packet pool pkt))
                        (error (e) (setf (car err-box) e)))
                   (worker-leave coord))))
              producers)))
    (dolist (th producers) (sb-thread:join-thread th))
    (check (null (car err-box)))
    (dotimes (tid nthreads)
      (declare (ignorable tid))
      (push (sb-thread:make-thread
             (lambda ()
               (worker-enter coord)
               (unwind-protect
                    (handler-case
                        (let ((pkt nil))
                          (loop
                            (multiple-value-bind (w p ok)
                                (pool-pop-word-with-packet pool pkt)
                              (setf pkt p)
                              (unless ok (return))
                              (atomic-inc-u64 seen w)))
                          (pool-flush-packet pool pkt))
                      (error (e) (setf (car err-box) e)))
                 (worker-leave coord))))
            consumers))
    (dolist (th consumers) (sb-thread:join-thread th))
    (check (null (car err-box)))
    (check (work-terminated-p coord))
    (dotimes (i total)
      (check (= 1 (aref seen i))))))

(defun run ()
  (let ((*checks* 0))
    (test-genimmix-raw-va-metadata :flat)
    (test-genimmix-raw-va-metadata :paged-57bit)
    (test-genimmix-raw-va-metadata :high-half-64bit)
    (test-tier0-pte-dirty-barrier)
    (test-tlab-fastpath-and-refill)
    (test-cas-healing-and-satb)
    (test-scoped-protection-epochs-and-termination)
    (test-unstopped-fastpath-zero-spinlock)
    (test-satb-reservation-visitor-and-full-unwind)
    (test-barrier-cas-rollback-and-tlab-alignment)
    (test-epoch-slots-and-work-packet-overflow)
    #+sb-thread
    (test-mt-epoch-zombie-hammer-and-work-packets)
    (report "Clamsara 64-bit raw metadata, TLABs, tiered barriers, epochs, and work packets")))
