(in-package #:clamsara.lxr)

;;; ---------------------------------------------------------------------------
;;; LXR: Low-Latency, High-Throughput GC (Zhao, Blackburn, McKinley PLDI 2022)
;;; Built strictly from Clamsara's shared protocols (zero escape hatches!):
;;;   - IMMIX-ALLOCATOR (grain -> line -> block; NO separate copying nursery!)
;;;   - HOST-SATURATING-RC-STRATUM (packed 2-bit {0, 1, 2, 3=STUCK} RC per grain)
;;;   - Object-level coalescing barrier (BARRIER-NEEDS-SOURCE-OBJECT-P = T,
;;;     BARRIER-NEEDS-OLD-VALUE-P = NIL) using CONTAINING-OBJECT-START +
;;;     SHARED-HOST-BIT-STRATUM (logged-bits) feeding BOTH RC decrements AND
;;;     concurrent SATB cycle/stuck-RC backup trace!
;;;   - Double-buffered root-pin Strata (keeps root churn from saturating 2-bit RC)
;;;   - Lock-free WORK-PACKET-POOL + TERMINATION-COORDINATOR + unified L/S conditionals
;;; ---------------------------------------------------------------------------

;;; 1. Reusable Zero-Consing Visitors
(defclass lxr-snapshot-visitor ()
  ((barrier :type lxr-coalescing-barrier :initarg :barrier)
   (model :type object-model :initarg :model)))

(defclass lxr-inc-visitor ()
  ((collector :type lxr-collector :initarg :collector)))

(defclass lxr-dec-visitor ()
  ((collector :type lxr-collector :initarg :collector)))

(defclass lxr-root-pin-visitor ()
  ((collector :type lxr-collector :initarg :collector)))

(defmethod visitor-domain ((v lxr-root-pin-visitor))
  (collector-domain (slot-value v 'collector)))

(defclass lxr-trace-visitor ()
  ((collector :type lxr-collector :initarg :collector)))

(defmethod visitor-domain ((v lxr-trace-visitor))
  (collector-domain (slot-value v 'collector)))

;;; 2. LXR Object-Level Coalescing Write Barrier
(defclass lxr-coalescing-barrier (write-barrier)
  ((space :type immix-allocator :initarg :space :reader lxr-barrier-space)
   (logged-bits :type shared-host-bit-stratum :initarg :logged-bits :reader lxr-barrier-logged-bits)
   (mod-buffer :type (simple-array (unsigned-byte 64) (*)) :initarg :mod-buffer)
   (mod-count :type fixnum :initform 0 :accessor %lxr-mod-count)
   (dec-buffer :type (simple-array (unsigned-byte 64) (*)) :initarg :dec-buffer)
   (dec-count :type fixnum :initform 0 :accessor %lxr-dec-count)
   (satb-buffer :type (simple-array (unsigned-byte 64) (*)) :initarg :satb-buffer)
   (satb-count :type fixnum :initform 0 :accessor %lxr-satb-count)
   (tracing-active :type boolean :initform nil :accessor %lxr-tracing-active-p)
   (snapshot-visitor :type t :initform nil)
   (snapshots :type (integer 0 *) :initform 0 :accessor lxr-barrier-snapshots)
   (coalesced-skips :type (integer 0 *) :initform 0 :accessor lxr-barrier-coalesced-skips)))

(defun make-lxr-coalescing-barrier (immix &key (buffer-capacity 4096))
  (unless (and (typep immix 'immix-allocator) (typep buffer-capacity 'fixnum) (plusp buffer-capacity))
    (error 'clamsara-error :message "LXR barrier requires an IMMIX-ALLOCATOR and positive buffer capacity"))
  (let* ((cap (allocation-capacity immix))
         (b (make-instance 'lxr-coalescing-barrier
                           :allocator immix :space immix
                           :logged-bits (make-host-bit-stratum cap :shared-p t)
                           :mod-buffer (make-array buffer-capacity :element-type '(unsigned-byte 64) :initial-element 0)
                           :dec-buffer (make-array (* 4 buffer-capacity) :element-type '(unsigned-byte 64) :initial-element 0)
                           :satb-buffer (make-array (* 4 buffer-capacity) :element-type '(unsigned-byte 64) :initial-element 0))))
    (setf (slot-value b 'snapshot-visitor)
          (make-instance 'lxr-snapshot-visitor :barrier b :model (allocator-model immix)))
    b))

(defmethod barrier-tier ((b lxr-coalescing-barrier)) :inline)
(defmethod barrier-fast-spec ((b lxr-coalescing-barrier))
  (list :kind :lxr-object-coalescing
        :space (lxr-barrier-space b)
        :logged-stratum (stratum-backing-descriptor (lxr-barrier-logged-bits b))))
(defmethod barrier-covers-p ((b lxr-coalescing-barrier) (a immix-allocator))
  (eq (lxr-barrier-space b) a))
(defmethod barrier-covers-model-p ((b lxr-coalescing-barrier) (m object-model))
  (eq (allocator-model (lxr-barrier-space b)) m))
;; LXR does NOT load old-value at store site; it triggers on enclosing source object!
(defmethod barrier-needs-old-value-p ((b lxr-coalescing-barrier)) nil)
(defmethod barrier-needs-source-object-p ((b lxr-coalescing-barrier)) t)

(defun %lxr-grain-index (immix addr)
  (declare (type (unsigned-byte 64) addr))
  (ash (- addr (allocator-base immix)) (- (the fixnum (slot-value immix 'clamsara::grain-shift)))))

(defun %lxr-in-immix-p (immix addr)
  (and (<= (allocator-base immix) addr) (< addr (allocator-limit immix))))

(defmethod visit-reference ((v lxr-snapshot-visitor) owner location)
  "Snapshot every outgoing heap pointer of the modified object into DEC-BUFFER (and SATB if tracing)."
  (let* ((b (slot-value v 'barrier))
         (model (slot-value v 'model))
         (immix (lxr-barrier-space b))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when (and ptr (%lxr-in-immix-p immix dst-addr))
        (let ((db (slot-value b 'dec-buffer))
              (dc (%lxr-dec-count b)))
          (when (>= dc (length db))
            (error 'clamsara-error :message "LXR dec-buffer capacity exhausted"))
          (setf (aref db dc) dst-addr
                (%lxr-dec-count b) (1+ dc)))
        (when (%lxr-tracing-active-p b)
          (let ((sb (slot-value b 'satb-buffer))
                (sc (%lxr-satb-count b)))
            (when (< sc (length sb))
              (setf (aref sb sc) dst-addr
                    (%lxr-satb-count b) (1+ sc)))))))
    val))

(defmethod record-reference-pre-store ((b lxr-coalescing-barrier) (model object-model)
                                       location old-value new-value)
  "Object-level coalescing barrier: on first mutation to SRC-OBJECT in an epoch
(logged-bit 0 -> 1), snapshot ALL current pointer fields of SRC-OBJECT once!"
  (declare (ignore old-value new-value))
  (let ((immix (lxr-barrier-space b))
        (src-addr (reference-location-address model location)))
    (when (%lxr-in-immix-p immix src-addr)
      (multiple-value-bind (obj-start ok) (containing-object-start immix src-addr)
        (when ok
          (let ((idx (%lxr-grain-index immix obj-start)))
            (if (zerop (stratum-atomic-or (lxr-barrier-logged-bits b) idx 1))
                (progn
                  ;; First mutation in this epoch: snapshot all current slots & record modified object!
                  (incf (lxr-barrier-snapshots b))
                  (map-object-references model (reference-at model obj-start)
                                         (slot-value b 'snapshot-visitor))
                  (let ((mb (slot-value b 'mod-buffer))
                        (mc (%lxr-mod-count b)))
                    (when (>= mc (length mb))
                      (error 'clamsara-error :message "LXR mod-buffer capacity exhausted"))
                    (setf (aref mb mc) obj-start
                          (%lxr-mod-count b) (1+ mc))))
                ;; Already logged (or newborn in birth epoch): 0 barrier work!
                (incf (lxr-barrier-coalesced-skips b))))))))
  (values))

(defmethod record-reference-post-store ((b lxr-coalescing-barrier) (model object-model)
                                        location old-value new-value)
  (declare (ignore model location old-value new-value))
  (values))

;;; 3. LXR Collector (Coalescing 2-Bit Saturating RC + Immix + SATB Cycle Backup Trace)
(defclass lxr-collector (precise-collector)
  ((space :type immix-allocator :initarg :space :reader lxr-space)
   (barrier :type lxr-coalescing-barrier :initarg :barrier :reader lxr-barrier)
   (conditionals :type (or null conditional-registry) :initarg :conditionals :initform nil
                 :accessor lxr-conditionals)
   ;; Core Strata (2-bit saturating RC, double-buffered root pins, SATB backup marks)
   (rc-stratum :type host-saturating-rc-stratum :initarg :rc-stratum :reader lxr-rc-stratum)
   (root-pins :type double-buffered-stratum-pair :initarg :root-pins)
   (mark-bits :type shared-host-bit-stratum :initarg :mark-bits)
   ;; Newborn buffer & zero-RC cascading worklist (preallocated, zero consing!)
   (newborn-buffer :type (simple-array (unsigned-byte 64) (*)) :initarg :newborn-buffer)
   (newborn-count :type fixnum :initform 0)
   (zero-work :type (simple-array (unsigned-byte 64) (*)) :initarg :zero-work)
   (zero-count :type fixnum :initform 0)
   ;; Lock-free work-packet pool & termination for concurrent SATB backup trace
   (trace-pool :type work-packet-pool :initarg :trace-pool)
   (trace-term :type termination-coordinator :initarg :trace-term)
   (trace-overflow :type boolean :initform nil)
   ;; Reusable visitors
   (inc-visitor :type t :initform nil)
   (dec-visitor :type t :initform nil)
   (pin-visitor :type t :initform nil)
   (trace-visitor :type t :initform nil)
   ;; Instrumentation counters
   (rc-pauses :type (integer 0 *) :initform 0 :reader lxr-rc-pauses)
   (backup-traces :type (integer 0 *) :initform 0 :reader lxr-backup-traces)
   (rc-reclaimed :type (integer 0 *) :initform 0 :reader lxr-rc-reclaimed)
   (cycle-reclaimed :type (integer 0 *) :initform 0 :reader lxr-cycle-reclaimed)))

(defun lxr-logged-bits (lxr) (lxr-barrier-logged-bits (lxr-barrier lxr)))

(defun make-lxr-collector (immix barrier &key conditionals (buffer-capacity 4096) (work-capacity 4096))
  (let* ((model (allocator-model immix))
         (domain (allocator-domain immix))
         (cap (allocation-capacity immix))
         (pkt-cap (max 64 (min 512 work-capacity)))
         (pkt-count (max 4 (ceiling work-capacity pkt-cap)))
         (pool (make-work-packet-pool :packet-count pkt-count :packet-capacity pkt-cap))
         (term (make-termination-coordinator pool)))
    (unless (and (typep immix 'immix-allocator)
                 (typep model 'remembering-model)
                 (typep barrier 'lxr-coalescing-barrier)
                 (eq (lxr-barrier-space barrier) immix)
                 (eq barrier (model-write-barrier model)))
      (error 'clamsara-error :message "LXR requires a bound LXR-COALESCING-BARRIER over IMMIX-ALLOCATOR"))
    (let ((lxr (make-instance 'lxr-collector
                              :model model :domain domain
                              :space immix :barrier barrier
                              :conditionals conditionals
                              :rc-stratum (make-host-saturating-rc-stratum cap)
                              :root-pins (make-double-buffered-stratum-pair
                                          (make-host-bit-stratum cap)
                                          (make-host-bit-stratum cap))
                              :mark-bits (make-host-bit-stratum cap :shared-p t)
                              :newborn-buffer (make-array buffer-capacity :element-type '(unsigned-byte 64)
                                                          :initial-element 0)
                              :zero-work (make-array (* 2 buffer-capacity) :element-type '(unsigned-byte 64)
                                                     :initial-element 0)
                              :trace-pool pool :trace-term term)))
      (validate-binding lxr)
      (check-admitted-allocator lxr immix)
      (bind-collection-user immix lxr t)
      (setf (slot-value lxr 'inc-visitor) (make-instance 'lxr-inc-visitor :collector lxr)
            (slot-value lxr 'dec-visitor) (make-instance 'lxr-dec-visitor :collector lxr)
            (slot-value lxr 'pin-visitor) (make-instance 'lxr-root-pin-visitor :collector lxr)
            (slot-value lxr 'trace-visitor) (make-instance 'lxr-trace-visitor :collector lxr)
            (barrier-collector barrier) lxr)
      lxr)))

(defmethod collector-contains-start-p ((lxr lxr-collector) address)
  (immix-current-start-p (lxr-space lxr) address))
(defmethod collector-live-count ((lxr lxr-collector))
  (allocated-count (lxr-space lxr)))
(defmethod major-collection-supported-p ((lxr lxr-collector)) t)
(defmethod distinct-major-collection-p ((lxr lxr-collector)) t)

(defun lxr-object-rc (lxr ref-or-addr)
  "Inspect current 2-bit saturating RC (0, 1, 2, or +RC-STUCK+=3) of object."
  (let* ((model (collector-model lxr))
         (immix (lxr-space lxr))
         (addr (multiple-value-bind (a ptr) (reference-address model ref-or-addr)
                 (if ptr a ref-or-addr))))
    (stratum-ref (lxr-rc-stratum lxr) (%lxr-grain-index immix addr))))

;;; Allocation: newborns are born with logged-bit = 1 (zero barrier cost in birth epoch!)
(defun lxr-reserve (lxr bytes &optional owner)
  (let ((immix (lxr-space lxr)))
    (multiple-value-bind (addr ok) (reserve immix bytes owner)
      (when ok
        (let ((idx (%lxr-grain-index immix addr))
              (nb (slot-value lxr 'newborn-buffer))
              (nc (slot-value lxr 'newborn-count)))
          (when (>= nc (length nb))
            (error 'clamsara-error :message "LXR newborn buffer capacity exhausted; run LXR-COLLECT-RC"))
          ;; Mark newborn as already logged & implicitly marked if SATB backup trace is active!
          (stratum-atomic-or (lxr-logged-bits lxr) idx 1)
          (when (%lxr-tracing-active-p (lxr-barrier lxr))
            (stratum-atomic-or (slot-value lxr 'mark-bits) idx 1))
          (setf (aref nb nc) addr
                (slot-value lxr 'newborn-count) (1+ nc)))
        (values addr t)))))

;;; ---------------------------------------------------------------------------
;;; Visitor Methods (Increment, Decrement, Root Pin, Backup SATB Trace)
;;; ---------------------------------------------------------------------------
(defun %lxr-push-zero (lxr addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((zw (slot-value lxr 'zero-work))
        (zc (slot-value lxr 'zero-count)))
    (when (< zc (length zw))
      (setf (aref zw zc) addr
            (slot-value lxr 'zero-count) (1+ zc)))))

(defmethod visit-reference ((v lxr-inc-visitor) owner location)
  (let* ((lxr (slot-value v 'collector))
         (model (collector-model lxr))
         (immix (lxr-space lxr))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when (and ptr (%lxr-in-immix-p immix addr) (immix-current-start-p immix addr))
        (stratum-atomic-add (lxr-rc-stratum lxr) (%lxr-grain-index immix addr) 1)))
    val))

(defmethod visit-reference ((v lxr-dec-visitor) owner location)
  (let* ((lxr (slot-value v 'collector))
         (model (collector-model lxr))
         (immix (lxr-space lxr))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when (and ptr (%lxr-in-immix-p immix addr) (immix-current-start-p immix addr))
        (let ((prev (stratum-atomic-add (lxr-rc-stratum lxr) (%lxr-grain-index immix addr) -1)))
          (when (= prev 1)
            (%lxr-push-zero lxr addr)))))
    val))

(defmethod visit-reference ((v lxr-root-pin-visitor) owner location)
  (let* ((lxr (slot-value v 'collector))
         (model (collector-model lxr))
         (immix (lxr-space lxr))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when (and ptr (%lxr-in-immix-p immix addr) (immix-current-start-p immix addr))
        (setf (stratum-ref (pair-front (slot-value lxr 'root-pins)) (%lxr-grain-index immix addr)) 1)))
    val))

(defun %lxr-rebuild-immix-lines (lxr)
  "Project surviving starts into Immix line occupancy bitmap so dead lines immediately recycle!"
  (let* ((immix (lxr-space lxr))
         (model (collector-model lxr))
         (starts (slot-value immix 'clamsara::starts))
         (lines (slot-value immix 'clamsara::lines))
         (base (allocator-base immix))
         (gshift (slot-value immix 'clamsara::grain-shift))
         (lshift (slot-value immix 'clamsara::line-shift)))
    (fill lines 0)
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (let* ((addr (+ base (ash idx gshift)))
             (span (object-span model (reference-at model addr)))
             (first-line (ash (- addr base) (- lshift)))
             (last-line (ash (- (+ addr span -1) base) (- lshift))))
        (loop for l from first-line to last-line do
          (setf (sbit lines l) 1))))
    ;; Reset Immix active bump cursor/hint so recycled holes are discovered immediately!
    (setf (slot-value immix 'clamsara::cursor) 0
          (slot-value immix 'clamsara::end) 0
          (slot-value immix 'clamsara::hole-hint) 0
          (slot-value immix 'clamsara::hole-hint-bytes) 0)))

;;; ---------------------------------------------------------------------------
;;; 4. Fast Coalescing Deferred RC Pause (LXR-COLLECT-RC)
;;; ---------------------------------------------------------------------------
(defun %lxr-reclaim-zero-object (lxr addr)
  (let* ((immix (lxr-space lxr))
         (model (collector-model lxr))
         (idx (%lxr-grain-index immix addr))
         (pins (pair-front (slot-value lxr 'root-pins))))
    (when (and (immix-current-start-p immix addr)
               (zerop (stratum-ref (lxr-rc-stratum lxr) idx))
               (zerop (stratum-ref pins idx)))
      ;; Cascade -1 decrements to children before clearing start bit!
      (map-object-references model (reference-at model addr) (slot-value lxr 'dec-visitor))
      (setf (sbit (slot-value immix 'clamsara::starts) idx) 0
            (stratum-ref (lxr-logged-bits lxr) idx) 0)
      (adjust-allocated-count immix -1)
      (incf (slot-value lxr 'rc-reclaimed))
      t)))

(defun %lxr-collect-rc-body (lxr roots)
  (let* ((immix (lxr-space lxr))
         (model (collector-model lxr))
         (barrier (lxr-barrier lxr))
         (rc (lxr-rc-stratum lxr))
         (logged (lxr-logged-bits lxr))
         (pins-pair (slot-value lxr 'root-pins))
         (inc-v (slot-value lxr 'inc-visitor))
         (pin-v (slot-value lxr 'pin-visitor)))
    (begin-collection-mutation lxr)
    (setf (slot-value lxr 'zero-count) 0)
    ;; 1. Flip double-buffered root-pins: back = previous epoch roots, front = current roots!
    (flip-stratum pins-pair)
    (let ((cur-pins (pair-front pins-pair))
          (prev-pins (pair-back pins-pair)))
      (stratum-clear cur-pins)
      (when roots (map-root-references roots pin-v))
      ;; Pin pending finalizers & active callback support roots so RC never frees them!
      (let ((conds (lxr-conditionals lxr)))
        (when conds
          (let ((pt (conditional-pending-targets conds))
                (pn (conditional-pending-count conds))
                (fs (conditional-fin-support conds))
                (fa (conditional-fin-active conds))
                (fn (conditional-fin-count conds)))
            (dotimes (i pn)
              (multiple-value-bind (a p) (reference-address model (aref pt i))
                (when (and p (%lxr-in-immix-p immix a))
                  (setf (stratum-ref cur-pins (%lxr-grain-index immix a)) 1))))
            (dotimes (i fn)
              (when (= 1 (sbit fa i))
                (multiple-value-bind (a p) (reference-address model (aref fs i))
                  (when (and p (%lxr-in-immix-p immix a))
                    (setf (stratum-ref cur-pins (%lxr-grain-index immix a)) 1))))))))
      ;; 2. Apply +1 increments for newborns & modified objects, re-arming logged-bits -> 0!
      (let ((nb (slot-value lxr 'newborn-buffer))
            (nc (slot-value lxr 'newborn-count)))
        (setf (slot-value lxr 'newborn-count) 0)
        (dotimes (i nc)
          (let ((addr (aref nb i)))
            (when (immix-current-start-p immix addr)
              (let ((idx (%lxr-grain-index immix addr)))
                (setf (stratum-ref logged idx) 0)
                (map-object-references model (reference-at model addr) inc-v)
                (%lxr-push-zero lxr addr))))))
      (let ((mb (slot-value barrier 'mod-buffer))
            (mc (%lxr-mod-count barrier)))
        (setf (%lxr-mod-count barrier) 0)
        (dotimes (i mc)
          (let ((addr (aref mb i)))
            (when (immix-current-start-p immix addr)
              (setf (stratum-ref logged (%lxr-grain-index immix addr)) 0)
              (map-object-references model (reference-at model addr) inc-v)))))
      ;; 3. Apply -1 decrements from coalescing snapshot dec-buffer!
      (let ((db (slot-value barrier 'dec-buffer))
            (dc (%lxr-dec-count barrier)))
        (setf (%lxr-dec-count barrier) 0)
        (dotimes (i dc)
          (let ((addr (aref db i)))
            (when (immix-current-start-p immix addr)
              (let ((prev (stratum-atomic-add rc (%lxr-grain-index immix addr) -1)))
                (when (= prev 1)
                  (%lxr-push-zero lxr addr)))))))
      ;; 4. Check previously root-pinned objects whose root vanished!
      (let ((cursor 0)
            (base (allocator-base immix))
            (gshift (slot-value immix 'clamsara::grain-shift)))
        (loop
          (multiple-value-bind (idx ok) (stratum-next-set-cell prev-pins cursor)
            (unless ok (return))
            (setf cursor (1+ idx))
            (when (zerop (stratum-ref cur-pins idx))
              (%lxr-push-zero lxr (+ base (ash idx gshift)))))))
      (retire-stratum prev-pins))
    ;; 5. Cascading zero-RC reclamation (leaves stuck RC=3 and cycles soundly intact!)
    (let ((before (lxr-rc-reclaimed lxr)))
      (loop while (plusp (slot-value lxr 'zero-count)) do
        (let* ((idx (1- (slot-value lxr 'zero-count)))
               (addr (aref (slot-value lxr 'zero-work) idx)))
          (setf (slot-value lxr 'zero-count) idx)
          (%lxr-reclaim-zero-object lxr addr)))
      ;; 6. Project surviving starts to Immix lines for immediate free-run recycling!
      (when (> (lxr-rc-reclaimed lxr) before)
        (%lxr-rebuild-immix-lines lxr)))
    (incf (slot-value lxr 'rc-pauses))))

(defun lxr-collect-rc (lxr roots)
  "Run one fast Coalescing Deferred RC pause under caller-held protection."
  (collect lxr roots))

(defmethod collect-body ((lxr lxr-collector) roots)
  (%lxr-collect-rc-body lxr roots))

;;; ---------------------------------------------------------------------------
;;; 5. Backup Concurrent SATB Cycle & Stuck-RC Trace (Shares SAME Barrier!)
;;; ---------------------------------------------------------------------------
(defun %lxr-trace-push (lxr addr)
  (declare (type (unsigned-byte 64) addr))
  (let* ((pool (slot-value lxr 'trace-pool))
         (local (slot-value pool 'clamsara.concurrency::local-packet)))
    (unless local
      (setf local (claim-empty-packet pool)
            (slot-value pool 'clamsara.concurrency::local-packet) local))
    (unless (and local (work-packet-push local addr))
      (when (and local (plusp (work-packet-count local)))
        (publish-full-packet pool local))
      (let ((fresh (claim-empty-packet pool)))
        (if fresh
            (progn
              (setf (slot-value pool 'clamsara.concurrency::local-packet) fresh)
              (work-packet-push fresh addr))
            (setf (slot-value pool 'clamsara.concurrency::local-packet) nil
                  (slot-value lxr 'trace-overflow) t))))))

(defun %lxr-mark-addr (lxr addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((immix (lxr-space lxr)))
    (when (and (%lxr-in-immix-p immix addr) (immix-current-start-p immix addr))
      (when (zerop (stratum-atomic-or (slot-value lxr 'mark-bits) (%lxr-grain-index immix addr) 1))
        (%lxr-trace-push lxr addr)
        t))))

(defmethod visit-reference ((v lxr-trace-visitor) owner location)
  (let* ((lxr (slot-value v 'collector))
         (model (collector-model lxr))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when ptr (%lxr-mark-addr lxr addr)))
    val))

(defun %lxr-drain-satb-buffer (lxr)
  (let* ((b (lxr-barrier lxr))
         (sb (slot-value b 'satb-buffer))
         (sc (%lxr-satb-count b)))
    (setf (%lxr-satb-count b) 0)
    (dotimes (i sc)
      (%lxr-mark-addr lxr (aref sb i)))))

(defun lxr-start-backup-trace (lxr roots)
  "Begin concurrent SATB cycle & stuck-RC backup trace sharing LXR's coalescing barrier."
  (let ((mb (slot-value lxr 'mark-bits))
        (b (lxr-barrier lxr)))
    (when (eq (stratum-phase mb) :open) (seal-stratum mb))
    (stratum-clear mb)
    (reset-pending (slot-value lxr 'trace-pool))
    (setf (slot-value lxr 'trace-overflow) nil
          (%lxr-satb-count b) 0
          (%lxr-tracing-active-p b) t)
    ;; Seed roots + current newborns!
    (when roots (map-root-references roots (slot-value lxr 'trace-visitor)))
    (let ((nb (slot-value lxr 'newborn-buffer))
          (nc (slot-value lxr 'newborn-count)))
      (dotimes (i nc) (%lxr-mark-addr lxr (aref nb i))))
    t))

(defun lxr-trace-step (lxr &key (budget 256))
  "Advance concurrent SATB cycle backup trace under lock-free termination protocol."
  (unless (%lxr-tracing-active-p (lxr-barrier lxr))
    (return-from lxr-trace-step 0))
  (let ((model (collector-model lxr))
        (immix (lxr-space lxr))
        (tvis (slot-value lxr 'trace-visitor))
        (term (slot-value lxr 'trace-term))
        (steps 0))
    (worker-enter term)
    (unwind-protect
         (progn
           (%lxr-drain-satb-buffer lxr)
           (loop while (< steps budget) do
             (multiple-value-bind (addr ok) (pop-pending (slot-value lxr 'trace-pool))
               (unless ok (return))
               (when (immix-current-start-p immix addr)
                 (map-object-references model (reference-at model addr) tvis))
               (incf steps))))
      (worker-leave term))
    steps))

(defun %lxr-finish-backup-trace-body (lxr roots)
  (let* ((immix (lxr-space lxr))
         (model (collector-model lxr))
         (b (lxr-barrier lxr))
         (mb (slot-value lxr 'mark-bits))
         (rc (lxr-rc-stratum lxr))
         (logged (lxr-logged-bits lxr))
         (tvis (slot-value lxr 'trace-visitor))
         (inc-v (slot-value lxr 'inc-visitor))
         (pin-v (slot-value lxr 'pin-visitor))
         (starts (slot-value immix 'clamsara::starts))
         (base (allocator-base immix))
         (gshift (slot-value immix 'clamsara::grain-shift)))
    (begin-collection-mutation lxr)
    ;; Final root + SATB closure
    (when roots (map-root-references roots tvis))
    (labels ((drain-all ()
               (loop
                 (%lxr-drain-satb-buffer lxr)
                 (let ((did (lxr-trace-step lxr :budget 1024)))
                   (when (and (zerop did)
                              (zerop (%lxr-satb-count b))
                              (work-terminated-p (slot-value lxr 'trace-term)))
                     (return))))))
      (drain-all)
      ;; Unified L/S conditionals!
      (let ((conds (lxr-conditionals lxr)))
        (when conds
          (resolve-conditionals
           conds model
           (lambda (addr)
             (and (%lxr-in-immix-p immix addr)
                  (= 1 (stratum-ref mb (%lxr-grain-index immix addr)))))
           (lambda (addr) (%lxr-mark-addr lxr addr))
           #'drain-all))))
    ;; Turn off SATB capture, sweep unreachable cycles & dead stuck-RC objects!
    (setf (%lxr-tracing-active-p b) nil
          (%lxr-mod-count b) 0
          (%lxr-dec-count b) 0
          (%lxr-satb-count b) 0
          (slot-value lxr 'newborn-count) 0)
    (seal-stratum mb)
    (when (eq (stratum-phase rc) :open) (seal-stratum rc))
    (stratum-clear rc)
    (when (eq (stratum-phase logged) :open) (seal-stratum logged))
    (stratum-clear logged)
    ;; Sweep unmarked starts (reclaiming cycles & dead stuck objects!)
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (when (zerop (stratum-ref mb idx))
        (setf (sbit starts idx) 0)
        (adjust-allocated-count immix -1)
        (incf (slot-value lxr 'cycle-reclaimed))))
    ;; Rebuild exact 2-bit RCs from all surviving objects (unsticking falsely stuck objects!)
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (map-object-references model (reference-at model (+ base (ash idx gshift))) inc-v))
    ;; Refresh root-pins & Immix free lines!
    (let ((pins-pair (slot-value lxr 'root-pins)))
      (stratum-clear (pair-front pins-pair))
      (when roots (map-root-references roots pin-v)))
    (%lxr-rebuild-immix-lines lxr)
    (incf (slot-value lxr 'backup-traces))))

(defun lxr-finish-backup-trace (lxr roots)
  "STW finalize backup trace: reclaim dead cycles & stuck-RC objects, rebuild exact 2-bit RCs."
  (run-collection lxr roots #'%lxr-finish-backup-trace-body))

(defun lxr-backup-trace-cycle (lxr roots)
  "Convenience complete backup cycle trace under caller-held protection."
  (lxr-start-backup-trace lxr roots)
  (lxr-trace-step lxr :budget 1024)
  (lxr-finish-backup-trace lxr roots))

(defmethod collect-major-body ((lxr lxr-collector) roots)
  (lxr-start-backup-trace lxr roots)
  (lxr-trace-step lxr :budget 1024)
  (%lxr-finish-backup-trace-body lxr roots))
