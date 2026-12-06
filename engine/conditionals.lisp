(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Preallocated Zero-Consing Conditional Liveness Registry (Concept 5):
;;;   1. Weak Cells (explicit :WEAK-BEFORE-FINALIZER [L] vs :WEAK-AFTER-FINALIZER [S])
;;;   2. Ephemerons (Hayes 1997 exact least fixed-point: mark VAL iff KEY is live)
;;;   3. Finalizers (one-shot resurrection + callback support-root ownership + pending queue)
;;;   4. Implements REFERENCE-PARTICIPANT for uniform integration across all collectors!
;;; ---------------------------------------------------------------------------

(defclass conditional-registry (reference-participant)
  ((nil-word :type (unsigned-byte 64) :initarg :nil-word :reader conditional-nil-word)
   (weak-policy :type (member :weak-before-finalizer :weak-after-finalizer)
                :initarg :weak-policy :initform :weak-before-finalizer
                :accessor conditional-weak-policy)
   ;; Weak cells
   (weak-targets :type (simple-array (unsigned-byte 64) (*)) :initarg :weak-targets
                 :reader conditional-weak-targets)
   (weak-active :type simple-bit-vector :initarg :weak-active
                :reader conditional-weak-active)
   (weak-count :type fixnum :initform 0 :accessor conditional-weak-count)
   ;; Ephemerons (key -> value)
   (eph-keys :type (simple-array (unsigned-byte 64) (*)) :initarg :eph-keys
             :reader conditional-eph-keys)
   (eph-vals :type (simple-array (unsigned-byte 64) (*)) :initarg :eph-vals
             :reader conditional-eph-vals)
   (eph-active :type simple-bit-vector :initarg :eph-active
               :reader conditional-eph-active)
   (eph-count :type fixnum :initform 0 :accessor conditional-eph-count)
   ;; Finalizers (target + 64-bit handler tag + optional callback support root)
   (fin-targets :type (simple-array (unsigned-byte 64) (*)) :initarg :fin-targets
                :reader conditional-fin-targets)
   (fin-tags :type (simple-array (unsigned-byte 64) (*)) :initarg :fin-tags
             :reader conditional-fin-tags)
   (fin-support :type (simple-array (unsigned-byte 64) (*)) :initarg :fin-support
                :reader conditional-fin-support)
   (fin-active :type simple-bit-vector :initarg :fin-active
               :reader conditional-fin-active)
   (fin-count :type fixnum :initform 0 :accessor conditional-fin-count)
   (pending-targets :type (simple-array (unsigned-byte 64) (*)) :initarg :pending-targets
                    :reader conditional-pending-targets)
   (pending-tags :type (simple-array (unsigned-byte 64) (*)) :initarg :pending-tags
                 :reader conditional-pending-tags)
   (pending-support :type (simple-array (unsigned-byte 64) (*)) :initarg :pending-support
                    :reader conditional-pending-support)
   (pending-count :type fixnum :initform 0 :accessor conditional-pending-count)))

(defun make-conditional-registry (&key (nil-word 2) (max-weak 256) (max-ephemerons 256)
                                       (max-finalizers 256)
                                       (weak-policy :weak-before-finalizer))
  "Create a preallocated, zero-consing registry for weak cells, ephemerons, and finalizers."
  (unless (and (typep max-weak 'fixnum) (plusp max-weak)
               (typep max-ephemerons 'fixnum) (plusp max-ephemerons)
               (typep max-finalizers 'fixnum) (plusp max-finalizers)
               (member weak-policy '(:weak-before-finalizer :weak-after-finalizer)))
    (error 'clamsara-error :message "Invalid conditional registry capacities or weak policy"))
  (make-instance 'conditional-registry
                 :nil-word nil-word
                 :weak-policy weak-policy
                 :weak-targets (make-array max-weak :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :weak-active (make-array max-weak :element-type 'bit :initial-element 0)
                 :eph-keys (make-array max-ephemerons :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :eph-vals (make-array max-ephemerons :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :eph-active (make-array max-ephemerons :element-type 'bit :initial-element 0)
                 :fin-targets (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :fin-tags (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element 0)
                 :fin-support (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :fin-active (make-array max-finalizers :element-type 'bit :initial-element 0)
                 :pending-targets (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :pending-tags (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element 0)
                 :pending-support (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element nil-word)))

(defun register-weak-cell (reg target-word)
  (declare (type (unsigned-byte 64) target-word))
  (let ((targets (conditional-weak-targets reg))
        (active (conditional-weak-active reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) targets) (type simple-bit-vector active))
    (let ((slot (position 0 active)))
      (unless slot
        (error 'clamsara-error :message "Weak cell registry capacity exhausted"))
      (setf (aref targets slot) target-word
            (sbit active slot) 1)
      (when (>= slot (conditional-weak-count reg))
        (setf (conditional-weak-count reg) (1+ slot)))
      slot)))

(defun weak-cell-value (reg id)
  (declare (type fixnum id))
  (if (= 1 (sbit (conditional-weak-active reg) id))
      (aref (conditional-weak-targets reg) id)
      (conditional-nil-word reg)))

(defun unregister-weak-cell (reg id)
  (declare (type fixnum id))
  (setf (sbit (conditional-weak-active reg) id) 0
        (aref (conditional-weak-targets reg) id) (conditional-nil-word reg))
  (values))

(defun register-ephemeron (reg key-word val-word)
  (declare (type (unsigned-byte 64) key-word val-word))
  (let ((keys (conditional-eph-keys reg))
        (vals (conditional-eph-vals reg))
        (active (conditional-eph-active reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) keys vals) (type simple-bit-vector active))
    (let ((slot (position 0 active)))
      (unless slot
        (error 'clamsara-error :message "Ephemeron registry capacity exhausted"))
      (setf (aref keys slot) key-word
            (aref vals slot) val-word
            (sbit active slot) 1)
      (when (>= slot (conditional-eph-count reg))
        (setf (conditional-eph-count reg) (1+ slot)))
      slot)))

(defun ephemeron-entry (reg id)
  (declare (type fixnum id))
  (if (= 1 (sbit (conditional-eph-active reg) id))
      (values (aref (conditional-eph-keys reg) id)
              (aref (conditional-eph-vals reg) id)
              t)
      (let ((nw (conditional-nil-word reg)))
        (values nw nw nil))))

(defun unregister-ephemeron (reg id)
  (declare (type fixnum id))
  (let ((nw (conditional-nil-word reg)))
    (setf (sbit (conditional-eph-active reg) id) 0
          (aref (conditional-eph-keys reg) id) nw
          (aref (conditional-eph-vals reg) id) nw))
  (values))

(defun register-finalizer (reg target-word tag &optional support-root-word)
  (declare (type (unsigned-byte 64) target-word tag))
  (let ((targets (conditional-fin-targets reg))
        (tags (conditional-fin-tags reg))
        (support (conditional-fin-support reg))
        (active (conditional-fin-active reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) targets tags support)
             (type simple-bit-vector active))
    (let ((slot (position 0 active)))
      (unless slot
        (error 'clamsara-error :message "Finalizer registry capacity exhausted"))
      (setf (aref targets slot) target-word
            (aref tags slot) tag
            (aref support slot) (or support-root-word (conditional-nil-word reg))
            (sbit active slot) 1)
      (when (>= slot (conditional-fin-count reg))
        (setf (conditional-fin-count reg) (1+ slot)))
      slot)))

(defun pending-finalizer-count (reg)
  (conditional-pending-count reg))

(defun queue-pending-finalizer (reg target-word tag &optional support-word)
  (declare (type (unsigned-byte 64) target-word tag))
  (let ((pt (conditional-pending-targets reg))
        (pg (conditional-pending-tags reg))
        (ps (conditional-pending-support reg))
        (n (conditional-pending-count reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) pt pg ps) (type fixnum n))
    (unless (< n (length pt))
      (error 'clamsara-error :message "Pending finalizer queue capacity exhausted"))
    (setf (aref pt n) target-word
          (aref pg n) tag
          (aref ps n) (or support-word (conditional-nil-word reg))
          (conditional-pending-count reg) (1+ n))
    n))

(defun pop-pending-finalizer (reg)
  (let ((n (conditional-pending-count reg)))
    (declare (type fixnum n))
    (if (plusp n)
        (let ((idx (1- n))
              (pt (conditional-pending-targets reg))
              (pg (conditional-pending-tags reg))
              (ps (conditional-pending-support reg)))
          (declare (type fixnum idx) (type (simple-array (unsigned-byte 64) (*)) pt pg ps))
          (let ((target (aref pt idx))
                (tag (aref pg idx))
                (support (aref ps idx)))
            (setf (aref pt idx) (conditional-nil-word reg)
                  (aref pg idx) 0
                  (aref ps idx) (conditional-nil-word reg)
                  (conditional-pending-count reg) idx)
            (values target tag t support)))
        (values (conditional-nil-word reg) 0 nil (conditional-nil-word reg)))))

;;; ---------------------------------------------------------------------------
;;; Stratified Conditional Resolution (Hayes Ephemerons + L vs S Weak/Finalizer)
;;; ---------------------------------------------------------------------------
(defun %clear-dead-weaks (reg model live-p-fn)
  (let ((wt (conditional-weak-targets reg))
        (wa (conditional-weak-active reg))
        (wn (conditional-weak-count reg))
        (nw (conditional-nil-word reg)))
    (dotimes (i wn)
      (when (= 1 (sbit wa i))
        (multiple-value-bind (addr ptr) (reference-address model (aref wt i))
          (when (and ptr (not (funcall live-p-fn addr)))
            (setf (sbit wa i) 0
                  (aref wt i) nw)))))))

(defun %ephemeron-fixed-point (reg model live-p-fn mark-fn drain-fn)
  (let ((ek (conditional-eph-keys reg))
        (ev (conditional-eph-vals reg))
        (ea (conditional-eph-active reg))
        (en (conditional-eph-count reg)))
    (loop
      (let ((progressed nil))
        (dotimes (i en)
          (when (= 1 (sbit ea i))
            (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
              (when (or (not kptr) (funcall live-p-fn kaddr))
                (multiple-value-bind (vaddr vptr) (reference-address model (aref ev i))
                  (when (and vptr (not (funcall live-p-fn vaddr)))
                    (funcall mark-fn vaddr)
                    (setf progressed t)))))))
        (unless progressed (return))
        (funcall drain-fn)))))

(defun resolve-conditionals (reg model live-p-fn mark-fn drain-fn)
  "Exact stratified conditional liveness resolution:
  1. Keep pending finalizer targets & active finalizer callback support roots live.
  2. Hayes ephemeron least fixed point -> logical liveness L.
  3. If :WEAK-BEFORE-FINALIZER, freeze & clear dead weak cells against L now!
  4. Discover dying finalizers, resurrect targets, re-run strong + ephemeron closure -> S.
  5. If :WEAK-AFTER-FINALIZER, clear dead weak cells against S; clear dead ephemerons."
  (let ((nw (conditional-nil-word reg)))
    ;; Pending finalizers (targets + callback support roots) & active callback support roots
    ;; are always strong roots until the pending finalizer is popped/consumed.
    (let ((pt (conditional-pending-targets reg))
          (ps (conditional-pending-support reg))
          (pn (conditional-pending-count reg)))
      (dotimes (i pn)
        (multiple-value-bind (addr ptr) (reference-address model (aref pt i))
          (when (and ptr (not (funcall live-p-fn addr)))
            (funcall mark-fn addr)))
        (multiple-value-bind (saddr sptr) (reference-address model (aref ps i))
          (when (and sptr (not (funcall live-p-fn saddr)))
            (funcall mark-fn saddr)))))
    (let ((fs (conditional-fin-support reg))
          (fa (conditional-fin-active reg))
          (fn (conditional-fin-count reg)))
      (dotimes (i fn)
        (when (= 1 (sbit fa i))
          (multiple-value-bind (addr ptr) (reference-address model (aref fs i))
            (when (and ptr (not (funcall live-p-fn addr)))
              (funcall mark-fn addr))))))
    (funcall drain-fn)
    ;; Phase A: Hayes ephemeron fixed point -> logical liveness L
    (%ephemeron-fixed-point reg model live-p-fn mark-fn drain-fn)
    ;; Policy :WEAK-BEFORE-FINALIZER freezes weak judgment against L
    (when (eq (conditional-weak-policy reg) :weak-before-finalizer)
      (%clear-dead-weaks reg model live-p-fn))
    ;; Phase B: Finalizer discovery & resurrection -> physical survivors S
    (let ((ft (conditional-fin-targets reg))
          (fg (conditional-fin-tags reg))
          (fs (conditional-fin-support reg))
          (fa (conditional-fin-active reg))
          (fn (conditional-fin-count reg))
          (resurrected nil))
      (dotimes (i fn)
        (when (= 1 (sbit fa i))
          (let ((tw (aref ft i))
                (sw (aref fs i)))
            (multiple-value-bind (addr ptr) (reference-address model tw)
              (when (and ptr (not (funcall live-p-fn addr)))
                (setf (sbit fa i) 0
                      (aref ft i) nw
                      (aref fs i) nw)
                (queue-pending-finalizer reg tw (aref fg i) sw)
                (funcall mark-fn addr)
                (setf resurrected t))))))
      (when resurrected
        (funcall drain-fn)
        (%ephemeron-fixed-point reg model live-p-fn mark-fn drain-fn)))
    ;; Policy :WEAK-AFTER-FINALIZER clears dead weaks against S
    (when (eq (conditional-weak-policy reg) :weak-after-finalizer)
      (%clear-dead-weaks reg model live-p-fn))
    ;; Clear dead ephemerons against S
    (let ((ek (conditional-eph-keys reg))
          (ev (conditional-eph-vals reg))
          (ea (conditional-eph-active reg))
          (en (conditional-eph-count reg)))
      (dotimes (i en)
        (when (= 1 (sbit ea i))
          (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
            (when (and kptr (not (funcall live-p-fn kaddr)))
              (setf (sbit ea i) 0
                    (aref ek i) nw
                    (aref ev i) nw)))))))
  (values))

(defun %conditional-repair-word (model word &optional forwarding)
  (declare (type (unsigned-byte 64) word))
  (multiple-value-bind (addr ptr) (reference-address model word)
    (declare (ignore addr))
    (if ptr
        (multiple-value-bind (target fwd)
            (if forwarding
                (forwarding-lookup forwarding word)
                (forwarded-address model word))
          (if fwd (rebuild-reference model word target) word))
        word)))

(defun conditionals-repair-forwarded (reg model &optional forwarding)
  "Update all live weak cells, ephemeron keys/values, finalizers, callback support roots,
and pending finalizers whose targets were forwarded (in-header or off-heap forwarding)."
  (let ((wt (conditional-weak-targets reg))
        (wa (conditional-weak-active reg))
        (wn (conditional-weak-count reg)))
    (dotimes (i wn)
      (when (= 1 (sbit wa i))
        (setf (aref wt i) (%conditional-repair-word model (aref wt i) forwarding)))))
  (let ((ek (conditional-eph-keys reg))
        (ev (conditional-eph-vals reg))
        (ea (conditional-eph-active reg))
        (en (conditional-eph-count reg)))
    (dotimes (i en)
      (when (= 1 (sbit ea i))
        (setf (aref ek i) (%conditional-repair-word model (aref ek i) forwarding)
              (aref ev i) (%conditional-repair-word model (aref ev i) forwarding)))))
  (let ((ft (conditional-fin-targets reg))
        (fs (conditional-fin-support reg))
        (fa (conditional-fin-active reg))
        (fn (conditional-fin-count reg)))
    (dotimes (i fn)
      (when (= 1 (sbit fa i))
        (setf (aref ft i) (%conditional-repair-word model (aref ft i) forwarding)
              (aref fs i) (%conditional-repair-word model (aref fs i) forwarding)))))
  (let ((pt (conditional-pending-targets reg))
        (ps (conditional-pending-support reg))
        (pn (conditional-pending-count reg)))
    (dotimes (i pn)
      (setf (aref pt i) (%conditional-repair-word model (aref pt i) forwarding)
            (aref ps i) (%conditional-repair-word model (aref ps i) forwarding))))
  (values))

;;; ---------------------------------------------------------------------------
;;; Zero-Consing Generic Collector Protocol for Stratified Conditional Resolution
;;; (Eliminates hot-path closures on Mezzano & Snowgrave-closed collectors!)
;;; ---------------------------------------------------------------------------
(defgeneric collector-word-live-p (collector address)
  (:documentation "Return true iff heap object at ADDRESS is currently marked live in COLLECTOR."))
(defgeneric collector-mark-word (collector address)
  (:documentation "Mark heap object at ADDRESS live in COLLECTOR (and enqueue for tracing if newly marked)."))
(defgeneric collector-drain-mark-work (collector)
  (:documentation "Drain all pending mark work in COLLECTOR until termination."))

(defun %clear-dead-weaks-for-collector (reg model collector)
  (let ((wt (conditional-weak-targets reg))
        (wa (conditional-weak-active reg))
        (wn (conditional-weak-count reg))
        (nw (conditional-nil-word reg)))
    (dotimes (i wn)
      (when (= 1 (sbit wa i))
        (multiple-value-bind (addr ptr) (reference-address model (aref wt i))
          (when (and ptr (not (collector-word-live-p collector addr)))
            (setf (sbit wa i) 0
                  (aref wt i) nw)))))))

(defun %ephemeron-fixed-point-for-collector (reg model collector)
  (let ((ek (conditional-eph-keys reg))
        (ev (conditional-eph-vals reg))
        (ea (conditional-eph-active reg))
        (en (conditional-eph-count reg)))
    (loop
      (let ((progressed nil))
        (dotimes (i en)
          (when (= 1 (sbit ea i))
            (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
              (when (or (not kptr) (collector-word-live-p collector kaddr))
                (multiple-value-bind (vaddr vptr) (reference-address model (aref ev i))
                  (when (and vptr (not (collector-word-live-p collector vaddr)))
                    (collector-mark-word collector vaddr)
                    (setf progressed t)))))))
        (unless progressed (return))
        (collector-drain-mark-work collector)))))

(defun resolve-conditionals-for-collector (reg collector)
  "Zero-allocation exact stratified conditional liveness resolution dispatched directly
on COLLECTOR (zero closures; identical L vs S semantics to RESOLVE-CONDITIONALS)."
  (let ((model (collector-model collector))
        (nw (conditional-nil-word reg)))
    (let ((pt (conditional-pending-targets reg))
          (ps (conditional-pending-support reg))
          (pn (conditional-pending-count reg)))
      (dotimes (i pn)
        (multiple-value-bind (addr ptr) (reference-address model (aref pt i))
          (when (and ptr (not (collector-word-live-p collector addr)))
            (collector-mark-word collector addr)))
        (multiple-value-bind (saddr sptr) (reference-address model (aref ps i))
          (when (and sptr (not (collector-word-live-p collector saddr)))
            (collector-mark-word collector saddr)))))
    (let ((fs (conditional-fin-support reg))
          (fa (conditional-fin-active reg))
          (fn (conditional-fin-count reg)))
      (dotimes (i fn)
        (when (= 1 (sbit fa i))
          (multiple-value-bind (addr ptr) (reference-address model (aref fs i))
            (when (and ptr (not (collector-word-live-p collector addr)))
              (collector-mark-word collector addr))))))
    (collector-drain-mark-work collector)
    ;; Phase A: Hayes ephemeron fixed point -> logical liveness L
    (%ephemeron-fixed-point-for-collector reg model collector)
    ;; Policy :WEAK-BEFORE-FINALIZER freezes weak judgment against L
    (when (eq (conditional-weak-policy reg) :weak-before-finalizer)
      (%clear-dead-weaks-for-collector reg model collector))
    ;; Phase B: Finalizer discovery & resurrection -> physical survivors S
    (let ((ft (conditional-fin-targets reg))
          (fg (conditional-fin-tags reg))
          (fs (conditional-fin-support reg))
          (fa (conditional-fin-active reg))
          (fn (conditional-fin-count reg))
          (resurrected nil))
      (dotimes (i fn)
        (when (= 1 (sbit fa i))
          (let ((tw (aref ft i))
                (sw (aref fs i)))
            (multiple-value-bind (addr ptr) (reference-address model tw)
              (when (and ptr (not (collector-word-live-p collector addr)))
                (setf (sbit fa i) 0
                      (aref ft i) nw
                      (aref fs i) nw)
                (queue-pending-finalizer reg tw (aref fg i) sw)
                (collector-mark-word collector addr)
                (setf resurrected t))))))
      (when resurrected
        (collector-drain-mark-work collector)
        (%ephemeron-fixed-point-for-collector reg model collector)))
    ;; Policy :WEAK-AFTER-FINALIZER clears dead weaks against S
    (when (eq (conditional-weak-policy reg) :weak-after-finalizer)
      (%clear-dead-weaks-for-collector reg model collector))
    ;; Clear dead ephemerons against S
    (let ((ek (conditional-eph-keys reg))
          (ev (conditional-eph-vals reg))
          (ea (conditional-eph-active reg))
          (en (conditional-eph-count reg)))
      (dotimes (i en)
        (when (= 1 (sbit ea i))
          (multiple-value-bind (kaddr kptr) (reference-address model (aref ek i))
            (when (and kptr (not (collector-word-live-p collector kaddr)))
              (setf (sbit ea i) 0
                    (aref ek i) nw
                    (aref ev i) nw)))))))
  (values))

;;; REFERENCE-PARTICIPANT methods on CONDITIONAL-REGISTRY
(defmethod participant-resolve-conditionals ((reg conditional-registry) collector live-p-fn mark-fn drain-fn)
  (if (and (null live-p-fn) (null mark-fn) (null drain-fn))
      (resolve-conditionals-for-collector reg collector)
      (resolve-conditionals reg (collector-model collector) live-p-fn mark-fn drain-fn)))

(defmethod participant-repair-forwarded ((reg conditional-registry) model forwarding)
  (conditionals-repair-forwarded reg model forwarding))

(defmethod participant-retire-dead ((reg conditional-registry) live-p-fn)
  "Clear active weak cells and ephemerons whose target/key word is no longer live."
  (let ((nw (conditional-nil-word reg))
        (wt (conditional-weak-targets reg))
        (wa (conditional-weak-active reg))
        (wn (conditional-weak-count reg))
        (ek (conditional-eph-keys reg))
        (ev (conditional-eph-vals reg))
        (ea (conditional-eph-active reg))
        (en (conditional-eph-count reg)))
    (dotimes (i wn)
      (when (and (= 1 (sbit wa i)) (not (funcall live-p-fn (aref wt i))))
        (setf (sbit wa i) 0 (aref wt i) nw)))
    (dotimes (i en)
      (when (and (= 1 (sbit ea i)) (not (funcall live-p-fn (aref ek i))))
        (setf (sbit ea i) 0 (aref ek i) nw (aref ev i) nw))))
  (values))
