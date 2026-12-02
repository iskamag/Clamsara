(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Preallocated Zero-Consing Conditional Liveness Registry:
;;;   1. Weak Cells (clear to NIL-WORD when target dies; repair on evacuation)
;;;   2. Ephemerons (Hayes 1997 exact fixed-point: mark VAL iff KEY is live)
;;;   3. Finalizers (one-shot resurrection + pending queue, zero host allocation)
;;; ---------------------------------------------------------------------------

(defclass conditional-registry ()
  ((nil-word :type (unsigned-byte 64) :initarg :nil-word :reader conditional-nil-word)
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
   ;; Finalizers (target + 64-bit handler tag) & resurrected pending queue
   (fin-targets :type (simple-array (unsigned-byte 64) (*)) :initarg :fin-targets
                :reader conditional-fin-targets)
   (fin-tags :type (simple-array (unsigned-byte 64) (*)) :initarg :fin-tags
             :reader conditional-fin-tags)
   (fin-active :type simple-bit-vector :initarg :fin-active
               :reader conditional-fin-active)
   (fin-count :type fixnum :initform 0 :accessor conditional-fin-count)
   (pending-targets :type (simple-array (unsigned-byte 64) (*)) :initarg :pending-targets
                    :reader conditional-pending-targets)
   (pending-tags :type (simple-array (unsigned-byte 64) (*)) :initarg :pending-tags
                 :reader conditional-pending-tags)
   (pending-count :type fixnum :initform 0 :accessor conditional-pending-count)))

(defun make-conditional-registry (&key (nil-word 2) (max-weak 256) (max-ephemerons 256)
                                       (max-finalizers 256))
  "Create a preallocated, zero-consing registry for weak cells, ephemerons, and finalizers."
  (unless (and (typep max-weak 'fixnum) (plusp max-weak)
               (typep max-ephemerons 'fixnum) (plusp max-ephemerons)
               (typep max-finalizers 'fixnum) (plusp max-finalizers))
    (error 'clamsara-error :message "Conditional registry capacities must be positive fixnums"))
  (make-instance 'conditional-registry
                 :nil-word nil-word
                 :weak-targets (make-array max-weak :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :weak-active (make-array max-weak :element-type 'bit :initial-element 0)
                 :eph-keys (make-array max-ephemerons :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :eph-vals (make-array max-ephemerons :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :eph-active (make-array max-ephemerons :element-type 'bit :initial-element 0)
                 :fin-targets (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :fin-tags (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element 0)
                 :fin-active (make-array max-finalizers :element-type 'bit :initial-element 0)
                 :pending-targets (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element nil-word)
                 :pending-tags (make-array max-finalizers :element-type '(unsigned-byte 64) :initial-element 0)))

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

(defun register-finalizer (reg target-word tag)
  (declare (type (unsigned-byte 64) target-word tag))
  (let ((targets (conditional-fin-targets reg))
        (tags (conditional-fin-tags reg))
        (active (conditional-fin-active reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) targets tags) (type simple-bit-vector active))
    (let ((slot (position 0 active)))
      (unless slot
        (error 'clamsara-error :message "Finalizer registry capacity exhausted"))
      (setf (aref targets slot) target-word
            (aref tags slot) tag
            (sbit active slot) 1)
      (when (>= slot (conditional-fin-count reg))
        (setf (conditional-fin-count reg) (1+ slot)))
      slot)))

(defun pending-finalizer-count (reg)
  (conditional-pending-count reg))

(defun queue-pending-finalizer (reg target-word tag)
  (declare (type (unsigned-byte 64) target-word tag))
  (let ((pt (conditional-pending-targets reg))
        (pg (conditional-pending-tags reg))
        (n (conditional-pending-count reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) pt pg) (type fixnum n))
    (unless (< n (length pt))
      (error 'clamsara-error :message "Pending finalizer queue capacity exhausted"))
    (setf (aref pt n) target-word
          (aref pg n) tag
          (conditional-pending-count reg) (1+ n))
    n))

(defun pop-pending-finalizer (reg)
  (let ((n (conditional-pending-count reg)))
    (declare (type fixnum n))
    (if (plusp n)
        (let ((idx (1- n))
              (pt (conditional-pending-targets reg))
              (pg (conditional-pending-tags reg)))
          (declare (type fixnum idx) (type (simple-array (unsigned-byte 64) (*)) pt pg))
          (let ((target (aref pt idx))
                (tag (aref pg idx)))
            (setf (aref pt idx) (conditional-nil-word reg)
                  (aref pg idx) 0
                  (conditional-pending-count reg) idx)
            (values target tag t)))
        (values (conditional-nil-word reg) 0 nil))))

(defun %conditional-repair-word (model word)
  (declare (type (unsigned-byte 64) word))
  (multiple-value-bind (addr ptr) (reference-address model word)
    (declare (ignore addr))
    (if ptr
        (multiple-value-bind (target fwd) (forwarded-address model word)
          (if fwd (rebuild-reference model word target) word))
        word)))

(defun conditionals-repair-forwarded (reg model)
  "Update all live weak cells, ephemeron keys/values, finalizers, and pending finalizers
whose targets were forwarded during an evacuation or compaction pause."
  (let ((wt (conditional-weak-targets reg))
        (wa (conditional-weak-active reg))
        (wn (conditional-weak-count reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) wt) (type simple-bit-vector wa) (type fixnum wn))
    (dotimes (i wn)
      (when (= 1 (sbit wa i))
        (setf (aref wt i) (%conditional-repair-word model (aref wt i))))))
  (let ((ek (conditional-eph-keys reg))
        (ev (conditional-eph-vals reg))
        (ea (conditional-eph-active reg))
        (en (conditional-eph-count reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) ek ev) (type simple-bit-vector ea) (type fixnum en))
    (dotimes (i en)
      (when (= 1 (sbit ea i))
        (setf (aref ek i) (%conditional-repair-word model (aref ek i))
              (aref ev i) (%conditional-repair-word model (aref ev i))))))
  (let ((ft (conditional-fin-targets reg))
        (fa (conditional-fin-active reg))
        (fn (conditional-fin-count reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) ft) (type simple-bit-vector fa) (type fixnum fn))
    (dotimes (i fn)
      (when (= 1 (sbit fa i))
        (setf (aref ft i) (%conditional-repair-word model (aref ft i))))))
  (let ((pt (conditional-pending-targets reg))
        (pn (conditional-pending-count reg)))
    (declare (type (simple-array (unsigned-byte 64) (*)) pt) (type fixnum pn))
    (dotimes (i pn)
      (setf (aref pt i) (%conditional-repair-word model (aref pt i)))))
  (values))
