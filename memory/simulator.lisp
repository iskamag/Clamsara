;;;; Sparse 57-bit emulated page table implementing all six VM/ring-0 capabilities.
(in-package #:clamsara.memory-sim)

;;; ---------------------------------------------------------------------------
;;; 2. SIMULATED-MEMORY-SPACE (sparse 57-bit page table + all 6 capabilities)
;;; ---------------------------------------------------------------------------
(defconstant +default-tlb-log-capacity+ 64)

(defclass sim-frame ()
  ((id :type (unsigned-byte 64) :initarg :id :initform 0 :reader sim-frame-id)
   (words :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader sim-frame-words)
   (refcount :type fixnum :initarg :refcount :initform 1 :accessor sim-frame-refcount)))

(defun make-sim-frame (id words)
  (make-instance 'sim-frame :id id :words words :refcount 1))

(defclass sim-pte ()
  ((frame :type (or null sim-frame) :initarg :frame :initform nil :accessor sim-pte-frame)
   (protection :type page-protection :initarg :protection :initform :none :accessor sim-pte-protection)
   (wired-p :type boolean :initarg :wired-p :initform nil :accessor sim-pte-wired-p)
   (dirty-p :type boolean :initarg :dirty-p :initform nil :accessor sim-pte-dirty-p)
   (accessed-p :type boolean :initarg :accessed-p :initform nil :accessor sim-pte-accessed-p)))

(defun make-sim-pte ()
  (make-instance 'sim-pte))

(defclass simulated-memory-space (atomic-memory
                                  paged-memory-capability
                                  page-protection-capability
                                  wired-memory-capability
                                  pte-access-bits-capability
                                  va-remap-capability
                                  tlb-shootdown-capability)
  ((page-size :type fixnum :initarg :page-size :reader page-size)
   (page-shift :type fixnum :initarg :page-shift :reader page-shift)
   (page-mask :type fixnum :initarg :page-mask)
   ;; Sparse page table: page-number (unsigned-byte 64) -> sim-pte (present iff VA reserved).
   ;; All accesses to PTES, frame refcounts, committed-pages, live-frames, and TLB state
   ;; are serialized by VM-LOCK via SPIN-LOCK-U64 / SPIN-UNLOCK-U64.
   (ptes :type hash-table :initform (make-hash-table :test 'eql))
   (next-frame-id :type (unsigned-byte 64) :initform 1)
   (live-frames :type fixnum :initform 0 :reader simulated-live-frame-count)
   (committed-pages :type fixnum :initform 0 :reader simulated-committed-page-count)
   (tlb-epoch :type (unsigned-byte 64) :initform 0 :reader tlb-epoch)
   ;; Preallocated bounded ring buffer for TLB shootdowns (0 consing on SHOOTDOWN-TLB).
   (tlb-log-capacity :type (and fixnum (integer 1 *)) :initarg :tlb-log-capacity
                     :initform +default-tlb-log-capacity+)
   (tlb-log-epochs :type (simple-array (unsigned-byte 64) (*)) :initarg :tlb-log-epochs
                   :initform (make-array +default-tlb-log-capacity+ :element-type '(unsigned-byte 64)
                                         :initial-element 0))
   (tlb-log-bases :type (simple-array (unsigned-byte 64) (*)) :initarg :tlb-log-bases
                  :initform (make-array +default-tlb-log-capacity+ :element-type '(unsigned-byte 64)
                                        :initial-element 0))
   (tlb-log-bytes :type (simple-array (unsigned-byte 64) (*)) :initarg :tlb-log-bytes
                  :initform (make-array +default-tlb-log-capacity+ :element-type '(unsigned-byte 64)
                                        :initial-element 0))
   (tlb-log-scopes :type simple-vector :initarg :tlb-log-scopes
                   :initform (make-array +default-tlb-log-capacity+ :initial-element nil))
   (tlb-log-head :type fixnum :initform 0)
   (tlb-log-count :type fixnum :initform 0)
   (vm-lock :type (simple-array (unsigned-byte 64) (1))
            :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))))

(declaim (inline %sim-vm-lock %sim-vm-unlock))
(defun %sim-vm-lock (space)
  (spin-lock-u64 (the (simple-array (unsigned-byte 64) (1)) (slot-value space 'vm-lock)) 0))

(defun %sim-vm-unlock (space)
  (spin-unlock-u64 (the (simple-array (unsigned-byte 64) (1)) (slot-value space 'vm-lock)) 0))

(defun make-simulated-memory-space (&key (page-size 4096) (tlb-log-capacity +default-tlb-log-capacity+))
  (unless (and (power-of-two-p page-size) (>= page-size 64))
    (error 'memory-contract-error :space nil :message "Page size must be a power of two >= 64"))
  (unless (and (typep tlb-log-capacity 'fixnum) (plusp tlb-log-capacity))
    (error 'memory-contract-error :space nil :message "TLB log capacity must be a positive fixnum"))
  (make-instance 'simulated-memory-space
                 :page-size page-size
                 :page-shift (1- (integer-length page-size))
                 :page-mask (1- page-size)
                 :tlb-log-capacity tlb-log-capacity
                 :tlb-log-epochs (make-array tlb-log-capacity :element-type '(unsigned-byte 64)
                                             :initial-element 0)
                 :tlb-log-bases (make-array tlb-log-capacity :element-type '(unsigned-byte 64)
                                            :initial-element 0)
                 :tlb-log-bytes (make-array tlb-log-capacity :element-type '(unsigned-byte 64)
                                            :initial-element 0)
                 :tlb-log-scopes (make-array tlb-log-capacity :initial-element nil)))

(defun simulated-tlb-shootdown-log (space)
  "Cold inspection snapshot of the bounded TLB shootdown ring buffer (newest first)."
  (%sim-vm-lock space)
  (unwind-protect
       (let* ((cap (slot-value space 'tlb-log-capacity))
              (head (slot-value space 'tlb-log-head))
              (count (slot-value space 'tlb-log-count))
              (epochs (slot-value space 'tlb-log-epochs))
              (bases (slot-value space 'tlb-log-bases))
              (bytes (slot-value space 'tlb-log-bytes))
              (scopes (slot-value space 'tlb-log-scopes))
              (result nil))
         (declare (type fixnum cap head count)
                  (type (simple-array (unsigned-byte 64) (*)) epochs bases bytes)
                  (type simple-vector scopes))
         (let ((oldest (mod (- head count) cap)))
           (declare (type fixnum oldest))
           (dotimes (i count result)
             (let ((idx (mod (+ oldest i) cap)))
               (push (list (aref epochs idx) (aref bases idx) (aref bytes idx) (svref scopes idx))
                     result)))))
    (%sim-vm-unlock space)))

(defun sim-alloc-frame (space)
  ;; Caller MUST hold %SIM-VM-LOCK.
  (let* ((id (slot-value space 'next-frame-id))
         (words (make-array (ash (page-size space) -3)
                            :element-type '(unsigned-byte 64) :initial-element 0)))
    (incf (slot-value space 'next-frame-id))
    (incf (slot-value space 'live-frames))
    (make-sim-frame id words)))

(defun sim-retain-frame (frame)
  ;; Caller MUST hold %SIM-VM-LOCK.
  (incf (sim-frame-refcount frame))
  frame)

(defun sim-release-frame (space frame)
  ;; Caller MUST hold %SIM-VM-LOCK.
  (when frame
    (when (zerop (decf (sim-frame-refcount frame)))
      (decf (slot-value space 'live-frames)))))

(defun sim-check-page-range (space base bytes)
  (let ((mask (slot-value space 'page-mask)))
    (unless (and (typep base '(unsigned-byte 64))
                 (integerp bytes) (plusp bytes)
                 (zerop (logand base mask))
                 (zerop (logand bytes mask))
                 (<= (+ base bytes) (1+ +u64-mask+)))
      (error 'memory-contract-error :space space
             :message "Unaligned or invalid page range"))))

(defun sim-page-number (space address)
  (ash address (- (page-shift space))))

(defun sim-get-pte (space address)
  (%sim-vm-lock space)
  (unwind-protect
       (gethash (sim-page-number space address) (slot-value space 'ptes))
    (%sim-vm-unlock space)))

(defun sim-resolve-page (space address access-kind)
  "Resolve ADDRESS to its physical SIM-FRAME for ACCESS-KIND (:READ or :WRITE).
Captures the frame under %SIM-VM-LOCK and releases the lock BEFORE invoking
CLASSIFY-PAGE-FAULT or signaling UNMAPPED-PAGE-FAULT / PROTECTION-FAULT (so
fault handlers may call PROTECT-PAGES / COMMIT-PAGES without self-deadlock)."
  (loop
    (let ((frame nil)
          (fault-kind nil)
          (fault-mode nil))
      (%sim-vm-lock space)
      (unwind-protect
           (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
             (cond
               ((or (null pte) (null (sim-pte-frame pte)))
                (setf fault-kind :unmapped))
               ((or (eq (sim-pte-protection pte) :none)
                    (and (eq access-kind :write) (eq (sim-pte-protection pte) :ro)))
                (setf fault-kind :protection
                      fault-mode (sim-pte-protection pte)))
               (t
                (setf (sim-pte-accessed-p pte) t)
                (when (eq access-kind :write)
                  (setf (sim-pte-dirty-p pte) t))
                (setf frame (sim-pte-frame pte)))))
        (%sim-vm-unlock space))
      (cond
        (frame
         (return frame))
        ((eq fault-kind :unmapped)
         (unless (eq (classify-page-fault space address access-kind) :retry)
           (restart-case
               (error 'unmapped-page-fault :space space :address address :kind access-kind)
             (retry-access ()
               :report (lambda (s)
                         (write-string "Retry the faulting memory access after installing a mapping." s))))))
        (t
         (unless (eq (classify-page-fault space address access-kind) :retry)
           (restart-case
               (error 'protection-fault :space space :address address :kind access-kind
                      :mode fault-mode)
             (retry-access ()
               :report (lambda (s)
                         (write-string "Retry the faulting memory access after upgrading page protection." s))))))))))

;;; Paged memory capability
(defmethod reserve-va-range ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (when (gethash (+ start-pg i) ptes)
             (error 'memory-contract-error :space space
                    :message "VA page is already reserved")))
         (dotimes (i count)
           (setf (gethash (+ start-pg i) ptes) (make-sim-pte))))
    (%sim-vm-unlock space))
  (values))

(defmethod release-va-range ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless pte
               (error 'memory-contract-error :space space :message "Cannot release unreserved VA range"))
             (when (sim-pte-wired-p pte)
               (error 'page-wired-error :space space :address (ash (+ start-pg i) (page-shift space))))))
         (dotimes (i count)
           (let* ((pg (+ start-pg i))
                  (pte (gethash pg ptes)))
             (when (sim-pte-frame pte)
               (sim-release-frame space (sim-pte-frame pte))
               (decf (slot-value space 'committed-pages)))
             (remhash pg ptes))))
    (%sim-vm-unlock space))
  (values))

(defmethod commit-pages ((space simulated-memory-space) base bytes &key (protection :rw))
  (check-type protection page-protection)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless pte
               (error 'memory-contract-error :space space :message "Cannot commit unreserved VA range"))
             (when (sim-pte-frame pte)
               (error 'memory-contract-error :space space
                      :message "Cannot commit already-committed VA page; use PROTECT-PAGES or ZERO-PAGES"))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (setf (sim-pte-frame pte) (sim-alloc-frame space)
                   (sim-pte-protection pte) protection
                   (sim-pte-dirty-p pte) nil
                   (sim-pte-accessed-p pte) nil)
             (incf (slot-value space 'committed-pages)))))
    (%sim-vm-unlock space))
  (values))

(defmethod decommit-pages ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless pte
               (error 'memory-contract-error :space space :message "Cannot decommit unreserved VA range"))
             (when (sim-pte-wired-p pte)
               (error 'page-wired-error :space space :address (ash (+ start-pg i) (page-shift space))))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (when (sim-pte-frame pte)
               (sim-release-frame space (sim-pte-frame pte))
               (setf (sim-pte-frame pte) nil
                     (sim-pte-protection pte) :none
                     (sim-pte-dirty-p pte) nil
                     (sim-pte-accessed-p pte) nil)
               (decf (slot-value space 'committed-pages))))))
    (%sim-vm-unlock space))
  (values))

(defmethod zero-pages ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless (and pte (sim-pte-frame pte))
               (error 'unmapped-page-fault :space space
                      :address (ash (+ start-pg i) (page-shift space)) :kind :write))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (fill (sim-frame-words (sim-pte-frame pte)) 0))))
    (%sim-vm-unlock space))
  (values))

;;; Page protection capability
(defmethod page-protection-of ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (when (and pte (sim-pte-frame pte))
           (sim-pte-protection pte)))
    (%sim-vm-unlock space)))

(defmethod protect-pages ((space simulated-memory-space) base bytes mode)
  (check-type mode page-protection)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless (and pte (sim-pte-frame pte))
               (error 'unmapped-page-fault :space space
                      :address (ash (+ start-pg i) (page-shift space)) :kind :protect))))
         (dotimes (i count)
           (setf (sim-pte-protection (gethash (+ start-pg i) ptes)) mode)))
    (%sim-vm-unlock space))
  (values))

;;; Wired memory capability
(defmethod wire-pages ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless (and pte (sim-pte-frame pte))
               (error 'unmapped-page-fault :space space
                      :address (ash (+ start-pg i) (page-shift space)) :kind :wire))))
         (dotimes (i count)
           (setf (sim-pte-wired-p (gethash (+ start-pg i) ptes)) t)))
    (%sim-vm-unlock space))
  (values))

(defmethod unwire-pages ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (unless pte
               (error 'memory-contract-error :space space :message "Cannot unwire unreserved VA range"))))
         (dotimes (i count)
           (setf (sim-pte-wired-p (gethash (+ start-pg i) ptes)) nil)))
    (%sim-vm-unlock space))
  (values))

(defmethod page-wired-p ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (and pte (sim-pte-wired-p pte)))
    (%sim-vm-unlock space)))

;;; PTE dirty & accessed bits capability
(defmethod page-dirty-p ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (and pte (sim-pte-dirty-p pte)))
    (%sim-vm-unlock space)))

(defmethod clear-page-dirty ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (when pte (setf (sim-pte-dirty-p pte) nil)))
    (%sim-vm-unlock space))
  (values))

(defmethod clear-range-dirty ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (when pte (setf (sim-pte-dirty-p pte) nil)))))
    (%sim-vm-unlock space))
  (values))

(defmethod page-accessed-p ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (and pte (sim-pte-accessed-p pte)))
    (%sim-vm-unlock space)))

(defmethod clear-page-accessed ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (when pte (setf (sim-pte-accessed-p pte) nil)))
    (%sim-vm-unlock space))
  (values))

(defmethod clear-range-accessed ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (start-pg (sim-page-number space base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((pte (gethash (+ start-pg i) ptes)))
             (when pte (setf (sim-pte-accessed-p pte) nil)))))
    (%sim-vm-unlock space))
  (values))

;;; VA aliasing & physical frame remapping capability
(defmethod page-frame-id ((space simulated-memory-space) address)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
         (when (and pte (sim-pte-frame pte))
           (sim-frame-id (sim-pte-frame pte))))
    (%sim-vm-unlock space)))

(defmethod map-frame-alias ((space simulated-memory-space) alias-base source-base bytes
                            &key (protection :rw))
  (check-type protection page-protection)
  (sim-check-page-range space alias-base bytes)
  (sim-check-page-range space source-base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (alias-pg (sim-page-number space alias-base))
             (src-pg (sim-page-number space source-base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((src (gethash (+ src-pg i) ptes))
                 (dst (gethash (+ alias-pg i) ptes)))
             (unless (and src (sim-pte-frame src))
               (error 'unmapped-page-fault :space space
                      :address (ash (+ src-pg i) (page-shift space)) :kind :alias))
             (unless (and dst (null (sim-pte-frame dst)))
               (error 'memory-contract-error :space space
                      :message "Alias destination must be reserved and currently uncommitted"))))
         (dotimes (i count)
           (let ((src (gethash (+ src-pg i) ptes))
                 (dst (gethash (+ alias-pg i) ptes)))
             (setf (sim-pte-frame dst) (sim-retain-frame (sim-pte-frame src))
                   (sim-pte-protection dst) protection
                   (sim-pte-dirty-p dst) nil
                   (sim-pte-accessed-p dst) nil)
             (incf (slot-value space 'committed-pages)))))
    (%sim-vm-unlock space))
  (values))

(defmethod remap-pages ((space simulated-memory-space) dest-base source-base bytes)
  (sim-check-page-range space dest-base bytes)
  (sim-check-page-range space source-base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let ((ptes (slot-value space 'ptes))
             (dst-pg (sim-page-number space dest-base))
             (src-pg (sim-page-number space source-base))
             (count (ash bytes (- (page-shift space)))))
         (dotimes (i count)
           (let ((src (gethash (+ src-pg i) ptes))
                 (dst (gethash (+ dst-pg i) ptes)))
             (unless (and src (sim-pte-frame src))
               (error 'unmapped-page-fault :space space
                      :address (ash (+ src-pg i) (page-shift space)) :kind :remap))
             (when (sim-pte-wired-p src)
               (error 'page-wired-error :space space :address (ash (+ src-pg i) (page-shift space))))
             (unless (and dst (null (sim-pte-frame dst)))
               (error 'memory-contract-error :space space
                      :message "Remap destination must be reserved and currently uncommitted"))))
         (dotimes (i count)
           (let ((src (gethash (+ src-pg i) ptes))
                 (dst (gethash (+ dst-pg i) ptes)))
             (setf (sim-pte-frame dst) (sim-pte-frame src)
                   (sim-pte-protection dst) (sim-pte-protection src)
                   (sim-pte-dirty-p dst) (sim-pte-dirty-p src)
                   (sim-pte-accessed-p dst) (sim-pte-accessed-p src)
                   (sim-pte-frame src) nil
                   (sim-pte-protection src) :none
                   (sim-pte-dirty-p src) nil
                   (sim-pte-accessed-p src) nil))))
    (%sim-vm-unlock space))
  (values))

(defmethod unmap-alias ((space simulated-memory-space) alias-base bytes)
  (decommit-pages space alias-base bytes))

;;; TLB shootdown capability (0-consing bounded ring buffer!)
(defmethod shootdown-tlb ((space simulated-memory-space) base bytes &key (scope :all))
  (sim-check-page-range space base bytes)
  (%sim-vm-lock space)
  (unwind-protect
       (let* ((epoch (ldb (byte 64 0) (1+ (the (unsigned-byte 64) (slot-value space 'tlb-epoch)))))
              (cap (slot-value space 'tlb-log-capacity))
              (head (slot-value space 'tlb-log-head))
              (count (slot-value space 'tlb-log-count)))
         (declare (type (unsigned-byte 64) epoch) (type fixnum cap head count))
         (setf (slot-value space 'tlb-epoch) epoch
               (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value space 'tlb-log-epochs)) head) epoch
               (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value space 'tlb-log-bases)) head) base
               (aref (the (simple-array (unsigned-byte 64) (*)) (slot-value space 'tlb-log-bytes)) head) bytes
               (svref (the simple-vector (slot-value space 'tlb-log-scopes)) head) scope
               (slot-value space 'tlb-log-head) (let ((next (1+ head))) (if (= next cap) 0 next))
               (slot-value space 'tlb-log-count) (if (< count cap) (1+ count) cap))
         epoch)
    (%sim-vm-unlock space)))

;;; Base scalar, bulk, and atomic access on SIMULATED-MEMORY-SPACE
(defmethod address-mapped-p ((space simulated-memory-space) address)
  (when (typep address '(unsigned-byte 64))
    (%sim-vm-lock space)
    (unwind-protect
         (let ((pte (gethash (sim-page-number space address) (slot-value space 'ptes))))
           (and pte (not (null (sim-pte-frame pte))) (not (eq (sim-pte-protection pte) :none))))
      (%sim-vm-unlock space))))

(defmethod mem-u8 ((space simulated-memory-space) address)
  (let* ((frame (sim-resolve-page space address :read))
         (off (logand address (slot-value space 'page-mask)))
         (word (aref (sim-frame-words frame) (ash off -3))))
    (ldb (byte 8 (ash (logand off 7) 3)) word)))

(defmethod (setf mem-u8) (value (space simulated-memory-space) address)
  (check-type value u8)
  (let* ((frame (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask)))
         (words (sim-frame-words frame))
         (idx (ash off -3))
         (shift (ash (logand off 7) 3)))
    (words-store-u8 words idx shift value)))

(defmethod mem-u32 ((space simulated-memory-space) address)
  (check-alignment space address 4 :read)
  (let* ((frame (sim-resolve-page space address :read))
         (off (logand address (slot-value space 'page-mask)))
         (word (aref (sim-frame-words frame) (ash off -3)))
         (shift (if (zerop (logand off 4)) 0 32)))
    (ldb (byte 32 shift) word)))

(defmethod (setf mem-u32) (value (space simulated-memory-space) address)
  (check-type value u32)
  (check-alignment space address 4 :write)
  (let* ((frame (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask)))
         (words (sim-frame-words frame))
         (idx (ash off -3))
         (shift (if (zerop (logand off 4)) 0 32)))
    (words-store-u32 words idx shift value)))

(defmethod mem-u64 ((space simulated-memory-space) address)
  (check-alignment space address 8 :read)
  (let* ((frame (sim-resolve-page space address :read))
         (off (logand address (slot-value space 'page-mask))))
    (aref (sim-frame-words frame) (ash off -3))))

(defmethod (setf mem-u64) (value (space simulated-memory-space) address)
  (check-type value u64)
  (check-alignment space address 8 :write)
  (let* ((frame (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask))))
    (setf (aref (sim-frame-words frame) (ash off -3)) value)))

(defmethod mem-copy ((space simulated-memory-space) destination source bytes)
  (check-byte-count space bytes)
  (unless (zerop bytes)
    (unless (and (<= (+ destination bytes) (1+ +u64-mask+))
                 (<= (+ source bytes) (1+ +u64-mask+)))
      (error 'memory-contract-error :space space :message "MEM-COPY range overflows 64-bit address space"))
    (when (and (< source (+ destination bytes)) (< destination (+ source bytes)))
      (error 'memory-contract-error :space space :message "MEM-COPY ranges overlap; use MEM-MOVE"))
    (if (and (zerop (logand destination 7)) (zerop (logand source 7)) (zerop (logand bytes 7)))
        (loop for off from 0 below bytes by 8 do
          (setf (mem-u64 space (+ destination off)) (mem-u64 space (+ source off))))
        (dotimes (i bytes)
          (setf (mem-u8 space (+ destination i)) (mem-u8 space (+ source i))))))
  (values))

(defmethod mem-move ((space simulated-memory-space) destination source bytes)
  (check-byte-count space bytes)
  (unless (or (zerop bytes) (= destination source))
    (unless (and (<= (+ destination bytes) (1+ +u64-mask+))
                 (<= (+ source bytes) (1+ +u64-mask+)))
      (error 'memory-contract-error :space space :message "MEM-MOVE range overflows 64-bit address space"))
    (if (and (zerop (logand destination 7))
             (zerop (logand source 7))
             (zerop (logand bytes 7)))
        (if (< destination source)
            (loop for off from 0 below bytes by 8 do
              (setf (mem-u64 space (+ destination off)) (mem-u64 space (+ source off))))
            (loop for off from (- bytes 8) downto 0 by 8 do
              (setf (mem-u64 space (+ destination off)) (mem-u64 space (+ source off)))))
        (if (< destination source)
            (dotimes (i bytes)
              (setf (mem-u8 space (+ destination i)) (mem-u8 space (+ source i))))
            (loop for i from (1- bytes) downto 0 do
              (setf (mem-u8 space (+ destination i)) (mem-u8 space (+ source i)))))))
  (values))

(defmethod mem-zero ((space simulated-memory-space) address bytes)
  (check-byte-count space bytes)
  (unless (zerop bytes)
    (unless (<= (+ address bytes) (1+ +u64-mask+))
      (error 'memory-contract-error :space space :message "MEM-ZERO range overflows 64-bit address space"))
    (if (and (zerop (logand address 7)) (zerop (logand bytes 7)))
        (loop for off from 0 below bytes by 8 do (setf (mem-u64 space (+ address off)) 0))
        (dotimes (i bytes) (setf (mem-u8 space (+ address i)) 0))))
  (values))

(defmethod mem-atomic-load-u64 ((space simulated-memory-space) address order)
  (check-memory-order space order)
  (let ((val (mem-u64 space address)))
    (unless (eq order :relaxed)
      (words-fence order))
    val))

(defmethod mem-atomic-store-u64 ((space simulated-memory-space) address value order)
  (check-memory-order space order)
  (unless (eq order :relaxed)
    (words-fence order))
  (prog1 (setf (mem-u64 space address) value)
    (when (eq order :seq-cst)
      (words-fence :seq-cst))))

(defmethod mem-cas-u64 ((space simulated-memory-space) address expected new order)
  (check-memory-order space order)
  (check-type expected u64)
  (check-type new u64)
  (check-alignment space address 8 :write)
  (let* ((frame (sim-resolve-page space address :write))
         (words (sim-frame-words frame))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    (let ((prev (cas-u64-vector words idx expected new)))
      (values prev (= prev expected)))))

(defmethod mem-fetch-add-u64 ((space simulated-memory-space) address delta order)
  (check-memory-order space order)
  (check-type delta u64)
  (check-alignment space address 8 :write)
  (let* ((frame (sim-resolve-page space address :write))
         (words (sim-frame-words frame))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    (multiple-value-bind (new old) (atomic-add-u64 words idx delta)
      (declare (ignore new))
      old)))

(defmethod mem-atomic-or-u8 ((space simulated-memory-space) address mask order)
  (check-memory-order space order)
  (check-type mask u8)
  (let* ((frame (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask)))
         (words (sim-frame-words frame))
         (idx (ash off -3))
         (shift (ash (logand off 7) 3))
         (word-mask (ash mask shift)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx shift))
    (loop
      (let* ((old-word (aref words idx))
             (new-word (logior old-word word-mask))
             (prev (cas-u64-vector words idx old-word new-word)))
        (when (= prev old-word)
          (return (ldb (byte 8 shift) old-word)))))))

(defmethod mem-atomic-or-u64 ((space simulated-memory-space) address mask order)
  (check-memory-order space order)
  (check-type mask u64)
  (check-alignment space address 8 :write)
  (let* ((frame (sim-resolve-page space address :write))
         (words (sim-frame-words frame))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    (loop
      (let* ((old (aref words idx))
             (new (logior old mask))
             (prev (cas-u64-vector words idx old new)))
        (when (= prev old)
          (return old))))))

(defmethod mem-atomic-and-u64 ((space simulated-memory-space) address mask order)
  (check-memory-order space order)
  (check-type mask u64)
  (check-alignment space address 8 :write)
  (let* ((frame (sim-resolve-page space address :write))
         (words (sim-frame-words frame))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    (loop
      (let* ((old (aref words idx))
             (new (logand old mask))
             (prev (cas-u64-vector words idx old new)))
        (when (= prev old)
          (return old))))))

(defmethod mem-fence ((space simulated-memory-space) order)
  (check-memory-order space order)
  (words-fence order))
