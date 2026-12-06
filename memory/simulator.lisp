;;;; Sparse 57-bit emulated page table implementing all six VM/ring-0 capabilities.
(in-package #:clamsara.memory-sim)

;;; ---------------------------------------------------------------------------
;;; 2. SIMULATED-MEMORY-SPACE (sparse 57-bit page table + all 6 capabilities)
;;; ---------------------------------------------------------------------------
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
   (ptes :type hash-table :initform (make-hash-table :test 'eql))
   (next-frame-id :type (unsigned-byte 64) :initform 1)
   (live-frames :type fixnum :initform 0 :reader simulated-live-frame-count)
   (committed-pages :type fixnum :initform 0 :reader simulated-committed-page-count)
   (tlb-epoch :type (unsigned-byte 64) :initform 0 :reader tlb-epoch)
   (tlb-log :type list :initform nil :reader simulated-tlb-shootdown-log)
   (vm-lock :type (simple-array (unsigned-byte 64) (1))
            :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))))

(defun %sim-vm-lock (space)
  (let ((lock (slot-value space 'vm-lock)))
    (declare (type (simple-array (unsigned-byte 64) (1)) lock))
    (loop
      (when (and (zerop (aref lock 0))
                 (= 0 (cas-u64-vector lock 0 0 1)))
        (memory-fence-primitive :acquire)
        (return)))))

(defun %sim-vm-unlock (space)
  (let ((lock (slot-value space 'vm-lock)))
    (declare (type (simple-array (unsigned-byte 64) (1)) lock))
    (memory-fence-primitive :release)
    (cas-u64-vector lock 0 1 0)
    (values)))

(defun make-simulated-memory-space (&key (page-size 4096))
  (unless (and (power-of-two-p page-size) (>= page-size 64))
    (error 'memory-contract-error :space nil :message "Page size must be a power of two >= 64"))
  (make-instance 'simulated-memory-space
                 :page-size page-size
                 :page-shift (1- (integer-length page-size))
                 :page-mask (1- page-size)))

(defun sim-alloc-frame (space)
  (let* ((id (slot-value space 'next-frame-id))
         (words (make-array (ash (page-size space) -3)
                            :element-type '(unsigned-byte 64) :initial-element 0)))
    (incf (slot-value space 'next-frame-id))
    (incf (slot-value space 'live-frames))
    (make-sim-frame id words)))

(defun sim-retain-frame (frame)
  (incf (sim-frame-refcount frame))
  frame)

(defun sim-release-frame (space frame)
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
  (gethash (sim-page-number space address) (slot-value space 'ptes)))

(defun sim-resolve-page (space address access-kind)
  "Resolve ADDRESS to a SIM-PTE for ACCESS-KIND (:READ or :WRITE).
Invokes CLASSIFY-PAGE-FAULT first so Wonderworld/Claimore adapters can handle
recoverable faults directly by returning :RETRY; otherwise signals
UNMAPPED-PAGE-FAULT or PROTECTION-FAULT with a RETRY-ACCESS restart."
  (loop
    (let ((pte (sim-get-pte space address)))
      (cond
        ((or (null pte) (null (sim-pte-frame pte)))
         (unless (eq (classify-page-fault space address access-kind) :retry)
           (restart-case
               (error 'unmapped-page-fault :space space :address address :kind access-kind)
             (retry-access ()
               :report (lambda (s)
                         (write-string "Retry the faulting memory access after installing a mapping." s))))))
        ((or (eq (sim-pte-protection pte) :none)
             (and (eq access-kind :write) (eq (sim-pte-protection pte) :ro)))
         (unless (eq (classify-page-fault space address access-kind) :retry)
           (restart-case
               (error 'protection-fault :space space :address address :kind access-kind
                      :mode (sim-pte-protection pte))
             (retry-access ()
               :report (lambda (s)
                         (write-string "Retry the faulting memory access after upgrading page protection." s))))))
        (t
         (setf (sim-pte-accessed-p pte) t)
         (when (eq access-kind :write) (setf (sim-pte-dirty-p pte) t))
         (return pte))))))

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
  (values))

;;; Page protection capability
(defmethod page-protection-of ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (when (and pte (sim-pte-frame pte))
      (sim-pte-protection pte))))

(defmethod protect-pages ((space simulated-memory-space) base bytes mode)
  (check-type mode page-protection)
  (sim-check-page-range space base bytes)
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
  (values))

;;; Wired memory capability
(defmethod wire-pages ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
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
  (values))

(defmethod unwire-pages ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (let ((ptes (slot-value space 'ptes))
        (start-pg (sim-page-number space base))
        (count (ash bytes (- (page-shift space)))))
    (dotimes (i count)
      (let ((pte (gethash (+ start-pg i) ptes)))
        (unless pte
          (error 'memory-contract-error :space space :message "Cannot unwire unreserved VA range"))))
    (dotimes (i count)
      (setf (sim-pte-wired-p (gethash (+ start-pg i) ptes)) nil)))
  (values))

(defmethod page-wired-p ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (and pte (sim-pte-wired-p pte))))

;;; PTE dirty & accessed bits capability
(defmethod page-dirty-p ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (and pte (sim-pte-dirty-p pte))))

(defmethod clear-page-dirty ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (when pte (setf (sim-pte-dirty-p pte) nil)))
  (values))

(defmethod clear-range-dirty ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (let ((ptes (slot-value space 'ptes))
        (start-pg (sim-page-number space base))
        (count (ash bytes (- (page-shift space)))))
    (dotimes (i count)
      (let ((pte (gethash (+ start-pg i) ptes)))
        (when pte (setf (sim-pte-dirty-p pte) nil)))))
  (values))

(defmethod page-accessed-p ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (and pte (sim-pte-accessed-p pte))))

(defmethod clear-page-accessed ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (when pte (setf (sim-pte-accessed-p pte) nil)))
  (values))

(defmethod clear-range-accessed ((space simulated-memory-space) base bytes)
  (sim-check-page-range space base bytes)
  (let ((ptes (slot-value space 'ptes))
        (start-pg (sim-page-number space base))
        (count (ash bytes (- (page-shift space)))))
    (dotimes (i count)
      (let ((pte (gethash (+ start-pg i) ptes)))
        (when pte (setf (sim-pte-accessed-p pte) nil)))))
  (values))

;;; VA aliasing & physical frame remapping capability
(defmethod page-frame-id ((space simulated-memory-space) address)
  (let ((pte (sim-get-pte space address)))
    (when (and pte (sim-pte-frame pte))
      (sim-frame-id (sim-pte-frame pte)))))

(defmethod map-frame-alias ((space simulated-memory-space) alias-base source-base bytes
                            &key (protection :rw))
  (check-type protection page-protection)
  (sim-check-page-range space alias-base bytes)
  (sim-check-page-range space source-base bytes)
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
  (values))

(defmethod remap-pages ((space simulated-memory-space) dest-base source-base bytes)
  (sim-check-page-range space dest-base bytes)
  (sim-check-page-range space source-base bytes)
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
  (values))

(defmethod unmap-alias ((space simulated-memory-space) alias-base bytes)
  (decommit-pages space alias-base bytes))

;;; TLB shootdown capability
(defmethod shootdown-tlb ((space simulated-memory-space) base bytes &key (scope :all))
  (sim-check-page-range space base bytes)
  (let ((epoch (incf (slot-value space 'tlb-epoch))))
    (push (list epoch base bytes scope) (slot-value space 'tlb-log))
    epoch))

;;; Base scalar, bulk, and atomic access on SIMULATED-MEMORY-SPACE
(defmethod address-mapped-p ((space simulated-memory-space) address)
  (let ((pte (and (typep address '(unsigned-byte 64)) (sim-get-pte space address))))
    (and pte (not (null (sim-pte-frame pte))) (not (eq (sim-pte-protection pte) :none)))))

(defmethod mem-u8 ((space simulated-memory-space) address)
  (let* ((pte (sim-resolve-page space address :read))
         (off (logand address (slot-value space 'page-mask)))
         (word (aref (sim-frame-words (sim-pte-frame pte)) (ash off -3))))
    (ldb (byte 8 (ash (logand off 7) 3)) word)))

(defmethod (setf mem-u8) (value (space simulated-memory-space) address)
  (check-type value u8)
  (let* ((pte (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask)))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash off -3))
         (shift (ash (logand off 7) 3)))
    (words-store-u8 words idx shift value)))

(defmethod mem-u32 ((space simulated-memory-space) address)
  (check-alignment space address 4 :read)
  (let* ((pte (sim-resolve-page space address :read))
         (off (logand address (slot-value space 'page-mask)))
         (word (aref (sim-frame-words (sim-pte-frame pte)) (ash off -3)))
         (shift (if (zerop (logand off 4)) 0 32)))
    (ldb (byte 32 shift) word)))

(defmethod (setf mem-u32) (value (space simulated-memory-space) address)
  (check-type value u32)
  (check-alignment space address 4 :write)
  (let* ((pte (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask)))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash off -3))
         (shift (if (zerop (logand off 4)) 0 32)))
    (words-store-u32 words idx shift value)))

(defmethod mem-u64 ((space simulated-memory-space) address)
  (check-alignment space address 8 :read)
  (let* ((pte (sim-resolve-page space address :read))
         (off (logand address (slot-value space 'page-mask))))
    (aref (sim-frame-words (sim-pte-frame pte)) (ash off -3))))

(defmethod (setf mem-u64) (value (space simulated-memory-space) address)
  (check-type value u64)
  (check-alignment space address 8 :write)
  (let* ((pte (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask))))
    (setf (aref (sim-frame-words (sim-pte-frame pte)) (ash off -3)) value)))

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
    (if (< destination source)
        (dotimes (i bytes)
          (setf (mem-u8 space (+ destination i)) (mem-u8 space (+ source i))))
        (loop for i from (1- bytes) downto 0 do
          (setf (mem-u8 space (+ destination i)) (mem-u8 space (+ source i))))))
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
  (let* ((pte (sim-resolve-page space address :write))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    #+sbcl
    (let ((prev (sb-ext:cas (aref words idx) expected new)))
      (values prev (= prev expected)))
    #-sbcl
    (let ((old (aref words idx)))
      (if (= old expected)
          (progn (setf (aref words idx) new) (values old t))
          (values old nil)))))

(defmethod mem-fetch-add-u64 ((space simulated-memory-space) address delta order)
  (check-memory-order space order)
  (check-type delta u64)
  (check-alignment space address 8 :write)
  (let* ((pte (sim-resolve-page space address :write))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    #+sbcl
    (loop
      (let* ((old (aref words idx))
             (new (logand (+ old delta) +u64-mask+))
             (prev (sb-ext:cas (aref words idx) old new)))
        (when (= prev old)
          (return old))))
    #-sbcl
    (let ((old (aref words idx)))
      (setf (aref words idx) (logand (+ old delta) +u64-mask+))
      old)))

(defmethod mem-atomic-or-u8 ((space simulated-memory-space) address mask order)
  (check-memory-order space order)
  (check-type mask u8)
  (let* ((pte (sim-resolve-page space address :write))
         (off (logand address (slot-value space 'page-mask)))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash off -3))
         (shift (ash (logand off 7) 3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx shift))
    #+sbcl
    (loop
      (let* ((word (aref words idx))
             (old (ldb (byte 8 shift) word))
             (new-word (dpb (logior old mask) (byte 8 shift) word))
             (prev (sb-ext:cas (aref words idx) word new-word)))
        (when (= prev word)
          (return old))))
    #-sbcl
    (let* ((word (aref words idx))
           (old (ldb (byte 8 shift) word)))
      (setf (aref words idx) (dpb (logior old mask) (byte 8 shift) word))
      old)))

(defmethod mem-atomic-or-u64 ((space simulated-memory-space) address mask order)
  (check-memory-order space order)
  (check-type mask u64)
  (check-alignment space address 8 :write)
  (let* ((pte (sim-resolve-page space address :write))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    #+sbcl
    (loop
      (let* ((old (aref words idx))
             (new (logior old mask))
             (prev (sb-ext:cas (aref words idx) old new)))
        (when (= prev old)
          (return old))))
    #-sbcl
    (let ((old (aref words idx)))
      (setf (aref words idx) (logior old mask))
      old)))

(defmethod mem-atomic-and-u64 ((space simulated-memory-space) address mask order)
  (check-memory-order space order)
  (check-type mask u64)
  (check-alignment space address 8 :write)
  (let* ((pte (sim-resolve-page space address :write))
         (words (sim-frame-words (sim-pte-frame pte)))
         (idx (ash (logand address (slot-value space 'page-mask)) -3)))
    (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
    #+sbcl
    (loop
      (let* ((old (aref words idx))
             (new (logand old mask))
             (prev (sb-ext:cas (aref words idx) old new)))
        (when (= prev old)
          (return old))))
    #-sbcl
    (let ((old (aref words idx)))
      (setf (aref words idx) (logand old mask))
      old)))

(defmethod mem-fence ((space simulated-memory-space) order)
  (check-memory-order space order)
  (words-fence order))
