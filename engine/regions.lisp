(in-package #:clamsara.regions)

;;; ---------------------------------------------------------------------------
;;; Lock-Free Equal-Size Shift-Indexed Region Space Over Pure Strata
;;; (<= 16 Effective Slots, Zero Spin-Locks, Hardware-Atomic CAS Everywhere)
;;; Shared cleanly by G1, Iso+G1, Iso+DLG-r, and C4.
;;; ---------------------------------------------------------------------------

(defclass region-geometry ()
  ((region-shift        :type (integer 1 30) :initarg :region-shift :reader %rg-region-shift)
   (card-shift          :type (integer 1 20) :initarg :card-shift   :reader %rg-card-shift)
   (grain-shift         :type (integer 1 16) :initarg :grain-shift  :reader %rg-grain-shift)
   (humongous-threshold :type fixnum :initarg :humongous-threshold  :reader %rg-humongous-threshold)))

;;; Lock-free bitmap-backed region pool (2 slots, zero ABA, zero spin-locks!)
;;; state[0] = atomic free-region count; state[1] = allocation scan rotor
(defclass region-free-pool ()
  ((state         :type (simple-array (unsigned-byte 64) (2)) :initarg :state :reader %rfp-state)
   (in-free-stack :type shared-host-bit-stratum :initarg :in-free-stack :reader %rfp-in-stack)))

;;; Heap Region (13 effective slots! Atomic words pack cursor / allocated-objects / live-bytes)
(defconstant +reg-word-cursor+ 0)
(defconstant +reg-word-allocated+ 1)
(defconstant +reg-word-live-bytes+ 2)

(defun %make-region-atomic-words (base)
  (let ((w (make-array 3 :element-type '(unsigned-byte 64) :initial-element 0)))
    (setf (aref w +reg-word-cursor+) (the (unsigned-byte 64) base))
    w))

(defclass heap-region ()
  ((index          :type fixnum :initarg :index :reader region-index)
   (base           :type address :initarg :base :reader region-base)
   (limit          :type address-limit :initarg :limit :reader region-limit)
   (atomic-words   :type (simple-array (unsigned-byte 64) (3)) :initarg :atomic-words
                   :reader %region-atomic-words)
   (role           :type symbol :initform :free :accessor region-role)
   (owner-actor    :initform nil :accessor region-owner-actor)
   (age            :type fixnum :initform 0 :accessor region-age)
   (humongous-span :type fixnum :initform 0 :accessor region-humongous-span)
   (in-cset-p      :type boolean :initform nil :accessor region-in-cset-p)
   (tams           :type (integer 0 #x10000000000000000) :initarg :tams :accessor region-tams)
   (starts         :type shared-host-bit-stratum :initarg :starts :reader region-starts)
   (public-bits    :type shared-host-bit-stratum :initarg :public-bits :reader region-public-bits)
   (rset           :type shared-two-tier-rset-stratum :initarg :rset :reader region-rset)))

(declaim (inline region-cursor (setf region-cursor)
                 region-allocated-objects (setf region-allocated-objects)
                 region-live-bytes (setf region-live-bytes)
                 region-atomic-add-live-bytes region-young-role-p))

(defun region-cursor (region)
  (aref (%region-atomic-words region) +reg-word-cursor+))
(defun (setf region-cursor) (value region)
  (setf (aref (%region-atomic-words region) +reg-word-cursor+) (the (unsigned-byte 64) value)))

(defun region-allocated-objects (region)
  (the fixnum (aref (%region-atomic-words region) +reg-word-allocated+)))
(defun (setf region-allocated-objects) (value region)
  (setf (aref (%region-atomic-words region) +reg-word-allocated+) (the (unsigned-byte 64) value)))

(defun region-live-bytes (region)
  (the fixnum (aref (%region-atomic-words region) +reg-word-live-bytes+)))
(defun (setf region-live-bytes) (value region)
  (setf (aref (%region-atomic-words region) +reg-word-live-bytes+) (the (unsigned-byte 64) value)))

(defun region-atomic-add-live-bytes (region delta)
  (declare (type fixnum delta))
  (atomic-add-u64 (%region-atomic-words region) +reg-word-live-bytes+ delta))

(defun region-young-role-p (role)
  (or (eq role :eden) (eq role :young) (eq role :survivor)))

(defclass region-space (allocator)
  ((geometry       :type region-geometry :initarg :geometry :reader %rspace-geom)
   (free-pool      :type region-free-pool :initarg :free-pool :reader %rspace-pool)
   (regions        :type simple-vector :initarg :regions :reader region-space-regions)
   (region-indexer :type shift-indexer :initarg :region-indexer :reader region-space-region-indexer)
   (card-indexer   :type shift-indexer :initarg :card-indexer :reader region-space-card-indexer)
   (grain-indexer  :type shift-indexer :initarg :grain-indexer :reader region-space-grain-indexer)
   (mark-pair      :type double-buffered-stratum-pair :initarg :mark-pair :reader region-space-mark-pair)))

(declaim (inline region-space-shift region-space-card-shift region-space-grain-shift
                 region-space-size region-space-card-size region-space-grain
                 region-space-humongous-threshold region-space-count region-space-free-count
                 region-at))
(defun region-space-shift (s) (%rg-region-shift (%rspace-geom s)))
(defun region-space-card-shift (s) (%rg-card-shift (%rspace-geom s)))
(defun region-space-grain-shift (s) (%rg-grain-shift (%rspace-geom s)))
(defun region-space-size (s) (ash 1 (the (integer 0 30) (region-space-shift s))))
(defun region-space-card-size (s) (ash 1 (the (integer 0 20) (region-space-card-shift s))))
(defun region-space-grain (s) (ash 1 (the (integer 0 16) (region-space-grain-shift s))))
(defun region-space-humongous-threshold (s) (%rg-humongous-threshold (%rspace-geom s)))
(defun region-space-count (s) (length (the simple-vector (region-space-regions s))))
(defun region-space-free-count (s)
  (the fixnum (aref (%rfp-state (%rspace-pool s)) 0)))
(defun region-at (regions idx)
  (declare (type simple-vector regions) (type fixnum idx))
  (the heap-region (svref regions idx)))

(defun region-space-prev-marks (s) (pair-front (region-space-mark-pair s)))
(defun region-space-next-marks (s) (pair-back (region-space-mark-pair s)))

(defmacro do-regions ((var space &optional result) &body body)
  (let ((regs (gensym "REGS")) (i (gensym "I")))
    `(let ((,regs (region-space-regions ,space)))
       (declare (type simple-vector ,regs))
       (dotimes (,i (length ,regs) ,result)
         (let ((,var (region-at ,regs ,i)))
           ,@body)))))

(defun make-region-space (model base limit &key (region-size 65536) (card-size 512)
                                                (grain (max 8 (allocation-quantum model)))
                                                (rset-sparse-capacity 32)
                                                requests)
  (unless (and (power-of-two-p region-size) (power-of-two-p card-size) (power-of-two-p grain)
               (<= (allocation-quantum model) grain card-size region-size)
               (zerop (logand base (1- region-size)))
               (zerop (logand (- limit base) (1- region-size))))
    (error 'clamsara-error :message "Invalid REGION-SPACE geometry"))
  (let* ((rshift (power-of-two-shift region-size))
         (cshift (power-of-two-shift card-size))
         (gshift (power-of-two-shift grain))
         (rcount (exact-stride-index limit base region-size))
         (grains-per-reg (ash region-size (- gshift)))
         (cards-per-reg (ash region-size (- cshift)))
         (total-grains (exact-stride-index limit base grain))
         (regs (make-array rcount))
         (in-fstack (make-host-bit-stratum rcount :shared-p t))
         (pstate (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
         (lang (or requests (make-quantized-requests grain grain (- limit base)))))
    (setf (aref pstate 0) (the (unsigned-byte 64) rcount)
          (aref pstate 1) 0)
    (dotimes (i rcount)
      (let* ((rbase (+ base (* i region-size)))
             (rlimit (+ rbase region-size)))
        (setf (svref regs i)
              (make-instance 'heap-region
                             :index i :base rbase :limit rlimit
                             :atomic-words (%make-region-atomic-words rbase)
                             :tams rbase
                             :starts (make-host-bit-stratum grains-per-reg :shared-p t)
                             :public-bits (make-host-bit-stratum grains-per-reg :shared-p t)
                             :rset (make-two-tier-rset-stratum rcount cards-per-reg
                                                               :sparse-capacity rset-sparse-capacity
                                                               :shared-p t)))
        (stratum-atomic-or in-fstack i 1)))
    (admit-allocator
     (make-instance 'region-space
                    :model model :base base :limit limit :requests lang
                    :geometry (make-instance 'region-geometry
                                             :region-shift rshift :card-shift cshift :grain-shift gshift
                                             :humongous-threshold (ash region-size -1))
                    :free-pool (make-instance 'region-free-pool
                                              :state pstate :in-free-stack in-fstack)
                    :regions regs
                    :region-indexer (make-shift-indexer base limit region-size)
                    :card-indexer (make-shift-indexer base limit card-size)
                    :grain-indexer (make-shift-indexer base limit grain)
                    :mark-pair (make-double-buffered-stratum-pair
                                (make-host-bit-stratum total-grains :shared-p t)
                                (make-host-bit-stratum total-grains :shared-p t))))))

(defmethod allocator-start-stride ((s region-space)) (region-space-grain s))
(defmethod allocation-capacity ((s region-space)) (indexer-granule-count (region-space-grain-indexer s)))
(defmethod allocator-reclaimable-p ((s region-space)) nil)
(defmethod space-charge ((s region-space))
  (let ((total (+ (stratum-charge (region-space-prev-marks s))
                  (stratum-charge (region-space-next-marks s))
                  (stratum-charge (%rfp-in-stack (%rspace-pool s))))))
    (do-regions (r s total)
      (incf total (+ (stratum-charge (region-starts r))
                     (stratum-charge (region-public-bits r))
                     (stratum-charge (region-rset r)))))))

(declaim (inline region-index-of region-of region-start-index))
(defun region-index-of (space address)
  (declare (type (unsigned-byte 64) address))
  (ash (the fixnum (- address (allocator-base space))) (- (region-space-shift space))))

(defun region-of (space address)
  (declare (type (unsigned-byte 64) address))
  (region-at (region-space-regions space) (region-index-of space address)))

(defun region-start-index (space region address)
  (declare (type (unsigned-byte 64) address))
  (ash (the fixnum (- address (region-base region))) (- (region-space-grain-shift space))))

(defun region-start-p (space address)
  (declare (type (unsigned-byte 64) address))
  (and (in-allocator-p space address)
       (let ((gmask (1- (region-space-grain space))))
         (when (zerop (logand (- address (allocator-base space)) gmask))
           (let ((r (region-of space address)))
             (and (not (eq (region-role r) :free))
                  (= 1 (stratum-ref (region-starts r) (region-start-index space r address)))))))))

(defmethod allocator-start-p ((s region-space) address) (region-start-p s address))

(defmethod containing-object-start ((s region-space) interior-address)
  (declare (type (unsigned-byte 64) interior-address))
  (unless (in-allocator-p s interior-address)
    (return-from containing-object-start (values 0 nil)))
  (let* ((r (region-of s interior-address))
         (role (region-role r)))
    (cond
      ((eq role :free) (values 0 nil))
      ((eq role :humongous-cont)
       (let ((regs (region-space-regions s)))
         (loop for idx of-type fixnum from (1- (region-index r)) downto 0 do
           (let ((hr (region-at regs idx)))
             (when (eq (region-role hr) :humongous-start)
               (return-from containing-object-start (values (region-base hr) t)))))
         (values 0 nil)))
      (t
       (let* ((gshift (region-space-grain-shift s))
              (idx (ash (- interior-address (region-base r)) (- gshift)))
              (hit (stratum-prev-set (region-starts r) 0 (1+ idx))))
         (if hit
             (values (+ (region-base r) (ash (the fixnum hit) gshift)) t)
             (values 0 nil)))))))

(defun %reset-region-unlocked (region)
  (setf (region-cursor region) (region-base region)
        (region-tams region) (region-base region)
        (region-role region) :free
        (region-owner-actor region) nil
        (region-age region) 0
        (region-live-bytes region) 0
        (region-allocated-objects region) 0
        (region-humongous-span region) 0
        (region-in-cset-p region) nil)
  (reset-shared-stratum (region-starts region))
  (reset-shared-stratum (region-public-bits region))
  (reset-shared-stratum (region-rset region))
  region)

(defun region-acquire-free (space &key (role :eden) owner-actor)
  "Lock-free region acquisition via atomic bitmap claim (zero spin-locks, zero ABA)."
  (let* ((pool (%rspace-pool space))
         (st (%rfp-state pool))
         (in-st (%rfp-in-stack pool))
         (regs (region-space-regions space))
         (rcount (length regs)))
    (declare (type (simple-array (unsigned-byte 64) (2)) st)
             (type simple-vector regs) (type fixnum rcount))
    (when (zerop rcount) (return-from region-acquire-free nil))
    (let* ((start (let ((h (aref st 1))) (if (< h rcount) (the fixnum h) 0)))
           (wrapped nil)
           (pos start))
      (declare (type fixnum start pos))
      (loop
        (let ((hit (stratum-next-set in-st pos)))
          (cond
            ((and hit (or (not wrapped) (< (the fixnum hit) start)))
             (let ((idx (the fixnum hit)))
               (if (nth-value 1 (stratum-cas in-st idx 1 0))
                   (progn
                     (atomic-dec-u64 st 0)
                     (setf (aref st 1) (if (< (1+ idx) rcount) (1+ idx) 0))
                     (let ((r (region-at regs idx)))
                       (%reset-region-unlocked r)
                       (setf (region-owner-actor r) owner-actor)
                       (memory-fence-primitive :release)
                       (setf (region-role r) role)
                       (memory-fence-primitive :release)
                       (return r)))
                   (setf pos (1+ idx)))))
            ((not wrapped)
             (setf wrapped t pos 0))
            (t (return nil))))))))

(defun region-acquire-humongous (space bytes &key owner-actor)
  "Lock-free contiguous multi-region humongous reservation with atomic CAS rollback."
  (declare (type fixnum bytes))
  (let* ((rsize (region-space-size space))
         (rshift (region-space-shift space))
         (needed (ash (+ bytes (1- rsize)) (- rshift)))
         (regs (region-space-regions space))
         (rcount (length regs))
         (pool (%rspace-pool space))
         (st (%rfp-state pool))
         (in-st (%rfp-in-stack pool)))
    (declare (type fixnum rsize rshift needed rcount)
             (type simple-vector regs)
             (type (simple-array (unsigned-byte 64) (2)) st))
    (when (or (<= needed 0) (> needed rcount))
      (return-from region-acquire-humongous nil))
    (let ((scan 0))
      (declare (type fixnum scan))
      (loop while (<= (+ scan needed) rcount) do
        ;; Find a candidate contiguous run of NEEDED free bits starting >= SCAN
        (let ((run-start -1)
              (run-len 0))
          (declare (type fixnum run-start run-len))
          (loop for i of-type fixnum from scan below rcount do
            (if (= 1 (stratum-ref in-st i))
                (progn
                  (when (< run-start 0) (setf run-start i))
                  (incf run-len)
                  (when (= run-len needed) (return)))
                (setf run-start -1 run-len 0)))
          (unless (= run-len needed)
            (return-from region-acquire-humongous nil))
          ;; Atomically claim [run-start, run-start + needed) via CAS with rollback
          (let ((claimed 0))
            (declare (type fixnum claimed))
            (dotimes (k needed)
              (if (nth-value 1 (stratum-cas in-st (+ run-start k) 1 0))
                  (incf claimed)
                  (return)))
            (if (= claimed needed)
                (progn
                  (dotimes (_ needed)
                    (declare (ignorable _))
                    (atomic-dec-u64 st 0))
                  ;; Initialize :humongous-cont first, then publish :humongous-start LAST
                  (loop for k of-type fixnum from (1- needed) downto 0 do
                    (let* ((idx (+ run-start k))
                           (r (region-at regs idx)))
                      (%reset-region-unlocked r)
                      (setf (region-owner-actor r) owner-actor
                            (region-humongous-span r) (if (zerop k) needed 0)
                            (region-cursor r) (if (< (+ (* k rsize) bytes) (* (1+ k) rsize))
                                                  (+ (region-base r) (max 0 (- bytes (* k rsize))))
                                                  (region-limit r)))
                      (when (zerop k)
                        (stratum-atomic-or (region-starts r) 0 1)
                        (setf (region-allocated-objects r) 1))
                      (memory-fence-primitive :release)
                      (setf (region-role r) (if (zerop k) :humongous-start :humongous-cont))
                      (memory-fence-primitive :release)))
                  (adjust-allocated-count space 1)
                  (return-from region-acquire-humongous (region-at regs run-start)))
                ;; Contention: roll back partial claims and continue past failed bit
                (progn
                  (dotimes (j claimed)
                    (stratum-cas in-st (+ run-start j) 0 1))
                  (setf scan (+ run-start claimed 1))))))))
    nil))

(defun region-release (space region)
  "Lock-free release of REGION (or full humongous span) back to the free bitmap."
  (let* ((pool (%rspace-pool space))
         (st (%rfp-state pool))
         (in-st (%rfp-in-stack pool))
         (regs (region-space-regions space))
         (idx (region-index region))
         (span (if (eq (region-role region) :humongous-start)
                   (max 1 (region-humongous-span region))
                   1)))
    (declare (type (simple-array (unsigned-byte 64) (2)) st)
             (type simple-vector regs) (type fixnum idx span))
    (dotimes (k span)
      (let* ((ri (+ idx k))
             (r (region-at regs ri))
             (objs (region-allocated-objects r)))
        ;; Hide region from concurrent scanners BEFORE clearing metadata!
        (setf (region-role r) :free)
        (memory-fence-primitive :release)
        (when (plusp objs) (adjust-allocated-count space (- objs)))
        (retire-region (allocator-model space) (region-base r) (region-limit r))
        (%reset-region-unlocked r)
        (memory-fence-primitive :release)
        (when (nth-value 1 (stratum-cas in-st ri 0 1))
          (atomic-inc-u64 st 0))))
    (values)))

(defun region-reserve (space region bytes)
  "Lock-free CAS bump allocation within REGION (zero spin-locks)."
  (declare (type fixnum bytes))
  (let ((words (%region-atomic-words region))
        (lim (region-limit region)))
    (declare (type (simple-array (unsigned-byte 64) (3)) words))
    (loop
      (let ((cur (aref words +reg-word-cursor+)))
        (when (> bytes (- lim cur))
          (return (values nil nil)))
        (let ((next (the (unsigned-byte 64) (+ cur bytes))))
          (when (= cur (cas-u64-vector words +reg-word-cursor+ cur next))
            (let ((idx (region-start-index space region cur)))
              (stratum-atomic-or (region-starts region) idx 1)
              (atomic-inc-u64 words +reg-word-allocated+)
              (adjust-allocated-count space 1)
              (return (values cur t))))
          (spin-loop-hint))))))

(defun region-reserve-object (space bytes &key (role :old) owner-actor exclude-bits)
  "Lock-free object reservation matching ROLE and OWNER-ACTOR (or humongous),
skipping any region marked in global REGION-IN-CSET-P or private EXCLUDE-BITS."
  (declare (type fixnum bytes))
  (when (> bytes (region-space-humongous-threshold space))
    (let ((hr (region-acquire-humongous space bytes :owner-actor owner-actor)))
      (return-from region-reserve-object (if hr (values (region-base hr) t) (values nil nil)))))
  (dotimes (attempt 4 (values nil nil))
    (declare (ignorable attempt))
    (do-regions (r space)
      (when (and (eq (region-role r) role)
                 (not (region-in-cset-p r))
                 (or (null exclude-bits) (zerop (stratum-ref exclude-bits (region-index r))))
                 (eql (region-owner-actor r) owner-actor)
                 (<= bytes (- (region-limit r) (region-cursor r))))
        (multiple-value-bind (addr ok) (region-reserve space r bytes)
          (when ok (return-from region-reserve-object (values addr t))))))
    (let ((fresh (region-acquire-free space :role role :owner-actor owner-actor)))
      (unless fresh (return-from region-reserve-object (values nil nil)))
      (multiple-value-bind (addr ok) (region-reserve space fresh bytes)
        (when ok (return-from region-reserve-object (values addr t)))))))

(defmethod reserve ((space region-space) bytes &optional owner)
  (require-access (allocator-domain space) owner)
  (region-reserve-object space bytes :role :old))

(defun region-reset-rset (region)
  (reset-shared-stratum (region-rset region)))

(defun region-rset-add (space target-region source-address)
  (declare (type (unsigned-byte 64) source-address))
  (multiple-value-bind (card-idx ok) (indexer-address->index (region-space-card-indexer space) source-address)
    (when ok
      (stratum-atomic-or (region-rset target-region) card-idx 1))))

(defun region-map-rset-cards (space region fn)
  "Invoke downward closure FN(card-base-addr card-end-addr) for every card in REGION's RSet.
100% lock-free & safe while concurrent refinement calls REGION-RSET-ADD (never toggles phase!)."
  (let* ((cidx (region-space-card-indexer space))
         (csize (region-space-card-size space))
         (rset (region-rset region)))
    (flet ((visit-card (card-idx)
             (let ((base (indexer-index->address cidx card-idx)))
               (funcall fn base (+ base csize)))))
      (declare (dynamic-extent #'visit-card))
      (rset-map-cards-concurrent rset #'visit-card))))

(defun region-map-starts (space region fn)
  "Invoke downward closure FN(reference) for every live object start in REGION."
  (let ((model (allocator-model space))
        (rbase (region-base region))
        (gshift (region-space-grain-shift space)))
    (flet ((visit-idx (idx)
             (funcall fn (reference-at model (+ rbase (ash idx gshift))))))
      (declare (dynamic-extent #'visit-idx))
      (stratum-map-set-range (region-starts region) 0 (stratum-cell-count (region-starts region))
                             #'visit-idx))))

(defmethod map-allocator-range ((space region-space) start end fn &optional scanned-through)
  "O(range) exact object-start scan over [START, END) using REGION-STARTS + STRATUM-PREV-SET
(handles objects spanning card boundaries and humongous continuations without touching other regions!)."
  (let* ((model (allocator-model space))
         (base (allocator-base space))
         (limit (allocator-limit space))
         (progress (if scanned-through (max base scanned-through) base))
         (range-start (max base start))
         (range-end (min limit end)))
    (when (>= range-start range-end)
      (return-from map-allocator-range progress))
    (let* ((grain (region-space-grain space))
           (gshift (region-space-grain-shift space))
           (gmask (1- grain))
           (regs (region-space-regions space))
           (first-ri (region-index-of space range-start))
           (last-ri (region-index-of space (1- range-end))))
      (declare (type fixnum grain gshift gmask first-ri last-ri))
      (loop for ri of-type fixnum from first-ri to last-ri do
        (let* ((r (region-at regs ri))
               (role (region-role r)))
          (cond
            ((eq role :free) nil)
            ((eq role :humongous-cont)
             (loop for hi of-type fixnum downfrom (1- ri) to 0 do
               (let ((hr (region-at regs hi)))
                 (when (eq (region-role hr) :humongous-start)
                   (let ((haddr (region-base hr)))
                     (when (>= haddr progress)
                       (funcall fn (reference-at model haddr))
                       (setf progress (+ haddr grain))))
                   (return)))))
            (t
             (let* ((rbase (region-base r))
                    (rlim (region-limit r))
                    (lstart (max rbase range-start))
                    (lend (min rlim range-end))
                    (starts (region-starts r))
                    (start-idx (ash (- lstart rbase) (- gshift)))
                    (end-idx (ash (+ (- lend rbase) gmask) (- gshift)))
                    (prev (when (plusp start-idx) (stratum-prev-set starts 0 start-idx))))
               (declare (type fixnum start-idx end-idx))
               (when prev
                 (let ((addr (+ rbase (ash (the fixnum prev) gshift))))
                   (when (>= addr progress)
                     (let ((ref (reference-at model addr)))
                       (when (> (+ addr (object-span model ref)) range-start)
                         (funcall fn ref)
                         (setf progress (+ addr grain)))))))
               (let ((first-idx (if (<= progress rbase)
                                    start-idx
                                    (max start-idx (ash (+ (- progress rbase) gmask) (- gshift))))))
                 (declare (type fixnum first-idx))
                 (when (< first-idx end-idx)
                   (flet ((visit-idx (idx)
                            (let ((addr (+ rbase (ash (the fixnum idx) gshift))))
                              (funcall fn (reference-at model addr))
                              (setf progress (+ addr grain)))))
                     (declare (dynamic-extent #'visit-idx))
                     (stratum-map-set-range starts first-idx end-idx #'visit-idx)))))))))
      progress)))

(defmethod next-allocated ((space region-space) cursor)
  (let ((model (allocator-model space))
        (base (allocator-base space))
        (limit (allocator-limit space))
        (grain (region-space-grain space))
        (gshift (region-space-grain-shift space)))
    (when (>= cursor limit) (return-from next-allocated (values nil limit nil)))
    (let* ((start-addr (max base cursor))
           (ri (region-index-of space start-addr))
           (regs (region-space-regions space)))
      (loop for idx of-type fixnum from ri below (length regs) do
        (let ((r (region-at regs idx)))
          (unless (or (eq (region-role r) :free) (eq (region-role r) :humongous-cont))
            (let* ((rbase (region-base r))
                   (start-bit (if (<= start-addr rbase)
                                  0
                                  (ash (+ (- start-addr rbase) (1- grain)) (- gshift))))
                   (hit (stratum-next-set (region-starts r) start-bit)))
              (when hit
                (let ((addr (+ rbase (ash (the fixnum hit) gshift))))
                  (return-from next-allocated
                    (values (reference-at model addr) (+ addr grain) t))))))))
      (values nil limit nil))))

;;; Public-bit helpers (for Iso / DLG-r)
(defun region-public-p (space address)
  (declare (type (unsigned-byte 64) address))
  (and (in-allocator-p space address)
       (let ((r (region-of space address)))
         (= 1 (stratum-ref (region-public-bits r) (region-start-index space r address))))))

(defun region-set-public (space address)
  (declare (type (unsigned-byte 64) address))
  (let ((r (region-of space address)))
    (zerop (stratum-atomic-or (region-public-bits r) (region-start-index space r address) 1))))

(defun region-clear-public (space address)
  (declare (type (unsigned-byte 64) address))
  (let ((r (region-of space address)))
    (setf (stratum-ref (region-public-bits r) (region-start-index space r address)) 0)))

;;; Dual mark-plane helpers (prev / next)
(defun %grain-idx (space address)
  (declare (type (unsigned-byte 64) address))
  (ash (the fixnum (- address (allocator-base space))) (- (region-space-grain-shift space))))

(defun region-mark-prev-p (space address)
  (and (in-allocator-p space address)
       (= 1 (stratum-ref (region-space-prev-marks space) (%grain-idx space address)))))

(defun region-mark-next-p (space address)
  (and (in-allocator-p space address)
       (= 1 (stratum-ref (region-space-next-marks space) (%grain-idx space address)))))

(defun region-mark-next-set (space address)
  (when (in-allocator-p space address)
    (zerop (stratum-atomic-or (region-space-next-marks space) (%grain-idx space address) 1))))

(defun region-clear-next-marks (space)
  (reset-shared-stratum (region-space-next-marks space)))

(defun region-flip-marks (space)
  (let ((pair (region-space-mark-pair space)))
    (when (eq (stratum-phase (pair-front pair)) :open) (seal-stratum (pair-front pair)))
    (when (eq (stratum-phase (pair-back pair)) :open) (seal-stratum (pair-back pair)))
    (retire-stratum (pair-back pair))
    (flip-stratum pair)
    (reset-shared-stratum (pair-back pair))
    pair))
