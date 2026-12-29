(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v21 Three-Level Superblock Space Over Pure Strata
;;;   100% Lock-Free, Per-Superblock Sharded Free Pools (Terabyte/NUMA-Ready!)
;;;   Every runtime standard-class <= 16 effective slots, ZERO spin-locks!
;;;   Permanent metadata ONLY from paper-v21/claimore-v21.md:
;;;     L1 (SB): mb-occupied, fine-metablocks, mb-points-to, mb-points-to-foreign,
;;;              per-SB sharded lock-free free-blocks + free-state, optional GC-only sb-rc
;;;     L2 (MB): blk-occupied, blk-points-to, blk-points-to-foreign, blk-points-forward,
;;;              NUMA-local blk-dirty-gen (for linearizable concurrent self-healing)
;;;     L3 (Blk): starts, lines (shared), public-bits (+ pooled 256x256 line matrix for :nursery)
;;;   EXPLICITLY ZERO block-rc, ZERO mb-external-sb-rc, ZERO from-other-*!
;;; ---------------------------------------------------------------------------

;;; Polymorphic concurrent-cycle hooks (implemented by CLAIMORE-POLICY in mature.lisp)
(defgeneric %claimore-mark-born-live (policy space blk))
(defmethod %claimore-mark-born-live (policy space blk)
  (declare (ignore policy space blk)) (values))

(defgeneric %claimore-barrier-on-edge (policy space src-blk dst-blk))
(defmethod %claimore-barrier-on-edge (policy space src-blk dst-blk)
  (declare (ignore policy space src-blk dst-blk)) (values))

(defgeneric %claimore-active-live-mbs (policy))
(defmethod %claimore-active-live-mbs (policy)
  (declare (ignore policy)) nil)

(defgeneric %claimore-reusable-mature-block-p (policy blk))
(defmethod %claimore-reusable-mature-block-p (policy blk)
  (declare (ignore policy blk)) t)

(defclass claimore-geometry ()
  ((block-shift     :type (integer 4 24) :initarg :block-shift :reader %cg-block-shift)
   (line-shift      :type (integer 2 16) :initarg :line-shift  :reader %cg-line-shift)
   (grain-shift     :type (integer 2 12) :initarg :grain-shift :reader %cg-grain-shift)
   (blocks-per-mb   :type fixnum :initarg :blocks-per-mb       :reader %cg-blocks-per-mb)
   (mbs-per-sb      :type fixnum :initarg :mbs-per-sb          :reader %cg-mbs-per-sb)
   (large-threshold :type fixnum :initarg :large-threshold     :reader %cg-large-threshold)))

;;; Lock-free global coordination record (4 slots, zero locks!):
;;;   state[0] = global atomic free-block count (sum of per-SB free counts)
;;;   state[1] = SB selection rotor for NUMA-spread allocation
;;;   bm-pool / bm-in-use = lock-free pooled 256x256 nursery line matrices
;;;   active-policy = active CLAIMORE-POLICY for born-live notification during mature cycles
(defclass claimore-free-pool ()
  ((state         :type (simple-array (unsigned-byte 64) (2)) :initarg :state :reader %cfp-state)
   (bm-pool       :type simple-vector :initarg :bm-pool :reader %cfp-bm-pool)
   (bm-in-use     :type shared-host-bit-stratum :initarg :bm-in-use :reader %cfp-bm-in-use)
   (active-policy :initform nil :accessor %cfp-active-policy)))

;;; Superblock (9 slots — owns its own NUMA-local lock-free sharded free-block pool!)
;;;   free-state[0] = free blocks in this SB; free-state[1] = local scan rotor
(defclass claimore-superblock ()
  ((index                :type fixnum :initarg :index :reader sb-index)
   (mb-start             :type fixnum :initarg :mb-start :reader sb-mb-start)
   (mb-count             :type fixnum :initarg :mb-count :reader sb-mb-count)
   (mb-occupied          :type shared-host-bit-stratum :initarg :mb-occupied :reader sb-mb-occupied)
   (fine-metablocks      :type shared-host-bit-stratum :initarg :fine-metablocks :reader sb-fine-metablocks)
   (mb-points-to         :type shared-bitmatrix-stratum :initarg :mb-points-to :reader sb-mb-points-to)
   (mb-points-to-foreign :type shared-host-bit-stratum :initarg :mb-points-to-foreign
                         :reader sb-mb-points-to-foreign)
   (free-state           :type (simple-array (unsigned-byte 64) (2)) :initarg :free-state
                         :reader %sb-free-state)
   (free-blocks          :type shared-host-bit-stratum :initarg :free-blocks
                         :reader %sb-free-blocks)))

;;; Metablock (10 slots — owns NUMA-local blk-dirty-gen for linearizable concurrent self-healing!)
(defclass claimore-metablock ()
  ((index                 :type fixnum :initarg :index :reader mb-index)
   (sb-index              :type fixnum :initarg :sb-index :reader mb-sb-index)
   (local-index           :type fixnum :initarg :local-index :reader mb-local-index)
   (block-start           :type fixnum :initarg :block-start :reader mb-block-start)
   (block-count           :type fixnum :initarg :block-count :reader mb-block-count)
   (blk-occupied          :type shared-host-bit-stratum :initarg :blk-occupied :reader mb-blk-occupied)
   (blk-points-to         :type shared-bitmatrix-stratum :initarg :blk-points-to :reader mb-blk-points-to)
   (blk-points-to-foreign :type shared-host-bit-stratum :initarg :blk-points-to-foreign
                          :reader mb-blk-points-to-foreign)
   (blk-points-forward    :type shared-host-bit-stratum :initarg :blk-points-forward
                          :reader mb-blk-points-forward)
   (blk-dirty-gen         :type shared-host-word-stratum :initarg :blk-dirty-gen
                          :reader mb-blk-dirty-gen)))

;;; Claimore Block (13 slots — atomic-words packs (cur-off<<32)|hlim-off & allocated-objects!)
(defconstant +blk-word-span+ 0)
(defconstant +blk-word-allocated+ 1)

(defun %make-block-atomic-words ()
  (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))

(defclass claimore-block ()
  ((index         :type fixnum :initarg :index :reader block-index)
   (mb-index      :type fixnum :initarg :mb-index :reader block-mb-index)
   (sb-index      :type fixnum :initarg :sb-index :reader block-sb-index)
   (local-index   :type fixnum :initarg :local-index :reader block-local-index)
   (base          :type address :initarg :base :reader block-base)
   (limit         :type address-limit :initarg :limit :reader block-limit)
   (atomic-words  :type (simple-array (unsigned-byte 64) (2)) :initarg :atomic-words
                  :reader %blk-atomic-words)
   (role          :type symbol :initform :free :accessor block-role)
   (owner-nursery :initform nil :accessor block-owner-nursery)
   (large-span    :type fixnum :initform 0 :accessor block-large-span)
   (starts        :type shared-host-bit-stratum :initarg :starts :reader block-starts)
   (lines         :type shared-host-bit-stratum :initarg :lines :reader block-lines)
   (public-bits   :type shared-host-bit-stratum :initarg :public-bits :reader block-public-bits)))

(declaim (inline %pack-block-span block-cursor (setf block-cursor)
                 %blk-hole-limit (setf %blk-hole-limit)
                 block-allocated-objects (setf block-allocated-objects)))

(defun %pack-block-span (cur-off hlim-off)
  (declare (type fixnum cur-off hlim-off))
  (logior (ash (the (unsigned-byte 32) cur-off) 32)
          (the (unsigned-byte 32) hlim-off)))

(defun block-cursor (blk)
  (+ (block-base blk) (ash (aref (%blk-atomic-words blk) +blk-word-span+) -32)))
(defun (setf block-cursor) (addr blk)
  (let* ((words (%blk-atomic-words blk))
         (cur-off (the fixnum (- addr (block-base blk)))))
    (loop
      (let* ((old (aref words +blk-word-span+))
             (hlim-off (logand old #xffffffff))
             (new (%pack-block-span cur-off hlim-off)))
        (when (= old (cas-u64-vector words +blk-word-span+ old new))
          (return addr))))))

(defun %blk-hole-limit (blk)
  (+ (block-base blk) (logand (aref (%blk-atomic-words blk) +blk-word-span+) #xffffffff)))
(defun (setf %blk-hole-limit) (addr blk)
  (let* ((words (%blk-atomic-words blk))
         (hlim-off (the fixnum (- addr (block-base blk)))))
    (loop
      (let* ((old (aref words +blk-word-span+))
             (cur-off (ash old -32))
             (new (%pack-block-span cur-off hlim-off)))
        (when (= old (cas-u64-vector words +blk-word-span+ old new))
          (return addr))))))

(defun block-allocated-objects (blk)
  (the fixnum (aref (%blk-atomic-words blk) +blk-word-allocated+)))
(defun (setf block-allocated-objects) (val blk)
  (setf (aref (%blk-atomic-words blk) +blk-word-allocated+) (the (unsigned-byte 64) val)))

(defclass superblock-space (allocator)
  ((geometry         :type claimore-geometry :initarg :geometry :reader %sbs-geom)
   (free-pool        :type claimore-free-pool :initarg :free-pool :reader %sbs-pool)
   (superblocks      :type simple-vector :initarg :superblocks :reader sb-space-superblocks)
   (metablocks       :type simple-vector :initarg :metablocks :reader sb-space-metablocks)
   (blocks           :type simple-vector :initarg :blocks :reader sb-space-blocks)
   (sb-rc            :type shared-host-word-stratum :initarg :sb-rc :reader sb-space-sb-rc)
   (nursery-matrices :type simple-vector :initarg :nursery-matrices :reader %sbs-nursery-matrices)))

;;; Geometry accessors
(declaim (inline sb-space-block-shift sb-space-line-shift sb-space-grain-shift
                 sb-space-block-size sb-space-line-size sb-space-grain
                 sb-space-blocks-per-mb sb-space-mbs-per-sb sb-space-large-threshold
                 sb-space-block-count sb-space-free-count sb-space-sb-free-count
                 sb-space-block-index-of sb-space-block-of
                 blk-at mb-at sb-at))
(defun sb-space-block-shift (s) (%cg-block-shift (%sbs-geom s)))
(defun sb-space-line-shift (s) (%cg-line-shift (%sbs-geom s)))
(defun sb-space-grain-shift (s) (%cg-grain-shift (%sbs-geom s)))
(defun sb-space-block-size (s) (ash 1 (the (integer 0 24) (sb-space-block-shift s))))
(defun sb-space-line-size (s) (ash 1 (the (integer 0 16) (sb-space-line-shift s))))
(defun sb-space-grain (s) (ash 1 (the (integer 0 12) (sb-space-grain-shift s))))
(defun sb-space-blocks-per-mb (s) (%cg-blocks-per-mb (%sbs-geom s)))
(defun sb-space-mbs-per-sb (s) (%cg-mbs-per-sb (%sbs-geom s)))
(defun sb-space-large-threshold (s) (%cg-large-threshold (%sbs-geom s)))
(defun sb-space-block-count (s) (length (the simple-vector (sb-space-blocks s))))
(defun sb-space-free-count (s)
  (the fixnum (aref (%cfp-state (%sbs-pool s)) 0)))
(defun blk-at (vec idx) (declare (type simple-vector vec) (type fixnum idx)) (the claimore-block (svref vec idx)))
(defun mb-at (vec idx) (declare (type simple-vector vec) (type fixnum idx)) (the claimore-metablock (svref vec idx)))
(defun sb-at (vec idx) (declare (type simple-vector vec) (type fixnum idx)) (the claimore-superblock (svref vec idx)))

(defun sb-space-sb-free-count (space sb-index)
  "O(1) lock-free per-Superblock free-block count."
  (declare (type fixnum sb-index))
  (the fixnum (aref (%sb-free-state (sb-at (sb-space-superblocks space) sb-index)) 0)))

(defun sb-space-block-index-of (space addr)
  (declare (type (unsigned-byte 64) addr))
  (ash (the fixnum (- addr (allocator-base space))) (- (sb-space-block-shift space))))

(defun sb-space-block-of (space addr)
  (declare (type (unsigned-byte 64) addr))
  (blk-at (sb-space-blocks space) (sb-space-block-index-of space addr)))

(defun sb-space-line-of (space blk addr)
  (declare (type (unsigned-byte 64) addr))
  (ash (the fixnum (- addr (block-base blk))) (- (sb-space-line-shift space))))

(defun sb-space-nursery-matrix (space blk)
  (svref (the simple-vector (%sbs-nursery-matrices space)) (block-index blk)))

(defmacro do-blocks ((var space &optional result) &body body)
  (let ((v (gensym "BLKS")) (i (gensym "I")))
    `(let ((,v (sb-space-blocks ,space)))
       (declare (type simple-vector ,v))
       (dotimes (,i (length ,v) ,result)
         (let ((,var (blk-at ,v ,i))) ,@body)))))

(defmacro do-metablocks ((var space &optional result) &body body)
  (let ((v (gensym "MBS")) (i (gensym "I")))
    `(let ((,v (sb-space-metablocks ,space)))
       (declare (type simple-vector ,v))
       (dotimes (,i (length ,v) ,result)
         (let ((,var (mb-at ,v ,i))) ,@body)))))

(defmacro do-superblocks ((var space &optional result) &body body)
  (let ((v (gensym "SBS")) (i (gensym "I")))
    `(let ((,v (sb-space-superblocks ,space)))
       (declare (type simple-vector ,v))
       (dotimes (,i (length ,v) ,result)
         (let ((,var (sb-at ,v ,i))) ,@body)))))

(defun make-superblock-space (model base limit &key (block-size 4096) (grain (max 16 (allocation-quantum model)))
                                                    (line-size nil) (blocks-per-mb 16) (mbs-per-sb 4)
                                                    (nursery-matrix-pool 8) requests)
  (let* ((lsize (or line-size (max grain (ash block-size -8))))
         (bshift (power-of-two-shift block-size))
         (lshift (power-of-two-shift lsize))
         (gshift (power-of-two-shift grain)))
    (unless (and (power-of-two-p block-size) (power-of-two-p lsize) (power-of-two-p grain)
                 (<= (allocation-quantum model) grain lsize block-size)
                 (<= (ash block-size (- lshift)) 256)
                 (plusp blocks-per-mb) (<= blocks-per-mb 256)
                 (plusp mbs-per-sb) (<= mbs-per-sb 256)
                 (zerop (logand base (1- block-size)))
                 (zerop (logand (- limit base) (1- block-size))))
      (error 'clamsara-error :message "Invalid Claimore SUPERBLOCK-SPACE geometry"))
    (let* ((bcount (exact-stride-index limit base block-size))
           (mb-count (ceiling bcount blocks-per-mb))
           (sb-count (ceiling mb-count mbs-per-sb))
           (blks-per-sb (* blocks-per-mb mbs-per-sb))
           (gpb (ash block-size (- gshift)))
           (lpb (ash block-size (- lshift)))
           (sbs (make-array sb-count))
           (mbs (make-array mb-count))
           (blks (make-array bcount))
           (bm-cap (max bcount nursery-matrix-pool))
           (bm-pool (make-array bm-cap :initial-element nil))
           (bm-in-use (make-host-bit-stratum bm-cap :shared-p t))
           (pstate (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
           (lang (or requests (make-quantized-requests grain grain (- limit base)))))
      (setf (aref pstate 0) (the (unsigned-byte 64) bcount)
            (aref pstate 1) 0)
      (dotimes (i nursery-matrix-pool)
        (setf (svref bm-pool i) (make-bitmatrix-stratum lpb lpb :shared-p t)))
      (dotimes (si sb-count)
        (let* ((ms (* si mbs-per-sb))
               (mc (min mbs-per-sb (- mb-count ms)))
               (sb-bstart (* si blks-per-sb))
               (sb-bcount (min blks-per-sb (- bcount sb-bstart)))
               (fstate (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
               (fblks (make-host-bit-stratum sb-bcount :shared-p t)))
          (setf (aref fstate 0) (the (unsigned-byte 64) sb-bcount)
                (aref fstate 1) 0)
          (dotimes (k sb-bcount) (stratum-atomic-or fblks k 1))
          (setf (svref sbs si)
                (make-instance 'claimore-superblock
                               :index si :mb-start ms :mb-count mc
                               :mb-occupied (make-host-bit-stratum mc :shared-p t)
                               :fine-metablocks (make-host-bit-stratum mc :shared-p t)
                               :mb-points-to (make-bitmatrix-stratum mc mc :shared-p t)
                               :mb-points-to-foreign (make-host-bit-stratum mc :shared-p t)
                               :free-state fstate
                               :free-blocks fblks))))
      (dotimes (mi mb-count)
        (let* ((si (floor mi mbs-per-sb))
               (mloc (- mi (* si mbs-per-sb)))
               (bs (* mi blocks-per-mb))
               (bc (min blocks-per-mb (- bcount bs))))
          (setf (svref mbs mi)
                (make-instance 'claimore-metablock
                               :index mi :sb-index si :local-index mloc
                               :block-start bs :block-count bc
                               :blk-occupied (make-host-bit-stratum bc :shared-p t)
                               :blk-points-to (make-bitmatrix-stratum bc bc :shared-p t)
                               :blk-points-to-foreign (make-host-bit-stratum bc :shared-p t)
                               :blk-points-forward (make-host-bit-stratum bc :shared-p t)
                               :blk-dirty-gen (make-host-word-stratum bc :shared-p t)))))
      (dotimes (bi bcount)
        (let* ((mi (floor bi blocks-per-mb))
               (mb (mb-at mbs mi))
               (bbase (+ base (* bi block-size))))
          (setf (svref blks bi)
                (make-instance 'claimore-block
                               :index bi :mb-index mi :sb-index (mb-sb-index mb)
                               :local-index (- bi (mb-block-start mb))
                               :base bbase :limit (+ bbase block-size)
                               :atomic-words (%make-block-atomic-words)
                               :starts (make-host-bit-stratum gpb :shared-p t)
                               :lines (make-host-bit-stratum lpb :shared-p t)
                               :public-bits (make-host-bit-stratum gpb :shared-p t)))))
      (admit-allocator
       (make-instance 'superblock-space
                      :model model :base base :limit limit :requests lang
                      :geometry (make-instance 'claimore-geometry
                                               :block-shift bshift :line-shift lshift :grain-shift gshift
                                               :blocks-per-mb blocks-per-mb :mbs-per-sb mbs-per-sb
                                               :large-threshold (ash block-size -1))
                      :free-pool (make-instance 'claimore-free-pool
                                                :state pstate
                                                :bm-pool bm-pool :bm-in-use bm-in-use)
                      :superblocks sbs :metablocks mbs :blocks blks
                      :sb-rc (make-host-word-stratum sb-count :shared-p t)
                      :nursery-matrices (make-array bcount :initial-element nil))))))

(defmethod allocator-start-stride ((s superblock-space)) (sb-space-grain s))
(defmethod allocation-capacity ((s superblock-space))
  (exact-stride-index (allocator-limit s) (allocator-base s) (sb-space-grain s)))
(defmethod space-charge ((s superblock-space))
  (let ((total (stratum-charge (sb-space-sb-rc s))))
    (do-superblocks (sb s)
      (incf total (+ (stratum-charge (sb-mb-occupied sb))
                     (stratum-charge (sb-fine-metablocks sb))
                     (stratum-charge (sb-mb-points-to sb))
                     (stratum-charge (sb-mb-points-to-foreign sb))
                     (stratum-charge (%sb-free-blocks sb)))))
    (do-metablocks (mb s)
      (incf total (+ (stratum-charge (mb-blk-occupied mb))
                     (stratum-charge (mb-blk-points-to mb))
                     (stratum-charge (mb-blk-points-to-foreign mb))
                     (stratum-charge (mb-blk-points-forward mb))
                     (stratum-charge (mb-blk-dirty-gen mb)))))
    (do-blocks (b s total)
      (incf total (+ (stratum-charge (block-starts b))
                     (stratum-charge (block-lines b))
                     (stratum-charge (block-public-bits b)))))))

(defun sb-space-normalize-block (space blk)
  (if (eq (block-role blk) :large-cont)
      (let ((blks (sb-space-blocks space)))
        (loop for i of-type fixnum from (1- (block-index blk)) downto 0 do
          (let ((b (blk-at blks i)))
            (when (eq (block-role b) :large-start) (return b))))
        blk)
      blk))

(defun sb-space-start-p (space addr)
  (declare (type (unsigned-byte 64) addr))
  (and (in-allocator-p space addr)
       (zerop (logand (- addr (allocator-base space)) (1- (sb-space-grain space))))
       (let ((b (sb-space-block-of space addr)))
         (and (not (eq (block-role b) :free))
              (not (eq (block-role b) :large-cont))
              (= 1 (stratum-ref (block-starts b)
                                (ash (- addr (block-base b)) (- (sb-space-grain-shift space)))))))))

(defmethod allocator-start-p ((s superblock-space) addr) (sb-space-start-p s addr))

(defmethod containing-object-start ((s superblock-space) interior-address)
  (declare (type (unsigned-byte 64) interior-address))
  (unless (in-allocator-p s interior-address)
    (return-from containing-object-start (values 0 nil)))
  (let* ((b (sb-space-normalize-block s (sb-space-block-of s interior-address)))
         (role (block-role b)))
    (cond
      ((eq role :free) (values 0 nil))
      ((eq role :large-start) (values (block-base b) t))
      (t
       (let* ((gshift (sb-space-grain-shift s))
              (idx (ash (- interior-address (block-base b)) (- gshift)))
              (hit (stratum-prev-set (block-starts b) 0 (1+ idx))))
         (if hit
             (values (+ (block-base b) (ash (the fixnum hit) gshift)) t)
             (values 0 nil)))))))

;;; Connect SUPERBLOCK-SPACE to CLAMSARA.PUBLICATION for Claimore+DLG-r!
(defmethod pub-owner-actor ((s superblock-space) addr)
  (when (in-allocator-p s addr)
    (let ((b (sb-space-normalize-block s (sb-space-block-of s addr))))
      (when (eq (block-role b) :nursery) (block-owner-nursery b)))))

(defmethod pub-in-private-p ((s superblock-space) addr)
  (not (null (pub-owner-actor s addr))))

(defmethod pub-object-public-p ((s superblock-space) addr)
  (or (null (pub-owner-actor s addr))
      (let ((b (sb-space-block-of s addr)))
        (= 1 (stratum-ref (block-public-bits b)
                          (ash (- addr (block-base b)) (- (sb-space-grain-shift s))))))))

(defmethod pub-mark-public ((s superblock-space) addr)
  (when (in-allocator-p s addr)
    (let ((b (sb-space-block-of s addr)))
      (zerop (stratum-atomic-or (block-public-bits b)
                                (ash (- addr (block-base b)) (- (sb-space-grain-shift s))) 1)))))

;;; ---------------------------------------------------------------------------
;;; Lock-Free Pooled Nursery Bitmatrix Lease/Return (Zero Spin-Locks!)
;;; ---------------------------------------------------------------------------
(defun %lease-nursery-bm (space blk)
  (let* ((pool (%sbs-pool space))
         (lpb (stratum-cell-count (block-lines blk)))
         (bvec (%cfp-bm-pool pool))
         (in-use (%cfp-bm-in-use pool))
         (cap (length bvec))
         (bm nil))
    (declare (type simple-vector bvec) (type fixnum cap))
    (let ((pos 0))
      (declare (type fixnum pos))
      (loop
        (let ((hit (stratum-next-clear in-use pos cap)))
          (unless hit (return))
          (let ((idx (the fixnum hit)))
            (if (nth-value 1 (stratum-cas in-use idx 0 1))
                (progn
                  (let ((existing (svref bvec idx)))
                    (if existing
                        (setf bm existing)
                        (let ((fresh (make-bitmatrix-stratum lpb lpb :shared-p t)))
                          (setf (svref bvec idx) fresh
                                bm fresh))))
                  (return))
                (setf pos (1+ idx)))))))
    (unless bm
      (setf bm (make-bitmatrix-stratum lpb lpb :shared-p t)))
    (reset-shared-stratum bm)
    (setf (svref (%sbs-nursery-matrices space) (block-index blk)) bm)
    bm))

(defun %return-nursery-bm (space blk)
  (let* ((mats (%sbs-nursery-matrices space))
         (bi (block-index blk))
         (bm (svref mats bi)))
    (when bm
      (setf (svref mats bi) nil)
      (reset-shared-stratum bm)
      (let* ((pool (%sbs-pool space))
             (bvec (%cfp-bm-pool pool))
             (in-use (%cfp-bm-in-use pool))
             (cap (length bvec)))
        (declare (type simple-vector bvec) (type fixnum cap))
        (dotimes (i cap)
          (when (eq (svref bvec i) bm)
            (memory-fence-primitive :release)
            (stratum-cas in-use i 1 0)
            (return)))))))

;;; ---------------------------------------------------------------------------
;;; Lock-Free Hierarchy Activation / Deactivation & Block Reset
;;; ---------------------------------------------------------------------------
(defun %activate-block-hierarchy (space blk)
  (let* ((mb (mb-at (sb-space-metablocks space) (block-mb-index blk)))
         (sb (sb-at (sb-space-superblocks space) (block-sb-index blk)))
         (loc (block-local-index blk))
         (mloc (mb-local-index mb)))
    (stratum-atomic-or (mb-blk-occupied mb) loc 1)
    (stratum-atomic-or (sb-mb-occupied sb) mloc 1)
    ;; Newly allocated block makes MB dirty (not Fine)
    (stratum-cas (sb-fine-metablocks sb) mloc 1 0)))

(defun %deactivate-block-hierarchy (space blk)
  (let* ((mb (mb-at (sb-space-metablocks space) (block-mb-index blk)))
         (sb (sb-at (sb-space-superblocks space) (block-sb-index blk)))
         (loc (block-local-index blk))
         (mloc (mb-local-index mb)))
    (stratum-cas (mb-blk-points-to-foreign mb) loc 1 0)
    (stratum-cas (mb-blk-points-forward mb) loc 1 0)
    (bitmatrix-clear-row (mb-blk-points-to mb) loc)
    (stratum-cas (mb-blk-occupied mb) loc 1 0)
    (memory-fence-primitive :memory)
    (unless (stratum-next-set (mb-blk-occupied mb) 0)
      ;; Whole metablock appears empty — clear SB bits then Dekker re-check against concurrent acquire!
      (stratum-cas (sb-mb-occupied sb) mloc 1 0)
      (stratum-cas (sb-fine-metablocks sb) mloc 1 0)
      (stratum-cas (sb-mb-points-to-foreign sb) mloc 1 0)
      (bitmatrix-clear-row (sb-mb-points-to sb) mloc)
      (memory-fence-primitive :memory)
      (when (stratum-next-set (mb-blk-occupied mb) 0)
        (stratum-atomic-or (sb-mb-occupied sb) mloc 1)))))

(defun %reset-block-state (space blk)
  (%return-nursery-bm space blk)
  (let ((words (%blk-atomic-words blk)))
    (setf (block-role blk) :free
          (block-owner-nursery blk) nil
          (block-large-span blk) 0
          (aref words +blk-word-span+) 0
          (aref words +blk-word-allocated+) 0))
  (reset-shared-stratum (block-starts blk))
  (reset-shared-stratum (block-lines blk))
  (reset-shared-stratum (block-public-bits blk)))

(defun %sb-block-start (space si)
  (declare (type fixnum si))
  (* si (sb-space-blocks-per-mb space) (sb-space-mbs-per-sb space)))

(defun %claim-block-in-sb (space sb start-local end-local)
  "Lock-free claim of one free block in SB's sharded free bitmap within [START-LOCAL, END-LOCAL)."
  (declare (type fixnum start-local end-local))
  (let* ((fblks (%sb-free-blocks sb))
         (fstate (%sb-free-state sb))
         (pstate (%cfp-state (%sbs-pool space)))
         (pos start-local))
    (declare (type fixnum pos))
    (loop while (< pos end-local) do
      (let ((hit (stratum-next-set fblks pos end-local)))
        (unless hit (return nil))
        (let ((loc (the fixnum hit)))
          (if (nth-value 1 (stratum-cas fblks loc 1 0))
              (progn
                (atomic-dec-u64 fstate 0)
                (atomic-dec-u64 pstate 0)
                (return (+ (%sb-block-start space (sb-index sb)) loc)))
              (setf pos (1+ loc))))))))

(defun %claim-block-in-sb-smart (space sb role owner-nursery active-live-mbs)
  "Lock-free MB-aware block claim in SB:
  Pass 1: Prefer an MB that is empty or (for :NURSERY) already holds OWNER-NURSERY's blocks,
          avoiding contaminating mature or unreached dead MBs during concurrent GC!
  Pass 2: Fallback to any free block in SB when no preferred MB has free space."
  (let* ((mbs (sb-space-metablocks space))
         (blks (sb-space-blocks space))
         (mb-occ (sb-mb-occupied sb))
         (ms (sb-mb-start sb))
         (mc (sb-mb-count sb))
         (sb-bstart (%sb-block-start space (sb-index sb))))
    (declare (type simple-vector mbs blks) (type fixnum ms mc sb-bstart))
    ;; Pass 1: clean affinity (empty MB, same-owner nursery MB, or already-live mature MB)
    (dotimes (ml mc)
      (let* ((mi (+ ms ml))
             (mb (mb-at mbs mi))
             (lo (- (mb-block-start mb) sb-bstart))
             (hi (+ lo (mb-block-count mb)))
             (empty-p (zerop (stratum-ref mb-occ ml)))
             (good-p
               (cond
                 (empty-p t)
                 ((eq role :nursery)
                  ;; Reuse an MB already holding this nursery's blocks (and no mature blocks)
                  (let ((bs (mb-block-start mb)) (bc (mb-block-count mb)) (ok t))
                    (dotimes (k bc ok)
                      (let ((b (blk-at blks (+ bs k))))
                        (unless (or (eq (block-role b) :free)
                                    (and (eq (block-role b) :nursery)
                                         (eql (block-owner-nursery b) owner-nursery)))
                          (setf ok nil)
                          (return))))))
                 (t
                  ;; :MATURE: avoid unreached MBs while a mature cycle is active, and avoid nursery MBs
                  (and (or (null active-live-mbs) (= 1 (stratum-ref active-live-mbs mi)))
                       (let ((bs (mb-block-start mb)) (bc (mb-block-count mb)) (ok t))
                         (dotimes (k bc ok)
                           (when (eq (block-role (blk-at blks (+ bs k))) :nursery)
                             (setf ok nil)
                             (return)))))))))
        (when good-p
          (let ((bi (%claim-block-in-sb space sb lo hi)))
            (when bi (return-from %claim-block-in-sb-smart bi))))))
    ;; Pass 2: fallback to any free block in SB
    (%claim-block-in-sb space sb 0 (stratum-cell-count (%sb-free-blocks sb)))))

(defun acquire-claimore-block (space &key (role :mature) owner-nursery preferred-mb preferred-sb)
  "100% lock-free block acquisition from per-Superblock sharded free pools.
Automatically marks newly acquired blocks born-live if a mature cycle is active."
  (let* ((pool (%sbs-pool space))
         (pstate (%cfp-state pool))
         (sbs (sb-space-superblocks space))
         (blks (sb-space-blocks space))
         (sb-count (length sbs))
         (pol (%cfp-active-policy pool))
         (active-live-mbs (when pol (%claimore-active-live-mbs pol)))
         (chosen-bi nil))
    (declare (type simple-vector sbs blks) (type fixnum sb-count))
    ;; 1. Preferred metablock (Map compaction packing or targeted tests)
    (when preferred-mb
      (let* ((sb (sb-at sbs (mb-sb-index preferred-mb)))
             (sb-bstart (%sb-block-start space (sb-index sb)))
             (lo (- (mb-block-start preferred-mb) sb-bstart))
             (hi (+ lo (mb-block-count preferred-mb))))
        (setf chosen-bi (%claim-block-in-sb space sb lo hi))))
    ;; 2. Per-SB sharded lock-free claim starting at PREFERRED-SB or rotor (NUMA-local!)
    (unless chosen-bi
      (let ((start-sb (if preferred-sb
                          (mod (the fixnum preferred-sb) sb-count)
                          (mod (the fixnum (atomic-inc-u64 pstate 1)) sb-count))))
        (declare (type fixnum start-sb))
        (dotimes (off sb-count)
          (let* ((si (mod (+ start-sb off) sb-count))
                 (sb (sb-at sbs si))
                 (fstate (%sb-free-state sb)))
            (when (plusp (aref fstate 0))
              (let ((bi (%claim-block-in-sb-smart space sb role owner-nursery active-live-mbs)))
                (when bi
                  (setf chosen-bi bi)
                  (return))))))))
    (unless chosen-bi (return-from acquire-claimore-block nil))
    (let ((chosen (blk-at blks (the fixnum chosen-bi))))
      (%reset-block-state space chosen)
      (setf (block-owner-nursery chosen) owner-nursery)
      (when (eq role :nursery)
        (%lease-nursery-bm space chosen))
      (%activate-block-hierarchy space chosen)
      ;; Born-live registration BEFORE publishing role if a mature cycle is active!
      (let ((pol (%cfp-active-policy pool)))
        (when pol (%claimore-mark-born-live pol space chosen)))
      (memory-fence-primitive :release)
      (setf (block-role chosen) role)
      (memory-fence-primitive :release)
      chosen)))

(defun %sb-and-local-for-block (space bi)
  (declare (type fixnum bi))
  (let* ((blks-per-sb (* (sb-space-blocks-per-mb space) (sb-space-mbs-per-sb space))))
    (multiple-value-bind (si loc) (floor bi blks-per-sb)
      (values (sb-at (sb-space-superblocks space) si) loc))))

(defun acquire-claimore-large-blocks (space bytes)
  "100% lock-free contiguous multi-block acquisition across per-SB sharded free bitmaps."
  (declare (type fixnum bytes))
  (let* ((bsize (sb-space-block-size space))
         (needed (ceiling bytes bsize))
         (blks (sb-space-blocks space))
         (bcount (length blks))
         (pool (%sbs-pool space))
         (pstate (%cfp-state pool)))
    (declare (type fixnum bsize needed bcount))
    (when (or (<= needed 0) (> needed bcount))
      (return-from acquire-claimore-large-blocks nil))
    (let ((scan 0))
      (declare (type fixnum scan))
      (loop while (<= (+ scan needed) bcount) do
        (let ((run-start -1) (run-len 0))
          (declare (type fixnum run-start run-len))
          (loop for i of-type fixnum from scan below bcount do
            (multiple-value-bind (sb loc) (%sb-and-local-for-block space i)
              (if (= 1 (stratum-ref (%sb-free-blocks sb) loc))
                  (progn
                    (when (< run-start 0) (setf run-start i))
                    (incf run-len)
                    (when (= run-len needed) (return)))
                  (setf run-start -1 run-len 0))))
          (unless (= run-len needed) (return-from acquire-claimore-large-blocks nil))
          ;; Atomic CAS claim of [run-start, run-start + needed) with rollback
          (let ((claimed 0))
            (declare (type fixnum claimed))
            (dotimes (k needed)
              (multiple-value-bind (sb loc) (%sb-and-local-for-block space (+ run-start k))
                (if (nth-value 1 (stratum-cas (%sb-free-blocks sb) loc 1 0))
                    (incf claimed)
                    (return))))
            (if (= claimed needed)
                (let ((pol (%cfp-active-policy pool)))
                  (dotimes (k needed)
                    (multiple-value-bind (sb loc) (%sb-and-local-for-block space (+ run-start k))
                      (declare (ignore loc))
                      (atomic-dec-u64 (%sb-free-state sb) 0)
                      (atomic-dec-u64 pstate 0)))
                  (loop for k of-type fixnum from (1- needed) downto 0 do
                    (let* ((bi (+ run-start k))
                           (b (blk-at blks bi)))
                      (%reset-block-state space b)
                      (setf (block-large-span b) (if (zerop k) needed 0)
                            (aref (%blk-atomic-words b) +blk-word-span+)
                            (%pack-block-span bsize bsize))
                      (when (zerop k)
                        (stratum-atomic-or (block-starts b) 0 1)
                        (dotimes (l (stratum-cell-count (block-lines b)))
                          (stratum-atomic-or (block-lines b) l 1))
                        (setf (block-allocated-objects b) 1))
                      (%activate-block-hierarchy space b)
                      (when pol (%claimore-mark-born-live pol space b))
                      (memory-fence-primitive :release)
                      (setf (block-role b) (if (zerop k) :large-start :large-cont))
                      (memory-fence-primitive :release)))
                  (adjust-allocated-count space 1)
                  (return-from acquire-claimore-large-blocks (blk-at blks run-start)))
                (progn
                  (dotimes (j claimed)
                    (multiple-value-bind (sb loc) (%sb-and-local-for-block space (+ run-start j))
                      (stratum-cas (%sb-free-blocks sb) loc 0 1)))
                  (setf scan (+ run-start claimed 1))))))))
    nil))

(defun release-claimore-block (space blk)
  "100% lock-free block release straight back to its owning Superblock's sharded free bitmap."
  (let* ((pool (%sbs-pool space))
         (pstate (%cfp-state pool))
         (blks (sb-space-blocks space))
         (bi (block-index blk))
         (span (if (eq (block-role blk) :large-start) (max 1 (block-large-span blk)) 1)))
    (declare (type fixnum bi span))
    (dotimes (k span)
      (let* ((idx (+ bi k))
             (b (blk-at blks idx)))
        (unless (eq (block-role b) :free)
          (let ((objs (block-allocated-objects b)))
            ;; Hide block FIRST before clearing state
            (setf (block-role b) :free)
            (memory-fence-primitive :release)
            (when (plusp objs) (adjust-allocated-count space (- objs)))
            (retire-region (allocator-model space) (block-base b) (block-limit b))
            (%deactivate-block-hierarchy space b)
            (%reset-block-state space b)
            (memory-fence-primitive :release)
            (multiple-value-bind (sb loc) (%sb-and-local-for-block space idx)
              (when (nth-value 1 (stratum-cas (%sb-free-blocks sb) loc 0 1))
                (atomic-inc-u64 (%sb-free-state sb) 0)
                (atomic-inc-u64 pstate 0)))))))))

;;; ---------------------------------------------------------------------------
;;; 100% Lock-Free Immix Line-Hole Carving + Single-CAS Fast Bump
;;; ---------------------------------------------------------------------------
(defun %block-claim-lines-lock-free (lines total needed-lines)
  "Atomically claim a contiguous run of clear lines (>= NEEDED-LINES, up to chunk 16) in LINES."
  (declare (type fixnum total needed-lines))
  (let ((scan 0)
        (want (max needed-lines (min 16 total))))
    (declare (type fixnum scan want))
    (loop while (<= (+ scan needed-lines) total) do
      (let ((s (stratum-next-clear lines scan total)))
        (unless s (return (values nil 0)))
        (let* ((si (the fixnum s))
               (e (or (stratum-next-set lines si total) total))
               (avail (- (the fixnum e) si)))
          (declare (type fixnum si e avail))
          (if (< avail needed-lines)
              (setf scan e)
              (let ((claim-len (min avail want))
                    (claimed 0))
                (declare (type fixnum claim-len claimed))
                (dotimes (k claim-len)
                  (if (nth-value 1 (stratum-cas lines (+ si k) 0 1))
                      (incf claimed)
                      (return)))
                (if (>= claimed needed-lines)
                    (return-from %block-claim-lines-lock-free (values si (+ si claimed)))
                    (progn
                      (dotimes (j claimed)
                        (stratum-cas lines (+ si j) 1 0))
                      (setf scan (+ si claimed 1)))))))))
    (values nil 0)))

(defun block-reserve-bytes (space blk bytes)
  "100% lock-free bump allocation inside BLK, atomically carving recycled Immix line holes."
  (declare (type fixnum bytes))
  (let* ((words (%blk-atomic-words blk))
         (bbase (block-base blk))
         (gshift (sb-space-grain-shift space))
         (lshift (sb-space-line-shift space))
         (lmask (1- (sb-space-line-size space)))
         (lines (block-lines blk))
         (total (stratum-cell-count lines)))
    (declare (type (simple-array (unsigned-byte 64) (2)) words)
             (type fixnum gshift lshift lmask total))
    (flet ((finish-alloc (off)
             (declare (type fixnum off))
             (let ((addr (+ bbase off))
                   (gidx (ash off (- gshift)))
                   (l0 (ash off (- lshift)))
                   (l1 (ash (+ off bytes lmask) (- lshift))))
               (stratum-atomic-or (block-starts blk) gidx 1)
               ;; Link start line -> continuation lines in nursery line matrix for multi-line objects
               (when (and (> l1 (1+ l0)) (eq (block-role blk) :nursery))
                 (let ((lbm (sb-space-nursery-matrix space blk)))
                   (when lbm
                     (loop for l of-type fixnum from (1+ l0) below l1 do
                       (bitmatrix-set-edge lbm l0 l)))))
               (atomic-inc-u64 words +blk-word-allocated+)
               (adjust-allocated-count space 1)
               (values addr t))))
      (loop
        (let* ((w (aref words +blk-word-span+))
               (cur-off (ash w -32))
               (hlim-off (logand w #xffffffff))
               (next-off (+ cur-off bytes)))
          (declare (type fixnum cur-off hlim-off next-off))
          (if (<= next-off hlim-off)
              (let ((next-w (%pack-block-span next-off hlim-off)))
                (when (= w (cas-u64-vector words +blk-word-span+ w next-w))
                  (return (finish-alloc cur-off)))
                (spin-loop-hint))
              ;; Carve a fresh contiguous run of clear lines atomically!
              (let ((needed-lines (ash (+ bytes lmask) (- lshift))))
                (declare (type fixnum needed-lines))
                (multiple-value-bind (s e) (%block-claim-lines-lock-free lines total needed-lines)
                  (unless s (return (values nil nil)))
                  (let* ((off (ash (the fixnum s) lshift))
                         (end-off (ash (the fixnum e) lshift))
                         (rem-off (+ off bytes))
                         (new-w (%pack-block-span rem-off end-off)))
                    (declare (type fixnum off end-off rem-off))
                    ;; Try publishing remaining hole into span word; if raced, release unused full tail lines!
                    (unless (= w (cas-u64-vector words +blk-word-span+ w new-w))
                      (let ((used-end-line (ash (+ rem-off lmask) (- lshift))))
                        (loop for l of-type fixnum from used-end-line below (the fixnum e) do
                          (stratum-cas lines l 1 0))))
                    (return (finish-alloc off)))))))))))

(defun block-map-starts (space blk fn)
  "Invoke downward lexical closure FN(reference) on every live start in BLK."
  (let ((model (allocator-model space))
        (base (block-base blk))
        (gshift (sb-space-grain-shift space)))
    (flet ((visit-idx (idx)
             (funcall fn (reference-at model (+ base (ash (the fixnum idx) gshift))))))
      (declare (dynamic-extent #'visit-idx))
      (stratum-map-set-range (block-starts blk) 0 (stratum-cell-count (block-starts blk)) #'visit-idx))))

(defun %reserve-mature-bytes (space bytes)
  "Lock-free mature-space reservation (works STW-free & under concurrent nurseries).
During an active mature cycle, never reuses unreached sweep-candidate blocks!"
  (declare (type fixnum bytes))
  (when (> bytes (sb-space-large-threshold space))
    (let ((hb (acquire-claimore-large-blocks space bytes)))
      (return-from %reserve-mature-bytes (if hb (values (block-base hb) t) (values nil nil)))))
  (let ((pol (%cfp-active-policy (%sbs-pool space))))
    (dotimes (attempt 4 (values nil nil))
      (declare (ignorable attempt))
      (do-blocks (b space)
        (when (and (eq (block-role b) :mature)
                   (or (null pol) (%claimore-reusable-mature-block-p pol b)))
          (multiple-value-bind (a ok) (block-reserve-bytes space b bytes)
            (when ok (return-from %reserve-mature-bytes (values a t))))))
      (let ((fresh (acquire-claimore-block space :role :mature)))
        (unless fresh (return-from %reserve-mature-bytes (values nil nil)))
        (multiple-value-bind (a ok) (block-reserve-bytes space fresh bytes)
          (when ok (return-from %reserve-mature-bytes (values a t))))))))

(defmethod reserve ((space superblock-space) bytes &optional owner)
  (require-access (allocator-domain space) owner)
  (%reserve-mature-bytes space bytes))

(defmethod next-allocated ((space superblock-space) cursor)
  (let ((model (allocator-model space))
        (base (allocator-base space))
        (limit (allocator-limit space))
        (grain (sb-space-grain space))
        (gshift (sb-space-grain-shift space)))
    (when (>= cursor limit) (return-from next-allocated (values nil limit nil)))
    (let* ((start (max base cursor))
           (bi0 (sb-space-block-index-of space start))
           (blks (sb-space-blocks space)))
      (loop for bi of-type fixnum from bi0 below (length blks) do
        (let ((b (blk-at blks bi)))
          (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
            (let* ((bbase (block-base b))
                   (sb0 (if (<= start bbase) 0 (ash (+ (- start bbase) (1- grain)) (- gshift))))
                   (hit (stratum-next-set (block-starts b) sb0)))
              (when hit
                (let ((addr (+ bbase (ash (the fixnum hit) gshift))))
                  (return-from next-allocated (values (reference-at model addr) (+ addr grain) t))))))))
      (values nil limit nil))))
