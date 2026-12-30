(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v21 Three-Level Superblock Space Composed Over Pure Strata
;;;   - Block storage delegated to LINE-HOLE-STRATUM (STRATUM-RESERVE-BYTES)
;;;   - Lock-free pool/run claiming delegated to STRATUM-CLAIM-SET-BIT / CLEAR-BIT
;;;   - Non-atomic byte strata for blk-dirty, fine-metablocks, and GC-only mb-stale
;;;   - GC-exclusive remset strata: blk-points-to, blk-points-to-foreign,
;;;     blk-points-forward, mb-points-to, mb-points-to-foreign, optional sb-rc
;;;   - Every runtime class <= 11 slots, ZERO spin-locks, ZERO forbidden RC!
;;; ---------------------------------------------------------------------------

;;; Polymorphic concurrent-cycle hooks (implemented by CLAIMORE-POLICY in mature.lisp)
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
;;;   state[0] = unused / reserved
;;;   state[1] = plain non-atomic SB selection rotor hint (zero global atomic bounces!)
;;;   state[2] = concurrent mature cycle active flag (0/1; 1 plain load in write barrier)
(defclass claimore-free-pool ()
  ((state         :type (simple-array (unsigned-byte 64) (3)) :initarg :state :reader %cfp-state)
   (bm-pool       :type simple-vector :initarg :bm-pool :reader %cfp-bm-pool)
   (bm-in-use     :type shared-host-bit-stratum :initarg :bm-in-use :reader %cfp-bm-in-use)
   (active-policy :initform nil :accessor %cfp-active-policy)))

;;; Superblock (9 slots — plain byte fine-metablocks & mb-stale, sharded lock-free free pool)
(defclass claimore-superblock ()
  ((index                :type fixnum :initarg :index :reader sb-index)
   (mb-start             :type fixnum :initarg :mb-start :reader sb-mb-start)
   (mb-count             :type fixnum :initarg :mb-count :reader sb-mb-count)
   (mb-occupied          :type shared-host-bit-stratum :initarg :mb-occupied :reader sb-mb-occupied)
   (fine-metablocks      :type host-byte-stratum :initarg :fine-metablocks :reader sb-fine-metablocks)
   (mb-stale             :type host-byte-stratum :initarg :mb-stale :reader sb-mb-stale)
   (mb-points-to         :type shared-bitmatrix-stratum :initarg :mb-points-to :reader sb-mb-points-to)
   (mb-points-to-foreign :type shared-host-bit-stratum :initarg :mb-points-to-foreign
                         :reader sb-mb-points-to-foreign)
   (free-blocks          :type shared-host-bit-stratum :initarg :free-blocks
                         :reader %sb-free-blocks)))

;;; Metablock (10 slots — plain non-atomic blk-dirty byte + GC-only remset strata)
(defclass claimore-metablock ()
  ((index                 :type fixnum :initarg :index :reader mb-index)
   (sb-index              :type fixnum :initarg :sb-index :reader mb-sb-index)
   (local-index           :type fixnum :initarg :local-index :reader mb-local-index)
   (block-start           :type fixnum :initarg :block-start :reader mb-block-start)
   (block-count           :type fixnum :initarg :block-count :reader mb-block-count)
   (blk-occupied          :type shared-host-bit-stratum :initarg :blk-occupied :reader mb-blk-occupied)
   (blk-dirty             :type host-byte-stratum :initarg :blk-dirty :reader mb-blk-dirty)
   (blk-points-to         :type shared-bitmatrix-stratum :initarg :blk-points-to :reader mb-blk-points-to)
   (blk-points-to-foreign :type shared-host-bit-stratum :initarg :blk-points-to-foreign
                          :reader mb-blk-points-to-foreign)
   (blk-points-forward    :type shared-host-bit-stratum :initarg :blk-points-forward
                          :reader mb-blk-points-forward)))

;;; Claimore Block (11 slots — delegates starts/lines/hole-carving to LINE-HOLE-STRATUM!)
(defclass claimore-block ()
  ((index         :type fixnum :initarg :index :reader block-index)
   (mb-index      :type fixnum :initarg :mb-index :reader block-mb-index)
   (sb-index      :type fixnum :initarg :sb-index :reader block-sb-index)
   (local-index   :type fixnum :initarg :local-index :reader block-local-index)
   (base          :type address :initarg :base :reader block-base)
   (limit         :type address-limit :initarg :limit :reader block-limit)
   (storage       :type line-hole-stratum :initarg :storage :reader block-storage)
   (role          :type symbol :initform :free :accessor block-role)
   (owner-nursery :initform nil :accessor block-owner-nursery)
   (large-span    :type fixnum :initform 0 :accessor block-large-span)
   (public-bits   :type shared-host-bit-stratum :initarg :public-bits :reader block-public-bits)))

(declaim (inline block-starts block-lines block-cursor (setf block-cursor)
                 block-allocated-objects (setf block-allocated-objects)))
(defun block-starts (blk) (line-hole-starts (block-storage blk)))
(defun block-lines (blk) (line-hole-lines (block-storage blk)))
(defun block-cursor (blk) (line-hole-cursor (block-storage blk)))
(defun (setf block-cursor) (addr blk) (setf (line-hole-cursor (block-storage blk)) addr))
(defun block-allocated-objects (blk) (line-hole-allocated-count (block-storage blk)))
(defun (setf block-allocated-objects) (val blk) (setf (line-hole-allocated-count (block-storage blk)) val))

(defclass superblock-space (allocator)
  ((geometry         :type claimore-geometry :initarg :geometry :reader %sbs-geom)
   (free-pool        :type claimore-free-pool :initarg :free-pool :reader %sbs-pool)
   (superblocks      :type simple-vector :initarg :superblocks :reader sb-space-superblocks)
   (metablocks       :type simple-vector :initarg :metablocks :reader sb-space-metablocks)
   (blocks           :type simple-vector :initarg :blocks :reader sb-space-blocks)
   (sb-rc            :type shared-host-word-stratum :initarg :sb-rc :reader sb-space-sb-rc)
   (nursery-matrices :type simple-vector :initarg :nursery-matrices :reader %sbs-nursery-matrices)))

;;; Geometry & typed vector accessors
(declaim (inline sb-space-block-shift sb-space-line-shift sb-space-grain-shift
                 sb-space-block-size sb-space-line-size sb-space-grain
                 sb-space-blocks-per-mb sb-space-mbs-per-sb sb-space-large-threshold
                 sb-space-block-count sb-space-free-count sb-space-sb-free-count
                 sb-space-block-index-of sb-space-block-of sb-space-line-of
                 sb-space-nursery-matrix blk-at mb-at sb-at))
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
  (let ((sbs (sb-space-superblocks s))
        (total 0))
    (declare (type simple-vector sbs) (type fixnum total))
    (dotimes (i (length sbs) total)
      (incf total (stratum-count-set (%sb-free-blocks (sb-at sbs i)))))))

(defun blk-at (vec idx) (declare (type simple-vector vec) (type fixnum idx)) (the claimore-block (svref vec idx)))
(defun mb-at (vec idx) (declare (type simple-vector vec) (type fixnum idx)) (the claimore-metablock (svref vec idx)))
(defun sb-at (vec idx) (declare (type simple-vector vec) (type fixnum idx)) (the claimore-superblock (svref vec idx)))

(defun sb-space-sb-free-count (space sb-index)
  (declare (type fixnum sb-index))
  (stratum-count-set (%sb-free-blocks (sb-at (sb-space-superblocks space) sb-index))))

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

;;; Single macro generator for all 3 hierarchy level iterators (zero copy-paste!)
(defmacro %define-space-iterator (macro-name vector-reader element-accessor)
  `(defmacro ,macro-name ((var space &optional result) &body body)
     (let ((vec (gensym "VEC")) (idx (gensym "I")))
       `(let ((,vec (,',vector-reader ,space)))
          (declare (type simple-vector ,vec))
          (dotimes (,idx (length ,vec) ,result)
            (let ((,var (,',element-accessor ,vec ,idx)))
              ,@body))))))

(%define-space-iterator do-blocks sb-space-blocks blk-at)
(%define-space-iterator do-metablocks sb-space-metablocks mb-at)
(%define-space-iterator do-superblocks sb-space-superblocks sb-at)

(defmacro do-block-starts ((obj-var space blk) &body body)
  "Iterate over every live object start in BLK without extra FUNCALL indirection."
  (let ((s (gensym "SPACE")) (b (gensym "BLK")) (model (gensym "MODEL"))
        (base (gensym "BASE")) (gshift (gensym "GSHIFT")) (idx (gensym "IDX")))
    `(let* ((,s ,space)
            (,b ,blk)
            (,model (allocator-model ,s))
            (,base (block-base ,b))
            (,gshift (sb-space-grain-shift ,s)))
       (flet ((visit-start (,idx)
                (let ((,obj-var (reference-at ,model (+ ,base (ash (the fixnum ,idx) ,gshift)))))
                  ,@body)))
         (declare (dynamic-extent #'visit-start))
         (stratum-map-set-range (block-starts ,b) 0
                                (stratum-cell-count (block-starts ,b))
                                #'visit-start)))))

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
           (pstate (make-array 3 :element-type '(unsigned-byte 64) :initial-element 0))
           (lang (or requests (make-quantized-requests grain grain (- limit base)))))
      (setf (aref pstate 0) (the (unsigned-byte 64) bcount))
      (dotimes (i nursery-matrix-pool)
        (setf (svref bm-pool i) (make-bitmatrix-stratum lpb lpb :shared-p t)))
      (dotimes (si sb-count)
        (let* ((ms (* si mbs-per-sb))
               (mc (min mbs-per-sb (- mb-count ms)))
               (sb-bcount (min blks-per-sb (- bcount (* si blks-per-sb))))
               (fblks (make-host-bit-stratum sb-bcount :shared-p t)))
          (dotimes (k sb-bcount) (stratum-atomic-or fblks k 1))
          (setf (svref sbs si)
                (make-instance 'claimore-superblock
                               :index si :mb-start ms :mb-count mc
                               :mb-occupied (make-host-bit-stratum mc :shared-p t)
                               :fine-metablocks (make-host-byte-stratum mc)
                               :mb-stale (make-host-byte-stratum mc)
                               :mb-points-to (make-bitmatrix-stratum mc mc :shared-p t)
                               :mb-points-to-foreign (make-host-bit-stratum mc :shared-p t)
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
                               :blk-dirty (make-host-byte-stratum bc)
                               :blk-points-to (make-bitmatrix-stratum bc bc :shared-p t)
                               :blk-points-to-foreign (make-host-bit-stratum bc :shared-p t)
                               :blk-points-forward (make-host-bit-stratum bc :shared-p t)))))
      (dotimes (bi bcount)
        (let* ((mi (floor bi blocks-per-mb))
               (mb (mb-at mbs mi))
               (bbase (+ base (* bi block-size))))
          (setf (svref blks bi)
                (make-instance 'claimore-block
                               :index bi :mb-index mi :sb-index (mb-sb-index mb)
                               :local-index (- bi (mb-block-start mb))
                               :base bbase :limit (+ bbase block-size)
                               :storage (make-line-hole-stratum bbase block-size gshift lshift)
                               :public-bits (make-host-bit-stratum gpb :shared-p t)))))
      (admit-allocator
       (make-instance 'superblock-space
                      :model model :base base :limit limit :requests lang
                      :geometry (make-instance 'claimore-geometry
                                               :block-shift bshift :line-shift lshift :grain-shift gshift
                                               :blocks-per-mb blocks-per-mb :mbs-per-sb mbs-per-sb
                                               :large-threshold (ash block-size -1))
                      :free-pool (make-instance 'claimore-free-pool
                                                :state pstate :bm-pool bm-pool :bm-in-use bm-in-use)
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
                     (stratum-charge (sb-mb-stale sb))
                     (stratum-charge (sb-mb-points-to sb))
                     (stratum-charge (sb-mb-points-to-foreign sb))
                     (stratum-charge (%sb-free-blocks sb)))))
    (do-metablocks (mb s)
      (incf total (+ (stratum-charge (mb-blk-occupied mb))
                     (stratum-charge (mb-blk-dirty mb))
                     (stratum-charge (mb-blk-points-to mb))
                     (stratum-charge (mb-blk-points-to-foreign mb))
                     (stratum-charge (mb-blk-points-forward mb)))))
    (do-blocks (b s total)
      (incf total (+ (stratum-charge (block-storage b))
                     (stratum-charge (block-public-bits b)))))))

;;; ---------------------------------------------------------------------------
;;; Hierarchy Normalization, Object Starts & DLG-r Publication Protocol
;;; ---------------------------------------------------------------------------
(defun sb-space-normalize-block (space blk)
  (if (eq (block-role blk) :large-cont)
      (let ((blks (sb-space-blocks space)))
        (or (loop for i of-type fixnum from (1- (block-index blk)) downto 0 do
              (let* ((b (blk-at blks i))
                     (role (block-role b)))
                (cond ((eq role :large-start) (return b))
                      ((not (eq role :large-cont)) (return blk)))))
            blk))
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
;;; CLOS Hierarchy Metadata Protocol (Dirtying, Staleness, GC-Only Remsets)
;;; ---------------------------------------------------------------------------
(defgeneric claimore-mark-block-dirty (space blk)
  (:documentation "Non-atomic dirty-byte set + Fine->Mature demotion for BLK."))
(defmethod claimore-mark-block-dirty ((space superblock-space) (blk claimore-block))
  (let ((mb (mb-at (sb-space-metablocks space) (block-mb-index blk)))
        (sb (sb-at (sb-space-superblocks space) (block-sb-index blk))))
    (setf (stratum-ref (mb-blk-dirty mb) (block-local-index blk)) 1
          (stratum-ref (sb-fine-metablocks sb) (mb-local-index mb)) 0)
    (values)))

(defgeneric claimore-bump-staleness (space sb mloc &optional delta)
  (:documentation "Saturating GC-only increment of MB staleness counter (0..255)."))
(defmethod claimore-bump-staleness ((space superblock-space) (sb claimore-superblock) mloc &optional (delta 1))
  (declare (ignore space) (type fixnum mloc delta))
  (let* ((st (sb-mb-stale sb))
         (cur (stratum-ref st mloc)))
    (when (< cur 255)
      (setf (stratum-ref st mloc) (min 255 (+ cur delta))))))

;;; ---------------------------------------------------------------------------
;;; Pooled Nursery Bitmatrix Lease/Return (Delegates to STRATUM-CLAIM-CLEAR-BIT)
;;; ---------------------------------------------------------------------------
(defun %lease-nursery-bm (space blk)
  (let* ((pool (%sbs-pool space))
         (lpb (stratum-cell-count (block-lines blk)))
         (bvec (%cfp-bm-pool pool))
         (idx (stratum-claim-clear-bit (%cfp-bm-in-use pool)))
         (bm (if idx
                 (or (svref bvec idx)
                     (setf (svref bvec idx) (make-bitmatrix-stratum lpb lpb :shared-p t)))
                 (make-bitmatrix-stratum lpb lpb :shared-p t))))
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
             (in-use (%cfp-bm-in-use pool)))
        (dotimes (i (length bvec))
          (when (eq (svref bvec i) bm)
            (memory-fence-primitive :release)
            (stratum-cas in-use i 1 0)
            (return)))))))

;;; ---------------------------------------------------------------------------
;;; Lock-Free Hierarchy Activation / Deactivation & Per-SB Sharded Free Pools
;;; ---------------------------------------------------------------------------
(defun %activate-block-hierarchy (space blk)
  (let* ((mb (mb-at (sb-space-metablocks space) (block-mb-index blk)))
         (sb (sb-at (sb-space-superblocks space) (block-sb-index blk)))
         (loc (block-local-index blk))
         (mloc (mb-local-index mb)))
    (claimore-mark-block-dirty space blk)
    (stratum-atomic-or (mb-blk-occupied mb) loc 1)
    (stratum-atomic-or (sb-mb-occupied sb) mloc 1)))

(defun %deactivate-block-hierarchy (space blk)
  (let* ((mb (mb-at (sb-space-metablocks space) (block-mb-index blk)))
         (sb (sb-at (sb-space-superblocks space) (block-sb-index blk)))
         (loc (block-local-index blk))
         (mloc (mb-local-index mb)))
    (setf (stratum-ref (mb-blk-dirty mb) loc) 0)
    (stratum-cas (mb-blk-points-to-foreign mb) loc 1 0)
    (stratum-cas (mb-blk-points-forward mb) loc 1 0)
    (bitmatrix-clear-row (mb-blk-points-to mb) loc)
    (stratum-cas (mb-blk-occupied mb) loc 1 0)
    (claimore-bump-staleness space sb mloc)
    (memory-fence-primitive :memory)
    (unless (stratum-next-set (mb-blk-occupied mb) 0)
      ;; Whole metablock appears empty — clear dead MB's own SB bits + Dekker re-check!
      (stratum-cas (sb-mb-occupied sb) mloc 1 0)
      (setf (stratum-ref (sb-fine-metablocks sb) mloc) 0
            (stratum-ref (sb-mb-stale sb) mloc) 0)
      (stratum-cas (sb-mb-points-to-foreign sb) mloc 1 0)
      (bitmatrix-clear-row (sb-mb-points-to sb) mloc)
      (memory-fence-primitive :memory)
      (when (stratum-next-set (mb-blk-occupied mb) 0)
        (stratum-atomic-or (sb-mb-occupied sb) mloc 1)))))

(defun %reset-block-state (space blk)
  (%return-nursery-bm space blk)
  (setf (block-role blk) :free
        (block-owner-nursery blk) nil
        (block-large-span blk) 0)
  (reset-shared-stratum (block-storage blk))
  (reset-shared-stratum (block-public-bits blk)))

(defun %sb-block-start (space si)
  (declare (type fixnum si))
  (* si (sb-space-blocks-per-mb space) (sb-space-mbs-per-sb space)))

(defun %sb-and-local-for-block (space bi)
  (declare (type fixnum bi))
  (let ((blks-per-sb (* (sb-space-blocks-per-mb space) (sb-space-mbs-per-sb space))))
    (multiple-value-bind (si loc) (floor bi blks-per-sb)
      (values (sb-at (sb-space-superblocks space) si) loc))))

(defun %claim-block-in-sb (space sb start-local end-local)
  "Lock-free claim of one free block in SB via STRATUM-CLAIM-SET-BIT (per-SB sharded, 0 free-counter atomics!)."
  (let ((loc (stratum-claim-set-bit (%sb-free-blocks sb) start-local end-local)))
    (when loc
      (+ (%sb-block-start space (sb-index sb)) (the fixnum loc)))))

(defun %claim-block-in-sb-smart (space sb role owner-nursery active-live-mbs)
  "MB-affinity lock-free block claim in SB (avoids mixing nursery/mature or unreached MBs)."
  (let* ((mbs (sb-space-metablocks space))
         (blks (sb-space-blocks space))
         (mb-occ (sb-mb-occupied sb))
         (ms (sb-mb-start sb))
         (mc (sb-mb-count sb))
         (sb-bstart (%sb-block-start space (sb-index sb))))
    (declare (type simple-vector mbs blks) (type fixnum ms mc sb-bstart))
    (dotimes (ml mc)
      (let* ((mi (+ ms ml))
             (mb (mb-at mbs mi))
             (lo (- (mb-block-start mb) sb-bstart))
             (hi (+ lo (mb-block-count mb)))
             (good-p
               (cond
                 ((zerop (stratum-ref mb-occ ml)) t)
                 ((eq role :nursery)
                  (let ((bs (mb-block-start mb)) (bc (mb-block-count mb)))
                    (loop for k below bc
                          always (let ((b (blk-at blks (+ bs k))))
                                   (or (eq (block-role b) :free)
                                       (and (eq (block-role b) :nursery)
                                            (eql (block-owner-nursery b) owner-nursery)))))))
                 (t
                  (and (or (null active-live-mbs) (= 1 (stratum-ref active-live-mbs mi)))
                       (let ((bs (mb-block-start mb)) (bc (mb-block-count mb)))
                         (loop for k below bc
                               never (eq (block-role (blk-at blks (+ bs k))) :nursery))))))))
        (when good-p
          (let ((bi (%claim-block-in-sb space sb lo hi)))
            (when bi (return-from %claim-block-in-sb-smart bi))))))
    (%claim-block-in-sb space sb 0 (stratum-cell-count (%sb-free-blocks sb)))))

(defun acquire-claimore-block (space &key (role :mature) owner-nursery preferred-mb strict-mb preferred-sb)
  "Lock-free block acquisition from per-SB sharded free pools; marks born-live during mature GC.
When STRICT-MB is true, fails cleanly with NIL if PREFERRED-MB has no free block."
  (let* ((pool (%sbs-pool space))
         (pstate (%cfp-state pool))
         (sbs (sb-space-superblocks space))
         (blks (sb-space-blocks space))
         (sb-count (length sbs))
         (pol (%cfp-active-policy pool))
         (active-live-mbs (when pol (%claimore-active-live-mbs pol)))
         (chosen-bi nil))
    (declare (type simple-vector sbs blks) (type fixnum sb-count))
    (when preferred-mb
      (let* ((sb (sb-at sbs (mb-sb-index preferred-mb)))
             (lo (- (mb-block-start preferred-mb) (%sb-block-start space (sb-index sb)))))
        (setf chosen-bi (%claim-block-in-sb space sb lo (+ lo (mb-block-count preferred-mb))))))
    (when (and strict-mb (null chosen-bi))
      (return-from acquire-claimore-block nil))
    (unless chosen-bi
      (let* ((hint (if preferred-sb
                       (the fixnum preferred-sb)
                       (let ((r (the fixnum (logand (aref pstate 1) #x3fffffff))))
                         (setf (aref pstate 1) (the (unsigned-byte 64) (1+ r)))
                         r)))
             (start-sb (mod hint sb-count)))
        (dotimes (off sb-count)
          (let* ((sb (sb-at sbs (mod (+ start-sb off) sb-count))))
            (when (stratum-next-set (%sb-free-blocks sb) 0)
              (let ((bi (%claim-block-in-sb-smart space sb role owner-nursery active-live-mbs)))
                (when bi (setf chosen-bi bi) (return))))))))
    (unless chosen-bi (return-from acquire-claimore-block nil))
    (let ((chosen (blk-at blks (the fixnum chosen-bi))))
      (%reset-block-state space chosen)
      (setf (block-owner-nursery chosen) owner-nursery)
      (when (eq role :nursery) (%lease-nursery-bm space chosen))
      (%activate-block-hierarchy space chosen)
      (setf (block-role chosen) role)
      chosen)))

(defun acquire-claimore-large-blocks (space bytes)
  "Lock-free contiguous multi-block acquisition across per-SB sharded free bitmaps."
  (declare (type fixnum bytes))
  (let* ((bsize (sb-space-block-size space))
         (needed (ceiling bytes bsize))
         (blks (sb-space-blocks space))
         (bcount (length blks)))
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
          (let ((claimed 0))
            (declare (type fixnum claimed))
            (dotimes (k needed)
              (multiple-value-bind (sb loc) (%sb-and-local-for-block space (+ run-start k))
                (if (nth-value 1 (stratum-cas (%sb-free-blocks sb) loc 1 0))
                    (incf claimed)
                    (return))))
            (if (= claimed needed)
                (progn
                  ;; Publish :LARGE-START first + :RELEASE fence BEFORE publishing :LARGE-CONT
                  ;; so concurrent SB-SPACE-NORMALIZE-BLOCK always sees a valid head block.
                  (let ((head (blk-at blks run-start)))
                    (%reset-block-state space head)
                    (setf (block-large-span head) needed)
                    (line-hole-mark-full! (block-storage head) bsize)
                    (%activate-block-hierarchy space head)
                    (setf (block-role head) :large-start))
                  (memory-fence-primitive :release)
                  (loop for k of-type fixnum from 1 below needed do
                    (let ((b (blk-at blks (+ run-start k))))
                      (%reset-block-state space b)
                      (setf (block-large-span b) 0)
                      (setf (line-hole-cursor (block-storage b)) (+ (block-base b) bsize))
                      (%activate-block-hierarchy space b)
                      (setf (block-role b) :large-cont)))
                  (adjust-allocated-count space 1)
                  (return-from acquire-claimore-large-blocks (blk-at blks run-start)))
                (progn
                  (dotimes (j claimed)
                    (multiple-value-bind (sb loc) (%sb-and-local-for-block space (+ run-start j))
                      (stratum-cas (%sb-free-blocks sb) loc 0 1)))
                  (setf scan (+ run-start claimed 1))))))))
    nil))

(defun release-claimore-block (space blk)
  "Lock-free block release straight back to its owning Superblock's sharded free pool."
  (let* ((blks (sb-space-blocks space))
         (bi (block-index blk))
         (span (if (eq (block-role blk) :large-start) (max 1 (block-large-span blk)) 1)))
    (declare (type fixnum bi span))
    ;; Clear :LARGE-CONT tails first + :RELEASE fence BEFORE clearing :LARGE-START
    ;; so concurrent SB-SPACE-NORMALIZE-BLOCK never walks past a freed head.
    (loop for k of-type fixnum from (1- span) downto 0 do
      (when (and (> span 1) (zerop k))
        (memory-fence-primitive :release))
      (let* ((idx (+ bi k))
             (b (blk-at blks idx)))
        (unless (eq (block-role b) :free)
          (let ((objs (block-allocated-objects b)))
            (setf (block-role b) :free)
            (when (plusp objs) (adjust-allocated-count space (- objs)))
            (retire-region (allocator-model space) (block-base b) (block-limit b))
            (%deactivate-block-hierarchy space b)
            (%reset-block-state space b)
            (memory-fence-primitive :release)
            (multiple-value-bind (sb loc) (%sb-and-local-for-block space idx)
              (stratum-cas (%sb-free-blocks sb) loc 0 1))))))))

;;; ---------------------------------------------------------------------------
;;; Block Reservation Delegated Directly to LINE-HOLE-STRATUM
;;; ---------------------------------------------------------------------------
(defun block-reserve-bytes (space blk bytes)
  "Reserve BYTES in BLK via LINE-HOLE-STRATUM's STRATUM-RESERVE-BYTES, then
record nursery multi-line spans or mark mature block dirty (plain byte stores)."
  (declare (type fixnum bytes))
  (multiple-value-bind (addr ok) (stratum-reserve-bytes (block-storage blk) bytes)
    (when ok
      (if (eq (block-role blk) :nursery)
          (let* ((off (- (the (unsigned-byte 64) addr) (block-base blk)))
                 (lshift (sb-space-line-shift space))
                 (lmask (1- (sb-space-line-size space)))
                 (l0 (ash off (- lshift)))
                 (l1 (ash (+ off bytes lmask) (- lshift))))
            (when (> l1 (1+ l0))
              (let ((lbm (sb-space-nursery-matrix space blk)))
                (when lbm
                  (loop for l of-type fixnum from (1+ l0) below l1 do
                    (bitmatrix-set-edge lbm l0 l))))))
          (claimore-mark-block-dirty space blk))
      (adjust-allocated-count space 1))
    (values addr ok)))

(defun %reserve-mature-bytes (space bytes)
  "Lock-free mature-space reservation (never reuses unreached sweep candidates mid-cycle)."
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
  (let* ((model (allocator-model space))
         (base (allocator-base space))
         (limit (allocator-limit space))
         (grain (sb-space-grain space))
         (gshift (sb-space-grain-shift space)))
    (when (>= cursor limit) (return-from next-allocated (values nil limit nil)))
    (let* ((start (max base cursor))
           (blks (sb-space-blocks space)))
      (loop for bi of-type fixnum from (sb-space-block-index-of space start) below (length blks) do
        (let ((b (blk-at blks bi)))
          (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
            (let* ((bbase (block-base b))
                   (sb0 (if (<= start bbase) 0 (ash (+ (- start bbase) (1- grain)) (- gshift))))
                   (hit (stratum-next-set (block-starts b) sb0)))
              (when hit
                (let ((addr (+ bbase (ash (the fixnum hit) gshift))))
                  (return-from next-allocated (values (reference-at model addr) (+ addr grain) t))))))))
      (values nil limit nil))))
