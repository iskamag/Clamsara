(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v2 Generational Collector (paper-v16 + ~/src/vibe/bitmatrices)
;;;   - True zero-scan single-digit-microsecond MGC: barrier-maintained exact
;;;     256x256 conservative bitmatrices with diagonal-as-storage masking
;;;     (bitmatrices/c/peel.h), O(1) whole-block & O(dead-lines) line release
;;;   - Real 2-generation, 3-level hierarchy:
;;;       Nursery (thread-owned blocks) -> Promotion (age/escape) ->
;;;       Mature (Blocks -> Metablocks -> Superblocks + 64-bit external RC)
;;;   - Versioned Fine certificates (seal-generation, dirty-generation) with
;;;     immediate write-barrier demotion (Fine -> Mature)
;;;   - Proper Write Barrier (3-level bitmatrices, 64-bit RC, Fine demotion,
;;;     mature->nursery escape tracking) & Read Barrier (forwarding healing)
;;;   - Two-tier collection: MGC descending peeling + OVC compaction/promotion
;;;   - Zero dynamic allocation on write/read barriers & GC pauses; Snowgrave-closable
;;; ---------------------------------------------------------------------------

;;; 1. Exact 256x256 Bitmatrix & Descending Peel Kernel (bitmatrices/c/peel.h)
(defconstant +u64-all-ones+ #xffffffffffffffff)

(defclass bitmatrix-256 ()
  ((words :type (simple-array (unsigned-byte 64) (1024)) :initarg :words :reader bm-words)))

(defun make-bitmatrix-256 ()
  (make-instance 'bitmatrix-256
                 :words (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0)))

(defun bm-clear (bm)
  (fill (bm-words bm) 0)
  bm)

(defun bm4-set-bit (words idx)
  "Set bit IDX (0..255) in a 4x64-bit word array without boxing."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) words)
           (type (integer 0 255) idx))
  (let ((widx (ash idx -6))
        (mask (the (unsigned-byte 64) (ash 1 (logand idx 63)))))
    (declare (type (integer 0 3) widx) (type (unsigned-byte 64) mask))
    (setf (aref words widx) (logior (aref words widx) mask)))
  (values))

(defun bm4-clear-bit (words idx)
  "Clear bit IDX (0..255) in a 4x64-bit word array without boxing."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) words)
           (type (integer 0 255) idx))
  (let ((widx (ash idx -6))
        (mask (the (unsigned-byte 64) (ash 1 (logand idx 63)))))
    (declare (type (integer 0 3) widx) (type (unsigned-byte 64) mask))
    (setf (aref words widx) (logandc2 (aref words widx) mask)))
  (values))

(defun bm4-bit-p (words idx)
  "Test bit IDX (0..255) in a 4x64-bit word array without boxing."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) words)
           (type (integer 0 255) idx))
  (logbitp (logand idx 63) (aref words (ash idx -6))))

(defun bm4-empty-p (words)
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) words))
  (zerop (logior (aref words 0) (aref words 1) (aref words 2) (aref words 3))))

(defun bm4-copy (dst src)
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) dst src))
  (setf (aref dst 0) (aref src 0)
        (aref dst 1) (aref src 1)
        (aref dst 2) (aref src 2)
        (aref dst 3) (aref src 3))
  dst)

(defun bm-clear-row (bm row &key preserve-diagonal)
  (declare (optimize (speed 3) (safety 1)) (type (integer 0 255) row))
  (let* ((w (bm-words bm))
         (base (ash row 2))
         (diag-word (ash row -6))
         (diag-mask (the (unsigned-byte 64) (ash 1 (logand row 63))))
         (saved (if preserve-diagonal
                    (logand (aref (the (simple-array (unsigned-byte 64) (1024)) w) (+ base diag-word)) diag-mask)
                    0)))
    (declare (type (simple-array (unsigned-byte 64) (1024)) w)
             (type (integer 0 1023) base)
             (type (integer 0 3) diag-word)
             (type (unsigned-byte 64) diag-mask saved))
    (setf (aref w base) 0
          (aref w (+ base 1)) 0
          (aref w (+ base 2)) 0
          (aref w (+ base 3)) 0)
    (when (plusp saved)
      (setf (aref w (+ base diag-word)) saved)))
  bm)

(defun bm-clear-edges-preserving-diagonal (bm)
  (declare (optimize (speed 3) (safety 1)))
  (dotimes (row 256 bm)
    (bm-clear-row bm row :preserve-diagonal t)))

(defun bm-set-edge (bm src dst)
  "Record directed edge SRC -> DST (0..255). Never clobbers diagonal bit when SRC = DST."
  (declare (optimize (speed 3) (safety 1)) (type (integer 0 255) src dst))
  (unless (= src dst)
    (let* ((w (bm-words bm))
           (idx (+ (ash src 2) (ash dst -6)))
           (mask (the (unsigned-byte 64) (ash 1 (logand dst 63)))))
      (declare (type (simple-array (unsigned-byte 64) (1024)) w)
               (type (integer 0 1023) idx)
               (type (unsigned-byte 64) mask))
      (setf (aref w idx) (logior (aref w idx) mask))))
  bm)

(defun bm-edge-p (bm src dst)
  (declare (optimize (speed 3) (safety 1)) (type (integer 0 255) src dst))
  (if (= src dst)
      nil
      (let ((w (bm-words bm))
            (idx (+ (ash src 2) (ash dst -6))))
        (declare (type (simple-array (unsigned-byte 64) (1024)) w)
                 (type (integer 0 1023) idx))
        (logbitp (logand dst 63) (aref w idx)))))

(defun bm-diagonal-bit (bm idx)
  "Read diagonal-as-storage metadata bit IDX (bit IDX of row IDX)."
  (declare (optimize (speed 3) (safety 1)) (type (integer 0 255) idx))
  (let ((w (bm-words bm))
        (word-idx (+ (ash idx 2) (ash idx -6))))
    (declare (type (simple-array (unsigned-byte 64) (1024)) w)
             (type (integer 0 1023) word-idx))
    (if (logbitp (logand idx 63) (aref w word-idx)) 1 0)))

(defun bm-set-diagonal-bit (bm idx bit)
  "Write diagonal-as-storage metadata bit IDX (masked out during peeling)."
  (declare (optimize (speed 3) (safety 1)) (type (integer 0 255) idx) (type bit bit))
  (let* ((w (bm-words bm))
         (word-idx (+ (ash idx 2) (ash idx -6)))
         (mask (the (unsigned-byte 64) (ash 1 (logand idx 63)))))
    (declare (type (simple-array (unsigned-byte 64) (1024)) w)
             (type (integer 0 1023) word-idx)
             (type (unsigned-byte 64) mask))
    (setf (aref w word-idx)
          (if (zerop bit)
              (logandc2 (aref w word-idx) mask)
              (logior (aref w word-idx) mask))))
  bit)

(defun bm-column-nonempty-p (bm dst &key exclude-words (exclude -1) (limit 256) active-words)
  "Return T iff any row SRC < LIMIT (present in ACTIVE-WORDS if supplied, and not excluded
by EXCLUDE or EXCLUDE-WORDS) has an edge to DST."
  (declare (optimize (speed 3) (safety 1))
           (type (integer 0 255) dst)
           (type fixnum exclude)
           (type (integer 0 256) limit))
  (let* ((w (bm-words bm))
         (dw (ash dst -6))
         (dmask (the (unsigned-byte 64) (ash 1 (logand dst 63)))))
    (declare (type (simple-array (unsigned-byte 64) (1024)) w)
             (type (integer 0 3) dw)
             (type (unsigned-byte 64) dmask))
    (if active-words
        (let ((aw (the (simple-array (unsigned-byte 64) (4)) active-words)))
          (dotimes (wi 4 nil)
            (let* ((word (aref aw wi))
                   (ex (if exclude-words
                           (aref (the (simple-array (unsigned-byte 64) (4)) exclude-words) wi)
                           0))
                   (cand (logandc2 word ex)))
              (declare (type (unsigned-byte 64) word ex cand))
              (when (plusp cand)
                (let ((lo (ldb (byte 32 0) cand))
                      (hi (ldb (byte 32 32) cand))
                      (wbase (ash wi 6)))
                  (declare (type (unsigned-byte 32) lo hi) (type fixnum wbase))
                  (loop while (plusp lo) do
                    (let* ((lsb (logand lo (- lo)))
                           (row (+ wbase (1- (integer-length lsb)))))
                      (declare (type (unsigned-byte 32) lsb) (type fixnum row))
                      (setf lo (logand lo (1- lo)))
                      (when (and (< row limit) (/= row dst) (/= row exclude)
                                 (plusp (logand (aref w (+ (ash row 2) dw)) dmask)))
                        (return-from bm-column-nonempty-p t))))
                  (loop while (plusp hi) do
                    (let* ((lsb (logand hi (- hi)))
                           (row (+ wbase 32 (1- (integer-length lsb)))))
                      (declare (type (unsigned-byte 32) lsb) (type fixnum row))
                      (setf hi (logand hi (1- hi)))
                      (when (and (< row limit) (/= row dst) (/= row exclude)
                                 (plusp (logand (aref w (+ (ash row 2) dw)) dmask)))
                        (return-from bm-column-nonempty-p t)))))))))
        (dotimes (row limit nil)
          (unless (or (= row dst)
                      (= row exclude)
                      (and exclude-words
                           (logbitp (logand row 63)
                                    (aref (the (simple-array (unsigned-byte 64) (4)) exclude-words)
                                          (ash row -6)))))
            (when (plusp (logand (aref w (+ (ash row 2) dw)) dmask))
              (return t)))))))

(defun bm-peel-live-set (bm initial-words root-words out-words scratch-words &key (max-passes 256))
  "Exact descending fixed-point peel from INITIAL-WORDS | ROOT-WORDS matching bitmatrices/c/peel.h.
Masks each row's own identity diagonal bit so diagonal-as-storage metadata and self-loops never
sustain liveness. Zero-consing 64-bit unboxed loop; returns (VALUES OUT-WORDS PASSES)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) initial-words root-words out-words scratch-words)
           (type fixnum max-passes))
  (let ((words (bm-words bm)))
    (declare (type (simple-array (unsigned-byte 64) (1024)) words))
    (setf (aref out-words 0) (logior (aref initial-words 0) (aref root-words 0))
          (aref out-words 1) (logior (aref initial-words 1) (aref root-words 1))
          (aref out-words 2) (logior (aref initial-words 2) (aref root-words 2))
          (aref out-words 3) (logior (aref initial-words 3) (aref root-words 3)))
    (dotimes (pass max-passes (values out-words max-passes))
      (let ((s0 (aref root-words 0))
            (s1 (aref root-words 1))
            (s2 (aref root-words 2))
            (s3 (aref root-words 3)))
        (declare (type (unsigned-byte 64) s0 s1 s2 s3))
        (dotimes (w 4)
          (let ((a (aref out-words w)))
            (declare (type (unsigned-byte 64) a))
            (when (plusp a)
              (let ((lo (ldb (byte 32 0) a))
                    (hi (ldb (byte 32 32) a))
                    (wbase (ash w 6)))
                (declare (type (unsigned-byte 32) lo hi) (type fixnum wbase))
                (loop while (plusp lo) do
                  (let* ((lsb (logand lo (- lo)))
                         (b (1- (integer-length lsb)))
                         (row (+ wbase b))
                         (row-base (ash row 2))
                         (mask (the (unsigned-byte 64) (ash 1 b))))
                    (declare (type (unsigned-byte 32) lsb) (type fixnum b row row-base)
                             (type (unsigned-byte 64) mask))
                    (setf lo (logand lo (1- lo)))
                    (let ((v0 (aref words row-base))
                          (v1 (aref words (+ row-base 1)))
                          (v2 (aref words (+ row-base 2)))
                          (v3 (aref words (+ row-base 3))))
                      (declare (type (unsigned-byte 64) v0 v1 v2 v3))
                      (case w
                        (0 (setf v0 (logandc2 v0 mask)))
                        (1 (setf v1 (logandc2 v1 mask)))
                        (2 (setf v2 (logandc2 v2 mask)))
                        (3 (setf v3 (logandc2 v3 mask))))
                      (setf s0 (logior s0 v0)
                            s1 (logior s1 v1)
                            s2 (logior s2 v2)
                            s3 (logior s3 v3)))))
                (loop while (plusp hi) do
                  (let* ((lsb (logand hi (- hi)))
                         (b (+ 32 (1- (integer-length lsb))))
                         (row (+ wbase b))
                         (row-base (ash row 2))
                         (mask (the (unsigned-byte 64) (ash 1 b))))
                    (declare (type (unsigned-byte 32) lsb) (type fixnum b row row-base)
                             (type (unsigned-byte 64) mask))
                    (setf hi (logand hi (1- hi)))
                    (let ((v0 (aref words row-base))
                          (v1 (aref words (+ row-base 1)))
                          (v2 (aref words (+ row-base 2)))
                          (v3 (aref words (+ row-base 3))))
                      (declare (type (unsigned-byte 64) v0 v1 v2 v3))
                      (case w
                        (0 (setf v0 (logandc2 v0 mask)))
                        (1 (setf v1 (logandc2 v1 mask)))
                        (2 (setf v2 (logandc2 v2 mask)))
                        (3 (setf v3 (logandc2 v3 mask))))
                      (setf s0 (logior s0 v0)
                            s1 (logior s1 v1)
                            s2 (logior s2 v2)
                            s3 (logior s3 v3)))))))))
        (setf (aref scratch-words 0) s0
              (aref scratch-words 1) s1
              (aref scratch-words 2) s2
              (aref scratch-words 3) s3)
        (let* ((p0 (aref out-words 0)) (n0 (logand p0 s0))
               (p1 (aref out-words 1)) (n1 (logand p1 s1))
               (p2 (aref out-words 2)) (n2 (logand p2 s2))
               (p3 (aref out-words 3)) (n3 (logand p3 s3))
               (changed (logior (logxor p0 n0) (logxor p1 n1) (logxor p2 n2) (logxor p3 n3))))
          (declare (type (unsigned-byte 64) p0 p1 p2 p3 n0 n1 n2 n3 changed))
          (setf (aref out-words 0) n0
                (aref out-words 1) n1
                (aref out-words 2) n2
                (aref out-words 3) n3)
          (when (zerop changed)
            (return (values out-words (1+ pass)))))))))

(defun bm-reach-live-set (bm initial-words root-words out-words scratch-words)
  "Exact ascending rooted frontier closure (paper-v16:444-447 / bitmatrices delta_peel.c):
visits each reachable row AT MOST ONCE, intersects with INITIAL-WORDS, masks diagonal bits,
and reclaims unreachable cycles too. Zero-consing 64-bit unboxed loop; returns (VALUES OUT PASSES)."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (4)) initial-words root-words out-words scratch-words))
  (let ((words (bm-words bm)))
    (declare (type (simple-array (unsigned-byte 64) (1024)) words))
    (let ((o0 (logand (aref initial-words 0) (aref root-words 0)))
          (o1 (logand (aref initial-words 1) (aref root-words 1)))
          (o2 (logand (aref initial-words 2) (aref root-words 2)))
          (o3 (logand (aref initial-words 3) (aref root-words 3))))
      (declare (type (unsigned-byte 64) o0 o1 o2 o3))
      (setf (aref out-words 0) o0 (aref out-words 1) o1
            (aref out-words 2) o2 (aref out-words 3) o3
            (aref scratch-words 0) o0 (aref scratch-words 1) o1
            (aref scratch-words 2) o2 (aref scratch-words 3) o3))
    (loop for pass of-type fixnum from 1 to 256 do
      (let ((f0 (aref scratch-words 0))
            (f1 (aref scratch-words 1))
            (f2 (aref scratch-words 2))
            (f3 (aref scratch-words 3)))
        (declare (type (unsigned-byte 64) f0 f1 f2 f3))
        (when (zerop (logior f0 f1 f2 f3))
          (return (values out-words (1- pass))))
        (let ((s0 0) (s1 0) (s2 0) (s3 0))
          (declare (type (unsigned-byte 64) s0 s1 s2 s3))
          (dotimes (w 4)
            (let ((a (aref scratch-words w)))
              (declare (type (unsigned-byte 64) a))
              (when (plusp a)
                (let ((lo (ldb (byte 32 0) a))
                      (hi (ldb (byte 32 32) a))
                      (wbase (ash w 6)))
                  (declare (type (unsigned-byte 32) lo hi) (type fixnum wbase))
                  (loop while (plusp lo) do
                    (let* ((lsb (logand lo (- lo)))
                           (b (1- (integer-length lsb)))
                           (row-base (ash (+ wbase b) 2)))
                      (declare (type (unsigned-byte 32) lsb) (type fixnum b row-base))
                      (setf lo (logand lo (1- lo))
                            s0 (logior s0 (aref words row-base))
                            s1 (logior s1 (aref words (+ row-base 1)))
                            s2 (logior s2 (aref words (+ row-base 2)))
                            s3 (logior s3 (aref words (+ row-base 3))))))
                  (loop while (plusp hi) do
                    (let* ((lsb (logand hi (- hi)))
                           (b (+ 32 (1- (integer-length lsb))))
                           (row-base (ash (+ wbase b) 2)))
                      (declare (type (unsigned-byte 32) lsb) (type fixnum b row-base))
                      (setf hi (logand hi (1- hi))
                            s0 (logior s0 (aref words row-base))
                            s1 (logior s1 (aref words (+ row-base 1)))
                            s2 (logior s2 (aref words (+ row-base 2)))
                            s3 (logior s3 (aref words (+ row-base 3))))))))))
          (let ((nf0 (logandc2 (logand s0 (aref initial-words 0)) (aref out-words 0)))
                (nf1 (logandc2 (logand s1 (aref initial-words 1)) (aref out-words 1)))
                (nf2 (logandc2 (logand s2 (aref initial-words 2)) (aref out-words 2)))
                (nf3 (logandc2 (logand s3 (aref initial-words 3)) (aref out-words 3))))
            (declare (type (unsigned-byte 64) nf0 nf1 nf2 nf3))
            (setf (aref out-words 0) (logior (aref out-words 0) nf0)
                  (aref out-words 1) (logior (aref out-words 1) nf1)
                  (aref out-words 2) (logior (aref out-words 2) nf2)
                  (aref out-words 3) (logior (aref out-words 3) nf3)
                  (aref scratch-words 0) nf0
                  (aref scratch-words 1) nf1
                  (aref scratch-words 2) nf2
                  (aref scratch-words 3) nf3))))
      finally (return (values out-words 256)))))

;;; 2. 3-Level Hierarchical Claimore v2 Space (Blocks -> Metablocks -> Superblocks)
(defclass claimore-block ()
  ((index :type (and fixnum (integer 0 *)) :initarg :index :reader block-index)
   (mb-index :type (and fixnum (integer 0 *)) :initarg :mb-index :reader block-mb-index)
   (sb-index :type (and fixnum (integer 0 *)) :initarg :sb-index :reader block-sb-index)
   (local-index :type (and fixnum (integer 0 *)) :initarg :local-index :reader block-local-index)
   (base :type (unsigned-byte 64) :initarg :base :reader block-base)
   (limit :type (integer 0 #x10000000000000000) :initarg :limit :reader block-limit)
   (cursor :type (integer 0 #x10000000000000000) :initarg :cursor :accessor block-cursor)
   (role :type (member :free :nursery :mature :large-start :large-cont)
         :initform :free :accessor block-role)
   (owner-nursery :type t :initform nil :accessor block-owner-nursery)
   (age :type (and fixnum (integer 0 *)) :initform 0 :accessor block-age)
   (escaped-p :type boolean :initform nil :accessor block-escaped-p)
   (large-span :type (and fixnum (integer 0 *)) :initform 0 :accessor block-large-span)
   ;; Exact 64-bit off-heap incoming external reference count (cross-metablock edges)
   (external-rc :type (unsigned-byte 64) :initform 0 :accessor block-external-rc)
   ;; Exact outgoing cross-MB & cross-SB counts so zero-out-edge dead blocks/lines release in O(1)!
   (cross-mb-out-count :type (unsigned-byte 64) :initform 0 :accessor block-cross-mb-out-count)
   (cross-sb-out-count :type (unsigned-byte 64) :initform 0 :accessor block-cross-sb-out-count)
   ;; Versioned Fine certificate (valid iff (and (plusp seal) (= seal dirty)))
   (seal-generation :type (unsigned-byte 64) :initform 0 :accessor block-seal-generation)
   (dirty-generation :type (unsigned-byte 64) :initform 0 :accessor block-dirty-generation)
   ;; True iff an existing non-NIL pointer in this block was overwritten (needs refresh on global MGC)
   (deletion-dirty-p :type boolean :initform nil :accessor block-deletion-dirty-p)
   ;; Fast O(1) intra-block line occupancy & counts for zero-scan MGC line sweeping!
   (occupied-lines :type (simple-array (unsigned-byte 64) (4)) :initarg :occupied-lines
                   :reader block-occupied-lines)
   (line-live-counts :type (simple-array (unsigned-byte 16) (256)) :initarg :line-live-counts
                     :reader block-line-live-counts)
   (spanning-count :type (and fixnum (integer 0 *)) :initform 0 :accessor block-spanning-count)
   (allocated-objects :type (and fixnum (integer 0 *)) :initform 0 :accessor block-allocated-objects)
   (in-cset :type boolean :initform nil :accessor block-in-cset-p)
   (ovc-target :type boolean :initform nil :accessor block-ovc-target-p)
   (starts :type simple-bit-vector :initarg :starts :reader block-starts)
   (points-to :type bitmatrix-256 :initarg :points-to :reader block-points-to)))

(defun block-fine-valid-p (block)
  (let ((seal (block-seal-generation block)))
    (and (plusp seal) (= seal (block-dirty-generation block)))))

(defun block-mark-dirty (block)
  (incf (block-dirty-generation block))
  block)

(defclass claimore-metablock ()
  ((index :type (and fixnum (integer 0 *)) :initarg :index :reader mb-index)
   (sb-index :type (and fixnum (integer 0 *)) :initarg :sb-index :reader mb-sb-index)
   (local-index :type (and fixnum (integer 0 *)) :initarg :local-index :reader mb-local-index)
   (block-start :type (and fixnum (integer 0 *)) :initarg :block-start :reader mb-block-start)
   (block-count :type (and fixnum (integer 1 256)) :initarg :block-count :reader mb-block-count)
   (occupied-blocks :type (simple-array (unsigned-byte 64) (4)) :initarg :occupied-blocks
                    :reader mb-occupied-blocks)
   (points-to :type bitmatrix-256 :initarg :points-to :reader mb-points-to)))

(defclass claimore-superblock ()
  ((index :type (and fixnum (integer 0 *)) :initarg :index :reader sb-index)
   (mb-start :type (and fixnum (integer 0 *)) :initarg :mb-start :reader sb-mb-start)
   (mb-count :type (and fixnum (integer 1 256)) :initarg :mb-count :reader sb-mb-count)
   ;; Exact 64-bit off-heap incoming external RC from OTHER superblocks!
   (external-rc :type (unsigned-byte 64) :initform 0 :accessor sb-external-rc)
   (occupied-mbs :type (simple-array (unsigned-byte 64) (4)) :initarg :occupied-mbs
                 :reader sb-occupied-mbs)
   (points-to :type bitmatrix-256 :initarg :points-to :reader sb-points-to)))

(defclass claimore-space (allocator)
  ((block-size :type (and fixnum (integer 256 *)) :initarg :block-size :reader claimore-space-block-size)
   (block-shift :type (and fixnum (integer 8 *)) :initarg :block-shift :reader claimore-space-block-shift)
   (block-mask :type (and fixnum (integer 255 *)) :initarg :block-mask :reader claimore-space-block-mask)
   (grain :type (and fixnum (integer 8 *)) :initarg :grain :reader claimore-space-grain)
   (grain-shift :type (and fixnum (integer 3 *)) :initarg :grain-shift :reader claimore-space-grain-shift)
   (grain-mask :type (and fixnum (integer 7 *)) :initarg :grain-mask :reader claimore-space-grain-mask)
   (line-size :type (and fixnum (integer 8 *)) :initarg :line-size :reader claimore-space-line-size)
   (line-shift :type (and fixnum (integer 0 *)) :initarg :line-shift :reader claimore-space-line-shift)
   (grains-per-line :type (and fixnum (integer 1 *)) :initarg :grains-per-line :reader claimore-space-grains-per-line)
   (blocks-per-mb :type (and fixnum (integer 1 256)) :initarg :blocks-per-mb :reader claimore-space-blocks-per-mb)
   (mb-shift :type (and fixnum (integer 0 8)) :initarg :mb-shift :reader claimore-space-mb-shift)
   (mbs-per-sb :type (and fixnum (integer 1 256)) :initarg :mbs-per-sb :reader claimore-space-mbs-per-sb)
   (sb-shift :type (and fixnum (integer 0 8)) :initarg :sb-shift :reader claimore-space-sb-shift)
   (blocks :type simple-vector :initarg :blocks :reader claimore-space-blocks)
   (block-count :type (and fixnum (integer 2 *)) :initarg :block-count :reader claimore-space-block-count)
   (free-count :type (and fixnum (integer 0 *)) :initarg :free-count :accessor claimore-space-free-count)
   (metablocks :type simple-vector :initarg :metablocks :reader claimore-space-metablocks)
   (superblocks :type simple-vector :initarg :superblocks :reader claimore-space-superblocks)
   (large-threshold :type (and fixnum (integer 1 *)) :initarg :large-threshold
                    :reader claimore-space-large-threshold)))

(defun make-claimore-space (model base limit &key (block-size 4096)
                                                  (grain (max 16 (allocation-quantum model)))
                                                  (blocks-per-mb 16)
                                                  (mbs-per-sb 16)
                                                  large-threshold)
  (unless (and (power-of-two-p block-size)
               (>= block-size 256)
               (power-of-two-p grain)
               (power-of-two-p blocks-per-mb)
               (<= 1 blocks-per-mb 256)
               (power-of-two-p mbs-per-sb)
               (<= 1 mbs-per-sb 256)
               (<= (allocation-quantum model) grain block-size)
               (zerop (logand base (1- block-size)))
               (zerop (logand (- limit base) (1- block-size))))
    (error 'clamsara-error :message "Invalid Claimore space geometry"))
  (let* ((total-bytes (- limit base))
         (bshift (power-of-two-shift block-size))
         (gshift (power-of-two-shift grain))
         (bcount (ash total-bytes (- bshift)))
         (grains-per-block (ash block-size (- gshift)))
         (line-shift (max gshift (- bshift 8)))
         (line-size (ash 1 line-shift))
         (grains-per-line (ash line-size (- gshift)))
         (mb-shift (power-of-two-shift blocks-per-mb))
         (mb-count (ceiling bcount blocks-per-mb))
         (sb-shift (power-of-two-shift mbs-per-sb))
         (sb-count (ceiling mb-count mbs-per-sb))
         (lthresh (or large-threshold (ash block-size -1)))
         (blocks (make-array bcount :initial-element nil))
         (mbs (make-array mb-count :initial-element nil))
         (sbs (make-array sb-count :initial-element nil))
         (requests (make-quantized-requests grain grain total-bytes)))
    (unless (and (>= bcount 2) (<= grain lthresh block-size))
      (error 'clamsara-error :message "Claimore space requires >= 2 blocks and valid large threshold"))
    (dotimes (s sb-count)
      (let* ((mstart (ash s sb-shift))
             (mcnt (min mbs-per-sb (- mb-count mstart))))
        (setf (svref sbs s)
              (make-instance 'claimore-superblock
                             :index s :mb-start mstart :mb-count mcnt
                             :occupied-mbs (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
                             :points-to (make-bitmatrix-256)))))
    (dotimes (m mb-count)
      (let* ((bstart (ash m mb-shift))
             (cnt (min blocks-per-mb (- bcount bstart))))
        (setf (svref mbs m)
              (make-instance 'claimore-metablock
                             :index m
                             :sb-index (ash m (- sb-shift))
                             :local-index (logand m (1- mbs-per-sb))
                             :block-start bstart :block-count cnt
                             :occupied-blocks (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
                             :points-to (make-bitmatrix-256)))))
    (dotimes (i bcount)
      (let* ((bbase (+ base (ash i bshift)))
             (mi (ash i (- mb-shift)))
             (si (ash mi (- sb-shift))))
        (setf (svref blocks i)
              (make-instance 'claimore-block
                             :index i
                             :mb-index mi
                             :sb-index si
                             :local-index (logand i (1- blocks-per-mb))
                             :base bbase
                             :limit (+ bbase block-size)
                             :cursor bbase
                             :occupied-lines (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
                             :line-live-counts (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0)
                             :starts (make-array grains-per-block :element-type 'bit :initial-element 0)
                             :points-to (make-bitmatrix-256)))))
    (admit-allocator
     (make-instance 'claimore-space
                    :model model
                    :base base :limit limit
                    :requests requests
                    :block-size block-size :block-shift bshift :block-mask (1- block-size)
                    :grain grain :grain-shift gshift :grain-mask (1- grain)
                    :line-size line-size :line-shift line-shift :grains-per-line grains-per-line
                    :blocks-per-mb blocks-per-mb :mb-shift mb-shift
                    :mbs-per-sb mbs-per-sb :sb-shift sb-shift
                    :blocks blocks :block-count bcount :free-count bcount
                    :metablocks mbs :superblocks sbs
                    :large-threshold lthresh))))

(defmethod allocator-start-stride ((space claimore-space)) (claimore-space-grain space))
(defmethod allocation-capacity ((space claimore-space))
  (ash (- (allocator-limit space) (allocator-base space)) (- (claimore-space-grain-shift space))))
(defmethod reserve ((space claimore-space) bytes &optional owner)
  (declare (ignore bytes owner))
  (error 'clamsara-error :message "CLAIMORE-SPACE allocates via CLAIMORE-RESERVE"))

(defun claimore-block-index-of (space address)
  (declare (type (unsigned-byte 64) address))
  (ash (- address (allocator-base space)) (- (claimore-space-block-shift space))))

(defun claimore-block-of (space address)
  (svref (claimore-space-blocks space) (claimore-block-index-of space address)))

(defun claimore-line-of (space block address)
  (declare (type (unsigned-byte 64) address))
  (logand (ash (- address (block-base block)) (- (claimore-space-line-shift space))) 255))

(defun claimore-grain-index-of (space address)
  (declare (type (unsigned-byte 64) address))
  (ash (- address (allocator-base space)) (- (claimore-space-grain-shift space))))

(defun claimore-start-index-in-block (space block address)
  (declare (type (unsigned-byte 64) address))
  (ash (- address (block-base block)) (- (claimore-space-grain-shift space))))

(defun claimore-address-in-space-p (space address)
  (and (<= (allocator-base space) address) (< address (allocator-limit space))))

(defun claimore-block-start-p (space address)
  (when (claimore-address-in-space-p space address)
    (let* ((b (claimore-block-of space address))
           (role (block-role b)))
      (unless (or (eq role :free) (eq role :large-cont))
        (shift-start-p (block-starts b)
                       (block-base b) (block-limit b)
                       (claimore-space-grain-shift space)
                       (claimore-space-grain-mask space)
                       address)))))

(defmethod allocator-start-p ((space claimore-space) address)
  (claimore-block-start-p space address))

(defun claimore-set-start (space block address &optional (bytes 0))
  (let ((idx (claimore-start-index-in-block space block address))
        (starts (block-starts block)))
    (declare (type fixnum idx) (type simple-bit-vector starts))
    (when (zerop (sbit starts idx))
      (let* ((line (claimore-line-of space block address))
             (lcounts (block-line-live-counts block))
             (prev (aref lcounts line)))
        (declare (type (integer 0 255) line)
                 (type (simple-array (unsigned-byte 16) (256)) lcounts))
        (setf (sbit starts idx) 1
              (aref lcounts line) (1+ prev))
        (incf (block-allocated-objects block))
        (adjust-allocated-count space 1)
        (when (zerop prev)
          (bm4-set-bit (block-occupied-lines block) line)
          (bm-set-diagonal-bit (block-points-to block) line 1))
        (when (and (plusp bytes)
                   (/= line (claimore-line-of space block (+ address (1- bytes)))))
          (incf (block-spanning-count block))))))
  address)

(defun claimore-clear-start (space block address)
  (let ((idx (claimore-start-index-in-block space block address))
        (starts (block-starts block)))
    (declare (type fixnum idx) (type simple-bit-vector starts))
    (when (= 1 (sbit starts idx))
      (let* ((line (claimore-line-of space block address))
             (lcounts (block-line-live-counts block))
             (next (1- (aref lcounts line))))
        (declare (type (integer 0 255) line)
                 (type (simple-array (unsigned-byte 16) (256)) lcounts))
        (setf (sbit starts idx) 0
              (aref lcounts line) next)
        (decf (block-allocated-objects block))
        (adjust-allocated-count space -1)
        (when (zerop next)
          (bm4-clear-bit (block-occupied-lines block) line)
          (bm-set-diagonal-bit (block-points-to block) line 0)))))
  nil)

(defun claimore-normalize-block (space block)
  (if (eq (block-role block) :large-cont)
      (let ((blocks (claimore-space-blocks space))
            (idx (block-index block)))
        (loop for j from (1- idx) downto 0 do
          (let ((cand (svref blocks j)))
            (when (eq (block-role cand) :large-start)
              (return cand)))
          finally (error 'clamsara-error :message "Orphan :LARGE-CONT Claimore block")))
      block))

(defun claimore-activate-block-hierarchy (space block)
  "Mark BLOCK occupied in its metablock and superblock bitmatrices."
  (let* ((mb (svref (claimore-space-metablocks space) (block-mb-index block)))
         (sb (svref (claimore-space-superblocks space) (mb-sb-index mb)))
         (lidx (block-local-index block))
         (mlidx (mb-local-index mb)))
    (bm4-set-bit (mb-occupied-blocks mb) lidx)
    (bm-set-diagonal-bit (mb-points-to mb) lidx 1)
    (bm4-set-bit (sb-occupied-mbs sb) mlidx)
    (bm-set-diagonal-bit (sb-points-to sb) mlidx 1)))

(defun claimore-deactivate-block-hierarchy (space block)
  "Clear BLOCK from its metablock (and clear MB from its superblock if MB is now empty)."
  (let* ((mb (svref (claimore-space-metablocks space) (block-mb-index block)))
         (sb (svref (claimore-space-superblocks space) (mb-sb-index mb)))
         (lidx (block-local-index block))
         (mlidx (mb-local-index mb)))
    (bm4-clear-bit (mb-occupied-blocks mb) lidx)
    (bm-clear-row (mb-points-to mb) lidx)
    (when (bm4-empty-p (mb-occupied-blocks mb))
      (bm4-clear-bit (sb-occupied-mbs sb) mlidx)
      (bm-clear-row (sb-points-to sb) mlidx))))

(defun claimore-acquire-free-block (space role &key owner-nursery (age 0))
  (let ((blocks (claimore-space-blocks space)))
    (declare (type simple-vector blocks))
    (dotimes (i (length blocks) nil)
      (let ((b (svref blocks i)))
        (when (eq (block-role b) :free)
          (setf (block-role b) role
                (block-owner-nursery b) owner-nursery
                (block-age b) age
                (block-escaped-p b) nil
                (block-cursor b) (block-base b)
                (block-large-span b) 0
                (block-external-rc b) 0
                (block-cross-mb-out-count b) 0
                (block-cross-sb-out-count b) 0
                (block-seal-generation b) 0
                (block-dirty-generation b) 1
                (block-deletion-dirty-p b) nil
                (block-spanning-count b) 0
                (block-allocated-objects b) 0
                (block-in-cset-p b) nil
                (block-ovc-target-p b) nil)
          (fill (block-starts b) 0)
          (fill (block-occupied-lines b) 0)
          (fill (block-line-live-counts b) 0)
          (bm-clear (block-points-to b))
          (claimore-activate-block-hierarchy space b)
          (decf (claimore-space-free-count space))
          (return b))))))

(defun claimore-acquire-large-blocks (space bytes)
  (let* ((bsize (claimore-space-block-size space))
         (needed (ceiling bytes bsize))
         (blocks (claimore-space-blocks space))
         (n (length blocks))
         (run 0))
    (declare (type simple-vector blocks) (type fixnum bsize needed n run))
    (dotimes (i n (values nil nil))
      (if (eq (block-role (svref blocks i)) :free)
          (progn
            (incf run)
            (when (= run needed)
              (let* ((start-idx (- i needed -1))
                     (head (svref blocks start-idx)))
                (dotimes (k needed)
                  (let ((b (svref blocks (+ start-idx k))))
                    (setf (block-role b) (if (zerop k) :large-start :large-cont)
                          (block-owner-nursery b) nil
                          (block-age b) 0
                          (block-escaped-p b) nil
                          (block-cursor b) (if (zerop k)
                                               (min (block-limit b) (+ (block-base b) bytes))
                                               (block-limit b))
                          (block-large-span b) (if (zerop k) needed 0)
                          (block-external-rc b) 0
                          (block-cross-mb-out-count b) 0
                          (block-cross-sb-out-count b) 0
                          (block-seal-generation b) 0
                          (block-dirty-generation b) 1
                          (block-deletion-dirty-p b) nil
                          (block-spanning-count b) 0
                          (block-allocated-objects b) 0
                          (block-in-cset-p b) nil
                          (block-ovc-target-p b) nil)
                    (fill (block-starts b) 0)
                    (fill (block-occupied-lines b) 0)
                    (fill (block-line-live-counts b) 0)
                    (bm-clear (block-points-to b))
                    (claimore-activate-block-hierarchy space b)))
                (decf (claimore-space-free-count space) needed)
                (claimore-set-start space head (block-base head) (min bytes bsize))
                (return-from claimore-acquire-large-blocks (values head (block-base head))))))
          (setf run 0)))))

(defun claimore-release-block (space block)
  "Release BLOCK (or an entire :LARGE-START run) back to :FREE in O(1) without object scans."
  (let ((role (block-role block))
        (blocks (claimore-space-blocks space)))
    (unless (eq role :free)
      (let ((span (if (eq role :large-start) (max 1 (block-large-span block)) 1))
            (idx (block-index block)))
        (declare (type fixnum span idx))
        (dotimes (k span)
          (let ((b (svref blocks (+ idx k))))
            (when (plusp (block-allocated-objects b))
              (adjust-allocated-count space (- (block-allocated-objects b)))
              (setf (block-allocated-objects b) 0))
            (claimore-deactivate-block-hierarchy space b)
            ;; Note: starts/occupied-lines/line-live-counts/points-to are cleared lazily on acquire!
            (setf (block-role b) :free
                  (block-owner-nursery b) nil
                  (block-age b) 0
                  (block-escaped-p b) nil
                  (block-cursor b) (block-base b)
                  (block-large-span b) 0
                  (block-external-rc b) 0
                  (block-cross-mb-out-count b) 0
                  (block-cross-sb-out-count b) 0
                  (block-seal-generation b) 0
                  (block-dirty-generation b) 0
                  (block-deletion-dirty-p b) nil
                  (block-spanning-count b) 0
                  (block-in-cset-p b) nil
                  (block-ovc-target-p b) nil)
            (incf (claimore-space-free-count space))))))))

(defun claimore-block-bump-available (block)
  (- (block-limit block) (block-cursor block)))

(defun claimore-block-reserve (space block bytes)
  (let ((cur (block-cursor block)))
    (if (<= (+ cur bytes) (block-limit block))
        (progn
          (setf (block-cursor block) (+ cur bytes))
          (claimore-set-start space block cur bytes)
          (block-mark-dirty block)
          (values cur t))
        (values nil nil))))

(defmethod next-allocated ((space claimore-space) address)
  (let* ((base (allocator-base space))
         (limit (allocator-limit space))
         (grain (claimore-space-grain space))
         (gshift (claimore-space-grain-shift space))
         (bcount (claimore-space-block-count space))
         (blocks (claimore-space-blocks space))
         (cursor (max base (or address base))))
    (when (< cursor limit)
      (loop for bidx from (claimore-block-index-of space cursor) below bcount do
        (let* ((b (svref blocks bidx))
               (role (block-role b)))
          (unless (or (eq role :free) (eq role :large-cont))
            (let* ((bbase (block-base b))
                   (start-addr (max cursor bbase))
                   (sidx (ash (- start-addr bbase) (- gshift)))
                   (starts (block-starts b))
                   (hit (when (< sidx (length starts))
                          (position 1 starts :start sidx))))
              (when hit
                (let ((addr (+ bbase (ash hit gshift))))
                  (return-from next-allocated
                    (values (reference-at (allocator-model space) addr)
                            (+ addr grain) t)))))))))
    (values nil limit nil)))

;;; 3. Write & Read Barriers (3-level Bitmatrices + 64-bit External RC + Fine Demotion + Healing)
(defclass claimore-barrier (write-barrier)
  ((space :type claimore-space :initarg :space :reader claimore-barrier-space)
   (fine-demotions :type (integer 0 *) :initform 0 :accessor barrier-fine-demotions)))

(defun make-claimore-barrier (space)
  (unless (typep space 'claimore-space)
    (error 'clamsara-error :message "Claimore barrier requires a CLAIMORE-SPACE"))
  (make-instance 'claimore-barrier :allocator space :space space))

(defmethod barrier-covers-p ((barrier claimore-barrier) (allocator claimore-space))
  (eq (claimore-barrier-space barrier) allocator))
(defmethod barrier-covers-model-p ((barrier claimore-barrier) (model object-model))
  (eq (allocator-model (claimore-barrier-space barrier)) model))
(defmethod barrier-needs-old-value-p ((barrier claimore-barrier)) t)
(defmethod barrier-tier ((barrier claimore-barrier)) :inline-fast-path)
(defmethod barrier-fast-spec ((barrier claimore-barrier))
  '(:kind :claimore-3level-bitmatrix-rc :fine-demotion t :cross-mb-rc :u64))

(defun claimore-containing-object-start (space block interior-addr)
  "Find the exact start address of the object containing INTERIOR-ADDR inside BLOCK.
O(1) fast path when BLOCK has no multi-line spanning objects!"
  (declare (type (unsigned-byte 64) interior-addr))
  (when (zerop (block-spanning-count block))
    (return-from claimore-containing-object-start interior-addr))
  (let* ((bbase (block-base block))
         (gshift (claimore-space-grain-shift space))
         (idx (ash (- interior-addr bbase) (- gshift)))
         (starts (block-starts block))
         (hit (position 1 starts :from-end t :start 0 :end (min (1+ idx) (length starts)))))
    (declare (type fixnum gshift idx) (type simple-bit-vector starts))
    (if hit (+ bbase (ash hit gshift)) interior-addr)))

(defun claimore-record-edge (space src-addr dst-addr &key (update-rc t))
  "Record directed pointer edge SRC-ADDR -> DST-ADDR across all 3 Claimore v2 levels:
  1. Intra-block -> block-points-to[256][256]
  2. Intra-MB    -> mb-points-to[256][256]
  3. Intra-SB    -> sb-points-to[256][256] + block-external-rc / cross-mb-out-count
  4. Cross-SB    -> sb-external-rc + block-external-rc + cross-mb/sb-out-count
Also marks mature->nursery escape on DST-B for generational promotion."
  (declare (type (unsigned-byte 64) src-addr dst-addr))
  (when (and (claimore-address-in-space-p space src-addr)
             (claimore-address-in-space-p space dst-addr))
    (let* ((src-b (claimore-normalize-block space (claimore-block-of space src-addr)))
           (dst-b (claimore-normalize-block space (claimore-block-of space dst-addr))))
      (unless (or (eq (block-role src-b) :free) (eq (block-role dst-b) :free))
        ;; Generational escape: mature/large -> nursery pins & marks nursery block for promotion!
        (when (and (eq (block-role dst-b) :nursery)
                   (or (eq (block-role src-b) :mature) (eq (block-role src-b) :large-start)))
          (setf (block-escaped-p dst-b) t))
        (cond
          ;; Level 1: Intra-block edge -> exact 256x256 block-points-to
          ((eq src-b dst-b)
           (let ((src-line (if (zerop (block-spanning-count src-b))
                               (claimore-line-of space src-b src-addr)
                               (claimore-line-of space src-b
                                                 (claimore-containing-object-start space src-b src-addr))))
                 (dst-line (claimore-line-of space dst-b dst-addr)))
             (bm-set-edge (block-points-to src-b) src-line dst-line)))
          ;; Level 2: Intra-metablock cross-block edge -> exact 256x256 mb-points-to
          ((= (block-mb-index src-b) (block-mb-index dst-b))
           (let ((mb (svref (claimore-space-metablocks space) (block-mb-index src-b))))
             (bm-set-edge (mb-points-to mb) (block-local-index src-b) (block-local-index dst-b))))
          ;; Level 3: Intra-superblock cross-MB edge -> sb-points-to + block-external-rc!
          ((= (block-sb-index src-b) (block-sb-index dst-b))
           (let* ((mbs (claimore-space-metablocks space))
                  (src-mb (svref mbs (block-mb-index src-b)))
                  (dst-mb (svref mbs (block-mb-index dst-b)))
                  (sb (svref (claimore-space-superblocks space) (block-sb-index src-b))))
             (bm-set-edge (sb-points-to sb) (mb-local-index src-mb) (mb-local-index dst-mb)))
           (when update-rc
             (incf (block-external-rc dst-b))
             (incf (block-cross-mb-out-count src-b))))
          ;; Level 4: Cross-superblock edge -> 64-bit sb-external-rc + block-external-rc!
          (t
           (when update-rc
             (let ((dst-sb (svref (claimore-space-superblocks space) (block-sb-index dst-b))))
               (incf (sb-external-rc dst-sb))
               (incf (block-external-rc dst-b))
               (incf (block-cross-mb-out-count src-b))
               (incf (block-cross-sb-out-count src-b)))))))))
  (values))

(defun claimore-drop-edge-rc (space src-addr old-dst-addr)
  "Decrement exact 64-bit cross-MB / cross-SB external-rc and source out-counts."
  (declare (type (unsigned-byte 64) src-addr old-dst-addr))
  (when (and (claimore-address-in-space-p space src-addr)
             (claimore-address-in-space-p space old-dst-addr))
    (let* ((src-b (claimore-normalize-block space (claimore-block-of space src-addr)))
           (dst-b (claimore-normalize-block space (claimore-block-of space old-dst-addr))))
      (when (and (not (eq (block-role src-b) :free))
                 (not (eq (block-role dst-b) :free))
                 (/= (block-mb-index src-b) (block-mb-index dst-b)))
        (when (zerop (block-external-rc dst-b))
          (error 'clamsara-error :message "Claimore cross-MB block external-rc underflow"))
        (decf (block-external-rc dst-b))
        (when (plusp (block-cross-mb-out-count src-b))
          (decf (block-cross-mb-out-count src-b)))
        (when (/= (block-sb-index src-b) (block-sb-index dst-b))
          (let ((dst-sb (svref (claimore-space-superblocks space) (block-sb-index dst-b))))
            (when (zerop (sb-external-rc dst-sb))
              (error 'clamsara-error :message "Claimore cross-SB external-rc underflow"))
            (decf (sb-external-rc dst-sb))
            (when (plusp (block-cross-sb-out-count src-b))
              (decf (block-cross-sb-out-count src-b))))))))
  (values))

(defmethod record-reference-post-store ((barrier claimore-barrier) (model object-model)
                                        location old-value new-value)
  (let* ((space (claimore-barrier-space barrier))
         (src-addr (reference-location-address model location)))
    (when (claimore-address-in-space-p space src-addr)
      (let ((src-b (claimore-normalize-block space (claimore-block-of space src-addr))))
        ;; Demote Fine -> Mature immediately on any write!
        (when (block-fine-valid-p src-b)
          (incf (barrier-fine-demotions barrier)))
        (block-mark-dirty src-b)
        ;; Decrement external RC for overwritten cross-MB/SB reference and flag deletion-dirty!
        (multiple-value-bind (old-addr old-ptr) (reference-address model old-value)
          (when old-ptr
            (setf (block-deletion-dirty-p src-b) t)
            (claimore-drop-edge-rc space src-addr old-addr)))
        ;; Update 3-level bitmatrices + increment external RC for new reference.
        (multiple-value-bind (dst-addr dst-ptr) (reference-address model new-value)
          (when dst-ptr
            (claimore-record-edge space src-addr dst-addr :update-rc t))))))
  (values))

;;; Proper Claimore Read Barrier (forwarding healing + bitmatrix/RC maintenance!)
(defclass claimore-read-barrier (healing-read-barrier)
  ((claimore-space :type claimore-space :initarg :claimore-space :reader claimore-read-barrier-space)
   (heals :type (integer 0 *) :initform 0 :accessor claimore-read-barrier-heals)))

(defun make-claimore-read-barrier (claimore-space raw-memory-space)
  (unless (and (typep claimore-space 'claimore-space) (typep raw-memory-space 'memory-space))
    (error 'clamsara-error :message "Claimore read barrier requires CLAIMORE-SPACE and MEMORY-SPACE"))
  (make-instance 'claimore-read-barrier :space raw-memory-space :claimore-space claimore-space))

(defmethod barrier-tier ((barrier claimore-read-barrier)) :read-healing)
(defmethod barrier-fast-spec ((barrier claimore-read-barrier))
  '(:kind :claimore-healing-read-barrier :atomic-cas-heal t :updates-bitmatrix t))

(defmethod barrier-read ((barrier claimore-read-barrier) (model object-model) location)
  (let* ((mem (healing-barrier-space barrier))
         (cspace (claimore-read-barrier-space barrier))
         (addr (reference-location-address model location))
         (raw (if (typep mem 'atomic-memory)
                  (mem-atomic-load-u64 mem addr :acquire)
                  (mem-u64 mem addr))))
    (multiple-value-bind (target ptr) (reference-address model raw)
      (declare (ignore target))
      (if (not ptr)
          raw
          (multiple-value-bind (dest fwd) (forwarded-address model raw)
            (if (not fwd)
                raw
                (let ((healed (rebuild-reference model raw dest)))
                  (if (typep mem 'atomic-memory)
                      (multiple-value-bind (old won) (mem-cas-u64 mem addr raw healed :acq-rel)
                        (declare (ignore old))
                        (when won
                          (incf (claimore-read-barrier-heals barrier))
                          (when (claimore-address-in-space-p cspace addr)
                            (multiple-value-bind (oa op) (reference-address model raw)
                              (when op (claimore-drop-edge-rc cspace addr oa)))
                            (claimore-record-edge cspace addr dest :update-rc t))))
                      (progn
                        (setf (mem-u64 mem addr) healed)
                        (incf (claimore-read-barrier-heals barrier))
                        (when (claimore-address-in-space-p cspace addr)
                          (multiple-value-bind (oa op) (reference-address model raw)
                            (when op (claimore-drop-edge-rc cspace addr oa)))
                          (claimore-record-edge cspace addr dest :update-rc t))))
                  healed)))))))

;;; 4. Reusable Zero-Consing Visitors
(defclass claimore-edge-builder ()
  ((space :type claimore-space :initarg :space)
   (model :type object-model :initarg :model)
   (update-rc :type boolean :initform nil :accessor edge-builder-update-rc)))

(defmethod visit-reference ((v claimore-edge-builder) owner location)
  (let* ((model (slot-value v 'model))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when ptr
        (claimore-record-edge (slot-value v 'space)
                              (reference-location-address model location)
                              dst-addr
                              :update-rc (edge-builder-update-rc v))))
    val))

(defclass claimore-rc-dec-visitor ()
  ((space :type claimore-space :initarg :space)
   (model :type object-model :initarg :model)))

(defmethod visit-reference ((v claimore-rc-dec-visitor) owner location)
  (let* ((model (slot-value v 'model))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when ptr
        (claimore-drop-edge-rc (slot-value v 'space)
                               (reference-location-address model location)
                               dst-addr)))
    val))

(defclass claimore-root-marker ()
  ((space :type claimore-space :initarg :space)
   (model :type object-model :initarg :model)
   (block-roots :type simple-bit-vector :initarg :block-roots)
   (mb-roots :type simple-bit-vector :initarg :mb-roots)
   (sb-roots :type simple-bit-vector :initarg :sb-roots)
   (line-roots :type (simple-array (unsigned-byte 64) (4)) :initarg :line-roots)
   (target-block :type (or null claimore-block) :initform nil :accessor root-marker-target-block)))

(defmethod visitor-domain ((v claimore-root-marker))
  (allocator-domain (slot-value v 'space)))

(defmethod visit-reference ((v claimore-root-marker) owner location)
  (let* ((model (slot-value v 'model))
         (space (slot-value v 'space))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when (and ptr (claimore-address-in-space-p space addr))
        (let ((b (claimore-normalize-block space (claimore-block-of space addr))))
          (unless (eq (block-role b) :free)
            (setf (sbit (slot-value v 'block-roots) (block-index b)) 1
                  (sbit (slot-value v 'mb-roots) (block-mb-index b)) 1
                  (sbit (slot-value v 'sb-roots) (block-sb-index b)) 1)
            (when (eq b (root-marker-target-block v))
              (bm4-set-bit (slot-value v 'line-roots) (claimore-line-of space b addr)))))))
    val))

(defclass claimore-mark-visitor ()
  ((family :type claimore-collector :initarg :family)))

(defmethod visitor-domain ((v claimore-mark-visitor))
  (collector-domain (slot-value v 'family)))

(defmethod visit-reference ((v claimore-mark-visitor) owner location)
  (let* ((family (slot-value v 'family))
         (model (collector-model family))
         (val (load-reference owner location)))
    (multiple-value-bind (addr ptr) (reference-address model val)
      (when ptr
        (claimore-mark-address family addr)))
    val))

(defun scan-block-objects (space block visitor)
  "Zero-closure scan of every live start in BLOCK via MAP-OBJECT-REFERENCES."
  (let ((model (allocator-model space))
        (starts (block-starts block))
        (bbase (block-base block))
        (gshift (claimore-space-grain-shift space)))
    (declare (type simple-bit-vector starts) (type fixnum gshift))
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (map-object-references model (reference-at model (+ bbase (ash idx gshift))) visitor))))

(defun scan-block-line-objects (space block line visitor)
  "Scan only live starts inside LINE of BLOCK."
  (let* ((model (allocator-model space))
         (starts (block-starts block))
         (bbase (block-base block))
         (gshift (claimore-space-grain-shift space))
         (gpl (claimore-space-grains-per-line space))
         (s0 (* line gpl))
         (s1 (min (length starts) (+ s0 gpl))))
    (declare (type simple-bit-vector starts) (type fixnum gshift gpl s0 s1))
    (loop for idx = (position 1 starts :start s0 :end s1)
          then (position 1 starts :start (1+ idx) :end s1)
          while idx do
      (map-object-references model (reference-at model (+ bbase (ash idx gshift))) visitor))))

(defun claimore-rebuild-all-metadata (space edge-builder)
  "Rebuild exact 3-level bitmatrices, 64-bit block/SB external-rc, out-counts, line counts, and Fine seals."
  (let ((blocks (claimore-space-blocks space))
        (mbs (claimore-space-metablocks space))
        (sbs (claimore-space-superblocks space)))
    (dotimes (s (length sbs))
      (let ((sb (svref sbs s)))
        (setf (sb-external-rc sb) 0)
        (fill (sb-occupied-mbs sb) 0)
        (bm-clear (sb-points-to sb))))
    (dotimes (m (length mbs))
      (let ((mb (svref mbs m)))
        (fill (mb-occupied-blocks mb) 0)
        (bm-clear (mb-points-to mb))))
    (dotimes (i (length blocks))
      (let ((b (svref blocks i)))
        (setf (block-external-rc b) 0
              (block-cross-mb-out-count b) 0
              (block-cross-sb-out-count b) 0
              (block-deletion-dirty-p b) nil)
        (bm-clear (block-points-to b))
        (fill (block-occupied-lines b) 0)
        (fill (block-line-live-counts b) 0)
        (unless (eq (block-role b) :free)
          (claimore-activate-block-hierarchy space b))))
    (setf (edge-builder-update-rc edge-builder) t)
    (dotimes (i (length blocks))
      (let ((b (svref blocks i)))
        (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
          (let ((starts (block-starts b))
                (bbase (block-base b))
                (gshift (claimore-space-grain-shift space))
                (lcounts (block-line-live-counts b))
                (olines (block-occupied-lines b))
                (bm (block-points-to b)))
            (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                  while idx do
              (let ((line (claimore-line-of space b (+ bbase (ash idx gshift)))))
                (when (zerop (aref lcounts line))
                  (bm4-set-bit olines line)
                  (bm-set-diagonal-bit bm line 1))
                (incf (aref lcounts line)))))
          (scan-block-objects space b edge-builder)
          (when (or (eq (block-role b) :mature) (eq (block-role b) :large-start))
            (when (zerop (block-dirty-generation b))
              (setf (block-dirty-generation b) 1))
            (setf (block-seal-generation b) (block-dirty-generation b))))))
    (setf (edge-builder-update-rc edge-builder) nil)))

(defmethod initialize-write-barrier ((barrier claimore-barrier))
  (let* ((space (claimore-barrier-space barrier))
         (eb (make-instance 'claimore-edge-builder :space space :model (allocator-model space))))
    (claimore-rebuild-all-metadata space eb)))

;;; 5. Thread-Owned Nurseries (O(nursery blocks) Tracking!) & OVC Compaction Visitor
(defclass claimore-nursery ()
  ((id :initarg :id :reader nursery-id)
   (current-block :type (or null claimore-block) :initform nil :accessor nursery-current-block)
   (max-nursery-blocks :type fixnum :initarg :max-nursery-blocks :initform 4)
   ;; Preallocated O(nursery blocks) roster so nursery MGC NEVER scans the mature heap!
   (owned-blocks :type simple-vector :initarg :owned-blocks :accessor nursery-owned-blocks)
   (owned-count :type fixnum :initform 0 :accessor nursery-owned-count)
   (stop-owner :type t :initarg :stop-owner)
   (stop-scope :type t :initarg :stop-scope)
   (ovc-work :type (simple-array (unsigned-byte 64) (*)) :initarg :ovc-work)
   (ovc-work-count :type fixnum :initform 0)
   (ovc-work-overflow :type boolean :initform nil)
   (mgc-collections :type (integer 0 *) :initform 0 :reader nursery-mgc-collections)
   (ovc-collections :type (integer 0 *) :initform 0 :reader nursery-ovc-collections)
   (peeled-objects :type (integer 0 *) :initform 0 :reader nursery-peeled-objects)))

(defun make-claimore-nursery (id &key (max-nursery-blocks 4) (ovc-work-capacity 2048))
  (unless (and id (typep max-nursery-blocks 'fixnum) (plusp max-nursery-blocks)
               (typep ovc-work-capacity 'fixnum) (plusp ovc-work-capacity))
    (error 'clamsara-error :message "Claimore nursery requires non-NIL id and positive capacities"))
  (make-instance 'claimore-nursery
                 :id id
                 :max-nursery-blocks max-nursery-blocks
                 :owned-blocks (make-array (max 64 (* max-nursery-blocks 8)) :initial-element nil)
                 :stop-owner (cons :claimore-nursery id)
                 :stop-scope (list :entities (vector id))
                 :ovc-work (make-array ovc-work-capacity :element-type '(unsigned-byte 64)
                                       :initial-element 0)))

(defun nursery-track-block (nursery block)
  (let ((vec (nursery-owned-blocks nursery))
        (n (nursery-owned-count nursery)))
    (declare (type simple-vector vec) (type fixnum n))
    (dotimes (i n)
      (when (eq (svref vec i) block)
        (return-from nursery-track-block block)))
    (when (>= n (length vec))
      (let ((bigger (make-array (* 2 (length vec)) :initial-element nil)))
        (replace bigger vec :end1 n :end2 n)
        (setf vec bigger (nursery-owned-blocks nursery) bigger)))
    (setf (svref vec n) block
          (nursery-owned-count nursery) (1+ n))
    block))

(defun nursery-untrack-block (nursery block)
  (let ((vec (nursery-owned-blocks nursery))
        (n (nursery-owned-count nursery)))
    (declare (type simple-vector vec) (type fixnum n))
    (dotimes (i n)
      (when (eq (svref vec i) block)
        (let ((last (1- n)))
          (setf (svref vec i) (svref vec last)
                (svref vec last) nil
                (nursery-owned-count nursery) last))
        (return)))))

(defclass claimore-ovc-visitor ()
  ((family :type claimore-collector :initarg :family)
   (nursery :type (or null claimore-nursery) :initform nil :accessor ovc-visitor-nursery)))

(defmethod visitor-domain ((v claimore-ovc-visitor))
  (collector-domain (slot-value v 'family)))

;;; 6. Claimore v2 Generational Collector Family
(defclass claimore-collector (precise-collector)
  ((space :type claimore-space :initarg :space :reader claimore-space-of)
   (barrier :type claimore-barrier :initarg :barrier :reader claimore-barrier-of)
   (nurseries :type list :initform nil :reader claimore-nurseries)
   (current-mature :type (or null claimore-block) :initform nil :accessor claimore-current-mature)
   (tenuring-threshold :type (and fixnum (integer 1 *)) :initarg :tenuring-threshold :initform 2
                       :reader claimore-tenuring-threshold)
   (query-mode :type (member :peel :reach) :initarg :query-mode :initform :reach
               :reader claimore-query-mode)
   (peel-pass-limit :type (and fixnum (integer 1 256)) :initarg :peel-pass-limit :initform 256
                    :reader claimore-peel-pass-limit)
   ;; Preallocated scratch buffers (0 B consing per pause!)
   (mark-bits :type simple-bit-vector :initarg :mark-bits)
   (mark-work :type (simple-array (unsigned-byte 64) (*)) :initarg :mark-work)
   (mark-work-count :type fixnum :initform 0)
   (mark-work-overflow :type boolean :initform nil)
   (ovc-work :type (simple-array (unsigned-byte 64) (*)) :initarg :ovc-work)
   (ovc-work-count :type fixnum :initform 0)
   (ovc-work-overflow :type boolean :initform nil)
   (evac-failed-bits :type simple-bit-vector :initarg :evac-failed-bits)
   (evac-failed-any :type boolean :initform nil)
   (peel-init :type (simple-array (unsigned-byte 64) (4)) :initarg :peel-init)
   (peel-roots :type (simple-array (unsigned-byte 64) (4)) :initarg :peel-roots)
   (peel-out :type (simple-array (unsigned-byte 64) (4)) :initarg :peel-out)
   (peel-scratch :type (simple-array (unsigned-byte 64) (4)) :initarg :peel-scratch)
   (block-roots :type simple-bit-vector :initarg :block-roots)
   (mb-roots :type simple-bit-vector :initarg :mb-roots)
   (sb-roots :type simple-bit-vector :initarg :sb-roots)
   (mb-seen :type simple-bit-vector :initarg :mb-seen)
   (block-scratch :type simple-vector :initarg :block-scratch)
   ;; Reusable visitors
   (edge-builder :type t :initform nil)
   (rc-dec-visitor :type t :initform nil)
   (root-marker :type t :initform nil)
   (mark-visitor :type t :initform nil)
   (ovc-visitor :type t :initform nil)
   ;; Lifetime counters (unbounded non-negative integers)
   (mgc-pauses :type (integer 0 *) :initform 0 :reader claimore-mgc-pauses)
   (ovc-pauses :type (integer 0 *) :initform 0 :reader claimore-ovc-pauses)
   (mature-pauses :type (integer 0 *) :initform 0 :reader claimore-mature-pauses)
   (full-collections :type (integer 0 *) :initform 0 :reader claimore-full-collections)
   (blocks-peeled :type (integer 0 *) :initform 0 :reader claimore-blocks-peeled)
   (mbs-peeled :type (integer 0 *) :initform 0 :reader claimore-mbs-peeled)
   (promoted-objects :type (integer 0 *) :initform 0 :reader claimore-promoted-objects)
   (fine-skips :type (integer 0 *) :initform 0 :reader claimore-fine-skips)))

(defun claimore-fine-demotions (family)
  (barrier-fine-demotions (claimore-barrier-of family)))

(defun make-claimore-collector (space barrier &key (work-capacity 4096) (tenuring-threshold 2)
                                                   (query-mode :reach) (peel-pass-limit 256))
  (let* ((model (allocator-model space))
         (domain (allocator-domain space))
         (bcount (claimore-space-block-count space))
         (mcount (length (claimore-space-metablocks space)))
         (scount (length (claimore-space-superblocks space)))
         (block-roots (make-array bcount :element-type 'bit :initial-element 0))
         (mb-roots (make-array mcount :element-type 'bit :initial-element 0))
         (sb-roots (make-array scount :element-type 'bit :initial-element 0))
         (peel-roots (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
         (family (make-instance 'claimore-collector
                                :model model :domain domain
                                :space space :barrier barrier
                                :tenuring-threshold tenuring-threshold
                                :query-mode query-mode
                                :peel-pass-limit peel-pass-limit
                                :mark-bits (make-array (allocation-capacity space)
                                                       :element-type 'bit :initial-element 0)
                                :mark-work (make-array work-capacity :element-type '(unsigned-byte 64)
                                                       :initial-element 0)
                                :ovc-work (make-array work-capacity :element-type '(unsigned-byte 64)
                                                      :initial-element 0)
                                :evac-failed-bits (make-array (allocation-capacity space)
                                                              :element-type 'bit :initial-element 0)
                                :peel-init (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
                                :peel-roots peel-roots
                                :peel-out (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
                                :peel-scratch (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
                                :block-roots block-roots
                                :mb-roots mb-roots
                                :sb-roots sb-roots
                                :mb-seen (make-array mcount :element-type 'bit :initial-element 0)
                                :block-scratch (make-array bcount :initial-element nil))))
    (validate-binding family)
    (check-admitted-allocator family space)
    (unless (and (typep space 'claimore-space)
                 (typep model 'remembering-model)
                 (typep barrier 'claimore-barrier)
                 (eq (claimore-barrier-space barrier) space)
                 (eq barrier (model-write-barrier model))
                 (or (null (barrier-collector barrier))
                     (eq family (barrier-collector barrier))))
      (error 'clamsara-error :message "Incompatible or unbound Claimore space, model, or barrier"))
    (bind-collection-user space family t)
    (setf (barrier-collector barrier) family
          (slot-value family 'edge-builder) (make-instance 'claimore-edge-builder :space space :model model)
          (slot-value family 'rc-dec-visitor) (make-instance 'claimore-rc-dec-visitor :space space :model model)
          (slot-value family 'root-marker) (make-instance 'claimore-root-marker
                                                          :space space :model model
                                                          :block-roots block-roots
                                                          :mb-roots mb-roots
                                                          :sb-roots sb-roots
                                                          :line-roots peel-roots)
          (slot-value family 'mark-visitor) (make-instance 'claimore-mark-visitor :family family)
          (slot-value family 'ovc-visitor) (make-instance 'claimore-ovc-visitor :family family))
    family))

(defmethod collector-contains-start-p ((family claimore-collector) address)
  (claimore-block-start-p (claimore-space-of family) address))
(defmethod collector-live-count ((family claimore-collector))
  (allocated-count (claimore-space-of family)))
(defmethod major-collection-supported-p ((family claimore-collector)) t)
(defmethod distinct-major-collection-p ((family claimore-collector)) t)

(defun claimore-register-nursery (family nursery)
  (unless (and (typep family 'claimore-collector) (typep nursery 'claimore-nursery))
    (error 'clamsara-error :message "Expected CLAIMORE-COLLECTOR and CLAIMORE-NURSERY"))
  (when (find (nursery-id nursery) (claimore-nurseries family) :key #'nursery-id :test #'eql)
    (error 'clamsara-error :message "Duplicate Claimore nursery id"))
  (push nursery (slot-value family 'nurseries))
  nursery)

(defun claimore-find-nursery-by-id (family nid)
  (dolist (n (claimore-nurseries family) nil)
    (when (eql (nursery-id n) nid)
      (return n))))

(defun claimore-promote-block (family block)
  "Zero-copy O(1) promotion of a whole :NURSERY block into the :MATURE generation."
  (when (eq (block-role block) :nursery)
    (let ((n (claimore-find-nursery-by-id family (block-owner-nursery block))))
      (when n
        (nursery-untrack-block n block)
        (when (eq (nursery-current-block n) block)
          (setf (nursery-current-block n) nil))))
    (setf (block-role block) :mature
          (block-owner-nursery block) nil
          (block-escaped-p block) nil)
    (incf (slot-value family 'promoted-objects) (block-allocated-objects block)))
  block)

(defun claimore-reserve (family nursery bytes &key allow-grow)
  "Reserve BYTES in NURSERY (or directly in shared mature/large blocks when NURSERY is NIL)."
  (let* ((space (claimore-space-of family))
         (domain (collector-domain family))
         (gmask (claimore-space-grain-mask space)))
    (require-access domain nil)
    (when (and nursery (typep domain 'scoped-protection-domain))
      (require-entity-access domain (nursery-id nursery)))
    (unless (and (typep bytes 'fixnum) (plusp bytes) (zerop (logand bytes gmask)))
      (error 'clamsara-error :message "Invalid Claimore allocation extent"))
    (cond
      ((> bytes (claimore-space-large-threshold space))
       (multiple-value-bind (head addr) (claimore-acquire-large-blocks space bytes)
         (if head (values addr t) (values nil nil))))
      (nursery
       (let ((nid (nursery-id nursery))
             (cur (nursery-current-block nursery)))
         (when (and cur (eq (block-role cur) :nursery)
                    (eql (block-owner-nursery cur) nid)
                    (<= bytes (claimore-block-bump-available cur)))
           (return-from claimore-reserve (claimore-block-reserve space cur bytes)))
         (when (or allow-grow
                   (< (nursery-owned-count nursery)
                      (slot-value nursery 'max-nursery-blocks)))
           (let ((fresh (claimore-acquire-free-block space :nursery :owner-nursery nid :age 0)))
             (when fresh
               (nursery-track-block nursery fresh)
               (setf (nursery-current-block nursery) fresh)
               (return-from claimore-reserve (claimore-block-reserve space fresh bytes)))))
         (values nil nil)))
      (t
       (let ((cur (claimore-current-mature family)))
         (when (and cur (eq (block-role cur) :mature)
                    (<= bytes (claimore-block-bump-available cur)))
           (return-from claimore-reserve (claimore-block-reserve space cur bytes)))
         (let ((fresh (claimore-acquire-free-block space :mature)))
           (when fresh
             (setf (claimore-current-mature family) fresh)
             (return-from claimore-reserve (claimore-block-reserve space fresh bytes))))
         (values nil nil))))))

;;; 7. Fine-Certified Bitmatrix Refresh & O(1) Dead-Block Retirement
(defun claimore-refresh-block-bitmatrix (family block)
  "Refresh BLOCK's block-points-to and its row in mb-points-to (and sb-points-to if needed).
Skips clean Fine-certified blocks AND blocks with no pointer deletions!"
  (when (block-fine-valid-p block)
    (incf (slot-value family 'fine-skips))
    (return-from claimore-refresh-block-bitmatrix nil))
  (let* ((space (claimore-space-of family))
         (mb (svref (claimore-space-metablocks space) (block-mb-index block)))
         (eb (slot-value family 'edge-builder)))
    (bm-clear-edges-preserving-diagonal (block-points-to block))
    (bm-clear-row (mb-points-to mb) (block-local-index block) :preserve-diagonal t)
    (setf (edge-builder-update-rc eb) nil)
    (scan-block-objects space block eb)
    (setf (block-deletion-dirty-p block) nil
          (block-seal-generation block) (block-dirty-generation block))
    t))

(defun claimore-retire-dead-block (family block)
  "Retire BLOCK back to :FREE. O(1) instant release with ZERO object scans when
BLOCK has no outgoing cross-MB edges!"
  (let ((space (claimore-space-of family))
        (role (block-role block)))
    (unless (or (eq role :free) (eq role :large-cont))
      ;; Only scan dying block if it actually emitted outgoing cross-MB/SB RC increments!
      (when (plusp (block-cross-mb-out-count block))
        (scan-block-objects space block (slot-value family 'rc-dec-visitor)))
      (when (eq role :nursery)
        (let ((n (claimore-find-nursery-by-id family (block-owner-nursery block))))
          (when n
            (nursery-untrack-block n block)
            (when (eq (nursery-current-block n) block)
              (setf (nursery-current-block n) nil)))))
      (when (eq (claimore-current-mature family) block)
        (setf (claimore-current-mature family) nil))
      (claimore-release-block space block)
      (incf (slot-value family 'blocks-peeled)))))

;;; 8. Zero-Scan 256x256 MGC Peeling (Intra-Block Lines, Metablock Blocks, Superblock MBs!)
(defun claimore-run-matrix-query (family bm init rwords out scratch)
  "Run the collector's configured 256x256 bitmatrix query (:PEEL descending or :REACH ascending)."
  (if (eq (claimore-query-mode family) :reach)
      (bm-reach-live-set bm init rwords out scratch)
      (bm-peel-live-set bm init rwords out scratch :max-passes (claimore-peel-pass-limit family))))

(defun claimore-peel-single-block (family block roots)
  "Zero-scan 256x256 matrix query inside BLOCK (which has 0 external/cross-block incoming edges).
Uses O(1) occupied-lines word copy + bm-peel/bm-reach + batched O(dead-lines) sweeping!
Returns dead object count."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((space (claimore-space-of family))
         (bm (block-points-to block))
         (bm-w (bm-words bm))
         (rm (slot-value family 'root-marker))
         (init (slot-value family 'peel-init))
         (rwords (slot-value family 'peel-roots))
         (out (slot-value family 'peel-out))
         (scratch (slot-value family 'peel-scratch))
         (rc-dec (slot-value family 'rc-dec-visitor))
         (lcounts (block-line-live-counts block))
         (olines (block-occupied-lines block))
         (starts (block-starts block))
         (gpl (the fixnum (claimore-space-grains-per-line space)))
         (has-cross-mb (plusp (the (unsigned-byte 64) (block-cross-mb-out-count block))))
         (peeled 0))
    (declare (type (simple-array (unsigned-byte 64) (4)) init rwords out scratch olines)
             (type (simple-array (unsigned-byte 64) (1024)) bm-w)
             (type (simple-array (unsigned-byte 16) (256)) lcounts)
             (type simple-bit-vector starts)
             (type fixnum gpl peeled))
    ;; O(1) 4-word copy of occupied lines!
    (bm4-copy init olines)
    (when (bm4-empty-p init)
      (return-from claimore-peel-single-block 0))
    (setf (aref rwords 0) 0 (aref rwords 1) 0 (aref rwords 2) 0 (aref rwords 3) 0)
    (setf (root-marker-target-block rm) block)
    (map-root-references roots rm)
    (setf (root-marker-target-block rm) nil)
    ;; Matrix query (~1-5 us)!
    (claimore-run-matrix-query family bm init rwords out scratch)
    ;; Fast path: entire block peeled dead -> O(1) instant retirement!
    (when (bm4-empty-p out)
      (let ((all-dead (the fixnum (block-allocated-objects block))))
        (claimore-retire-dead-block family block)
        (return-from claimore-peel-single-block all-dead)))
    ;; Sweep ONLY set bits in dead = init & ~out (batched, ZERO per-object calls)!
    (let ((slen (length starts)))
      (declare (type fixnum slen))
      (dotimes (w 4)
        (let ((dead (logandc2 (aref init w) (aref out w))))
          (declare (type (unsigned-byte 64) dead))
          (when (plusp dead)
            ;; Clear all dead lines from occupied-lines in ONE instruction per 64-bit word!
            (setf (aref olines w) (logandc2 (aref olines w) dead))
            (let ((lo (ldb (byte 32 0) dead))
                  (hi (ldb (byte 32 32) dead))
                  (wbase (ash w 6)))
              (declare (type (unsigned-byte 32) lo hi) (type fixnum wbase))
              (loop while (plusp lo) do
                (let* ((lsb (logand lo (- lo)))
                       (line (+ wbase (1- (integer-length lsb))))
                       (cnt (aref lcounts line)))
                  (declare (type (unsigned-byte 32) lsb) (type (integer 0 255) line)
                           (type (unsigned-byte 16) cnt))
                  (setf lo (logand lo (1- lo)))
                  (when (plusp cnt)
                    (when has-cross-mb (scan-block-line-objects space block line rc-dec))
                    (let* ((s0 (* line gpl))
                           (s1 (min slen (+ s0 gpl)))
                           (rbase (ash line 2)))
                      (declare (type fixnum s0 s1 rbase))
                      (fill starts 0 :start s0 :end s1)
                      (setf (aref bm-w rbase) 0 (aref bm-w (+ rbase 1)) 0
                            (aref bm-w (+ rbase 2)) 0 (aref bm-w (+ rbase 3)) 0))
                    (setf (aref lcounts line) 0)
                    (incf peeled cnt))))
              (loop while (plusp hi) do
                (let* ((lsb (logand hi (- hi)))
                       (line (+ wbase 32 (1- (integer-length lsb))))
                       (cnt (aref lcounts line)))
                  (declare (type (unsigned-byte 32) lsb) (type (integer 0 255) line)
                           (type (unsigned-byte 16) cnt))
                  (setf hi (logand hi (1- hi)))
                  (when (plusp cnt)
                    (when has-cross-mb (scan-block-line-objects space block line rc-dec))
                    (let* ((s0 (* line gpl))
                           (s1 (min slen (+ s0 gpl)))
                           (rbase (ash line 2)))
                      (declare (type fixnum s0 s1 rbase))
                      (fill starts 0 :start s0 :end s1)
                      (setf (aref bm-w rbase) 0 (aref bm-w (+ rbase 1)) 0
                            (aref bm-w (+ rbase 2)) 0 (aref bm-w (+ rbase 3)) 0))
                    (setf (aref lcounts line) 0)
                    (incf peeled cnt)))))))))
    (when (plusp peeled)
      (setf (block-allocated-objects block)
            (the fixnum (- (the fixnum (block-allocated-objects block)) peeled)))
      (adjust-allocated-count space (- peeled))
      (block-mark-dirty block))
    (when (zerop (the fixnum (block-allocated-objects block)))
      (claimore-retire-dead-block family block))
    peeled))

(defun claimore-peel-metablock (family mb block-roots &optional nursery-id (mature-only nil))
  "Zero-scan descending peel on MB's 256x256 mb-points-to over NURSERY-ID's blocks,
mature-only blocks, or all non-free blocks in MB. Returns count of peeled dead blocks."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (init (slot-value family 'peel-init))
         (rwords (slot-value family 'peel-roots))
         (out (slot-value family 'peel-out))
         (scratch (slot-value family 'peel-scratch))
         (bstart (mb-block-start mb))
         (bcount (mb-block-count mb))
         (mb-pt (mb-points-to mb))
         (mb-occ (mb-occupied-blocks mb))
         (freed 0))
    (declare (type simple-vector blocks) (type fixnum bstart bcount freed)
             (type (simple-array (unsigned-byte 64) (4)) init rwords out scratch mb-occ))
    (when (bm4-empty-p mb-occ)
      (return-from claimore-peel-metablock 0))
    (setf (aref init 0) 0 (aref init 1) 0 (aref init 2) 0 (aref init 3) 0
          (aref rwords 0) 0 (aref rwords 1) 0 (aref rwords 2) 0 (aref rwords 3) 0)
    (let ((any-cand nil))
      (dotimes (k bcount)
        (when (bm4-bit-p mb-occ k)
          (let* ((b (svref blocks (+ bstart k)))
                 (role (block-role b)))
            (when (cond
                    (nursery-id
                     (and (eq role :nursery) (eql (block-owner-nursery b) nursery-id)))
                    (mature-only
                     (or (eq role :mature) (eq role :large-start)))
                    (t
                     (or (eq role :nursery) (eq role :mature) (eq role :large-start))))
              (setf any-cand t)
              (bm4-set-bit init k)))))
      (unless any-cand
        (return-from claimore-peel-metablock 0)))
    ;; Any candidate block with a root, external-rc > 0, or incoming edge from outside INIT is a root!
    (dotimes (k bcount)
      (when (bm4-bit-p init k)
        (let ((b (svref blocks (+ bstart k))))
          (when (or (= 1 (sbit block-roots (block-index b)))
                    (plusp (block-external-rc b))
                    (bm-column-nonempty-p mb-pt k :exclude-words init :limit bcount :active-words mb-occ))
            (bm4-set-bit rwords k)))))
    (claimore-run-matrix-query family mb-pt init rwords out scratch)
    ;; Reclaim every block in INIT that peeled to 0!
    (dotimes (k bcount freed)
      (when (and (bm4-bit-p init k) (not (bm4-bit-p out k)))
        (let ((b (svref blocks (+ bstart k))))
          (claimore-retire-dead-block family b)
          (incf freed))))))

(defun claimore-peel-superblock (family sb mb-roots)
  "Level-3 Superblock peel on SB's 256x256 sb-points-to! When SB has 0 external-rc from other
superblocks, peels unreachable metablocks in O(1) and retires all dead mature/large blocks in them."
  (let* ((space (claimore-space-of family))
         (mbs (claimore-space-metablocks space))
         (blocks (claimore-space-blocks space))
         (sb-occ (sb-occupied-mbs sb))
         (sb-pt (sb-points-to sb))
         (mstart (sb-mb-start sb))
         (mcount (sb-mb-count sb))
         (init (slot-value family 'peel-init))
         (rwords (slot-value family 'peel-roots))
         (out (slot-value family 'peel-out))
         (scratch (slot-value family 'peel-scratch))
         (freed-mbs 0))
    (declare (type simple-vector mbs blocks) (type fixnum mstart mcount freed-mbs)
             (type (simple-array (unsigned-byte 64) (4)) init rwords out scratch sb-occ))
    (when (or (plusp (sb-external-rc sb)) (bm4-empty-p sb-occ))
      (return-from claimore-peel-superblock 0))
    (setf (aref init 0) 0 (aref init 1) 0 (aref init 2) 0 (aref init 3) 0
          (aref rwords 0) 0 (aref rwords 1) 0 (aref rwords 2) 0 (aref rwords 3) 0)
    ;; Candidate MBs: occupied MBs containing NO :NURSERY blocks (pure mature/large MBs).
    (let ((any-cand nil))
      (dotimes (k mcount)
        (when (bm4-bit-p sb-occ k)
          (let* ((mb (svref mbs (+ mstart k)))
                 (has-nursery nil))
            (dotimes (bi (mb-block-count mb))
              (when (eq (block-role (svref blocks (+ (mb-block-start mb) bi))) :nursery)
                (setf has-nursery t)
                (return)))
            (unless has-nursery
              (setf any-cand t)
              (bm4-set-bit init k)))))
      (unless any-cand
        (return-from claimore-peel-superblock 0)))
    ;; Pin any candidate MB with a root or incoming edge from outside INIT!
    (dotimes (k mcount)
      (when (bm4-bit-p init k)
        (let ((mb (svref mbs (+ mstart k))))
          (when (or (= 1 (sbit mb-roots (mb-index mb)))
                    (bm-column-nonempty-p sb-pt k :exclude-words init :limit mcount :active-words sb-occ))
            (bm4-set-bit rwords k)))))
    (claimore-run-matrix-query family sb-pt init rwords out scratch)
    ;; Retire every dead metablock in INIT that peeled to 0!
    (dotimes (k mcount freed-mbs)
      (when (and (bm4-bit-p init k) (not (bm4-bit-p out k)))
        (let ((mb (svref mbs (+ mstart k))))
          (dotimes (bi (mb-block-count mb))
            (let ((b (svref blocks (+ (mb-block-start mb) bi))))
              (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
                (claimore-retire-dead-block family b))))
          (incf freed-mbs)
          (incf (slot-value family 'mbs-peeled)))))))

;;; 9. Tier-2 OVC Exact Tracing Compaction + Generational Promotion (Nursery -> Mature!)
(defun claimore-ovc-push (family nursery addr)
  (declare (type (unsigned-byte 64) addr))
  (if nursery
      (let ((w (slot-value nursery 'ovc-work))
            (n (slot-value nursery 'ovc-work-count)))
        (declare (type (simple-array (unsigned-byte 64) (*)) w) (type fixnum n))
        (if (< n (length w))
            (setf (aref w n) addr (slot-value nursery 'ovc-work-count) (1+ n))
            (setf (slot-value nursery 'ovc-work-overflow) t)))
      (let ((w (slot-value family 'ovc-work))
            (n (slot-value family 'ovc-work-count)))
        (declare (type (simple-array (unsigned-byte 64) (*)) w) (type fixnum n))
        (if (< n (length w))
            (setf (aref w n) addr (slot-value family 'ovc-work-count) (1+ n))
            (setf (slot-value family 'ovc-work-overflow) t)))))

(defun claimore-ovc-pop (family nursery)
  (if nursery
      (let ((n (slot-value nursery 'ovc-work-count)))
        (declare (type fixnum n))
        (if (plusp n)
            (let ((idx (1- n)))
              (setf (slot-value nursery 'ovc-work-count) idx)
              (values (aref (slot-value nursery 'ovc-work) idx) t))
            (values 0 nil)))
      (let ((n (slot-value family 'ovc-work-count)))
        (declare (type fixnum n))
        (if (plusp n)
            (let ((idx (1- n)))
              (setf (slot-value family 'ovc-work-count) idx)
              (values (aref (slot-value family 'ovc-work) idx) t))
            (values 0 nil)))))

(defun claimore-ovc-pin-in-place (family nursery addr)
  "Mark CSet object at ADDR as pinned / evacuation-failed and enqueue it for slot scanning."
  (declare (type (unsigned-byte 64) addr))
  (let* ((space (claimore-space-of family))
         (gidx (claimore-grain-index-of space addr))
         (ebits (slot-value family 'evac-failed-bits)))
    (declare (type fixnum gidx) (type simple-bit-vector ebits))
    (when (zerop (sbit ebits gidx))
      (setf (sbit ebits gidx) 1
            (slot-value family 'evac-failed-any) t)
      (claimore-ovc-push family nursery addr)))
  (values))

(defun claimore-rebuild-block-metadata (space block edge-builder update-rc)
  "Rebuild BLOCK's exact line counts, occupied lines, diagonal bits, block-points-to,
mb-points-to row, and Fine seal."
  (let ((mb (svref (claimore-space-metablocks space) (block-mb-index block)))
        (starts (block-starts block))
        (bbase (block-base block))
        (gshift (claimore-space-grain-shift space))
        (lcounts (block-line-live-counts block))
        (olines (block-occupied-lines block))
        (bm (block-points-to block)))
    (declare (type simple-bit-vector starts) (type fixnum gshift))
    (bm-clear bm)
    (fill olines 0)
    (fill lcounts 0)
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (let ((line (claimore-line-of space block (+ bbase (ash idx gshift)))))
        (when (zerop (aref lcounts line))
          (bm4-set-bit olines line)
          (bm-set-diagonal-bit bm line 1))
        (incf (aref lcounts line))))
    (bm-clear-row (mb-points-to mb) (block-local-index block) :preserve-diagonal t)
    (setf (edge-builder-update-rc edge-builder) update-rc)
    (scan-block-objects space block edge-builder)
    (setf (block-deletion-dirty-p block) nil)
    (when (or (eq (block-role block) :mature) (eq (block-role block) :large-start))
      (when (zerop (block-dirty-generation block))
        (setf (block-dirty-generation block) 1))
      (setf (block-seal-generation block) (block-dirty-generation block))))
  (values))

(defun claimore-ovc-alloc-target (family nursery bytes promote-p next-age)
  "Allocate an OVC target slot. When PROMOTE-P or NURSERY is NIL, allocates in :MATURE!"
  (let ((space (claimore-space-of family)))
    (if (and nursery (not promote-p))
        (let ((nid (nursery-id nursery))
              (cur (nursery-current-block nursery)))
          (when (and cur (eq (block-role cur) :nursery)
                     (not (block-in-cset-p cur))
                     (<= bytes (claimore-block-bump-available cur)))
            (when (> next-age (block-age cur))
              (setf (block-age cur) next-age))
            (multiple-value-bind (addr ok) (claimore-block-reserve space cur bytes)
              (when ok (return-from claimore-ovc-alloc-target (values addr cur)))))
          (let ((fresh (claimore-acquire-free-block space :nursery :owner-nursery nid :age next-age)))
            (when fresh
              (nursery-track-block nursery fresh)
              (setf (block-ovc-target-p fresh) t
                    (nursery-current-block nursery) fresh)
              (multiple-value-bind (addr ok) (claimore-block-reserve space fresh bytes)
                (when ok (return-from claimore-ovc-alloc-target (values addr fresh)))))))
        ;; Promote into :MATURE (or compacting mature space)!
        (let ((cur (claimore-current-mature family)))
          (when (and cur (eq (block-role cur) :mature)
                     (not (block-in-cset-p cur))
                     (block-ovc-target-p cur)
                     (<= bytes (claimore-block-bump-available cur)))
            (multiple-value-bind (addr ok) (claimore-block-reserve space cur bytes)
              (when ok (return-from claimore-ovc-alloc-target (values addr cur)))))
          (let ((fresh (claimore-acquire-free-block space :mature)))
            (when fresh
              (setf (block-ovc-target-p fresh) t
                    (claimore-current-mature family) fresh)
              (multiple-value-bind (addr ok) (claimore-block-reserve space fresh bytes)
                (when ok (return-from claimore-ovc-alloc-target (values addr fresh))))))))
    (values nil nil)))

(defun claimore-ovc-trace-ref (v value)
  (let* ((family (slot-value v 'family))
         (nursery (ovc-visitor-nursery v))
         (model (collector-model family))
         (space (claimore-space-of family)))
    (multiple-value-bind (addr ptr) (reference-address model value)
      (unless (and ptr (claimore-address-in-space-p space addr))
        (return-from claimore-ovc-trace-ref value))
      (let ((b (claimore-block-of space addr)))
        (unless (block-in-cset-p b)
          (return-from claimore-ovc-trace-ref value))
        (unless (claimore-block-start-p space addr)
          (error 'clamsara-error :message "Invalid non-start reference in Claimore OVC CSet"))
        (multiple-value-bind (target fwd) (forwarded-address model value)
          (when fwd
            (return-from claimore-ovc-trace-ref (rebuild-reference model value target))))
        (unless (evacuation-permitted-p model value)
          (claimore-ovc-pin-in-place family nursery addr)
          (return-from claimore-ovc-trace-ref value))
        (let* ((span (object-span model value))
               (next-age (1+ (block-age b)))
               (promote-p (and nursery
                               (or (block-escaped-p b)
                                   (>= next-age (claimore-tenuring-threshold family))))))
          (multiple-value-bind (dest dest-b)
              (claimore-ovc-alloc-target family nursery span promote-p next-age)
            (unless dest
              (claimore-ovc-pin-in-place family nursery addr)
              (return-from claimore-ovc-trace-ref value))
            (copy-object model value dest)
            (multiple-value-bind (winner won) (try-install-forwarding model value dest)
              (if won
                  (progn
                    (when (and nursery (eq (block-role dest-b) :mature))
                      (incf (slot-value family 'promoted-objects)))
                    (claimore-ovc-push family nursery dest)
                    (rebuild-reference model value dest))
                  (progn
                    (claimore-clear-start space dest-b dest)
                    (when (= (block-cursor dest-b) (+ dest span))
                      (decf (block-cursor dest-b) span))
                    (rebuild-reference model value winner))))))))))

(defmethod visit-reference ((v claimore-ovc-visitor) owner location)
  (let* ((old (load-reference owner location))
         (new (claimore-ovc-trace-ref v old)))
    (unless (eql old new)
      (store-reference owner location new)
      ;; If repairing a heap slot in a pre-existing non-CSet, non-target block during
      ;; nursery OVC, apply exact cross-MB/SB RC delta and mark dirty for bitmatrix refresh!
      (let* ((family (slot-value v 'family))
             (model (collector-model family))
             (space (claimore-space-of family)))
        (when (and (ovc-visitor-nursery v) (eq owner model))
          (let ((src-addr (reference-location-address model location)))
            (when (claimore-address-in-space-p space src-addr)
              (let ((src-b (claimore-normalize-block space (claimore-block-of space src-addr))))
                (unless (or (block-in-cset-p src-b) (block-ovc-target-p src-b))
                  (block-mark-dirty src-b)
                  (setf (block-deletion-dirty-p src-b) t)
                  (multiple-value-bind (old-addr old-ptr) (reference-address model old)
                    (when old-ptr
                      (claimore-drop-edge-rc space src-addr old-addr)))
                  (multiple-value-bind (dst-addr dst-ptr) (reference-address model new)
                    (when dst-ptr
                      (claimore-record-edge space src-addr dst-addr :update-rc t))))))))))
    new))

(defun claimore-run-nursery-ovc (family nursery roots)
  "Run exact OVC tracing compaction & generational promotion over NURSERY's unshared blocks.
Aged survivors (>= tenuring-threshold) promote directly into :MATURE; breaks dead cycles,
handles pinned/evac-failed objects safely, and preserves exact 64-bit block & SB external-rc."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (mbs (claimore-space-metablocks space))
         (model (collector-model family))
         (nid (nursery-id nursery))
         (ov (slot-value family 'ovc-visitor))
         (ebits (slot-value family 'evac-failed-bits))
         (gshift (claimore-space-grain-shift space))
         (owned (nursery-owned-blocks nursery))
         (ocount (nursery-owned-count nursery))
         (mb-seen (slot-value family 'mb-seen))
         (cset-count 0))
    (declare (type simple-vector blocks mbs owned) (type simple-bit-vector ebits mb-seen)
             (type fixnum gshift ocount cset-count))
    (when (zerop ocount)
      (return-from claimore-run-nursery-ovc nil))
    (when (slot-value family 'evac-failed-any)
      (fill ebits 0)
      (setf (slot-value family 'evac-failed-any) nil))
    (dotimes (i (length blocks))
      (let ((b (svref blocks i)))
        (setf (block-in-cset-p b) nil
              (block-ovc-target-p b) nil)))
    (setf (nursery-current-block nursery) nil
          (slot-value nursery 'ovc-work-count) 0
          (slot-value nursery 'ovc-work-overflow) nil
          (ovc-visitor-nursery ov) nursery)
    ;; Inspect ONLY the metablocks touched by NURSERY's owned blocks!
    (fill mb-seen 0)
    (dotimes (j ocount)
      (let* ((ob (svref owned j))
             (mi (block-mb-index ob)))
        (when (zerop (sbit mb-seen mi))
          (setf (sbit mb-seen mi) 1)
          (let* ((mb (svref mbs mi))
                 (bstart (mb-block-start mb))
                 (bcount (mb-block-count mb))
                 (mb-occ (mb-occupied-blocks mb))
                 (init (slot-value family 'peel-init)))
            (setf (aref init 0) 0 (aref init 1) 0 (aref init 2) 0 (aref init 3) 0)
            (dotimes (k bcount)
              (when (bm4-bit-p mb-occ k)
                (let ((b (svref blocks (+ bstart k))))
                  (when (and (eq (block-role b) :nursery) (eql (block-owner-nursery b) nid))
                    (bm4-set-bit init k)))))
            (dotimes (k bcount)
              (when (bm4-bit-p init k)
                (let ((b (svref blocks (+ bstart k))))
                  (when (and (zerop (block-external-rc b))
                             (not (bm-column-nonempty-p (mb-points-to mb) k
                                                        :exclude-words init :limit bcount
                                                        :active-words mb-occ)))
                    (setf (block-in-cset-p b) t)
                    (incf cset-count)))))))))
    (when (plusp cset-count)
      ;; Drop old outgoing cross-MB/SB RCs from CSet blocks BEFORE forwarding overwrites headers!
      (let ((rc-dec (slot-value family 'rc-dec-visitor)))
        (dotimes (j ocount)
          (let ((b (svref owned j)))
            (when (and (block-in-cset-p b) (plusp (block-cross-mb-out-count b)))
              (scan-block-objects space b rc-dec)))))
      ;; Trace from NURSERY roots + any pre-existing non-CSet blocks of NURSERY.
      (map-root-references roots ov)
      (dotimes (j ocount)
        (let ((b (svref owned j)))
          (when (and (not (block-in-cset-p b)) (not (block-ovc-target-p b)))
            (scan-block-objects space b ov))))
      ;; Drain OVC evacuated & pinned-in-place work until empty (with overflow safety).
      (loop
        (loop
          (multiple-value-bind (addr ok) (claimore-ovc-pop family nursery)
            (unless ok (return))
            (map-object-references model (reference-at model addr) ov)))
        (unless (slot-value nursery 'ovc-work-overflow) (return))
        (setf (slot-value nursery 'ovc-work-overflow) nil)
        (dotimes (i (length blocks))
          (let ((b (svref blocks i)))
            (cond
              ((block-ovc-target-p b)
               (scan-block-objects space b ov))
              ((and (eq (block-role b) :nursery) (eql (block-owner-nursery b) nid))
               (if (block-in-cset-p b)
                   (when (slot-value family 'evac-failed-any)
                     (let ((starts (block-starts b)) (bbase (block-base b)))
                       (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                             while idx do
                         (let ((addr (+ bbase (ash idx gshift))))
                           (when (= 1 (sbit ebits (claimore-grain-index-of space addr)))
                             (map-object-references model (reference-at model addr) ov))))))
                   (scan-block-objects space b ov)))))))
      ;; 1. Fresh OVC target blocks (both :NURSERY survivors & promoted :MATURE blocks!):
      ;;    rebuild diagonal/bitmatrix + ADD exact live cross-MB/SB RCs!
      ;; 2. Pre-existing dirty non-CSet nursery blocks: refresh bitmatrix ONLY (:update-rc nil)!
      ;; 3. CSet blocks: clear forwarded & dead starts; retain only live pinned/evac-failed starts!
      (let ((eb (slot-value family 'edge-builder))
            (scratch (slot-value family 'block-scratch))
            (cset-n 0))
        ;; Snapshot CSet blocks before releasing mutates nursery-owned-blocks.
        (dotimes (i (length blocks))
          (let ((b (svref blocks i)))
            (cond
              ((block-ovc-target-p b)
               (claimore-rebuild-block-metadata space b eb t)
               (setf (block-ovc-target-p b) nil))
              ((and (eq (block-role b) :nursery) (eql (block-owner-nursery b) nid))
               (if (block-in-cset-p b)
                   (progn (setf (svref scratch cset-n) b) (incf cset-n))
                   (when (block-deletion-dirty-p b)
                     (claimore-rebuild-block-metadata space b eb nil)))))))
        (dotimes (k cset-n)
          (let* ((b (svref scratch k))
                 (starts (block-starts b))
                 (bbase (block-base b))
                 (pinned-any nil))
            (setf (svref scratch k) nil)
            (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                  while idx do
              (let ((addr (+ bbase (ash idx gshift))))
                (if (and (slot-value family 'evac-failed-any)
                         (= 1 (sbit ebits (claimore-grain-index-of space addr))))
                    (setf pinned-any t)
                    (claimore-clear-start space b addr))))
            (if pinned-any
                (progn
                  (setf (block-in-cset-p b) nil
                        (block-cross-mb-out-count b) 0
                        (block-cross-sb-out-count b) 0)
                  (claimore-rebuild-block-metadata space b eb t))
                (progn
                  (nursery-untrack-block nursery b)
                  (claimore-release-block space b)))))
        (setf (edge-builder-update-rc eb) nil)
        (incf (slot-value nursery 'ovc-collections))
        (incf (slot-value family 'ovc-pauses))))
    ;; Clean up transient OVC state.
    (when (slot-value family 'evac-failed-any)
      (fill ebits 0)
      (setf (slot-value family 'evac-failed-any) nil))
    (dotimes (i (length blocks))
      (let ((b (svref blocks i)))
        (setf (block-in-cset-p b) nil
              (block-ovc-target-p b) nil)))
    (setf (ovc-visitor-nursery ov) nil)))

;;; 10. Thread-Owned Nursery Collection (TRUE Zero-Scan MGC + OVC Compaction/Promotion!)
(defun claimore-collect-nursery (family nursery roots &key (mode :auto) (acquire-stop t))
  "Collect thread-owned NURSERY under a scoped (:ENTITIES #(nursery-id)) stop (or full protection
on non-scoped domains).
MODE :MGC runs TRUE zero-scan MGC: relies directly on the write-barrier-maintained 256x256
bitmatrices with ZERO pre-peel object rescanning and O(1)/O(dead-lines) reclamation!
MODE :OVC runs exact tracing compaction + generational promotion to :MATURE.
MODE :AUTO runs zero-scan MGC first and falls back to OVC if 0 blocks were freed while full."
  (when (eq (collector-phase family) :failed)
    (error 'clamsara-error :message "Claimore collector is poisoned after a failed collection"))
  (let* ((domain (collector-domain family))
         (space (claimore-space-of family))
         (mbs (claimore-space-metablocks space))
         (nid (nursery-id nursery))
         (stop-owner (slot-value nursery 'stop-owner))
         (stop-scope (slot-value nursery 'stop-scope))
         (scoped-p (typep domain 'scoped-protection-domain))
         (stop-acquired nil)
         (mutated nil)
         (completed nil)
         (peeled-blocks 0)
         (peeled-objs 0))
    (declare (type simple-vector mbs) (type fixnum peeled-blocks peeled-objs))
    (unless (find nursery (claimore-nurseries family) :test #'eq)
      (error 'clamsara-error :message "Nursery is not registered with this Claimore collector"))
    (unwind-protect
         (progn
           (when acquire-stop
             (if scoped-p
                 (acquire-scoped-protection domain stop-owner stop-scope)
                 (acquire-protection domain stop-owner))
             (setf stop-acquired t))
           (when (and (member mode '(:auto :mgc))
                      (plusp (nursery-owned-count nursery)))
             ;; TRUE ZERO-SCAN MGC: NO object rescanning! Bitmatrices are live-maintained by barrier!
             (let* ((rm (slot-value family 'root-marker))
                    (broots (slot-value family 'block-roots))
                    (mroots (slot-value family 'mb-roots))
                    (sroots (slot-value family 'sb-roots))
                    (mb-seen (slot-value family 'mb-seen))
                    (owned (nursery-owned-blocks nursery))
                    (ocount (nursery-owned-count nursery))
                    (scratch (slot-value family 'block-scratch)))
               (declare (type simple-bit-vector broots mroots sroots mb-seen)
                        (type simple-vector owned scratch)
                        (type fixnum ocount))
               ;; Clear ONLY roots for nursery's owned blocks & their MBs/SBs (O(nursery blocks)!).
               (dotimes (j ocount)
                 (let ((b (svref owned j)))
                   (setf (sbit broots (block-index b)) 0
                         (sbit mroots (block-mb-index b)) 0
                         (sbit sroots (block-sb-index b)) 0
                         (sbit mb-seen (block-mb-index b)) 0
                         (svref scratch j) b)))
               (setf (root-marker-target-block rm) nil)
               (map-root-references roots rm)
               (setf mutated t)
               ;; 1. Coarse metablock-level descending peel ONLY over MBs touched by this nursery!
               (dotimes (j ocount)
                 (let* ((b (svref scratch j))
                        (mi (block-mb-index b)))
                   (when (zerop (sbit mb-seen mi))
                     (setf (sbit mb-seen mi) 1)
                     (incf peeled-blocks (claimore-peel-metablock family (svref mbs mi) broots nid)))))
               ;; 2. Fine intra-block 256x256 descending peel ONLY on isolated surviving nursery blocks!
               (dotimes (j ocount)
                 (let ((b (svref scratch j)))
                   (setf (svref scratch j) nil)
                   (when (and (eq (block-role b) :nursery)
                              (eql (block-owner-nursery b) nid)
                              (zerop (block-external-rc b)))
                     (let ((mb (svref mbs (block-mb-index b))))
                       (unless (bm-column-nonempty-p (mb-points-to mb) (block-local-index b)
                                                     :exclude (block-local-index b)
                                                     :limit (mb-block-count mb)
                                                     :active-words (mb-occupied-blocks mb))
                         (let ((before-free (claimore-space-free-count space)))
                           (incf peeled-objs (claimore-peel-single-block family b roots))
                           (when (> (claimore-space-free-count space) before-free)
                             (incf peeled-blocks)))))))))
             (incf (slot-value nursery 'peeled-objects) peeled-objs)
             (incf (slot-value nursery 'mgc-collections))
             (incf (slot-value family 'mgc-pauses)))
           ;; 3. Tier-2 OVC compaction + promotion if requested or MGC freed 0 blocks while nursery is full!
           (when (or (eq mode :ovc)
                     (and (eq mode :auto)
                          (zerop peeled-blocks)
                          (>= (nursery-owned-count nursery)
                              (slot-value nursery 'max-nursery-blocks))))
             (setf mutated t)
             (claimore-run-nursery-ovc family nursery roots))
           (setf completed t))
      (cond
        ((and (not completed) mutated)
         (setf (slot-value family 'clamsara::phase) :failed)
         (when (and stop-acquired (not scoped-p))
           (abandon-protection domain stop-owner)))
        (stop-acquired
         (if scoped-p
             (release-scoped-protection domain stop-owner)
             (release-protection domain stop-owner)))))
    (values peeled-blocks peeled-objs)))

;;; 11. Real Mature Generation Collection (3-Level Peeling + Fine Certification + Optional Compaction!)
(defun claimore-compact-mature-blocks (family roots &key compact-fine)
  "Compact sparse :MATURE blocks via OVC (skipping clean Fine blocks unless COMPACT-FINE)."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (model (collector-model family))
         (gshift (claimore-space-grain-shift space))
         (scratch (slot-value family 'block-scratch))
         (ov (slot-value family 'ovc-visitor))
         (ebits (slot-value family 'evac-failed-bits))
         (compact-count 0))
    (declare (type simple-vector blocks scratch) (type simple-bit-vector ebits)
             (type fixnum gshift compact-count))
    (unless (plusp (claimore-space-free-count space))
      (return-from claimore-compact-mature-blocks 0))
    (when (slot-value family 'evac-failed-any)
      (fill ebits 0)
      (setf (slot-value family 'evac-failed-any) nil))
    (dotimes (i (length blocks))
      (let ((b (svref blocks i)))
        (setf (block-in-cset-p b) nil
              (block-ovc-target-p b) nil)
        (when (and (eq (block-role b) :mature)
                   (or compact-fine (not (block-fine-valid-p b))))
          (setf (svref scratch compact-count) b)
          (incf compact-count))))
    (when (zerop compact-count)
      (return-from claimore-compact-mature-blocks 0))
    (setf (claimore-current-mature family) nil
          (slot-value family 'ovc-work-count) 0
          (slot-value family 'ovc-work-overflow) nil
          (ovc-visitor-nursery ov) nil)
    (dotimes (i compact-count)
      (setf (block-in-cset-p (svref scratch i)) t))
    (map-root-references roots ov)
    (dotimes (i (length blocks))
      (let ((b (svref blocks i)))
        (unless (or (block-in-cset-p b) (block-ovc-target-p b)
                    (eq (block-role b) :free) (eq (block-role b) :large-cont))
          (scan-block-objects space b ov))))
    (loop
      (loop
        (multiple-value-bind (addr ok) (claimore-ovc-pop family nil)
          (unless ok (return))
          (map-object-references model (reference-at model addr) ov)))
      (unless (slot-value family 'ovc-work-overflow) (return))
      (setf (slot-value family 'ovc-work-overflow) nil)
      (dotimes (i (length blocks))
        (let ((b (svref blocks i)))
          (cond
            ((block-ovc-target-p b)
             (scan-block-objects space b ov))
            ((and (block-in-cset-p b) (slot-value family 'evac-failed-any))
             (let ((starts (block-starts b)) (bbase (block-base b)))
               (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                     while idx do
                 (let ((addr (+ bbase (ash idx gshift))))
                   (when (= 1 (sbit ebits (claimore-grain-index-of space addr)))
                     (map-object-references model (reference-at model addr) ov))))))))))
    (dotimes (i compact-count)
      (let ((b (svref scratch i)))
        (setf (svref scratch i) nil)
        (let ((starts (block-starts b))
              (bbase (block-base b))
              (pinned nil))
          (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                while idx do
            (let ((addr (+ bbase (ash idx gshift))))
              (if (and (slot-value family 'evac-failed-any)
                       (= 1 (sbit ebits (claimore-grain-index-of space addr))))
                  (setf pinned t)
                  (claimore-clear-start space b addr))))
          (if pinned
              (setf (block-in-cset-p b) nil)
              (claimore-release-block space b)))))
    (when (slot-value family 'evac-failed-any)
      (fill ebits 0)
      (setf (slot-value family 'evac-failed-any) nil))
    (dotimes (i (length blocks))
      (setf (block-ovc-target-p (svref blocks i)) nil))
    (incf (slot-value family 'ovc-pauses))
    compact-count))

(defun claimore-collect-mature (family roots &key (compact nil))
  "Hierarchical 3-level Mature Generation collection:
  1. Refreshes ONLY deletion-dirty mature/large blocks (skipping Fine & non-deletion blocks!).
  2. Level-3 Superblock peel on sb-points-to (retires dead mature metablocks in O(1)!).
  3. Level-2 Metablock peel on mb-points-to (retires dead mature/large blocks in O(1)!).
  4. Level-1 Intra-block peel on isolated mature blocks + Fine certification of unmodified blocks!
  5. Optional Mature OVC compaction of sparse dirty :MATURE blocks (skipping Fine!)."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (mbs (claimore-space-metablocks space))
         (sbs (claimore-space-superblocks space))
         (rm (slot-value family 'root-marker))
         (broots (slot-value family 'block-roots))
         (mroots (slot-value family 'mb-roots))
         (sroots (slot-value family 'sb-roots))
         (peeled-mbs 0)
         (peeled-blocks 0))
    (declare (type simple-vector blocks mbs sbs) (type fixnum peeled-mbs peeled-blocks))
    (require-protection (collector-domain family) family)
    ;; Refresh ONLY blocks where an existing pointer was actually overwritten (deletion-dirty)!
    (dotimes (i (length blocks))
      (let* ((b (svref blocks i))
             (role (block-role b)))
        (when (or (eq role :mature) (eq role :large-start))
          (cond
            ((block-fine-valid-p b)
             (incf (slot-value family 'fine-skips)))
            ((block-deletion-dirty-p b)
             (claimore-refresh-block-bitmatrix family b))))))
    (fill broots 0)
    (fill mroots 0)
    (fill sroots 0)
    (setf (root-marker-target-block rm) nil)
    (map-root-references roots rm)
    ;; Level 3: Superblock-level metablock peeling!
    (dotimes (s (length sbs))
      (incf peeled-mbs (claimore-peel-superblock family (svref sbs s) mroots)))
    ;; Level 2: Metablock-level mature block peeling!
    (dotimes (m (length mbs))
      (incf peeled-blocks (claimore-peel-metablock family (svref mbs m) broots nil t)))
    ;; Level 1: Certify unmodified surviving mature blocks as Fine (skipping Fine on future pauses)!
    (dotimes (i (length blocks))
      (let* ((b (svref blocks i))
             (role (block-role b)))
        (when (or (eq role :mature) (eq role :large-start))
          (when (and (not (block-fine-valid-p b))
                     (not (block-deletion-dirty-p b)))
            (when (zerop (block-dirty-generation b))
              (setf (block-dirty-generation b) 1))
            (setf (block-seal-generation b) (block-dirty-generation b))))))
    ;; Optional Mature OVC compaction (leaves clean Fine blocks untouched!).
    (when compact
      (when (plusp (claimore-compact-mature-blocks family roots :compact-fine nil))
        (claimore-rebuild-all-metadata space (slot-value family 'edge-builder))))
    (incf (slot-value family 'mature-pauses))
    (values peeled-mbs peeled-blocks)))

;;; 12. Global Collections (COLLECT = Global 3-Level MGC; COLLECT-MAJOR = Full Mark + OVC + Rebuild)
(defun claimore-mark-address (family addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((space (claimore-space-of family)))
    (when (claimore-address-in-space-p space addr)
      (let* ((b (claimore-normalize-block space (claimore-block-of space addr)))
             (start-addr (if (eq (block-role b) :large-start) (block-base b) addr)))
        (when (claimore-block-start-p space start-addr)
          (let ((gidx (claimore-grain-index-of space start-addr))
                (mbits (slot-value family 'mark-bits)))
            (declare (type fixnum gidx) (type simple-bit-vector mbits))
            (when (zerop (sbit mbits gidx))
              (setf (sbit mbits gidx) 1)
              (let ((work (slot-value family 'mark-work))
                    (n (slot-value family 'mark-work-count)))
                (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum n))
                (if (< n (length work))
                    (setf (aref work n) start-addr
                          (slot-value family 'mark-work-count) (1+ n))
                    (setf (slot-value family 'mark-work-overflow) t))))))))))

(defun claimore-mark-pop (family)
  (let ((n (slot-value family 'mark-work-count)))
    (declare (type fixnum n))
    (if (plusp n)
        (let ((idx (1- n)))
          (setf (slot-value family 'mark-work-count) idx)
          (values (aref (slot-value family 'mark-work) idx) t))
        (values 0 nil))))

(defmethod collect-body ((family claimore-collector) roots)
  "Global 3-level MGC pause: refreshes ONLY deletion-dirty blocks (skipping Fine & append-only blocks),
peels superblocks -> metablocks -> isolated blocks, and certifies surviving mature blocks Fine."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (mbs (claimore-space-metablocks space))
         (sbs (claimore-space-superblocks space))
         (rm (slot-value family 'root-marker))
         (broots (slot-value family 'block-roots))
         (mroots (slot-value family 'mb-roots))
         (sroots (slot-value family 'sb-roots)))
    ;; Refresh ONLY blocks where an existing pointer was overwritten (deletion-dirty)!
    (dotimes (i (length blocks))
      (let* ((b (svref blocks i))
             (role (block-role b)))
        (unless (or (eq role :free) (eq role :large-cont))
          (cond
            ((block-fine-valid-p b)
             (incf (slot-value family 'fine-skips)))
            ((block-deletion-dirty-p b)
             (claimore-refresh-block-bitmatrix family b))))))
    (fill broots 0)
    (fill mroots 0)
    (fill sroots 0)
    (setf (root-marker-target-block rm) nil)
    (map-root-references roots rm)
    (begin-collection-mutation family)
    ;; Level 3: Superblock peel (dead mature metablocks)!
    (dotimes (s (length sbs))
      (claimore-peel-superblock family (svref sbs s) mroots))
    ;; Level 2: Metablock peel (all blocks: nursery, mature, large-start)!
    (dotimes (m (length mbs))
      (claimore-peel-metablock family (svref mbs m) broots nil nil))
    ;; Level 1: Isolated block line peel + Fine certification on mature blocks!
    (dotimes (i (length blocks))
      (let* ((b (svref blocks i))
             (role (block-role b)))
        (when (and (or (eq role :nursery) (eq role :mature))
                   (zerop (block-external-rc b)))
          (let ((mb (svref mbs (block-mb-index b))))
            (unless (bm-column-nonempty-p (mb-points-to mb) (block-local-index b)
                                          :exclude (block-local-index b)
                                          :limit (mb-block-count mb)
                                          :active-words (mb-occupied-blocks mb))
              (claimore-peel-single-block family b roots))))
        (when (and (or (eq (block-role b) :mature) (eq (block-role b) :large-start))
                   (not (block-fine-valid-p b))
                   (not (block-deletion-dirty-p b)))
          (when (zerop (block-dirty-generation b))
            (setf (block-dirty-generation b) 1))
          (setf (block-seal-generation b) (block-dirty-generation b)))))
    (incf (slot-value family 'mgc-pauses))))

(defmethod collect-major-body ((family claimore-collector) roots)
  "Exact Full STW Claimore v2 collection: exact full mark (breaks ALL unreachable cross-SB cycles),
sweeps dead starts/blocks/large objects, compacts sparse :MATURE blocks via OVC, preserves :NURSERY
ownership, and rebuilds exact 3-level bitmatrices, 64-bit block/SB external RCs, and Fine seals."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (model (collector-model family))
         (mbits (slot-value family 'mark-bits))
         (mvis (slot-value family 'mark-visitor))
         (gshift (claimore-space-grain-shift space)))
    (declare (type simple-vector blocks) (type simple-bit-vector mbits) (type fixnum gshift))
    (setf (slot-value family 'mark-work-count) 0
          (slot-value family 'mark-work-overflow) nil)
    (fill mbits 0)
    ;; 1. Exact full mark from all roots.
    (map-root-references roots mvis)
    (loop
      (loop
        (multiple-value-bind (addr ok) (claimore-mark-pop family)
          (unless ok (return))
          (map-object-references model (reference-at model addr) mvis)))
      (unless (slot-value family 'mark-work-overflow) (return))
      (setf (slot-value family 'mark-work-overflow) nil)
      (loop for gidx = (position 1 mbits) then (position 1 mbits :start (1+ gidx))
            while gidx do
        (map-object-references model (reference-at model (+ (allocator-base space) (ash gidx gshift))) mvis)))
    ;; 2. Sweep dead starts and release empty & dead large blocks!
    (begin-collection-mutation family)
    (dolist (n (claimore-nurseries family))
      (setf (nursery-current-block n) nil))
    (setf (claimore-current-mature family) nil)
    (dotimes (i (length blocks))
      (let* ((b (svref blocks i))
             (role (block-role b)))
        (cond
          ((or (eq role :free) (eq role :large-cont)) nil)
          ((eq role :large-start)
           (unless (= 1 (sbit mbits (claimore-grain-index-of space (block-base b))))
             (claimore-release-block space b)))
          (t
           (let ((starts (block-starts b))
                 (bbase (block-base b)))
             (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                   while idx do
               (let ((addr (+ bbase (ash idx gshift))))
                 (unless (= 1 (sbit mbits (claimore-grain-index-of space addr)))
                   (claimore-clear-start space b addr)))))
           (when (zerop (block-allocated-objects b))
             (when (eq role :nursery)
               (let ((n (claimore-find-nursery-by-id family (block-owner-nursery b))))
                 (when n (nursery-untrack-block n b))))
             (claimore-release-block space b))))))
    ;; 3. Compact sparse :MATURE blocks via OVC if free blocks exist!
    (claimore-compact-mature-blocks family roots :compact-fine t)
    ;; 4. Rebuild exact 3-level bitmatrices, 64-bit block/SB external RCs, and Fine seals!
    (claimore-rebuild-all-metadata space (slot-value family 'edge-builder))
    (incf (slot-value family 'full-collections))))

;;; 13. Diagnostic Verifier (3-Level Bitmatrix + Diagonal + Exact Block & SB External RC!)
(defclass claimore-verifier ()
  ((space :type claimore-space :initarg :space)
   (model :type object-model :initarg :model)
   (expected-brc :type (simple-array (unsigned-byte 64) (*)) :initarg :expected-brc)
   (expected-sbrc :type (simple-array (unsigned-byte 64) (*)) :initarg :expected-sbrc)
   (violations :type (integer 0 *) :initform 0)))

(defmethod visit-reference ((v claimore-verifier) owner location)
  (let* ((model (slot-value v 'model))
         (space (slot-value v 'space))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when (and ptr (claimore-address-in-space-p space dst-addr))
        (if (not (claimore-block-start-p space dst-addr))
            (incf (slot-value v 'violations))
            (let* ((src-addr (reference-location-address model location))
                   (src-b (claimore-normalize-block space (claimore-block-of space src-addr)))
                   (dst-b (claimore-normalize-block space (claimore-block-of space dst-addr))))
              (cond
                ((eq src-b dst-b)
                 (let* ((src-start (claimore-containing-object-start space src-b src-addr))
                        (sl (claimore-line-of space src-b src-start))
                        (dl (claimore-line-of space dst-b dst-addr)))
                   (unless (or (= sl dl) (bm-edge-p (block-points-to src-b) sl dl))
                     (incf (slot-value v 'violations)))))
                ((= (block-mb-index src-b) (block-mb-index dst-b))
                 (let ((mb (svref (claimore-space-metablocks space) (block-mb-index src-b))))
                   (unless (bm-edge-p (mb-points-to mb) (block-local-index src-b) (block-local-index dst-b))
                     (incf (slot-value v 'violations)))))
                ((= (block-sb-index src-b) (block-sb-index dst-b))
                 (let* ((mbs (claimore-space-metablocks space))
                        (sb (svref (claimore-space-superblocks space) (block-sb-index src-b))))
                   (unless (bm-edge-p (sb-points-to sb)
                                      (mb-local-index (svref mbs (block-mb-index src-b)))
                                      (mb-local-index (svref mbs (block-mb-index dst-b))))
                     (incf (slot-value v 'violations))))
                 (incf (aref (slot-value v 'expected-brc) (block-index dst-b))))
                (t
                 (incf (aref (slot-value v 'expected-brc) (block-index dst-b)))
                 (incf (aref (slot-value v 'expected-sbrc) (block-sb-index dst-b)))))))))
    val))

(defun claimore-verify-invariants (family &key check-exact-rc)
  "Audit the 3-level Claimore v2 heap: verifies all live pointers hit valid starts, all 3
bitmatrix levels & diagonal-as-storage bits cover all live starts/edges, allocated/free counts
match, and (when CHECK-EXACT-RC) block AND superblock external-rc match exact counts."
  (let* ((space (claimore-space-of family))
         (blocks (claimore-space-blocks space))
         (sbs (claimore-space-superblocks space))
         (gshift (claimore-space-grain-shift space))
         (expected-brc (make-array (length blocks) :element-type '(unsigned-byte 64) :initial-element 0))
         (expected-sbrc (make-array (length sbs) :element-type '(unsigned-byte 64) :initial-element 0))
         (v (make-instance 'claimore-verifier :space space :model (collector-model family)
                                              :expected-brc expected-brc
                                              :expected-sbrc expected-sbrc))
         (sum-objs 0)
         (free-blocks 0))
    (declare (type fixnum gshift sum-objs free-blocks))
    (dotimes (i (length blocks))
      (let* ((b (svref blocks i))
             (role (block-role b)))
        (cond
          ((eq role :free) (incf free-blocks))
          ((eq role :large-cont) nil)
          (t
           (incf sum-objs (block-allocated-objects b))
           (let ((starts (block-starts b)) (bbase (block-base b)) (bm (block-points-to b)))
             (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                   while idx do
               (unless (= 1 (bm-diagonal-bit bm (claimore-line-of space b (+ bbase (ash idx gshift)))))
                 (incf (slot-value v 'violations)))))
           (scan-block-objects space b v)))))
    (unless (= sum-objs (allocated-count space))
      (incf (slot-value v 'violations)))
    (unless (= free-blocks (claimore-space-free-count space))
      (incf (slot-value v 'violations)))
    (when check-exact-rc
      (dotimes (i (length blocks))
        (let ((b (svref blocks i)))
          (unless (or (eq (block-role b) :free) (eq (block-role b) :large-cont))
            (unless (= (block-external-rc b) (aref expected-brc i))
              (incf (slot-value v 'violations))))))
      (dotimes (s (length sbs))
        (let ((sb (svref sbs s)))
          (unless (= (sb-external-rc sb) (aref expected-sbrc s))
            (incf (slot-value v 'violations))))))
    (slot-value v 'violations)))
