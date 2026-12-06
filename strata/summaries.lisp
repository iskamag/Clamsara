(in-package #:clamsara.strata)

;;; ---------------------------------------------------------------------------
;;; Coarsened Summary Towers & Adaptive Sparse Views Over Strata
;;;   1. RADIX-SUMMARY-STRATUM  -- 32-ary OR-projected bit tower (generalizes index-set)
;;;   2. COUNT-SUMMARY-STRATUM  -- Binary SUM-projected occupancy/tournament tree
;;;   3. BOUNDED-ACTIVE-STRATUM -- Collector-private fixed-capacity active index
;;;   4. TWO-TIER-RSET-STRATUM  -- Sparse UB32 card list -> coarsened region bitmap
;;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------------------
;;; 1. Radix Summary Stratum (32-ary OR-Summary Tower over any BIT-STRATUM)
;;; ---------------------------------------------------------------------------
(defclass radix-summary-level ()
  ((words :type (simple-array (unsigned-byte 32) (*)) :initarg :words)
   (parent :type (or null radix-summary-level) :initform nil)
   (child :type (or null radix-summary-level) :initarg :child)))

(defclass radix-summary-stratum (stratum bit-stratum exact-stratum nondestructive-stratum)
  ((backing :type bit-stratum :initarg :backing :reader summary-backing)
   (leaf :type radix-summary-level :initarg :leaf)
   (root :type radix-summary-level :initarg :root)
   (summary-bytes :type fixnum :initarg :summary-bytes)))

(defun %build-radix-tower (word-count)
  "Build 32-ary summary tower summarizing WORD-COUNT 64-bit backing words."
  (let* ((leaf-n (max 1 (ash (+ word-count 31) -5)))
         (leaf (make-instance 'radix-summary-level :child nil
                              :words (make-array leaf-n :element-type '(unsigned-byte 32)
                                                 :initial-element 0)))
         (root leaf)
         (bytes (* 4 leaf-n)))
    (loop while (> (length (slot-value root 'words)) 1) do
      (let* ((n (length (slot-value root 'words)))
             (pn (ash (+ n 31) -5))
             (parent (make-instance 'radix-summary-level :child root
                                    :words (make-array pn :element-type '(unsigned-byte 32)
                                                       :initial-element 0))))
        (incf bytes (* 4 pn))
        (setf (slot-value root 'parent) parent
              root parent)))
    (values leaf root bytes)))

(defun %radix-level-set (level bit-index value)
  (declare (type radix-summary-level level) (type fixnum bit-index) (type bit value))
  (let* ((widx (ash bit-index -5))
         (bidx (logand bit-index 31))
         (words (slot-value level 'words))
         (old (aref words widx))
         (mask (the (unsigned-byte 32) (ash 1 bidx)))
         (new (if (= value 1) (logior old mask) (logandc2 old mask))))
    (declare (type (simple-array (unsigned-byte 32) (*)) words)
             (type fixnum widx bidx) (type (unsigned-byte 32) old mask new))
    (unless (= old new)
      (setf (aref words widx) new)
      (when (not (eq (zerop old) (zerop new)))
        (let ((parent (slot-value level 'parent)))
          (when parent (%radix-level-set parent widx (if (zerop new) 0 1))))))))

(defun %radix-sync-word (summary backing-word-index)
  (let ((w (stratum-word (summary-backing summary) backing-word-index)))
    (%radix-level-set (slot-value summary 'leaf) backing-word-index (if (zerop w) 0 1))))

(defun %radix-rebuild-all (summary)
  (let ((lvl (slot-value summary 'leaf)))
    (loop while lvl do
      (fill (slot-value lvl 'words) 0)
      (setf lvl (slot-value lvl 'parent))))
  (let ((backing (summary-backing summary)))
    (dotimes (w (stratum-word-count backing))
      (unless (zerop (stratum-word backing w))
        (%radix-level-set (slot-value summary 'leaf) w 1)))))

(defun make-radix-summary-stratum (backing)
  (unless (typep backing 'bit-stratum)
    (error 'stratum-contract-error :stratum backing
           :message "Radix summary stratum requires a BIT-STRATUM backing"))
  (multiple-value-bind (leaf root bytes) (%build-radix-tower (stratum-word-count backing))
    (let ((s (make-instance 'radix-summary-stratum
                            :backing backing :leaf leaf :root root :summary-bytes bytes)))
      (%radix-rebuild-all s)
      s)))

(defmethod stratum-cell-count ((s radix-summary-stratum)) (stratum-cell-count (summary-backing s)))
(defmethod stratum-phase ((s radix-summary-stratum)) (stratum-phase (summary-backing s)))
(defmethod stratum-shared-p ((s radix-summary-stratum)) (stratum-shared-p (summary-backing s)))
(defmethod stratum-word-count ((s radix-summary-stratum)) (stratum-word-count (summary-backing s)))
(defmethod stratum-word ((s radix-summary-stratum) w) (stratum-word (summary-backing s) w))
(defmethod (setf stratum-word) (v (s radix-summary-stratum) w)
  (setf (stratum-word (summary-backing s) w) v)
  (%radix-sync-word s w)
  v)
(defmethod stratum-charge ((s radix-summary-stratum))
  (+ (stratum-charge (summary-backing s)) (slot-value s 'summary-bytes)))
(defmethod seal-stratum ((s radix-summary-stratum))
  (let ((ph (seal-stratum (summary-backing s))))
    (%radix-rebuild-all s)
    ph))
(defmethod begin-stratum-use ((s radix-summary-stratum)) (begin-stratum-use (summary-backing s)))
(defmethod retire-stratum ((s radix-summary-stratum)) (retire-stratum (summary-backing s)))
(defmethod fail-stratum ((s radix-summary-stratum)) (fail-stratum (summary-backing s)))
(defmethod stratum-ref ((s radix-summary-stratum) idx) (stratum-ref (summary-backing s) idx))
(defmethod (setf stratum-ref) (v (s radix-summary-stratum) idx)
  (let ((res (setf (stratum-ref (summary-backing s) idx) v)))
    (%radix-sync-word s (ash idx -6))
    res))
(defmethod stratum-clear ((s radix-summary-stratum))
  (stratum-clear (summary-backing s))
  (let ((lvl (slot-value s 'leaf)))
    (loop while lvl do
      (fill (slot-value lvl 'words) 0)
      (setf lvl (slot-value lvl 'parent))))
  s)

(defun %radix-next-nonempty-word (summary start-word)
  "Find lowest backing word index >= START-WORD that is nonzero via O(log N) summary ascent/descent."
  (declare (type fixnum start-word))
  (let* ((backing (summary-backing summary))
         (total-words (stratum-word-count backing)))
    (when (>= start-word total-words) (return-from %radix-next-nonempty-word nil))
    (let ((level (slot-value summary 'leaf))
          (idx start-word))
      (declare (type fixnum idx))
      ;; Ascend until we find a word with a set bit >= (idx mod 32)
      (loop
        (let* ((widx (ash idx -5))
               (bidx (logand idx 31))
               (words (slot-value level 'words)))
          (declare (type fixnum widx bidx) (type (simple-array (unsigned-byte 32) (*)) words))
          (when (>= widx (length words)) (return-from %radix-next-nonempty-word nil))
          (let* ((w (aref words widx))
                 (masked (logand w (ldb (byte 32 0) (ash #xffffffff bidx)))))
            (declare (type (unsigned-byte 32) w masked))
            (when (plusp masked)
              ;; Descend from this set bit back to leaf!
              (let ((cur-idx (+ (ash widx 5) (1- (integer-length (logand masked (- masked)))))))
                (loop for child = (slot-value level 'child) while child do
                  (setf level child)
                  (let ((cw (aref (slot-value level 'words) cur-idx)))
                    (setf cur-idx (+ (ash cur-idx 5) (1- (integer-length (logand cw (- cw))))))))
                (return-from %radix-next-nonempty-word
                  (when (< cur-idx total-words) cur-idx))))
            (let ((parent (slot-value level 'parent)))
              (unless parent (return-from %radix-next-nonempty-word nil))
              (setf level parent
                    idx (1+ widx)))))))))

(defmethod stratum-next-set-cell ((s radix-summary-stratum) start-index)
  (declare (type fixnum start-index))
  (require-stratum-iterable s)
  (let* ((backing (summary-backing s))
         (total (stratum-cell-count backing))
         (clamped (max 0 start-index)))
    (when (>= clamped total) (return-from stratum-next-set-cell (values nil nil)))
    (let* ((widx (ash clamped -6))
           (first-bit (logand clamped 63))
           (w (stratum-word backing widx))
           (masked (if (plusp first-bit) (logand w (%u64-high-bits-mask first-bit)) w)))
      (declare (type (unsigned-byte 64) w masked))
      (when (plusp masked)
        (let ((idx (+ (ash widx 6) (%u64-lowest-set-bit masked))))
          (return-from stratum-next-set-cell
            (if (< idx total) (values idx t) (values nil nil)))))
      (let ((next-w (%radix-next-nonempty-word s (1+ widx))))
        (if next-w
            (let* ((nw (stratum-word backing next-w))
                   (idx (+ (ash next-w 6) (%u64-lowest-set-bit nw))))
              (if (< idx total) (values idx t) (values nil nil)))
            (values nil nil))))))

;;; ---------------------------------------------------------------------------
;;; 2. Count Summary Stratum (SUM-Projected Tournament Occupancy Tree)
;;; ---------------------------------------------------------------------------
(defclass count-summary-stratum (stratum exact-stratum nondestructive-stratum)
  ((backing :type stratum :initarg :backing :reader summary-backing)
   (size :type (and fixnum (integer 1 *)) :initarg :size)
   (tree :type (simple-array (unsigned-byte 32) (*)) :initarg :tree)))

(defun %count-tree-set-leaf (tree size idx occupied-bit)
  (declare (type (simple-array (unsigned-byte 32) (*)) tree)
           (type fixnum size idx) (type bit occupied-bit))
  (let* ((pos (+ size idx))
         (old (aref tree pos)))
    (unless (= old occupied-bit)
      (let ((delta (- occupied-bit old)))
        (declare (type fixnum delta))
        (setf (aref tree pos) occupied-bit)
        (loop while (> pos 1) do
          (setf pos (ash pos -1))
          (setf (aref tree pos) (+ (aref tree pos) delta)))))))

(defun make-count-summary-stratum (backing)
  (unless (typep backing 'stratum)
    (error 'stratum-contract-error :stratum backing
           :message "Count summary stratum requires a STRATUM backing"))
  (let* ((n (stratum-cell-count backing))
         (size 1))
    (loop while (< size n) do (setf size (ash size 1)))
    (let* ((tree (make-array (ash size 1) :element-type '(unsigned-byte 32) :initial-element 0))
           (s (make-instance 'count-summary-stratum :backing backing :size size :tree tree))
           (default (stratum-default backing)))
      (dotimes (i n s)
        (unless (eql (stratum-ref backing i) default)
          (%count-tree-set-leaf tree size i 1))))))

(defun count-summary-total (summary)
  (aref (slot-value summary 'tree) 1))

(defun count-summary-subtree-count (summary start end)
  "O(log N) exact count of occupied cells in [START, END)."
  (declare (type fixnum start end))
  (let* ((size (slot-value summary 'size))
         (tree (slot-value summary 'tree))
         (l (+ size (max 0 start)))
         (r (+ size (min (stratum-cell-count summary) end)))
         (acc 0))
    (declare (type fixnum size l r acc) (type (simple-array (unsigned-byte 32) (*)) tree))
    (loop while (< l r) do
      (when (oddp l) (incf acc (aref tree l)) (incf l))
      (when (oddp r) (decf r) (incf acc (aref tree r)))
      (setf l (ash l -1) r (ash r -1)))
    acc))

(defmethod stratum-cell-count ((s count-summary-stratum)) (stratum-cell-count (summary-backing s)))
(defmethod stratum-default ((s count-summary-stratum)) (stratum-default (summary-backing s)))
(defmethod stratum-phase ((s count-summary-stratum)) (stratum-phase (summary-backing s)))
(defmethod stratum-shared-p ((s count-summary-stratum)) (stratum-shared-p (summary-backing s)))
(defmethod stratum-charge ((s count-summary-stratum))
  (+ (stratum-charge (summary-backing s)) (* 4 (length (slot-value s 'tree)))))
(defmethod seal-stratum ((s count-summary-stratum)) (seal-stratum (summary-backing s)))
(defmethod begin-stratum-use ((s count-summary-stratum)) (begin-stratum-use (summary-backing s)))
(defmethod retire-stratum ((s count-summary-stratum)) (retire-stratum (summary-backing s)))
(defmethod fail-stratum ((s count-summary-stratum)) (fail-stratum (summary-backing s)))
(defmethod stratum-ref ((s count-summary-stratum) idx) (stratum-ref (summary-backing s) idx))
(defmethod (setf stratum-ref) (v (s count-summary-stratum) idx)
  (let ((res (setf (stratum-ref (summary-backing s) idx) v)))
    (%count-tree-set-leaf (slot-value s 'tree) (slot-value s 'size) idx
                          (if (eql res (stratum-default (summary-backing s))) 0 1))
    res))
(defmethod stratum-clear ((s count-summary-stratum))
  (stratum-clear (summary-backing s))
  (fill (slot-value s 'tree) 0)
  s)

(defmethod stratum-next-set-cell ((s count-summary-stratum) start-index)
  (declare (type fixnum start-index))
  (require-stratum-iterable s)
  (let* ((total (stratum-cell-count s))
         (clamped (max 0 start-index))
         (size (slot-value s 'size))
         (tree (slot-value s 'tree)))
    (declare (type fixnum total clamped size) (type (simple-array (unsigned-byte 32) (*)) tree))
    (when (or (>= clamped total) (zerop (aref tree 1)))
      (return-from stratum-next-set-cell (values nil nil)))
    (let ((node (+ size clamped)))
      (when (plusp (aref tree node))
        (return-from stratum-next-set-cell (values clamped t)))
      ;; Walk up to find first right-sibling subtree with nonzero count
      (loop
        (when (= node 1) (return-from stratum-next-set-cell (values nil nil)))
        (if (evenp node)
            (let ((right (1+ node)))
              (when (plusp (aref tree right))
                (setf node right)
                (return))
              (setf node (ash node -1)))
            (setf node (ash node -1))))
      ;; Descend leftmost occupied child
      (loop while (< node size) do
        (let ((left (ash node 1)))
          (setf node (if (plusp (aref tree left)) left (1+ left)))))
      (let ((idx (- node size)))
        (if (< idx total) (values idx t) (values nil nil))))))

;;; ---------------------------------------------------------------------------
;;; 3. Collector-Private Bounded Active Stratum (Cold-Rejects Shared Strata!)
;;; ---------------------------------------------------------------------------
(defclass bounded-active-stratum (stratum exact-stratum nondestructive-stratum private-stratum)
  ((backing :type stratum :initarg :backing :reader summary-backing)
   (entries :type (simple-array (unsigned-byte 32) (*)) :initarg :entries)
   (positions :type (simple-array (unsigned-byte 32) (*)) :initarg :positions)
   (count :type fixnum :initform 0 :reader bounded-active-count)))

(defconstant +active-absent+ #xffffffff)

(defun make-bounded-active-stratum (backing &key capacity)
  "Collector-private fixed-capacity active index with O(1) add/remove (swap-pop).
Cold-rejects shared/concurrent strata because append-only active indices race."
  (unless (typep backing 'stratum)
    (error 'stratum-contract-error :stratum backing
           :message "Bounded active stratum requires a STRATUM backing"))
  (when (stratum-shared-p backing)
    (error 'stratum-contract-error :stratum backing
           :message "Active index is collector-private; shared concurrent strata are forbidden"))
  (let* ((n (stratum-cell-count backing))
         (cap (or capacity n)))
    (unless (and (typep cap 'fixnum) (plusp cap))
      (error 'stratum-contract-error :stratum backing :message "Active capacity must be positive"))
    (let* ((entries (make-array cap :element-type '(unsigned-byte 32) :initial-element 0))
           (positions (make-array n :element-type '(unsigned-byte 32)
                                  :initial-element +active-absent+))
           (s (make-instance 'bounded-active-stratum
                             :backing backing :entries entries :positions positions))
           (default (stratum-default backing)))
      (dotimes (i n s)
        (unless (eql (stratum-ref backing i) default)
          (%active-add s i))))))

(defun bounded-active-capacity (s) (length (slot-value s 'entries)))

(defun %active-add (s idx)
  (let ((positions (slot-value s 'positions)))
    (when (= (aref positions idx) +active-absent+)
      (let ((c (bounded-active-count s))
            (entries (slot-value s 'entries)))
        (when (>= c (length entries))
          (error 'stratum-contract-error :stratum s :message "Bounded active index capacity exhausted"))
        (setf (aref entries c) idx
              (aref positions idx) c
              (slot-value s 'count) (1+ c))))))

(defun %active-remove (s idx)
  (let* ((positions (slot-value s 'positions))
         (pos (aref positions idx)))
    (unless (= pos +active-absent+)
      (let* ((entries (slot-value s 'entries))
             (last-pos (1- (bounded-active-count s)))
             (last-idx (aref entries last-pos)))
        (setf (aref entries pos) last-idx
              (aref positions last-idx) pos
              (aref positions idx) +active-absent+
              (slot-value s 'count) last-pos)))))

(defmethod stratum-cell-count ((s bounded-active-stratum)) (stratum-cell-count (summary-backing s)))
(defmethod stratum-default ((s bounded-active-stratum)) (stratum-default (summary-backing s)))
(defmethod stratum-phase ((s bounded-active-stratum)) (stratum-phase (summary-backing s)))
(defmethod stratum-charge ((s bounded-active-stratum))
  (+ (stratum-charge (summary-backing s))
     (* 4 (length (slot-value s 'entries)))
     (* 4 (length (slot-value s 'positions)))))
(defmethod seal-stratum ((s bounded-active-stratum)) (seal-stratum (summary-backing s)))
(defmethod begin-stratum-use ((s bounded-active-stratum)) (begin-stratum-use (summary-backing s)))
(defmethod retire-stratum ((s bounded-active-stratum)) (retire-stratum (summary-backing s)))
(defmethod fail-stratum ((s bounded-active-stratum)) (fail-stratum (summary-backing s)))
(defmethod stratum-ref ((s bounded-active-stratum) idx) (stratum-ref (summary-backing s) idx))
(defmethod (setf stratum-ref) (v (s bounded-active-stratum) idx)
  (let* ((backing (summary-backing s))
         (res (setf (stratum-ref backing idx) v)))
    (if (eql res (stratum-default backing))
        (%active-remove s idx)
        (%active-add s idx))
    res))
(defmethod stratum-clear ((s bounded-active-stratum))
  (stratum-clear (summary-backing s))
  (let ((entries (slot-value s 'entries))
        (positions (slot-value s 'positions)))
    (dotimes (i (bounded-active-count s))
      (setf (aref positions (aref entries i)) +active-absent+))
    (setf (slot-value s 'count) 0))
  s)
(defmethod stratum-map-set-cells ((s bounded-active-stratum) function)
  (require-stratum-iterable s)
  (let ((entries (slot-value s 'entries))
        (n (bounded-active-count s)))
    (dotimes (i n)
      (funcall function (aref entries i))))
  (values))
(defmethod stratum-next-set-cell ((s bounded-active-stratum) start-index)
  (stratum-next-set-cell (summary-backing s) start-index))

;;; ---------------------------------------------------------------------------
;;; 4. Two-Tier Adaptive RSet Stratum (Sparse Card List -> Coarse Region Bitmap)
;;; ---------------------------------------------------------------------------
(defclass two-tier-rset-stratum
    (stratum conservative-stratum nondestructive-stratum private-stratum)
  ((total-cards :type (and fixnum (integer 1 *)) :initarg :total-cards :reader stratum-cell-count)
   (cards-per-region :type (and fixnum (integer 1 *)) :initarg :cards-per-region)
   (cards-per-region-shift :type (and fixnum (integer 0 *)) :initarg :cpr-shift)
   (sparse :type (simple-array (unsigned-byte 32) (*)) :initarg :sparse)
   (sparse-count :type fixnum :initform 0 :reader rset-sparse-count)
   (coarse :type host-bit-stratum :initarg :coarse :reader rset-coarse-regions)
   (coarse-p :type boolean :initform nil :reader rset-coarse-p)))

(defun make-two-tier-rset-stratum (region-count cards-per-region &key (sparse-capacity 64))
  (unless (and (typep region-count 'fixnum) (plusp region-count)
               (%power-of-two-p cards-per-region)
               (typep sparse-capacity 'fixnum) (plusp sparse-capacity))
    (error 'stratum-contract-error :message "Invalid two-tier RSet geometry"))
  (make-instance 'two-tier-rset-stratum
                 :total-cards (* region-count cards-per-region)
                 :cards-per-region cards-per-region
                 :cpr-shift (%power-of-two-shift cards-per-region)
                 :sparse (make-array sparse-capacity :element-type '(unsigned-byte 32)
                                     :initial-element 0)
                 :coarse (make-host-bit-stratum region-count)))

(defmethod stratum-charge ((r two-tier-rset-stratum))
  (+ (* 4 (length (slot-value r 'sparse)))
     (stratum-charge (rset-coarse-regions r))))

(defun rset-add-card (rset card-index)
  "Insert CARD-INDEX into sparse buffer; coarsens seamlessly to source-region bitmap on overflow."
  (declare (type fixnum card-index))
  (require-stratum-writable rset)
  (%check-cell-index rset card-index)
  (let ((cpr-shift (slot-value rset 'cards-per-region-shift))
        (coarse (rset-coarse-regions rset)))
    (if (rset-coarse-p rset)
        (setf (stratum-ref coarse (ash card-index (- cpr-shift))) 1)
        (let ((sparse (slot-value rset 'sparse))
              (count (rset-sparse-count rset)))
          (declare (type (simple-array (unsigned-byte 32) (*)) sparse) (type fixnum count))
          (dotimes (i count)
            (when (= (aref sparse i) card-index)
              (return-from rset-add-card 1)))
          (if (< count (length sparse))
              (progn
                (setf (aref sparse count) card-index
                      (slot-value rset 'sparse-count) (1+ count))
                1)
              (progn
                ;; Coarsen: project every sparse card into coarse source-region bitmap!
                (dotimes (i count)
                  (setf (stratum-ref coarse (ash (aref sparse i) (- cpr-shift))) 1))
                (setf (stratum-ref coarse (ash card-index (- cpr-shift))) 1
                      (slot-value rset 'sparse-count) 0
                      (slot-value rset 'coarse-p) t)
                1))))))

(defun rset-contains-card-p (rset card-index)
  (declare (type fixnum card-index))
  (require-stratum-readable rset)
  (%check-cell-index rset card-index)
  (if (rset-coarse-p rset)
      (= 1 (stratum-ref (rset-coarse-regions rset)
                        (ash card-index (- (slot-value rset 'cards-per-region-shift)))))
      (let ((sparse (slot-value rset 'sparse))
            (count (rset-sparse-count rset)))
        (dotimes (i count nil)
          (when (= (aref sparse i) card-index)
            (return t))))))

(defmethod stratum-ref ((r two-tier-rset-stratum) card-index)
  (if (rset-contains-card-p r card-index) 1 0))
(defmethod (setf stratum-ref) (value (r two-tier-rset-stratum) card-index)
  (if (zerop value)
      0
      (rset-add-card r card-index)))
(defmethod stratum-clear ((r two-tier-rset-stratum))
  (require-stratum-clearable r)
  (setf (slot-value r 'sparse-count) 0
        (slot-value r 'coarse-p) nil)
  (stratum-clear (rset-coarse-regions r))
  (setf (stratum-phase r) :open)
  r)

(defun rset-map-cards (rset card-fn)
  "Visit every remembered card (or every card in coarsened source regions when overflowed)."
  (require-stratum-iterable rset)
  (if (rset-coarse-p rset)
      (let ((cpr (slot-value rset 'cards-per-region))
            (cpr-shift (slot-value rset 'cards-per-region-shift))
            (coarse (rset-coarse-regions rset)))
        (let ((cursor 0))
          (loop
            (multiple-value-bind (reg present) (stratum-next-set-cell coarse cursor)
              (unless present (return))
              (setf cursor (1+ reg))
              (let ((base (ash reg cpr-shift)))
                (dotimes (off cpr)
                  (funcall card-fn (+ base off))))))))
      (let ((sparse (slot-value rset 'sparse))
            (count (rset-sparse-count rset)))
        (dotimes (i count)
          (funcall card-fn (aref sparse i)))))
  (values))

(defmethod stratum-map-set-cells ((r two-tier-rset-stratum) fn)
  (rset-map-cards r fn))
