(in-package #:clamsara.strata)

;;; ---------------------------------------------------------------------------
;;; Coarsened Summary Towers & Adaptive Sparse Views Over Strata
;;;   1. RADIX-SUMMARY-STRATUM  -- 64-ary OR-projected bit tower (monotone-only on shared)
;;;   2. COUNT-SUMMARY-STRATUM  -- Binary SUM-projected occupancy/tournament tree (zero spinlocks)
;;;   3. BOUNDED-ACTIVE-STRATUM -- Collector-private fixed-capacity active index
;;;   4. TWO-TIER-RSET-STRATUM  -- Sparse UB32 card list -> coarsened region bitmap (private & shared)
;;; ---------------------------------------------------------------------------

(defmacro %define-summary-delegators (class &rest methods)
  "Delegate simple stratum protocol methods from wrapper CLASS to (SUMMARY-BACKING S)."
  `(progn
     ,@(loop for spec in methods
             collect (if (consp spec)
                         (destructuring-bind (name &rest args) spec
                           `(defmethod ,name ((s ,class) ,@args)
                              (,name (summary-backing s) ,@args)))
                         `(defmethod ,spec ((s ,class))
                            (,spec (summary-backing s)))))))

;;; ---------------------------------------------------------------------------
;;; 1. Radix Summary Stratum (64-ary OR-Summary Tower over any BIT-STRATUM;
;;;    lock-free monotone 0->1 CAS-U64-VECTOR propagation on :SHARED-P backings;
;;;    concurrent clear-propagation while :OPEN is forbidden to eliminate lost updates!)
;;; ---------------------------------------------------------------------------
(defclass radix-summary-level ()
  ((words  :type (simple-array (unsigned-byte 64) (*)) :initarg :words :reader radix-level-words)
   (parent :type (or null radix-summary-level) :initform nil :accessor radix-level-parent)
   (child  :type (or null radix-summary-level) :initarg :child :reader radix-level-child)))

(defclass radix-summary-stratum (stratum bit-stratum exact-stratum nondestructive-stratum)
  ((backing       :type bit-stratum :initarg :backing :reader summary-backing)
   (leaf          :type radix-summary-level :initarg :leaf :reader radix-leaf)
   (root          :type radix-summary-level :initarg :root :reader radix-root)
   (summary-bytes :type fixnum :initarg :summary-bytes :reader radix-summary-bytes)))

(defun %build-radix-tower (word-count)
  "Build 64-ary summary tower summarizing WORD-COUNT 64-bit backing words."
  (let* ((leaf-n (max 1 (ash (+ word-count 63) -6)))
         (leaf (make-instance 'radix-summary-level :child nil
                              :words (make-array leaf-n :element-type '(unsigned-byte 64)
                                                 :initial-element 0))))
    (labels ((build (cur bytes)
               (declare (type radix-summary-level cur) (type fixnum bytes))
               (let ((n (length (radix-level-words cur))))
                 (if (<= n 1)
                     (values leaf cur bytes)
                     (let* ((pn (ash (+ n 63) -6))
                            (parent (make-instance 'radix-summary-level :child cur
                                                   :words (make-array pn :element-type '(unsigned-byte 64)
                                                                      :initial-element 0))))
                       (setf (radix-level-parent cur) parent)
                       (build parent (+ bytes (* 8 pn))))))))
      (build leaf (* 8 leaf-n)))))

(defun %radix-clear-tower (leaf)
  (labels ((clear (lvl)
             (when lvl
               (let ((lvl (the radix-summary-level lvl)))
                 (fill (radix-level-words lvl) 0)
                 (clear (radix-level-parent lvl))))))
    (clear leaf)))

(defun %radix-level-set-private (level bit-index value)
  (declare (type radix-summary-level level) (type fixnum bit-index) (type bit value))
  (let* ((widx (ash bit-index -6))
         (bidx (logand bit-index 63))
         (words (radix-level-words level))
         (mask (the (unsigned-byte 64) (ash 1 bidx)))
         (old (aref words widx))
         (new (if (= value 1) (logior old mask) (logandc2 old mask))))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type fixnum widx bidx) (type (unsigned-byte 64) mask old new))
    (unless (= old new)
      (setf (aref words widx) new)
      (when (not (eq (zerop old) (zerop new)))
        (let ((parent (radix-level-parent level)))
          (when parent
            (%radix-level-set-private parent widx (if (zerop new) 0 1))))))))

(defun %radix-level-set-one-atomic (level bit-index)
  "Lock-free monotone 0->1 ascent through the radix summary tower via CAS-U64-VECTOR.
Never clears bits while :OPEN, eliminating the concurrent set/clear lost-update race."
  (declare (type radix-summary-level level) (type fixnum bit-index))
  (labels ((ascend (lvl idx)
             (declare (type radix-summary-level lvl) (type fixnum idx))
             (let* ((widx (ash idx -6))
                    (bidx (logand idx 63))
                    (mask (the (unsigned-byte 64) (ash 1 bidx))))
               (declare (type fixnum widx bidx) (type (unsigned-byte 64) mask))
               (%u64-words-atomic-or (radix-level-words lvl) widx mask)
               (let ((parent (radix-level-parent lvl)))
                 (when parent (ascend parent widx))))))
    (ascend level bit-index)))

(defun %radix-sync-word-private (summary backing-word-index)
  (let ((w (stratum-word (summary-backing summary) backing-word-index)))
    (%radix-level-set-private (radix-leaf summary) backing-word-index (if (zerop w) 0 1))))

(defun %radix-rebuild-all (summary)
  (%radix-clear-tower (radix-leaf summary))
  (let ((backing (summary-backing summary)))
    (dotimes (w (stratum-word-count backing))
      (unless (zerop (stratum-word backing w))
        (%radix-level-set-private (radix-leaf summary) w 1)))))

(defgeneric make-radix-summary-stratum (backing)
  (:documentation "Construct a hierarchical 64-way radix occupancy summary tower over BIT-STRATUM."))
(defmethod make-radix-summary-stratum ((backing bit-stratum))
  (multiple-value-bind (leaf root bytes) (%build-radix-tower (stratum-word-count backing))
    (let ((s (make-instance 'radix-summary-stratum
                            :backing backing :leaf leaf :root root :summary-bytes bytes)))
      (unless (eq (stratum-phase backing) :failed)
        (%radix-rebuild-all s))
      s)))
(defmethod make-radix-summary-stratum (backing)
  (error 'stratum-contract-error :stratum backing
         :message "Radix summary stratum requires a BIT-STRATUM backing"))

(%define-summary-delegators radix-summary-stratum
  stratum-cell-count stratum-phase stratum-shared-p stratum-word-count
  begin-stratum-use retire-stratum fail-stratum release-stratum
  (stratum-word w) (stratum-ref idx))

(defmethod (setf stratum-word) (v (s radix-summary-stratum) w)
  (when (stratum-shared-p s)
    (error 'stratum-contract-error :stratum s
           :message "Shared RADIX-SUMMARY-STRATUM is monotone-only while :OPEN; direct word writes are forbidden"))
  (setf (stratum-word (summary-backing s) w) v)
  (%radix-sync-word-private s w)
  v)

(defmethod stratum-charge ((s radix-summary-stratum))
  (+ (stratum-charge (summary-backing s)) (radix-summary-bytes s)))

(defmethod seal-stratum ((s radix-summary-stratum))
  (let ((ph (seal-stratum (summary-backing s))))
    (%radix-rebuild-all s)
    ph))

(defmethod (setf stratum-ref) (v (s radix-summary-stratum) idx)
  (let ((backing (summary-backing s)))
    (if (stratum-shared-p backing)
        (progn
          (when (zerop v)
            (error 'stratum-contract-error :stratum s
                   :message "Shared RADIX-SUMMARY-STRATUM is monotone-only while :OPEN; clearing cells requires STRATUM-CLEAR after sealing"))
          (let ((res (setf (stratum-ref backing idx) v)))
            (%radix-level-set-one-atomic (radix-leaf s) (ash idx -6))
            res))
        (let ((res (setf (stratum-ref backing idx) v)))
          (%radix-sync-word-private s (ash idx -6))
          res))))

(defmethod stratum-atomic-or ((s radix-summary-stratum) idx mask)
  (let ((prev (stratum-atomic-or (summary-backing s) idx mask)))
    (unless (zerop mask)
      (%radix-level-set-one-atomic (radix-leaf s) (ash idx -6)))
    prev))

(defmethod stratum-cas ((s radix-summary-stratum) idx expected new)
  (let ((backing (summary-backing s)))
    (when (and (stratum-shared-p backing) (zerop new))
      (error 'stratum-contract-error :stratum s
             :message "Shared RADIX-SUMMARY-STRATUM forbids clearing bits via STRATUM-CAS while :OPEN"))
    (multiple-value-bind (obs won) (stratum-cas backing idx expected new)
      (when won
        (if (stratum-shared-p backing)
            (%radix-level-set-one-atomic (radix-leaf s) (ash idx -6))
            (%radix-sync-word-private s (ash idx -6))))
      (values obs won))))

(defmethod stratum-clear-range ((s radix-summary-stratum) start-index end-index)
  (declare (type fixnum start-index end-index))
  (let ((backing (summary-backing s)))
    (when (stratum-shared-p backing)
      (error 'stratum-contract-error :stratum s
             :message "Shared RADIX-SUMMARY-STRATUM forbids STRATUM-CLEAR-RANGE while :OPEN"))
    (stratum-clear-range backing start-index end-index)
    (when (< start-index end-index)
      (loop for w of-type fixnum from (ash start-index -6) to (ash (1- end-index) -6) do
        (%radix-sync-word-private s w))))
  s)

(defmethod stratum-clear ((s radix-summary-stratum))
  (stratum-clear (summary-backing s))
  (%radix-clear-tower (radix-leaf s))
  s)

(defun %radix-next-nonempty-word (summary start-word)
  "Find lowest backing word index >= START-WORD that is nonzero via O(log N) summary ascent/descent."
  (declare (type fixnum start-word))
  (let ((total-words (stratum-word-count (summary-backing summary))))
    (declare (type fixnum total-words))
    (labels ((descend (lvl cur-idx)
               (declare (type radix-summary-level lvl) (type fixnum cur-idx))
               (let ((child (radix-level-child lvl)))
                 (if child
                     (let ((cw (aref (radix-level-words child) cur-idx)))
                       (declare (type (unsigned-byte 64) cw))
                       (when (plusp cw)
                         (descend child (+ (ash cur-idx 6) (%u64-lowest-set-bit cw)))))
                     (when (< cur-idx total-words) cur-idx))))
             (ascend (lvl idx)
               (declare (type radix-summary-level lvl) (type fixnum idx))
               (let* ((widx (ash idx -6))
                      (bidx (logand idx 63))
                      (words (radix-level-words lvl)))
                 (declare (type fixnum widx bidx)
                          (type (simple-array (unsigned-byte 64) (*)) words))
                 (when (< widx (length words))
                   (let* ((w (aref words widx))
                          (masked (if (plusp bidx) (logand w (%u64-high-bits-mask bidx)) w)))
                     (declare (type (unsigned-byte 64) w masked))
                     (if (plusp masked)
                         (descend lvl (+ (ash widx 6) (%u64-lowest-set-bit masked)))
                         (let ((parent (radix-level-parent lvl)))
                           (when parent (ascend parent (1+ widx))))))))))
      (when (< start-word total-words)
        (ascend (radix-leaf summary) start-word)))))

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
            (let ((nw (stratum-word backing next-w)))
              (declare (type (unsigned-byte 64) nw))
              (if (zerop nw)
                  (values nil nil)
                  (let ((idx (+ (ash next-w 6) (%u64-lowest-set-bit nw))))
                    (if (< idx total) (values idx t) (values nil nil)))))
            (values nil nil))))))

;;; ---------------------------------------------------------------------------
;;; 2. Count Summary Stratum (SUM-Projected Tournament Occupancy Tree)
;;;    Zero spinlocks: supports live incremental updates on private backings;
;;;    on :SHARED-P backings, live writes are forbidden and the summary tree is
;;;    built/synced exclusively from a :SEALED view (matching spec concurrency laws).
;;; ---------------------------------------------------------------------------
(defclass count-summary-stratum (stratum exact-stratum nondestructive-stratum)
  ((backing :type stratum :initarg :backing :reader summary-backing)
   (size    :type (and fixnum (integer 1 *)) :initarg :size :reader %count-summary-size)
   (tree    :type (simple-array (unsigned-byte 32) (*)) :initarg :tree :reader %count-summary-tree)))

(defclass bit-count-summary-stratum (count-summary-stratum bit-stratum) ())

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

(defun %count-sync-cell-private (s idx)
  (let* ((backing (summary-backing s))
         (default (stratum-default backing))
         (occ (if (eql (stratum-ref backing idx) default) 0 1)))
    (%count-tree-set-leaf (%count-summary-tree s) (%count-summary-size s) idx occ)))

(defun %count-rebuild-all (s)
  (let* ((backing (summary-backing s))
         (tree (%count-summary-tree s))
         (size (%count-summary-size s))
         (n (stratum-cell-count backing))
         (default (stratum-default backing)))
    (fill tree 0)
    (dotimes (i n)
      (unless (eql (stratum-ref backing i) default)
        (%count-tree-set-leaf tree size i 1)))))

(defgeneric %count-summary-class (backing))
(defmethod %count-summary-class (backing) (declare (ignore backing)) 'count-summary-stratum)
(defmethod %count-summary-class ((backing bit-stratum)) 'bit-count-summary-stratum)

(defgeneric make-count-summary-stratum (backing)
  (:documentation "Construct a SUM-projected tournament occupancy tree over BACKING.
On private backings, live writes update the tree in O(log N).
On shared backings, live writes through COUNT-SUMMARY-STRATUM are forbidden;
mutate BACKING directly while :OPEN and call SEAL-STRATUM (or construct over an
already-:SEALED backing) to materialize the exact count tree with zero locks."))
(defmethod make-count-summary-stratum ((backing stratum))
  (let ((n (stratum-cell-count backing))
        (size 1))
    (loop while (< size n) do (setf size (ash size 1)))
    (let* ((tree (make-array (ash size 1) :element-type '(unsigned-byte 32) :initial-element 0))
           (s (make-instance (%count-summary-class backing)
                             :backing backing :size size :tree tree))
           (ph (stratum-phase backing)))
      (when (and (not (eq ph :failed))
                 (or (not (stratum-shared-p backing))
                     (eq ph :sealed)
                     (eq ph :in-use)))
        (%count-rebuild-all s))
      s)))
(defmethod make-count-summary-stratum (backing)
  (error 'stratum-contract-error :stratum backing
         :message "Count summary stratum requires a STRATUM backing"))

(defun %require-count-summary-queryable (summary)
  (if (stratum-shared-p summary)
      (require-stratum-iterable summary)
      (require-stratum-readable summary)))

(defun count-summary-total (summary)
  (%require-count-summary-queryable summary)
  (aref (%count-summary-tree summary) 1))

(defun count-summary-subtree-count (summary start end)
  "O(log N) exact count of occupied cells in [START, END)."
  (declare (type fixnum start end))
  (%require-count-summary-queryable summary)
  (let* ((size (%count-summary-size summary))
         (tree (%count-summary-tree summary))
         (l (+ size (max 0 start)))
         (r (+ size (min (stratum-cell-count summary) end)))
         (acc 0))
    (declare (type fixnum size l r acc) (type (simple-array (unsigned-byte 32) (*)) tree))
    (loop while (< l r) do
      (when (oddp l) (incf acc (aref tree l)) (incf l))
      (when (oddp r) (decf r) (incf acc (aref tree r)))
      (setf l (ash l -1) r (ash r -1)))
    acc))

(defun %reject-shared-count-write (s)
  (when (stratum-shared-p s)
    (error 'stratum-contract-error :stratum s
           :message "COUNT-SUMMARY-STRATUM disallows live writes on shared backings; write backing directly and sync via SEAL-STRATUM")))

(%define-summary-delegators count-summary-stratum
  stratum-cell-count stratum-default stratum-phase stratum-shared-p
  begin-stratum-use retire-stratum fail-stratum release-stratum
  (stratum-ref idx))

(defmethod stratum-charge ((s count-summary-stratum))
  (+ (stratum-charge (summary-backing s)) (* 4 (length (%count-summary-tree s)))))

(defmethod seal-stratum ((s count-summary-stratum))
  (let ((ph (seal-stratum (summary-backing s))))
    (%count-rebuild-all s)
    ph))

(defmethod (setf stratum-ref) (v (s count-summary-stratum) idx)
  (%reject-shared-count-write s)
  (let ((res (setf (stratum-ref (summary-backing s) idx) v)))
    (%count-sync-cell-private s idx)
    res))

(defmethod stratum-atomic-or ((s count-summary-stratum) idx mask)
  (%reject-shared-count-write s)
  (let ((prev (stratum-atomic-or (summary-backing s) idx mask)))
    (%count-sync-cell-private s idx)
    prev))

(defmethod stratum-cas ((s count-summary-stratum) idx expected new)
  (%reject-shared-count-write s)
  (multiple-value-bind (obs won) (stratum-cas (summary-backing s) idx expected new)
    (when won (%count-sync-cell-private s idx))
    (values obs won)))

(defmethod stratum-atomic-add ((s count-summary-stratum) idx delta)
  (%reject-shared-count-write s)
  (let ((prev (stratum-atomic-add (summary-backing s) idx delta)))
    (%count-sync-cell-private s idx)
    prev))

(defmethod stratum-clear-range ((s count-summary-stratum) start-index end-index)
  (%reject-shared-count-write s)
  (stratum-clear-range (summary-backing s) start-index end-index)
  (loop for i of-type fixnum from (max 0 start-index) below (min (stratum-cell-count s) end-index) do
    (%count-sync-cell-private s i))
  s)

(defmethod stratum-clear ((s count-summary-stratum))
  (stratum-clear (summary-backing s))
  (fill (%count-summary-tree s) 0)
  s)

(defmethod stratum-next-set-cell ((s count-summary-stratum) start-index)
  (declare (type fixnum start-index))
  (require-stratum-iterable s)
  (let* ((total (stratum-cell-count s))
         (clamped (max 0 start-index))
         (size (%count-summary-size s))
         (tree (%count-summary-tree s)))
    (declare (type fixnum total clamped size) (type (simple-array (unsigned-byte 32) (*)) tree))
    (when (or (>= clamped total) (zerop (aref tree 1)))
      (return-from stratum-next-set-cell (values nil nil)))
    (let ((node (+ size clamped)))
      (when (plusp (aref tree node))
        (return-from stratum-next-set-cell (values clamped t)))
      (loop
        (when (= node 1) (return-from stratum-next-set-cell (values nil nil)))
        (if (evenp node)
            (let ((right (1+ node)))
              (when (plusp (aref tree right))
                (setf node right)
                (return))
              (setf node (ash node -1)))
            (setf node (ash node -1))))
      (loop while (< node size) do
        (let ((left (ash node 1)))
          (setf node (if (plusp (aref tree left)) left (1+ left)))))
      (let ((idx (- node size)))
        (if (< idx total) (values idx t) (values nil nil))))))

;;; ---------------------------------------------------------------------------
;;; 3. Collector-Private Bounded Active Stratum (Cold-Rejects Shared Strata!)
;;; ---------------------------------------------------------------------------
(defclass bounded-active-stratum (stratum exact-stratum nondestructive-stratum private-stratum)
  ((backing   :type stratum :initarg :backing :reader summary-backing)
   (entries   :type (simple-array (unsigned-byte 32) (*)) :initarg :entries :reader %active-entries)
   (positions :type (simple-array (unsigned-byte 32) (*)) :initarg :positions :reader %active-positions)
   (count     :type fixnum :initform 0 :accessor bounded-active-count)))

(defclass bit-bounded-active-stratum (bounded-active-stratum bit-stratum) ())

(defconstant +active-absent+ #xffffffff)

(defgeneric %bounded-active-class (backing))
(defmethod %bounded-active-class (backing) (declare (ignore backing)) 'bounded-active-stratum)
(defmethod %bounded-active-class ((backing bit-stratum)) 'bit-bounded-active-stratum)

(defgeneric make-bounded-active-stratum (backing &key capacity)
  (:documentation "Collector-private fixed-capacity active index with O(1) add/remove (swap-pop).
Cold-rejects shared/concurrent strata because append-only active indices race."))
(defmethod make-bounded-active-stratum ((backing stratum) &key capacity)
  (when (stratum-shared-p backing)
    (error 'stratum-contract-error :stratum backing
           :message "Active index is collector-private; shared concurrent strata are forbidden"))
  (let* ((n (stratum-cell-count backing))
         (cap (or capacity n)))
    (unless (and (typep cap 'fixnum) (plusp cap) (< n +active-absent+))
      (error 'stratum-contract-error :stratum backing
             :message "Active capacity must be positive and backing cell count < 2^32 - 1"))
    (let* ((entries (make-array cap :element-type '(unsigned-byte 32) :initial-element 0))
           (positions (make-array n :element-type '(unsigned-byte 32)
                                  :initial-element +active-absent+))
           (s (make-instance (%bounded-active-class backing)
                             :backing backing :entries entries :positions positions))
           (default (stratum-default backing)))
      (dotimes (i n s)
        (unless (eql (stratum-ref backing i) default)
          (%active-add s i))))))
(defmethod make-bounded-active-stratum (backing &key capacity)
  (declare (ignore capacity))
  (error 'stratum-contract-error :stratum backing
         :message "Bounded active stratum requires a STRATUM backing"))

(defun bounded-active-capacity (s) (length (%active-entries s)))

(defun %active-add (s idx)
  (let ((positions (%active-positions s)))
    (when (= (aref positions idx) +active-absent+)
      (let ((c (bounded-active-count s))
            (entries (%active-entries s)))
        (when (>= c (length entries))
          (error 'stratum-contract-error :stratum s :message "Bounded active index capacity exhausted"))
        (setf (aref entries c) idx
              (aref positions idx) c
              (bounded-active-count s) (1+ c))))))

(defun %active-remove (s idx)
  (let* ((positions (%active-positions s))
         (pos (aref positions idx)))
    (unless (= pos +active-absent+)
      (let* ((entries (%active-entries s))
             (last-pos (1- (bounded-active-count s)))
             (last-idx (aref entries last-pos)))
        (setf (aref entries pos) last-idx
              (aref positions last-idx) pos
              (aref positions idx) +active-absent+
              (bounded-active-count s) last-pos)))))

(%define-summary-delegators bounded-active-stratum
  stratum-cell-count stratum-default stratum-phase
  seal-stratum begin-stratum-use retire-stratum fail-stratum release-stratum
  (stratum-ref idx) (stratum-next-set-cell start-index))

(defmethod stratum-word-count ((s bit-bounded-active-stratum))
  (stratum-word-count (summary-backing s)))
(defmethod stratum-word ((s bit-bounded-active-stratum) word-idx)
  (stratum-word (summary-backing s) word-idx))
(defmethod stratum-word-count ((s bit-count-summary-stratum))
  (stratum-word-count (summary-backing s)))
(defmethod stratum-word ((s bit-count-summary-stratum) word-idx)
  (stratum-word (summary-backing s) word-idx))

(defmethod stratum-combine! ((destination bit-count-summary-stratum) (source bit-stratum) op)
  (require-stratum-writable destination)
  (require-stratum-readable source)
  (let ((n (stratum-cell-count destination)))
    (unless (= n (stratum-cell-count source))
      (error 'stratum-contract-error :stratum destination
             :message "STRATUM-COMBINE! requires matching cell counts"))
    (dotimes (i n destination)
      (let ((a (stratum-ref destination i))
            (b (stratum-ref source i)))
        (setf (stratum-ref destination i)
              (ecase op
                (:ior (logior a b))
                (:and (logand a b))
                (:andc2 (logandc2 a b))
                (:xor (logxor a b))))))))

(defmethod stratum-combine! ((destination bit-bounded-active-stratum) (source bit-stratum) op)
  (require-stratum-writable destination)
  (require-stratum-readable source)
  (let ((n (stratum-cell-count destination)))
    (unless (= n (stratum-cell-count source))
      (error 'stratum-contract-error :stratum destination
             :message "STRATUM-COMBINE! requires matching cell counts"))
    (dotimes (i n destination)
      (let ((a (stratum-ref destination i))
            (b (stratum-ref source i)))
        (setf (stratum-ref destination i)
              (ecase op
                (:ior (logior a b))
                (:and (logand a b))
                (:andc2 (logandc2 a b))
                (:xor (logxor a b))))))))

(defmethod stratum-charge ((s bounded-active-stratum))
  (+ (stratum-charge (summary-backing s))
     (* 4 (length (%active-entries s)))
     (* 4 (length (%active-positions s)))))

(defmethod (setf stratum-ref) (v (s bounded-active-stratum) idx)
  (let ((backing (summary-backing s)))
    (require-stratum-writable backing)
    (%check-cell-index backing idx)
    (unless (eql v (stratum-default backing))
      (when (and (= (aref (%active-positions s) idx) +active-absent+)
                 (>= (bounded-active-count s) (length (%active-entries s))))
        (error 'stratum-contract-error :stratum s
               :message "Bounded active index capacity exhausted")))
    (let ((res (setf (stratum-ref backing idx) v)))
      (if (eql res (stratum-default backing))
          (%active-remove s idx)
          (%active-add s idx))
      res)))

(defmethod stratum-clear ((s bounded-active-stratum))
  (stratum-clear (summary-backing s))
  (let ((entries (%active-entries s))
        (positions (%active-positions s)))
    (dotimes (i (bounded-active-count s))
      (setf (aref positions (aref entries i)) +active-absent+))
    (setf (bounded-active-count s) 0))
  s)

(defmethod stratum-map-set-cells ((s bounded-active-stratum) function)
  (require-stratum-iterable s)
  (let ((entries (%active-entries s))
        (n (bounded-active-count s)))
    (dotimes (i n)
      (funcall function (aref entries i))))
  (values))

;;; ---------------------------------------------------------------------------
;;; 4. Lock-Free Two-Tier Adaptive RSet Stratum (Sparse CAS Table -> Coarse Bitmap)
;;;    Zero spin-locks! Monotone CAS coarsening bit (#x8000000000000000) +
;;;    lock-free u64 CAS sparse slots (+RSET-EMPTY+ / +RSET-DELETED+) +
;;;    wait-free SHARED-HOST-BIT-STRATUM coarse region bitmap.
;;; ---------------------------------------------------------------------------
(defconstant +rset-empty+      #xffffffffffffffff)
(defconstant +rset-deleted+    #xfffffffffffffffe)
(defconstant +rset-coarse-bit+ #x8000000000000000)

(defclass two-tier-rset-stratum
    (stratum conservative-stratum nondestructive-stratum private-stratum)
  ((total-cards            :type (and fixnum (integer 1 *)) :initarg :total-cards :reader stratum-cell-count)
   (cards-per-region       :type (and fixnum (integer 1 *)) :initarg :cards-per-region :reader %rset-cpr)
   (cards-per-region-shift :type (and fixnum (integer 0 *)) :initarg :cpr-shift :reader %rset-cpr-shift)
   (sparse                 :type (simple-array (unsigned-byte 64) (*)) :initarg :sparse :reader %rset-sparse)
   (state-word             :type (simple-array (unsigned-byte 64) (1)) :initarg :state-word :reader %rset-state)
   (coarse                 :type shared-host-bit-stratum :initarg :coarse :reader rset-coarse-regions)))

(defclass shared-two-tier-rset-stratum (two-tier-rset-stratum atomic-stratum) ())

(defun make-two-tier-rset-stratum (region-count cards-per-region
                                   &key (sparse-capacity 64) shared-p (phase :open))
  (unless (and (typep region-count 'fixnum) (plusp region-count)
               (power-of-two-p cards-per-region)
               (typep sparse-capacity 'fixnum) (plusp sparse-capacity))
    (error 'stratum-contract-error :message "Invalid two-tier RSet geometry"))
  (let ((coarse (make-host-bit-stratum region-count :shared-p t :phase phase))
        (sparse (make-array sparse-capacity :element-type '(unsigned-byte 64) :initial-element +rset-empty+))
        (state (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
        (total (* region-count cards-per-region))
        (shift (%power-of-two-shift cards-per-region)))
    (make-instance (if shared-p 'shared-two-tier-rset-stratum 'two-tier-rset-stratum)
                   :phase phase :total-cards total :cards-per-region cards-per-region
                   :cpr-shift shift :sparse sparse :state-word state :coarse coarse)))

(defmethod stratum-shared-p ((r shared-two-tier-rset-stratum)) t)

(defmethod stratum-charge ((r two-tier-rset-stratum))
  (+ (* 8 (length (%rset-sparse r)))
     (stratum-charge (rset-coarse-regions r))
     8))

(defmacro %define-rset-lifecycle (name &key coarse-first)
  `(defmethod ,name ((r two-tier-rset-stratum))
     ,(if coarse-first
          `(progn (,name (rset-coarse-regions r)) (call-next-method))
          `(let ((ph (call-next-method)))
             (,name (rset-coarse-regions r))
             ph))))

(%define-rset-lifecycle seal-stratum)
(%define-rset-lifecycle begin-stratum-use)
(%define-rset-lifecycle retire-stratum)
(%define-rset-lifecycle fail-stratum :coarse-first t)
(%define-rset-lifecycle release-stratum :coarse-first t)

(declaim (inline %rset-state-load %rset-coarse-bit-p %rset-hwm))
(defun %rset-state-load (rset)
  (let ((st (aref (the (simple-array (unsigned-byte 64) (1)) (%rset-state rset)) 0)))
    (memory-fence-primitive :acquire)
    st))

(defun %rset-coarse-bit-p (state)
  (declare (type (unsigned-byte 64) state))
  (logbitp 63 state))

(defun %rset-hwm (state)
  (declare (type (unsigned-byte 64) state))
  (the fixnum (ldb (byte 32 0) state)))

(defun rset-coarse-p (rset)
  (%rset-coarse-bit-p (%rset-state-load rset)))

(defun rset-sparse-count (rset)
  (let ((st (%rset-state-load rset)))
    (if (%rset-coarse-bit-p st)
        0
        (let ((sparse (%rset-sparse rset))
              (hwm (%rset-hwm st))
              (cnt 0))
          (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm cnt))
          (dotimes (i hwm cnt)
            (let ((v (aref sparse i)))
              (when (and (/= v +rset-empty+) (/= v +rset-deleted+))
                (incf cnt))))))))

(defun rset-sparse-card (rset index)
  "Read the INDEX-th active stored card in sparse mode."
  (declare (type fixnum index))
  (require-stratum-readable rset)
  (let ((st (%rset-state-load rset)))
    (when (%rset-coarse-bit-p st)
      (error 'stratum-contract-error :stratum rset
             :message "RSET-SPARSE-CARD is invalid after coarsening"))
    (when (< index 0)
      (error 'stratum-bounds-error :stratum rset :index index
             :message "RSet sparse index out of bounds"))
    (let ((sparse (%rset-sparse rset))
          (hwm (%rset-hwm st))
          (seen 0))
      (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm seen))
      (dotimes (i hwm)
        (let ((v (aref sparse i)))
          (when (and (/= v +rset-empty+) (/= v +rset-deleted+))
            (when (= seen index)
              (return-from rset-sparse-card (the fixnum v)))
            (incf seen))))
      (error 'stratum-bounds-error :stratum rset :index index
             :message "RSet sparse index out of bounds"))))

(defun %coarse-region-bit-count (coarse)
  (let* ((words (%bit-words coarse))
         (n (length words))
         (acc 0))
    (declare (type (simple-array (unsigned-byte 64) (*)) words)
             (type fixnum n acc))
    (dotimes (i n acc)
      (incf acc (u64-logcount (aref words i))))))

(defun rset-count (rset)
  "Return sparse card count in sparse mode, or number of coarsened source regions in coarse mode."
  (require-stratum-readable rset)
  (if (rset-coarse-p rset)
      (%coarse-region-bit-count (rset-coarse-regions rset))
      (rset-sparse-count rset)))

(defun rset-empty-p (rset)
  "Return true iff RSET contains zero remembered cards / regions."
  (require-stratum-readable rset)
  (if (rset-coarse-p rset)
      (let* ((words (%bit-words (rset-coarse-regions rset)))
             (n (length words)))
        (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum n))
        (dotimes (i n t)
          (unless (zerop (aref words i))
            (return nil))))
      (zerop (rset-sparse-count rset))))

(defun %rset-coarsen-and-add (rset card-index)
  "Lock-free monotone transition from sparse to coarse mode, copying all valid sparse cards
into COARSE-REGIONS and setting CARD-INDEX's source region bit atomically."
  (declare (type fixnum card-index))
  (let ((st-vec (%rset-state rset))
        (sparse (%rset-sparse rset))
        (coarse (rset-coarse-regions rset))
        (cpr-shift (%rset-cpr-shift rset)))
    (declare (type (simple-array (unsigned-byte 64) (1)) st-vec)
             (type (simple-array (unsigned-byte 64) (*)) sparse)
             (type fixnum cpr-shift))
    ;; Set monotone COARSE bit atomically
    (loop
      (let ((old (aref st-vec 0)))
        (declare (type (unsigned-byte 64) old))
        (when (logbitp 63 old) (return))
        (when (= old (cas-u64-vector st-vec 0 old (logior old +rset-coarse-bit+)))
          (return))))
    (memory-fence-primitive :seq-cst)
    ;; Migrate every valid sparse entry into coarse bitmap (idempotent OR)
    (dotimes (i (length sparse))
      (let ((v (aref sparse i)))
        (when (and (/= v +rset-empty+) (/= v +rset-deleted+))
          (stratum-atomic-or coarse (ash (the fixnum v) (- cpr-shift)) 1))))
    (let ((prev (stratum-atomic-or coarse (ash card-index (- cpr-shift)) 1)))
      (values 1 (zerop prev)))))

(defun rset-add-card (rset card-index)
  "Lock-free insert of CARD-INDEX into sparse buffer; coarsens seamlessly to source-region
bitmap on overflow with zero lost cards. Returns (VALUES 1 newly-added-p)."
  (declare (type fixnum card-index))
  (require-stratum-writable rset)
  (%check-cell-index rset card-index)
  (let* ((st-vec (%rset-state rset))
         (sparse (%rset-sparse rset))
         (cap (length sparse))
         (coarse (rset-coarse-regions rset))
         (cpr-shift (%rset-cpr-shift rset))
         (card-u64 (the (unsigned-byte 64) card-index)))
    (declare (type (simple-array (unsigned-byte 64) (1)) st-vec)
             (type (simple-array (unsigned-byte 64) (*)) sparse)
             (type fixnum cap cpr-shift))
    (loop
      (let ((st (%rset-state-load rset)))
        (when (%rset-coarse-bit-p st)
          (let ((prev (stratum-atomic-or coarse (ash card-index (- cpr-shift)) 1)))
            (return (values 1 (zerop prev)))))
        (let ((hwm (%rset-hwm st))
              (del-slot -1))
          (declare (type fixnum hwm del-slot))
          ;; Fast duplicate check + deleted slot probe
          (dotimes (i hwm)
            (let ((v (aref sparse i)))
              (when (= v card-u64)
                (return-from rset-add-card (values 1 nil)))
              (when (and (< del-slot 0) (= v +rset-deleted+))
                (setf del-slot i))))
          ;; Try reclaiming a deleted slot via CAS first (prevents premature coarsening)
          (when (>= del-slot 0)
            (when (= +rset-deleted+ (cas-u64-vector sparse del-slot +rset-deleted+ card-u64))
              (memory-fence-primitive :seq-cst)
              (when (%rset-coarse-bit-p (%rset-state-load rset))
                (stratum-atomic-or coarse (ash card-index (- cpr-shift)) 1))
              (return (values 1 t))))
          ;; Try claiming a new tail slot via CAS on state-word
          (if (< hwm cap)
              (when (= st (cas-u64-vector st-vec 0 st (the (unsigned-byte 64) (1+ st))))
                (cas-u64-vector sparse hwm +rset-empty+ card-u64)
                (memory-fence-primitive :seq-cst)
                ;; If another thread coarsened concurrently right before our write, mirror into coarse!
                (when (%rset-coarse-bit-p (%rset-state-load rset))
                  (stratum-atomic-or coarse (ash card-index (- cpr-shift)) 1))
                (return (values 1 t)))
              (return (%rset-coarsen-and-add rset card-index))))))))

(defun rset-remove-card (rset card-index)
  "Lock-free remove of CARD-INDEX in sparse mode. Signals STRATUM-CONTRACT-ERROR if RSET
has already coarsened (use STRATUM-CLEAR)."
  (declare (type fixnum card-index))
  (require-stratum-writable rset)
  (%check-cell-index rset card-index)
  (let ((st (%rset-state-load rset)))
    (when (%rset-coarse-bit-p st)
      (error 'stratum-contract-error :stratum rset
             :message "Cannot clear individual card from a coarsened TWO-TIER-RSET-STRATUM; use STRATUM-CLEAR"))
    (let ((sparse (%rset-sparse rset))
          (hwm (%rset-hwm st))
          (card-u64 (the (unsigned-byte 64) card-index)))
      (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm))
      (dotimes (i hwm 0)
        (when (= (aref sparse i) card-u64)
          (cas-u64-vector sparse i card-u64 +rset-deleted+)))))
  0)

(defun rset-contains-card-p (rset card-index)
  (declare (type fixnum card-index))
  (require-stratum-readable rset)
  (%check-cell-index rset card-index)
  (let ((st (%rset-state-load rset)))
    (if (%rset-coarse-bit-p st)
        (= 1 (stratum-ref (rset-coarse-regions rset)
                          (ash card-index (- (%rset-cpr-shift rset)))))
        (let ((sparse (%rset-sparse rset))
              (hwm (%rset-hwm st))
              (card-u64 (the (unsigned-byte 64) card-index)))
          (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm))
          (dotimes (i hwm nil)
            (when (= (aref sparse i) card-u64)
              (return t)))))))

(defmethod stratum-ref ((r two-tier-rset-stratum) card-index)
  (if (rset-contains-card-p r card-index) 1 0))

(defmethod (setf stratum-ref) (value (r two-tier-rset-stratum) card-index)
  (if (zerop value)
      (rset-remove-card r card-index)
      (values (rset-add-card r card-index))))

(defmethod stratum-atomic-or ((r shared-two-tier-rset-stratum) card-index mask)
  (declare (type fixnum card-index))
  (require-stratum-writable r)
  (if (zerop mask)
      (stratum-ref r card-index)
      (multiple-value-bind (val newly-added) (rset-add-card r card-index)
        (declare (ignore val))
        (if newly-added 0 1))))

(defmethod stratum-next-set-cell ((r two-tier-rset-stratum) start-index)
  (declare (type fixnum start-index))
  (require-stratum-iterable r)
  (let ((total (stratum-cell-count r))
        (clamped (max 0 start-index))
        (st (%rset-state-load r)))
    (declare (type fixnum total clamped))
    (when (>= clamped total)
      (return-from stratum-next-set-cell (values nil nil)))
    (if (%rset-coarse-bit-p st)
        (let* ((cpr-shift (%rset-cpr-shift r))
               (start-reg (ash clamped (- cpr-shift))))
          (multiple-value-bind (reg present) (stratum-next-set-cell (rset-coarse-regions r) start-reg)
            (if present
                (let ((idx (max clamped (ash (the fixnum reg) cpr-shift))))
                  (if (< idx total) (values idx t) (values nil nil)))
                (values nil nil))))
        (let ((sparse (%rset-sparse r))
              (hwm (%rset-hwm st))
              (best nil))
          (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm))
          (dotimes (i hwm)
            (let ((c (aref sparse i)))
              (when (and (/= c +rset-empty+) (/= c +rset-deleted+)
                         (>= c clamped)
                         (or (null best) (< c (the fixnum best))))
                (setf best (the fixnum c)))))
          (if best (values best t) (values nil nil))))))

(defmethod stratum-clear ((r two-tier-rset-stratum))
  (require-stratum-clearable r)
  (fill (the (simple-array (unsigned-byte 64) (*)) (%rset-sparse r)) +rset-empty+)
  (let ((coarse (rset-coarse-regions r)))
    (when (eq (stratum-phase coarse) :open) (seal-stratum coarse))
    (when (member (stratum-phase coarse) '(:sealed :in-use)) (retire-stratum coarse))
    (stratum-clear coarse))
  (setf (aref (the (simple-array (unsigned-byte 64) (1)) (%rset-state r)) 0) 0)
  (memory-fence-primitive :release)
  (setf (stratum-phase r) :open)
  r)

(defun rset-map-cards (rset card-fn)
  "Visit every remembered card (or every card in coarsened source regions when overflowed)."
  (require-stratum-iterable rset)
  (let ((st (%rset-state-load rset)))
    (if (%rset-coarse-bit-p st)
        (let ((cpr (%rset-cpr rset))
              (cpr-shift (%rset-cpr-shift rset)))
          (do-set-bits (reg (rset-coarse-regions rset))
            (let ((base (ash reg cpr-shift)))
              (dotimes (off cpr)
                (funcall card-fn (+ base off))))))
        (let ((sparse (%rset-sparse rset))
              (hwm (%rset-hwm st)))
          (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm))
          (dotimes (i hwm)
            (let ((c (aref sparse i)))
              (when (and (/= c +rset-empty+) (/= c +rset-deleted+))
                (funcall card-fn (the fixnum c))))))))
  (values))

(defun rset-map-cards-concurrent (rset card-fn)
  "Lock-free concurrent RSet card scan safe while RSET remains :OPEN (never toggles phase!)."
  (let ((st (%rset-state-load rset)))
    (if (%rset-coarse-bit-p st)
        (let* ((cpr (%rset-cpr rset))
               (cpr-shift (%rset-cpr-shift rset))
               (words (%bit-words (rset-coarse-regions rset)))
               (nwords (length words)))
          (declare (type fixnum cpr cpr-shift nwords)
                   (type (simple-array (unsigned-byte 64) (*)) words))
          (dotimes (wi nwords)
            (let ((w (aref words wi)))
              (declare (type (unsigned-byte 64) w))
              (loop until (zerop w) do
                (let* ((lsb (logand w (- w)))
                       (bit (1- (integer-length lsb)))
                       (reg (+ (ash wi 6) bit))
                       (base (ash reg cpr-shift)))
                  (declare (type (unsigned-byte 64) lsb) (type fixnum bit reg base))
                  (dotimes (off cpr)
                    (funcall card-fn (+ base off)))
                  (setf w (logand w (1- w))))))))
        (let ((sparse (%rset-sparse rset))
              (hwm (%rset-hwm st)))
          (declare (type (simple-array (unsigned-byte 64) (*)) sparse) (type fixnum hwm))
          (dotimes (i hwm)
            (let ((c (aref sparse i)))
              (when (and (/= c +rset-empty+) (/= c +rset-deleted+))
                (funcall card-fn (the fixnum c))))))))
  (values))

(defmethod stratum-map-set-cells ((r two-tier-rset-stratum) fn)
  (rset-map-cards r fn))
