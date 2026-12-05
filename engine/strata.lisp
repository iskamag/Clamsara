(in-package #:clamsara)

;;; v20 stratum: backing, index, phase and charge are separate ideas.
;;; Backing stores cells. Index finds set cells. Phase admits operations.

(defclass stratum ()
  ((granularity :initarg :granularity :reader stratum-granularity)
   (cell-type :initarg :cell-type :reader stratum-cell-type)
   (default :initarg :default :reader stratum-default)
   (backing-kind :initarg :backing-kind :reader stratum-backing-kind)
   (index-kind :initarg :index-kind :reader stratum-index-kind)
   (shared-p :initarg :shared-p :reader stratum-shared-p)
   (atomicity :initarg :atomicity :reader stratum-atomicity)
   (phase :initarg :phase :accessor stratum-phase)
   (base :initarg :base :reader stratum-base)
   (extent :initarg :extent :reader stratum-extent)
   (cell-count :initarg :cell-count :reader stratum-cell-count)
   (backing :initarg :backing :reader stratum-backing)
   (index :initarg :index :reader stratum-index)))

(defclass dense-backing () ((array :initarg :array :reader backing-array)))
(defclass two-level-backing ()
  ((chunk-size :initarg :chunk-size :reader backing-chunk-size)
   (chunks :initform (make-hash-table :test 'eql) :reader backing-chunks)))
(defclass dense-index () ())
(defclass active-index ()
  ((entries :initarg :entries :reader index-entries)))
(defclass tournament-index ()
  ((size :initarg :size :reader index-size)
   (tree :initarg :tree :reader index-tree)))

(defgeneric backing-ref (stratum index))
(defgeneric (setf backing-ref) (value stratum index))
(defgeneric backing-clear (stratum))
(defgeneric backing-charge (stratum))

(defun stratum-array-element-type (type)
  (ecase type
    (:bit '(unsigned-byte 64))
    (:u8 '(unsigned-byte 8))
    (:u16 '(unsigned-byte 16))
    (:u32 '(unsigned-byte 32))
    (:u64 '(unsigned-byte 64))))

(defun make-cell-array (type cells default)
  (if (eq type :bit)
      (make-array (ceiling cells 64) :element-type '(unsigned-byte 64)
                  :initial-element (if (zerop default) 0 -1))
      (make-array cells :element-type (stratum-array-element-type type)
                  :initial-element default)))

(defun make-stratum-index (kind cells)
  (ecase kind
    (:dense (make-instance 'dense-index))
    (:active (make-instance 'active-index
                            :entries (make-array 0 :adjustable t :fill-pointer 0)))
    (:tournament
     (let ((size 1))
       (loop while (< size cells) do (setf size (* 2 size)))
       (make-instance 'tournament-index :size size
                                       :tree (make-array (* 2 size)
                                                         :element-type 'fixnum
                                                         :initial-element 0))))))

(defun make-stratum (&key (granularity 1) (cell-type :bit) (default 0)
                          (backing :contiguous) (index :dense)
                          (phase capabara:+phase-open+) (shared-p nil)
                          (atomicity :private) (base 0) extent cells
                          (chunk-size 4096))
  (unless (and (integerp granularity) (plusp granularity) (power-of-two-p granularity))
    (error "Stratum granularity must be a positive power of two"))
  (unless (member cell-type '(:bit :u8 :u16 :u32 :u64))
    (error "Unsupported stratum cell type ~S" cell-type))
  (unless (member backing '(:contiguous :two-level))
    (error "Unsupported stratum backing ~S" backing))
  (unless (member index '(:dense :active :tournament))
    (error "Unsupported stratum index ~S" index))
  (unless (member phase (list capabara:+phase-open+ capabara:+phase-sealed+
                              capabara:+phase-in-use+ capabara:+phase-retired+))
    (error "Unsupported stratum phase ~S" phase))
  (unless (member atomicity '(:private :idempotent :cas))
    (error "Unsupported stratum atomicity ~S" atomicity))
  (when (and shared-p (eq atomicity :private))
    (error "Shared strata require idempotent or CAS atomicity"))
  (when (and (eq index :active) shared-p)
    (error "Active index is collector-private; shared writers cannot append"))
  (unless (or (and (integerp extent) (plusp extent)) (and (integerp cells) (plusp cells)))
    (error "Stratum requires a positive EXTENT or CELL count"))
  (let* ((real-cells (or cells (ceiling extent granularity)))
         (real-extent (or extent (* real-cells granularity))))
    (unless (or (null cells) (= cells (ceiling real-extent granularity)))
      (error "Stratum CELL count disagrees with EXTENT and GRANULARITY"))
    (let ((backing-object
            (ecase backing
              (:contiguous
               (make-instance 'dense-backing
                              :array (make-cell-array cell-type real-cells default)))
              (:two-level
               (make-instance 'two-level-backing :chunk-size chunk-size)))))
      (make-instance 'stratum
        :granularity granularity :cell-type cell-type :default default
        :backing-kind backing :index-kind index :shared-p shared-p
        :atomicity atomicity :phase phase :base base :extent real-extent
        :cell-count real-cells :backing backing-object
        :index (make-stratum-index index real-cells)))))

(defmethod capabara:phase-of ((stratum stratum)) (stratum-phase stratum))
(defmethod capabara:charge-of ((stratum stratum)) (backing-charge stratum))
(defmethod capabara:owner-of ((stratum stratum)) :collector)

(defun stratum-cell-index (stratum address)
  (if (and (zerop (stratum-base stratum))
           (<= 0 address) (< address (stratum-cell-count stratum)))
      address
      (let ((offset (- address (stratum-base stratum))))
        (unless (and (<= 0 offset) (< offset (stratum-extent stratum)))
          (error "Address ~D outside stratum" address))
        (floor offset (stratum-granularity stratum)))))

(defun %backing-cell (stratum index createp)
  (let ((backing (stratum-backing stratum)))
    (etypecase backing
      (dense-backing (values (backing-array backing) index))
      (two-level-backing
       (let* ((chunk-index (floor index (backing-chunk-size backing)))
              (local (mod index (backing-chunk-size backing)))
              (chunk (or (gethash chunk-index (backing-chunks backing))
                         (and createp
                              (setf (gethash chunk-index (backing-chunks backing))
                                    (make-cell-array (stratum-cell-type stratum)
                                                     (backing-chunk-size backing)
                                                     (stratum-default stratum)))))))
         (values chunk local))))))

(defmethod backing-ref ((stratum stratum) index)
  (multiple-value-bind (array local) (%backing-cell stratum index nil)
    (cond
      ((null array) (stratum-default stratum))
      ((eq (stratum-cell-type stratum) :bit)
       (if (logbitp (logand local 63) (aref array (ash local -6))) 1 0))
      (t (aref array local)))))

(defmethod (setf backing-ref) (value (stratum stratum) index)
  (multiple-value-bind (array local) (%backing-cell stratum index t)
    (if (eq (stratum-cell-type stratum) :bit)
        (let ((word-index (ash local -6)) (mask (ash 1 (logand local 63))))
          (setf (aref array word-index)
                (if (zerop value)
                    (logandc2 (aref array word-index) mask)
                    (logior (aref array word-index) mask))))
        (setf (aref array local) value))))

(defmethod backing-clear ((stratum stratum))
  (let ((backing (stratum-backing stratum)))
    (etypecase backing
      (dense-backing
       (let ((array (backing-array backing)))
         (if (eq (stratum-cell-type stratum) :bit)
             (fill array (if (zerop (stratum-default stratum)) 0 -1))
             (fill array (stratum-default stratum)))))
      (two-level-backing (clrhash (backing-chunks backing))))))

(defmethod backing-charge ((stratum stratum))
  (let ((backing (stratum-backing stratum))
        (cells (stratum-cell-count stratum)))
    (+ (ecase (stratum-cell-type stratum)
         (:bit (ceiling cells 64))
         (:u8 cells) (:u16 (* 2 cells)) (:u32 (* 4 cells)) (:u64 (* 8 cells)))
       (etypecase backing
         (dense-backing 0)
         (two-level-backing
          (* (hash-table-count (backing-chunks backing))
             (backing-chunk-size backing)))))))

(defgeneric index-add (index stratum cell)
  (:documentation "Record that CELL is set in the stratum's index."))
(defgeneric index-remove (index stratum cell)
  (:documentation "Remove CELL from the stratum's index."))
(defgeneric index-clear (index)
  (:documentation "Reset the index after backing clear."))
(defgeneric index-map-set-cells (index stratum function)
  (:documentation "Visit logical set cells with FUNCTION."))
(defgeneric index-charge (index)
  (:documentation "Charge reserved index storage."))

(defmethod index-add ((index dense-index) stratum cell)
  (declare (ignore stratum cell))
  nil)

(defmethod index-add ((index active-index) stratum cell)
  (declare (ignore stratum))
  (unless (find cell (index-entries index))
    (vector-push-extend cell (index-entries index))))

(defmethod index-add ((index tournament-index) stratum cell)
  (declare (ignore stratum))
  (let* ((size (index-size index))
         (tree (index-tree index))
         (position (+ size cell)))
    (when (zerop (aref tree position))
      (setf (aref tree position) 1)
      (loop while (> position 1) do
        (setf position (floor position 2))
        (incf (aref tree position))))))

(defmethod index-remove ((index dense-index) stratum cell)
  (declare (ignore stratum cell))
  nil)

(defmethod index-remove ((index active-index) stratum cell)
  (declare (ignore stratum))
  (dotimes (i (fill-pointer (index-entries index)))
    (when (= cell (aref (index-entries index) i))
      (setf (aref (index-entries index) i)
            (aref (index-entries index) (1- (fill-pointer (index-entries index)))))
      (vector-pop (index-entries index))
      (return))))

(defmethod index-remove ((index tournament-index) stratum cell)
  (declare (ignore stratum))
  (let* ((size (index-size index))
         (tree (index-tree index))
         (position (+ size cell)))
    (when (plusp (aref tree position))
      (setf (aref tree position) 0)
      (loop while (> position 1) do
        (setf position (floor position 2))
        (decf (aref tree position))))))

(defmethod index-clear ((index dense-index)) nil)
(defmethod index-clear ((index active-index))
  (setf (fill-pointer (index-entries index)) 0))
(defmethod index-clear ((index tournament-index))
  (fill (index-tree index) 0))

(defmethod index-charge ((index dense-index)) 0)
(defmethod index-charge ((index active-index))
  (array-total-size (index-entries index)))
(defmethod index-charge ((index tournament-index))
  (length (index-tree index)))

(defun require-write-phase (stratum)
  (unless (eq (stratum-phase stratum) capabara:+phase-open+)
    (error "Stratum writes require OPEN phase; current phase is ~S" (stratum-phase stratum))))

(defun require-iteration-phase (stratum)
  (unless (or (not (stratum-shared-p stratum))
              (member (stratum-phase stratum)
                      (list capabara:+phase-sealed+ capabara:+phase-in-use+)))
    (error "Shared stratum iteration requires SEALED or IN-USE phase")))

(defgeneric stratum-ref (stratum index))
(defgeneric (setf stratum-ref) (value stratum index))

(defmethod stratum-ref ((stratum stratum) index)
  (unless (and (integerp index) (<= 0 index) (< index (stratum-cell-count stratum)))
    (error "Stratum cell ~D out of range" index))
  (when (eq (stratum-phase stratum) capabara:+phase-failed+)
    (error "Failed stratum is not readable"))
  (backing-ref stratum index))

(defmethod (setf stratum-ref) (value (stratum stratum) index)
  (unless (and (integerp index) (<= 0 index) (< index (stratum-cell-count stratum)))
    (error "Stratum cell ~D out of range" index))
  (require-write-phase stratum)
  (let* ((bitp (eq (stratum-cell-type stratum) :bit))
         (normalized (if bitp (if (zerop value) 0 1) value))
         (previous (backing-ref stratum index)))
    (setf (backing-ref stratum index) normalized)
    (cond ((and (zerop previous) (not (zerop normalized)))
           (index-add (stratum-index stratum) stratum index))
          ((and (not (zerop previous)) (zerop normalized))
           (index-remove (stratum-index stratum) stratum index)))
    normalized))

(defun stratum-cas (stratum index old new)
  (unless (eq (stratum-atomicity stratum) :cas)
    (error "CAS requires :CAS stratum atomicity"))
  (require-write-phase stratum)
  (if (eql (stratum-ref stratum index) old)
      (progn (setf (stratum-ref stratum index) new) t)
      nil))

(defun seal-stratum (stratum)
  (unless (eq (stratum-phase stratum) capabara:+phase-open+)
    (error "Only OPEN stratum can be sealed"))
  (setf (stratum-phase stratum) capabara:+phase-sealed+))

(defun begin-stratum-use (stratum)
  (unless (member (stratum-phase stratum)
                  (list capabara:+phase-sealed+ capabara:+phase-in-use+))
    (error "SEAL before stratum use"))
  (setf (stratum-phase stratum) capabara:+phase-in-use+))

(defun retire-stratum (stratum)
  (unless (member (stratum-phase stratum)
                  (list capabara:+phase-sealed+ capabara:+phase-in-use+))
    (error "Only SEALED or IN-USE stratum can be retired"))
  (setf (stratum-phase stratum) capabara:+phase-retired+))

(defun fail-stratum (stratum)
  (setf (stratum-phase stratum) capabara:+phase-failed+))

(defun stratum-clear (stratum)
  (unless (or (not (stratum-shared-p stratum))
              (member (stratum-phase stratum)
                      (list capabara:+phase-sealed+ capabara:+phase-retired+)))
    (error "Shared stratum clear requires SEALED or RETIRED phase"))
  (backing-clear stratum)
  (index-clear (stratum-index stratum))
  (setf (stratum-phase stratum) capabara:+phase-open+))

(defun stratum-get (stratum address)
  (stratum-ref stratum (stratum-cell-index stratum address)))

(defun (setf stratum-get) (value stratum address)
  (setf (stratum-ref stratum (stratum-cell-index stratum address)) value))

(defun stratum-bit-p (stratum address)
  (not (zerop (stratum-get stratum address))))

(defun stratum-set-bit (stratum address)
  (setf (stratum-get stratum address) 1))

(defun stratum-clear-bit (stratum address)
  (setf (stratum-get stratum address) 0))

(defun stratum-fold (stratum function initial-value)
  (let ((result initial-value))
    (dotimes (index (stratum-cell-count stratum) result)
      (setf result (funcall function result (stratum-ref stratum index))))))

(defmethod index-map-set-cells ((index dense-index) stratum function)
  (dotimes (cell (stratum-cell-count stratum))
    (unless (zerop (stratum-ref stratum cell))
      (funcall function cell))))

(defmethod index-map-set-cells ((index active-index) stratum function)
  (declare (ignore stratum))
  (map nil function (index-entries index)))

(defmethod index-map-set-cells ((index tournament-index) stratum function)
  (let ((size (index-size index))
        (tree (index-tree index)))
    (labels ((walk (node)
               (when (plusp (aref tree node))
                 (if (>= node size)
                     (let ((cell (- node size)))
                       (when (and (< cell (stratum-cell-count stratum))
                                  (not (zerop (backing-ref stratum cell))))
                         (funcall function cell)))
                     (progn
                       (walk (* 2 node))
                       (walk (+ (* 2 node) 1)))))))
      (walk 1))))

(defun stratum-map-set-cells (stratum function)
  (require-iteration-phase stratum)
  (index-map-set-cells (stratum-index stratum) stratum function))

(defun stratum-charge (stratum)
  (+ (backing-charge stratum) (index-charge (stratum-index stratum))))

(defun stratum-project (source destination reduce)
  (let ((ratio (max 1 (floor (stratum-granularity destination)
                             (stratum-granularity source)))))
    (unless (eq (stratum-phase destination) capabara:+phase-open+)
      (error "Projection target requires OPEN phase"))
    (stratum-clear destination)
    (dotimes (index (stratum-cell-count source))
      (let ((value (stratum-ref source index))
            (target (floor index ratio)))
        (when (and (not (zerop value))
                   (< target (stratum-cell-count destination)))
          (setf (stratum-ref destination target)
                (funcall reduce (stratum-ref destination target) value)))))
    destination))

(defclass matrix-stratum (stratum)
  ((rows :initarg :rows :reader matrix-rows)
   (columns :initarg :columns :reader matrix-columns)))

(defun make-matrix-stratum (rows columns &key (backing :contiguous) (index :dense)
                                              (atomicity :private) shared-p
                                              (phase capabara:+phase-open+))
  (unless (and (plusp rows) (plusp columns))
    (error "Matrix dimensions must be positive"))
  (let ((stratum (make-stratum :granularity 1 :cell-type :bit :backing backing
                               :index index :atomicity atomicity :shared-p shared-p
                               :phase phase :cells (* rows columns))))
    (change-class stratum 'matrix-stratum :rows rows :columns columns)))

(defun matrix-index (matrix row column)
  (unless (and (<= 0 row) (< row (matrix-rows matrix))
               (<= 0 column) (< column (matrix-columns matrix)))
    (error "Matrix index (~D,~D) out of range" row column))
  (+ (* row (matrix-columns matrix)) column))

(defun matrix-set-edge (matrix row column &optional (value 1))
  (setf (stratum-ref matrix (matrix-index matrix row column))
        (if (zerop value) 0 1)))

(defun matrix-edge-p (matrix row column)
  (not (zerop (stratum-ref matrix (matrix-index matrix row column)))))

(defun matrix-clear-row (matrix row)
  (dotimes (column (matrix-columns matrix))
    (matrix-set-edge matrix row column 0)))

(defun matrix-closure (matrix seeds &key bound)
  (let ((live (make-array (matrix-rows matrix) :initial-element nil)))
    (dolist (seed seeds live)
      (when (and (<= 0 seed) (< seed (matrix-rows matrix)))
        (setf (aref live seed) t)))
    (let ((passes 0))
      (loop
        (when (and bound (>= passes bound)) (return))
        (let ((changed nil))
          (let ((previous (copy-seq live)))
          (dotimes (row (matrix-rows matrix))
            (when (aref previous row)
              (dotimes (column (matrix-columns matrix))
                (when (and (matrix-edge-p matrix row column)
                           (not (aref live column)))
                  (setf (aref live column) t changed t)))))
          )
          (incf passes)
          (unless changed (return))))
      (values live passes))))
