(in-package #:clamsara.strata-protocol)

;;; ---------------------------------------------------------------------------
;;; SICL-Shaped Pure Stratum & Granule-Indexer Protocol (Zero Dependencies)
;;;
;;; A Stratum is a finite map Domain -> Value with default bottom (0/NIL):
;;;   - 1D spatial map:    Index -> Value
;;;   - 2D relational map: Row x Column -> Value (curried via STRATUM-SLICE)
;;;
;;; Orthogonal CLOS mixins declare precision (exact vs conservative),
;;; destructiveness (nondestructive vs destructive in-header), concurrency
;;; (private, monotone-shared, atomic, double-buffered, versioned), and value
;;; algebra (bit, byte, word, 2-bit saturating RC, address, record).
;;; ---------------------------------------------------------------------------

(deftype stratum-phase-type ()
  '(member :open :sealed :in-use :retired :failed))

;;; Conditions
(define-condition stratum-error (error)
  ((message :initarg :message :initform "Stratum contract error"
            :reader stratum-error-message))
  (:report (lambda (c stream) (write-string (stratum-error-message c) stream))))

(define-condition stratum-phase-error (stratum-error)
  ((stratum :initarg :stratum :reader stratum-error-stratum)
   (phase :initarg :phase :reader stratum-error-phase)))

(define-condition stratum-contract-error (stratum-error)
  ((stratum :initarg :stratum :initform nil :reader stratum-error-stratum)))

(define-condition stratum-bounds-error (stratum-error)
  ((stratum :initarg :stratum :reader stratum-error-stratum)
   (index :initarg :index :reader stratum-error-index)))

;;; Base Stratum & Orthogonal Law Mixins
(defclass stratum ()
  ((stratum-phase :type stratum-phase-type :initarg :phase :initform :open
                  :accessor stratum-phase)))

(defclass relational-stratum (stratum) ())

;; Precision mixins
(defclass exact-stratum () ())
(defclass conservative-stratum () ())

;; Destructiveness mixins
(defclass nondestructive-stratum () ())
(defclass destructive-stratum () ())

;; Concurrency & generation mixins
(defclass private-stratum () ())
(defclass monotone-shared-stratum () ())
(defclass atomic-stratum () ())
(defclass double-buffered-stratum () ())
(defclass versioned-stratum () ())

;; Value-algebra mixins
(defclass bit-stratum () ())
(defclass byte-stratum () ())
(defclass word-stratum () ())
(defclass saturating-rc-stratum () ())
(defclass address-stratum () ())
(defclass record-stratum () ())

;;; Introspection & Law Queries
(defgeneric stratum-cell-count (stratum)
  (:documentation "Total logical cell count in STRATUM."))

(defgeneric stratum-default (stratum)
  (:documentation "Default/bottom value of cleared cells in STRATUM."))
(defmethod stratum-default ((stratum stratum)) 0)

(defgeneric stratum-charge (stratum)
  (:documentation "Exact physical memory footprint in bytes (backing + summaries/indices)."))

(defgeneric stratum-exact-p (stratum)
  (:documentation "True iff STRATUM is an exact witness; NIL if conservative/over-approximating."))
(defmethod stratum-exact-p ((stratum exact-stratum)) t)
(defmethod stratum-exact-p ((stratum conservative-stratum)) nil)
(defmethod stratum-exact-p (stratum) (declare (ignore stratum)) t)

(defgeneric stratum-destructive-p (stratum)
  (:documentation "True iff writing STRATUM destroys source object metadata (e.g. in-header forwarding)."))
(defmethod stratum-destructive-p ((stratum destructive-stratum)) t)
(defmethod stratum-destructive-p ((stratum nondestructive-stratum)) nil)
(defmethod stratum-destructive-p (stratum) (declare (ignore stratum)) nil)

(defgeneric stratum-shared-p (stratum)
  (:documentation "True iff STRATUM admits concurrent/shared mutator writers."))
(defmethod stratum-shared-p ((stratum private-stratum)) nil)
(defmethod stratum-shared-p ((stratum monotone-shared-stratum)) t)
(defmethod stratum-shared-p ((stratum atomic-stratum)) t)
(defmethod stratum-shared-p (stratum) (declare (ignore stratum)) nil)

(defgeneric stratum-backing-descriptor (stratum)
  (:documentation "Reflective Level-1 backing descriptor plist for Level-0 lowering."))
(defmethod stratum-backing-descriptor ((stratum stratum))
  (list :kind :opaque :stratum stratum))

;;; Phase Guards & Lifecycle Transitions
(defun require-stratum-writable (stratum)
  (declare (optimize (speed 3) (safety 1)))
  (let ((ph (stratum-phase stratum)))
    (unless (eq ph :open)
      (error 'stratum-phase-error
             :stratum stratum :phase ph
             :message "Stratum writes require :OPEN phase"))))

(defun require-stratum-readable (stratum)
  (declare (optimize (speed 3) (safety 1)))
  (let ((ph (stratum-phase stratum)))
    (when (eq ph :failed)
      (error 'stratum-phase-error
             :stratum stratum :phase ph
             :message "Failed stratum is not readable"))))

(defun require-stratum-iterable (stratum)
  (let ((ph (stratum-phase stratum)))
    (when (eq ph :failed)
      (error 'stratum-phase-error
             :stratum stratum :phase ph
             :message "Failed stratum is not iterable"))
    (when (and (stratum-shared-p stratum)
               (not (or (eq ph :sealed) (eq ph :in-use))))
      (error 'stratum-phase-error
             :stratum stratum :phase ph
             :message "Shared stratum iteration requires :SEALED or :IN-USE phase"))))

(defun require-stratum-clearable (stratum)
  (let ((ph (stratum-phase stratum)))
    (when (and (stratum-shared-p stratum)
               (not (or (eq ph :sealed) (eq ph :retired))))
      (error 'stratum-phase-error
             :stratum stratum :phase ph
             :message "Shared stratum clear requires :SEALED or :RETIRED phase"))))

(defgeneric seal-stratum (stratum)
  (:documentation "Transition STRATUM from :OPEN to :SEALED."))
(defmethod seal-stratum ((stratum stratum))
  (let ((ph (stratum-phase stratum)))
    (unless (eq ph :open)
      (error 'stratum-phase-error :stratum stratum :phase ph
             :message "Only an :OPEN stratum can be sealed"))
    (setf (stratum-phase stratum) :sealed)))

(defgeneric begin-stratum-use (stratum)
  (:documentation "Transition STRATUM from :SEALED (or :IN-USE) to :IN-USE."))
(defmethod begin-stratum-use ((stratum stratum))
  (let ((ph (stratum-phase stratum)))
    (unless (or (eq ph :sealed) (eq ph :in-use))
      (error 'stratum-phase-error :stratum stratum :phase ph
             :message "Stratum must be :SEALED before :IN-USE"))
    (setf (stratum-phase stratum) :in-use)))

(defgeneric retire-stratum (stratum)
  (:documentation "Transition STRATUM from :SEALED or :IN-USE to :RETIRED."))
(defmethod retire-stratum ((stratum stratum))
  (let ((ph (stratum-phase stratum)))
    (unless (or (eq ph :sealed) (eq ph :in-use))
      (error 'stratum-phase-error :stratum stratum :phase ph
             :message "Only a :SEALED or :IN-USE stratum can be retired"))
    (setf (stratum-phase stratum) :retired)))

(defgeneric fail-stratum (stratum)
  (:documentation "Poison STRATUM to :FAILED (retention only; no implicit reuse)."))
(defmethod fail-stratum ((stratum stratum))
  (setf (stratum-phase stratum) :failed))

(defgeneric release-stratum (stratum)
  (:documentation "Release OS/VM backing resources owned by STRATUM (e.g. reserved VA ranges)
and transition STRATUM to :RETIRED unless already :FAILED. Idempotent."))
(defmethod release-stratum ((stratum stratum))
  (unless (eq (stratum-phase stratum) :failed)
    (setf (stratum-phase stratum) :retired))
  stratum)

(defgeneric flip-stratum (stratum)
  (:documentation "Swap active/incoming (or prev/next) generations on a DOUBLE-BUFFERED-STRATUM."))

;;; Per-Granule Versioned Seal Protocol (e.g. Claimore Fine Certificates)
(defgeneric stratum-dirty-version (stratum index))
(defgeneric stratum-seal-version (stratum index))
(defgeneric stratum-mark-dirty (stratum index)
  (:documentation "Increment dirty version of granule INDEX, demoting any active Fine seal."))
(defgeneric stratum-seal-version! (stratum index)
  (:documentation "Record current dirty version as sealed (Fine) for granule INDEX."))
(defgeneric stratum-fine-p (stratum index)
  (:documentation "True iff granule INDEX has a valid seal (seal-version == dirty-version > 0)."))
(defmethod stratum-fine-p ((stratum versioned-stratum) index)
  (let ((sv (stratum-seal-version stratum index)))
    (and (plusp sv) (= sv (stratum-dirty-version stratum index)))))

;;; Core Cell Operations
(defgeneric stratum-ref (stratum index)
  (:documentation "Read logical cell value at INDEX."))
(defgeneric (setf stratum-ref) (value stratum index)
  (:documentation "Write logical cell VALUE at INDEX."))

(defgeneric stratum-cas (stratum index expected new)
  (:documentation "Compare-and-swap cell INDEX from EXPECTED to NEW.
Returns (VALUES observed-value won-p). Uses hardware atomic CAS on ATOMIC-STRATUM
backings and single-owner CAS on private byte/word backings."))
(defmethod stratum-cas ((stratum stratum) index expected new)
  (declare (ignore index expected new))
  (error 'stratum-contract-error :stratum stratum
         :message "STRATUM-CAS requires an ATOMIC-STRATUM backing"))

(defgeneric stratum-atomic-or (stratum index mask)
  (:documentation "Atomic bitwise OR of cell INDEX with MASK. Returns previous cell value."))
(defmethod stratum-atomic-or ((stratum stratum) index mask)
  (declare (ignore index mask))
  (error 'stratum-contract-error :stratum stratum
         :message "STRATUM-ATOMIC-OR requires a shared/atomic stratum backing"))

(defgeneric stratum-atomic-add (stratum index delta)
  (:documentation "Atomic add DELTA to cell INDEX (saturating on SATURATING-RC-STRATUM).
Returns previous cell value."))
(defmethod stratum-atomic-add ((stratum stratum) index delta)
  (declare (ignore index delta))
  (error 'stratum-contract-error :stratum stratum
         :message "STRATUM-ATOMIC-ADD requires an ATOMIC-STRATUM backing"))

(defgeneric stratum-test-and-set! (stratum index)
  (:documentation "Set bit INDEX on a BIT-STRATUM; return T iff it transitioned 0 -> 1."))
(defmethod stratum-test-and-set! ((stratum bit-stratum) index)
  (if (stratum-shared-p stratum)
      (zerop (stratum-atomic-or stratum index 1))
      (when (zerop (stratum-ref stratum index))
        (setf (stratum-ref stratum index) 1)
        t)))

(defgeneric stratum-clear (stratum)
  (:documentation "Reset all cells to STRATUM-DEFAULT and reopen STRATUM to :OPEN."))

(defgeneric stratum-clear-range (stratum start-index end-index)
  (:documentation "Reset cells in [START-INDEX, END-INDEX) to STRATUM-DEFAULT."))
(defmethod stratum-clear-range ((stratum stratum) start-index end-index)
  (declare (type fixnum start-index end-index))
  (require-stratum-writable stratum)
  (let ((default (stratum-default stratum)))
    (loop for i of-type fixnum from start-index below end-index do
      (setf (stratum-ref stratum i) default)))
  stratum)

(defgeneric stratum-fill-range (stratum start-index end-index value)
  (:documentation "Fill cells in [START-INDEX, END-INDEX) with VALUE."))
(defmethod stratum-fill-range ((stratum stratum) start-index end-index value)
  (declare (type fixnum start-index end-index))
  (require-stratum-writable stratum)
  (loop for i of-type fixnum from start-index below end-index do
    (setf (stratum-ref stratum i) value))
  stratum)

(defgeneric stratum-count-set (stratum &optional start-index end-index)
  (:documentation "Count non-default cells in [START-INDEX, END-INDEX)."))
(defmethod stratum-count-set ((stratum stratum) &optional (start-index 0) end-index)
  (declare (type fixnum start-index))
  (require-stratum-readable stratum)
  (let ((limit (if end-index (min (the fixnum end-index) (stratum-cell-count stratum))
                   (stratum-cell-count stratum)))
        (default (stratum-default stratum))
        (cnt 0))
    (declare (type fixnum limit cnt))
    (loop for i of-type fixnum from (max 0 start-index) below limit do
      (unless (eql (stratum-ref stratum i) default)
        (incf cnt)))
    cnt))

(defgeneric stratum-copy! (destination source)
  (:documentation "Copy all cells from SOURCE into DESTINATION (same cell count). Returns DESTINATION."))
(defmethod stratum-copy! ((destination stratum) (source stratum))
  (require-stratum-writable destination)
  (require-stratum-readable source)
  (let ((n (stratum-cell-count destination)))
    (declare (type fixnum n))
    (unless (= n (stratum-cell-count source))
      (error 'stratum-contract-error :stratum destination
             :message "STRATUM-COPY! requires matching cell counts"))
    (dotimes (i n destination)
      (setf (stratum-ref destination i) (stratum-ref source i)))))

;;; Packed Word Leaf Interface (64-bit words for bit-strata & matrices)
(defgeneric stratum-word-count (stratum)
  (:documentation "Number of 64-bit packed backing words (for BIT-STRATUM / BITMATRIX)."))
(defgeneric stratum-word (stratum word-index)
  (:documentation "Read 64-bit packed backing word WORD-INDEX."))
(defgeneric (setf stratum-word) (value stratum word-index)
  (:documentation "Write 64-bit packed backing word WORD-INDEX."))

;;; Algebraic Bulk Combine & Coarsened Projection
(defgeneric stratum-combine! (destination source op)
  (:documentation "Pointwise in-place combine: DESTINATION[i] := OP(DESTINATION[i], SOURCE[i]).
OP is one of :IOR, :AND, :ANDC2, :XOR, :ADD, :SAT-ADD."))

(defmethod stratum-combine! ((destination bit-stratum) (source bit-stratum) op)
  (require-stratum-writable destination)
  (require-stratum-readable source)
  (let ((n (stratum-word-count destination)))
    (declare (type fixnum n))
    (unless (= (stratum-cell-count destination) (stratum-cell-count source))
      (error 'stratum-contract-error :stratum destination
             :message "STRATUM-COMBINE! requires matching cell counts"))
    (case op
      (:ior
       (dotimes (w n)
         (setf (stratum-word destination w)
               (logior (the (unsigned-byte 64) (stratum-word destination w))
                       (the (unsigned-byte 64) (stratum-word source w))))))
      (:and
       (dotimes (w n)
         (setf (stratum-word destination w)
               (logand (the (unsigned-byte 64) (stratum-word destination w))
                       (the (unsigned-byte 64) (stratum-word source w))))))
      (:andc2
       (dotimes (w n)
         (setf (stratum-word destination w)
               (logandc2 (the (unsigned-byte 64) (stratum-word destination w))
                         (the (unsigned-byte 64) (stratum-word source w))))))
      (:xor
       (dotimes (w n)
         (setf (stratum-word destination w)
               (logxor (the (unsigned-byte 64) (stratum-word destination w))
                       (the (unsigned-byte 64) (stratum-word source w))))))
      (otherwise
       (error 'stratum-contract-error :stratum destination
              :message "Unsupported bit-stratum combine op"))))
  destination)

(defmethod stratum-combine! ((destination stratum) (source stratum) op)
  (require-stratum-writable destination)
  (require-stratum-readable source)
  (let ((n (stratum-cell-count destination)))
    (declare (type fixnum n))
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
                (:xor (logxor a b))
                (:add (+ a b))
                (:sat-add (min 3 (+ a b)))))))))

(defgeneric stratum-project! (source destination ratio op)
  (:documentation "Coarsen SOURCE into DESTINATION by integer RATIO (> 0) using monoid OP (:IOR or :SUM)."))

(defmethod stratum-project! ((source stratum) (destination stratum) ratio op)
  (declare (type fixnum ratio))
  (unless (plusp ratio)
    (error 'stratum-contract-error :stratum destination
           :message "Projection ratio must be positive"))
  (require-stratum-iterable source)
  (require-stratum-writable destination)
  (let ((dest-n (stratum-cell-count destination))
        (src-n (stratum-cell-count source)))
    (declare (type fixnum dest-n src-n))
    (stratum-clear-range destination 0 dest-n)
    (ecase op
      (:ior
       (let ((cursor 0))
         (declare (type fixnum cursor))
         (loop
           (multiple-value-bind (found present) (stratum-next-set-cell source cursor)
             (unless present (return))
             (setf cursor (1+ (the fixnum found)))
             (let ((target (floor found ratio)))
               (when (< target dest-n)
                 (setf (stratum-ref destination target) 1)))))))
      (:sum
       (dotimes (i src-n)
         (let ((v (stratum-ref source i)))
           (unless (zerop v)
             (let ((target (floor i ratio)))
               (when (< target dest-n)
                 (setf (stratum-ref destination target)
                       (+ (stratum-ref destination target) v))))))))))
  destination)

;;; 2D Relational Stratum & Zero-Allocation Row Slicing
(defgeneric stratum-rows (matrix))
(defgeneric stratum-columns (matrix))
(defgeneric stratum-edge-ref (matrix row column))
(defgeneric (setf stratum-edge-ref) (value matrix row column))
(defgeneric stratum-clear-row (matrix row))

(defclass stratum-slice-view (stratum bit-stratum exact-stratum nondestructive-stratum)
  ((source :type relational-stratum :initarg :source :reader stratum-slice-source)
   (row :type fixnum :initarg :row :accessor stratum-slice-row)
   (word-offset :type fixnum :initarg :word-offset :accessor stratum-slice-word-offset)
   (columns :type fixnum :initarg :columns :reader stratum-cell-count)))

(defun make-stratum-slice-view (matrix &optional (row 0))
  "Create a reusable 1D slice view over one row of MATRIX (zero allocation on subsequent slices)."
  (let* ((cols (stratum-columns matrix))
         (row-words (ash (+ cols 63) -6)))
    (make-instance 'stratum-slice-view
                   :source matrix
                   :row row
                   :word-offset (* row row-words)
                   :columns cols)))

(defgeneric require-matrix-slice-view (matrix view)
  (:documentation "Verify VIEW is NIL or a STRATUM-SLICE-VIEW belonging to MATRIX."))
(defmethod require-matrix-slice-view ((matrix relational-stratum) (view null))
  (declare (ignore matrix view)) nil)
(defmethod require-matrix-slice-view ((matrix relational-stratum) (view stratum-slice-view))
  (unless (eq (stratum-slice-source view) matrix)
    (error 'stratum-contract-error :stratum matrix
           :message "STRATUM-SLICE-VIEW does not belong to this matrix"))
  view)
(defmethod require-matrix-slice-view (matrix view)
  (declare (ignore view))
  (error 'stratum-contract-error :stratum matrix
         :message "STRATUM-SLICE-VIEW does not belong to this matrix"))

(defgeneric stratum-slice (matrix row &optional target-view)
  (:documentation "Return a 1D Stratum viewing ROW of MATRIX. Supply TARGET-VIEW for zero allocation."))

(defmethod stratum-slice ((matrix relational-stratum) row &optional target-view)
  (declare (type fixnum row))
  (unless (and (<= 0 row) (< row (stratum-rows matrix)))
    (error 'stratum-bounds-error :stratum matrix :index row
           :message "Matrix row out of bounds"))
  (require-matrix-slice-view matrix target-view)
  (let* ((cols (stratum-columns matrix))
         (row-words (ash (+ cols 63) -6))
         (view (or target-view (make-stratum-slice-view matrix row))))
    (setf (stratum-slice-row view) row
          (stratum-slice-word-offset view) (* row row-words))
    view))

(defmethod stratum-phase ((view stratum-slice-view))
  (stratum-phase (stratum-slice-source view)))
(defmethod stratum-shared-p ((view stratum-slice-view))
  (stratum-shared-p (stratum-slice-source view)))
(defmethod stratum-charge ((view stratum-slice-view)) 0)
(defmethod stratum-word-count ((view stratum-slice-view))
  (ash (+ (stratum-cell-count view) 63) -6))
(defmethod stratum-word ((view stratum-slice-view) word-index)
  (declare (type fixnum word-index))
  (unless (and (<= 0 word-index) (< word-index (stratum-word-count view)))
    (error 'stratum-bounds-error :stratum view :index word-index
           :message "Slice view word index out of bounds"))
  (stratum-word (stratum-slice-source view)
                (+ (stratum-slice-word-offset view) word-index)))
(defmethod (setf stratum-word) (value (view stratum-slice-view) word-index)
  (declare (type fixnum word-index))
  (unless (and (<= 0 word-index) (< word-index (stratum-word-count view)))
    (error 'stratum-bounds-error :stratum view :index word-index
           :message "Slice view word index out of bounds"))
  (setf (stratum-word (stratum-slice-source view)
                      (+ (stratum-slice-word-offset view) word-index))
        value))
(defmethod stratum-ref ((view stratum-slice-view) index)
  (stratum-edge-ref (stratum-slice-source view) (stratum-slice-row view) index))
(defmethod (setf stratum-ref) (value (view stratum-slice-view) index)
  (setf (stratum-edge-ref (stratum-slice-source view) (stratum-slice-row view) index) value))
(defmethod stratum-clear ((view stratum-slice-view))
  (stratum-clear-row (stratum-slice-source view) (stratum-slice-row view))
  view)

;;; Sparse Discovery & O(1) Word-Scan Protocol (Downward Closures + Cursors)
(defgeneric stratum-next-set (stratum start-index &optional end-index)
  (:documentation "Return lowest non-default cell index in [START-INDEX, END-INDEX), or NIL."))
(defmethod stratum-next-set ((stratum stratum) start-index &optional end-index)
  (declare (type fixnum start-index))
  (require-stratum-readable stratum)
  (let ((limit (if end-index (min (the fixnum end-index) (stratum-cell-count stratum))
                   (stratum-cell-count stratum)))
        (default (stratum-default stratum)))
    (declare (type fixnum limit))
    (loop for i of-type fixnum from (max 0 start-index) below limit do
      (unless (eql (stratum-ref stratum i) default)
        (return i))
      finally (return nil))))

(defgeneric stratum-next-clear (stratum start-index &optional end-index)
  (:documentation "Return lowest default/clear cell index in [START-INDEX, END-INDEX), or NIL."))
(defmethod stratum-next-clear ((stratum stratum) start-index &optional end-index)
  (declare (type fixnum start-index))
  (require-stratum-readable stratum)
  (let ((limit (if end-index (min (the fixnum end-index) (stratum-cell-count stratum))
                   (stratum-cell-count stratum)))
        (default (stratum-default stratum)))
    (declare (type fixnum limit))
    (loop for i of-type fixnum from (max 0 start-index) below limit do
      (when (eql (stratum-ref stratum i) default)
        (return i))
      finally (return nil))))

(defgeneric stratum-prev-set (stratum start-index end-index)
  (:documentation "Return highest non-default cell index in [START-INDEX, END-INDEX), or NIL."))
(defmethod stratum-prev-set ((stratum stratum) start-index end-index)
  (declare (type fixnum start-index end-index))
  (require-stratum-readable stratum)
  (let ((lo (max 0 start-index))
        (hi (min end-index (stratum-cell-count stratum)))
        (default (stratum-default stratum)))
    (declare (type fixnum lo hi))
    (loop for i of-type fixnum from (1- hi) downto lo do
      (unless (eql (stratum-ref stratum i) default)
        (return i))
      finally (return nil))))

;;; Lock-Free Bit Claiming & Run Allocation Protocol (Shared by Immix, LOS, Claimore)
(defgeneric stratum-claim-set-bit (stratum &optional start-index end-index)
  (:documentation "Atomically find and claim (1 -> 0) one set bit in [START-INDEX, END-INDEX), or NIL."))
(defmethod stratum-claim-set-bit ((stratum bit-stratum) &optional (start-index 0) end-index)
  (declare (type fixnum start-index))
  (let ((limit (if end-index (min (the fixnum end-index) (stratum-cell-count stratum))
                   (stratum-cell-count stratum)))
        (pos (max 0 start-index)))
    (declare (type fixnum limit pos))
    (loop while (< pos limit) do
      (let ((hit (stratum-next-set stratum pos limit)))
        (unless hit (return nil))
        (let ((idx (the fixnum hit)))
          (if (stratum-shared-p stratum)
              (if (nth-value 1 (stratum-cas stratum idx 1 0))
                  (return idx)
                  (setf pos (1+ idx)))
              (progn
                (setf (stratum-ref stratum idx) 0)
                (return idx))))))))

(defgeneric stratum-claim-clear-bit (stratum &optional start-index end-index)
  (:documentation "Atomically find and claim (0 -> 1) one clear bit in [START-INDEX, END-INDEX), or NIL."))
(defmethod stratum-claim-clear-bit ((stratum bit-stratum) &optional (start-index 0) end-index)
  (declare (type fixnum start-index))
  (let ((limit (if end-index (min (the fixnum end-index) (stratum-cell-count stratum))
                   (stratum-cell-count stratum)))
        (pos (max 0 start-index)))
    (declare (type fixnum limit pos))
    (loop while (< pos limit) do
      (let ((hit (stratum-next-clear stratum pos limit)))
        (unless hit (return nil))
        (let ((idx (the fixnum hit)))
          (if (stratum-shared-p stratum)
              (if (nth-value 1 (stratum-cas stratum idx 0 1))
                  (return idx)
                  (setf pos (1+ idx)))
              (progn
                (setf (stratum-ref stratum idx) 1)
                (return idx))))))))

(defgeneric stratum-release-range (stratum start-index end-index)
  (:documentation "Release (1 -> 0) bits in [START-INDEX, END-INDEX) safely for shared or private bit strata."))
(defmethod stratum-release-range ((stratum bit-stratum) start-index end-index)
  (declare (type fixnum start-index end-index))
  (if (stratum-shared-p stratum)
      (loop for i of-type fixnum from start-index below end-index do
        (stratum-cas stratum i 1 0))
      (stratum-clear-range stratum start-index end-index))
  stratum)

(defgeneric stratum-claim-clear-run (stratum min-len &optional start-index end-index max-len)
  (:documentation "Atomically find and claim (0 -> 1) a contiguous run of at least MIN-LEN
(up to MAX-LEN) clear bits in [START-INDEX, END-INDEX) with rollback on contention.
Returns (VALUES run-start run-end) or (VALUES NIL 0)."))
(defmethod stratum-claim-clear-run ((stratum bit-stratum) min-len
                                    &optional (start-index 0) end-index max-len)
  (declare (type fixnum min-len start-index))
  (let* ((limit (if end-index (min (the fixnum end-index) (stratum-cell-count stratum))
                    (stratum-cell-count stratum)))
         (want (if max-len (max min-len (the fixnum max-len)) min-len))
         (shared-p (stratum-shared-p stratum))
         (scan (max 0 start-index)))
    (declare (type fixnum limit want scan))
    (loop while (<= (+ scan min-len) limit) do
      (let ((s (stratum-next-clear stratum scan limit)))
        (unless s (return (values nil 0)))
        (let* ((si (the fixnum s))
               (e (or (stratum-next-set stratum si limit) limit))
               (avail (- (the fixnum e) si)))
          (declare (type fixnum si e avail))
          (if (< avail min-len)
              (setf scan e)
              (let ((claim-len (min avail want))
                    (claimed 0))
                (declare (type fixnum claim-len claimed))
                (if shared-p
                    (dotimes (k claim-len)
                      (if (nth-value 1 (stratum-cas stratum (+ si k) 0 1))
                          (incf claimed)
                          (return)))
                    (progn
                      (stratum-fill-range stratum si (+ si claim-len) 1)
                      (setf claimed claim-len)))
                (if (>= claimed min-len)
                    (return-from stratum-claim-clear-run (values si (+ si claimed)))
                    (progn
                      (stratum-release-range stratum si (+ si claimed))
                      (setf scan (+ si claimed 1)))))))))
    (values nil 0)))

(defgeneric stratum-reserve-bytes (stratum bytes)
  (:documentation "Reserve BYTES inside a line-hole / block allocation stratum.
Returns (VALUES address T) or (VALUES NIL NIL)."))

(defgeneric stratum-next-set-cell (stratum start-index)
  (:documentation "Return (VALUES index T) for lowest non-default cell >= START-INDEX, or (VALUES NIL NIL)."))

(defmethod stratum-next-set-cell ((stratum stratum) start-index)
  (declare (type fixnum start-index))
  (require-stratum-iterable stratum)
  (let ((found (stratum-next-set stratum start-index)))
    (if found (values found t) (values nil nil))))

(defgeneric stratum-map-set-range (stratum start end function)
  (:documentation "Invoke downward lexical closure FUNCTION(index) on each non-default cell in [START, END)."))

(defmethod stratum-map-set-range ((stratum stratum) start end function)
  (declare (type fixnum start))
  (require-stratum-readable stratum)
  (let ((limit (if end (min (the fixnum end) (stratum-cell-count stratum))
                   (stratum-cell-count stratum)))
        (cursor (max 0 start)))
    (declare (type fixnum limit cursor))
    (loop for found = (stratum-next-set stratum cursor limit)
          while found do
      (funcall function (the fixnum found))
      (setf cursor (1+ (the fixnum found)))))
  (values))

(defgeneric stratum-map-set-cells (stratum function)
  (:documentation "Invoke downward lexical closure FUNCTION(index) on each non-default cell in STRATUM."))

(defmethod stratum-map-set-cells ((stratum stratum) function)
  (require-stratum-iterable stratum)
  (stratum-map-set-range stratum 0 (stratum-cell-count stratum) function))

;;; 2D Bitmatrix Protocol Operations (Downward Closures for Row & Transpose Column Scans)
(defgeneric bitmatrix-set-edge (matrix src dst)
  (:documentation "Set directed edge SRC -> DST in relational bitmatrix MATRIX (atomic when shared)."))
(defmethod bitmatrix-set-edge ((matrix relational-stratum) src dst)
  (setf (stratum-edge-ref matrix src dst) 1))

(defgeneric bitmatrix-edge-p (matrix src dst)
  (:documentation "Return T iff directed edge SRC -> DST is set in MATRIX."))
(defmethod bitmatrix-edge-p ((matrix relational-stratum) src dst)
  (plusp (stratum-edge-ref matrix src dst)))

(defgeneric bitmatrix-clear-row (matrix row &key preserve-diagonal)
  (:documentation "Clear all outgoing edges from ROW, optionally preserving self-edge (ROW, ROW)."))
(defmethod bitmatrix-clear-row ((matrix relational-stratum) row &key preserve-diagonal)
  (let ((diag (when (and preserve-diagonal (< row (stratum-columns matrix)))
                (stratum-edge-ref matrix row row))))
    (stratum-clear-row matrix row)
    (when (and diag (plusp diag))
      (setf (stratum-edge-ref matrix row row) 1)))
  matrix)

(defgeneric bitmatrix-row-slice (matrix row &optional target-view)
  (:documentation "Return a 1D stratum viewing ROW of MATRIX."))
(defmethod bitmatrix-row-slice ((matrix relational-stratum) row &optional target-view)
  (stratum-slice matrix row target-view))

(defgeneric bitmatrix-map-row (matrix row fn)
  (:documentation "Invoke downward lexical closure FN(dst) for every column DST set in ROW."))
(defmethod bitmatrix-map-row ((matrix relational-stratum) row fn)
  (declare (type fixnum row))
  (let ((cols (stratum-columns matrix)))
    (declare (type fixnum cols))
    (dotimes (c cols (values))
      (when (plusp (stratum-edge-ref matrix row c))
        (funcall fn c)))))

(defgeneric bitmatrix-map-column (matrix col fn)
  (:documentation "Invoke downward lexical closure FN(src) for every row SRC with edge SRC -> COL."))
(defmethod bitmatrix-map-column ((matrix relational-stratum) col fn)
  (declare (type fixnum col))
  (let ((rows (stratum-rows matrix)))
    (declare (type fixnum rows))
    (dotimes (r rows (values))
      (when (plusp (stratum-edge-ref matrix r col))
        (funcall fn r)))))

(defgeneric bitmatrix-row-empty-p (matrix row)
  (:documentation "Return T iff ROW has no set outgoing edges."))
(defmethod bitmatrix-row-empty-p ((matrix relational-stratum) row)
  (let ((cols (stratum-columns matrix)))
    (declare (type fixnum cols))
    (dotimes (c cols t)
      (when (plusp (stratum-edge-ref matrix row c))
        (return nil)))))

(defgeneric bitmatrix-column-nonempty-p (matrix col)
  (:documentation "Return T iff any row has an edge into COL."))
(defmethod bitmatrix-column-nonempty-p ((matrix relational-stratum) col)
  (let ((rows (stratum-rows matrix)))
    (declare (type fixnum rows))
    (dotimes (r rows nil)
      (when (plusp (stratum-edge-ref matrix r col))
        (return t)))))

;;; ---------------------------------------------------------------------------
;;; Open Granule-Indexer Protocol & Spatial Stratum Composition (Concept 3)
;;; ---------------------------------------------------------------------------
(defclass granule-indexer () ())

(defgeneric indexer-address->index (indexer address)
  (:documentation "Map virtual ADDRESS to (VALUES granule-index T) or (VALUES 0 NIL) if uncovered."))
(defgeneric indexer-index->address (indexer index)
  (:documentation "Map granule INDEX back to its base virtual address."))
(defgeneric indexer-contains-p (indexer address)
  (:documentation "True iff ADDRESS lies in a granule covered by INDEXER."))
(defgeneric indexer-granule-count (indexer)
  (:documentation "Total number of granules addressed by INDEXER."))
(defgeneric indexer-granule-size (indexer)
  (:documentation "Uniform granule byte size if constant, or NIL for heterogeneous segmented spaces."))
(defgeneric same-granule-p (indexer address-a address-b)
  (:documentation "True iff ADDRESS-A and ADDRESS-B fall in the same granule of INDEXER."))
(defgeneric indexer-descriptor (indexer)
  (:documentation "Reflective descriptor plist for Level-0 lowering."))

(defmethod same-granule-p ((indexer granule-indexer) a b)
  (multiple-value-bind (ia ok-a) (indexer-address->index indexer a)
    (when ok-a
      (multiple-value-bind (ib ok-b) (indexer-address->index indexer b)
        (and ok-b (= ia ib))))))

(defmethod indexer-descriptor ((indexer granule-indexer))
  (list :kind :opaque :indexer indexer))

(defclass spatial-stratum ()
  ((indexer :type granule-indexer :initarg :indexer :reader spatial-stratum-indexer)
   (storage :type stratum :initarg :storage :reader spatial-stratum-storage)))

(defun spatial-ref (spatial address)
  (multiple-value-bind (idx ok) (indexer-address->index (spatial-stratum-indexer spatial) address)
    (unless ok
      (error 'stratum-bounds-error :stratum (spatial-stratum-storage spatial) :index address
             :message "Address outside spatial stratum coverage"))
    (stratum-ref (spatial-stratum-storage spatial) idx)))

(defun (setf spatial-ref) (value spatial address)
  (multiple-value-bind (idx ok) (indexer-address->index (spatial-stratum-indexer spatial) address)
    (unless ok
      (error 'stratum-bounds-error :stratum (spatial-stratum-storage spatial) :index address
             :message "Address outside spatial stratum coverage"))
    (setf (stratum-ref (spatial-stratum-storage spatial) idx) value)))

(defun spatial-cas (spatial address expected new)
  (multiple-value-bind (idx ok) (indexer-address->index (spatial-stratum-indexer spatial) address)
    (unless ok
      (error 'stratum-bounds-error :stratum (spatial-stratum-storage spatial) :index address
             :message "Address outside spatial stratum coverage"))
    (stratum-cas (spatial-stratum-storage spatial) idx expected new)))

(defun spatial-atomic-or (spatial address mask)
  (multiple-value-bind (idx ok) (indexer-address->index (spatial-stratum-indexer spatial) address)
    (unless ok
      (error 'stratum-bounds-error :stratum (spatial-stratum-storage spatial) :index address
             :message "Address outside spatial stratum coverage"))
    (stratum-atomic-or (spatial-stratum-storage spatial) idx mask)))

(defun spatial-atomic-add (spatial address delta)
  (multiple-value-bind (idx ok) (indexer-address->index (spatial-stratum-indexer spatial) address)
    (unless ok
      (error 'stratum-bounds-error :stratum (spatial-stratum-storage spatial) :index address
             :message "Address outside spatial stratum coverage"))
    (stratum-atomic-add (spatial-stratum-storage spatial) idx delta)))

(defmethod stratum-charge ((spatial spatial-stratum))
  (stratum-charge (spatial-stratum-storage spatial)))
(defmethod stratum-phase ((spatial spatial-stratum))
  (stratum-phase (spatial-stratum-storage spatial)))
(defmethod seal-stratum ((spatial spatial-stratum))
  (seal-stratum (spatial-stratum-storage spatial)))
(defmethod begin-stratum-use ((spatial spatial-stratum))
  (begin-stratum-use (spatial-stratum-storage spatial)))
(defmethod retire-stratum ((spatial spatial-stratum))
  (retire-stratum (spatial-stratum-storage spatial)))
(defmethod fail-stratum ((spatial spatial-stratum))
  (fail-stratum (spatial-stratum-storage spatial)))
(defmethod release-stratum ((spatial spatial-stratum))
  (release-stratum (spatial-stratum-storage spatial)))
(defmethod stratum-clear ((spatial spatial-stratum))
  (stratum-clear (spatial-stratum-storage spatial)))
(defmethod stratum-backing-descriptor ((spatial spatial-stratum))
  (list :kind :spatial
        :indexer (indexer-descriptor (spatial-stratum-indexer spatial))
        :storage (stratum-backing-descriptor (spatial-stratum-storage spatial))))
