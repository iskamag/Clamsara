(in-package #:clamsara.strata)

;;; ---------------------------------------------------------------------------
;;; Open Granule Indexers (Shift, Arbitrary Stride, Discontiguous Segmented VA)
;;; Zero hash tables, zero allocation on hot lookup paths.
;;; ---------------------------------------------------------------------------

(defun %power-of-two-shift (n)
  (unless (power-of-two-p n)
    (error 'stratum-contract-error :message "Expected positive power-of-two size"))
  (1- (integer-length n)))

;;; 1. Shift Indexer: contiguous [base, limit) with power-of-two granule size.
(defclass shift-indexer (granule-indexer)
  ((base :type (unsigned-byte 64) :initarg :base :reader shift-indexer-base)
   (limit :type (integer 1 #x10000000000000000) :initarg :limit :reader shift-indexer-limit)
   (granule-size :type (and fixnum (integer 1 *)) :initarg :granule-size
                 :reader shift-indexer-granule-size)
   (shift :type (and fixnum (integer 0 *)) :initarg :shift :reader shift-indexer-shift)
   (mask :type (and fixnum (integer 0 *)) :initarg :mask :reader shift-indexer-mask)
   (count :type (and fixnum (integer 1 *)) :initarg :count :reader indexer-granule-count)))

(defun shift-indexer-invert-mask (idx)
  (logand #xffffffffffffffff (lognot (shift-indexer-mask idx))))

(defun make-shift-indexer (base limit granule-size)
  (unless (and (typep base '(unsigned-byte 64))
               (typep limit '(integer 1 #x10000000000000000))
               (< base limit)
               (power-of-two-p granule-size)
               (zerop (logand (- limit base) (1- granule-size))))
    (error 'stratum-contract-error :message "Invalid shift-indexer geometry"))
  (let* ((shift (%power-of-two-shift granule-size))
         (mask (1- granule-size))
         (count (ash (- limit base) (- shift))))
    (unless (and (typep count 'fixnum) (plusp count))
      (error 'stratum-contract-error :message "Shift-indexer granule count must fit in a positive fixnum"))
    (make-instance 'shift-indexer
                   :base base :limit limit :granule-size granule-size
                   :shift shift :mask mask
                   :count count)))

(defmethod indexer-granule-size ((idx shift-indexer)) (shift-indexer-granule-size idx))
(defmethod indexer-contains-p ((idx shift-indexer) address)
  (and (<= (shift-indexer-base idx) address) (< address (shift-indexer-limit idx))))
(defmethod indexer-address->index ((idx shift-indexer) address)
  (let ((base (shift-indexer-base idx)))
    (if (and (<= base address) (< address (shift-indexer-limit idx)))
        (values (ash (- address base) (- (shift-indexer-shift idx))) t)
        (values 0 nil))))
(defmethod indexer-index->address ((idx shift-indexer) index)
  (unless (and (<= 0 index) (< index (indexer-granule-count idx)))
    (error 'stratum-bounds-error :stratum nil :index index
           :message "Shift indexer index out of range"))
  (+ (shift-indexer-base idx) (ash index (shift-indexer-shift idx))))
(defmethod same-granule-p ((idx shift-indexer) a b)
  (and (indexer-contains-p idx a)
       (indexer-contains-p idx b)
       (zerop (logandc2 (logxor (- a (shift-indexer-base idx))
                                (- b (shift-indexer-base idx)))
                        (shift-indexer-mask idx)))))
(defmethod indexer-descriptor ((idx shift-indexer))
  (list :kind :shift
        :base (shift-indexer-base idx)
        :limit (shift-indexer-limit idx)
        :granule-size (shift-indexer-granule-size idx)
        :shift (shift-indexer-shift idx)
        :mask (shift-indexer-mask idx)
        :invert-mask (shift-indexer-invert-mask idx)
        :count (indexer-granule-count idx)))

;;; 2. Stride Indexer: arbitrary non-power-of-two stride (e.g. 24B / 48B / 96B pools).
(defclass stride-indexer (granule-indexer)
  ((base :type (unsigned-byte 64) :initarg :base :reader stride-indexer-base)
   (limit :type (integer 1 #x10000000000000000) :initarg :limit :reader stride-indexer-limit)
   (stride :type (and fixnum (integer 1 *)) :initarg :stride :reader stride-indexer-stride)
   (count :type (and fixnum (integer 1 *)) :initarg :count :reader indexer-granule-count)))

(defun make-stride-indexer (base limit stride)
  (unless (and (typep base '(unsigned-byte 64))
               (typep limit '(integer 1 #x10000000000000000))
               (< base limit)
               (typep stride 'fixnum) (plusp stride))
    (error 'stratum-contract-error :message "Invalid stride-indexer geometry"))
  (multiple-value-bind (count rem) (truncate (- limit base) stride)
    (unless (and (typep count 'fixnum) (plusp count) (zerop rem))
      (error 'stratum-contract-error :message "Stride-indexer extent must be a positive fixnum multiple of stride"))
    (make-instance 'stride-indexer
                   :base base :limit limit :stride stride :count count)))

(defmethod indexer-granule-size ((idx stride-indexer)) (stride-indexer-stride idx))
(defmethod indexer-contains-p ((idx stride-indexer) address)
  (and (<= (stride-indexer-base idx) address) (< address (stride-indexer-limit idx))))
(defmethod indexer-address->index ((idx stride-indexer) address)
  (let ((base (stride-indexer-base idx)))
    (if (and (<= base address) (< address (stride-indexer-limit idx)))
        (values (truncate (- address base) (stride-indexer-stride idx)) t)
        (values 0 nil))))
(defmethod indexer-index->address ((idx stride-indexer) index)
  (unless (and (<= 0 index) (< index (indexer-granule-count idx)))
    (error 'stratum-bounds-error :stratum nil :index index
           :message "Stride indexer index out of range"))
  (+ (stride-indexer-base idx) (* index (stride-indexer-stride idx))))
(defmethod indexer-descriptor ((idx stride-indexer))
  (list :kind :stride
        :base (stride-indexer-base idx)
        :limit (stride-indexer-limit idx)
        :stride (stride-indexer-stride idx)
        :count (indexer-granule-count idx)))

;;; 3. Segmented Indexer: discontiguous multi-segment VA spaces (Mezzano areas / ZGC sparse pages).
;;;    Each segment specifies (base limit granule-size), sorted by base, non-overlapping.
;;;    Preallocated unboxed arrays — zero hash tables, O(log S) binary search!
(defclass segmented-indexer (granule-indexer)
  ((count :type (and fixnum (integer 1 *)) :initarg :segment-count :reader segmented-indexer-count)
   (bases :type (simple-array (unsigned-byte 64) (*)) :initarg :bases :reader segmented-indexer-bases)
   ;; Inclusive last byte (limit - 1) stored unboxed so full 64-bit limit #x10000000000000000 works!
   (lasts :type (simple-array (unsigned-byte 64) (*)) :initarg :lasts)
   (limits :type simple-vector :initarg :limits :reader segmented-indexer-limits)
   (shifts :type (simple-array (unsigned-byte 8) (*)) :initarg :shifts)
   (offsets :type (simple-array (unsigned-byte 64) (*)) :initarg :offsets)
   (total-granules :type (and fixnum (integer 1 *)) :initarg :total-granules
                   :reader indexer-granule-count)
   (uniform-size :type (or null fixnum) :initarg :uniform-size :reader indexer-granule-size)))

(defun make-segmented-indexer (segments)
  "SEGMENTS is a nonempty list of (BASE LIMIT GRANULE-SIZE) descriptors with power-of-two GRANULE-SIZE."
  (unless (and (consp segments) (every (lambda (s) (and (listp s) (= (length s) 3))) segments))
    (error 'stratum-contract-error :message "Segmented indexer requires nonempty list of (base limit granule-size)"))
  (let* ((sorted (sort (copy-list segments) #'< :key #'first))
         (n (length sorted))
         (bases (make-array n :element-type '(unsigned-byte 64) :initial-element 0))
         (lasts (make-array n :element-type '(unsigned-byte 64) :initial-element 0))
         (limits (make-array n :initial-element 0))
         (shifts (make-array n :element-type '(unsigned-byte 8) :initial-element 0))
         (offsets (make-array n :element-type '(unsigned-byte 64) :initial-element 0))
         (running 0)
         (first-gsize (third (first sorted)))
         (uniform t))
    (loop for seg in sorted
          for i from 0
          do (destructuring-bind (base limit gsize) seg
               (unless (and (typep base '(unsigned-byte 64))
                            (typep limit '(integer 1 #x10000000000000000))
                            (< base limit)
                            (power-of-two-p gsize)
                            (zerop (logand (- limit base) (1- gsize))))
                 (error 'stratum-contract-error :message "Invalid segment geometry"))
               (when (and (plusp i) (<= base (aref lasts (1- i))))
                 (error 'stratum-contract-error :message "Overlapping segments in segmented-indexer"))
               (unless (= gsize first-gsize)
                 (setf uniform nil))
               (let ((sh (%power-of-two-shift gsize)))
                 (setf (aref bases i) base
                       (aref lasts i) (1- limit)
                       (svref limits i) limit
                       (aref shifts i) sh
                       (aref offsets i) running)
                 (incf running (ash (- limit base) (- sh))))))
    (unless (and (typep running 'fixnum) (plusp running))
      (error 'stratum-contract-error :message "Segmented-indexer granule count must fit in a positive fixnum"))
    (make-instance 'segmented-indexer
                   :segment-count n
                   :bases bases :lasts lasts :limits limits :shifts shifts :offsets offsets
                   :total-granules running
                   :uniform-size (when uniform first-gsize))))

(defun %find-segment-for-address (idx address)
  (declare (type (unsigned-byte 64) address))
  (let ((bases (segmented-indexer-bases idx))
        (lasts (slot-value idx 'lasts))
        (lo 0)
        (hi (1- (segmented-indexer-count idx))))
    (declare (type (simple-array (unsigned-byte 64) (*)) bases lasts)
             (type fixnum lo hi))
    (loop while (<= lo hi) do
      (let* ((mid (ash (+ lo hi) -1))
             (b (aref bases mid)))
        (declare (type fixnum mid) (type (unsigned-byte 64) b))
        (cond
          ((< address b) (setf hi (1- mid)))
          ((> address (aref lasts mid)) (setf lo (1+ mid)))
          (t (return mid)))))))

(defmethod indexer-contains-p ((idx segmented-indexer) address)
  (not (null (%find-segment-for-address idx address))))

(defmethod indexer-address->index ((idx segmented-indexer) address)
  (let ((seg (%find-segment-for-address idx address)))
    (if seg
        (let* ((base (aref (segmented-indexer-bases idx) seg))
               (sh (aref (slot-value idx 'shifts) seg))
               (off (aref (slot-value idx 'offsets) seg)))
          (values (+ off (ash (- address base) (- sh))) t))
        (values 0 nil))))

(defmethod indexer-index->address ((idx segmented-indexer) index)
  (unless (and (<= 0 index) (< index (indexer-granule-count idx)))
    (error 'stratum-bounds-error :stratum nil :index index
           :message "Segmented indexer index out of range"))
  (let ((offsets (slot-value idx 'offsets))
        (bases (segmented-indexer-bases idx))
        (shifts (slot-value idx 'shifts))
        (n (segmented-indexer-count idx)))
    (loop for i of-type fixnum from (1- n) downto 0 do
      (when (>= index (aref offsets i))
        (return (+ (aref bases i)
                   (ash (- index (aref offsets i)) (aref shifts i))))))))

(defmethod indexer-descriptor ((idx segmented-indexer))
  (list :kind :segmented
        :indexer idx
        :segment-count (segmented-indexer-count idx)
        :total-granules (indexer-granule-count idx)
        :uniform-size (indexer-granule-size idx)))

(defgeneric make-spatial-stratum (indexer storage)
  (:documentation "Bind GRANULE-INDEXER and matching STRATUM into a SPATIAL-STRATUM."))
(defmethod make-spatial-stratum ((indexer granule-indexer) (storage stratum))
  (unless (= (indexer-granule-count indexer) (stratum-cell-count storage))
    (error 'stratum-contract-error :stratum storage
           :message "Spatial stratum requires matching indexer granule count and stratum cell count"))
  (make-instance 'spatial-stratum :indexer indexer :storage storage))
(defmethod make-spatial-stratum (indexer storage)
  (declare (ignore indexer))
  (error 'stratum-contract-error :stratum storage
         :message "Spatial stratum requires a GRANULE-INDEXER and a STRATUM"))
