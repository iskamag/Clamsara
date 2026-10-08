;;;; Supplied finite physical stores for the independent metadata protocol.
;;;; Concrete owners keep their geometry and lifecycle state here.
;;;; No dependency on the legacy src/core/metadata implementation.

(in-package #:clamsara)

;;; -------------------------------------------------------------------------
;;; Immutable domain geometry.

(defclass metadata-domain ()
  ((base :initarg :base :reader metadata-domain-base)
   (limit :initarg :limit :reader metadata-domain-limit)
   (granularity :initarg :granularity :reader metadata-domain-granularity)
   (addressed-p :initarg :addressed-p :initform t
                 :reader metadata-domain-addressed-p)
   (placement-identity :initarg :placement-identity :initform nil
                       :reader metadata-domain-placement-identity)
   (key-function :initarg :key-function :initform nil
                 :reader metadata-domain-key-function)))

(defun make-metadata-domain (&key base limit granularity (addressed-p t)
                                  placement-identity key-function)
  "Make immutable finite metadata geometry.

BASE and LIMIT are the byte-address extent for an addressed domain.  For an
ordinal domain they are nonnegative integer cell ordinals; no object address is
guessed by this class.  KEY-FUNCTION, when supplied, maps a cell index to the
provider's canonical key and is used only for traversal.

Concrete storage admits its key domain. Built-in address stores reject custom
KEY-FUNCTION mappings; ORDINAL-BIT-STORAGE admits unit integer ordinals without
an address interval. Other mappings need their own concrete storage methods."
  (unless (and (integerp granularity) (> granularity 0)
               (if placement-identity (or (null base) (and (integerp base) (>= base 0))) (integerp base))
               (if placement-identity (or (null limit) (and (integerp limit) (>= limit 0)))
                   (and (integerp limit) (<= 0 base limit))))
    (error 'metadata-invalid :fact (list :bad-domain base limit granularity placement-identity)))
  (unless (or (null key-function) (functionp key-function))
    (error 'metadata-invalid :fact (list :bad-key-function key-function)))
  (unless (or placement-identity (and (integerp base) (integerp limit)))
    (error 'metadata-invalid :fact :unresolved-domain-needs-placement-identity))
  (make-instance 'metadata-domain :base base :limit limit
                 :granularity granularity :addressed-p addressed-p
                 :placement-identity placement-identity :key-function key-function))

(defun %valid-domain-p (domain)
  (and (typep domain 'metadata-domain)
       (integerp (metadata-domain-base domain))
       (integerp (metadata-domain-limit domain))
       (integerp (metadata-domain-granularity domain))
       (<= 0 (metadata-domain-base domain)
           (metadata-domain-limit domain))
       (> (metadata-domain-granularity domain) 0)))


;;; -------------------------------------------------------------------------
;;; Storage support.

(defclass metadata-storage (metadata)
  ((domain :initarg :domain :reader metadata-domain)
   (initialized-p :initform nil :accessor metadata-initialized-p)
   (generation :initform 0 :accessor metadata-generation)
   (traversal-active-p :initform nil :accessor metadata-traversal-active-p)
   (base :initarg :base :initform nil :reader storage-base)
   (limit :initarg :limit :initform nil :reader storage-limit)
   (granularity :initarg :granularity :initform nil :reader storage-granularity)
   (capacity :initform 0 :accessor storage-capacity)
   (full-range :initform nil :accessor storage-full-range)))

(defclass side-metadata-storage (metadata-storage)
  ((resource-handle :initform nil :accessor metadata-resource-handle)
   (storage-vector :initarg :vector :initform nil :accessor storage-vector)
   (storage-token :initform nil :accessor storage-token)))

(defclass dense-metadata-storage (metadata-storage range-metadata) ())
(defclass packed-bit-storage (side-metadata-storage dense-metadata-storage) ())
(defclass ordinal-bit-storage (packed-bit-storage) ())
(defclass scalar-bit-storage (side-metadata-storage dense-metadata-storage) ())
(defclass offered-bit-storage (metadata-storage)
  ((model :initarg :model :initform nil :reader storage-model)
   (field :initarg :field :initform nil :reader storage-field)))
(defclass enumerated-offered-bit-storage (offered-bit-storage dense-metadata-storage)
  ((keys :initarg :keys :initform nil :reader storage-keys)))

(defgeneric offered-storage-keys (storage)
  (:documentation "Return the complete ascending canonical key list for offered storage.
Called during private construction, after geometry is resolved and before any
field initialization. An owner method may compose ordinary method qualifiers;
its result is checked and copied into construction-owned backing. It must not
write the offered fields. No method or closure is retained in a storage slot."))

(defmethod offered-storage-keys ((storage enumerated-offered-bit-storage))
  (or (storage-keys storage)
      (when (zerop (storage-capacity storage))
        (return-from offered-storage-keys nil))
      (error 'metadata-invalid :metadata storage
             :fact :enumerator-required-for-range)))

(defmethod map-construction-auxiliary-storage ((owner metadata-storage) function)
  (call-next-method)
  ;; The immutable domain header is retained by this concrete storage owner.
  ;; Resource handles and their backing are registered through component
  ;; resources and are intentionally not repeated here.
  (funcall function (metadata-domain owner))
  (values))

(defmethod marks-retire ((marks dense-metadata-storage))
  ;; Bit-map retirement is its fresh epoch: clear the whole range.
  (metadata-reset-range marks (%full-range marks))
  marks)

(defmethod map-construction-auxiliary-storage :after
    ((storage metadata-storage) function)
  (when (storage-full-range storage) (funcall function (storage-full-range storage))))

(defmethod map-construction-auxiliary-storage :after
    ((storage enumerated-offered-bit-storage) function)
  (%map-construction-cons-storage (storage-keys storage) function))
(defclass side-marks (mark-map packed-bit-storage) ())
(defclass ordinal-side-marks (mark-map ordinal-bit-storage) ())
(defclass scalar-side-marks (mark-map scalar-bit-storage) ())

;;; Epoch-backed marks retain physical stamps, while the MARK-MAP surface
;;; always observes bits. Retirement advances the interpretation without
;;; rewriting the backing; no consumer sees an epoch as a logical mark value.
(defclass epoch-marks (mark-map scalar-bit-storage)
  ((epoch :initform 1 :accessor %marks-epoch)))

(defmethod marks-retire ((marks epoch-marks))
  (%ensure-initialized marks)
  (%ensure-writable marks)
  (%check-mutation-capacity marks)
  (when (>= (%checked-mark-epoch marks) most-positive-fixnum)
    (error 'metadata-capacity-error :metadata marks :fact :epoch-exhausted))
  (incf (%marks-epoch marks))
  (%bump-generation marks)
  marks)

(defun make-epoch-marks (&rest initargs)
  (apply #'make-instance 'epoch-marks initargs))
(defclass inline-marks (mark-map enumerated-offered-bit-storage) ())
(defmethod offered-storage-keys ((storage inline-marks))
  (or (storage-keys storage)
      (loop for index below (storage-capacity storage)
            collect (%canonical-key storage index))))
(defclass scalar-inline-marks (mark-map offered-bit-storage) ())
(defclass side-forwarding
    (forwarding-metadata side-metadata-storage dense-metadata-storage) ())
(defclass side-forwarding-storage (side-forwarding) ())
(defclass object-start-marks (object-start-map packed-bit-storage) ())
(defclass scalar-object-start-marks (object-start-map scalar-bit-storage) ())

(defun make-side-marks (&rest initargs)
  (apply #'make-instance 'side-marks initargs))
(defun make-ordinal-side-marks (&key base limit)
  "Make exclusive packed marks over unit integer keys in [BASE, LIMIT)."
  (make-instance 'ordinal-side-marks
                 :domain (make-metadata-domain :base base :limit limit
                                               :granularity 1 :addressed-p nil)))
(defun make-scalar-side-marks (&rest initargs)
  (apply #'make-instance 'scalar-side-marks initargs))
(defun make-inline-marks (&rest initargs)
  (apply #'make-instance 'inline-marks initargs))
(defun make-scalar-inline-marks (&rest initargs)
  (apply #'make-instance 'scalar-inline-marks initargs))
(defun make-side-forwarding (&rest initargs) (apply #'make-instance 'side-forwarding initargs))
(defun make-object-start-marks (&rest initargs) (apply #'make-instance 'object-start-marks initargs))
(defun make-scalar-object-start-marks (&rest initargs)
  (apply #'make-instance 'scalar-object-start-marks initargs))

(defun %geometry-from-domain (domain)
  (cond
    ((typep domain 'metadata-domain)
     (values (metadata-domain-base domain) (metadata-domain-limit domain)
             (metadata-domain-granularity domain)))
    ;; A metadata domain is intentionally the only public geometry object;
    ;; accepting a three-element list is useful for construction fixtures and
    ;; does not infer an address interval from a host object.
    ((and (consp domain) (keywordp (car domain)))
     (values (getf domain :base) (getf domain :limit)
             (getf domain :granularity)))
    (t (values nil nil nil))))

(defgeneric %storage-key-domain (storage))
(defmethod %storage-key-domain ((storage metadata-storage)) :address)
(defmethod %storage-key-domain ((storage ordinal-bit-storage)) :ordinal)

(defgeneric %validate-storage-key-domain (storage))
(defmethod %validate-storage-key-domain ((storage metadata-storage))
  (let ((domain (metadata-domain storage)))
    (when (and (typep domain 'metadata-domain)
               (or (not (metadata-domain-addressed-p domain))
                   (metadata-domain-key-function domain)))
      (error 'metadata-invalid :metadata storage :fact :unsupported-key-domain))))
(defmethod %validate-storage-key-domain ((storage ordinal-bit-storage))
  (let ((domain (metadata-domain storage)))
    (unless (and (%valid-domain-p domain)
                 (not (metadata-domain-addressed-p domain))
                 (= (metadata-domain-granularity domain) 1)
                 (not (metadata-domain-placement-identity domain))
                 (not (metadata-domain-key-function domain))
                 (<= (metadata-domain-limit domain) most-positive-fixnum)
                 (< (- (metadata-domain-limit domain) (metadata-domain-base domain))
                    array-dimension-limit))
      (error 'metadata-invalid :metadata storage :fact :invalid-ordinal-domain))))

(defun %install-geometry (storage)
  (%validate-storage-key-domain storage)
  (multiple-value-bind (db dl dg) (%geometry-from-domain (metadata-domain storage))
    (let ((b (or (storage-base storage) db))
          (l (or (storage-limit storage) dl))
          (g (or (storage-granularity storage) dg)))
      (when (or (null b) (null l)) (return-from %install-geometry nil))
      (unless (and (integerp b) (integerp l) (integerp g)
                   (<= 0 b l) (> g 0))
        (error 'metadata-invalid :metadata storage
               :fact (list :finite-domain-required b l g)))
      (when (and db (/= db b))
        (error 'metadata-invalid :metadata storage :fact :domain-base-mismatch))
      (when (and dl (/= dl l))
        (error 'metadata-invalid :metadata storage :fact :domain-limit-mismatch))
      (when (and dg (/= dg g))
        (error 'metadata-invalid :metadata storage
               :fact :domain-granularity-mismatch))
      (setf (slot-value storage 'base) b
            (slot-value storage 'limit) l
            (slot-value storage 'granularity) g
            (slot-value storage 'domain)
            (or (metadata-domain storage)
                (make-metadata-domain :base b :limit l :granularity g)))
      (values b l g))))

(defun %storage-cell-count (storage)
  (ceiling (- (storage-limit storage) (storage-base storage))
           (storage-granularity storage)))

(defgeneric %storage-requires-resource-p (storage))
(defmethod %storage-requires-resource-p ((storage metadata-storage)) t)
(defmethod %storage-requires-resource-p ((storage offered-bit-storage)) nil)

(defgeneric %provision-storage (storage))
(defmethod %provision-storage ((storage metadata-storage))
  (unless (%install-geometry storage)
    (setf (storage-capacity storage) 0)
    (return-from %provision-storage storage))
  (let ((n (%storage-cell-count storage)))
    (setf (storage-capacity storage) n)
    ;; Geometry can resolve during construction. Runtime keeps this one owned
    ;; half-open range rather than allocating a new pair at every mark epoch.
    (unless (and (storage-full-range storage)
                 (= (car (storage-full-range storage)) (storage-base storage))
                 (= (cdr (storage-full-range storage)) (storage-limit storage)))
      (setf (storage-full-range storage)
            (cons (storage-base storage) (storage-limit storage))))
    storage))

(defmethod %provision-storage :after ((storage side-metadata-storage))
  (when (and (storage-base storage) (storage-limit storage))
    (when (and (storage-vector storage)
               (or (not (arrayp (storage-vector storage)))
                   (< (array-total-size (storage-vector storage)) (storage-capacity storage))))
      (error 'metadata-capacity-error :metadata storage :fact :insufficient-resource-handle))
    (unless (storage-token storage)
      (setf (storage-token storage) (or (storage-vector storage) storage)))))

(defmethod initialize-instance :after ((storage metadata-storage) &key)
  ;; Provisioning is construction-time and all capacity is fixed.  Logical
  ;; defaults are not considered established until INITIALIZE-COMPONENT.
  (%provision-storage storage))

(defmethod metadata-bounds ((storage metadata-storage))
  (unless (eq (%storage-key-domain storage) :address)
    (error 'metadata-operation-error :metadata storage :fact :no-address-bounds))
  (values (storage-base storage) (storage-limit storage)
          (storage-granularity storage)))

(defvar *metadata-internal-write* nil)
(defun %ensure-initialized (m)
  (unless (metadata-initialized-p m) (error 'metadata-operation-error :metadata m :fact :not-initialized)) m)
(defun %ensure-writable (m)
  (when (and (metadata-traversal-active-p m) (not *metadata-internal-write*))
    (error 'metadata-operation-error :metadata m :fact :callback-mutation-forbidden)) m)
(defun %begin-traversal (left &optional right)
  ;; Check every input before changing either guard. Pair operations must not
  ;; leave LEFT busy when RIGHT rejects an overlapping traversal.
  (when (metadata-traversal-active-p left)
    (error 'metadata-operation-error :metadata left :fact :nested-traversal))
  (when (and right (metadata-traversal-active-p right))
    (error 'metadata-operation-error :metadata right :fact :nested-traversal))
  (setf (metadata-traversal-active-p left) t)
  (when right (setf (metadata-traversal-active-p right) t)))
(defun %end-traversal (left &optional right)
  (setf (metadata-traversal-active-p left) nil)
  (when right (setf (metadata-traversal-active-p right) nil)))

(defun %storage-cell-index (storage key)
  (unless (and (integerp key)
               (<= (storage-base storage) key)
               (< key (storage-limit storage)))
    (error 'metadata-key-error :metadata storage :key key
           :fact (list :outside-bounds (storage-base storage)
                       (storage-limit storage))))
  (floor (- key (storage-base storage)) (storage-granularity storage)))

(defun %canonical-key (storage index)
  (+ (storage-base storage) (* index (storage-granularity storage))))

(defun %check-range-boundaries (storage start end &optional range)
  (let ((base (storage-base storage)) (limit (storage-limit storage))
        (g (storage-granularity storage)))
    (unless (and (integerp start) (integerp end) (<= base start end limit)
                 (or (= start limit) (= (mod (- start base) g) 0))
                 (or (= end limit) (= (mod (- end base) g) 0)))
      (error 'metadata-key-error :metadata storage
             :key range :fact (list :range-boundary base limit g)))
    (values start end (if (= start end) 0 (ceiling (- end start) g)))))

(defun %check-range (storage range)
  (unless (and (consp range) (integerp (car range)) (integerp (cdr range)))
    (error 'metadata-key-error :metadata storage :key range :fact :invalid-range))
  (%check-range-boundaries storage (car range) (cdr range) range))

(defmacro %do-range-cells ((index-var key-var storage range) &body body)
  "Execute BODY once per cell in RANGE, ascending.  INDEX-VAR receives the cell
index and KEY-VAR its canonical key.  RANGE is validated completely before the
first iteration; no index or key list is ever materialized.  An empty range
runs BODY zero times."
  (let ((start (gensym "START-"))
        (end (gensym "END-"))
        (count (gensym "COUNT-"))
        (first (gensym "FIRST-"))
        (step (gensym "STEP-")))
    `(multiple-value-bind (,start ,end ,count) (%check-range ,storage ,range)
       (declare (ignore ,end))
       (when (plusp ,count)
         (let ((,first (%storage-cell-index ,storage ,start)))
           (dotimes (,step ,count)
             ;; INDEX-VAR and KEY-VAR are bound in the same LET* as the body, so
             ;; a body may declare either one IGNORE without a warning about a
             ;; variable from an outer scope.
             (let* ((,index-var (+ ,first ,step))
                    (,key-var (%canonical-key ,storage ,index-var)))
               ,@body)))))))

(defun %ensure-logical-value (m key value)
  (unless (metadata-value-valid-p m key value)
    (error 'metadata-key-error :metadata m :key key
           :fact (list :invalid-value value)))
  value)

(defun %check-mutation-capacity (m &optional (count 1))
  ;; The traversal stamp never wraps or becomes a bignum. Capacity is checked
  ;; before any physical update, including a client's field write/CAS.
  (let ((generation (metadata-generation m)))
    (unless (and (typep generation 'fixnum) (<= 0 generation)
                 (typep count 'fixnum) (<= 0 count)
                 (<= count (- most-positive-fixnum generation)))
      (error 'metadata-capacity-error :metadata m :fact :generation-exhausted))))

(defun %bump-generation (m)
  (incf (metadata-generation m)))

;;; Physical vector methods.  A packed bit vector is accessed cell-wise, so a
;;; write cannot alter neighboring bits.  Concurrent users are not admitted
;;; because these classes do not promise ATOMIC-METADATA.
(defmethod metadata-ref ((storage packed-bit-storage) key)
  (%ensure-initialized storage)
  (sbit (storage-vector storage) (%storage-cell-index storage key)))
(defmethod metadata-set ((storage packed-bit-storage) key value)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key value)
  (let ((i (%storage-cell-index storage key)))
    (%check-mutation-capacity storage)
    (setf (sbit (storage-vector storage) i) value)
    (%bump-generation storage)
    value))
(defmethod metadata-cas ((storage packed-bit-storage) key old new)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key new)
  (let* ((i (%storage-cell-index storage key))
         (observed (sbit (storage-vector storage) i)))
    (%check-mutation-capacity storage)
    (if (metadata-value-equal-p storage key observed old)
        (progn (setf (sbit (storage-vector storage) i) new)
               (%bump-generation storage)
               (values observed t))
        (values observed nil))))

;;; Scalar (one array element per cell) storages.  SCALAR-BIT-STORAGE,
;;; SIDE-FORWARDING and the other forwarding storages share this element-wise
;;; implementation. A physical encoding cannot change the logical role's
;;; values, equality, CAS result, traversal or transfer semantics.
(defgeneric %encode-scalar-value (storage value))
(defgeneric %decode-scalar-value (storage value))
(defmethod %encode-scalar-value ((storage side-metadata-storage) value)
  (declare (ignore storage)) value)
(defmethod %decode-scalar-value ((storage side-metadata-storage) value)
  (declare (ignore storage)) value)

(defun %checked-mark-epoch (marks)
  (let ((epoch (%marks-epoch marks)))
    (unless (typep epoch '(integer 1 #.most-positive-fixnum))
      (error 'metadata-operation-error :metadata marks :fact :invalid-mark-epoch))
    epoch))
(defmethod %encode-scalar-value ((marks epoch-marks) value)
  (let ((epoch (%checked-mark-epoch marks)))
    (if (eql value 1) epoch 0)))
(defmethod %decode-scalar-value ((marks epoch-marks) value)
  (let ((epoch (%checked-mark-epoch marks)))
    ;; A future/invalid stamp is corrupt carried state, not a dead mark.
    (unless (and (typep value '(integer 0 #.most-positive-fixnum)) (<= value epoch))
      (error 'metadata-operation-error :metadata marks :fact :invalid-epoch-stamp))
    (if (= value epoch) 1 0)))

(defun %scalar-ref (storage key)
  (%ensure-initialized storage)
  (%decode-scalar-value storage
    (aref (storage-vector storage) (%storage-cell-index storage key))))
(defun %scalar-set (storage key value)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key value)
  (let ((index (%storage-cell-index storage key)))
    (%check-mutation-capacity storage)
    (setf (aref (storage-vector storage) index) (%encode-scalar-value storage value))
    (%bump-generation storage))
  value)
(defun %scalar-cas (storage key old new)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key new)
  (let* ((i (%storage-cell-index storage key))
         (observed (%decode-scalar-value storage (aref (storage-vector storage) i))))
    (%check-mutation-capacity storage)
    (if (metadata-value-equal-p storage key observed old)
        (progn (setf (aref (storage-vector storage) i) (%encode-scalar-value storage new))
               (%bump-generation storage)
               (values observed t))
        (values observed nil))))

(defmethod metadata-ref ((storage scalar-bit-storage) key)
  (%scalar-ref storage key))
(defmethod metadata-set ((storage scalar-bit-storage) key value)
  (%scalar-set storage key value))
(defmethod metadata-cas ((storage scalar-bit-storage) key old new)
  (%scalar-cas storage key old new))

(defmethod metadata-ref ((storage side-forwarding) key)
  (%scalar-ref storage key))
(defmethod metadata-set ((storage side-forwarding) key value)
  (%scalar-set storage key value))
(defmethod metadata-cas ((storage side-forwarding) key old new)
  (%scalar-cas storage key old new))

;;; Offered fields use client metadata generics.
(defun %field-read (storage key) (field-read (storage-model storage) (storage-field storage) key))
(defun %field-write (storage key value) (field-write (storage-model storage) (storage-field storage) key value))
(defun %field-cas (storage key old new) (field-cas (storage-model storage) (storage-field storage) key old new))
(defun %offered-key (storage key) (%canonical-key storage (%storage-cell-index storage key)))

(defun %valid-offered-value-p (storage value)
  (declare (ignore storage))
  (or (eql value 0) (eql value 1)))

(defmethod metadata-ref ((storage offered-bit-storage) key)
  (%ensure-initialized storage)
  (let ((value (%field-read storage (%offered-key storage key))))
    (unless (%valid-offered-value-p storage value)
      (error 'metadata-operation-error :metadata storage :key key
             :fact (list :offered-value-not-bit value)))
    value))
(defmethod metadata-set ((storage offered-bit-storage) key value)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key value)
  (let ((cell (%offered-key storage key)))
    (%check-mutation-capacity storage)
    (let ((result (%field-write storage cell value)))
      (unless (eql result value)
        (error 'metadata-operation-error :metadata storage :key key
               :fact (list :field-write-result result value)))
      (%bump-generation storage)
      value)))
(defmethod metadata-cas ((storage offered-bit-storage) key old new)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key new)
  (let ((cell (%offered-key storage key)))
    (%check-mutation-capacity storage)
    (multiple-value-bind (observed success)
        (%field-cas storage cell old new)
      (unless (%valid-offered-value-p storage observed)
        (error 'metadata-operation-error :metadata storage :key key
               :fact (list :offered-cas-value-not-bit observed)))
      (when success (%bump-generation storage))
      (values observed (and success t)))))

;;; Enumeration is an owner method, not a stored callback. Its cold result is
;;; bounded by the admitted capacity before copying or touching physical fields.
;;; Checking the exact dense sequence also proves completeness, order and
;;; uniqueness, without a hash table or an unbounded proper-list traversal.
(defun %check-offered-keys (storage keys)
  (let ((tail keys))
    (dotimes (index (storage-capacity storage))
      (unless (consp tail)
        (error 'metadata-invalid :metadata storage
               :fact :enumerator-coverage))
      (unless (eql (car tail) (%canonical-key storage index))
        (error 'metadata-invalid :metadata storage
               :fact :noncanonical-enumerator-key))
      (setf tail (cdr tail)))
    (unless (null tail)
      (error 'metadata-invalid :metadata storage
             :fact :enumerator-coverage)))
  keys)

(defun %validate-enumerated-keys (storage)
  (%check-offered-keys storage
    (if (metadata-initialized-p storage)
        (storage-keys storage)
        (offered-storage-keys storage))))

;;; -------------------------------------------------------------------------
;;; Range implementation and callback guards.

(defun %assert-unchanged (m generation)
  (unless (= generation (metadata-generation m))
    (error 'metadata-operation-error :metadata m
           :fact :callback-mutated-metadata)))

(defun %reset-cell (m key)
  (metadata-reset m key))

(defmethod metadata-reset-range ((m dense-metadata-storage) range)
  (%ensure-initialized m)
  (multiple-value-bind (start end count) (%check-range m range)
    (declare (ignore start end))
    (%check-mutation-capacity m count))
  ;; Validate the complete range, role reset semantics, and all keys before
  ;; the first mutation.  Runtime reset is deliberately not a rollback.  Two
  ;; index-iterating passes avoid materializing any per-cell list.
  (%do-range-cells (index key m range)
    (declare (ignorable index key))
    (metadata-default-value m key))
  (%do-range-cells (index key m range)
    (declare (ignorable index key))
    (%reset-cell m key))
  m)

(defmethod metadata-fold ((m dense-metadata-storage) range function initial-value)
  (%ensure-initialized m)
  (unless (functionp function) (error 'metadata-invalid :metadata m :fact :fold-function))
  ;; Bounds are validated before the traversal begins, so an invalid range
  ;; signals without invoking the callback or mutating state.
  (let ((generation (metadata-generation m)) (accumulator initial-value))
    (%begin-traversal m)
    (unwind-protect
         (progn
           (%do-range-cells (index key m range)
             (declare (ignorable index key))
             (setf accumulator (funcall function (metadata-ref m key) accumulator))
             (%assert-unchanged m generation))
           accumulator)
      (%end-traversal m))))

(defmethod metadata-map-present ((m dense-metadata-storage) range function)
  (%ensure-initialized m)
  (unless (%traversal-visitor-p function) (error 'metadata-invalid :metadata m :fact :map-function))
  (let ((generation (metadata-generation m)))
    (%begin-traversal m)
    (unwind-protect
         (progn
           (%do-range-cells (index key m range)
             (declare (ignorable index key))
             (let ((value (metadata-ref m key)))
               (unless (metadata-value-equal-p m key value (metadata-default-value m key))
                 (visit-metadata-entry function key value)
                 (%assert-unchanged m generation))))
           m)
      (%end-traversal m))))

(defun %full-range (m)
  (storage-full-range m))

(defun %dense-domain-compatible-p (source destination)
  ;; Coordinate extents alone do not establish corresponding key domains.
  (and (eq (%storage-key-domain source) (%storage-key-domain destination))
       (= (storage-base source) (storage-base destination))
       (= (storage-limit source) (storage-limit destination))
       (zerop (mod (storage-granularity destination)
                   (storage-granularity source)))))

(defun %storage-alias-p (left right)
  (or (eq left right)
      (and (typep left 'side-metadata-storage)
           (typep right 'side-metadata-storage)
           (eq (storage-token left) (storage-token right)))
      (and (plusp (storage-capacity left)) (plusp (storage-capacity right))
           (multiple-value-bind (left-backing left-plane left-cell)
               (metadata-cell-identity left (storage-base left))
             (declare (ignore left-cell))
             (multiple-value-bind (right-backing right-plane right-cell)
                 (metadata-cell-identity right (storage-base right))
               (declare (ignore right-cell))
               (and (eq left-backing right-backing) (eql left-plane right-plane)))))))

(defmethod metadata-project ((source dense-metadata-storage)
                             (destination dense-metadata-storage) reducer)
  (%ensure-initialized source)
  (%ensure-initialized destination)
  (unless (functionp reducer)
    (error 'metadata-invalid :metadata source :fact :projection-reducer))
  (when (%storage-alias-p source destination)
    (error 'metadata-alias-error :metadata source :fact :projection-alias))
  (unless (%dense-domain-compatible-p source destination)
    (error 'metadata-key-error :metadata source :fact :incompatible-projection-domain))
  ;; Fine source cells can repeatedly update one coarse destination cell.
  ;; Reserve room for source visits, not merely distinct destination cells.
  (%check-mutation-capacity destination (storage-capacity source))
  (let ((sgen (metadata-generation source))
        (dgen (metadata-generation destination))
        (base (storage-base source))
        (limit (storage-limit source))
        (sg (storage-granularity source))
        (dg (storage-granularity destination)))
    (%begin-traversal source destination)
    (unwind-protect
         (loop for address from base below limit by sg
               for destination-key = (+ (storage-base destination) (* (floor (- address (storage-base destination)) dg) dg))
               for sv = (metadata-ref source address) for dv = (metadata-ref destination destination-key)
               for nv = (funcall reducer sv dv)
               do (%assert-unchanged source sgen) (%assert-unchanged destination dgen)
                  (%ensure-logical-value destination destination-key nv)
                  (let ((*metadata-internal-write* t)) (metadata-set destination destination-key nv))
                  (setf dgen (metadata-generation destination)))
      (%end-traversal source destination))
    destination))

;;; -------------------------------------------------------------------------
;;; Transfer preflight and role-specific primary methods.

(defmethod metadata-cell-identity ((storage side-metadata-storage) key)
  ;; Whole-domain storage admission establishes neighbor preservation. This
  ;; query checks the actual borrowed cell and lifetime before transfer.
  (%ensure-initialized storage)
  (%ensure-writable storage)
  (values (storage-token storage) nil (%storage-cell-index storage key)))

(defmethod metadata-cell-identity ((storage offered-bit-storage) key)
  (%ensure-initialized storage)
  (%ensure-writable storage)
  (field-cell-identity (storage-model storage) (storage-field storage)
                       (%offered-key storage key)))

;;; -------------------------------------------------------------------------
;;; Construction lifecycle and capacity declarations.

(defmethod component-dependencies ((storage metadata-storage))
  (append (call-next-method) (if (and (metadata-domain storage)
                                      (typep (metadata-domain storage)
                                             'component))
                                 (list (metadata-domain storage))
                                 nil)))

(defgeneric %storage-bytes (storage))
(defgeneric %storage-representation (storage))
(defgeneric %storage-handle-valid-p (storage handle))
(defgeneric %initialize-storage (storage))

(defun %initial-cell-value (storage key)
  (%ensure-logical-value storage key (metadata-default-value storage key)))

(defmethod %storage-bytes ((storage packed-bit-storage))
  (ceiling (storage-capacity storage) 8))
(defmethod %storage-representation ((storage packed-bit-storage)) :packed-bit-vector)
(defmethod %storage-handle-valid-p ((storage packed-bit-storage) handle)
  (typep handle 'simple-bit-vector))
(defmethod %initialize-storage ((storage packed-bit-storage))
  (dotimes (index (storage-capacity storage))
    (setf (sbit (storage-vector storage) index)
          (%initial-cell-value storage (%canonical-key storage index)))))

(defmethod %storage-bytes ((storage scalar-bit-storage))
  (* (storage-capacity storage) 8))
(defmethod %storage-representation ((storage scalar-bit-storage)) :scalar-bit-vector)
(defmethod %storage-handle-valid-p ((storage scalar-bit-storage) handle)
  (typep handle 'simple-vector))
(defmethod %initialize-storage ((storage scalar-bit-storage))
  (dotimes (index (storage-capacity storage))
    (setf (aref (storage-vector storage) index)
          (%initial-cell-value storage (%canonical-key storage index)))))

(defmethod %storage-bytes ((storage side-forwarding))
  (* (storage-capacity storage) 8))
(defmethod %storage-representation ((storage side-forwarding)) :forwarding-vector)
(defmethod %storage-handle-valid-p ((storage side-forwarding) handle)
  (typep handle 'simple-vector))
(defmethod %initialize-storage ((storage side-forwarding))
  (dotimes (index (storage-capacity storage))
    (setf (aref (storage-vector storage) index)
          (%initial-cell-value storage (%canonical-key storage index)))))

(defmethod %storage-bytes ((storage offered-bit-storage))
  (declare (ignore storage)) 0)
(defmethod %initialize-storage ((storage offered-bit-storage))
  (dotimes (i (storage-capacity storage))
    (let ((key (%canonical-key storage i)))
      (%initialize-offered-cell storage key))))
(defmethod %initialize-storage ((storage enumerated-offered-bit-storage))
  (let ((keys (copy-list (%validate-enumerated-keys storage))))
    (setf (slot-value storage 'keys) keys)
    (dolist (key keys) (%initialize-offered-cell storage key))))

(defun %initialize-offered-cell (storage key)
  (let* ((value (%initial-cell-value storage key))
         (result (%field-write storage key value)))
    (unless (eql result value)
      (error 'metadata-operation-error :metadata storage :key key
             :fact (list :field-write-result result value)))))

(defun %make-resource-contribution* (storage)
  (make-resource-contribution storage storage
   (%storage-representation storage)
   :placement-identity nil :minimum-physical-bytes (+ (%storage-bytes storage) 16)
   :logical-entry-bound (storage-capacity storage) :auxiliary-bytes 16
   :allocation-context :construction :exhaustion-action :reject))
(defmethod component-resources ((storage metadata-storage))
  (append (call-next-method)
          (when (%storage-requires-resource-p storage)
            (list (%make-resource-contribution* storage)))))
(defun %resolve-placement-domain (storage context)
  (let* ((domain (metadata-domain storage)) (identity (and (typep domain 'metadata-domain) (metadata-domain-placement-identity domain))))
    (when identity (multiple-value-bind (base limit present-p) (construction-placement context identity)
      (unless (and present-p (integerp base) (integerp limit) (<= 0 base limit)) (error 'metadata-capacity-error :metadata storage :fact :placement-not-present))
      (setf (slot-value storage 'domain) (make-metadata-domain :base base :limit limit :granularity (metadata-domain-granularity domain) :addressed-p (metadata-domain-addressed-p domain) :key-function (metadata-domain-key-function domain)))))) storage)
(defun %bind-construction-storage (storage context)
  (multiple-value-bind (handle present-p physical-bytes entry-capacity auxiliary-bytes) (construction-resource context storage)
    (unless (and present-p (%storage-handle-valid-p storage handle))
      (error 'metadata-capacity-error :metadata storage :fact :invalid-resource-handle))
    (unless (and (integerp entry-capacity) (>= entry-capacity (storage-capacity storage)) (integerp physical-bytes) (>= physical-bytes (+ (%storage-bytes storage) 16)) (integerp auxiliary-bytes) (>= auxiliary-bytes 16)) (error 'metadata-capacity-error :metadata storage :fact :insufficient-resource-capacity))
    (setf (metadata-resource-handle storage) handle
          (storage-vector storage) handle
          (storage-token storage) handle)
    (%provision-storage storage)))
(defmethod initialize-component ((storage metadata-storage) context)
  (call-next-method)
  (unless context (error 'metadata-capacity-error :metadata storage :fact :construction-resource-context-required))
  (%resolve-placement-domain storage context)
  (if (%storage-requires-resource-p storage)
      (%bind-construction-storage storage context)
      (%provision-storage storage))
  (%initialize-storage storage)
  (setf (metadata-generation storage) 0 (metadata-initialized-p storage) t) nil)

(defmethod deactivate-component ((storage metadata-storage) context)
  (declare (ignore context))
  ;; Dependencies deactivate before their resource release. No later operation
  ;; may borrow the old handle, including after failed private construction.
  (setf (metadata-initialized-p storage) nil)
  (values))

(defmethod deactivate-component :after ((storage side-metadata-storage) context)
  (declare (ignore context))
  (setf (metadata-resource-handle storage) nil
        (storage-vector storage) nil
        (storage-token storage) nil)
  (values))

(defun %validate-field-description (storage)
  (when (and (storage-model storage) (storage-field storage))
    (let ((model (storage-model storage))
          (field (storage-field storage))
          (key (make-instance '%metadata-admission-key)))
      (%require-metadata-primary storage 'field-read (list model field key))
      (%require-metadata-primary storage 'field-write (list model field key nil))
      (%require-metadata-primary storage 'field-cas (list model field key nil nil))
      (%require-metadata-primary storage 'field-cell-identity (list model field key)))
    (multiple-value-bind (identity width legal operations orders object-kinds overlaps copy-behavior checkpoint)
        (describe-metadata-field-offer (storage-model storage) (storage-field storage))
      (declare (ignore object-kinds overlaps))
      (unless (and identity (= width 1) (listp legal) (member 0 legal :test #'eql) (member 1 legal :test #'eql) (listp operations) (member :read operations) (member :write operations) (member :cas operations) (listp orders) (intersection orders '(:relaxed :acquire :release :acq-rel :sequential)) copy-behavior checkpoint)
        (error 'metadata-invalid :metadata storage :fact :invalid-offered-field))))
  storage)

(defun %validate-logical-role (storage)
  (when (metadata-initialized-p storage)
    ;; These built-in stores own a finite dense domain. Check every canonical
    ;; cell; the first address is not evidence for key-dependent logical methods.
    (dotimes (index (storage-capacity storage))
      (let ((key (%canonical-key storage index)))
        (handler-case
            (let ((default (metadata-default-value storage key)))
              (unless (metadata-value-valid-p storage key default)
                (error 'metadata-invalid :metadata storage
                       :fact :default-value-rejected))
              (metadata-value-equal-p storage key default default)
              (unless (metadata-value-valid-p storage key (metadata-ref storage key))
                (error 'metadata-invalid :metadata storage :key key
                       :fact :stored-value-rejected)))
          (metadata-operation-error (condition)
            (error 'metadata-invalid :metadata storage
                   :fact (list :abstract-logical-role condition)))))))
  storage)

(defgeneric %validate-storage-representation (storage))
(defmethod %validate-storage-representation ((storage metadata-storage))
  storage)
(defmethod %validate-storage-representation ((marks epoch-marks))
  ;; The counter belongs to the owner even when its key domain is empty.
  (%checked-mark-epoch marks)
  (call-next-method))
(defmethod %validate-storage-representation ((storage offered-bit-storage))
  (unless (and (storage-model storage) (storage-field storage))
    (error 'metadata-invalid :metadata storage
           :fact :offered-field-requires-model-and-field))
  (%validate-field-description storage))
(defmethod %validate-storage-representation ((storage enumerated-offered-bit-storage))
  (%validate-enumerated-keys storage)
  (call-next-method))

(defmethod validate-component :after ((storage metadata-storage) configuration)
  (declare (ignore configuration))
  (%provision-storage storage)
  (unless (and (integerp (storage-base storage))
               (integerp (storage-limit storage))
               (integerp (storage-granularity storage))
               (<= 0 (storage-base storage) (storage-limit storage))
               (> (storage-granularity storage) 0))
    (error 'metadata-invalid :metadata storage :fact :unresolved-bounds))
  (%validate-storage-representation storage)
  (when (typep storage 'atomic-metadata)
    ;; These concrete classes do not provide atomic packed updates.  An
    ;; admitted concurrent composition must use a different storage class
    ;; with actual atomic methods rather than inheriting this implementation.
    (error 'metadata-invalid :metadata storage
           :fact :exclusive-storage-cannot-promise-atomicity))
  ;; Reject a concrete storage whose logical role has no concrete default /
  ;; validity / equality methods before publication.
  (%validate-logical-role storage)
  t)
