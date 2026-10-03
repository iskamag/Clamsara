;;;; Metadata role and physical-storage protocols.
;;;; This file depends only on the construction protocols and
;;;; the client metadata protocol.  It intentionally does not use the
;;;; legacy src/core/metadata implementation.

(in-package #:clamsara)

;;; -------------------------------------------------------------------------
;;; Conditions and immutable domain geometry.

(define-condition metadata-error (error)
  ((metadata :initarg :metadata :initform nil :reader metadata-error-metadata)
   (key :initarg :key :initform nil :reader metadata-error-key)
   (fact :initarg :fact :initform nil :reader metadata-error-fact))
  (:report (lambda (condition stream)
             (format stream "~A~@[ at key ~S~]: ~S"
                     (type-of condition) (metadata-error-key condition)
                     (metadata-error-fact condition)))))

(define-condition metadata-invalid (metadata-error) ())
(define-condition metadata-key-error (metadata-error) ())
(define-condition metadata-capacity-error (metadata-error) ())
(define-condition metadata-operation-error (metadata-error) ())
(define-condition metadata-alias-error (metadata-error) ())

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
;;; Logical role protocols.  Role classes are behavioral protocols, not
;;; constructor flags.  Storage classes below supply all physical methods.

(defclass metadata (component)
  ((domain :initarg :domain :reader metadata-domain)
   (initialized-p :initform nil :accessor metadata-initialized-p)
   (generation :initform 0 :accessor metadata-generation)
   (traversal-active-p :initform nil :accessor metadata-traversal-active-p)
   (resource-handle :initform nil :accessor metadata-resource-handle)))

(defclass bit-metadata (metadata) ())
(defclass range-metadata (metadata) ())
(defclass transferable-metadata (metadata) ())
(defclass atomic-metadata (metadata) ())

(defmethod map-construction-auxiliary-storage ((owner metadata) function)
  (call-next-method)
  ;; The immutable domain header is retained by every metadata component.
  ;; Resource handles and their backing are registered through component
  ;; resources and are intentionally not repeated here.
  (funcall function (metadata-domain owner))
  (values))

(defgeneric metadata-bounds (metadata))
(defgeneric metadata-default-value (metadata key))
(defgeneric metadata-value-valid-p (metadata key value))
(defgeneric metadata-value-equal-p (metadata key left right))
(defgeneric metadata-ref (metadata key))
(defgeneric metadata-set (metadata key value))
(defgeneric metadata-cas (metadata key old new))
(defgeneric metadata-reset (metadata key))
(defgeneric metadata-set-bit (metadata key))
(defgeneric metadata-clear-bit (metadata key))
(defgeneric metadata-reset-range (metadata range))
(defgeneric metadata-fold (metadata range function initial-value))
(defgeneric metadata-map-present (metadata range function))
(defgeneric metadata-project (source destination reducer))
(defgeneric metadata-transfer
    (source source-key destination destination-key)
  (:argument-precedence-order destination destination-key source source-key))

;;; Abstract methods signal rather than pretending a protocol is implemented.
(defmethod metadata-bounds ((m metadata))
  (declare (ignore m))
  (error 'metadata-operation-error :fact :metadata-bounds))
(defmethod metadata-default-value ((m metadata) key)
  (error 'metadata-operation-error :metadata m :key key
         :fact :metadata-default-value))
(defmethod metadata-value-valid-p ((m metadata) key value)
  (declare (ignore value))
  (error 'metadata-operation-error :metadata m :key key
         :fact :metadata-value-valid-p))
(defmethod metadata-value-equal-p ((m metadata) key left right)
  (declare (ignore left right))
  (error 'metadata-operation-error :metadata m :key key
         :fact :metadata-value-equal-p))
(defmethod metadata-ref ((m metadata) key)
  (error 'metadata-operation-error :metadata m :key key :fact :metadata-ref))
(defmethod metadata-set ((m metadata) key value)
  (declare (ignore value))
  (error 'metadata-operation-error :metadata m :key key :fact :metadata-set))
(defmethod metadata-cas ((m metadata) key old new)
  (declare (ignore old new))
  (error 'metadata-operation-error :metadata m :key key :fact :metadata-cas))
(defmethod metadata-reset ((m metadata) key)
  (error 'metadata-operation-error :metadata m :key key :fact :metadata-reset))
(defmethod metadata-set-bit ((m bit-metadata) key)
  (let ((old (metadata-ref m key))) (metadata-set m key 1) old))
(defmethod metadata-clear-bit ((m bit-metadata) key)
  (let ((old (metadata-ref m key))) (metadata-set m key 0) old))
(defmethod metadata-project ((source range-metadata) destination reducer)
  (declare (ignore destination reducer))
  (error 'metadata-operation-error :metadata source :fact :metadata-project))
(defmethod metadata-transfer
    ((source transferable-metadata) source-key
     (destination transferable-metadata) destination-key)
  (declare (ignore source source-key destination destination-key))
  (error 'metadata-operation-error :fact :metadata-transfer))

;;; Mark role: the logical meaning lives here and is independent of storage.
(defclass mark-map (bit-metadata transferable-metadata) ())
(defmethod metadata-default-value ((marks mark-map) key)
  (declare (ignore marks key)) 0)
(defmethod metadata-value-valid-p ((marks mark-map) key value)
  (declare (ignore marks key))
  (or (eql value 0) (eql value 1)))
(defmethod metadata-value-equal-p ((marks mark-map) key left right)
  (declare (ignore marks key))
  (eql left right))
(defmethod metadata-reset ((marks mark-map) key)
  (metadata-set marks key 0))
(defmethod metadata-transfer
    ((source mark-map) source-key (destination mark-map) destination-key)
  (metadata-set destination destination-key
                (metadata-ref source source-key))
  destination)

;;; Logical mark epoch.  A cycle prepares a fresh epoch, marks cells, and
;;; retires the epoch afterwards.  Physical bit maps implement retirement by
;;; clearing; epoch maps instead store the marking epoch per cell, so retirement
;;; is a bounded counter advance and stale bits remain physically set but
;;; inactive (collectors.tex: "mark bits may remain physically set if logical
;;; epoch retirement makes them inactive").
(defgeneric marks-retire (marks))
(defgeneric marks-active-p (marks key))

(defmethod marks-retire ((marks mark-map))
  ;; Bit-map retirement is its fresh epoch: clear the whole range.
  (metadata-reset-range marks (%full-range marks))
  marks)

(defmethod marks-active-p ((marks mark-map) key)
  (eql 1 (metadata-ref marks key)))

;;; Additional logical roles used by moving spaces.
(defclass object-start-map (mark-map) ())
(defclass forwarding-metadata (range-metadata transferable-metadata) ())
(defmethod metadata-default-value ((m forwarding-metadata) key) (declare (ignore m key)) nil)
(defmethod metadata-value-valid-p ((m forwarding-metadata) key value) (declare (ignore m key value)) t)
(defmethod metadata-value-equal-p ((m forwarding-metadata) key left right) (declare (ignore m key)) (eql left right))
(defmethod metadata-reset ((m forwarding-metadata) key) (metadata-set m key nil))
(defmethod metadata-transfer ((source forwarding-metadata) source-key (destination forwarding-metadata) destination-key)
  (metadata-set destination destination-key (metadata-ref source source-key)) destination)

;;; -------------------------------------------------------------------------
;;; Storage support.

(defclass metadata-storage (metadata)
  ((base :initarg :base :initform nil :reader storage-base)
   (limit :initarg :limit :initform nil :reader storage-limit)
   (granularity :initarg :granularity :initform nil :reader storage-granularity)
   (storage-vector :initarg :vector :initform nil :accessor storage-vector)
   (capacity :initform 0 :accessor storage-capacity)
   (full-range :initform nil :accessor storage-full-range)
   (storage-token :initform nil :accessor storage-token)
   (enumerator :initarg :enumerator :initform nil :reader storage-enumerator)
   (keys :initarg :keys :initform nil :reader storage-keys)
   (model :initarg :model :initform nil :reader storage-model)
   (field :initarg :field :initform nil :reader storage-field)))

(defclass packed-bit-storage (metadata-storage range-metadata) ())
(defclass ordinal-bit-storage (packed-bit-storage) ())
(defclass scalar-bit-storage (metadata-storage range-metadata) ())
(defclass offered-bit-storage (metadata-storage) ())
(defclass enumerated-offered-bit-storage (offered-bit-storage range-metadata) ())

(defmethod map-construction-auxiliary-storage :after
    ((storage metadata-storage) function)
  (when (storage-enumerator storage) (funcall function (storage-enumerator storage)))
  (%map-construction-cons-storage (storage-keys storage) function)
  (when (storage-full-range storage) (funcall function (storage-full-range storage))))
(defclass side-marks (mark-map packed-bit-storage) ())
(defclass ordinal-side-marks (mark-map ordinal-bit-storage) ())
(defclass scalar-side-marks (mark-map scalar-bit-storage) ())

;;; Epoch-backed marks: an ordinal integer plane whose value is the epoch that
;;; marked the cell, zero when never marked.  Retirement is a bounded counter
;;; advance rather than a whole-range clear, so stale bit values remain
;;; physically present and inactive.
(defclass epoch-marks (mark-map scalar-bit-storage)
  ((epoch :initform 1 :accessor %marks-epoch)))

(defmethod metadata-default-value ((marks epoch-marks) key)
  (declare (ignore marks key)) 0)
(defmethod metadata-value-valid-p ((marks epoch-marks) key value)
  (declare (ignore marks key))
  (and (integerp value) (<= 0 value)))
(defmethod metadata-value-equal-p ((marks epoch-marks) key left right)
  (declare (ignore marks key))
  (eql left right))
(defmethod metadata-reset ((marks epoch-marks) key)
  (metadata-set marks key 0))
(defmethod metadata-set-bit ((marks epoch-marks) key)
  ;; Mark for the current epoch, not the scalar 1.
  (let ((old (metadata-ref marks key)))
    (metadata-set marks key (%marks-epoch marks))
    old))

(defmethod marks-retire ((marks epoch-marks))
  (when (>= (%marks-epoch marks) most-positive-fixnum)
    (error 'metadata-capacity-error :metadata marks :fact :epoch-exhausted))
  (incf (%marks-epoch marks))
  marks)

(defmethod marks-active-p ((marks epoch-marks) key)
  (let ((stored (metadata-ref marks key)))
    (and (integerp stored) (plusp stored)
         (= stored (%marks-epoch marks)))))

(defun make-epoch-marks (&rest initargs)
  (apply #'make-instance 'epoch-marks initargs))
(defclass inline-marks (mark-map enumerated-offered-bit-storage) ())
(defclass scalar-inline-marks (mark-map offered-bit-storage) ())
(defclass side-forwarding (forwarding-metadata metadata-storage) ())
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

(defun %provision-storage (storage)
  (unless (%install-geometry storage) (setf (storage-capacity storage) 0) (return-from %provision-storage storage))
  (let ((n (%storage-cell-count storage)))
    (setf (storage-capacity storage) n)
    ;; Geometry can resolve during construction. Runtime keeps this one owned
    ;; half-open range rather than allocating a new pair at every mark epoch.
    (unless (and (storage-full-range storage)
                 (= (car (storage-full-range storage)) (storage-base storage))
                 (= (cdr (storage-full-range storage)) (storage-limit storage)))
      (setf (storage-full-range storage)
            (cons (storage-base storage) (storage-limit storage))))
    (when (and (%storage-requires-resource-p storage) (storage-vector storage)
               (or (not (arrayp (storage-vector storage))) (< (array-total-size (storage-vector storage)) n)))
      (error 'metadata-capacity-error :metadata storage :fact :insufficient-resource-handle))
    (unless (storage-token storage) (setf (storage-token storage) (or (storage-vector storage) storage)))
    storage))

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

(defun %check-range (storage range)
  (unless (and (consp range) (integerp (car range))
               (integerp (cdr range)))
    (error 'metadata-key-error :metadata storage :key range
           :fact :invalid-range))
  (let ((start (car range)) (end (cdr range))
        (base (storage-base storage)) (limit (storage-limit storage))
        (g (storage-granularity storage)))
    (unless (and (<= base start end limit)
                 (or (= start limit) (= (mod (- start base) g) 0))
                 (or (= end limit) (= (mod (- end base) g) 0)))
      (error 'metadata-key-error :metadata storage :key range
             :fact (list :range-boundary base limit g)))
    (values start end (if (= start end) 0
                          (ceiling (- end start) g)))))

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
    (setf (sbit (storage-vector storage) i) value)
    (%bump-generation storage)
    value))
(defmethod metadata-cas ((storage packed-bit-storage) key old new)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key new)
  (let* ((i (%storage-cell-index storage key))
         (observed (sbit (storage-vector storage) i)))
    (if (metadata-value-equal-p storage key observed old)
        (progn (setf (sbit (storage-vector storage) i) new)
               (%bump-generation storage)
               (values observed t))
        (values observed nil))))

;;; Scalar (one array element per cell) storages.  SCALAR-BIT-STORAGE,
;;; SIDE-FORWARDING and the other forwarding storages share this element-wise
;;; implementation; only the logical role methods differ.
(defun %scalar-ref (storage key)
  (%ensure-initialized storage)
  (aref (storage-vector storage) (%storage-cell-index storage key)))
(defun %scalar-set (storage key value)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key value)
  (setf (aref (storage-vector storage) (%storage-cell-index storage key)) value)
  (%bump-generation storage)
  value)
(defun %scalar-cas (storage key old new)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key new)
  (let* ((i (%storage-cell-index storage key))
         (observed (aref (storage-vector storage) i)))
    (if (metadata-value-equal-p storage key observed old)
        (progn (setf (aref (storage-vector storage) i) new)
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
  (let ((result (%field-write storage (%offered-key storage key) value)))
    (unless (eql result value)
      (error 'metadata-operation-error :metadata storage :key key
             :fact (list :field-write-result result value)))
    (%bump-generation storage)
    value))
(defmethod metadata-cas ((storage offered-bit-storage) key old new)
  (%ensure-initialized storage) (%ensure-writable storage)
  (%ensure-logical-value storage key new)
  (multiple-value-bind (observed success)
      (%field-cas storage (%offered-key storage key) old new)
    (unless (%valid-offered-value-p storage observed)
      (error 'metadata-operation-error :metadata storage :key key
             :fact (list :offered-cas-value-not-bit observed)))
    (when success (%bump-generation storage))
    (values observed (and success t))))

;;; Enumerated offered storage supplies range semantics only when it has an
;;; explicit bounded enumerator.  Dense address geometry is the built-in
;;; enumerator; a custom function receives (start end) and returns canonical
;;; keys in ascending order.
(defun %offered-keys (storage)
  (let ((keys (storage-keys storage))
        (enum (storage-enumerator storage)))
    (cond
      (keys (copy-list keys))
      (enum (let ((result (funcall enum (storage-base storage)
                                   (storage-limit storage))))
              (unless (listp result)
                (error 'metadata-invalid :metadata storage
                       :fact :enumerator-not-proper-list))
              (copy-list result)))
      (t (loop for i below (storage-capacity storage)
               collect (%canonical-key storage i))))))

(defun %validate-enumerated-keys (storage)
  (unless (or (storage-enumerator storage) (storage-keys storage))
    (error 'metadata-invalid :metadata storage :fact :enumerator-required-for-range))
  (let ((keys (%offered-keys storage)) (seen (make-hash-table :test #'eql)) (previous nil))
    (dolist (key keys)
      (let ((index (%storage-cell-index storage key)))
        (unless (= key (%canonical-key storage index)) (error 'metadata-invalid :metadata storage :fact :noncanonical-enumerator-key))
        (when (and previous (<= key previous)) (error 'metadata-invalid :metadata storage :fact :enumerator-not-ascending))
        (setf previous key))
      (when (gethash key seen)
        (error 'metadata-invalid :metadata storage
               :fact (list :duplicate-enumerator-key key)))
      (setf (gethash key seen) t))
    (unless (= (length keys) (storage-capacity storage))
      (error 'metadata-invalid :metadata storage
             :fact (list :enumerator-coverage (length keys)
                         (storage-capacity storage))))
    keys))

;;; -------------------------------------------------------------------------
;;; Range implementation and callback guards.

(defun %assert-unchanged (m generation)
  (unless (= generation (metadata-generation m))
    (error 'metadata-operation-error :metadata m
           :fact :callback-mutated-metadata)))

(defun %reset-cell (m key)
  (metadata-reset m key))

(defmethod metadata-reset-range ((m range-metadata) range)
  (%ensure-initialized m)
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

(defmethod metadata-fold ((m range-metadata) range function initial-value)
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

(defmethod metadata-map-present ((m range-metadata) range function)
  (%ensure-initialized m)
  (unless (functionp function) (error 'metadata-invalid :metadata m :fact :map-function))
  (let ((generation (metadata-generation m)))
    (%begin-traversal m)
    (unwind-protect
         (progn
           (%do-range-cells (index key m range)
             (declare (ignorable index key))
             (let ((value (metadata-ref m key)))
               (unless (metadata-value-equal-p m key value (metadata-default-value m key))
                 (funcall function key value)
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
  (or (eq (storage-token left) (storage-token right))
      (and (typep left 'offered-bit-storage) (typep right 'offered-bit-storage)
           (eq (storage-model left) (storage-model right)) (eq (storage-field left) (storage-field right)))))

(defmethod metadata-project ((source range-metadata)
                             (destination range-metadata) reducer)
  (%ensure-initialized source)
  (%ensure-initialized destination)
  (unless (functionp reducer)
    (error 'metadata-invalid :metadata source :fact :projection-reducer))
  (when (%storage-alias-p source destination)
    (error 'metadata-alias-error :metadata source :fact :projection-alias))
  (unless (%dense-domain-compatible-p source destination)
    (error 'metadata-key-error :metadata source :fact :incompatible-projection-domain))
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

(defun %transfer-key-check (m key)
  (%ensure-initialized m)
  (%storage-cell-index m key)
  key)

(defmethod metadata-transfer :around
    ((source transferable-metadata) source-key
     (destination transferable-metadata) destination-key)
  (%transfer-key-check source source-key)
  (%transfer-key-check destination destination-key)
  (unless (or (and (typep source 'mark-map) (typep destination 'mark-map))
              (and (typep source 'forwarding-metadata) (typep destination 'forwarding-metadata)))
    (error 'metadata-operation-error :metadata source :fact :incompatible-transfer-role))
  (when (and (%storage-alias-p source destination)
             (= (%storage-cell-index source source-key)
                (%storage-cell-index destination destination-key)))
    (error 'metadata-alias-error :metadata source :fact :same-transfer-cell))
  ;; A transfer is a bounded pair operation.  The primary method may only
  ;; mutate the destination; source retention/retirement belongs to its owner.
  (call-next-method))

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

(defmethod %storage-bytes ((storage packed-bit-storage))
  (ceiling (storage-capacity storage) 8))
(defmethod %storage-representation ((storage packed-bit-storage)) :packed-bit-vector)
(defmethod %storage-handle-valid-p ((storage packed-bit-storage) handle)
  (typep handle 'simple-bit-vector))
(defmethod %initialize-storage ((storage packed-bit-storage))
  (fill (storage-vector storage) 0))

(defmethod %storage-bytes ((storage scalar-bit-storage))
  (* (storage-capacity storage) 8))
(defmethod %storage-representation ((storage scalar-bit-storage)) :scalar-bit-vector)
(defmethod %storage-handle-valid-p ((storage scalar-bit-storage) handle)
  (typep handle 'simple-vector))
(defmethod %initialize-storage ((storage scalar-bit-storage))
  (fill (storage-vector storage) 0))

(defmethod %storage-bytes ((storage side-forwarding))
  (* (storage-capacity storage) 8))
(defmethod %storage-representation ((storage side-forwarding)) :forwarding-vector)
(defmethod %storage-handle-valid-p ((storage side-forwarding) handle)
  (typep handle 'simple-vector))
(defmethod %initialize-storage ((storage side-forwarding))
  (fill (storage-vector storage) nil))

(defmethod %storage-bytes ((storage offered-bit-storage))
  (declare (ignore storage)) 0)
(defmethod %initialize-storage ((storage offered-bit-storage))
  (dotimes (i (storage-capacity storage))
    (%field-write storage (%canonical-key storage i) 0)))
(defmethod %initialize-storage ((storage enumerated-offered-bit-storage))
  (dolist (key (%offered-keys storage)) (%field-write storage key 0)))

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
  (setf (metadata-initialized-p storage) nil
        (metadata-resource-handle storage) nil
        (storage-vector storage) nil
        (storage-token storage) nil)
  (values))

(defun %validate-field-description (storage)
  (when (and (storage-model storage) (storage-field storage))
    (multiple-value-bind (identity width legal operations orders object-kinds overlaps copy-behavior checkpoint)
        (describe-metadata-field-offer (storage-model storage) (storage-field storage))
      (declare (ignore object-kinds overlaps))
      (unless (and identity (= width 1) (listp legal) (member 0 legal :test #'eql) (member 1 legal :test #'eql) (listp operations) (member :read operations) (member :write operations) (member :cas operations) (listp orders) (intersection orders '(:relaxed :acquire :release :acq-rel :sequential)) copy-behavior checkpoint)
        (error 'metadata-invalid :metadata storage :fact :invalid-offered-field))))
  storage)

(defun %validate-logical-role (storage)
  (when (and (metadata-initialized-p storage)
             (plusp (storage-capacity storage)))
    (let ((key (%canonical-key storage 0)))
      (handler-case
          (let ((default (metadata-default-value storage key)))
            (unless (metadata-value-valid-p storage key default)
              (error 'metadata-invalid :metadata storage
                     :fact :default-value-rejected))
            (metadata-value-equal-p storage key default default))
        (metadata-operation-error (condition)
          (error 'metadata-invalid :metadata storage
                 :fact (list :abstract-logical-role condition))))))
  storage)

(defmethod validate-component :after ((storage metadata-storage) configuration)
  (declare (ignore configuration))
  (%provision-storage storage)
  (unless (and (integerp (storage-base storage))
               (integerp (storage-limit storage))
               (integerp (storage-granularity storage))
               (<= 0 (storage-base storage) (storage-limit storage))
               (> (storage-granularity storage) 0))
    (error 'metadata-invalid :metadata storage :fact :unresolved-bounds))
  (when (typep storage 'enumerated-offered-bit-storage)
    (%validate-enumerated-keys storage))
  (when (typep storage 'offered-bit-storage)
    (%validate-field-description storage)
    (unless (and (storage-model storage) (storage-field storage))
      (error 'metadata-invalid :metadata storage
             :fact :offered-field-requires-model-and-field)))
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

(defmethod validate-component :after ((m metadata) configuration)
  (declare (ignore configuration))
  ;; Protocol validators reject abstract-only components.  Storage classes
  ;; above establish concrete whole-domain coverage; this role check catches
  ;; an accidental bare role instance before publication.
  (when (and (not (typep m 'metadata-storage))
             (or (typep m 'bit-metadata)
                 (typep m 'range-metadata)
                 (typep m 'transferable-metadata)
                 (typep m 'atomic-metadata)))
    (error 'metadata-invalid :metadata m :fact :role-without-storage))
  t)
