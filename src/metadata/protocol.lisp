;;;; Behavioral metadata roles, independent of concrete storage.

(in-package #:clamsara)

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

;;; -------------------------------------------------------------------------
;;; Logical role protocols.  Role classes are behavioral protocols, not
;;; constructor flags. Concrete providers supply the physical methods.

(defclass metadata (component) ())

(defclass bit-metadata (metadata) ())
(defclass range-metadata (metadata) ())
(defclass transferable-metadata (metadata) ())
(defclass atomic-metadata (metadata) ())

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
(defmethod metadata-reset-range ((m range-metadata) range)
  (declare (ignore range))
  (error 'metadata-operation-error :metadata m :fact :metadata-reset-range))
(defmethod metadata-fold ((m range-metadata) range function initial-value)
  (declare (ignore range function initial-value))
  (error 'metadata-operation-error :metadata m :fact :metadata-fold))
(defmethod metadata-map-present ((m range-metadata) range function)
  (declare (ignore range function))
  (error 'metadata-operation-error :metadata m :fact :metadata-map-present))
(defmethod metadata-project ((source range-metadata) destination reducer)
  (declare (ignore destination reducer))
  (error 'metadata-operation-error :metadata source :fact :metadata-project))
(defmethod metadata-transfer
    ((source transferable-metadata) source-key
     (destination transferable-metadata) destination-key)
  (declare (ignore source source-key destination destination-key))
  (error 'metadata-operation-error :fact :metadata-transfer))
(defmethod metadata-cell-identity ((m metadata) key)
  (error 'metadata-operation-error :metadata m :key key
         :fact :metadata-cell-identity))

(defmethod metadata-transfer :around
    ((source transferable-metadata) source-key
     (destination transferable-metadata) destination-key)
  ;; Each provider owns key, lifetime and cell geometry. No storage class or
  ;; address domain is inferred from its logical role.
  (multiple-value-bind (source-backing source-plane source-cell)
      (metadata-cell-identity source source-key)
    (multiple-value-bind (destination-backing destination-plane destination-cell)
        (metadata-cell-identity destination destination-key)
      (unless (and source-backing destination-backing)
        (error 'metadata-operation-error :fact :missing-cell-identity))
      (when (and (eq source-backing destination-backing)
                 (eql source-plane destination-plane)
                 (eql source-cell destination-cell))
        (error 'metadata-alias-error :metadata source :fact :same-transfer-cell))
      ;; A concrete primary method admits this logical pair. The abstract
      ;; fallback rejects unsupported pairs without changing either cell.
      (call-next-method))))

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
  ;; Copy logical liveness, leaving each provider to encode its own epoch.
  ;; A stale physical source mark must not become a live destination mark.
  (if (marks-active-p source source-key)
      (metadata-set-bit destination destination-key)
      (metadata-reset destination destination-key))
  destination)

;;; Logical mark epoch.  A cycle prepares a fresh epoch, marks cells, and
;;; retires the epoch afterwards.  Physical bit maps implement retirement by
;;; clearing; epoch maps instead store the marking epoch per cell, so retirement
;;; is a bounded counter advance and stale bits remain physically set but
;;; inactive (collectors.tex: "mark bits may remain physically set if logical
;;; epoch retirement makes them inactive").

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

;;; Admission is cold. Applicable method discovery is standard Common Lisp;
;;; execution and target supervisors do not use this reflective check.
(defclass %metadata-admission-key () ())

(defun %metadata-concrete-primary-p (name arguments &optional abstract-specializers)
  (let* ((generic (fdefinition name))
         (abstract (when abstract-specializers
                     (find-method generic nil
                                  (mapcar #'find-class abstract-specializers))))
         (primary (find-if (lambda (method) (null (method-qualifiers method)))
                           (compute-applicable-methods generic arguments))))
    (and primary (not (eq primary abstract)))))

(defun %require-metadata-primary (metadata name arguments &optional abstract-specializers)
  (unless (%metadata-concrete-primary-p name arguments abstract-specializers)
    (error 'metadata-invalid :metadata metadata
           :fact (list :abstract-operation name))))

(defun %require-metadata-provider-validation (metadata configuration)
  ;; Protocol promises are structural checks. Capacity, lifetime and complete
  ;; key/context coverage require an actual concrete provider validator.
  (let ((protocol-methods
          (list (find-method #'validate-component nil (list (find-class 'component) (find-class 't)))
                (find-method #'validate-component '(:after) (list (find-class 'metadata) (find-class 't)))
                (find-method #'validate-component '(:after) (list (find-class 'range-metadata) (find-class 't)))
                (find-method #'validate-component '(:after) (list (find-class 'transferable-metadata) (find-class 't))))))
    (unless (find-if (lambda (method) (not (member method protocol-methods :test #'eq)))
                     (compute-applicable-methods #'validate-component
                                                 (list metadata configuration)))
      (error 'metadata-invalid :metadata metadata :fact :provider-validation-required))))

(defmethod validate-component :after ((m metadata) configuration)
  ;; A private, otherwise unhandled key prevents a method specialized only on
  ;; a sample symbol or address from satisfying this structural check. The
  ;; concrete provider must still validate its entire domain and contexts.
  (let ((key (make-instance '%metadata-admission-key)))
    (dolist (name '(metadata-default-value metadata-ref metadata-reset))
      (%require-metadata-primary m name (list m key) '(metadata t)))
    (%require-metadata-primary m 'metadata-value-valid-p
                               (list m key nil) '(metadata t t))
    (%require-metadata-primary m 'metadata-value-equal-p
                               (list m key nil nil) '(metadata t t t))
    (%require-metadata-primary m 'metadata-set (list m key nil) '(metadata t t))
    (%require-metadata-primary m 'metadata-cas
                               (list m key nil nil) '(metadata t t t)))
  (%require-metadata-provider-validation m configuration)
  (values))

(defmethod validate-component :after ((m range-metadata) configuration)
  (declare (ignore configuration))
  (let ((range (make-instance '%metadata-admission-key)))
    (%require-metadata-primary m 'metadata-reset-range
                               (list m range) '(range-metadata t))
    (%require-metadata-primary m 'metadata-fold
                               (list m range #'values nil) '(range-metadata t t t))
    (%require-metadata-primary m 'metadata-map-present
                               (list m range #'values) '(range-metadata t t)))
  ;; Projection is binary: the consumer validates its actual source and
  ;; destination. Requiring a self-pair would reject directed implementations.
  (values))

(defmethod validate-component :after ((m transferable-metadata) configuration)
  (declare (ignore configuration))
  (let ((key (make-instance '%metadata-admission-key)))
    (%require-metadata-primary m 'metadata-cell-identity
                               (list m key) '(metadata t)))
  ;; The mover's validator admits the actual pair and concrete primary method.
  (values))
