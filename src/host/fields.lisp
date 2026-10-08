;;;; Offered physical metadata in the serialized hosted representation.
(in-package #:clamsara)

(defstruct (host-metadata-field (:constructor %make-host-metadata-field))
  family identity bit kinds)

(defmethod initialize-instance :after ((model host-object-model) &key)
  (unless (host-model-metadata-fields model)
    (setf (host-model-metadata-fields model)
          (list (%make-host-metadata-field
                 :family (host-model-metadata-family model)
                 :identity :host-mark :bit 0 :kinds :all)))))

(defun %host-field (model field)
  (unless (and (typep field 'host-metadata-field)
               (eq (host-model-metadata-family model)
                   (host-metadata-field-family field))
               (member field (host-model-metadata-fields model) :test #'eq))
    (error "Foreign hosted metadata field"))
  field)

(defun %host-field-kind-covered-p (field index)
  (or (eq :all (host-metadata-field-kinds field))
      (member index (host-metadata-field-kinds field) :test #'eql)))

(defun %host-field-covers-catalogue-p (model field)
  (loop for index below (host-model-kind-count model)
        always (%host-field-kind-covered-p field index)))

(defmethod make-metadata-field-offer :before
    ((model host-bound-object-model) identity width
     &key legal-values operations orders object-kinds overlaps
       copy-behavior checkpoint-preservation)
  (declare (ignore model identity width legal-values operations orders
                   object-kinds overlaps copy-behavior checkpoint-preservation))
  ;; Retirement revokes backing; it never turns a bound owner's frozen
  ;; construction catalogue back into an extensible offered model.
  (error "A bound object-model field catalogue cannot be extended"))

(defmethod make-metadata-field-offer
    ((model host-object-model) identity width
     &key legal-values operations orders object-kinds overlaps
       copy-behavior checkpoint-preservation)
  ;; Construction only. No capability is inferred from an omitted declaration.
  (unless (and (not (host-model-bound-p model)) identity (eql width 1)
               (equal legal-values '(0 1))
               (= (length operations) 3)
               (every (lambda (operation) (member operation '(:read :write :cas)))
                      operations)
               (every (lambda (operation) (member operation operations))
                      '(:read :write :cas))
               (equal orders '(:relaxed)) (null overlaps)
               (eq copy-behavior :clear) (eq checkpoint-preservation :preserve)
               (consp object-kinds)
               (every (lambda (kind)
                        (and (typep kind 'host-object-kind-description)
                             (find kind (host-model-kinds model) :test #'eq
                                   :end (host-model-kind-count model)))) object-kinds))
    (error "Unsupported hosted metadata field declaration"))
  (when (or (>= (length (host-model-metadata-fields model)) 8)
            (find identity (host-model-metadata-fields model)
                  :key #'host-metadata-field-identity :test #'eql))
    (error "Hosted metadata field capacity or identity exhausted"))
  (let ((field (%make-host-metadata-field
                :family (host-model-metadata-family model) :identity identity
                :bit (length (host-model-metadata-fields model))
                ;; Keep ordinal coverage, never mutable offered kind fields.
                :kinds (mapcar (lambda (kind)
                                 (position kind (host-model-kinds model) :test #'eq
                                           :end (host-model-kind-count model)))
                               object-kinds))))
    (unless (%host-field-covers-catalogue-p model field)
      (error "Hosted field must cover every admitted object kind"))
    (setf (host-model-metadata-fields model)
          (append (host-model-metadata-fields model) (list field)))
    field))

(defmethod offered-metadata-fields ((model host-object-model))
  (copy-list (host-model-metadata-fields model)))

(defmethod describe-metadata-field-offer ((model host-object-model) offer)
  (%host-field model offer)
  (values (host-metadata-field-identity offer) 1 (list 0 1)
          (list :read :write :cas) (list :relaxed)
          (loop for index below (host-model-kind-count model)
                for kind = (aref (host-model-kinds model) index)
                when (%host-field-kind-covered-p offer index) collect kind)
          nil :clear :preserve))

(defmethod bind-object-model :before ((model host-object-model) layout bindings)
  (declare (ignore layout bindings))
  (dolist (field (host-model-metadata-fields model))
    (unless (%host-field-covers-catalogue-p model field)
      (error "Hosted field does not cover the final object-kind catalogue"))))

(defun %host-field-cell (model field key)
  (%host-model model)
  (unless (and (host-model-layout model)
               (%simulator-layout-active-p (host-model-layout model)))
    (host-reject :released-layout))
  (%host-bound-model model)
  (%host-field model field)
  (let* ((address (if (valid-reference-p model key)
                      (reference-address model (normalize-reference model key))
                      key))
         (route (and (typep address '(integer 0 #.most-positive-fixnum))
                     (%host-route-at-address model address)))
         (index (and route (%host-descriptor-index-at-start route address))))
    (unless index (error "Hosted field key is outside the exact start-cell domain"))
    ;; Dense unoccupied cells have a real zero-initialized header byte too.
    ;; Presence remains solely the authoritative start map's decision.
    index))

(defun %host-field-value (value)
  (unless (or (eql value 0) (eql value 1))
    (error "Hosted one-bit field value must be 0 or 1"))
  value)

(defmethod field-read ((model host-object-model) field key)
  (let ((index (%host-field-cell model field key)))
    (if (logbitp (host-metadata-field-bit field)
                 (aref (host-model-header-bits model) index)) 1 0)))

(defmethod field-cell-identity ((model host-object-model) field key)
  (let ((index (%host-field-cell model field key)))
    (values (host-model-header-bits model) (host-metadata-field-bit field) index)))

(defmethod field-write ((model host-object-model) field key value)
  (%host-field-value value)
  (let* ((index (%host-field-cell model field key))
         (plane (host-model-header-bits model))
         (mask (ash 1 (host-metadata-field-bit field))))
    (setf (aref plane index)
          (if (zerop value) (logandc2 (aref plane index) mask)
              (logior (aref plane index) mask))))
  value)

(defmethod field-cas ((model host-object-model) field key old new)
  (%host-field-value old) (%host-field-value new)
  (let* ((index (%host-field-cell model field key))
         (plane (host-model-header-bits model))
         (mask (ash 1 (host-metadata-field-bit field)))
         (observed (if (logbitp (host-metadata-field-bit field) (aref plane index)) 1 0)))
    (if (eql observed old)
        (progn (setf (aref plane index)
                     (if (zerop new) (logandc2 (aref plane index) mask)
                         (logior (aref plane index) mask)))
               (values observed t))
        (values observed nil))))

;;; This binding-specific storage participates in the ordinary post-model
;;; initialization phase. Portable offered storage keeps its supplied model.
(defclass host-inline-marks (inline-marks) ())
(defun make-host-inline-marks (&key domain model field)
  (unless (typep model 'host-object-model) (error "Hosted marks need a hosted model"))
  (unless (typep domain 'metadata-domain) (error "Hosted marks need an address domain"))
  (make-instance 'host-inline-marks :domain domain :model model
                 :field (or field (first (offered-metadata-fields model)))))

(defmethod component-requires-bound-object-model-p ((marks host-inline-marks)) t)
(defmethod initialize-component :before ((marks host-inline-marks) context)
  (let ((model (configuration-object-model (construction-configuration context))))
    (%host-field model (storage-field marks))
    (setf (slot-value marks 'model) model)))

(defmethod map-construction-auxiliary-storage :after
    ((model host-object-model) function)
  (funcall function (host-model-metadata-family model))
  (funcall function (symbol-name (host-model-metadata-family model)))
  (%map-construction-cons-storage (host-model-metadata-fields model) function)
  (dolist (field (host-model-metadata-fields model))
    (funcall function field)
    (unless (eq :all (host-metadata-field-kinds field))
      (%map-construction-cons-storage (host-metadata-field-kinds field) function))))
