(in-package #:clamsara)

;;; v20 family composition with CLOS, MOP, multiple inheritance and method
;;; combinations. Axis choices are classes composed into a family class. No
;;; runtime family, axis, or builder registry exists.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *axis-order*
    '(:structure :metadata :reclamation :moving :barriers :scope :concurrency))

  (defun axis-category-class (axis)
    (ecase axis
      (:structure 'structure-axis)
      (:metadata 'metadata-axis)
      (:reclamation 'reclamation-axis)
      (:moving 'moving-axis)
      (:barriers 'barrier-axis)
      (:scope 'scope-axis)
      (:concurrency 'concurrency-axis)))

  (defun axis-choice-class-name (axis value)
    (intern (format nil "~A-~A" (symbol-name axis) (symbol-name value))
            '#:clamsara))

  (defun family-class-name (name)
    (intern (format nil "~A-FAMILY" (symbol-name name)) '#:clamsara))

  (defun axis-choice-mixins (axis value)
    (if (listp value)
        (mapcar (lambda (item) (axis-choice-class-name axis item)) value)
        (list (axis-choice-class-name axis value)))))

(defclass family-plan () ()
  (:documentation "Base class for cold collector-family declarations."))

(defclass structure-axis () ())
(defclass metadata-axis () ())
(defclass reclamation-axis () ())
(defclass moving-axis () ())
(defclass barrier-axis () ())
(defclass scope-axis () ())
(defclass concurrency-axis () ())

(defclass family-class (closer-mop:standard-class)
  ((singleton :initform nil :accessor family-class-singleton))
  (:documentation "Metaclass that admits a composed family class at cold time."))

(defmethod closer-mop:validate-superclass ((class family-class)
                                            (super closer-mop:standard-class))
  t)

(defgeneric axis-choice-list (declaration axis-name)
  (:method-combination append)
  (:documentation "Append all declared choices for AXIS-NAME."))

(defmethod axis-choice-list append ((declaration family-plan) axis-name)
  (declare (ignore declaration axis-name))
  nil)

(defgeneric family-requirements (declaration)
  (:method-combination append)
  (:documentation "Append capability requirements from all axis mixins."))

(defmethod family-requirements append ((declaration family-plan)) nil)

(defgeneric family-constraint-p (declaration)
  (:method-combination and)
  (:documentation "Conjoin all jointly constrained family rules."))

(defmethod family-constraint-p and ((declaration family-plan)) t)

(defmacro defaxis-choice (axis value)
  (let ((category (axis-category-class axis))
        (class (axis-choice-class-name axis value)))
    `(progn
       (defclass ,class (,category) ())
       (defmethod axis-choice-list append ((declaration ,class)
                                            (axis-name (eql ,axis)))
         (declare (ignore declaration axis-name))
         (list ',value)))))

(defmacro defaxis-requirements (axis value requirements)
  `(defmethod family-requirements append
       ((declaration ,(axis-choice-class-name axis value)))
     (declare (ignore declaration))
     ',requirements))

(defaxis-choice :structure :contiguous)
(defaxis-choice :structure :free-list)
(defaxis-choice :structure :mark-region)
(defaxis-choice :structure :sliding)
(defaxis-choice :structure :superblock)
(defaxis-choice :structure :regions)

(defaxis-choice :metadata :side)
(defaxis-choice :metadata :in-header)
(defaxis-choice :metadata :in-pointer)
(defaxis-choice :metadata :off-heap-table)

(defaxis-choice :reclamation :trace)
(defaxis-choice :reclamation :rc)
(defaxis-choice :reclamation :search)

(defaxis-choice :moving :none)
(defaxis-choice :moving :stw-copy)
(defaxis-choice :moving :stw-evacuate)
(defaxis-choice :moving :sliding)
(defaxis-choice :moving :concurrent-relocate)

(defaxis-choice :barriers :card)
(defaxis-choice :barriers :satb-pre)
(defaxis-choice :barriers :incremental-update)
(defaxis-choice :barriers :publication)
(defaxis-choice :barriers :field-log)
(defaxis-choice :barriers :lvb)

(defaxis-choice :scope :global)
(defaxis-choice :scope :private)

(defaxis-choice :concurrency :stop-the-world)
(defaxis-choice :concurrency :concurrent-mark)
(defaxis-choice :concurrency :concurrent-relocate)

(defaxis-requirements :barriers :card (:write-barrier))
(defaxis-requirements :barriers :satb-pre (:write-barrier))
(defaxis-requirements :barriers :incremental-update (:write-barrier))
(defaxis-requirements :barriers :publication (:write-barrier))
(defaxis-requirements :barriers :field-log (:write-barrier))
(defaxis-requirements :barriers :lvb (:read-barrier))
(defaxis-requirements :scope :private (:scoped-stop))
(defaxis-requirements :concurrency :concurrent-relocate (:tlb-shootdown))
(defaxis-requirements :metadata :off-heap-table (:off-heap-table))

(defmethod family-requirements append ((declaration moving-concurrent-relocate))
  (declare (ignore declaration))
  '(:off-heap-forwarding :read-barrier))

(defmethod family-constraint-p and ((declaration moving-concurrent-relocate))
  (and (member :lvb (axis-choice-list declaration :barriers))
       (member :off-heap-table (axis-choice-list declaration :metadata))))

(defmethod family-constraint-p and ((declaration concurrency-concurrent-relocate))
  (and (member :lvb (axis-choice-list declaration :barriers))
       (member :off-heap-table (axis-choice-list declaration :metadata))))

(defmethod family-constraint-p and ((declaration concurrency-concurrent-mark))
  (intersection '(:satb-pre :incremental-update :field-log)
                (axis-choice-list declaration :barriers)))

(defmethod family-constraint-p and ((declaration scope-private))
  (member :publication (axis-choice-list declaration :barriers)))

(defun family-declared-p (declaration axis)
  (not (null (axis-choice-list declaration axis))))

(defgeneric family-declaration-valid-p (declaration))
(defmethod family-declaration-valid-p ((declaration family-plan))
  (and (every (lambda (axis)
                (or (eq axis :barriers)
                    (family-declared-p declaration axis)))
              *axis-order*)
       (family-constraint-p declaration)))

(defgeneric family-choice (declaration axis-name))
(defmethod family-choice ((declaration family-plan) axis-name)
  (let ((choices (axis-choice-list declaration axis-name)))
    (if (cdr choices) choices (first choices))))

(defmethod capabara:owner-of ((declaration family-plan)) :collector)
(defmethod capabara:coverage-of ((declaration family-plan))
  (family-choice declaration :scope))
(defmethod capabara:phase-of ((declaration family-plan))
  (family-choice declaration :concurrency))

(defmethod closer-mop:finalize-inheritance :after ((class family-class))
  (let ((direct (closer-mop:class-direct-superclasses class)))
    (dolist (axis *axis-order*)
      (let ((category (axis-category-class axis)))
        (unless (or (eq axis :barriers)
                    (some (lambda (super)
                            (and (symbolp (class-name super))
                                 (subtypep (class-name super) category)))
                          direct))
          (error "Family class ~S does not declare axis ~S"
                 (class-name class) axis))))))

(defmacro deffamily (name &rest axis-values)
  (let ((mixins (loop for (axis value) on axis-values by #'cddr
                      append (axis-choice-mixins axis value))))
    `(defclass ,(family-class-name name) (,@mixins family-plan) ()
       (:metaclass family-class))))

(defun find-family-declaration (name)
  (let ((class (or (find-class (family-class-name name) nil)
                   (error "Unknown collector family ~S" name))))
    (closer-mop:finalize-inheritance class)
    (or (family-class-singleton class)
        (setf (family-class-singleton class) (make-instance class)))))

(defgeneric build-family (declaration components))
(defmacro defbuilder (family builder)
  `(defmethod build-family ((declaration ,(family-class-name family)) components)
     (declare (ignore declaration))
     (funcall ',builder components)))

;;; Capability hosts and component environments remain protocol-backed.
(defclass capability-host ()
  ((capabilities :initarg :capabilities :initform nil :reader host-capabilities)))

(defun make-host-capabilities (&rest capabilities)
  (make-instance 'capability-host :capabilities capabilities))

(defmethod capabara:admitted-p ((host capability-host) requirement)
  (capabara:plist-value (host-capabilities host) requirement))

(defmethod capabara:protocol-value ((host capability-host) key &optional default)
  (capabara:plist-value (host-capabilities host) key default))

(defclass family-components ()
  ((components :initarg :components :initform nil :reader component-table)))

(defun make-family-components (&rest role-values)
  (let ((table (make-hash-table :test 'eq)))
    (loop for (role value) on role-values by #'cddr
          do (setf (gethash role table) value))
    (make-instance 'family-components :components table)))

(defgeneric component (components role))
(defmethod component ((components family-components) role)
  (let ((value (gethash role (component-table components))))
    (unless value (error "Family component ~S is required" role))
    value))

(defgeneric (setf component) (value components role))
(defmethod (setf component) (value (components family-components) role)
  (setf (gethash role (component-table components)) value))

(defun optional-component (components role &optional default)
  (or (gethash role (component-table components)) default))

(defun components-options (components)
  (or (gethash :options (component-table components)) nil))

(defmethod capabara:protocol-value ((components family-components) key &optional default)
  (capabara:plist-value (components-options components) key default))

(defun component-options (components keys)
  (let ((options (components-options components))
        (result nil))
    (dolist (key keys result)
      (when (capabara:value-present-p options key)
        (setf (getf result key) (capabara:plist-value options key))))))

(defun component-option (components key &optional default)
  (capabara:protocol-value components key default))

(defun construct-family (name components)
  (let ((declaration (find-family-declaration name)))
    (unless (family-declaration-valid-p declaration)
      (error "Family ~S is inadmissible" name))
    (build-family declaration components)))

(defun admit-family (name host &key (errorp t))
  (let ((declaration (find-family-declaration name)))
    (unless (family-declaration-valid-p declaration)
      (error "Family ~S is inadmissible" name))
    (let* ((requirements (remove-duplicates (family-requirements declaration)))
           (missing (remove-if (lambda (requirement)
                                 (capabara:admitted-p host requirement))
                               requirements)))
      (when (and errorp missing)
        (error "Family ~S needs missing host capabilities ~S" name missing))
      missing)))

(defun install-declared-write-barrier (model barrier)
  (unless (eq (model-write-barrier model) barrier)
    (cond ((typep barrier 'object-cards) (bind-object-cards model barrier))
          ((typep barrier 'write-barrier) (bind-write-barrier model barrier))
          (t (error "Declared barrier ~S is not a write barrier" barrier))))
  barrier)

(defun build-cheney (components)
  (make-cheney (component components :source)
               (component components :destination)))

(defun build-mark-sweep (components)
  (apply #'make-mark-sweep (component components :allocator)
         (component-options components '(:marks))))

(defun build-copying-generation (components)
  (let ((cards (component components :cards)))
    (install-declared-write-barrier (allocator-model (component components :mature)) cards)
    (apply #'make-full-copying-generation
           (component components :eden) (component components :survivor)
           (component components :spare) (component components :mature) cards
           (component-options components '(:pending :marking-work)))))

(defun build-sticky-mark-sweep (components)
  (let ((allocator (component components :allocator))
        (cards (component components :cards)))
    (install-declared-write-barrier (allocator-model allocator) cards)
    (apply #'make-sticky-mark-sweep allocator cards
           (component-options components '(:marks :pending)))))

(defun build-genimmix (components)
  (let* ((nursery (component components :nursery))
         (mature (component components :mature))
         (barrier (component components :barrier)))
    (install-declared-write-barrier (allocator-model nursery) barrier)
    (apply #'make-genimmix nursery mature barrier
           (component-options components
                              '(:work :mature-marks :nursery-marks :defragment)))))

(deffamily cheney
  :structure :contiguous :metadata (:in-header) :reclamation (:trace)
  :moving :stw-copy :barriers nil :scope (:global) :concurrency :stop-the-world)
(defbuilder cheney build-cheney)

(deffamily mark-sweep
  :structure :free-list :metadata (:side) :reclamation (:trace)
  :moving :none :barriers nil :scope (:global) :concurrency :stop-the-world)
(defbuilder mark-sweep build-mark-sweep)

(deffamily copying-generation
  :structure :contiguous :metadata (:side) :reclamation (:trace)
  :moving :stw-copy :barriers (:card) :scope (:global) :concurrency :stop-the-world)
(defbuilder copying-generation build-copying-generation)

(deffamily sticky-mark-sweep
  :structure :free-list :metadata (:side) :reclamation (:trace)
  :moving :none :barriers (:card) :scope (:global) :concurrency :stop-the-world)
(defbuilder sticky-mark-sweep build-sticky-mark-sweep)

(deffamily genimmix
  :structure :mark-region :metadata (:side) :reclamation (:trace :rc)
  :moving :stw-evacuate :barriers (:card) :scope (:global)
  :concurrency :stop-the-world)
(defbuilder genimmix build-genimmix)

(deffamily c4
  :structure :mark-region :metadata (:side :off-heap-table)
  :reclamation (:trace) :moving :concurrent-relocate
  :barriers (:lvb :incremental-update) :scope (:global)
  :concurrency :concurrent-relocate)
