(in-package #:clamsara)

;;; v20 family composition. Axis choices and families are CLOS classes.
;;; Multiple inheritance composes the axes; method combinations collect
;;; requirements and constraints. No registries and no keyword-to-class table.

(defclass family-plan () ()
  (:documentation "Base class for cold collector-family declarations."))

(defclass structure-axis () ())
(defclass metadata-axis () ())
(defclass reclamation-axis () ())
(defclass moving-axis () ())
(defclass barrier-axis () ())
(defclass scope-axis () ())
(defclass concurrency-axis () ())

(defmacro defaxis-choice (class category)
  `(defclass ,class (,category) ()))

(defaxis-choice structure-contiguous structure-axis)
(defaxis-choice structure-free-list structure-axis)
(defaxis-choice structure-mark-region structure-axis)
(defaxis-choice structure-sliding structure-axis)
(defaxis-choice structure-superblock structure-axis)
(defaxis-choice structure-regions structure-axis)

(defaxis-choice metadata-side metadata-axis)
(defaxis-choice metadata-in-header metadata-axis)
(defaxis-choice metadata-in-pointer metadata-axis)
(defaxis-choice metadata-off-heap-table metadata-axis)

(defaxis-choice reclamation-trace reclamation-axis)
(defaxis-choice reclamation-rc reclamation-axis)
(defaxis-choice reclamation-search reclamation-axis)

(defaxis-choice moving-none moving-axis)
(defaxis-choice moving-stw-copy moving-axis)
(defaxis-choice moving-stw-evacuate moving-axis)
(defaxis-choice moving-sliding moving-axis)
(defaxis-choice moving-concurrent-relocate moving-axis)

(defaxis-choice barriers-card barrier-axis)
(defaxis-choice barriers-satb-pre barrier-axis)
(defaxis-choice barriers-incremental-update barrier-axis)
(defaxis-choice barriers-publication barrier-axis)
(defaxis-choice barriers-field-log barrier-axis)
(defaxis-choice barriers-lvb barrier-axis)

(defaxis-choice scope-global scope-axis)
(defaxis-choice scope-private scope-axis)

(defaxis-choice concurrency-stop-the-world concurrency-axis)
(defaxis-choice concurrency-concurrent-mark concurrency-axis)
(defaxis-choice concurrency-concurrent-relocate concurrency-axis)

(defclass family-class (closer-mop:standard-class)
  ((singleton :initform nil :accessor family-class-singleton))
  (:documentation "Metaclass that admits a composed family class at cold time."))

(defmethod closer-mop:validate-superclass ((class family-class)
                                            (super closer-mop:standard-class))
  t)

(defgeneric family-requirements (declaration)
  (:method-combination append)
  (:documentation "Append capability requirements from all axis mixins."))

(defmethod family-requirements append ((declaration family-plan)) nil)

(defgeneric family-constraint-p (declaration)
  (:method-combination and)
  (:documentation "Conjoin all jointly constrained family rules."))

(defmethod family-constraint-p and ((declaration family-plan)) t)

(defmethod family-requirements append ((declaration barriers-card))
  (declare (ignore declaration)) '(:write-barrier))
(defmethod family-requirements append ((declaration barriers-satb-pre))
  (declare (ignore declaration)) '(:write-barrier))
(defmethod family-requirements append ((declaration barriers-incremental-update))
  (declare (ignore declaration)) '(:write-barrier))
(defmethod family-requirements append ((declaration barriers-publication))
  (declare (ignore declaration)) '(:write-barrier))
(defmethod family-requirements append ((declaration barriers-field-log))
  (declare (ignore declaration)) '(:write-barrier))
(defmethod family-requirements append ((declaration barriers-lvb))
  (declare (ignore declaration)) '(:read-barrier))

(defmethod family-requirements append ((declaration scope-private))
  (declare (ignore declaration)) '(:scoped-stop))

(defmethod family-requirements append ((declaration concurrency-concurrent-relocate))
  (declare (ignore declaration)) '(:tlb-shootdown))

(defmethod family-requirements append ((declaration moving-concurrent-relocate))
  (declare (ignore declaration)) '(:read-barrier))

(defmethod family-constraint-p and ((declaration moving-concurrent-relocate))
  (and (typep declaration 'concurrency-concurrent-relocate)
       (typep declaration 'barriers-lvb)
       (typep declaration 'metadata-off-heap-table)))

(defmethod family-constraint-p and ((declaration concurrency-concurrent-relocate))
  (and (typep declaration 'moving-concurrent-relocate)
       (typep declaration 'barriers-lvb)
       (typep declaration 'metadata-off-heap-table)))

(defmethod family-constraint-p and ((declaration concurrency-concurrent-mark))
  (typep declaration '(or barriers-satb-pre barriers-incremental-update
                          barriers-field-log)))

(defmethod family-constraint-p and ((declaration scope-private))
  (typep declaration 'barriers-publication))

(defun required-axis-classes ()
  '(structure-axis metadata-axis reclamation-axis moving-axis
    scope-axis concurrency-axis))

(defmethod closer-mop:finalize-inheritance :after ((class family-class))
  (let ((direct (closer-mop:class-direct-superclasses class)))
    (dolist (category (required-axis-classes))
      (unless (some (lambda (super)
                      (and (symbolp (class-name super))
                           (subtypep (class-name super) category)))
                    direct)
        (error "Family class ~S does not declare ~S" (class-name class) category)))))

(defgeneric family-declaration-valid-p (declaration))
(defmethod family-declaration-valid-p ((declaration family-plan))
  (family-constraint-p declaration))

(defmethod capabara:owner-of ((declaration family-plan)) :collector)
(defmethod capabara:coverage-of ((declaration scope-global)) :global)
(defmethod capabara:coverage-of ((declaration scope-private)) :private)
(defmethod capabara:phase-of ((declaration concurrency-stop-the-world)) :stop-the-world)
(defmethod capabara:phase-of ((declaration concurrency-concurrent-mark)) :concurrent-mark)
(defmethod capabara:phase-of ((declaration concurrency-concurrent-relocate)) :concurrent-relocate)

(defmacro deffamily (name &rest mixins)
  `(defclass ,name (,@mixins family-plan) ()
     (:metaclass family-class)))

(defun find-family-declaration (name)
  (let ((class (or (find-class name nil)
                   (error "Unknown collector family ~S" name))))
    (closer-mop:finalize-inheritance class)
    (or (family-class-singleton class)
        (setf (family-class-singleton class) (make-instance class)))))

(defgeneric build-family (declaration components))
(defmacro defbuilder (family builder)
  `(defmethod build-family ((declaration ,family) components)
     (declare (ignore declaration))
     (funcall ',builder components)))

;;; Capability hosts are clients implementing Capabara's admission protocol.
(defclass capability-host ()
  ((write-barrier :initform nil)
   (read-barrier :initform nil)
   (atomic-side-metadata :initform nil)
   (scoped-stop :initform nil)
   (tlb-shootdown :initform nil)))

(defun make-host-capabilities (&rest capability-designators)
  (let ((host (make-instance 'capability-host)))
    (loop for (requirement value) on capability-designators by #'cddr do
      (let ((slot (case requirement
                    (:write-barrier 'write-barrier)
                    (:read-barrier 'read-barrier)
                    (:atomic-side-metadata 'atomic-side-metadata)
                    (:scoped-stop 'scoped-stop)
                    (:tlb-shootdown 'tlb-shootdown)
                    (otherwise (error "Unknown host capability ~S" requirement)))))
        (setf (slot-value host slot) (not (null value)))))
    host))

(defmethod capabara:admitted-p ((host capability-host)
                                 (requirement (eql :write-barrier)))
  (slot-value host 'write-barrier))
(defmethod capabara:admitted-p ((host capability-host)
                                 (requirement (eql :read-barrier)))
  (slot-value host 'read-barrier))
(defmethod capabara:admitted-p ((host capability-host)
                                 (requirement (eql :atomic-side-metadata)))
  (slot-value host 'atomic-side-metadata))
(defmethod capabara:admitted-p ((host capability-host)
                                 (requirement (eql :scoped-stop)))
  (slot-value host 'scoped-stop))
(defmethod capabara:admitted-p ((host capability-host)
                                 (requirement (eql :tlb-shootdown)))
  (slot-value host 'tlb-shootdown))

(defclass family-components ()
  ((components :initarg :components :initform nil :reader component-table)))

(defun make-family-components (&rest role-values)
  (let ((table (make-hash-table :test 'eq)))
    (loop for (role value) on role-values by #'cddr
          do (setf (gethash role table) value))
    (make-instance 'family-components :components table)))

(defgeneric component (components role))
(defmethod component ((components family-components) role)
  (multiple-value-bind (value present-p) (component-value components role)
    (unless present-p (error "Family component ~S is required" role))
    value))

(defgeneric (setf component) (value components role))
(defmethod (setf component) (value (components family-components) role)
  (setf (gethash role (component-table components)) value))

(defun optional-component (components role &optional default)
  (multiple-value-bind (value present-p) (component-value components role)
    (if present-p value default)))

(defun components-options (components)
  (gethash :options (component-table components)))

(defun option-present-p (plist key)
  (let ((absent (load-time-value (list :absent))))
    (not (eq (getf plist key absent) absent))))

(defun option-value (plist key &optional default)
  (getf plist key default))

(defun component-value (components key)
  (multiple-value-bind (value present-p) (gethash key (component-table components))
    (if present-p
        (values value t)
        (let ((options (components-options components)))
          (if (option-present-p options key)
              (values (option-value options key) t)
              (values nil nil))))))

(defun component-option (components key &optional default)
  (multiple-value-bind (value present-p) (component-value components key)
    (if present-p value default)))

(defun component-or (components key default-thunk)
  (multiple-value-bind (value present-p) (component-value components key)
    (if present-p value (funcall default-thunk))))

(defun construct-family (name components)
  (let ((declaration (find-family-declaration name)))
    (unless (family-declaration-valid-p declaration)
      (error "Family ~S is inadmissible" name))
    (multiple-value-bind (host host-p) (component-value components :host)
      (when (and host-p host) (admit-family name host)))
    (build-family declaration components)))

(defun admit-family (name host &key (errorp t))
  (let ((declaration (find-family-declaration name)))
    (unless (family-declaration-valid-p declaration)
      (error "Family ~S is inadmissible" name))
    (let* ((requirements (remove-duplicates (family-requirements declaration)))
           (missing-capabilities
             (remove-if (lambda (requirement)
                          (capabara:admitted-p host requirement))
                        requirements))
           (missing missing-capabilities))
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
               (component components :destination)
               :class (component-option components :class 'cheney)))

(defun build-mark-sweep (components)
  (let ((allocator (component components :allocator)))
    (make-mark-sweep allocator
                     :marks (component-or components :marks
                                          (lambda () (make-bit-marks allocator)))
                     :pending (component-or components :pending
                                            (lambda () (make-pending-storage allocator))))))

(defun build-copying-generation (components)
  (let ((cards (component components :cards)))
    (install-declared-write-barrier (allocator-model (component components :mature)) cards)
    (let ((eden (component components :eden))
          (survivor (component components :survivor))
          (spare (component components :spare))
          (mature (component components :mature)))
      (make-full-copying-generation eden survivor spare mature cards
                                    :pending (component-option components :pending)
                                    :marking-work (component-option components :marking-work)
                                    :mature-marks
                                    (component-or components :mature-marks
                                                  (lambda () (make-bit-marks mature)))))))

(defun build-sticky-mark-sweep (components)
  (let ((allocator (component components :allocator))
        (cards (component components :cards)))
    (install-declared-write-barrier (allocator-model allocator) cards)
    (make-sticky-mark-sweep allocator cards
                            :marks (component-or components :marks
                                                 (lambda () (make-bit-marks allocator)))
                            :pending (component-or components :pending
                                                   (lambda () (make-pending-storage allocator))))))

(defun build-genimmix (components)
  (let* ((nursery (component components :nursery))
         (mature (component components :mature))
         (barrier (component components :barrier)))
    (install-declared-write-barrier (allocator-model nursery) barrier)
    (make-genimmix nursery mature barrier
                   :work (component-or components :work
                                       (lambda () (make-work-buffer 1024)))
                   :mature-marks (component-or components :mature-marks
                                               (lambda () (make-bit-marks mature)))
                   :nursery-marks (component-or components :nursery-marks
                                                (lambda () (make-bit-marks nursery)))
                   :defragment (component-option components :defragment t))))

(deffamily cheney-family
  structure-contiguous metadata-in-header reclamation-trace
  moving-stw-copy scope-global concurrency-stop-the-world)
(defbuilder cheney-family build-cheney)

(deffamily mark-sweep-family
  structure-free-list metadata-side reclamation-trace
  moving-none scope-global concurrency-stop-the-world)
(defbuilder mark-sweep-family build-mark-sweep)

(deffamily copying-generation-family
  structure-contiguous metadata-side reclamation-trace
  moving-stw-copy barriers-card scope-global concurrency-stop-the-world)
(defbuilder copying-generation-family build-copying-generation)

(deffamily sticky-mark-sweep-family
  structure-free-list metadata-side reclamation-trace
  moving-none barriers-card scope-global concurrency-stop-the-world)
(defbuilder sticky-mark-sweep-family build-sticky-mark-sweep)

(deffamily genimmix-family
  structure-mark-region metadata-side reclamation-trace reclamation-rc
  moving-stw-evacuate barriers-card scope-global concurrency-stop-the-world)
(defbuilder genimmix-family build-genimmix)

(deffamily c4-family
  structure-mark-region metadata-side metadata-off-heap-table reclamation-trace
  moving-concurrent-relocate barriers-lvb barriers-incremental-update
  scope-global concurrency-concurrent-relocate)
