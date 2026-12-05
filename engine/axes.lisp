(in-package #:clamsara)

;;; v20 collector-family declarations.
;;; Axes are registered protocol objects. A family is a choice per axis.
;;; Components are role-indexed; there is no fixed mega-record.

(defclass capability-host ()
  ((capabilities :initarg :capabilities :initform nil :reader host-capabilities))
  (:documentation "Test/protocol host backed by a capability plist."))

(defun make-host-capabilities (&rest capabilities)
  (make-instance 'capability-host :capabilities capabilities))

(defmethod capabara:admitted-p ((host capability-host) requirement)
  (capabara:plist-value (host-capabilities host) requirement))

(defmethod capabara:protocol-value ((host capability-host) key &optional default)
  (capabara:plist-value (host-capabilities host) key default))

(defclass axis ()
  ((name :initarg :name :reader axis-name)
   (domain :initarg :domain :reader axis-domain)))

(defclass singleton-axis (axis) ())
(defclass set-axis (axis) ())

(defclass barrier-axis (set-axis) ())
(defclass metadata-axis (set-axis) ())
(defclass scope-axis (set-axis) ())
(defclass concurrency-axis (singleton-axis) ())

(defgeneric axis-admits-p (axis value)
  (:documentation "Return true when VALUE is admitted by AXIS."))
(defgeneric axis-requirements (axis value declaration)
  (:documentation "Capabilities required by an axis choice."))

(defmethod axis-admits-p ((axis singleton-axis) value)
  (member value (axis-domain axis)))

(defmethod axis-admits-p ((axis set-axis) value)
  (and (listp value)
       (every (lambda (item) (member item (axis-domain axis))) value)))

(defmethod axis-requirements (axis value declaration)
  (declare (ignore axis value declaration))
  nil)

(defmethod axis-requirements ((axis barrier-axis) value declaration)
  (declare (ignore axis declaration))
  (append (when (set-difference value '(:lvb)) '(:write-barrier))
          (when (member :lvb value) '(:read-barrier))))

(defmethod axis-requirements ((axis scope-axis) value declaration)
  (declare (ignore axis declaration))
  (when (member :private value) '(:scoped-stop)))

(defmethod axis-requirements ((axis concurrency-axis) value declaration)
  (declare (ignore axis declaration))
  (when (eq value :concurrent-relocate) '(:tlb-shootdown)))

(defvar *axis-registry* (make-hash-table :test 'eq))
(defvar *axis-order* '())

(defun register-axis (name axis)
  (setf (gethash name *axis-registry*) axis)
  (pushnew name *axis-order*)
  name)

(defmacro defaxis (name class &rest initargs)
  `(eval-when (:load-toplevel :execute)
     (register-axis ',name
                    (make-instance ',class :name ',name ,@initargs))))

(defaxis :structure singleton-axis
  :domain '(:contiguous :free-list :mark-region :sliding :superblock :regions))
(defaxis :metadata metadata-axis
  :domain '(:side :in-header :in-pointer :off-heap-table))
(defaxis :reclamation set-axis
  :domain '(:trace :rc :search))
(defaxis :moving singleton-axis
  :domain '(:none :stw-copy :stw-evacuate :sliding :concurrent-relocate))
(defaxis :barriers barrier-axis
  :domain '(:card :satb-pre :incremental-update :publication :field-log :lvb))
(defaxis :scope scope-axis
  :domain '(:global :private))
(defaxis :concurrency concurrency-axis
  :domain '(:stop-the-world :concurrent-mark :concurrent-relocate))

(defun axis-order () (reverse *axis-order*))

(defun find-axis (name)
  (or (gethash name *axis-registry*)
      (error "Unknown axis ~S" name)))

(defclass family-declaration ()
  ((name :initarg :name :reader family-declaration-name)
   (choices :initarg :choices :reader family-declaration-choices)))

(defclass family-admission ()
  ((family :initarg :family :reader family-admission-family)
   (missing :initarg :missing :reader family-admission-missing)))

(defvar *family-registry* (make-hash-table :test 'eq))
(defvar *family-builder-registry* (make-hash-table :test 'eq))

(defun register-family (name choices)
  (unless (symbolp name) (error "Family name must be a symbol"))
  (dolist (axis (axis-order))
    (unless (capabara:value-present-p choices axis)
      (error "Family ~S omits axis ~S" name axis)))
  (setf (gethash name *family-registry*)
        (make-instance 'family-declaration :name name :choices choices))
  name)

(defmacro deffamily (name choices)
  `(eval-when (:load-toplevel :execute)
     (register-family ',name ',choices)))

(defun register-family-builder (family builder)
  (setf (gethash family *family-builder-registry*) builder)
  family)

(defmacro defbuilder (family builder)
  `(eval-when (:load-toplevel :execute)
     (register-family-builder ',family ',builder)))

(defun find-family-declaration (name)
  (or (gethash name *family-registry*)
      (error "Unknown collector family ~S" name)))

(defun find-family-builder (name &optional (errorp t))
  (let ((designator (gethash name *family-builder-registry*)))
    (cond ((null designator)
           (and errorp (error "No builder is registered for family ~S" name)))
          ((functionp designator) designator)
          ((symbolp designator) (fdefinition designator))
          (t (error "Invalid builder designator ~S for family ~S" designator name)))))

(defgeneric family-choice (declaration axis-name))
(defmethod family-choice ((declaration family-declaration) axis-name)
  (getf (family-declaration-choices declaration) axis-name))

(defun family-choice-list (declaration axis-name)
  (let ((value (family-choice declaration axis-name)))
    (if (listp value) (copy-list value) (and value (list value)))))

(defun family-has-choice-p (declaration axis-name &rest values)
  (not (null (intersection values (family-choice-list declaration axis-name)))))

(defgeneric family-combination-valid-p (declaration))
(defmethod family-combination-valid-p ((declaration family-declaration))
  (let ((moving (family-choice declaration :moving))
        (concurrency (family-choice declaration :concurrency)))
    (and
     (or (not (eq moving :concurrent-relocate))
         (and (eq concurrency :concurrent-relocate)
              (family-has-choice-p declaration :barriers :lvb)
              (family-has-choice-p declaration :metadata :off-heap-table)))
     (or (not (eq concurrency :concurrent-mark))
         (family-has-choice-p declaration :barriers
                              :satb-pre :incremental-update :field-log))
     (or (not (family-has-choice-p declaration :scope :private))
         (family-has-choice-p declaration :barriers :publication)))))

(defgeneric family-declaration-valid-p (declaration))
(defmethod family-declaration-valid-p ((declaration family-declaration))
  (and (every (lambda (axis)
                (axis-admits-p (find-axis axis)
                               (family-choice declaration axis)))
              (axis-order))
       (family-combination-valid-p declaration)))

(defmethod capabara:owner-of ((declaration family-declaration)) :collector)
(defmethod capabara:coverage-of ((declaration family-declaration))
  (family-choice declaration :scope))
(defmethod capabara:phase-of ((declaration family-declaration))
  (family-choice declaration :concurrency))

(defun require-family-declaration (declaration)
  (unless (family-declaration-valid-p declaration)
    (error "Family ~S has an inadmissible axis combination ~S"
           (family-declaration-name declaration)
           (family-declaration-choices declaration)))
  declaration)

(defgeneric family-combination-requirements (declaration))
(defmethod family-combination-requirements ((declaration family-declaration))
  (append
   (when (and (family-has-choice-p declaration :metadata :off-heap-table)
              (eq (family-choice declaration :moving) :concurrent-relocate))
     '(:off-heap-forwarding))
   (when (and (family-has-choice-p declaration :metadata :side)
              (not (eq (family-choice declaration :concurrency) :stop-the-world)))
     '(:atomic-side-metadata))))

(defgeneric family-requirements (declaration))
(defmethod family-requirements ((declaration family-declaration))
  (require-family-declaration declaration)
  (let ((requirements nil))
    (dolist (axis (axis-order))
      (dolist (requirement
               (axis-requirements (find-axis axis)
                                  (family-choice declaration axis)
                                  declaration))
        (pushnew requirement requirements)))
    (dolist (requirement (family-combination-requirements declaration))
      (pushnew requirement requirements))
    (nreverse requirements)))

(defun admit-family (name host &key (errorp t))
  (let* ((declaration (find-family-declaration name))
         (requirements (family-requirements declaration))
         (missing (remove-if (lambda (requirement)
                               (capabara:admitted-p host requirement))
                             requirements))
         (report (make-instance 'family-admission :family name :missing missing)))
    (when (and errorp missing)
      (error "Family ~S needs missing host capabilities ~S" name missing))
    report))

;;; Role-indexed component environment. Builders name the roles they need.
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

(defun component-options (components keys)
  (let ((options (components-options components))
        (result nil))
    (dolist (key keys result)
      (when (capabara:value-present-p options key)
        (setf (getf result key) (capabara:plist-value options key))))))

(defun component-option (components key &optional default)
  (capabara:protocol-value components key default))

(defmethod capabara:protocol-value ((components family-components) key &optional default)
  (capabara:plist-value (components-options components) key default))

(defun construct-family (name components)
  (require-family-declaration (find-family-declaration name))
  (funcall (find-family-builder name) components))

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
    (:structure :contiguous :metadata (:in-header) :reclamation (:trace)
     :moving :stw-copy :barriers () :scope (:global) :concurrency :stop-the-world))
(defbuilder cheney build-cheney)

(deffamily mark-sweep
    (:structure :free-list :metadata (:side) :reclamation (:trace)
     :moving :none :barriers () :scope (:global) :concurrency :stop-the-world))
(defbuilder mark-sweep build-mark-sweep)

(deffamily copying-generation
    (:structure :contiguous :metadata (:side) :reclamation (:trace)
     :moving :stw-copy :barriers (:card) :scope (:global) :concurrency :stop-the-world))
(defbuilder copying-generation build-copying-generation)

(deffamily sticky-mark-sweep
    (:structure :free-list :metadata (:side) :reclamation (:trace)
     :moving :none :barriers (:card) :scope (:global) :concurrency :stop-the-world))
(defbuilder sticky-mark-sweep build-sticky-mark-sweep)

(deffamily genimmix
    (:structure :mark-region :metadata (:side) :reclamation (:trace :rc)
     :moving :stw-evacuate :barriers (:card) :scope (:global)
     :concurrency :stop-the-world))
(defbuilder genimmix build-genimmix)

(deffamily c4
    (:structure :mark-region :metadata (:side :off-heap-table)
     :reclamation (:trace) :moving :concurrent-relocate
     :barriers (:lvb :incremental-update) :scope (:global)
     :concurrency :concurrent-relocate))
