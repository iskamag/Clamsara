(in-package #:clamsara)

;;; Declarative collector families. A family is a point in seven declared axes
;;; plus the resources and capabilities needed to admit that point at cold time.

(defstruct (host-capabilities (:constructor make-host-capabilities (&key
                                                                   write-barrier
                                                                   read-barrier
                                                                   off-heap-forwarding
                                                                   atomic-side-metadata
                                                                   scoped-stop
                                                                   tlb-shootdown)))
  write-barrier read-barrier off-heap-forwarding atomic-side-metadata
  scoped-stop tlb-shootdown)

(defstruct (family-declaration (:constructor make-family-declaration (name choices builder)))
  name choices builder)

(defstruct (family-admission (:constructor make-family-admission (family missing)))
  family missing)

(defvar *family-registry* (make-hash-table :test 'eq))

(defun register-family (name choices &optional builder)
  (unless (symbolp name) (error "Family name must be a symbol"))
  (setf (gethash name *family-registry*)
        (make-family-declaration name choices builder))
  name)

(defmacro deffamily (name choices &key builder)
  `(eval-when (:load-toplevel :execute)
     (register-family ',name ',choices ',builder)))

(defun find-family-declaration (name)
  (or (gethash name *family-registry*)
      (error "Unknown collector family ~S" name)))

(defun family-choice (declaration key)
  (getf (family-declaration-choices declaration) key))

(defun family-choice-list (declaration key)
  (let ((value (family-choice declaration key)))
    (if (listp value) value (and value (list value)))))

(defun family-has-choice-p (declaration key &rest values)
  (intersection values (family-choice-list declaration key)))

(defun family-choice-valid-p (declaration key allowed)
  (every (lambda (choice) (member choice allowed))
         (family-choice-list declaration key)))

(defun family-declaration-valid-p (declaration)
  (and
   (family-choice-valid-p declaration :structure
                          '(:contiguous :free-list :mark-region :sliding :superblock :regions))
   (family-choice-valid-p declaration :metadata
                          '(:side :in-header :in-pointer :off-heap-table))
   (family-choice-valid-p declaration :reclamation '(:trace :rc :search))
   (family-choice-valid-p declaration :moving
                          '(:none :stw-copy :stw-evacuate :sliding :concurrent-relocate))
   (family-choice-valid-p declaration :barriers
                          '(:card :satb-pre :incremental-update :publication
                            :field-log :lvb))
   (family-choice-valid-p declaration :scope '(:global :private))
   (family-choice-valid-p declaration :concurrency
                          '(:stop-the-world :concurrent-mark :concurrent-relocate))
   (family-choice-valid-p declaration :metadata-storage
                          '(:contiguous :two-level :active-set))
   (let ((moving (family-choice declaration :moving))
         (concurrency (family-choice declaration :concurrency))
         (storage (family-choice declaration :metadata-storage)))
     (and
      (or (not (eq moving :concurrent-relocate))
          (and (eq concurrency :concurrent-relocate)
               (family-has-choice-p declaration :barriers :lvb)
               (family-has-choice-p declaration :metadata :off-heap-table)))
      (or (not (eq concurrency :concurrent-mark))
          (family-has-choice-p declaration :barriers :satb-pre :incremental-update
                               :field-log))
      (or (not (eq (family-choice declaration :scope) :private))
          (family-has-choice-p declaration :barriers :publication))
      (or (not (eq storage :two-level))
          (family-has-choice-p declaration :metadata :side))
      (or (not (eq storage :active-set))
          (eq concurrency :stop-the-world))))))

(defun require-family-declaration (declaration)
  (unless (family-declaration-valid-p declaration)
    (error "Family ~S has an inadmissible axis combination ~S"
           (family-declaration-name declaration)
           (family-declaration-choices declaration)))
  declaration)

(defun family-requirements (declaration)
  "Cold resources implied by the declared axes."
  (require-family-declaration declaration)
  (let ((requirements '()))
    (flet ((need (item) (pushnew item requirements)))
      (when (family-choice-list declaration :barriers) (need :write-barrier))
      (when (or (family-has-choice-p declaration :barriers :lvb)
                (eq (family-choice declaration :moving) :concurrent-relocate))
        (need :read-barrier))
      (when (and (family-has-choice-p declaration :metadata :off-heap-table)
                 (eq (family-choice declaration :moving) :concurrent-relocate))
        (need :off-heap-forwarding))
      (when (member (family-choice declaration :metadata-storage) '(:contiguous :two-level))
        (need :atomic-side-metadata))
      (when (eq (family-choice declaration :scope) :private) (need :scoped-stop))
      (when (eq (family-choice declaration :concurrency) :concurrent-relocate)
        (need :tlb-shootdown)))
    (nreverse requirements)))

(defun admit-family (name host &key (errorp t))
  (let* ((declaration (find-family-declaration name))
         (requirements (family-requirements declaration))
         (missing (remove-if (lambda (requirement)
                               (slot-value host
                                           (intern (symbol-name requirement)
                                                   'clamsara)))
                             requirements)))
    (let ((report (make-family-admission name missing)))
      (when (and errorp missing)
        (error "Family ~S needs missing host capabilities ~S" name missing))
      report)))

;;; A components record carries only already-built objects. The declaration
;;; selects the builder; no collector algorithm is copied into the registry.
(defstruct family-components
  domain memory model roots source destination allocator nursery mature
  eden survivor spare space cards barrier load-barrier conditionals
  (options nil))

(defun component (components name)
  (let ((value (slot-value components name)))
    (unless value (error "Family component ~S is required" name))
    value))

(defun component-option (components key &optional default)
  (let ((absent (load-time-value (list :absent))))
    (let ((value (getf (family-components-options components) key absent)))
      (if (eq value absent) default value))))

(defun component-options (components keys)
  "Return only supplied KEY/value pairs."
  (let ((absent (load-time-value (list :absent)))
        (options nil))
    (dolist (key keys options)
      (let ((value (getf (family-components-options components) key absent)))
        (unless (eq value absent)
          (setf (getf options key) value))))))

(defun construct-family (name components)
  "Build an admitted family from its declaration and prebuilt components."
  (require-family-declaration (find-family-declaration name))
  (let ((builder (family-declaration-builder (find-family-declaration name))))
    (unless builder
      (error "Family ~S is declared but has no admitted builder" name))
    (funcall (if (functionp builder) builder (fdefinition builder))
             (find-family-declaration name) components)))

(defun install-declared-write-barrier (model barrier)
  (unless (eq (model-write-barrier model) barrier)
    (if (typep barrier 'write-barrier)
        (if (typep barrier 'object-cards)
            (bind-object-cards model barrier)
            (bind-write-barrier model barrier))
        (error "Declared barrier ~S is not a write barrier" barrier)))
  barrier)

(defun build-cheney (declaration components)
  (declare (ignore declaration))
  (make-cheney (component components 'source) (component components 'destination)))

(defun build-mark-sweep (declaration components)
  (declare (ignore declaration))
  (apply #'make-mark-sweep
         (component components 'allocator)
         (component-options components '(:marks))))

(defun build-copying-generation (declaration components)
  (declare (ignore declaration))
  (let ((cards (component components 'cards)))
    (install-declared-write-barrier (allocator-model (component components 'mature)) cards)
    (apply #'make-full-copying-generation
           (component components 'eden) (component components 'survivor)
           (component components 'spare) (component components 'mature) cards
           (component-options components '(:pending :marking-work)))))

(defun build-sticky-mark-sweep (declaration components)
  (declare (ignore declaration))
  (let ((allocator (component components 'allocator))
        (cards (component components 'cards)))
    (install-declared-write-barrier (allocator-model allocator) cards)
    (apply #'make-sticky-mark-sweep allocator cards
           (component-options components '(:marks :pending)))))

(defun build-genimmix (declaration components)
  (declare (ignore declaration))
  (let* ((nursery (component components 'nursery))
         (mature (component components 'mature))
         (barrier (component components 'barrier)))
    (install-declared-write-barrier (allocator-model nursery) barrier)
    (apply #'make-genimmix nursery mature barrier
           (component-options components
                              '(:work :mature-marks :nursery-marks :defragment)))))

(deffamily cheney
    (:structure :contiguous :metadata :in-header :reclamation :trace
     :moving :stw-copy :barriers () :scope :global :concurrency :stop-the-world
     :metadata-storage :contiguous)
  :builder build-cheney)

(deffamily mark-sweep
    (:structure :free-list :metadata :side :reclamation :trace
     :moving :none :barriers () :scope :global :concurrency :stop-the-world
     :metadata-storage :contiguous)
  :builder build-mark-sweep)

(deffamily copying-generation
    (:structure :contiguous :metadata :side :reclamation :trace
     :moving :stw-copy :barriers (:card) :scope :global :concurrency :stop-the-world
     :metadata-storage :contiguous)
  :builder build-copying-generation)

(deffamily sticky-mark-sweep
    (:structure :free-list :metadata :side :reclamation :trace
     :moving :none :barriers (:card) :scope :global :concurrency :stop-the-world
     :metadata-storage :contiguous)
  :builder build-sticky-mark-sweep)

(deffamily genimmix
    (:structure :mark-region :metadata :side :reclamation (:trace :rc)
     :moving :stw-evacuate :barriers (:card) :scope :global
     :concurrency :stop-the-world :metadata-storage :contiguous)
  :builder build-genimmix)

;;; C4 is deliberately declared before it is built. An omitted builder is a
;;; missing implementation, not a defect in the axis vocabulary.
(deffamily c4
    (:structure :mark-region :metadata (:side :off-heap-table)
     :reclamation :trace :moving :concurrent-relocate
     :barriers (:lvb :incremental-update) :scope :global
     :concurrency :concurrent-relocate :metadata-storage :contiguous))
