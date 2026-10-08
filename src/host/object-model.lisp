;;;; src/host/object-model.lisp -- dense serialized hosted object ABI.
;;;;
;;;; The authoritative object-start metadata owned by the installed layout is
;;;; the only allocation/liveness map.  This file owns representation storage:
;;;; one byte arena, one Lisp-word plane, compact per-start descriptor planes,
;;;; immutable per-cell base encodings, and bounded pools for all other opaque
;;;; runtime records.

(in-package #:clamsara)

;;; Construction descriptions ------------------------------------------------

(defstruct (host-slot-description
            (:constructor make-host-slot-description (&key identity offset)))
  identity offset)

(defstruct (host-ephemeron-location-description
            (:constructor make-host-ephemeron-location-description
                (&key identity key-offset value-offset)))
  identity key-offset value-offset)

(defstruct (host-variable-size-rule
            (:constructor make-host-variable-size-rule
                (&key (header-bytes 0) (element-bytes 8)
                      (minimum-elements 0) maximum-elements
                      (element-kind :reference))))
  "Private hosted variable-representation rule.
ELEMENT-KIND is :REFERENCE or :NUMERIC.  The descriptor plane retains the
actual admitted element count; no per-object layout vector is made."
  header-bytes element-bytes minimum-elements maximum-elements element-kind)

(defstruct (host-indexed-layout
            (:constructor make-host-indexed-layout
                (&key (identity-function #'identity) (identity-base 0)
                      (base-offset 0) (element-word-bytes 8)
                      (element-strength :strong))))
  "Private hosted strong layout for a dense indexed reference payload."
  identity-function identity-base base-offset element-word-bytes
  element-strength)

(defstruct (host-object-kind-description
            (:constructor %make-host-kind
                (&key name size-rule alignment-rule strong-layout
                      weak-descriptions ephemeron-descriptions index)))
  name size-rule alignment-rule strong-layout weak-descriptions
  ephemeron-descriptions index)

(defstruct (host-weak-location-description
            (:constructor %make-host-weak
                (&key identity referent-kind cleared-value offset)))
  identity referent-kind cleared-value offset)

(defstruct (host-ephemeron-description
            (:constructor %make-host-ephemeron
                (&key identity clear-key-p cleared-key cleared-value
                      key-offset value-offset)))
  identity clear-key-p cleared-key cleared-value key-offset value-offset)

;;; Bound representation records ---------------------------------------------

(defstruct (host-variant-reference
            (:conc-name %host-variant-reference-)
            (:constructor %make-host-reference
                (&key model descriptor address kind (tag 0) (displacement 0))))
  ;; Once returned or stored, these fields are never changed.  A cell's base
  ;; encoding has the same address bits across ordinary address reuse, as a
  ;; native pointer would.  Allocation generation belongs to locations/handles.
  model descriptor address kind tag displacement)

(defstruct (host-base-reference-pool (:constructor %make-host-base-reference-pool)
                                   (:print-object %print-host-base-reference-pool))
  references (owners nil :read-only t))

(defstruct (host-base-reference-owner (:constructor %make-host-base-reference-owner)
                                    (:print-object %print-host-base-reference-owner))
  (pool nil :read-only t) (model nil :read-only t) (base nil :read-only t)
  (limit nil :read-only t)
  (granularity nil :read-only t) (descriptor-offset nil :read-only t)
  (count nil :read-only t) (index nil :read-only t))

(defun %print-host-base-reference-owner (owner stream)
  ;; Canonical pairs point back into their pool; expose an opaque header rather
  ;; than recursively printing the whole cyclic physical inventory.
  (print-unreadable-object (owner stream :type t :identity t)
    (format stream "route ~S cells ~S" (host-base-reference-owner-index owner)
            (host-base-reference-owner-count owner))))
(defun %print-host-base-reference-pool (pool stream)
  (print-unreadable-object (pool stream :type t :identity t)
    (write-string "immutable encodings" stream)))

(defun %host-base-reference-p (value)
  (and (consp value) (host-base-reference-owner-p (car value))
       (typep (cdr value) 'fixnum) (<= 0 (cdr value))
       (< (cdr value) (host-base-reference-owner-count (car value)))))

(deftype host-reference ()
  '(or host-variant-reference (satisfies %host-base-reference-p)))

(defun host-reference-p (value)
  (or (host-variant-reference-p value) (%host-base-reference-p value)))

;; Canonical base pairs contain only a frozen owner and an ordinal. These
;; syntax getters remain O(1), including after source death, movement/reuse,
;; or parent-layout authority changes. They never consult current metadata.
(defun host-reference-model (value)
  (if (%host-base-reference-p value)
      (host-base-reference-owner-model (car value))
      (%host-variant-reference-model value)))
(defun host-reference-descriptor (value)
  (if (%host-base-reference-p value)
      (+ (host-base-reference-owner-descriptor-offset (car value)) (cdr value))
      (%host-variant-reference-descriptor value)))
(defun host-reference-address (value)
  (if (%host-base-reference-p value)
      (+ (host-base-reference-owner-base (car value))
         (* (host-base-reference-owner-granularity (car value)) (cdr value)))
      (%host-variant-reference-address value)))
(defun host-reference-kind (value)
  (if (%host-base-reference-p value) :base (%host-variant-reference-kind value)))
(defun host-reference-tag (value)
  (if (%host-base-reference-p value) 0 (%host-variant-reference-tag value)))
(defun host-reference-displacement (value)
  (if (%host-base-reference-p value) 0 (%host-variant-reference-displacement value)))

(defun %host-base-owner-compact-p (owner)
  "Cold syntax-domain proof; no current parent map or active layout is read."
  (let ((base (host-base-reference-owner-base owner))
        (granularity (host-base-reference-owner-granularity owner))
        (offset (host-base-reference-owner-descriptor-offset owner))
        (count (host-base-reference-owner-count owner)))
    (and (typep base 'fixnum) (typep granularity 'fixnum)
         (typep offset 'fixnum) (typep count 'fixnum)
         (typep (1- (host-base-reference-owner-limit owner)) 'fixnum)
         (typep (+ base (* granularity (1- count))) 'fixnum)
         (typep (+ offset (1- count)) 'fixnum))))

(defun %host-make-base-reference (owner ordinal compact-p)
  ;; The caller derives COMPACT-P once from this exact immutable owner.
  (if compact-p (cons owner ordinal)
      (%make-host-reference
       :model (host-base-reference-owner-model owner)
       :descriptor (+ (host-base-reference-owner-descriptor-offset owner) ordinal)
       :address (+ (host-base-reference-owner-base owner)
                   (* (host-base-reference-owner-granularity owner) ordinal))
       :kind :base :tag 0 :displacement 0)))

(defmacro %define-host-variant-writer (name accessor)
  `(defun (setf ,name) (new-value reference)
     (unless (host-variant-reference-p reference)
       (error "Canonical base reference syntax is immutable"))
     (setf (,accessor reference) new-value)))
(%define-host-variant-writer host-reference-model %host-variant-reference-model)
(%define-host-variant-writer host-reference-descriptor %host-variant-reference-descriptor)
(%define-host-variant-writer host-reference-address %host-variant-reference-address)
(%define-host-variant-writer host-reference-kind %host-variant-reference-kind)
(%define-host-variant-writer host-reference-tag %host-variant-reference-tag)
(%define-host-variant-writer host-reference-displacement %host-variant-reference-displacement)

(defstruct (host-route
            (:constructor %make-host-route
                (&key parent space map base limit granularity cell-count
                      descriptor-offset arena-offset generation)))
  parent space map base limit granularity cell-count descriptor-offset
  arena-offset generation)

(defstruct (host-binding
            (:constructor %make-host-binding
                (&key model space metadata base limit granularity generation)))
  model space metadata base limit granularity generation)

(defstruct (host-reference-location
            (:constructor %make-host-location (&key model)))
  model descriptor generation word-index identity strength active
  stage stage-generation conditional-ordinal)

(defstruct (host-location-handle
            (:constructor %make-host-handle (&key model pool-index free-next)))
  model active descriptor generation identity strength word-index
  stage stage-generation conditional-ordinal (pool-index nil :read-only t) free-next (borrows 0))

(defstruct (host-staged-object
            (:constructor %make-host-stage
                (&key model bytes words pool-index free-next)))
  (pool-index nil :read-only t) free-next (borrows 0)
  model (state :free) (generation 0) source destination size alignment kind
  descriptor descriptor-index descriptor-generation bytes words
  future-address future-generation scratch-address)

(defclass host-object-model ()
  ((profile :initarg :profile :initform :sequential-host
            :reader host-model-profile)
   ;; Maximum simultaneously active object representations.  Descriptor
   ;; addressing itself is per possible start quantum and is independent of it.
   (capacity :initarg :capacity :reader host-model-capacity)
   (max-object-bytes :initarg :max-object-bytes
                     :reader host-model-max-object-bytes)
   (variant-capacity :initarg :variant-capacity
                     :reader host-model-variant-capacity)
   (location-capacity :initarg :location-capacity
                      :reader host-model-location-capacity)
   (handle-capacity :initarg :handle-capacity
                    :reader host-model-handle-capacity)
   (stage-capacity :initarg :stage-capacity
                   :reader host-model-stage-capacity)
   (external-staging-only-p :initarg :external-staging-only-p :initform nil
                            :reader host-model-external-staging-only-p)
   (max-interior-displacement :initarg :max-interior-displacement
                              :reader host-model-max-interior-displacement)
   (tag-capacity :initarg :tag-capacity :reader host-model-tag-capacity)
   (kind-capacity :initarg :kind-capacity :reader host-model-kind-capacity)
   (slot-capacity :initarg :slot-capacity :reader host-model-slot-capacity)
   ;; Public opaque allocation tokens stay stable. Execution uses the separate
   ;; binding-owned catalogue and never rereads mutable offered rule fields.
   (kinds :initarg :kinds :reader host-model-kinds)
   (kind-snapshots :initarg :kind-snapshots :initform nil
                   :reader host-model-kind-snapshots)
   (description-snapshots :initarg :description-snapshots :initform nil
                          :reader host-model-description-snapshots)
   (kind-count :initarg :kind-count :initform 0
               :accessor host-model-kind-count)
   (layout :initarg :layout :initform nil :reader host-model-layout)
   (bindings :initarg :bindings :initform #() :reader host-model-bindings)
   (routes :initarg :routes :initform #() :accessor host-model-routes)
   ;; Dense payload planes.
   (arena :initarg :arena :initform nil :reader host-model-arena)
   (words :initarg :words :initform nil :reader host-model-words)
   ;; Parallel per-possible-start descriptor planes.  SIZE=0 is inactive.
   (sizes :initarg :sizes :initform nil :reader host-model-sizes)
   (alignments :initarg :alignments :initform nil
               :reader host-model-alignments)
   (descriptor-kinds :initarg :descriptor-kinds :initform nil
                     :reader host-model-descriptor-kinds)
   (descriptor-generations :initarg :descriptor-generations :initform nil
                           :reader host-model-descriptor-generations)
   (descriptor-counts :initarg :descriptor-counts :initform nil
                      :reader host-model-descriptor-counts)
   ;; The hosted ABI's private header is separate from user payload bytes.
   ;; One byte per possible start supplies eight independent physical bits.
   (header-bits :initarg :header-bits :initform nil :reader host-model-header-bits)
   (metadata-family :initarg :metadata-family :initform (gensym "HOST-FIELDS-")
                    :reader host-model-metadata-family)
   (metadata-fields :initarg :metadata-fields :initform nil
                    :accessor host-model-metadata-fields)
   (base-references :initarg :base-references :initform nil
                    :reader %host-model-base-reference-pool)
   (live-count :initform 0 :accessor host-model-live-count)
   ;; Immutable nonbase encodings, provisioned in complete code rows over the
   ;; fixed descriptor domain. COUNT includes reserved, permanently unusable
   ;; cells; no returned record is recycled or retargeted.
   (variants :initarg :variants :initform nil :reader host-model-variants)
   (variant-count :initform 0 :accessor host-model-variant-count)
   (variant-code-keys :initarg :variant-code-keys :initform nil
                      :reader host-model-variant-code-keys)
   (variant-code-rows :initarg :variant-code-rows :initform nil
                      :reader host-model-variant-code-rows)
   (variant-publishing-p :initform nil :accessor host-model-variant-publishing-p)
   ;; Bounded borrowed/runtime pools.
   (locations :initarg :locations :initform nil :reader host-model-locations)
   (handles :initarg :handles :initform nil :reader host-model-handles)
   (handle-count :initform 0 :accessor host-model-handle-count)
   (free-handles :initform nil :accessor host-model-free-handles)
   (stages :initarg :stages :initform nil :reader host-model-stages)
   (free-stages :initform nil :accessor host-model-free-stages)
   ;; Exact packed installation token per possible start, not scratch's state.
   (stage-receipts :initarg :stage-receipts :initform nil :reader host-model-stage-receipts)
   ;; Temporary prospective extents; never consulted by ordinary normalization.
   (future-stages :initarg :future-stages :initform nil :reader host-model-future-stages)
   (bound-p :initarg :bound-p :initform nil :reader host-model-bound-p)))

(defclass host-bound-object-model (host-object-model) ())

(defmethod bind-object-model-for-construction
    ((offer host-object-model) layout bindings construction)
  (%bind-private-object-model offer layout bindings construction))
(defmethod initialize-instance :around ((model host-bound-object-model) &rest initargs)
  (declare (ignore initargs))
  (%capture-private-object-model model)
  (call-next-method))

(defmethod bind-object-model :before ((model host-bound-object-model) layout bindings)
  (declare (ignore layout bindings))
  (error "A bound object-model owner cannot be rebound"))

(defmethod make-object-kind-description :before
    ((model host-bound-object-model) name &key size-rule alignment-rule strong-layout
                                             weak-descriptions ephemeron-descriptions)
  (declare (ignore name size-rule alignment-rule strong-layout weak-descriptions ephemeron-descriptions))
  (error "A bound object-model catalogue cannot be extended"))

(defun %host-object-model-leases-idle-p (model)
  (and (not (host-model-variant-publishing-p model))
                 (zerop (host-model-handle-count model))
                 (loop for location across (host-model-locations model)
                       always (not (host-reference-location-active location)))
                 (loop for handle across (host-model-handles model)
                       always (and (not (host-location-handle-active handle))
                                   (zerop (host-location-handle-borrows handle))))
                 (loop for stage across (host-model-stages model)
                       always (and (eq :free (host-staged-object-state stage))
                                   (zerop (host-staged-object-borrows stage))
                                   (null (host-staged-object-scratch-address stage))
                                   (null (host-staged-object-future-address stage))))
                 (every #'zerop (host-model-future-stages model))))

(defmethod bound-object-model-retirement-readiness ((model host-bound-object-model) configuration)
  (declare (ignore configuration))
  (if (or (not (host-model-bound-p model)) (%host-object-model-leases-idle-p model))
      (values :complete nil)
      (values :retained :object-model-leases-held)))

(defmethod release-bound-object-model ((model host-bound-object-model) configuration)
  (declare (ignore configuration))
  (%retire-object-model-backing model))

(defmethod %retire-object-model-backing ((model host-bound-object-model))
  ;; Preflight every actual pool before revoking access or detaching any field.
  ;; Historical generations and installed receipts are not active leases.
  (when (host-model-bound-p model)
    (unless (%host-object-model-leases-idle-p model)
      (return-from %retire-object-model-backing (values :retained :object-model-leases-held)))
    (setf (slot-value model 'bound-p) nil))
  ;; The manifest still owns every original backing until the whole GF ACK.
  ;; A retry after an unknown qualifier/store exit finishes these same clears.
  (let ((pool (%host-model-base-reference-pool model)))
    (when pool (setf (host-base-reference-pool-references pool) nil)))
  (when (host-model-stages model)
    (loop for stage across (host-model-stages model) do
      (setf (host-staged-object-bytes stage) nil (host-staged-object-words stage) nil)))
  (setf (slot-value model 'arena) nil (slot-value model 'words) nil
        (slot-value model 'sizes) nil (slot-value model 'alignments) nil
        (slot-value model 'descriptor-kinds) nil (slot-value model 'descriptor-generations) nil
        (slot-value model 'descriptor-counts) nil (slot-value model 'header-bits) nil
        (slot-value model 'variants) nil (slot-value model 'variant-code-keys) nil
        (slot-value model 'variant-code-rows) nil (slot-value model 'locations) nil
        (slot-value model 'handles) nil (slot-value model 'free-handles) nil
        (slot-value model 'stages) nil (slot-value model 'free-stages) nil
        (slot-value model 'stage-receipts) nil (slot-value model 'future-stages) nil
        (slot-value model 'bindings) nil (slot-value model 'routes) nil
        (slot-value model 'layout) nil)
  (values :complete nil))

(defun host-model-base-references (model)
  (let ((pool (%host-model-base-reference-pool model)))
    (when pool (host-base-reference-pool-references pool))))

(defmethod %construction-storage-owner ((member cons))
  (if (host-base-reference-owner-p (car member))
      (let* ((owner (car member)) (pool (host-base-reference-owner-pool owner))
             (index (host-base-reference-owner-index owner))
             (descriptor (and (%host-base-reference-p member)
                              (host-reference-descriptor member))))
        (unless (and (host-base-reference-pool-p pool)
                     (typep index 'fixnum) (<= 0 index)
                     (< index (length (host-base-reference-pool-owners pool)))
                     (eq owner (aref (host-base-reference-pool-owners pool) index))
                     descriptor (< descriptor (length (host-base-reference-pool-references pool)))
                     (eq member (aref (host-base-reference-pool-references pool) descriptor)))
          (error 'construction-rejected :reason :forged-reference-pool-member))
        pool)
      member))

(defmethod %construction-storage-owner ((owner host-base-reference-owner))
  (let ((pool (host-base-reference-owner-pool owner))
        (index (host-base-reference-owner-index owner)))
    (unless (and (host-base-reference-pool-p pool)
                 (typep index 'fixnum) (<= 0 index)
                 (< index (length (host-base-reference-pool-owners pool)))
                 (eq owner (aref (host-base-reference-pool-owners pool) index)))
      (error 'construction-rejected :reason :forged-reference-pool-owner))
    pool))

(defmethod %construction-storage-owner ((reference host-variant-reference))
  ;; Nonfixnum address routes keep their precomputed immutable base records.
  ;; A standalone variant/fresh logical wrapper remains its own primitive.
  (let* ((model (%host-variant-reference-model reference))
         (descriptor (%host-variant-reference-descriptor reference))
         (pool (and (typep model 'host-object-model)
                    (%host-model-base-reference-pool model))))
    (if (and (eq :base (%host-variant-reference-kind reference))
             pool (typep descriptor 'fixnum) (<= 0 descriptor)
             (< descriptor (length (host-base-reference-pool-references pool)))
             (eq reference (aref (host-base-reference-pool-references pool) descriptor)))
        pool reference)))

#+sbcl
(defmethod %host-object-storage ((pool host-base-reference-pool))
  ;; Vector backing/headers are separately explicit primitives. The private
  ;; immutable fresh members are accounted once under their canonical owner.
  (let ((bytes (call-next-method)))
    (loop for owner across (host-base-reference-pool-owners pool) do
      (unless (eq pool (%construction-storage-owner owner))
        (error 'construction-rejected :reason :foreign-reference-pool-owner))
      (incf bytes (sb-ext:primitive-object-size owner)))
    (loop for member across (host-base-reference-pool-references pool) do
      (unless (eq pool (%construction-storage-owner member))
        (error 'construction-rejected :reason :foreign-reference-pool-member))
      (incf bytes (sb-ext:primitive-object-size member)))
    bytes))

(defun make-host-object-model
    (&key (capacity 65536) (max-object-bytes 65536)
       (variant-capacity 1024) (location-capacity 8)
       (handle-capacity 1024) (stage-capacity 4) (external-staging-only-p nil)
       (max-interior-displacement 64) max-displacement
       (tag-capacity 8) (kind-capacity 64) (slot-capacity 64)
       (profile :sequential-host))
  "Make the construction-time hosted model offer.
CAPACITY must cover all descriptor cells in the installed layout, including
reserve ranges, at the actual object-start map granularities. Binding rejects
an insufficient explicit offer; it never raises CAPACITY or enlarges a heap.
VARIANT-CAPACITY is the exact number H of preallocated immutable nonbase records.
Zero offers only base encodings. Otherwise H must cover at least one complete
row of C installed descriptor cells. Each canonical nonbase code reserves C
records before its first value escapes; at most FLOOR(H/C) historical codes
are admitted. Nonbase rows require fixnum addresses and 46-bit fixnum codes.
EXTERNAL-STAGING-ONLY-P provisions descriptors without per-stage payload buffers;
copying then requires a client-owned MAKE-OBJECT-STAGING-BUFFER address. The
maximum object-size admission stays unchanged, and all backing is inventoried.
MAX-DISPLACEMENT is accepted only as a compatibility alias; the established
caller ABI is MAX-INTERIOR-DISPLACEMENT."
  (let ((maximum-displacement
          (if max-displacement max-displacement max-interior-displacement)))
    (unless (member profile '(:sequential-host :sequential) :test #'eq)
      (error "Unsupported hosted object-model profile ~S" profile))
    (unless (and (every (lambda (value)
                          (and (integerp value) (plusp value)))
                        (list capacity max-object-bytes
                              location-capacity handle-capacity stage-capacity
                              kind-capacity slot-capacity))
                 (member external-staging-only-p '(nil t))
                 (typep variant-capacity '(integer 0 #.most-positive-fixnum))
                 (integerp maximum-displacement)
                 (<= 0 maximum-displacement)
                 (integerp tag-capacity) (<= 0 tag-capacity))
      (error "Invalid hosted object-model capacity"))
    (make-instance 'host-object-model
      :profile profile :capacity capacity :max-object-bytes max-object-bytes
      :variant-capacity variant-capacity
      :location-capacity location-capacity
      :handle-capacity handle-capacity :stage-capacity stage-capacity
      :external-staging-only-p external-staging-only-p
      :max-interior-displacement maximum-displacement
      :tag-capacity tag-capacity :kind-capacity kind-capacity
      :slot-capacity slot-capacity :kinds (make-array kind-capacity))))

(defun %host-model (model)
  (unless (typep model 'host-object-model)
    (error "Not a hosted object model"))
  model)

(defun %host-bound-model (model)
  (%host-model model)
  (unless (host-model-bound-p model)
    (error "Object-model operation requires a bound model"))
  model)

(defun %host-copy-vector (vector)
  (let ((copy (make-array (length vector))))
    (replace copy vector)
    copy))

(defun %host-positive-rule-value (rule argument label)
  (let ((value (if (functionp rule) (funcall rule argument) rule)))
    (unless (and (integerp value) (plusp value))
      (error "Invalid ~A rule value ~S" label value))
    value))

(defun %host-positive-power-of-two-p (value)
  (and (integerp value) (plusp value)
       (zerop (logand value (1- value)))))

(defun %host-slot-parts (value default-offset)
  (cond ((typep value 'host-slot-description)
         (values (host-slot-description-identity value)
                 (host-slot-description-offset value)))
        ((and (consp value) (keywordp (car value)))
         (values (getf value :identity)
                 (getf value :offset default-offset)))
        (t (values value default-offset))))

(defun %host-normalize-strong-layout (layout)
  (cond ((typep layout 'host-indexed-layout)
         (let ((word-bytes (host-indexed-layout-element-word-bytes layout))
               (offset (host-indexed-layout-base-offset layout))
               (identity-function
                 (host-indexed-layout-identity-function layout))
               (strength (host-indexed-layout-element-strength layout)))
           (unless (and (eql word-bytes 8) (integerp offset) (<= 0 offset)
                        (zerop (mod offset 8)) (functionp identity-function)
                        (eq strength :strong))
             (error "Invalid hosted indexed reference layout"))
           (copy-host-indexed-layout layout)))
        ;; A deliberately narrow literal spelling is accepted for setup code
        ;; that cannot conveniently retain the private structure constructor.
        ((and (consp layout) (eq (car layout) :indexed))
         (make-host-indexed-layout
          :identity-function (or (getf (cdr layout) :identity-function)
                                 #'identity)
          :identity-base (or (getf (cdr layout) :identity-base) 0)
          :base-offset (or (getf (cdr layout) :base-offset) 0)
          :element-word-bytes (or (getf (cdr layout) :element-word)
                                  (getf (cdr layout) :element-word-bytes)
                                  8)
          :element-strength (or (getf (cdr layout) :element-strength)
                                :strong)))
        (t
         (let* ((source (coerce (or layout '()) 'vector))
                (answer (make-array (length source))))
           (dotimes (index (length source) answer)
             (multiple-value-bind (identity offset)
                 (%host-slot-parts (aref source index) (* index 8))
               (unless (and identity (integerp offset) (<= 0 offset)
                            (zerop (mod offset 8)))
                 (error "Invalid strong location description"))
               (setf (aref answer index)
                     (make-host-slot-description
                      :identity identity :offset offset))))))))

(defun %host-kind-description (model designator)
  (let ((snapshots (host-model-kind-snapshots model)))
    (or (and (typep designator 'host-object-kind-description)
             (if snapshots
                 (gethash designator (host-model-description-snapshots model))
                 (find designator (host-model-kinds model) :test #'eq
                       :end (host-model-kind-count model))))
        (loop for index below (host-model-kind-count model)
              for description = (aref (or snapshots (host-model-kinds model)) index)
              when (equal designator (host-object-kind-description-name description))
                do (return description)))))

(defun %host-kind-allocation-token (model kind)
  (if (host-model-kind-snapshots model)
      (aref (host-model-kinds model) (host-object-kind-description-index kind))
      kind))

(defun %host-kind-description! (model designator)
  (or (%host-kind-description model designator)
      (error "Unknown/foreign object kind ~S" designator)))

(defun %host-check-kind-key-unique (seen strength identity)
  (unless identity (error "NIL object location identity"))
  (let ((key (cons strength identity)))
    ;; Construction only.  EQL is the normative identity relation.
    (when (find key seen :test
                (lambda (left right)
                  (and (eq (car left) (car right))
                       (eql (cdr left) (cdr right)))))
      (error "Duplicate object location identity ~S/~S" strength identity))
    (push key seen)))

(defun %host-validate-size-layout-rule (size-rule strong)
  (let ((indexed-p (typep strong 'host-indexed-layout)))
    (when (typep size-rule 'host-variable-size-rule)
      (let ((header (host-variable-size-rule-header-bytes size-rule))
            (element (host-variable-size-rule-element-bytes size-rule))
            (minimum (host-variable-size-rule-minimum-elements size-rule))
            (maximum (host-variable-size-rule-maximum-elements size-rule))
            (element-kind (host-variable-size-rule-element-kind size-rule)))
        (unless (and (integerp header) (<= 0 header)
                     (integerp element) (plusp element)
                     (integerp minimum) (<= 0 minimum)
                     (or (null maximum)
                         (and (integerp maximum) (>= maximum minimum)))
                     (member element-kind '(:reference :numeric) :test #'eq))
          (error "Invalid hosted variable-size rule"))
        (when indexed-p
          (unless (and (eq element-kind :reference)
                       (= header (host-indexed-layout-base-offset strong))
                       (= element
                          (host-indexed-layout-element-word-bytes strong)))
            (error "Indexed layout and variable-size rule disagree")))))
    (unless (or (typep size-rule 'host-variable-size-rule)
                (integerp size-rule) (functionp size-rule))
      (error "Invalid object size rule"))
    (values)))

(defmethod make-object-kind-description
    ((model host-object-model) name
     &key size-rule alignment-rule strong-layout weak-descriptions
       ephemeron-descriptions)
  (%host-model model)
  (when (or (null name) (%host-kind-description model name))
    (error "Duplicate or empty object kind ~S" name))
  (when (>= (host-model-kind-count model) (host-model-kind-capacity model))
    (error "Object-kind capacity exhausted"))
  (let* ((strong (%host-normalize-strong-layout strong-layout))
         (weak (%host-copy-vector (coerce (or weak-descriptions '()) 'vector)))
         (ephemerons
           (%host-copy-vector (coerce (or ephemeron-descriptions '()) 'vector)))
         (indexed-p (typep strong 'host-indexed-layout))
         (fixed-strong-count (if indexed-p 0 (length strong)))
         (seen nil))
    (when (and indexed-p (or (plusp (length weak))
                             (plusp (length ephemerons))))
      (error "Indexed strong layouts cannot mix conditional locations"))
    (when (> (+ fixed-strong-count (length weak) (* 2 (length ephemerons)))
             (host-model-slot-capacity model))
      (error "Fixed object location capacity exhausted"))
    (when (and (plusp (length ephemerons))
               (< (host-model-location-capacity model) 2))
      (error "Ephemeron mapping needs two borrowed locations"))
    (unless indexed-p
      (dotimes (index (length strong))
        (let ((slot (aref strong index)))
          (setf seen (%host-check-kind-key-unique
                      seen :strong (host-slot-description-identity slot))))))
    (dotimes (index (length weak))
      (let ((description (aref weak index)))
        (unless (typep description 'host-weak-location-description)
          (error "Foreign weak location description"))
        (setf seen (%host-check-kind-key-unique
                    seen :weak
                    (host-weak-location-description-identity description)))))
    (dotimes (index (length ephemerons))
      (let ((description (aref ephemerons index)))
        (unless (typep description 'host-ephemeron-description)
          (error "Foreign ephemeron description"))
        (setf seen (%host-check-kind-key-unique
                    seen :ephemeron
                    (host-ephemeron-description-identity description)))))
    (%host-validate-size-layout-rule size-rule strong)
    (let ((description
            (%make-host-kind
             :name name :size-rule size-rule
             :alignment-rule alignment-rule :strong-layout strong
             :weak-descriptions weak :ephemeron-descriptions ephemerons
             :index (host-model-kind-count model))))
      (setf (aref (host-model-kinds model)
                  (host-model-kind-count model)) description)
      (incf (host-model-kind-count model))
      description)))

(defmethod describe-object-kind
    ((model host-object-model) description)
  (%host-model model)
  (let ((kind (%host-kind-description! model description)))
    (values (host-object-kind-description-name kind)
            (host-object-kind-description-size-rule kind)
            (host-object-kind-description-alignment-rule kind)
            (host-object-kind-description-strong-layout kind)
            (host-object-kind-description-weak-descriptions kind)
            (host-object-kind-description-ephemeron-descriptions kind))))

(defun %host-admitted-immediate-value-p (value)
  "Return true only for represented non-reference word values."
  (or (symbolp value) (typep value 'fixnum) (characterp value)
      (typep value 'single-float)))

(defun %host-admitted-reference-value-p (model value)
  (or (valid-reference-p model value)
      (%host-admitted-immediate-value-p value)))

(defmethod reference-value-valid-p ((model host-object-model) value)
  (%host-bound-model model)
  (if (valid-reference-p model value)
      (handler-case (progn (normalize-reference model value) t) (error () nil))
      (if (%host-admitted-immediate-value-p value) t nil)))

(defmethod make-weak-location-description
    ((model host-object-model) identity referent-kind cleared-value)
  (%host-model model)
  (unless (and (%host-admitted-immediate-value-p cleared-value)
               (not (valid-reference-p model cleared-value)))
    (error "Weak cleared value must be an admitted immediate value"))
  (multiple-value-bind (actual-identity offset) (%host-slot-parts identity 0)
    (unless (and actual-identity (integerp offset) (<= 0 offset)
                 (zerop (mod offset 8)))
      (error "Invalid weak location description"))
    (%make-host-weak :identity actual-identity :referent-kind referent-kind
                     :cleared-value cleared-value :offset offset)))

(defmethod describe-weak-location
    ((model host-object-model) description)
  (%host-model model)
  (unless (typep description 'host-weak-location-description)
    (error "Foreign weak location description"))
  (values (host-weak-location-description-identity description)
          (host-weak-location-description-referent-kind description)
          (host-weak-location-description-cleared-value description)))

(defmethod make-ephemeron-description
    ((model host-object-model) identity clear-key-p cleared-key cleared-value)
  (%host-model model)
  (unless (and (%host-admitted-immediate-value-p cleared-key)
               (%host-admitted-immediate-value-p cleared-value)
               (not (valid-reference-p model cleared-key))
               (not (valid-reference-p model cleared-value)))
    (error "Ephemeron cleared values must be admitted immediate values"))
  (let ((actual-identity identity) (key-offset 0) (value-offset 8))
    (when (typep identity 'host-ephemeron-location-description)
      (setf actual-identity
            (host-ephemeron-location-description-identity identity)
            key-offset
            (host-ephemeron-location-description-key-offset identity)
            value-offset
            (host-ephemeron-location-description-value-offset identity)))
    (unless (and actual-identity
                 (integerp key-offset) (<= 0 key-offset)
                 (zerop (mod key-offset 8))
                 (integerp value-offset) (<= 0 value-offset)
                 (zerop (mod value-offset 8)))
      (error "Invalid ephemeron location description"))
    (%make-host-ephemeron
     :identity actual-identity :clear-key-p (not (null clear-key-p))
     :cleared-key cleared-key :cleared-value cleared-value
     :key-offset key-offset :value-offset value-offset)))

(defmethod describe-ephemeron
    ((model host-object-model) description)
  (%host-model model)
  (unless (typep description 'host-ephemeron-description)
    (error "Foreign ephemeron description"))
  (values (host-ephemeron-description-identity description)
          (host-ephemeron-description-clear-key-p description)
          (host-ephemeron-description-cleared-key description)
          (host-ephemeron-description-cleared-value description)))

;;; Installed layout/binding adapter -----------------------------------------

(defun %host-layout-ranges (layout)
  (coerce (simulator-layout-ranges layout) 'vector))

(defun %host-metadata-geometry (metadata)
  (multiple-value-bind (base limit granularity) (metadata-bounds metadata)
    (unless (and (integerp base) (integerp limit) (<= base limit)
                 (integerp granularity) (plusp granularity))
      (error "Invalid object-start metadata geometry"))
    (values base limit granularity)))

(defmethod make-object-start-binding
    ((model host-object-model) space metadata)
  (%host-model model)
  (multiple-value-bind (base limit granularity) (%host-metadata-geometry metadata)
    (%make-host-binding :model model :space space :metadata metadata
                        :base base :limit limit :granularity granularity
                        :generation 0)))

(defmethod describe-object-start-binding
    ((model host-object-model) binding)
  (%host-model model)
  (unless (and (typep binding 'host-binding)
               (eq model (host-binding-model binding)))
    (error "Foreign object-start binding"))
  (values (host-binding-space binding) (host-binding-metadata binding)))

(defun %host-binding-matches-range-p (binding range)
  (and (eq (host-binding-space binding) (%simulator-layout-range-space range))
       (eq (host-binding-metadata binding) (%simulator-layout-range-map range))))

(defun %host-next-power-of-two (minimum)
  (let ((value 1))
    (loop while (< value minimum) do (setf value (ash value 1)))
    value))

;;; Binding-owned executable allocation geometry -----------------------------

(defun %host-snapshot-conditional-description (model original snapshots ephemeron-p)
  (or (gethash original snapshots)
      (let ((snapshot
              (if ephemeron-p
                  (multiple-value-bind (identity clear-key-p cleared-key cleared-value)
                      (describe-ephemeron model original)
                    (%make-host-ephemeron
                     :identity identity :clear-key-p clear-key-p
                     :cleared-key cleared-key :cleared-value cleared-value
                     :key-offset (host-ephemeron-description-key-offset original)
                     :value-offset (host-ephemeron-description-value-offset original)))
                  (multiple-value-bind (identity referent-kind cleared)
                      (describe-weak-location model original)
                    (%make-host-weak
                     :identity identity :referent-kind referent-kind
                     :cleared-value cleared
                     :offset (host-weak-location-description-offset original))))))
        (setf (gethash original snapshots) snapshot
              (gethash snapshot snapshots) snapshot)
        snapshot)))

(defun %host-snapshot-kind-catalogue (model)
  ;; Construction only. Fixed function rules take the kind, not an allocation:
  ;; evaluate once here instead of retaining a live closure in the executable
  ;; ABI. Arbitrary closure environments are not copied.
  (let* ((count (host-model-kind-count model))
         (kinds (make-array count))
         (snapshots (make-hash-table :test #'eq :size (max 1 (* 2 count)))))
    (dotimes (index count)
      (let ((original (aref (host-model-kinds model) index)))
        (multiple-value-bind (name size-rule alignment-rule strong weak ephemerons)
            (describe-object-kind model original)
          (let ((snapshot
                  (%make-host-kind
                   :name (if (stringp name) (copy-seq name) name)
                   :size-rule
                   (cond ((functionp size-rule)
                          (%host-positive-rule-value size-rule original "size"))
                         ((typep size-rule 'host-variable-size-rule)
                          (copy-host-variable-size-rule size-rule))
                         (t size-rule))
                   :alignment-rule
                   (if (functionp alignment-rule)
                       (%host-positive-rule-value alignment-rule original "alignment")
                       alignment-rule)
                   :strong-layout (%host-normalize-strong-layout strong)
                   :weak-descriptions
                   (map 'vector
                        (lambda (description)
                          (%host-snapshot-conditional-description model description snapshots nil))
                        weak)
                   :ephemeron-descriptions
                   (map 'vector
                        (lambda (description)
                          (%host-snapshot-conditional-description model description snapshots t))
                        ephemerons)
                   :index index)))
            (%host-validate-size-layout-rule
             (host-object-kind-description-size-rule snapshot)
             (host-object-kind-description-strong-layout snapshot))
            (setf (aref kinds index) snapshot
                  (gethash original snapshots) snapshot
                  (gethash snapshot snapshots) snapshot)))))
    (values kinds snapshots)))

(defun %host-stage-byte-budget (model)
  ;; The parent owns immutable installed physical geometry. Current owner/map
  ;; roles and the stage arrays do not establish this backing bound.
  (if (host-model-external-staging-only-p model) 0
      (min (host-model-max-object-bytes model)
           (loop for route across (host-model-routes model)
                 for parent = (host-route-parent route)
                 maximize (- (%simulator-layout-range-limit parent)
                             (%simulator-layout-range-base parent))))))

(defun %host-descriptor-scalar-bounds (model kinds ranges)
  "Cold physical bounds from the frozen catalogue and installed extents."
  (let* ((bytes (min (host-model-max-object-bytes model)
                     (loop for range across ranges
                           maximize (- (%simulator-layout-range-limit range)
                                       (%simulator-layout-range-base range)))))
         (alignment 1) (count 0))
    (loop for kind across kinds do
      (setf alignment (max alignment
                           (host-object-kind-description-alignment-rule kind)))
      (let ((rule (host-object-kind-description-size-rule kind)))
        (when (host-variable-size-rule-p rule)
          (setf count
                (max count (max 0 (floor (- bytes (host-variable-size-rule-header-bytes rule))
                                         (host-variable-size-rule-element-bytes rule))))))))
    (values bytes alignment count)))

(defun %host-unsigned-plane-type (maximum)
  `(unsigned-byte ,(max 1 (integer-length maximum))))

(defun %host-make-unsigned-plane (cells maximum)
  (make-array cells :element-type (%host-unsigned-plane-type maximum)
                    :initial-element 0))

(defun %host-unsigned-plane-covers-p (plane maximum)
  ;; Inspect the actual native element domain without constructing type lists
  ;; on a runtime checkpoint validation path.
  (let ((type (array-element-type plane)))
    (and (typep plane '(simple-array * (*)))
         (or (and (eq type 'bit) (<= maximum 1))
             (and (consp type) (eq (first type) 'unsigned-byte)
                  (consp (rest type)) (null (cddr type))
                  (typep (second type) 'fixnum)
                  (>= (second type) (max 1 (integer-length maximum))))))))

(defun %host-descriptor-planes-cover-p (model)
  (multiple-value-bind (bytes alignment count)
      (%host-descriptor-scalar-bounds
       model (host-model-kind-snapshots model) (%host-layout-ranges (host-model-layout model)))
    (and (%host-unsigned-plane-covers-p (host-model-sizes model) bytes)
         (%host-unsigned-plane-covers-p (host-model-alignments model) alignment)
         (%host-unsigned-plane-covers-p (host-model-descriptor-counts model) count)
         (%host-unsigned-plane-covers-p (host-model-descriptor-kinds model) (host-model-kind-count model))
         (%host-unsigned-plane-covers-p (host-model-future-stages model) (length (host-model-stages model))))))

(defmethod bind-object-model
    ((model host-object-model) layout object-start-bindings)
  (%with-private-object-model-preparation (model layout object-start-bindings)
  (%host-model model)
  (let ((installed-class (find-class 'simulator-installed-layout nil)))
    (unless (and installed-class (typep layout installed-class))
      (error "Not a simulator installed layout")))
  (let* ((parent-ranges (%host-layout-ranges layout))
         (bindings (coerce object-start-bindings 'vector)))
    (unless (= (length parent-ranges) (length bindings))
      (error "Object-start binding coverage mismatch"))
    ;; Construction-only EQ indexes make exact one-to-one coverage linear in
    ;; the number of routes.  No lookup table survives in the bound model.
    (let ((ranges-by-space (make-hash-table :test #'eq)))
      (dotimes (range-index (length parent-ranges))
        (let* ((range (aref parent-ranges range-index))
               (space (%simulator-layout-range-space range))
               (map (%simulator-layout-range-map range))
               (maps (or (gethash space ranges-by-space)
                         (setf (gethash space ranges-by-space)
                               (make-hash-table :test #'eq)))))
          (multiple-value-bind (old present-p) (gethash map maps)
            (declare (ignore old))
            (when present-p
              (error "Installed layout has duplicate space/map routes"))
            (setf (gethash map maps) :unmatched))))
      (dotimes (binding-index (length bindings))
        (let ((binding (aref bindings binding-index)))
          (unless (and (typep binding 'host-binding)
                       (eq model (host-binding-model binding)))
            (error "Foreign object-start binding"))
          (let ((maps (gethash (host-binding-space binding)
                               ranges-by-space)))
            (unless maps
              (error "Foreign object-start binding"))
            (multiple-value-bind (state present-p)
                (gethash (host-binding-metadata binding) maps)
              (unless present-p
                (error "Foreign object-start binding"))
              (unless (eq state :unmatched)
                (error "Duplicate object-start binding"))
              (setf (gethash (host-binding-metadata binding) maps)
                    :matched))))))
    (let ((total-bytes 0) (total-cells 0))
      (dotimes (index (length parent-ranges))
        (let* ((range (aref parent-ranges index))
               (base (%simulator-layout-range-base range))
               (limit (%simulator-layout-range-limit range))
               (map (%simulator-layout-range-map range)))
          (multiple-value-bind (map-base map-limit granularity)
              (%host-metadata-geometry map)
            (unless (and (integerp base) (integerp limit) (< base limit)
                         (<= map-base base) (<= limit map-limit)
                         (zerop (mod (- base map-base) granularity))
                         (zerop (mod (- limit base) granularity))
                         (zerop (mod total-bytes 8))
                         (zerop (mod base 8)))
              (error "Installed route and authoritative map geometry disagree"))
            (incf total-bytes (- limit base))
            (incf total-cells (ceiling (- limit base) granularity)))))
      (unless (and (typep total-bytes '(integer 1 #.most-positive-fixnum))
                   (typep total-cells '(integer 1 #.most-positive-fixnum)))
        (error "Hosted model extent is not representable"))
      ;; Each initialized representation occupies a distinct descriptor cell,
      ;; including old sources and unexposed copy destinations.  Cover every
      ;; installed cell before binding: a free destination then cannot exhaust
      ;; the live-count ceiling, regardless of reachability or collection scope.
      ;; This is an admission requirement, never an implicit capacity increase.
      (when (< (host-model-capacity model) total-cells)
        (error "Hosted representation capacity ~D is below required ~D"
               (host-model-capacity model) total-cells))
      (when (plusp (host-model-variant-capacity model))
        (when (< (host-model-variant-capacity model) total-cells)
          (error "Hosted variant capacity ~D is below one complete code row ~D"
                 (host-model-variant-capacity model) total-cells))
        ;; Group publication does only bounded fixnum arithmetic and writes to
        ;; existing records. Do not introduce retained boxed address arithmetic.
        (unless (typep #x3fffffffffff 'fixnum)
          (error "Hosted nonbase codes require 46-bit fixnums"))
        (dotimes (index (length parent-ranges))
          (let ((range (aref parent-ranges index)))
            (unless (and (typep (%simulator-layout-range-base range)
                                '(integer 0 #.most-positive-fixnum))
                         (typep (%simulator-layout-range-limit range)
                                '(integer 0 #.most-positive-fixnum)))
              (error "Hosted nonbase code rows require fixnum address bounds")))))
      (let* ((snapshot-data (multiple-value-list (%host-snapshot-kind-catalogue model)))
             (kind-snapshots (first snapshot-data))
             (description-snapshots (second snapshot-data))
             (scalar-bounds (multiple-value-list
                             (%host-descriptor-scalar-bounds model kind-snapshots parent-ranges)))
             (arena (make-array total-bytes :element-type '(unsigned-byte 8)
                                :initial-element 0))
             (words (make-array (ceiling total-bytes 8) :initial-element nil))
             (sizes (%host-make-unsigned-plane total-cells (first scalar-bounds)))
             (alignments (%host-make-unsigned-plane total-cells (second scalar-bounds)))
             (descriptor-kinds (%host-make-unsigned-plane total-cells (length kind-snapshots)))
             (generations (make-array total-cells :initial-element 0))
             (counts (%host-make-unsigned-plane total-cells (third scalar-bounds)))
             (header-bits (make-array total-cells :element-type '(unsigned-byte 8)
                                     :initial-element 0))
             (base-references (make-array total-cells))
             (base-pool (%make-host-base-reference-pool
                         :references base-references
                         :owners (make-array (length parent-ranges))))
             (variants (make-array (host-model-variant-capacity model)))
             (code-capacity (floor (host-model-variant-capacity model) total-cells))
             (hash-size (%host-next-power-of-two (max 4 (* 2 code-capacity))))
             (code-keys (make-array hash-size :initial-element -1))
             (code-rows (make-array hash-size :initial-element -1))
             (locations (make-array (host-model-location-capacity model)))
             (handles (make-array (host-model-handle-capacity model)))
             (stages (make-array (host-model-stage-capacity model)))
             (kind-count (host-model-kind-count model))
             (kinds (make-array kind-count))
             (bound
               (progn
                 (%begin-private-object-model-constructor)
                 (make-instance 'host-bound-object-model
                 :profile (host-model-profile model)
                 :capacity (host-model-capacity model)
                 :max-object-bytes (host-model-max-object-bytes model)
                 :variant-capacity (host-model-variant-capacity model)
                 :location-capacity (host-model-location-capacity model)
                 :handle-capacity (host-model-handle-capacity model)
                 :stage-capacity (host-model-stage-capacity model)
                 :external-staging-only-p (host-model-external-staging-only-p model)
                 :max-interior-displacement
                 (host-model-max-interior-displacement model)
                 :tag-capacity (host-model-tag-capacity model)
                 :kind-capacity (host-model-kind-capacity model)
                 :slot-capacity (host-model-slot-capacity model)
                 :kinds kinds :kind-count kind-count
                 :kind-snapshots kind-snapshots :description-snapshots description-snapshots
                 :layout layout
                 :bindings bindings :arena arena :words words
                 :sizes sizes :alignments alignments
                 :descriptor-kinds descriptor-kinds
                 :descriptor-generations generations
                 :descriptor-counts counts :base-references base-pool
                 :header-bits header-bits
                 :metadata-family (host-model-metadata-family model)
                 :metadata-fields (copy-list (host-model-metadata-fields model))
                 :variants variants
                 :variant-code-keys code-keys
                 :variant-code-rows code-rows
                 :locations locations :handles handles :stages stages
                 :stage-receipts (make-array total-cells :initial-element 0)
                 :future-stages (%host-make-unsigned-plane total-cells (length stages))
                 :bound-p t))))
        (%acknowledge-private-object-model-constructor bound)
        (replace kinds (host-model-kinds model) :end2 kind-count)
        (let ((routes (make-array (length parent-ranges)))
              (descriptor-offset 0) (arena-offset 0))
          (dotimes (index (length parent-ranges))
            (let* ((parent (aref parent-ranges index))
                   (base (%simulator-layout-range-base parent))
                   (limit (%simulator-layout-range-limit parent))
                   (map (%simulator-layout-range-map parent)))
              (multiple-value-bind (map-base map-limit granularity)
                  (%host-metadata-geometry map)
                (declare (ignore map-base map-limit))
                (let* ((cell-count (ceiling (- limit base) granularity))
                       (route
                         (%make-host-route
                          :parent parent
                          :space (%simulator-layout-range-space parent) :map map
                          :base base :limit limit :granularity granularity
                          :cell-count cell-count
                          :descriptor-offset descriptor-offset
                          :arena-offset arena-offset
                          :generation (%simulator-layout-range-generation parent))))
                  (setf (aref routes index) route)
                  (setf (aref (host-base-reference-pool-owners base-pool) index)
                        (%make-host-base-reference-owner
                         :pool base-pool :model bound :base base :limit limit
                         :granularity granularity :descriptor-offset descriptor-offset
                         :count cell-count :index index))
                  (incf descriptor-offset cell-count)
                  (incf arena-offset (- limit base))))))
          (setf (host-model-routes bound) routes))
        (let ((budget (%host-stage-byte-budget bound)))
          (dotimes (index (length stages))
            (setf (aref stages index)
                  (%make-host-stage
                   :model bound :pool-index index :free-next (host-model-free-stages bound)
                   :bytes (make-array budget :element-type '(unsigned-byte 8) :initial-element 0)
                   :words (make-array (ceiling budget 8) :initial-element nil)))
            (setf (host-model-free-stages bound) (aref stages index))))
        ;; Large stage payloads are acquired before millions of small immutable
        ;; encodings occupy fragmented holes on a nonmoving host. Capacity and
        ;; byte/word geometry are unchanged; no GC or reclamation is requested.
        (loop for owner across (host-base-reference-pool-owners base-pool) do
          (let ((compact-p (%host-base-owner-compact-p owner))
                (offset (host-base-reference-owner-descriptor-offset owner)))
            (dotimes (cell (host-base-reference-owner-count owner))
              (setf (aref base-references (+ offset cell))
                    (%host-make-base-reference owner cell compact-p)))))
        (dotimes (index (length variants))
          ;; Mutated exactly once, before first publication by REBUILD-REFERENCE.
          (setf (aref variants index)
                (%make-host-reference :model bound :descriptor -1 :address 0
                                      :kind :unpublished)))
        (dotimes (index (length locations))
          (setf (aref locations index) (%make-host-location :model bound)))
        (dotimes (index (length handles))
          (let ((handle (%make-host-handle :model bound :pool-index index
                                         :free-next (host-model-free-handles bound))))
            (setf (aref handles index) handle (host-model-free-handles bound) handle)))
        (%finish-private-object-model bound))))))

;;; Dense descriptor/address helpers -----------------------------------------

(defun %host-descriptor-kind (model descriptor)
  (let ((encoded (aref (host-model-descriptor-kinds model) descriptor)))
    (unless (<= 0 encoded (host-model-kind-count model))
      (error "Invalid hosted descriptor kind index"))
    (unless (zerop encoded)
      (aref (host-model-kind-snapshots model) (1- encoded)))))

(defun (setf %host-descriptor-kind) (kind model descriptor)
  (when kind
    (let ((index (host-object-kind-description-index kind)))
      (unless (and (typep index 'fixnum) (<= 0 index) (< index (host-model-kind-count model))
                   (eq kind (aref (host-model-kind-snapshots model) index)))
        (error "Foreign hosted descriptor kind"))))
  (setf (aref (host-model-descriptor-kinds model) descriptor)
        (if kind (1+ (host-object-kind-description-index kind)) 0))
  kind)

(defun %host-future-stage (model descriptor)
  (let ((encoded (aref (host-model-future-stages model) descriptor)))
    (unless (<= 0 encoded (length (host-model-stages model)))
      (error "Invalid hosted future stage index"))
    (unless (zerop encoded)
      (aref (host-model-stages model) (1- encoded)))))

(defun (setf %host-future-stage) (stage model descriptor)
  (when stage
    (let ((index (host-staged-object-pool-index stage)))
      (unless (and (eq model (host-staged-object-model stage))
                   (typep index 'fixnum) (<= 0 index) (< index (length (host-model-stages model)))
                   (eq stage (aref (host-model-stages model) index)))
        (error "Foreign hosted future stage"))))
  (setf (aref (host-model-future-stages model) descriptor)
        (if stage (1+ (host-staged-object-pool-index stage)) 0))
  stage)

(defun %host-refresh-route (route)
  (let ((parent (host-route-parent route)))
    (setf (host-route-space route) (%simulator-layout-range-space parent)
          (host-route-map route) (%simulator-layout-range-map parent)
          (host-route-generation route) (%simulator-layout-range-generation parent)))
  route)

(defun %host-route-at-address (model address)
  (when (integerp address)
    (loop for route across (host-model-routes model)
          when (and (<= (host-route-base route) address)
                    (< address (host-route-limit route)))
            do (return (%host-refresh-route route)))))

(defun %host-descriptor-index-at-start (route address)
  (when (and (<= (host-route-base route) address)
             (< address (host-route-limit route))
             (zerop (mod (- address (host-route-base route))
                         (host-route-granularity route))))
    (+ (host-route-descriptor-offset route)
       (floor (- address (host-route-base route))
              (host-route-granularity route)))))

(defun %host-descriptor-active-p (model descriptor)
  (and (integerp descriptor) (<= 0 descriptor)
       (< descriptor (length (host-model-sizes model)))
       (plusp (aref (host-model-sizes model) descriptor))))

(defun %host-base-reference-by-index (model descriptor)
  (and (integerp descriptor) (<= 0 descriptor)
       (< descriptor (length (host-model-base-references model)))
       (aref (host-model-base-references model) descriptor)))

(defun %host-base-reference-at-address (model address)
  (let ((route (%host-route-at-address model address)))
    (and route
         (let ((descriptor (%host-descriptor-index-at-start route address)))
           (and descriptor
                (%host-base-reference-by-index model descriptor))))))

(defun %host-descriptor-start (model descriptor)
  (let ((reference (%host-base-reference-by-index model descriptor)))
    (and reference (host-reference-address reference))))

(defun %host-arena-byte-index (route address)
  (+ (host-route-arena-offset route) (- address (host-route-base route))))

(defun %host-arena-byte-index-at-address (model address)
  (let ((route (%host-route-at-address model address)))
    (unless route (error "Address is outside installed model routes"))
    (%host-arena-byte-index route address)))

(defun %host-arena-word-index-at-address (model address)
  (let ((byte-index (%host-arena-byte-index-at-address model address)))
    (unless (zerop (mod byte-index 8))
      (error "Reference word address is not aligned"))
    (floor byte-index 8)))

(defun %host-map-start-value-p (value address)
  (or (eql value 1) (eql value t) (eql value address)))

(defun %host-route-start-p (route address)
  (%host-map-start-value-p (metadata-ref (host-route-map route) address) address))

(defun %host-canonical-start-from-route (model route address)
  ;; Interior reference forms were admitted with this displacement bound.  The
  ;; lookup reads only the installed authoritative map and cannot become a
  ;; second writable allocation directory.
  (multiple-value-bind (map-base map-limit granularity)
      (%host-metadata-geometry (host-route-map route))
    (declare (ignore map-limit))
    (let* ((aligned (+ map-base
                       (* (floor (- address map-base) granularity)
                          granularity)))
           (minimum (max (host-route-base route)
                         (- aligned
                            (* (ceiling
                                (host-model-max-interior-displacement model)
                                granularity)
                               granularity)))))
      (loop for candidate from aligned downto minimum by granularity
            when (%host-route-start-p route candidate)
              do (return candidate)))))

(defun %host-reference-form-valid-p (reference start size)
  (let ((address (host-reference-address reference))
        (kind (host-reference-kind reference))
        (displacement (host-reference-displacement reference)))
    (and (integerp displacement) (<= 0 displacement)
         (= address (+ start displacement))
         (< displacement size)
         (case kind
           (:base (and (zerop displacement)
                       (zerop (host-reference-tag reference))))
           (:interior (zerop (host-reference-tag reference)))
           (:tagged-base (zerop displacement))
           (:tagged-interior (plusp displacement))
           (otherwise nil)))))

(defun %host-base-encoding-descriptor (model reference)
  (when (and (valid-reference-p model reference)
             (eq (host-reference-kind reference) :base))
    (let* ((descriptor (host-reference-descriptor reference))
           (base (%host-base-reference-by-index model descriptor)))
      (and (eq reference base)
           (%host-route-at-address model (host-reference-address reference))
           descriptor))))

(defun %host-unpublished-base-descriptor (model reference)
  (let ((descriptor (%host-base-encoding-descriptor model reference)))
    (and descriptor (%host-descriptor-active-p model descriptor) descriptor)))

(defun %host-future-span-p (model route address size owner)
  (let ((first (%host-descriptor-index-at-start route address))
        (count (ceiling size (host-route-granularity route))))
    (and first (<= size (- (host-route-limit route) address))
         (loop for index from first below (+ first count) always
           (eq owner (%host-future-stage model index))))))

(defun simulator-reference-address (reference)
  "Pure hosted reference decoder used by the installed address-space route."
  (and (typep reference 'host-reference)
       (host-reference-address reference)))

(defmethod bound-object-model-layout ((model host-bound-object-model))
  (%host-bound-model model)
  (host-model-layout model))

(defun %simulator-model-layout (model)
  (and (typep model 'host-bound-object-model)
       (host-model-layout model)))

;;; References and object facts ----------------------------------------------

(defmethod valid-reference-p ((model host-object-model) value)
  (and (typep value 'host-reference)
       (eq model (host-reference-model value))))

(defmethod reference-encoding-address ((model host-object-model) value)
  (cond
    ((valid-reference-p model value)
     (let ((address (host-reference-address value))
           (index (host-reference-descriptor value))
           (displacement (host-reference-displacement value))
           (tag (host-reference-tag value)))
       (if (and (typep address '(integer 0 #.most-positive-fixnum))
                (typep index 'fixnum) (<= 0 index)
                ;; Immutable installed syntax domain survives pool retirement.
                (let* ((pool (%host-model-base-reference-pool model))
                       (owners (and pool (host-base-reference-pool-owners pool)))
                       (last (and owners (plusp (length owners))
                                  (aref owners (1- (length owners))))))
                  ;; Installed owners are frozen in contiguous descriptor order.
                  ;; The final endpoint is the same old vector-length domain,
                  ;; without retaining that vector or scanning physical routes.
                  (and last (< index (+ (host-base-reference-owner-descriptor-offset last)
                                       (host-base-reference-owner-count last)))))
                (typep displacement '(integer 0 #.most-positive-fixnum))
                (< displacement most-positive-fixnum)
                (<= displacement address) (<= displacement (host-model-max-interior-displacement model))
                (typep tag '(integer 0 #.most-positive-fixnum))
                (<= tag (host-model-tag-capacity model))
                ;; Match the bounded reconstruction domains, so formatting an
                ;; invalid raw encoding cannot manufacture a bignum descriptor.
                (case (host-reference-kind value)
                  (:base t)
                  (:interior (and (plusp displacement) (< displacement #x10000000)))
                  (:tagged-base (and (plusp tag) (< tag #x10000)))
                  (:tagged-interior (and (plusp tag) (< tag #x1000)
                                         (plusp displacement) (< displacement #x100000)))
                  (otherwise nil))
                (%host-reference-form-valid-p value (- address displacement) (1+ displacement)))
           (values address t) (values nil nil))))
    ((%host-admitted-immediate-value-p value) (values nil t))
    (t (values nil nil))))

(defmethod normalize-reference-at-start
    ((model host-object-model) reference canonical-start saved-size)
  (multiple-value-bind (address valid) (reference-encoding-address model reference)
    (multiple-value-bind (base valid-base) (reference-encoding-address model canonical-start)
      (unless (and (eq valid t) address (eq valid-base t) base
                   (eq :base (host-reference-kind canonical-start))
                   (typep saved-size '(integer 1 #.most-positive-fixnum))
                   (<= saved-size (host-model-max-object-bytes model))
                   (<= base address) (< (- address base) saved-size)
                   (= (host-reference-descriptor reference) (host-reference-descriptor canonical-start))
                   (%host-reference-form-valid-p reference base saved-size))
        (return-from normalize-reference-at-start (values nil nil nil)))
      (values canonical-start
              (case (host-reference-kind reference)
                (:base 0)
                (:interior (+ #x10000000 (host-reference-displacement reference)))
                (:tagged-base (+ #x20000000 (host-reference-tag reference)))
                (:tagged-interior (+ #x30000000 (ash (host-reference-tag reference) 20)
                                     (host-reference-displacement reference))))
              t))))

(defmethod normalize-reference ((model host-object-model) reference)
  (%host-bound-model model)
  (unless (valid-reference-p model reference)
    (error "Immediate or foreign reference"))
  (let* ((address (host-reference-address reference))
         (route (%host-route-at-address model address))
         (start (and route (%host-canonical-start-from-route model route address)))
         (descriptor (and start (%host-descriptor-index-at-start route start))))
    (unless (and descriptor (%host-descriptor-active-p model descriptor)
                 (= descriptor (host-reference-descriptor reference))
                 (%host-reference-form-valid-p
                  reference start (aref (host-model-sizes model) descriptor)))
      (error "Stale or corrupt hosted reference"))
    (multiple-value-bind (base form valid)
        (normalize-reference-at-start model reference (%host-base-reference-by-index model descriptor)
                                     (aref (host-model-sizes model) descriptor))
      (unless (eq valid t) (error "Malformed hosted reference format"))
      (values base form))))

(defun %host-decode-reference-descriptor (descriptor)
  (cond ((eql descriptor 0) (values :base 0 0))
        ((and (integerp descriptor)
              (<= #x10000000 descriptor) (< descriptor #x20000000))
         (values :interior 0 (- descriptor #x10000000)))
        ((and (integerp descriptor)
              (<= #x20000000 descriptor) (< descriptor #x30000000))
         (values :tagged-base (logand descriptor #xffff) 0))
        ((and (integerp descriptor)
              (<= #x30000000 descriptor) (< descriptor #x40000000))
         (let ((payload (- descriptor #x30000000)))
           (values :tagged-interior
                   (ldb (byte 12 20) payload)
                   (logand payload (1- (ash 1 20))))))
        (t (error "Malformed reference reconstruction descriptor"))))

(defun %host-variant-code (kind tag displacement)
  (+ (case kind
       (:interior 1) (:tagged-base 2) (:tagged-interior 3)
       (otherwise 0))
     (ash tag 2) (ash displacement 18)))

(defun %host-variant-code-slot (keys code)
  (let* ((mask (1- (length keys)))
         (initial (logand (logxor code (ash code -18)) mask)))
    (dotimes (probe (length keys))
      (let* ((slot (logand (+ initial probe) mask))
             (seen (aref keys slot)))
        (when (or (= seen -1) (= seen code))
          (return-from %host-variant-code-slot slot))))
    nil))

(defun %host-find-or-publish-variant
    (model descriptor kind tag displacement)
  ;; This profile is serialized. Row filling invokes no client callback or
  ;; collection entry and allocates no representation storage. A partial row
  ;; is never directory-visible; this is not target CLOS/allocation admission.
  (when (host-model-variant-publishing-p model)
    (error "Reference encoding row publication is already active"))
  (let* ((code (%host-variant-code kind tag displacement))
         (keys (host-model-variant-code-keys model))
         (rows (host-model-variant-code-rows model))
         (variants (host-model-variants model))
         (slot (%host-variant-code-slot keys code)))
    (unless slot (error "Reference code directory exhausted"))
    (if (/= (aref keys slot) -1)
        (aref variants (+ (aref rows slot) descriptor))
        (let* ((start (host-model-variant-count model))
               (bases (host-model-base-references model))
               (cells (length bases)))
          ;; Check the whole row before changing any record/count/directory.
          ;; Keys has >=2*FLOOR(H/C) entries, so admitted rows never fill it.
          (when (> cells (- (length variants) start))
            (error "Reference encoding code-row capacity exhausted"))
          (setf (host-model-variant-publishing-p model) t)
          (unwind-protect
               (progn
                 (loop for route across (host-model-routes model)
                       do (let ((first (host-route-descriptor-offset route))
                                (limit (host-route-limit route)))
                            (dotimes (local (host-route-cell-count route))
                              (let* ((index (+ first local))
                                     (address (host-reference-address
                                               (aref bases index))))
                                ;; Skip only a permanently impossible offset,
                                ;; never an inactive/reserve/currently small cell.
                                ;; The subtraction also proves ADDRESS+DISPLACEMENT
                                ;; fits the admitted fixnum address domain.
                                (when (< displacement (- limit address))
                                  (let ((reference (aref variants (+ start index))))
                                    (setf (host-reference-descriptor reference) index
                                          (host-reference-address reference)
                                          (+ address displacement)
                                          (host-reference-kind reference) kind
                                          (host-reference-tag reference) tag
                                          (host-reference-displacement reference)
                                          displacement)))))))
                 ;; All records are ready. These non-failing writes publish one
                 ;; canonical code atomically with respect to admitted callers.
                 (setf (aref rows slot) start
                       (host-model-variant-count model) (+ start cells)
                       (aref keys slot) code)
                 (aref variants (+ start descriptor)))
            (setf (host-model-variant-publishing-p model) nil))))))

(defmethod rebuild-reference
    ((model host-object-model) new-start descriptor)
  (%host-bound-model model)
  (let ((descriptor-index (%host-base-encoding-descriptor model new-start)))
    (unless descriptor-index
      (error "Reference rebuild destination is not a canonical base encoding"))
    (multiple-value-bind (kind tag displacement)
        (%host-decode-reference-descriptor descriptor)
      (let* ((stage (%host-future-stage model descriptor-index))
             (size (if stage
                       (if (eql (host-staged-object-future-address stage)
                                (host-reference-address new-start))
                           (host-staged-object-size stage) 0)
                       (aref (host-model-sizes model) descriptor-index))))
        (unless (and (< displacement size)
                     (<= displacement
                         (host-model-max-interior-displacement model))
                     (case kind
                       (:base (and (zerop tag) (zerop displacement)))
                       (:interior (and (zerop tag) (plusp displacement)))
                       (:tagged-base
                        (and (plusp tag)
                             (<= tag (host-model-tag-capacity model))
                             (zerop displacement)))
                       (:tagged-interior
                        (and (plusp tag)
                             (<= tag (host-model-tag-capacity model))
                             (plusp displacement)))
                       (otherwise nil)))
          (error "Reference descriptor is outside the admitted domain"))
        (if (eq kind :base)
            new-start
            (%host-find-or-publish-variant
             model descriptor-index kind tag displacement))))))

(defmethod reference-address ((model host-object-model) start)
  (%host-bound-model model)
  (unless (%host-base-encoding-descriptor model start)
    (error "Reference-address requires an admitted canonical base encoding"))
  (host-reference-address start))

(defun %host-normalized-descriptor-index (model start)
  (multiple-value-bind (base descriptor) (normalize-reference model start)
    (declare (ignore descriptor))
    (host-reference-descriptor base)))

(defmethod object-size ((model host-object-model) start)
  (aref (host-model-sizes model) (%host-normalized-descriptor-index model start)))

(defmethod object-alignment ((model host-object-model) start)
  (aref (host-model-alignments model)
        (%host-normalized-descriptor-index model start)))

(defmethod object-kind ((model host-object-model) start)
  (%host-kind-allocation-token
   model (%host-descriptor-kind model (%host-normalized-descriptor-index model start))))

(defmethod object-kind-descriptor ((model host-object-model) kind)
  (%host-kind-allocation-token model (%host-kind-description! model kind)))

(defmethod reference-encoding-equal-p
    ((model host-object-model) left right)
  (%host-model model)
  (eql left right))

(defmethod reference-equal ((model host-object-model) left right)
  (cond ((and (not (valid-reference-p model left))
              (not (valid-reference-p model right)))
         (eql left right))
        ((or (not (valid-reference-p model left))
             (not (valid-reference-p model right))) nil)
        (t
         (multiple-value-bind (left-base left-descriptor)
             (normalize-reference model left)
           (declare (ignore left-descriptor))
           (multiple-value-bind (right-base right-descriptor)
               (normalize-reference model right)
             (declare (ignore right-descriptor))
             (eq left-base right-base))))))

;;; Object initialization, payload and copy ----------------------------------

(defun %host-kind-size-count (kind size)
  (let ((rule (host-object-kind-description-size-rule kind)))
    (if (typep rule 'host-variable-size-rule)
        (let* ((header (host-variable-size-rule-header-bytes rule))
               (element (host-variable-size-rule-element-bytes rule))
               (payload (- size header)))
          (if (and (>= payload 0) (zerop (mod payload element)))
              (let ((count (floor payload element)))
                (values
                 (and (>= count
                          (host-variable-size-rule-minimum-elements rule))
                      (or (null
                           (host-variable-size-rule-maximum-elements rule))
                          (<= count
                              (host-variable-size-rule-maximum-elements rule))))
                 count))
              (values nil 0)))
        (values (= size (%host-positive-rule-value rule kind "size")) 0))))

(defun %host-kind-offsets-fit-p (kind size)
  (let ((strong (host-object-kind-description-strong-layout kind)))
    (and
     (if (typep strong 'host-indexed-layout)
         (<= (host-indexed-layout-base-offset strong) size)
         (loop for slot across strong
               always (<= (host-slot-description-offset slot) (- size 8))))
     (loop for description across
           (host-object-kind-description-weak-descriptions kind)
           always (<= (host-weak-location-description-offset description)
                      (- size 8)))
     (loop for description across
           (host-object-kind-description-ephemeron-descriptions kind)
           always (and (<= (host-ephemeron-description-key-offset description)
                           (- size 8))
                       (<= (host-ephemeron-description-value-offset description)
                           (- size 8)))))))

(defmethod object-allocation-rejection
    ((model host-object-model) descriptor bytes alignment)
  ;; Rule interpretation belongs to the bound model.
  (%host-bound-model model)
  (let ((kind (%host-kind-description! model descriptor)))
    (unless (handler-case
                (and (<= bytes (host-model-max-object-bytes model))
                     (%host-kind-size-count kind bytes)
                     (%host-kind-offsets-fit-p kind bytes))
              (error () nil))
      (return-from object-allocation-rejection :invalid-size))
    (unless (handler-case
                (let ((required
                        (%host-positive-rule-value
                         (host-object-kind-description-alignment-rule kind)
                         kind "alignment")))
                  (and (%host-positive-power-of-two-p required)
                       (>= alignment required)))
              (error () nil))
      (return-from object-allocation-rejection :invalid-alignment))
    nil))

(defun %host-clear-object-planes (model route address size)
  (let ((byte-start (%host-arena-byte-index route address))
        (word-start (%host-arena-word-index-at-address model address)))
    (fill (host-model-arena model) 0 :start byte-start :end (+ byte-start size))
    (fill (host-model-words model) nil :start word-start
          :end (+ word-start (ceiling size 8)))))

(defun %host-initialize-conditional-values (model descriptor kind)
  (let* ((start (%host-descriptor-start model descriptor))
         (word-start (%host-arena-word-index-at-address model start)))
    (loop for description across
          (host-object-kind-description-weak-descriptions kind)
          do (setf (aref (host-model-words model)
                         (+ word-start
                            (floor
                             (host-weak-location-description-offset description)
                             8)))
                   (host-weak-location-description-cleared-value description)))
    (loop for description across
          (host-object-kind-description-ephemeron-descriptions kind)
          do (setf (aref (host-model-words model)
                         (+ word-start
                            (floor
                             (host-ephemeron-description-key-offset description)
                             8)))
                   (host-ephemeron-description-cleared-key description)
                   (aref (host-model-words model)
                         (+ word-start
                            (floor
                             (host-ephemeron-description-value-offset description)
                             8)))
                   (host-ephemeron-description-cleared-value description)))))

(defmethod initialize-object
    ((model host-object-model) address kind size descriptor)
  (%host-bound-model model)
  (unless (and (integerp address) (integerp size) (plusp size))
    (error "Invalid hosted object address/size"))
  (let* ((kind-description (%host-kind-description! model kind))
         (alignment
           (%host-positive-rule-value
            (host-object-kind-description-alignment-rule kind-description)
            kind-description "alignment"))
         (route (%host-route-at-address model address))
         (descriptor-index
           (and route (%host-descriptor-index-at-start route address))))
    (multiple-value-bind (valid-size-p element-count)
        (%host-kind-size-count kind-description size)
      (unless (and valid-size-p
                   (typep descriptor 'host-object-kind-description)
                   (eq (gethash descriptor (host-model-description-snapshots model))
                       kind-description)
                   (%host-positive-power-of-two-p alignment)
                   (zerop (mod address alignment))
                   route descriptor-index
                   (zerop (mod (- address (host-route-base route))
                               (host-route-granularity route)))
                   (<= (+ address size) (host-route-limit route))
                   (<= size (host-model-max-object-bytes model))
                   (zerop (aref (host-model-sizes model) descriptor-index))
                   (not (%host-route-start-p route address))
                   (%host-future-span-p model route address size nil)
                   (< (host-model-live-count model)
                      (host-model-capacity model))
                   (%host-kind-offsets-fit-p kind-description size))
        (error "Invalid hosted object initialization"))
      (let ((old-generation
              (aref (host-model-descriptor-generations model)
                    descriptor-index)))
        (when (= old-generation most-positive-fixnum)
          (error "Hosted object generation exhausted"))
        ;; All failure checks precede these bounded non-failing writes.
        (%host-clear-object-planes model route address size)
        (%host-publish-representation model descriptor-index kind-description
                                      size alignment element-count (1+ old-generation))
        (%host-initialize-conditional-values
         model descriptor-index kind-description)
        (%host-base-reference-by-index model descriptor-index)))))

(defun %host-publish-representation (model index kind size alignment count generation)
  ;; Initialization and future installation share the same descriptor ABI.
  (setf (aref (host-model-stage-receipts model) index) 0
        (aref (host-model-header-bits model) index) 0
        (aref (host-model-alignments model) index) alignment
        (%host-descriptor-kind model index) kind
        (aref (host-model-descriptor-counts model) index) count
        (aref (host-model-descriptor-generations model) index) generation
        ;; Representation existence last; Clamsara publishes the start map.
        (aref (host-model-sizes model) index) size)
  (incf (host-model-live-count model)))

(defun %host-active-destination-descriptor (model destination)
  (cond ((valid-reference-p model destination)
         (%host-unpublished-base-descriptor model destination))
        ((integerp destination)
         (let ((reference (%host-base-reference-at-address model destination)))
           (and reference (%host-unpublished-base-descriptor model reference))))
        (t nil)))

(defmethod copy-object-representation
    ((model host-object-model) source destination)
  (%host-bound-model model)
  (let* ((source-descriptor (%host-normalized-descriptor-index model source))
         (destination-descriptor
           (%host-active-destination-descriptor model destination)))
    (unless destination-descriptor
      (error "Invalid copy destination"))
    (let* ((source-size (aref (host-model-sizes model) source-descriptor))
           (destination-size
             (aref (host-model-sizes model) destination-descriptor))
           (source-kind
             (%host-descriptor-kind model source-descriptor))
           (destination-kind
             (%host-descriptor-kind model destination-descriptor)))
      (unless (and (= source-size destination-size)
                   (eq source-kind destination-kind))
        (error "Copy source and destination representations disagree"))
      ;; Offered physical bits declare :CLEAR on representation copying.
      ;; Logical metadata transfer, when admitted, establishes them afterwards.
      (setf (aref (host-model-header-bits model) destination-descriptor) 0)
      (let* ((source-start (%host-descriptor-start model source-descriptor))
             (destination-start
               (%host-descriptor-start model destination-descriptor))
             (source-byte (%host-arena-byte-index-at-address model source-start))
             (destination-byte
               (%host-arena-byte-index-at-address model destination-start))
             (source-word
               (%host-arena-word-index-at-address model source-start))
             (destination-word
               (%host-arena-word-index-at-address model destination-start)))
        ;; Explicit memmove order; no temporary object is allocated.
        (if (< source-byte destination-byte)
            (loop for index downfrom (1- source-size) to 0
                  do (setf (aref (host-model-arena model)
                                 (+ destination-byte index))
                           (aref (host-model-arena model)
                                 (+ source-byte index))))
            (dotimes (index source-size)
              (setf (aref (host-model-arena model)
                          (+ destination-byte index))
                    (aref (host-model-arena model)
                          (+ source-byte index)))))
        (let ((words (ceiling source-size 8)))
          (if (< source-word destination-word)
              (loop for index downfrom (1- words) to 0
                    do (setf (aref (host-model-words model)
                                   (+ destination-word index))
                             (aref (host-model-words model)
                                   (+ source-word index))))
              (dotimes (index words)
                (setf (aref (host-model-words model)
                            (+ destination-word index))
                      (aref (host-model-words model)
                            (+ source-word index)))))))
      destination)))

(defun host-object-payload-read (model start offset)
  (%host-bound-model model)
  (let* ((descriptor (%host-normalized-descriptor-index model start))
         (size (aref (host-model-sizes model) descriptor)))
    (unless (and (integerp offset) (<= 0 offset) (< offset size))
      (error "Hosted payload offset is out of bounds"))
    (aref (host-model-arena model)
          (+ (%host-arena-byte-index-at-address
              model (%host-descriptor-start model descriptor))
             offset))))

(defun host-object-payload-write (model start offset value)
  (%host-bound-model model)
  (unless (typep value '(unsigned-byte 8))
    (error "Hosted payload byte is invalid"))
  (let* ((descriptor (%host-normalized-descriptor-index model start))
         (size (aref (host-model-sizes model) descriptor)))
    (unless (and (integerp offset) (<= 0 offset) (< offset size))
      (error "Hosted payload offset is out of bounds"))
    (setf (aref (host-model-arena model)
                (+ (%host-arena-byte-index-at-address
                    model (%host-descriptor-start model descriptor))
                   offset))
          value)))

;;; Borrowed locations --------------------------------------------------------

(defun %host-borrow-location
    (model descriptor generation word-index identity strength
     &optional stage stage-generation conditional-ordinal)
  (let ((location
          (loop for candidate across (host-model-locations model)
                unless (host-reference-location-active candidate)
                  do (return candidate))))
    (unless location (error "Borrowed reference-location capacity exhausted"))
    (setf (host-reference-location-descriptor location) descriptor
          (host-reference-location-generation location) generation
          (host-reference-location-word-index location) word-index
          (host-reference-location-identity location) identity
          (host-reference-location-strength location) strength
          (host-reference-location-stage location) stage
          (host-reference-location-stage-generation location) stage-generation
          (host-reference-location-conditional-ordinal location) conditional-ordinal
          (host-reference-location-active location) t)
    (when stage (incf (host-staged-object-borrows stage)))
    location))

(defun %host-release-location (location)
  (when (host-reference-location-stage location)
    (decf (host-staged-object-borrows (host-reference-location-stage location))))
  (setf (host-reference-location-active location) nil
        (host-reference-location-stage location) nil
        (host-reference-location-conditional-ordinal location) nil)
  (values))

(defun %host-descriptor-published-p (model descriptor)
  (and (%host-descriptor-active-p model descriptor)
       (let* ((start (%host-descriptor-start model descriptor))
              (route (%host-route-at-address model start)))
         (and route (%host-route-start-p route start)))))

(defun %host-validate-location (model location)
  (%host-bound-model model)
  (unless (and (typep location 'host-reference-location)
               (eq model (host-reference-location-model location))
               (host-reference-location-active location))
    (error "Invalid or expired borrowed reference location"))
  (let ((stage (host-reference-location-stage location)))
    (if stage
        (unless (and (typep stage 'host-staged-object)
                     (eq model (host-staged-object-model stage))
                     (eq :active (host-staged-object-state stage))
                     (= (host-reference-location-stage-generation location)
                        (host-staged-object-generation stage)))
          (error "Stale staged reference location"))
        (let ((descriptor (host-reference-location-descriptor location)))
          (unless (and (%host-descriptor-published-p model descriptor)
                       (= (host-reference-location-generation location)
                          (aref (host-model-descriptor-generations model)
                                descriptor)))
            (error "Stale object reference location")))))
  location)

(defun %host-location-value (location)
  (let ((stage (host-reference-location-stage location))
        (index (host-reference-location-word-index location)))
    (if stage
        (aref (%host-stage-word-storage stage) (+ (%host-stage-word-offset stage) index))
        (aref (host-model-words (host-reference-location-model location))
              index))))

;; Private modelling helper: a validated borrowed object location's byte
;; address, derived from its owning descriptor's authoritative start.  This is
;; the same base+word-offset reconstruction used for relocation; it is not a
;; second allocation map.  Only for use under an existing stop, on a location
;; the caller already holds.
(defun %host-location-object-address (model location)
  (%host-validate-location model location)
  (when (host-reference-location-stage location)
    (error "An unpublished staged location has no ordinary field address"))
  (let* ((descriptor (host-reference-location-descriptor location))
         (start (%host-descriptor-start model descriptor)))
    (unless (integerp start)
      (error "Reference location has no authoritative start"))
    (+ start
       (* 8 (- (host-reference-location-word-index location)
               (%host-arena-word-index-at-address model start))))))

(defmethod reference-location-object-address
    ((model host-object-model) location)
  (%host-location-object-address model location))

(defmethod describe-reference-location ((model host-object-model) location)
  (%host-bound-model model)
  (%host-validate-location model location)
  (when (host-reference-location-stage location)
    (error "An unpublished staged location has no ordinary source identity"))
  (unless (member (host-reference-location-strength location)
                  '(:strong :weak :ephemeron-key :ephemeron-value))
    (error "Location is not a managed reference field"))
  (values (%host-descriptor-start
           model (host-reference-location-descriptor location))
          (host-reference-location-generation location)
          (host-reference-location-strength location)
          (host-reference-location-identity location)
          (let ((hash
                  (if (eq :strong (host-reference-location-strength location))
                      (- (host-reference-location-word-index location)
                         (%host-arena-word-index-at-address
                          model (%host-descriptor-start
                                 model (host-reference-location-descriptor location))))
                      (host-reference-location-conditional-ordinal location))))
            (unless (and (typep hash 'fixnum) (<= 0 hash))
              (error "Location has no admitted descriptor key hash"))
            hash)))

(defmethod call-with-ephemeron-companion
    ((model host-object-model) location function)
  (%host-bound-model model)
  (%host-validate-location model location)
  (unless (and (null (host-reference-location-stage location))
               (member (host-reference-location-strength location)
                       '(:ephemeron-key :ephemeron-value))
               (%traversal-visitor-p function))
    (error "Not a protected ordinary ephemeron half or callable callback"))
  (let* ((descriptor (host-reference-location-descriptor location))
         (kind (%host-descriptor-kind model descriptor))
         (ordinal (host-reference-location-conditional-ordinal location))
         (weak-count (length (host-object-kind-description-weak-descriptions kind)))
         (pairs (host-object-kind-description-ephemeron-descriptions kind))
         (index (and (typep ordinal 'fixnum) (- ordinal weak-count))))
    (unless (and index (<= 0 index) (< index (length pairs)))
      (error "Invalid ephemeron descriptor ordinal"))
    (let* ((description (aref pairs index))
           (key-p (eq :ephemeron-key (host-reference-location-strength location)))
           (own-offset (if key-p (host-ephemeron-description-key-offset description)
                           (host-ephemeron-description-value-offset description)))
           (opposite-offset (if key-p (host-ephemeron-description-value-offset description)
                                (host-ephemeron-description-key-offset description))))
      (unless (and (eql (host-reference-location-identity location)
                        (host-ephemeron-description-identity description))
                   (= (host-reference-location-word-index location)
                      (%host-object-word-index model descriptor own-offset)))
        (error "Substituted ephemeron descriptor"))
      (let ((opposite (%host-borrow-location
                       model descriptor (host-reference-location-generation location)
                       (%host-object-word-index model descriptor opposite-offset)
                       (host-reference-location-identity location)
                       (if key-p :ephemeron-value :ephemeron-key) nil nil ordinal)))
        (unwind-protect (visit-borrowed-reference-location function opposite) (%host-release-location opposite)))))
  :present)

(defun %host-conditional-kind (model source)
  (if (typep source 'host-staged-object)
      (host-staged-object-kind (%host-validate-active-stage model source))
      (%host-descriptor-kind model (%host-normalized-descriptor-index model source))))

(defun %host-conditional-count (kind)
  (+ (length (host-object-kind-description-weak-descriptions kind))
     (length (host-object-kind-description-ephemeron-descriptions kind))))

(defmethod conditional-descriptor-count ((model host-object-model) source)
  (%host-conditional-count (%host-conditional-kind model source)))

(defmethod conditional-location-ordinal
    ((model host-object-model) source location)
  (%host-validate-location model location)
  (let* ((stage (host-reference-location-stage location))
         (descriptor (host-reference-location-descriptor location))
         (kind (if stage
                   (progn
                     (unless (eq source stage) (error "Substituted conditional source"))
                     (host-staged-object-kind stage))
                   (progn
                     (unless (= descriptor (%host-normalized-descriptor-index model source))
                       (error "Substituted conditional source"))
                     (%host-descriptor-kind model descriptor))))
         (ordinal (host-reference-location-conditional-ordinal location))
         (count (%host-conditional-count kind)))
    (unless (and (member (host-reference-location-strength location)
                         '(:weak :ephemeron-key :ephemeron-value))
                 (typep ordinal 'fixnum) (<= 0 ordinal) (< ordinal count))
      (error "Not a borrowed conditional descriptor"))
    (values ordinal count)))

(defun (setf %host-location-value) (value location)
  (let ((stage (host-reference-location-stage location))
        (index (host-reference-location-word-index location)))
    (if stage
        (setf (aref (%host-stage-word-storage stage) (+ (%host-stage-word-offset stage) index)) value)
        (setf (aref (host-model-words
                     (host-reference-location-model location)) index)
              value)))
  value)

(defun %host-validate-reference-order (order)
  (unless (case order
            ((:relaxed :acquire :release :acq-rel :sequential) t)
            (otherwise nil))
    (error "Invalid reference memory order ~S" order))
  order)

(defun %host-validate-raw-value (model location value)
  "Validate VALUE before any persistent hosted word-plane write."
  (unless (if (eq (host-reference-location-strength location) :numeric)
              ;; These are the only scalar forms with a hosted raw numeric
              ;; representation.  In particular, reject DOUBLE-FLOAT and all
              ;; arbitrary host containers rather than retaining host boxes.
              (or (typep value 'fixnum) (typep value 'single-float))
              (%host-admitted-reference-value-p model value))
    (error "Value ~S has no admitted hosted word representation" value))
  value)

(defmethod load-reference
    ((model host-object-model) location &optional (order :relaxed))
  (%host-validate-reference-order order)
  (%host-location-value (%host-validate-location model location)))

(defmethod store-reference-raw
    ((model host-object-model) location value &optional (order :relaxed))
  (%host-validate-reference-order order)
  (let ((validated (%host-validate-location model location)))
    (%host-validate-raw-value model validated value)
    (setf (%host-location-value validated) value)))

(defmethod cas-reference-raw
    ((model host-object-model) location old new order)
  (%host-validate-reference-order order)
  (let ((validated (%host-validate-location model location)))
    ;; Validate both operands before the possible persistent write.  Current
    ;; contents were admitted by the same boundary.
    (%host-validate-raw-value model validated old)
    (%host-validate-raw-value model validated new)
    (let ((observed (%host-location-value validated)))
      (if (reference-encoding-equal-p model observed old)
          (progn (setf (%host-location-value validated) new)
                 (values observed t))
          (values observed nil)))))

(defun %host-fixed-strong-offset (kind identity)
  (let ((layout (host-object-kind-description-strong-layout kind)))
    (unless (typep layout 'host-indexed-layout)
      (loop for slot across layout
            when (eql identity (host-slot-description-identity slot))
              do (return (values (host-slot-description-offset slot) t))))))

(defun %host-indexed-element-offset (model descriptor identity)
  (let* ((kind (%host-descriptor-kind model descriptor))
         (layout (host-object-kind-description-strong-layout kind)))
    (when (and (typep layout 'host-indexed-layout)
               (integerp identity))
      (let ((index (- identity (host-indexed-layout-identity-base layout)))
            (count (aref (host-model-descriptor-counts model) descriptor)))
        (when (and (<= 0 index) (< index count))
          (+ (host-indexed-layout-base-offset layout)
             (* index (host-indexed-layout-element-word-bytes layout))))))))

(defun %host-object-word-index (model descriptor offset)
  (+ (%host-arena-word-index-at-address model (%host-descriptor-start model descriptor))
     (floor offset 8)))

(defun %host-call-with-borrowed-object-location
    (model descriptor identity strength offset function)
  (let* ((generation
           (aref (host-model-descriptor-generations model) descriptor))
         (location
           (%host-borrow-location model descriptor generation
                             (%host-object-word-index model descriptor offset)
                             identity strength)))
    (unwind-protect (visit-borrowed-reference-location function location)
      (%host-release-location location))))

(defmethod map-reference-locations
    ((model host-object-model) start function)
  (%host-bound-model model)
  (unless (%traversal-visitor-p function) (error "Reference mapper is not callable"))
  (let* ((descriptor (%host-normalized-descriptor-index model start))
         (kind (%host-descriptor-kind model descriptor))
         (layout (host-object-kind-description-strong-layout kind)))
    ;; The strong scanner runs once per live object per cycle; borrow and
    ;; release each location inline so no per-slot closure is allocated.  The
    ;; generation is read per slot, exactly as the generic borrow helper does.
    (flet ((scan (identity offset)
             (let ((location
                     (%host-borrow-location
                      model descriptor
                      (aref (host-model-descriptor-generations model) descriptor)
                      (%host-object-word-index model descriptor offset)
                      identity :strong)))
               (unwind-protect (visit-reference-location function identity location)
                 (%host-release-location location)))))
      (if (typep layout 'host-indexed-layout)
          (let ((count (aref (host-model-descriptor-counts model) descriptor))
                (identity-base (host-indexed-layout-identity-base layout))
                (identity-function
                  (host-indexed-layout-identity-function layout))
                (base-offset (host-indexed-layout-base-offset layout))
                (stride (host-indexed-layout-element-word-bytes layout)))
            (dotimes (index count)
              (scan (funcall identity-function (+ identity-base index))
                    (+ base-offset (* index stride)))))
          (loop for slot across layout
                do (scan (host-slot-description-identity slot)
                         (host-slot-description-offset slot))))))
  (values))

(defmethod map-weak-descriptors
    ((model host-object-model) start function)
  (%host-bound-model model)
  (unless (%traversal-visitor-p function) (error "Weak mapper is not callable"))
  (let* ((descriptor (%host-normalized-descriptor-index model start))
         (kind (%host-descriptor-kind model descriptor)))
    (loop for description across
          (host-object-kind-description-weak-descriptions kind)
          for ordinal from 0
          do (let* ((identity
                      (host-weak-location-description-identity description))
                    (location
                      (%host-borrow-location
                       model descriptor
                       (aref (host-model-descriptor-generations model) descriptor)
                       (%host-object-word-index
                        model descriptor
                        (host-weak-location-description-offset description))
                       identity :weak nil nil ordinal)))
               (unwind-protect
                  (visit-weak-descriptor function identity location
                           (host-weak-location-description-cleared-value
                            description))
                 (%host-release-location location)))))
  (values))

(defmethod map-ephemeron-descriptors
    ((model host-object-model) start function)
  (%host-bound-model model)
  (unless (%traversal-visitor-p function) (error "Ephemeron mapper is not callable"))
  (let* ((descriptor (%host-normalized-descriptor-index model start))
         (kind (%host-descriptor-kind model descriptor))
         (generation
           (aref (host-model-descriptor-generations model) descriptor)))
    (loop for description across
          (host-object-kind-description-ephemeron-descriptions kind)
          for ordinal from (length (host-object-kind-description-weak-descriptions kind))
          do (let* ((identity
                      (host-ephemeron-description-identity description))
                    (key
                      (%host-borrow-location
                       model descriptor generation
                       (%host-object-word-index
                        model descriptor
                        (host-ephemeron-description-key-offset description))
                       identity :ephemeron-key nil nil ordinal))
                    (value nil))
               (unwind-protect
                    (progn
                      (setf value
                            (%host-borrow-location
                             model descriptor generation
                             (%host-object-word-index
                              model descriptor
                              (host-ephemeron-description-value-offset
                               description))
                             identity :ephemeron-value nil nil ordinal))
                      (visit-ephemeron-descriptor
                       function identity key value
                       (host-ephemeron-description-clear-key-p description)
                       (host-ephemeron-description-cleared-key description)
                       (host-ephemeron-description-cleared-value description)))
                 (when value (%host-release-location value))
                 (%host-release-location key)))))
  (values))

(defun %host-maybe-normalized-descriptor-index (model start)
  (handler-case
      (values (%host-normalized-descriptor-index model start) t)
    (error () (values nil nil))))

(defun %call-with-simulator-reference-location
    (model start strength identity function)
  "Private O(1) hosted workload resolver for one declared strong location."
  (%host-bound-model model)
  (unless (%traversal-visitor-p function)
    (error "Indexed reference-location callback is not callable"))
  (multiple-value-bind (descriptor valid-p)
      (%host-maybe-normalized-descriptor-index model start)
    (unless valid-p
      (return-from %call-with-simulator-reference-location
        (values nil :stale :invalid-object)))
    (let* ((kind (%host-descriptor-kind model descriptor))
           (offset
             (and (eq strength :strong)
                  (or (%host-indexed-element-offset model descriptor identity)
                      (multiple-value-bind (fixed found-p)
                          (%host-fixed-strong-offset kind identity)
                        (and found-p fixed))))))
      (if (null offset)
          (values nil :stale :unknown-location)
          ;; Callback faults are client faults, not stale-object results.
          (values
           (%host-call-with-borrowed-object-location
            model descriptor identity strength offset function)
           :present nil)))))

(defun %host-numeric-element-offset (model descriptor index)
  (let* ((kind (%host-descriptor-kind model descriptor))
         (rule (host-object-kind-description-size-rule kind)))
    (when (and (typep rule 'host-variable-size-rule)
               (eq (host-variable-size-rule-element-kind rule) :numeric)
               (integerp index) (<= 0 index)
               (< index (aref (host-model-descriptor-counts model) descriptor)))
      (+ (host-variable-size-rule-header-bytes rule)
         (* index (host-variable-size-rule-element-bytes rule))))))

(defun %call-with-simulator-array-element (model start index function)
  "Private O(1) hosted workload resolver for one raw numeric array word."
  (%host-bound-model model)
  (unless (%traversal-visitor-p function)
    (error "Array-element callback is not callable"))
  (multiple-value-bind (descriptor valid-p)
      (%host-maybe-normalized-descriptor-index model start)
    (unless valid-p
      (return-from %call-with-simulator-array-element
        (values nil :stale :invalid-object)))
    (let ((offset (%host-numeric-element-offset model descriptor index)))
      (if (or (null offset) (not (zerop (mod offset 8))))
          (values nil :stale :invalid-index)
          ;; Callback faults propagate and the borrowed location still expires.
          (values
           (%host-call-with-borrowed-object-location
            model descriptor index :numeric offset function)
           :present nil)))))

;;; Stable location handles ---------------------------------------------------

(defun %host-allocate-handle (model)
  (let ((handle (host-model-free-handles model)))
    (when handle
      (setf (host-model-free-handles model) (host-location-handle-free-next handle)
            (host-location-handle-free-next handle) nil)
      (incf (host-model-handle-count model)) handle)))

(defmethod make-reference-location-handle
    ((model host-object-model) source-start location)
  (%host-bound-model model)
  (unless (and (typep location 'host-reference-location)
               (eq model (host-reference-location-model location))
               (host-reference-location-active location)
               (null (host-reference-location-stage location)))
    (return-from make-reference-location-handle
      (values nil :failed :invalid-location)))
  (handler-case
      (let* ((descriptor (%host-normalized-descriptor-index model source-start))
             (generation
               (aref (host-model-descriptor-generations model) descriptor)))
        (unless (and (= descriptor
                        (host-reference-location-descriptor location))
                     (= generation
                        (host-reference-location-generation location)))
          (return-from make-reference-location-handle
            (values nil :failed :invalid-location)))
        (let ((handle (%host-allocate-handle model)))
          (unless handle
            (return-from make-reference-location-handle
              (values nil :retry :capacity-exhausted)))
          (setf (host-location-handle-model handle) model
                (host-location-handle-active handle) t
                (host-location-handle-descriptor handle) descriptor
                (host-location-handle-generation handle) generation
                (host-location-handle-identity handle)
                (host-reference-location-identity location)
                (host-location-handle-strength handle)
                (host-reference-location-strength location)
                (host-location-handle-word-index handle)
                (host-reference-location-word-index location)
                (host-location-handle-stage handle) nil
                (host-location-handle-stage-generation handle) 0
                (host-location-handle-conditional-ordinal handle)
                (host-reference-location-conditional-ordinal location))
          (values handle :complete nil)))
    (error (condition)
      (declare (ignore condition))
      (values nil :failed :invalid-location))))

(defun %host-handle-resolvable-p (model handle)
  (and (typep handle 'host-location-handle)
       (host-location-handle-active handle)
       (eq model (host-location-handle-model handle))
       (%host-descriptor-published-p
        model (host-location-handle-descriptor handle))
       (= (host-location-handle-generation handle)
          (aref (host-model-descriptor-generations model)
                (host-location-handle-descriptor handle)))
       (let ((stage (host-location-handle-stage handle)))
         (or (null stage)
             (= (aref (host-model-stage-receipts model) (host-location-handle-descriptor handle))
                (%host-stage-receipt model stage (host-location-handle-stage-generation handle)))))))

(defmethod call-with-reference-location
    ((model host-object-model) handle function)
  (%host-bound-model model)
  (unless (%traversal-visitor-p function) (error "Handle callback is not callable"))
  (if (%host-handle-resolvable-p model handle)
      (let ((location
              (%host-borrow-location
               model (host-location-handle-descriptor handle)
               (host-location-handle-generation handle)
               (host-location-handle-word-index handle)
               (host-location-handle-identity handle)
               (host-location-handle-strength handle)
               nil nil (host-location-handle-conditional-ordinal handle))))
        (incf (host-location-handle-borrows handle))
        (unwind-protect
             (progn (visit-borrowed-reference-location function location) :present)
          (%host-release-location location)
          (decf (host-location-handle-borrows handle))))
      :stale))

(defmethod release-reference-location-handle ((model host-object-model) handle)
  (%host-bound-model model)
  (unless (and (typep handle 'host-location-handle)
               (eq model (host-location-handle-model handle)))
    (return-from release-reference-location-handle (values nil :failed :foreign-handle)))
  (unless (host-location-handle-active handle)
    (return-from release-reference-location-handle (values nil :failed :released-handle)))
  (unless (zerop (host-location-handle-borrows handle))
    (return-from release-reference-location-handle (values nil :failed :handle-borrowed)))
  (setf (host-location-handle-active handle) nil
        (host-location-handle-descriptor handle) nil (host-location-handle-generation handle) nil
        (host-location-handle-identity handle) nil (host-location-handle-strength handle) nil
        (host-location-handle-word-index handle) nil (host-location-handle-stage handle) nil
        (host-location-handle-stage-generation handle) nil
        (host-location-handle-conditional-ordinal handle) nil
        (host-location-handle-free-next handle) (host-model-free-handles model)
        (host-model-free-handles model) handle)
  (decf (host-model-handle-count model))
  (values :released :complete nil))

;;; Staged representation facility -------------------------------------------

(defmethod make-object-staging-buffer ((model host-bound-object-model) capacity quantum)
  (%host-bound-model model)
  (%make-fixed-staging-buffer model capacity quantum))
(defmethod object-staging-address ((model host-bound-object-model) buffer offset)
  (%host-bound-model model)
  (%fixed-staging-address model buffer offset))
(defun %host-stage-byte-storage (stage)
  (let ((address (host-staged-object-scratch-address stage)))
    (if address (fixed-staging-buffer-bytes (fixed-staging-address-buffer address))
        (host-staged-object-bytes stage))))
(defun %host-stage-word-storage (stage)
  (let ((address (host-staged-object-scratch-address stage)))
    (if address (fixed-staging-buffer-words (fixed-staging-address-buffer address))
        (host-staged-object-words stage))))
(defun %host-stage-byte-offset (stage)
  (let ((address (host-staged-object-scratch-address stage)))
    (if address (fixed-staging-address-offset address) 0)))
(defun %host-stage-word-offset (stage) (/ (%host-stage-byte-offset stage) 8))

(defun %host-stage-receipt (model stage generation)
  (+ (* generation (length (host-model-stages model))) (host-staged-object-pool-index stage)))
(defun %host-available-stage (model)
  (host-model-free-stages model))

(defmethod object-staging-capacity ((model host-bound-object-model))
  (let* ((stages (host-model-stages model)) (capacity (length stages))
         (maximum (host-model-max-object-bytes model)) (stage (host-model-free-stages model))
         (free-count 0) (usable 0) (usable-p t))
    (unless (and (typep capacity '(integer 1 #.most-positive-fixnum))
                 (typep maximum '(integer 1 #.most-positive-fixnum)))
      (return-from object-staging-capacity (values nil nil nil)))
    (loop while stage do
      (when (= free-count capacity) (return-from object-staging-capacity (values nil nil nil)))
      (unless (and (host-staged-object-p stage) (eq model (host-staged-object-model stage))
                   (eq :free (host-staged-object-state stage)) (eql 0 (host-staged-object-borrows stage)))
        (return-from object-staging-capacity (values nil nil nil)))
      (let ((index (host-staged-object-pool-index stage)) (generation (host-staged-object-generation stage)))
        (unless (and (typep index 'fixnum) (<= 0 index) (< index capacity) (eq stage (aref stages index))
                     (typep generation '(integer 0 #.most-positive-fixnum))
                     (<= generation (floor (- most-positive-fixnum index) capacity)))
          (return-from object-staging-capacity (values nil nil nil)))
        (when (= generation (floor (- most-positive-fixnum index) capacity)) (setf usable-p nil)))
      (when usable-p (incf usable)) (incf free-count)
      (setf stage (host-staged-object-free-next stage)))
    (values capacity usable maximum)))

(defmethod copy-object-to-staging
    ((model host-object-model) source address byte-capacity)
  (%host-bound-model model)
  (let* ((descriptor (%host-normalized-descriptor-index model source))
         (size (aref (host-model-sizes model) descriptor))
         (alignment (aref (host-model-alignments model) descriptor))
         (scratch (and (fixed-staging-address-p address) address))
         (stage (%host-available-stage model)))
    (unless (and (typep byte-capacity '(integer 0 #.most-positive-fixnum)) (>= byte-capacity size))
      (return-from copy-object-to-staging (values nil 0 :failed :invalid-staging-capacity)))
    (when (and (host-model-external-staging-only-p model) (not scratch))
      (return-from copy-object-to-staging (values nil 0 :failed :external-scratch-required)))
    (if scratch
        (progn
          (unless (zerop (mod (fixed-staging-address-offset scratch) alignment))
            (return-from copy-object-to-staging (values nil 0 :failed :invalid-staging-alignment)))
          (multiple-value-bind (free reason) (%staging-interval-free-p model scratch size)
            (unless free (return-from copy-object-to-staging (values nil 0 :failed reason)))))
        (unless (typep address '(integer 0 #.most-positive-fixnum))
          (return-from copy-object-to-staging (values nil 0 :failed :invalid-staging-address))))
    (unless stage (return-from copy-object-to-staging (values nil 0 :failed :capacity-exhausted)))
    (unless (and (eq :free (host-staged-object-state stage)) (eql 0 (host-staged-object-borrows stage)))
      (error "Staged free owner is invalid"))
    (when (and (not scratch) (< (length (host-staged-object-bytes stage)) size))
      (return-from copy-object-to-staging (values nil 0 :failed :invalid-staging-capacity)))
    (when (>= (host-staged-object-generation stage)
              (floor (- most-positive-fixnum (host-staged-object-pool-index stage))
                     (length (host-model-stages model))))
      (return-from copy-object-to-staging (values nil 0 :failed :generation-exhausted)))
    (let* ((start (%host-descriptor-start model descriptor))
           (byte-start (%host-arena-byte-index-at-address model start))
           (word-start (%host-arena-word-index-at-address model start)))
      ;; Capture the exclusive owner before copying any byte. An unknown exit
      ;; cannot leave partially written scratch available for another copy.
      (setf (host-staged-object-generation stage) (1+ (host-staged-object-generation stage))
            (host-staged-object-source stage) start (host-staged-object-destination stage) address
            (host-staged-object-size stage) size (host-staged-object-alignment stage) alignment
            (host-staged-object-kind stage) (%host-descriptor-kind model descriptor)
            (host-staged-object-descriptor stage) (%host-descriptor-kind model descriptor)
            (host-staged-object-descriptor-index stage) descriptor
            (host-staged-object-descriptor-generation stage) (aref (host-model-descriptor-generations model) descriptor)
            (host-staged-object-scratch-address stage) scratch (host-staged-object-state stage) :active
            (host-model-free-stages model) (host-staged-object-free-next stage)
            (host-staged-object-free-next stage) nil)
      (when scratch (%claim-staging-interval model scratch size stage))
      (dotimes (index size)
        (setf (aref (%host-stage-byte-storage stage) (+ (%host-stage-byte-offset stage) index))
              (aref (host-model-arena model) (+ byte-start index))))
      (dotimes (index (ceiling size 8))
        (setf (aref (%host-stage-word-storage stage) (+ (%host-stage-word-offset stage) index))
              (aref (host-model-words model) (+ word-start index))))
      (values stage size :complete nil))))

(defun %host-validate-active-stage (model stage)
  (unless (and (typep stage 'host-staged-object)
               (eq model (host-staged-object-model stage))
               (eq :active (host-staged-object-state stage)))
    (error "Foreign or inactive staged representation"))
  (%require-staging-interval model (host-staged-object-scratch-address stage)
                             (host-staged-object-size stage) stage)
  stage)

(defmethod reserve-staged-object-destination ((model host-object-model) stage address)
  (%host-bound-model model)
  (unless (and (host-staged-object-p stage) (eq model (host-staged-object-model stage)))
    (return-from reserve-staged-object-destination (values nil :failed :foreign-stage)))
  (unless (eq :active (host-staged-object-state stage))
    (return-from reserve-staged-object-destination (values nil :failed :inactive-stage)))
  (unless (zerop (host-staged-object-borrows stage))
    (return-from reserve-staged-object-destination (values nil :failed :stage-borrowed)))
  (when (and (host-staged-object-scratch-address stage)
             (not (%staging-interval-owned-p model (host-staged-object-scratch-address stage)
                                             (host-staged-object-size stage) stage)))
    (return-from reserve-staged-object-destination (values nil :failed :reservation-lost)))
  (when (host-staged-object-future-address stage)
    (return-from reserve-staged-object-destination (values nil :failed :destination-reserved)))
  (let* ((route (and (typep address 'fixnum) (%host-route-at-address model address)))
         (index (and route (%host-descriptor-index-at-start route address)))
         (size (host-staged-object-size stage)))
    (unless (and index (zerop (mod address (host-staged-object-alignment stage)))
                 (<= size (- (host-route-limit route) address)))
      (return-from reserve-staged-object-destination (values nil :failed :invalid-destination)))
    (unless (%host-future-span-p model route address size nil)
      (return-from reserve-staged-object-destination (values nil :failed :destination-conflict)))
    (let ((generation (aref (host-model-descriptor-generations model) index)))
      (when (= generation most-positive-fixnum)
        (return-from reserve-staged-object-destination (values nil :failed :generation-exhausted)))
      ;; Every check precedes the first temporary ownership write. Old descriptor
      ;; generations, starts and payload remain exactly as they were.
      (loop for cell from index below (+ index (ceiling size (host-route-granularity route)))
            do (setf (%host-future-stage model cell) stage))
      (setf (host-staged-object-future-address stage) address
            (host-staged-object-future-generation stage) (1+ generation))
      (values (%host-base-reference-by-index model index) :complete nil))))

(defun %host-call-with-staged-location
    (model stage identity strength offset function)
  (let ((location
          (%host-borrow-location
           model (host-staged-object-descriptor-index stage)
           (host-staged-object-descriptor-generation stage)
           (floor offset 8) identity strength stage
           (host-staged-object-generation stage))))
    (unwind-protect (visit-borrowed-reference-location function location)
      (%host-release-location location))))

(defmethod map-staged-reference-locations
    ((model host-object-model) stage function)
  (%host-bound-model model)
  (%host-validate-active-stage model stage)
  (unless (%traversal-visitor-p function) (error "Staged mapper is not callable"))
  (let* ((kind (host-staged-object-kind stage))
         (layout (host-object-kind-description-strong-layout kind))
         (size (host-staged-object-size stage)))
    (flet ((scan (identity offset)
             (let ((location
                     (%host-borrow-location
                      model (host-staged-object-descriptor-index stage)
                      (host-staged-object-descriptor-generation stage)
                      (floor offset 8) identity :strong stage
                      (host-staged-object-generation stage))))
               (unwind-protect (visit-reference-location function identity location)
                 (%host-release-location location)))))
     (if (typep layout 'host-indexed-layout)
        (let* ((base-offset (host-indexed-layout-base-offset layout))
               (stride (host-indexed-layout-element-word-bytes layout))
               (count (floor (- size base-offset) stride))
               (identity-base (host-indexed-layout-identity-base layout))
               (identity-function
                 (host-indexed-layout-identity-function layout)))
          (dotimes (index count)
            (let ((identity
                    (funcall identity-function (+ identity-base index))))
              (scan identity (+ base-offset (* index stride))))))
        (loop for slot across layout
              do (let ((identity (host-slot-description-identity slot)))
                   (scan identity (host-slot-description-offset slot)))))))
  (values))

(defmethod map-staged-weak-descriptors
    ((model host-object-model) stage function)
  (%host-bound-model model)
  (%host-validate-active-stage model stage)
  (unless (%traversal-visitor-p function) (error "Staged weak mapper is not callable"))
  (loop for description across
        (host-object-kind-description-weak-descriptions
         (host-staged-object-kind stage))
        for ordinal from 0
        do (let* ((identity
                    (host-weak-location-description-identity description))
                  (location
                    (%host-borrow-location
                     model (host-staged-object-descriptor-index stage)
                     (host-staged-object-descriptor-generation stage)
                     (floor (host-weak-location-description-offset description) 8)
                     identity :weak stage
                     (host-staged-object-generation stage) ordinal)))
             (unwind-protect
                (visit-weak-descriptor function identity location
                         (host-weak-location-description-cleared-value
                          description))
               (%host-release-location location))))
  (values))

(defmethod map-staged-ephemeron-descriptors
    ((model host-object-model) stage function)
  (%host-bound-model model)
  (%host-validate-active-stage model stage)
  (unless (%traversal-visitor-p function)
    (error "Staged ephemeron mapper is not callable"))
  (loop for description across
        (host-object-kind-description-ephemeron-descriptions
         (host-staged-object-kind stage))
        for ordinal from (length (host-object-kind-description-weak-descriptions
                                  (host-staged-object-kind stage)))
        do (let* ((identity
                    (host-ephemeron-description-identity description))
                  (key
                    (%host-borrow-location
                     model (host-staged-object-descriptor-index stage)
                     (host-staged-object-descriptor-generation stage)
                     (floor (host-ephemeron-description-key-offset description)
                            8)
                     identity :ephemeron-key stage
                     (host-staged-object-generation stage) ordinal))
                  (value nil))
             (unwind-protect
                  (progn
                    (setf value
                          (%host-borrow-location
                           model (host-staged-object-descriptor-index stage)
                           (host-staged-object-descriptor-generation stage)
                           (floor
                            (host-ephemeron-description-value-offset description)
                            8)
                           identity :ephemeron-value stage
                           (host-staged-object-generation stage) ordinal))
                    (visit-ephemeron-descriptor
                     function identity key value
                     (host-ephemeron-description-clear-key-p description)
                     (host-ephemeron-description-cleared-key description)
                     (host-ephemeron-description-cleared-value description)))
               (when value (%host-release-location value))
               (%host-release-location key))))
  (values))

(defmethod install-staged-object
    ((model host-object-model) stage destination)
  (%host-bound-model model)
  (%host-validate-active-stage model stage)
  (unless (zerop (host-staged-object-borrows stage)) (error "Staged install during a borrow"))
  (let* ((stage-generation (host-staged-object-generation stage))
         (reserved (host-staged-object-future-address stage))
         (descriptor (if reserved
                         (if (valid-reference-p model destination)
                             (%host-base-encoding-descriptor model destination)
                             (let ((base (%host-base-reference-at-address model destination)))
                               (and base (%host-base-encoding-descriptor model base))))
                         (%host-active-destination-descriptor model destination))))
    (unless descriptor (error "Invalid staged install destination"))
    (unless (if reserved
                (let ((route (%host-route-at-address model reserved)))
                  (and (= reserved (%host-descriptor-start model descriptor))
                       (zerop (aref (host-model-sizes model) descriptor))
                       (not (%host-route-start-p route reserved))
                       (= (1+ (aref (host-model-descriptor-generations model) descriptor))
                          (host-staged-object-future-generation stage))
                       (%host-future-span-p model route reserved (host-staged-object-size stage) stage)
                       (< (host-model-live-count model) (host-model-capacity model))))
                (and (= (aref (host-model-sizes model) descriptor) (host-staged-object-size stage))
                     (eq (%host-descriptor-kind model descriptor) (host-staged-object-kind stage))
                     (%host-future-span-p model (%host-route-at-address model (%host-descriptor-start model descriptor))
                                          (%host-descriptor-start model descriptor) (host-staged-object-size stage) nil)))
      (error "Staged install representation mismatch"))
    (%host-validate-active-stage model stage)
    (unless (and (= stage-generation (host-staged-object-generation stage))
                 (eql reserved (host-staged-object-future-address stage))
                 (zerop (host-staged-object-borrows stage)))
      (error "Staged install owner changed during admission"))
    (setf (aref (host-model-header-bits model) descriptor) 0)
    (let* ((start (%host-descriptor-start model descriptor))
           (byte-start (%host-arena-byte-index-at-address model start))
           (word-start (%host-arena-word-index-at-address model start))
           (size (host-staged-object-size stage)))
      (dotimes (index size)
        (setf (aref (host-model-arena model) (+ byte-start index))
              (aref (%host-stage-byte-storage stage) (+ (%host-stage-byte-offset stage) index))))
      (dotimes (index (ceiling size 8))
        (setf (aref (host-model-words model) (+ word-start index))
              (aref (%host-stage-word-storage stage) (+ (%host-stage-word-offset stage) index))))
      (when reserved
        (multiple-value-bind (valid count) (%host-kind-size-count (host-staged-object-kind stage) size)
          (declare (ignore valid)) ; admitted immutable stage kind and size
          (%host-publish-representation model descriptor (host-staged-object-kind stage)
                                        size (host-staged-object-alignment stage) count
                                        (host-staged-object-future-generation stage))))
      (setf (aref (host-model-stage-receipts model) descriptor)
            (%host-stage-receipt model stage (host-staged-object-generation stage))
            (host-staged-object-destination stage) start
            (host-staged-object-state stage) :installed)
      (values))))

(defun %host-descriptor-location-offset (kind strength identity)
  (case strength
    (:strong
     (let ((layout (host-object-kind-description-strong-layout kind)))
       (unless (typep layout 'host-indexed-layout)
         (multiple-value-bind (offset found-p)
             (%host-fixed-strong-offset kind identity)
           (and found-p offset)))))
    (:weak
     (loop for description across
           (host-object-kind-description-weak-descriptions kind)
           for ordinal from 0
           when (eql identity
                     (host-weak-location-description-identity description))
             do (return
                  (values (host-weak-location-description-offset description) ordinal))))
    (:ephemeron-key
     (loop for description across
           (host-object-kind-description-ephemeron-descriptions kind)
           for ordinal from (length (host-object-kind-description-weak-descriptions kind))
           when (eql identity
                     (host-ephemeron-description-identity description))
             do (return
                  (values (host-ephemeron-description-key-offset description) ordinal))))
    (:ephemeron-value
     (loop for description across
           (host-object-kind-description-ephemeron-descriptions kind)
           for ordinal from (length (host-object-kind-description-weak-descriptions kind))
           when (eql identity
                     (host-ephemeron-description-identity description))
             do (return
                  (values (host-ephemeron-description-value-offset description) ordinal))))
    (otherwise nil)))

(defmethod make-staged-reference-location-handle
    ((model host-object-model) staged-object descriptor-strength
     descriptor-identity future-start)
  (%host-bound-model model)
  (unless (and (typep staged-object 'host-staged-object)
               (eq model (host-staged-object-model staged-object))
               (eq :active (host-staged-object-state staged-object))
               (or (null (host-staged-object-scratch-address staged-object))
                   (%staging-interval-owned-p model (host-staged-object-scratch-address staged-object)
                                               (host-staged-object-size staged-object) staged-object)))
    (return-from make-staged-reference-location-handle
      (values nil :failed :invalid-location)))
  (let* ((stage-generation (host-staged-object-generation staged-object))
         (future-descriptor
           (if (host-staged-object-future-address staged-object)
               (%host-base-encoding-descriptor model future-start)
               (%host-unpublished-base-descriptor model future-start)))
         (kind (host-staged-object-kind staged-object)))
    (multiple-value-bind (offset ordinal)
        (%host-descriptor-location-offset kind descriptor-strength descriptor-identity)
    (unless (and (eq :active (host-staged-object-state staged-object))
                 (= stage-generation (host-staged-object-generation staged-object))
                 future-descriptor offset
                 (if (host-staged-object-future-address staged-object)
                     (and (= (host-staged-object-future-address staged-object)
                             (%host-descriptor-start model future-descriptor))
                          (eq staged-object (%host-future-stage model future-descriptor)))
                     (eq kind (%host-descriptor-kind model future-descriptor))))
      (return-from make-staged-reference-location-handle
        (values nil :failed :invalid-location)))
    (let ((handle (%host-allocate-handle model)))
      (unless handle
        (return-from make-staged-reference-location-handle
          (values nil :retry :capacity-exhausted)))
      (setf (host-location-handle-model handle) model
            (host-location-handle-active handle) t
            (host-location-handle-descriptor handle) future-descriptor
            (host-location-handle-generation handle)
            (or (host-staged-object-future-generation staged-object)
                (aref (host-model-descriptor-generations model) future-descriptor))
            (host-location-handle-identity handle) descriptor-identity
            (host-location-handle-strength handle) descriptor-strength
            (host-location-handle-word-index handle)
            (%host-object-word-index model future-descriptor offset)
            (host-location-handle-stage handle) staged-object
            (host-location-handle-stage-generation handle)
            (host-staged-object-generation staged-object)
            (host-location-handle-conditional-ordinal handle) ordinal)
      (values handle :complete nil)))))

(defmethod object-staging-installation-incarnation ((model host-object-model) stage future-start)
  (%host-bound-model model)
  (let* ((index (%host-base-encoding-descriptor model future-start))
         (address (and index (%host-descriptor-start model index)))
         (route (and address (%host-route-at-address model address))))
    (if (and (host-staged-object-p stage) (eq model (host-staged-object-model stage))
             (eq :active (host-staged-object-state stage)) route
             (eql address (host-staged-object-future-address stage))
             (typep (host-staged-object-future-generation stage) '(integer 1 #.most-positive-fixnum))
             (or (null (host-staged-object-scratch-address stage))
                 (%staging-interval-owned-p model (host-staged-object-scratch-address stage)
                                           (host-staged-object-size stage) stage))
             (%host-future-span-p model route address (host-staged-object-size stage) stage))
        (values (host-staged-object-future-generation stage) t) (values nil nil))))

(defmethod release-staged-object ((model host-object-model) stage)
  (%host-bound-model model)
  (unless (and (host-staged-object-p stage) (eq model (host-staged-object-model stage)))
    (return-from release-staged-object (values nil :failed :foreign-stage)))
  (when (eq :free (host-staged-object-state stage))
    (return-from release-staged-object (values nil :failed :released-stage)))
  (unless (zerop (host-staged-object-borrows stage))
    (return-from release-staged-object (values nil :failed :stage-borrowed)))
  (when (and (host-staged-object-scratch-address stage)
             (not (%staging-interval-owned-p model (host-staged-object-scratch-address stage)
                                            (host-staged-object-size stage) stage)))
    (return-from release-staged-object (values nil :failed :reservation-lost)))
  (when (host-staged-object-future-address stage)
    (let* ((address (host-staged-object-future-address stage))
           (route (%host-route-at-address model address)))
      (unless (and route (%host-future-span-p model route address (host-staged-object-size stage) stage))
        (return-from release-staged-object (values nil :failed :reservation-lost)))
      (let ((first (%host-descriptor-index-at-start route address)))
        (fill (host-model-future-stages model) 0 :start first
              :end (+ first (ceiling (host-staged-object-size stage) (host-route-granularity route)))))))
  (if (host-staged-object-scratch-address stage)
      (%release-staging-interval model (host-staged-object-scratch-address stage)
                                 (host-staged-object-size stage) stage)
      (progn
        (fill (host-staged-object-bytes stage) 0 :end (host-staged-object-size stage))
        (fill (host-staged-object-words stage) nil :end (ceiling (host-staged-object-size stage) 8))))
  (setf (host-staged-object-state stage) :free
        (host-staged-object-source stage) nil (host-staged-object-destination stage) nil
        (host-staged-object-scratch-address stage) nil
        (host-staged-object-size stage) nil (host-staged-object-alignment stage) nil
        (host-staged-object-kind stage) nil (host-staged-object-descriptor stage) nil
        (host-staged-object-future-address stage) nil (host-staged-object-future-generation stage) nil
        (host-staged-object-descriptor-index stage) nil (host-staged-object-descriptor-generation stage) nil
        (host-staged-object-free-next stage) (host-model-free-stages model)
        (host-model-free-stages model) stage)
  (values :released :complete nil))

;;; Runtime publication/retirement seams -------------------------------------

(defmethod reference-from-start ((model host-object-model) space address)
  (%host-bound-model model)
  (let* ((route (%host-route-at-address model address))
         (descriptor
           (and route (eq space (host-route-space route))
                (%host-descriptor-index-at-start route address))))
    (and descriptor (%host-descriptor-active-p model descriptor)
         (%host-route-start-p route address)
         (%host-base-reference-by-index model descriptor))))

(defun runtime-start-reference (model space address)
  "Hosted compatibility entry; portable consumers use REFERENCE-FROM-START."
  (reference-from-start model space address))

(defmethod retire-object-representation ((model host-object-model) start)
  "Retire one representation after its authoritative start was cleared."
  (%host-bound-model model)
  (unless (and (valid-reference-p model start)
               (eq (host-reference-kind start) :base))
    (error "Representation retirement requires a canonical base encoding"))
  (let* ((descriptor (host-reference-descriptor start))
         (base (%host-base-reference-by-index model descriptor))
         (address (and base (host-reference-address base)))
         (route (and address (%host-route-at-address model address))))
    (unless (and (eq start base) route
                 (%host-descriptor-active-p model descriptor)
                 (not (%host-route-start-p route address)))
      (error "Representation retirement requires a cleared authoritative start"))
    ;; Handles retain the old generation and therefore become stale.  Stable
    ;; pointer encodings remain immutable address forms, as native pointers do.
    (setf (aref (host-model-sizes model) descriptor) 0
          (aref (host-model-header-bits model) descriptor) 0
          (aref (host-model-alignments model) descriptor) 0
          (%host-descriptor-kind model descriptor) nil
          (aref (host-model-descriptor-counts model) descriptor) 0)
    (decf (host-model-live-count model))
    (values)))

(defun runtime-retire-object-representation (model start)
  "Hosted compatibility entry; model bindings implement the portable generic."
  (retire-object-representation model start))

(defun host-retire-object (model start)
  ;; Compatibility name retained for existing host tests/runtime adapters.
  (runtime-retire-object-representation model start))

(defun %map-host-kind-catalogue-storage (kinds count function snapshot-p)
  (dotimes (index count)
    (let* ((kind (aref kinds index))
           (size-rule (host-object-kind-description-size-rule kind))
           (alignment-rule
             (host-object-kind-description-alignment-rule kind))
           (strong (host-object-kind-description-strong-layout kind))
           (weak (host-object-kind-description-weak-descriptions kind))
           (ephemerons
             (host-object-kind-description-ephemeron-descriptions kind)))
      (funcall function kind)
      (when (and snapshot-p
                 (stringp (host-object-kind-description-name kind)))
        (funcall function (host-object-kind-description-name kind)))
      (cond ((typep size-rule 'host-variable-size-rule)
             (funcall function size-rule))
            ((functionp size-rule) (funcall function size-rule)))
      (when (functionp alignment-rule) (funcall function alignment-rule))
      (if (typep strong 'host-indexed-layout)
          (progn
            (funcall function strong)
            (funcall function
                     (host-indexed-layout-identity-function strong)))
          (progn
            (funcall function strong)
            (dotimes (slot (length strong))
              (funcall function (aref strong slot)))))
      (funcall function weak)
      (dotimes (slot (length weak))
        (funcall function (aref weak slot)))
      (funcall function ephemerons)
      (dotimes (slot (length ephemerons))
        (funcall function (aref ephemerons slot)))))
  (values))

(defmethod map-construction-auxiliary-storage
    ((model host-object-model) function)
  "Enumerate original opaque tokens and binding-owned executable storage."
  (unless (functionp function)
    (error "Construction auxiliary-storage mapper is not callable"))
  (call-next-method)
  (funcall function (host-model-kinds model))
  (%map-host-kind-catalogue-storage
   (host-model-kinds model) (host-model-kind-count model) function nil)
  (when (host-model-kind-snapshots model)
    (funcall function (host-model-kind-snapshots model))
    (funcall function (host-model-description-snapshots model))
    (%map-host-kind-catalogue-storage
     (host-model-kind-snapshots model) (host-model-kind-count model) function t))
  (values))

;;; Explicit resource manifest ------------------------------------------------

(defmethod map-construction-auxiliary-storage :after
    ((model host-bound-object-model) function)
  "Enumerate every binding-owned fixed plane, pool and record."
  (labels ((register (object)
             (when object (funcall function object)))
           (register-vector (vector &optional elements-p)
             (register vector)
             (when elements-p
               (dotimes (index (length vector))
                 (register (aref vector index))))))
    (register model)
    (register-vector (host-model-bindings model) t)
    (register-vector (host-model-routes model) t)
    (register (host-model-arena model))
    (register (host-model-words model))
    (register (host-model-sizes model))
    (register (host-model-alignments model))
    (register (host-model-descriptor-kinds model))
    (register (host-model-descriptor-generations model))
    (register (host-model-stage-receipts model))
    (register (host-model-future-stages model))
    (register (host-model-descriptor-counts model))
    (register (host-model-header-bits model))
    (let ((pool (%host-model-base-reference-pool model)))
      (register pool)
      (register (host-base-reference-pool-references pool))
      (register (host-base-reference-pool-owners pool)))
    (register-vector (host-model-variants model) t)
    (register (host-model-variant-code-keys model))
    (register (host-model-variant-code-rows model))
    (register-vector (host-model-locations model) t)
    (register-vector (host-model-handles model) t)
    (register-vector (host-model-stages model) t)
    (dotimes (index (length (host-model-stages model)))
      (let ((stage (aref (host-model-stages model) index)))
        (register (host-staged-object-bytes stage))
        (register (host-staged-object-words stage)))))
  (values))

(defun %register-bound-object-model-auxiliary (construction model identity)
  "Compatibility registrar; the explicit owner mapper supplies the graph."
  (map-construction-auxiliary-storage
   model (lambda (object)
           (%register-resource-auxiliary construction identity object)))
  (values))

(defun runtime-object-allocation-rejection (model descriptor bytes alignment)
  "Compatibility entry; allocation rule interpretation is model-owned."
  (object-allocation-rejection model descriptor bytes alignment))
