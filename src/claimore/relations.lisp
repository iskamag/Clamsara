;;;; Nursery-owned facts. No mature matrix, publication directory or checkpoint mark.
(in-package #:clamsara)

(defclass nursery-metadata-owner (component)
  ((space :initform nil :reader nursery-metadata-space
          :accessor %nr-space)
   (rebuild-cycle :initform nil :accessor %nr-rebuild-cycle)))
(defgeneric nursery-metadata-compatible-p (owner space)
  (:documentation "Construction-only geometry/representation check. OWNER is still unbound."))
(defmethod nursery-metadata-compatible-p ((owner nursery-metadata-owner) space)
  (declare (ignore space)) (null (nursery-metadata-space owner)))
(defgeneric prepare-nursery-allocation (owner context address charged-bytes))
(defgeneric finish-nursery-allocation (owner context reference))
(defgeneric retire-nursery-object (owner cycle reference))
(defgeneric rebuild-nursery-metadata (owner cycle incoming)
  (:documentation "Recompute this owner's facts from installed starts and exact incoming sites.
The caller holds the selected nursery's closed commit and complete publisher/root
coverage. INCOMING names that nursery's exact outside descriptor owner. Unknown
exits retain the commit, coverage and partially rebuilt metadata; they do not
authorize reopening allocation. A space invocation visits its fixed owner set."))
(defgeneric nursery-incoming-space (incoming))
(declaim (ftype function map-nursery-incoming-locations))

(defconstant +claimore-maximum-nursery-bytes+ (* 2 1024 1024))
(defun %check-claimore-nursery-extent (extent quantum)
  (%check-space-extent extent quantum)
  (when (> extent +claimore-maximum-nursery-bytes+)
    (%runtime-reject :nursery-extent-too-large)))

(defclass nursery-bitvector-query (component)
  ((nodes :initarg :nodes :type (unsigned-byte 32) :reader %nbq-nodes)
   (ids :initform (vector (gensym "PEEL-MASK-") (gensym "PEEL-ROW-")
                         (gensym "PEEL-CHANGE-")) :reader %nbq-ids)
   (buffers :initform (make-array 3 :initial-element nil) :reader %nbq-buffers)
   (rows :initarg :rows :reader %nbq-rows)
   (views :initform (make-array 4 :initial-element nil) :reader %nbq-views)))

(defmethod component-resources ((query nursery-bitvector-query))
  (loop for id across (%nbq-ids query) collect
    (make-resource-contribution query id :packed-bit-vector
      :minimum-physical-bytes (+ 16 (ceiling (%nbq-nodes query) 8))
      :logical-entry-bound (%nbq-nodes query) :auxiliary-bytes 0
      :allocation-context :construction-only :exhaustion-action :reject-before-publication)))
(defmethod initialize-component ((query nursery-bitvector-query) construction)
  (dotimes (i 3)
    (multiple-value-bind (handle present bytes entries auxiliary)
        (construction-resource construction (aref (%nbq-ids query) i))
      (declare (ignore auxiliary))
      (unless (and present (typep handle 'simple-bit-vector)
                   (>= entries (%nbq-nodes query)) (>= (length handle) (%nbq-nodes query))
                   (>= bytes (+ 16 (ceiling (%nbq-nodes query) 8))))
        (%runtime-reject :resource-capacity-mismatch))
      (setf (aref (%nbq-buffers query) i)
            (if (= (length handle) (%nbq-nodes query)) handle
                (make-array (%nbq-nodes query) :element-type 'bit :displaced-to handle)))))
  (values))
(defmethod map-construction-auxiliary-storage ((query nursery-bitvector-query) function)
  (call-next-method)
  (funcall function (%nbq-ids query)) (funcall function (%nbq-buffers query))
  (funcall function (%nbq-rows query)) (funcall function (%nbq-views query))
  ;; Resource backings already have owners. Charge every displaced header,
  ;; including provider-prefix scratch views, without charging their data twice.
  (dolist (vector (list (%nbq-buffers query) (%nbq-rows query) (%nbq-views query)))
    (loop for view across vector when (and view (array-displacement view))
          do (funcall function view)))
  (values))
(defmethod deactivate-component ((query nursery-bitvector-query) construction)
  (declare (ignore construction))
  (fill (%nbq-buffers query) nil) (fill (%nbq-rows query) nil) (fill (%nbq-views query) nil)
  (values))

(defun %bind-nursery-bitvector-query (query planes)
  ;; Construction only. Native BIT operations see N-bit rows, even when a
  ;; provider has supplied larger handles. There is no second relation matrix.
  (let ((n (%nbq-nodes query)))
    (dotimes (row n)
      (setf (aref (%nbq-rows query) row)
            (make-array n :element-type 'bit :displaced-to (aref planes 0)
                          :displaced-index-offset (* row n))))
    (loop for plane in '(3 2 5 6) for i from 0 for handle = (aref planes plane) do
      (setf (aref (%nbq-views query) i)
            (if (= (length handle) n) handle
                (make-array n :element-type 'bit :displaced-to handle)))))
  (values))

(defclass nursery-relations (nursery-metadata-owner traversal-visitor)
  ((extent :initarg :extent :type (unsigned-byte 32) :reader %nr-extent)
   (granule :initarg :granule :type fixnum :reader %nr-granule)
   (nodes :initarg :nodes :type (unsigned-byte 32) :reader %nr-nodes)
   (quantum :initarg :quantum :type (unsigned-byte 32) :reader %nr-quantum)
   (query :initarg :query :reader %nr-query)
   ;; Seven separately acquired simple bit planes: relation, dirty, unknown,
   ;; root scratch, conservative external-strong pins, active and next scratch.
   (ids :initform (map 'vector (lambda (i) (declare (ignore i)) (gensym "NURSERY-"))
                      (make-array 9)) :reader %nr-ids)
   (planes :initform (make-array 7 :initial-element nil) :reader %nr-planes)
   ;; Four N-entry banks: union parents/ranks, occupied-object counts and
   ;; not-yet-scanned initialization counts. No per-object heap records.
   ;; Cold geometry selects real UB8/16/32 backing for the proven ranges.
   ;; The space's object-start bitmap remains allocation authority.
   (indices :initform nil :type (or null (simple-array (unsigned-byte 8) (*))
                                       (simple-array (unsigned-byte 16) (*))
                                       (simple-array (unsigned-byte 32) (*)))
            :accessor %nr-indices)
   (representatives :initform nil :type (or null (simple-array (unsigned-byte 8) (*))
                                               (simple-array (unsigned-byte 16) (*))
                                               (simple-array (unsigned-byte 32) (*)))
                    :accessor %nr-representatives)
   (scan-row :initform -1 :type (signed-byte 32) :accessor %nr-scan-row)
   (rule :initform nil :accessor %nr-rule)
   (rules :initform nil :accessor %nr-rules)))
(defclass nursery-relation-rule ()
  ((facts :initarg :facts :reader %nr-rule-facts)
   (refusal :initform (make-condition 'runtime-rejection :reason :invalid-reference-value)
            :reader %nr-refusal)))

(defmethod deactivate-component ((facts nursery-relations) construction)
  (declare (ignore construction))
  (fill (%nr-planes facts) nil)
  (setf (%nr-indices facts) nil (%nr-representatives facts) nil
        (%nr-rebuild-cycle facts) nil) (values))
(defclass claimore-nursery-space (marksweep-space)
  ((relations :initarg :relations :reader %nursery-relations)
   (metadata-owners :initarg :metadata-owners :reader %nursery-metadata-owners)))

(defmethod nursery-metadata-compatible-p ((facts nursery-relations) space)
  (and (call-next-method)
       (= (%space-extent space) (%nr-extent facts))
       (= (%space-packing-quantum space) (%nr-quantum facts))))

(defun %nursery-metadata-methods-p (owner)
  ;; Construction inspects ordinary generic operations, not a private vtable.
  (flet ((primary-p (methods)
           (find-if (lambda (method) (null (method-qualifiers method))) methods)))
    (and (primary-p (compute-applicable-methods #'prepare-nursery-allocation (list owner nil 0 1)))
         (primary-p (compute-applicable-methods #'finish-nursery-allocation (list owner nil nil)))
         (primary-p (compute-applicable-methods #'retire-nursery-object (list owner nil nil)))
         (primary-p (compute-applicable-methods #'rebuild-nursery-metadata (list owner nil nil))))))

(defun make-nursery-relations (&key extent granule-size packing-quantum)
  (%check-claimore-nursery-extent extent packing-quantum)
  (unless (and (typep extent 'fixnum) (typep granule-size 'fixnum)
               (plusp granule-size))
    (%runtime-reject :invalid-nursery-granules))
  (let ((n (ceiling extent granule-size)))
    (unless (and (<= n (floor most-positive-fixnum n))
                 (<= n (floor (- most-positive-fixnum 16) 32)))
      (%runtime-reject :arithmetic-overflow))
    (let ((facts (make-instance 'nursery-relations :extent extent :nodes n :granule granule-size
                                :quantum packing-quantum
                                :query (make-instance 'nursery-bitvector-query :nodes n
                                         :rows (make-array n :initial-element nil)))))
      (setf (%nr-rule facts) (make-instance 'nursery-relation-rule :facts facts)
            (%nr-rules facts) (list (%nr-rule facts))) facts)))

(defun make-claimore-nursery-space (&key name object-start-map marks extent
                                    packing-quantum descriptor-capacity relations metadata-owners)
  "Bind nursery facts to a nonmoving coarse-reclamation substrate.
This space is not a Claimore plan: precise OVC, local publication and collector
admission still require their actual bindings. Using an ordinary MarkSweep plan
retains its precise liveness; these facts do not relabel that collector as MGC.
METADATA-OWNERS adds independent optional owners (for example line occupancy).
Each supplies its own geometry, storage, barriers and four metadata operations;
no line layout or additional matrix is imposed on the common metadata class."
  (%check-claimore-nursery-extent extent packing-quantum)
  (unless (and (typep relations 'nursery-relations) (null (%nr-space relations))
               (= extent (%nr-extent relations))
               (= packing-quantum (%nr-quantum relations))
               (typep descriptor-capacity '(integer 1 *)))
    (%runtime-reject :invalid-nursery-relations))
  (let* ((owners (cons relations (%proper-list-copy metadata-owners :nursery-metadata-owners)))
         (space (make-instance 'claimore-nursery-space :name name
                 :object-start-map object-start-map :marks marks :extent extent
                 :packing-quantum packing-quantum :descriptor-capacity descriptor-capacity
                 :relations relations :metadata-owners (coerce owners 'simple-vector))))
    ;; Validate the whole set before binding any member. A rejected last owner
    ;; cannot leave the first owner attached to an unreachable partial space.
    (loop for tail on owners for owner = (car tail) do
      (unless (and (typep owner 'nursery-metadata-owner)
                   (not (member owner (cdr tail) :test #'eq))
                   (eq t (nursery-metadata-compatible-p owner space))
                   (%nursery-metadata-methods-p owner))
        (%runtime-reject :invalid-nursery-metadata-owner)))
    (dolist (owner owners) (setf (%nr-space owner) space)) space))

(defmethod component-dependencies ((space claimore-nursery-space))
  (append (call-next-method) (coerce (%nursery-metadata-owners space) 'list)))
(defmethod component-dependencies ((facts nursery-relations))
  (cons (%nr-query facts) (call-next-method)))
(defmethod map-construction-auxiliary-storage ((space claimore-nursery-space) function)
  (call-next-method) (funcall function (%nursery-metadata-owners space)) (values))
(defmethod component-barrier-contributions ((facts nursery-relations)) (%nr-rules facts))
(defmethod visit-reference-location ((facts nursery-relations) identity location)
  (declare (ignore identity))
  (%nr-record-edge facts (%nr-scan-row facts) (load-reference (%space-model (%nr-space facts)) location)))
(defmethod visit-metadata-entry ((facts nursery-relations) address value)
  (declare (ignore value)) (%nr-rebuild-start facts address))
(defmethod visit-nursery-incoming-location ((facts nursery-relations) space source kind location)
  (declare (ignore space source))
  (when (eq kind :strong) (%nr-record-edge facts nil (load-reference (%space-model (%nr-space facts)) location))))
(defmethod map-construction-auxiliary-storage ((facts nursery-relations) function)
  (call-next-method)
  (funcall function (%nr-ids facts)) (funcall function (%nr-planes facts))
  (%map-construction-cons-storage (%nr-rules facts) function)
  (funcall function (%nr-rule facts)) (funcall function (%nr-refusal (%nr-rule facts))) (values))

(defun %nr-integer-element-type (maximum)
  ;; Construction only. Logical ranges choose actual primitive widths.
  (cond ((<= maximum #xff) '(unsigned-byte 8))
        ((<= maximum #xffff) '(unsigned-byte 16))
        (t '(unsigned-byte 32))))
(defun %nr-index-element-type (facts)
  ;; Parents/ranks are <= N-1. Distinct Q-aligned charged allocations
  ;; intersecting one G-byte granule are <= ceil(G/Q)+1, including boundary
  ;; spans, and never exceed E/Q. Pending first-row counts have the same bound.
  (%nr-integer-element-type
   (max (1- (%nr-nodes facts))
        (min (/ (%nr-extent facts) (%nr-quantum facts))
             (1+ (ceiling (%nr-granule facts) (%nr-quantum facts)))))))
(defun %nr-representative-element-type (facts)
  (%nr-integer-element-type (1- (%nr-nodes facts))))

(defmethod component-resources ((facts nursery-relations))
  (let ((n (%nr-nodes facts)) (ids (%nr-ids facts)))
    (append
     (loop for i below 7 for entries = (if (zerop i) (* n n) n) collect
       (make-resource-contribution facts (aref ids i) :packed-bit-vector
         :minimum-physical-bytes (+ 16 (ceiling entries 8)) :logical-entry-bound entries
         :auxiliary-bytes 0 :allocation-context :construction-only
         :exhaustion-action :reject-before-publication))
     (loop for i from 7 below 9 for entries = (if (= i 7) (* 4 n) n)
           for type = (if (= i 7) (%nr-index-element-type facts) (%nr-representative-element-type facts))
           collect
       (make-resource-contribution facts (aref ids i) (list 'simple-array type '(*))
         :minimum-physical-bytes (+ 16 (* (/ (second type) 8) entries)) :logical-entry-bound entries
         :auxiliary-bytes 0 :allocation-context :construction-only
         :exhaustion-action :reject-before-publication)))))

(defmethod initialize-component ((facts nursery-relations) construction)
  (let ((n (%nr-nodes facts)) (ids (%nr-ids facts)))
    (dotimes (i 9)
      (let* ((expected (cond ((zerop i) (* n n)) ((= i 7) (* 4 n)) (t n)))
             (type (cond ((< i 7) 'bit) ((= i 7) (%nr-index-element-type facts))
                         (t (%nr-representative-element-type facts)))))
        (multiple-value-bind (handle present physical entries auxiliary)
            (construction-resource construction (aref ids i))
          (declare (ignore auxiliary))
          (unless (and present (typep handle (if (< i 7) 'simple-bit-vector
                                               (list 'simple-array type '(*))))
                       (>= entries expected) (>= (length handle) expected)
                       (>= physical (+ 16 (if (< i 7) (ceiling expected 8)
                                              (* (/ (second type) 8) expected)))))
            (%runtime-reject :resource-capacity-mismatch))
          (fill handle 0 :end expected)
          (cond ((< i 7) (setf (aref (%nr-planes facts) i) handle))
                ((= i 7) (setf (%nr-indices facts) handle))
                (t (setf (%nr-representatives facts) handle))))))
    (dotimes (i n) (setf (aref (%nr-indices facts) i) i (aref (%nr-representatives facts) i) i))
    (%bind-nursery-bitvector-query (%nr-query facts) (%nr-planes facts)))
  (values))
(defmethod validate-component ((facts nursery-relations) configuration)
  (unless (and (%nr-space facts) (eq configuration (%space-configuration (%nr-space facts)))
               (= (%nr-extent facts) (%space-extent (%nr-space facts)))
               (= (%nr-quantum facts) (%space-packing-quantum (%nr-space facts))))
    (%runtime-reject :invalid-nursery-relations)) (values))

(defun %nr-node (facts address)
  (let ((space (%nr-space facts)))
    (and (typep address 'fixnum) (%space-contains-address-p space address)
         (floor (- address (%space-base space)) (%nr-granule facts)))))
(defun %nr-find (indices node)
  (loop for parent = (aref indices node)
        until (= parent node)
        do (setf (aref indices node) (aref indices parent) node parent)
        finally (return node)))
(defun %nr-join (indices n a b)
  (let ((a (%nr-find indices a)) (b (%nr-find indices b)))
    (unless (= a b)
      (let ((ar (aref indices (+ n a))) (br (aref indices (+ n b))))
        (cond ((< ar br) (setf (aref indices a) b))
              (t (setf (aref indices b) a)
                 (when (= ar br) (incf (aref indices (+ n a))))))))) (values))
(defun %nr-span (facts address charged)
  (let* ((space (%nr-space facts)) (first (%nr-node facts address)) (end (+ address charged)))
    (unless (and first (typep charged 'fixnum) (plusp charged)
                 (zerop (mod charged (%nr-quantum facts)))
                 (zerop (mod (- address (%space-base space)) (%nr-quantum facts)))
                 (<= end (%space-limit space)))
      (%runtime-reject :fatal-invariant))
    (values first (ceiling (- end (%space-base space)) (%nr-granule facts)))))

(defun %nr-add-span (facts address charged)
  (let ((n (%nr-nodes facts)) (indices (%nr-indices facts)))
    (multiple-value-bind (first end) (%nr-span facts address charged)
      (loop for row from first below end do
        (incf (aref indices (+ (* 2 n) row))) (%nr-join indices n first row))
      first)))

(defmethod prepare-nursery-allocation ((facts nursery-relations) context address charged)
  (declare (ignore context))
  (let* ((n (%nr-nodes facts)) (indices (%nr-indices facts))
         (first (%nr-add-span facts address charged)))
    (incf (aref indices (+ (* 3 n) first)))
    (setf (sbit (aref (%nr-planes facts) 2) first) 1)) (values))
(defmethod finish-nursery-allocation ((facts nursery-relations) context reference)
  (declare (ignore context))
  (let* ((space (%nr-space facts)) (n (%nr-nodes facts))
         (row (%nr-node facts (reference-address (%space-model space) reference)))
         (pending (+ (* 3 n) row)))
    (unless (plusp (aref (%nr-indices facts) pending)) (%runtime-reject :fatal-invariant))
    (setf (%nr-scan-row facts) row)
    (unwind-protect (map-reference-locations (%space-model space) reference facts)
      (setf (%nr-scan-row facts) -1))
    (when (zerop (decf (aref (%nr-indices facts) pending)))
      (setf (sbit (aref (%nr-planes facts) 2) row) 0))) (values))

(defmethod %prepare-allocation-metadata ((space claimore-nursery-space) context address charged)
  (loop for owner across (%nursery-metadata-owners space) do
    (prepare-nursery-allocation owner context address charged)) (values))
(defmethod %finish-allocation-metadata ((space claimore-nursery-space) context reference)
  (loop for owner across (%nursery-metadata-owners space) do
    (finish-nursery-allocation owner context reference)) (values))

(defun %nr-record-edge (facts source-row value)
  (let ((model (%space-model (%nr-space facts))))
    (unless (reference-value-valid-p model value) (error (%nr-refusal (%nr-rule facts))))
    (when (valid-reference-p model value)
      (multiple-value-bind (start descriptor) (normalize-reference model value)
        (declare (ignore descriptor))
        (let ((target (%nr-node facts (reference-address model start))))
          (when target
            (if source-row
                (setf (sbit (aref (%nr-planes facts) 0) (+ (* source-row (%nr-nodes facts)) target)) 1)
                (setf (sbit (aref (%nr-planes facts) 4) target) 1))))))) (values))
(defun %nr-record-store (facts location old final)
  (let ((model (%space-model (%nr-space facts))))
    (multiple-value-bind (address generation strength identity hash) (describe-reference-location model location)
      (declare (ignore generation identity hash))
      ;; Conditional locations never become ordinary strong graph/incoming
      ;; edges. Their future typed ownership/clearing binding is separate.
      (when (eq strength :strong)
        (let ((row (%nr-node facts address)))
          (when (and row (valid-reference-p model old))
            (setf (sbit (aref (%nr-planes facts) 1) row) 1))
          (%nr-record-edge facts row final))))) (values))

(defmethod describe-barrier-contribution ((rule nursery-relation-rule))
  (values :nursery-relations '(:store :cas :bulk) nil t t nil nil
          :observe-final :retry-before-exposure/fatal-after))
(defmethod barrier-contribution-reserve ((rule nursery-relation-rule) context operation location)
  (declare (ignore operation location))
  (if (eq (%context-configuration context) (%space-configuration (%nr-space (%nr-rule-facts rule))))
      (values rule :ready) (values nil :retry)))
(defmethod barrier-contribution-admit ((rule nursery-relation-rule) reservation context operation location)
  (declare (ignore context operation location)) (if (eq rule reservation) :complete :retry))
(defun %nr-values-valid-p (model values)
  (if (listp values)
      (loop for tail on values always (reference-value-valid-p model (car tail)))
      (loop for i below (length values) always (reference-value-valid-p model (aref values i)))))
(defmethod barrier-contribution-transform ((rule nursery-relation-rule) reservation context operation location old candidate)
  (declare (ignore reservation context location old))
  (let ((model (%space-model (%nr-space (%nr-rule-facts rule)))))
    (if (if (eq operation :bulk)
            (%nr-values-valid-p model candidate)
            (reference-value-valid-p model candidate))
        (values candidate :complete nil) (values nil :rejected (%nr-refusal rule)))))
(defmethod barrier-contribution-before-exposure
    ((rule nursery-relation-rule) reservation context operation location old final)
  (declare (ignore reservation context))
  (let ((facts (%nr-rule-facts rule)))
    (if (eq operation :bulk)
        (let ((locations location) (olds old) (values final))
          (dotimes (i (length location))
            (%nr-record-store facts
              (if (listp location) (pop locations) (aref locations i))
              (if (listp old) (pop olds) (aref olds i))
              (if (listp final) (pop values) (aref values i)))))
        (%nr-record-store facts location old final))) (values))
(defmethod barrier-contribution-after-exposure ((rule nursery-relation-rule) reservation context operation location old final)
  (declare (ignore rule reservation context operation location old final)) (values))
(defmethod barrier-contribution-cancel ((rule nursery-relation-rule) reservation)
  ;; Conservative pre-exposure insertions may survive a failed CAS/canceled
  ;; exposure. No exact source-location count is claimed here.
  (declare (ignore rule reservation)) (values))

(defmethod retire-nursery-object ((facts nursery-relations) cycle start)
  (declare (ignore cycle))
  (let* ((space (%nr-space facts)) (n (%nr-nodes facts)) (indices (%nr-indices facts))
         (address (reference-address (%space-model space) start))
         (charged (%align-up (object-size (%space-model space) start) (%nr-quantum facts))))
    (multiple-value-bind (first end) (%nr-span facts address charged)
      (loop for row from first below end do
        (unless (plusp (aref indices (+ (* 2 n) row))) (%runtime-reject :fatal-invariant))
        (when (zerop (decf (aref indices (+ (* 2 n) row))))
          (fill (aref (%nr-planes facts) 0) 0 :start (* row n) :end (* (1+ row) n))
          (setf (sbit (aref (%nr-planes facts) 1) row) 0))))) (values))

(defmethod finish-space :before ((space claimore-nursery-space) cycle)
  ;; Deaths are frozen in the closed commit. Sizes remain available before the
  ;; primary clears authoritative starts/retires the actual representations.
  (dotimes (i (%cycle-death-count cycle))
    (when (eq space (%runtime-space-ref (%cycle-death-spaces cycle) i))
      (loop for owner across (%nursery-metadata-owners space) do
        (retire-nursery-object owner cycle (aref (%cycle-death-starts cycle) i))))) (values))

(defun %require-nursery-metadata-rebuild (space cycle incoming)
  (unless (and (typep space 'claimore-nursery-space) (typep cycle 'sequential-cycle)
               (eq (%space-configuration space) (%cycle-configuration cycle))
               (eq cycle (%plan-cycle (%cycle-plan cycle)))
               (eq (%plan-state (%cycle-plan cycle)) :collecting)
               (%cycle-commit-started-p cycle) (%cycle-coverage cycle)
               (find space (%cycle-spaces cycle) :test #'eq)
               (eq space (nursery-incoming-space incoming))
               ;; The plan owns admission of outside publishers. Metadata
               ;; refresh must not independently demand a whole-image drain.
               (not (%allocator-last-valid-p (%space-allocator space))))
    (%runtime-reject :invalid-nursery-metadata-rebuild)) (values))

(defmethod rebuild-nursery-metadata :around ((owner nursery-metadata-owner) cycle incoming)
  (%require-nursery-metadata-rebuild (nursery-metadata-space owner) cycle incoming)
  (when (%nr-rebuild-cycle owner) (%runtime-reject :invalid-nursery-metadata-rebuild))
  (setf (%nr-rebuild-cycle owner) cycle)
  ;; Only normal completion settles this owner's receipt, including optional
  ;; line owners. An outer collector retains any original nonlocal exit.
  (multiple-value-prog1 (call-next-method) (setf (%nr-rebuild-cycle owner) nil)))
(defmethod rebuild-nursery-metadata ((space claimore-nursery-space) cycle incoming)
  (%require-nursery-metadata-rebuild space cycle incoming)
  (loop for owner across (%nursery-metadata-owners space) do
    (rebuild-nursery-metadata owner cycle incoming)) (values))

(defun %nr-rebuild-start (facts address)
  (let* ((space (%nr-space facts)) (model (%space-model space))
         (start (reference-from-start model space address))
         (charged (%align-up (object-size model start) (%nr-quantum facts)))
         (row (%nr-add-span facts address charged)))
    (setf (%nr-scan-row facts) row)
    (unwind-protect (map-reference-locations model start facts)
      (setf (%nr-scan-row facts) -1))) (values))

(defmethod rebuild-nursery-metadata ((facts nursery-relations) cycle incoming)
  ;; Forget old physical coordinates, including empty rows, span unions and
  ;; external pin insertions. Unknown is a conservative veto until BOTH exact
  ;; scans return; an original ERROR/THROW never certifies a completed rebuild.
  (let ((n (%nr-nodes facts)) (planes (%nr-planes facts)) (indices (%nr-indices facts)))
    (dotimes (i 7) (fill (aref planes i) (if (= i 2) 1 0) :end (if (zerop i) (* n n) n)))
    (fill indices 0 :end (* 4 n))
    (dotimes (row n)
      (setf (aref indices row) row (aref (%nr-representatives facts) row) row))
    (metadata-map-present (%space-object-start-map (%nr-space facts))
                          (%space-range (%nr-space facts)) facts)
    (multiple-value-bind (status reason)
        (map-nursery-incoming-locations incoming facts)
      (unless (and (eq status :complete) (null reason)) (error (%nr-refusal (%nr-rule facts)))))
    (fill (aref planes 2) 0 :end n)) (values))

(defun %query-nursery-relations (facts root-pins pass-limit &key (observed-external-p t))
  "Query real nursery facts into reused scratch under caller-owned exclusion.
ROOT-PINS must cover the selected protected root/conditional/finalizer view;
this helper cannot establish that coverage or admit reclamation. External
strong pins and stale rows/unions remain conservative until complete deletion
reconciliation. Only a binding with complete protected exact incoming coverage
may omit observed external pins. This does not erase their stored facts.
Result scratch cannot survive another query or facts mutation."
  (let* ((n (%nr-nodes facts)) (planes (%nr-planes facts)) (indices (%nr-indices facts)))
    (when (loop for owner across (%nursery-metadata-owners (%nr-space facts))
                thereis (%nr-rebuild-cycle owner))
      (return-from %query-nursery-relations (values nil 0 nil 0 :metadata-busy)))
    (unless (and (typep root-pins 'simple-bit-vector) (>= (length root-pins) n)
                 (typep pass-limit 'fixnum) (<= 0 pass-limit (floor most-positive-fixnum (* n n))))
      (return-from %query-nursery-relations (values nil 0 nil 0 :invalid-query)))
    (when (find root-pins planes :test #'eq)
      (return-from %query-nursery-relations (values nil 0 nil 0 :scratch-alias)))
    (dotimes (row n)
      (setf (sbit (aref planes 3) row)
            (logior (sbit root-pins row) (if observed-external-p (sbit (aref planes 4) row) 0))
            (aref (%nr-representatives facts) row) (%nr-find indices row)))
    (let* ((query (%nr-query facts)) (buffers (%nbq-buffers query)))
      (%peel-bitvector-granules (aref planes 0) (aref planes 3) (%nr-representatives facts)
                               (aref planes 2) (aref planes 5) (aref planes 6)
                               (%nbq-rows query) (%nbq-views query)
                               (aref buffers 0) (aref buffers 1) (aref buffers 2) pass-limit n))))
