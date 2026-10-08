;;;; Sparse nursery conditional ownership. No object/start scan during MGC.
(in-package #:clamsara)

(defgeneric nursery-conditional-pins (owner cycle))
(defgeneric prepare-nursery-conditionals (owner cycle retained))
(defgeneric cancel-nursery-conditionals (owner cycle))
(defgeneric commit-nursery-conditionals (owner cycle))
(defgeneric rebuild-nursery-finalizer-pins (registry cycle))
(defmethod rebuild-nursery-finalizer-pins ((registry t) cycle)
  (declare (ignore registry cycle)) (values))

(defclass nursery-conditional-directory (nursery-incoming-directory)
  ((conditional-ids :initform (vector (gensym "CONDITIONAL-HEADS-") (gensym "CONDITIONAL-LINKS-")
                         (gensym "CONDITIONAL-DATA-") (gensym "CONDITIONAL-KNOWN-")
                         (gensym "CONDITIONAL-PINS-") (gensym "CONDITIONAL-WORK-"))
        :type simple-vector :reader %nc-ids)
   (conditional-heads :initform nil :type (or null (simple-array (unsigned-byte 32) (*))) :accessor %nc-heads)
   (conditional-links :initform nil :type (or null (simple-array (unsigned-byte 32) (*))) :accessor %nc-links)
   ;; Clear policy, current key/value, then prospective key/value. Opaque
   ;; reference encodings stay boxed; numeric indexes do not share this plane.
   (conditional-data :initform nil :type (or null simple-vector) :accessor %nc-data)
   (conditional-known :initform nil :type (or null simple-bit-vector) :accessor %nc-known)
   (conditional-pins :initform nil :type (or null simple-bit-vector) :accessor %nc-pins)
   (conditional-work :initform nil :type (or null simple-bit-vector) :accessor %nc-work)
   (conditional-phase :initform :idle :type (member :idle :initializing :preparing :ready :committing :rebuilding :finalizing :reserving-finalizer :failed) :accessor %nc-phase)
   (conditional-journal :initform 0 :type (unsigned-byte 32) :accessor %nc-journal)
   (conditional-prepared :initform 0 :type (unsigned-byte 32) :accessor %nc-prepared)
   (conditional-cycle :initform nil :type (or null sequential-cycle) :accessor %nc-cycle)
   (conditional-row :initform 0 :type (unsigned-byte 32) :accessor %nc-row)
   (conditional-part :initform nil :type (member nil :verify :commit :key :rebuild :rebuild-key) :accessor %nc-part)))
(defclass nursery-conditional-rule (nursery-incoming-rule) ())

(defun make-nursery-conditional-directory (&key space capacity movement-capacity (probe-bound 32))
  "Maintain exact weak/pair sites and their nursery target indexes.
Capacity bounds actual descriptor leases, not heap cells. The owner shares
ordinary incoming leases and movement repair; it roots no source. Its guarded
key-to-value facts are conservative until protected OVC rebuild. All managed
conditional stores must use the composed barrier. No local/SMP admission is
provided by this directory, and its capacity contributes to the storage budget."
  (unless (and (typep capacity '(integer 1 #xffffffff))
               (typep space 'claimore-nursery-space)
               (<= (%nr-nodes (%nursery-relations space)) (min #xfffffffe (floor (- most-positive-fixnum 20) 8)))) (%runtime-reject :invalid-incoming-directory))
  (%make-nursery-incoming-directory 'nursery-conditional-directory
    'nursery-conditional-rule space capacity movement-capacity probe-bound))

(defun %nc-nodes (owner) (%nr-nodes (%nursery-relations (%ni-space owner))))
(defun %nc-link (owner bank row) (aref (%nc-links owner) (+ (* bank (%ni-capacity owner)) row)))
(defun (setf %nc-link) (value owner bank row)
  (setf (aref (%nc-links owner) (+ (* bank (%ni-capacity owner)) row)) value))
(defun %nc-value (owner bank row) (aref (%nc-data owner) (+ (* bank (%ni-capacity owner)) row)))
(defun (setf %nc-value) (value owner bank row)
  (setf (aref (%nc-data owner) (+ (* bank (%ni-capacity owner)) row)) value))
(defun %nc-fail (owner) (error (%ni-refusal (%ni-rule owner))))

(defmethod %nursery-incoming-source-admitted-p ((owner nursery-conditional-directory) address kind)
  (or (member kind '(:weak :ephemeron) :test #'eq) (call-next-method)))
(defmethod %nursery-incoming-conditional-replay-source-p ((owner nursery-conditional-directory) space)
  ;; Precise OVC already replays discovered nursery sources. Local leases
  ;; belong to this sparse owner, not a second conditional discovery list.
  (not (eq space (%ni-space owner))))
(defmethod map-construction-auxiliary-storage :after ((owner nursery-conditional-directory) function)
  (funcall function (%nc-ids owner)) (values))
(defun %nc-resource-entries (owner i)
  (let ((c (%ni-capacity owner)) (n (%nc-nodes owner)))
    (case i (0 (1+ (* 2 n))) (1 (* 8 c)) (2 (* 7 c)) (3 c) (4 n) (5 (* 4 c)))))
(defun %nc-resource-bytes (i count)
  (+ 16 (case i ((0 1) (* 4 count)) (2 (* 8 count)) (otherwise (ceiling count 8)))))
(defmethod component-resources ((owner nursery-conditional-directory))
  (append (call-next-method)
      (loop for i below 6
            for count = (%nc-resource-entries owner i)
            for representation = (case i ((0 1) '(simple-array (unsigned-byte 32) (*)))
                                         (2 :runtime-object-vector) (otherwise :packed-bit-vector))
            for bytes = (%nc-resource-bytes i count)
            collect (make-resource-contribution owner (aref (%nc-ids owner) i) representation
                      :minimum-physical-bytes bytes :logical-entry-bound count
                      :auxiliary-bytes 0 :allocation-context :construction-only
                      :exhaustion-action :reject-before-publication))))
(defgeneric %nursery-conditional-backing-alias-p (owner handle))
(defmethod %nursery-conditional-backing-alias-p ((owner nursery-conditional-directory) handle)
  (or (eq handle (%ni-rows owner)) (eq handle (%ni-buckets owner)) (eq handle (%ni-seen owner))
      (eq handle (%nc-heads owner)) (eq handle (%nc-links owner)) (eq handle (%nc-data owner))
      (eq handle (%nc-known owner)) (eq handle (%nc-pins owner)) (eq handle (%nc-work owner))))
(defmethod initialize-component :after ((owner nursery-conditional-directory) construction)
  (dotimes (i 6)
    (let ((count (%nc-resource-entries owner i)))
      (multiple-value-bind (handle present physical entries auxiliary)
          (construction-resource construction (aref (%nc-ids owner) i))
        (declare (ignore auxiliary))
        (unless (and present
                     (case i ((0 1) (typep handle '(simple-array (unsigned-byte 32) (*))))
                             (2 (typep handle 'simple-vector)) (otherwise (typep handle 'simple-bit-vector)))
                     (>= entries count) (>= (length handle) count)
                     (>= physical (%nc-resource-bytes i count)))
          (%runtime-reject :resource-capacity-mismatch))
        (when (%nursery-conditional-backing-alias-p owner handle) (%runtime-reject :resource-capacity-mismatch))
        (fill handle (if (= i 2) nil 0) :end count)
        (case i (0 (setf (%nc-heads owner) handle)) (1 (setf (%nc-links owner) handle))
                (2 (setf (%nc-data owner) handle)) (3 (setf (%nc-known owner) handle))
                (4 (setf (%nc-pins owner) handle)) (5 (setf (%nc-work owner) handle))))))
  (values))

;; Code zero means no link; code 1+row permits dense row zero. Two independent
;; intrusive indexes use banks 0..2 (target) and 3..5 (source). No bucket scan
;; is needed to remove a changed target, and no heap row is inspected.
(defun %nc-index-remove (owner row sourcep)
  (let* ((bank (if sourcep 3 0)) (node (%nc-link owner (+ bank 2) row))
         (previous (%nc-link owner bank row)) (next (%nc-link owner (1+ bank) row)))
    (when (plusp node)
      (if (plusp previous) (setf (%nc-link owner (1+ bank) (1- previous)) next)
          (setf (aref (%nc-heads owner) (+ (if sourcep (1+ (%nc-nodes owner)) 0) (1- node))) next))
      (when (plusp next) (setf (%nc-link owner bank (1- next)) previous)))
    (setf (%nc-link owner bank row) 0 (%nc-link owner (1+ bank) row) 0
          (%nc-link owner (+ bank 2) row) 0)) (values))
(defun %nc-index-set (owner row node sourcep)
  (%nc-index-remove owner row sourcep)
  (when node
    (let* ((bank (if sourcep 3 0)) (index (+ (if sourcep (1+ (%nc-nodes owner)) 0) node))
           (first (aref (%nc-heads owner) index)) (code (1+ row)))
      (setf (%nc-link owner (+ bank 2) row) (1+ node)
            (%nc-link owner (1+ bank) row) first
            (aref (%nc-heads owner) index) code)
      (when (plusp first) (setf (%nc-link owner bank (1- first)) code)))) (values))

(defun %nc-reference-node (owner value)
  (let ((model (%ni-model owner)))
    (unless (reference-value-valid-p model value) (%nc-fail owner))
    (when (valid-reference-p model value)
      (%nr-node (%nursery-relations (%ni-space owner))
        (reference-address model (normalize-reference model value))))))
(defun %nc-record-pair (owner row key value)
  (let* ((model (%ni-model owner)) (facts (%nursery-relations (%ni-space owner)))
         (kind (%ni-cell owner 2 row))
         (inactive (and (eq kind :ephemeron)
                        (reference-encoding-equal-p model value (%nc-value owner 2 row)))))
    ;; An inactive value grants no ephemeron value dependency. An admitted
    ;; nonclearing key still has independently readable raw bits, so its
    ;; nursery interpretation is conservatively pinned until protected repair.
    (when (and (eq kind :ephemeron) (null (%nc-value owner 0 row))
               (= 1 (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row))))
      (let ((key-node (%nc-reference-node owner key)))
        (when key-node (setf (sbit (%nc-pins owner) key-node) 1))))
    (setf (%nc-value owner 3 row) key (%nc-value owner 4 row) value)
    (let ((target (unless inactive
                    (if (and (eq kind :ephemeron) (%nc-value owner 0 row)
                             (reference-encoding-equal-p model key (%nc-value owner 1 row)))
                        ;; An explicitly cleared immediate key has no nursery
                        ;; granule. Its actual pair belongs to the ineligible
                        ;; bucket until a sparse clear acknowledges it.
                        (%nc-nodes owner)
                        (%nc-reference-node owner (if (eq kind :weak) value key))))))
      (%nc-index-set owner row target nil)
      (%nc-index-set owner row (%nr-node facts (%ni-cell owner 0 row)) t)
      (when (and (eq kind :ephemeron) (not inactive)
                 (not (and (%nc-value owner 0 row)
                           (reference-encoding-equal-p model key (%nc-value owner 1 row)))))
        (let ((value-node (%nc-reference-node owner value)))
          (when value-node
            (if target
                ;; Losing source reachability can only leave a conservative
                ;; key dependency. No unconditional value root is introduced.
                (%nr-record-edge facts target value)
                (setf (sbit (%nc-pins owner) value-node) 1))))))) (values))

(defun %nc-initial-row (owner location)
  (multiple-value-bind (complete row) (%ni-register owner location (load-reference (%ni-model owner) location))
    (unless (and complete row) (%nc-fail owner)) row))
(defmethod visit-reference-location ((owner nursery-conditional-directory) id location)
  (declare (ignore id))
  (if (eq (%nc-phase owner) :initializing)
      (let ((value (load-reference (%ni-model owner) location)))
        (unless (%ni-register owner location value) (%nc-fail owner))
        ;; Reuse the relation owner's typed strong-store interpretation. The
        ;; allocation may begin with a nonempty outside field; registration
        ;; alone would not seed a no-enumeration MGC query.
        (%nr-record-store (%nursery-relations (%ni-space owner)) location nil value))
      (call-next-method)) (values))
(defmethod visit-weak-descriptor ((owner nursery-conditional-directory) id location clear)
  (declare (ignore id))
  (if (eq (%nc-phase owner) :initializing)
      (let ((row (%nc-initial-row owner location)))
        (setf (%nc-value owner 0 row) nil (%nc-value owner 1 row) nil
              (%nc-value owner 2 row) clear (sbit (%nc-known owner) row) 1)
        (%nc-record-pair owner row nil (load-reference (%ni-model owner) location)))
      (call-next-method)))
(defmethod visit-ephemeron-descriptor ((owner nursery-conditional-directory) id key value cp ck cv)
  (declare (ignore id))
  (if (eq (%nc-phase owner) :initializing)
      (let* ((model (%ni-model owner)) (row (%nc-initial-row owner key))
             (v (load-reference model value)))
        (setf (%nc-value owner 0 row) cp (%nc-value owner 1 row) ck
              (%nc-value owner 2 row) cv (sbit (%nc-known owner) row) 1
              (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row))
              (if (reference-encoding-equal-p model v cv) 0 1))
        (%nc-record-pair owner row
          (unless (reference-encoding-equal-p model v cv) (load-reference model key)) v))
      (call-next-method)))
(defmethod map-initial-nursery-conditionals ((owner nursery-conditional-directory) reference visitor)
  (declare (ignore visitor))
  (unless (eq (%nc-phase owner) :idle) (%nc-fail owner))
  (setf (%nc-phase owner) :initializing)
  (let ((complete nil))
    (unwind-protect
      (progn (map-weak-descriptors (%ni-model owner) reference owner)
             (map-ephemeron-descriptors (%ni-model owner) reference owner)
             (setf complete t))
      (setf (%nc-phase owner) (if complete :idle :failed)))) (values))

(defmethod %finish-nursery-conditional-source ((owner nursery-conditional-directory) context reference)
  (unless (and (eq (%context-configuration context) (%ni-configuration owner))
               (eq (%ni-phase owner) :idle) (eq (%nc-phase owner) :idle)) (%nc-fail owner))
  (setf (%ni-phase owner) :reserved (%nc-phase owner) :initializing)
  (let ((complete nil))
    (unwind-protect
      (progn (map-reference-locations (%ni-model owner) reference owner)
             (setf (%nc-phase owner) :idle)
             (map-initial-nursery-conditionals owner reference owner)
             (%ni-finish-journal owner nil) (setf complete t))
      (unless complete (setf (%ni-phase owner) :failed (%nc-phase owner) :failed)))) (values))

(defun %nc-location-row (owner location)
  (multiple-value-bind (address generation strength identity hash)
      (describe-reference-location (%ni-model owner) location)
    (let ((kind (%ni-kind strength)))
      (unless (member kind '(:weak :ephemeron) :test #'eq)
        (return-from %nc-location-row (values nil strength)))
      (multiple-value-bind (row depth complete) (%ni-find owner address generation kind identity hash)
        (declare (ignore depth))
        (unless (and complete row (= 1 (sbit (%nc-known owner) row))) (%nc-fail owner))
        (values row strength)))))
(defun %nc-overlay (owner location value)
  (multiple-value-bind (row strength) (%nc-location-row owner location)
    (when row
      (unless (= 1 (sbit (%nc-work owner) row))
        (setf (%nc-value owner 5 row) (%nc-value owner 3 row)
              (%nc-value owner 6 row) (%nc-value owner 4 row)
              (%nc-link owner 6 row) (%nc-journal owner)
              (%nc-journal owner) (1+ row) (sbit (%nc-work owner) row) 1))
      (setf (%nc-value owner (if (eq strength :ephemeron-key) 5 6) row) value)
      (when (eq strength :ephemeron-key)
        (setf (sbit (%nc-work owner) (+ (* 3 (%ni-capacity owner)) row)) 1)))) (values))
(defun %nc-clear-journal (owner)
  (loop for code = (%nc-journal owner) then next while (plusp code)
        for row = (1- code) for next = (%nc-link owner 6 row) do
          (setf (%nc-value owner 5 row) nil (%nc-value owner 6 row) nil
                (%nc-link owner 6 row) 0 (sbit (%nc-work owner) row) 0
                (sbit (%nc-work owner) (+ (* 3 (%ni-capacity owner)) row)) 0))
  (setf (%nc-journal owner) 0) (values))
(defmethod barrier-contribution-transform ((rule nursery-conditional-rule) reservation context operation location old final)
  (declare (ignore context old))
  (multiple-value-bind (candidate status reason) (call-next-method)
    (unless (eq status :complete)
      (return-from barrier-contribution-transform (values candidate status reason)))
    (if (eq operation :bulk)
        (let ((locations location) (values candidate))
          (dotimes (i (length location))
            (%nc-overlay reservation (if (listp location) (pop locations) (aref location i))
                                     (if (listp candidate) (pop values) (aref candidate i)))))
        (%nc-overlay reservation location candidate))
    ;; An inactive key invalidated by a dead-granule commit is unobservable.
    ;; It cannot acquire a successor interpretation merely because a new value
    ;; is written. A fresh admitted key write (possibly in this bulk) is needed.
    (loop for code = (%nc-journal reservation) then (%nc-link reservation 6 (1- code))
          while (plusp code) for row = (1- code) do
            (when (and (eq (%ni-cell reservation 2 row) :ephemeron)
                       (not (reference-encoding-equal-p (%ni-model reservation)
                              (%nc-value reservation 6 row) (%nc-value reservation 2 row)))
                       (zerop (sbit (%nc-work reservation) (+ (* 2 (%ni-capacity reservation)) row)))
                       (zerop (sbit (%nc-work reservation) (+ (* 3 (%ni-capacity reservation)) row))))
              (return-from barrier-contribution-transform (values nil :rejected (%ni-refusal rule)))))
    (values candidate :complete nil)))
(defmethod barrier-contribution-before-exposure :after ((rule nursery-conditional-rule) reservation context operation location old final)
  (declare (ignore rule context operation location old final))
  (loop for code = (%nc-journal reservation) then (%nc-link reservation 6 (1- code))
        while (plusp code) for row = (1- code) do
          (when (= 1 (sbit (%nc-work reservation) (+ (* 3 (%ni-capacity reservation)) row)))
            (setf (sbit (%nc-work reservation) (+ (* 2 (%ni-capacity reservation)) row)) 1))
          (%nc-record-pair reservation row (%nc-value reservation 5 row) (%nc-value reservation 6 row))) (values))
(defmethod barrier-contribution-after-exposure :after ((rule nursery-conditional-rule) reservation context operation location old final)
  (declare (ignore rule context operation location old final)) (%nc-clear-journal reservation))
(defmethod barrier-contribution-cancel :after ((rule nursery-conditional-rule) reservation)
  (declare (ignore rule)) (%nc-clear-journal reservation))

(defun %nc-single-receipt (&optional (value nil present) &rest excess)
  (declare (dynamic-extent excess))
  (unless (and present (null excess)) (%runtime-reject :fatal-invariant)) value)
(defun %nc-owned-cycle-p (owner cycle)
  (and (typep cycle 'sequential-cycle)
       (eq (%cycle-configuration cycle) (%ni-configuration owner))
       (eq (%plan-nursery-conditional-owner (%cycle-plan cycle)) owner)
       (%cycle-coverage cycle)))
(defmethod nursery-conditional-pins ((owner nursery-conditional-directory) cycle)
  (if (and (%nc-owned-cycle-p owner cycle) (eq (%nc-phase owner) :idle)
           (eq (%ni-phase owner) :idle) (zerop (%nc-journal owner)))
      (values (%nc-pins owner) :complete nil)
      (values nil :retained :directory-busy)))

;; Reading a pair always observes the value first. The owner itself is the
;; fixed borrowed visitor; neither half nor a callback closure is retained.
(defmethod visit-borrowed-reference-location ((owner nursery-conditional-directory) location)
  (if (member (%nc-part owner) '(:rebuild :rebuild-key) :test #'eq)
      (%nc-rebuild-borrowed owner location)
      (if (member (%nc-part owner) '(:verify :commit :key) :test #'eq)
      (%nc-borrowed owner location)
      (call-next-method))))
(defun %nc-borrowed (owner location)
  (let* ((model (%ni-model owner)) (row (1- (%nc-row owner)))
         (kind (%ni-cell owner 2 row)) (part (%nc-part owner)))
    (multiple-value-bind (actual strength) (%nc-location-row owner location)
      (unless (eql row actual) (%nc-fail owner))
      (when (eq part :key)
        (let ((key (load-reference model location)))
          (unless (and (eq strength :ephemeron-key)
                       (reference-encoding-equal-p model key (%nc-value owner 3 row))) (%nc-fail owner))
          (when (and (eq (%nc-phase owner) :committing) (%nc-value owner 0 row))
            (unless (reference-encoding-equal-p model
                      (multiple-value-call #'%nc-single-receipt
                        (store-reference-raw model location (%nc-value owner 1 row) :release))
                      (%nc-value owner 1 row)) (%nc-fail owner))))
        (return-from %nc-borrowed (values)))
      (if (eq kind :weak)
          (let ((value (load-reference model location)))
            (unless (and (eq strength :weak)
                         (reference-encoding-equal-p model value (%nc-value owner 4 row))) (%nc-fail owner))
            (when (eq part :commit)
              (unless (reference-encoding-equal-p model
                        (multiple-value-call #'%nc-single-receipt
                          (store-reference-raw model location (%nc-value owner 2 row) :release))
                        (%nc-value owner 2 row)) (%nc-fail owner))))
          (progn
            ;; A generated pair lease can return either half. Resolve the value
            ;; first without inventing an offset or copying a location wrapper.
            (when (eq strength :ephemeron-key)
              (unless (eq :present (multiple-value-call #'%nc-single-receipt
                                    (call-with-ephemeron-companion model location owner))) (%nc-fail owner))
              (return-from %nc-borrowed (values)))
            (unless (and (eq strength :ephemeron-value)
                         (reference-encoding-equal-p model (load-reference model location)
                                                     (%nc-value owner 4 row))) (%nc-fail owner))
            (setf (%nc-part owner) :key)
            (unwind-protect
              (unless (eq :present (multiple-value-call #'%nc-single-receipt
                                    (call-with-ephemeron-companion model location owner))) (%nc-fail owner))
              (setf (%nc-part owner) part))
            (when (eq part :commit)
              (unless (reference-encoding-equal-p model
                        (multiple-value-call #'%nc-single-receipt
                          (store-reference-raw model location (%nc-value owner 2 row) :release))
                        (%nc-value owner 2 row)) (%nc-fail owner))))))) (values))
(defun %nc-resolve (owner row operation)
  (setf (%nc-row owner) (1+ row) (%nc-part owner) operation)
  (unwind-protect
    (unless (eq :present (multiple-value-call #'%nc-single-receipt
                          (call-with-reference-location (%ni-model owner) (%ni-cell owner 5 row) owner)))
      (%nc-fail owner))
    (setf (%nc-row owner) 0 (%nc-part owner) nil)) (values))

(defun %nc-prepare-row (owner row dropp)
  (let* ((c (%ni-capacity owner)) (drop-index (+ c row)))
    (unless (= 1 (sbit (%nc-work owner) row))
      (setf (%nc-link owner 7 row) (%nc-prepared owner) (%nc-prepared owner) (1+ row)
            (sbit (%nc-work owner) row) 1))
    (when dropp (setf (sbit (%nc-work owner) drop-index) 1))))
(defmethod prepare-nursery-conditionals ((owner nursery-conditional-directory) cycle retained)
  "Prepare only dead-granule buckets; a retained bit must cover complete spans.
The caller owns source/pair writer exclusion and this exact cycle's root scope.
This operation never establishes that scope or authorizes granule reclamation."
  (unless (and (%nc-owned-cycle-p owner cycle) (eq (%nc-phase owner) :idle)
               (eq (%ni-phase owner) :idle) (zerop (%nc-journal owner))
               (typep retained 'simple-bit-vector) (>= (length retained) (%nc-nodes owner))
               (not (eq retained (%nc-pins owner))))
    (return-from prepare-nursery-conditionals (values :retained :directory-busy)))
  (setf (%nc-cycle owner) cycle (%nc-phase owner) :preparing)
  (let ((complete nil) (n (%nc-nodes owner)))
    (unwind-protect
      (progn
        ;; Source tombstones dominate target clears, including a pair whose
        ;; source and key die together. Only actual leased descriptors enter.
        ;; POSITION over the native bit-vector selects dead bits directly;
        ;; no callback visits a live granule or an object/start descriptor.
        (loop for node = (position 0 retained :end n) then (position 0 retained :start (1+ node) :end n)
              while node do
                (loop for code = (aref (%nc-heads owner) (+ (1+ n) node))
                      then (%nc-link owner 4 (1- code)) while (plusp code) do
                        (%nc-prepare-row owner (1- code) t)))
        (loop for node = (position 0 retained :end n) then (position 0 retained :start (1+ node) :end n)
              while node do
                (loop for code = (aref (%nc-heads owner) node)
                      then (%nc-link owner 1 (1- code)) while (plusp code)
                      for row = (1- code) do
                        (unless (= 1 (sbit (%nc-work owner) (+ (%ni-capacity owner) row)))
                          (%nc-resolve owner row :verify) (%nc-prepare-row owner row nil))))
        ;; Cleared immediate keys have no granule. Only their indexed actual
        ;; descriptors are visited; the source descriptor namespace is not.
        (loop for code = (aref (%nc-heads owner) n) then (%nc-link owner 1 (1- code))
              while (plusp code) for row = (1- code) do
                (unless (= 1 (sbit (%nc-work owner) (+ (%ni-capacity owner) row)))
                  (%nc-resolve owner row :verify) (%nc-prepare-row owner row nil)))
        (setf (%nc-phase owner) :ready complete t) (values :ready nil))
      (unless complete (setf (%nc-phase owner) :failed)))))
(defun %nc-clear-prepared (owner)
  (loop for code = (%nc-prepared owner) then next while (plusp code)
        for row = (1- code) for next = (%nc-link owner 7 row) do
          (setf (%nc-link owner 7 row) 0 (sbit (%nc-work owner) row) 0
                (sbit (%nc-work owner) (+ (%ni-capacity owner) row)) 0))
  (setf (%nc-prepared owner) 0 (%nc-cycle owner) nil (%nc-phase owner) :idle) (values))
(defmethod cancel-nursery-conditionals ((owner nursery-conditional-directory) cycle)
  (unless (and (eq (%nc-cycle owner) cycle) (eq (%nc-phase owner) :ready)) (%nc-fail owner))
  (%nc-clear-prepared owner))
(defmethod %cancel-plan-preflight :after ((plan sequential-runtime-plan) cycle)
  (let ((owner (%plan-nursery-conditional-owner plan)))
    (when (and owner (eq (%nc-cycle owner) cycle) (eq (%nc-phase owner) :ready))
      (multiple-value-call #'%nc-zero-receipt (cancel-nursery-conditionals owner cycle)))) (values))
(defun %nc-zero-receipt (&rest values)
  (declare (dynamic-extent values))
  (when values (%runtime-reject :fatal-invariant)) (values))

(defun %nc-drop-row (owner row)
  ;; Retain the full original row until the qualified release acknowledges.
  (multiple-value-call #'%nursery-incoming-release-values
    (release-reference-location-handle (%ni-model owner) (%ni-cell owner 5 row)))
  (let* ((bucket (%ni-bucket owner (%ni-cell owner 0 row) (%ni-cell owner 1 row)
                            (%ni-cell owner 2 row) (%ni-cell owner 4 row)))
         (previous nil) (found nil))
    (loop for candidate = (aref (%ni-buckets owner) bucket) then (%ni-cell owner 6 candidate)
          while candidate repeat (%ni-probe-bound owner) do
            (when (= row candidate)
              (if previous (setf (%ni-cell owner 6 previous) (%ni-cell owner 6 row))
                  (setf (aref (%ni-buckets owner) bucket) (%ni-cell owner 6 row)))
              (setf found t) (return))
            (setf previous candidate))
    (unless found (%nc-fail owner)))
  (%nc-index-remove owner row nil) (%nc-index-remove owner row t)
  (dotimes (bank 6) (setf (%ni-cell owner bank row) nil))
  (dotimes (bank 7) (setf (%nc-value owner bank row) nil))
  (setf (sbit (%nc-known owner) row) 0 (%ni-cell owner 6 row) (%ni-free owner)
        (%ni-free owner) row (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row)) 0
        (sbit (%nc-work owner) (+ (* 3 (%ni-capacity owner)) row)) 0)
  (decf (%ni-count owner)) (values))
(defmethod commit-nursery-conditionals ((owner nursery-conditional-directory) cycle)
  (unless (and (eq (%nc-cycle owner) cycle) (eq (%nc-phase owner) :ready)) (%nc-fail owner))
  (setf (%nc-phase owner) :committing)
  (let ((complete nil))
    (unwind-protect
      (progn
        (loop for code = (%nc-prepared owner) then (%nc-link owner 7 (1- code))
              while (plusp code) for row = (1- code) do
                (if (= 1 (sbit (%nc-work owner) (+ (%ni-capacity owner) row)))
                    (%nc-drop-row owner row)
                    (progn (%nc-resolve owner row :commit)
                           (when (eq (%ni-cell owner 2 row) :ephemeron)
                             (setf (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row)) 0))
                           (%nc-record-pair owner row
                             (if (%nc-value owner 0 row) (%nc-value owner 1 row) (%nc-value owner 3 row))
                             (%nc-value owner 2 row)))))
        (%nc-clear-prepared owner) (setf complete t) (values))
      (unless complete (setf (%nc-phase owner) :failed)))))

(defun %nc-nonclearing-keys-retained-p (owner cycle)
  ;; OVC may move a retained key (the ordinary incoming repair owns that), but
  ;; must not reuse a dead key's address while policy keeps raw key bits.
  ;; This protected precise preflight is outside no-scan MGC.
  (loop for row below (%ni-capacity owner) always
    (or (not (eq (%ni-cell owner 2 row) :ephemeron)) (%nc-value owner 0 row)
        (not (nth-value 1 (%reference-status cycle
                           (nth-value 0 (%ni-source owner (%ni-cell owner 0 row))))))
        (zerop (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row)))
        (multiple-value-bind (status live space start)
            (%reference-status cycle (%nc-value owner 3 row))
          (declare (ignore space start))
          (or (member status '(:immediate :out-of-scope))
              (and live
                   (or (not (reference-encoding-equal-p (%ni-model owner) (%nc-value owner 4 row) (%nc-value owner 2 row)))
                       (reference-encoding-equal-p (%ni-model owner) (%nc-value owner 3 row)
                         (%plan-conditional-corrected-reference (%cycle-plan cycle) cycle
                           (%nc-value owner 3 row) (%nc-value owner 3 row))))))))))
(defmethod prepare-movement-participant ((owner nursery-conditional-directory) cycle)
  (cond ((and (eq (%nc-cycle owner) cycle) (eq (%nc-phase owner) :ready)) (values :ready nil))
        ((and (eq (%plan-nursery-conditional-owner (%cycle-plan cycle)) owner)
              (eq (%cycle-algorithm cycle) :mgc)) (%nc-fail owner))
        ((not (%nc-nonclearing-keys-retained-p owner cycle))
         (values :failed :ephemeron-key-retention-required))
        (t (call-next-method))))
(defmethod cancel-movement-participant ((owner nursery-conditional-directory) cycle)
  (if (and (eq (%nc-cycle owner) cycle) (eq (%nc-phase owner) :ready))
      (cancel-nursery-conditionals owner cycle)
      (call-next-method)))
(defmethod finish-movement-participant ((owner nursery-conditional-directory) cycle)
  (cond ((and (eq (%nc-cycle owner) cycle) (eq (%nc-phase owner) :ready))
         (commit-nursery-conditionals owner cycle))
        ((and (eq (%plan-nursery-conditional-owner (%cycle-plan cycle)) owner)
              (eq (%cycle-algorithm cycle) :mgc)) (%nc-fail owner))
        (t (call-next-method))))

(defun %nc-rebuild-borrowed (owner location)
  (let* ((row (1- (%nc-row owner))) (model (%ni-model owner)))
    (multiple-value-bind (actual strength) (%nc-location-row owner location)
      (unless (eql row actual) (%nc-fail owner))
      (cond ((eq (%nc-part owner) :rebuild-key)
             (unless (eq strength :ephemeron-key) (%nc-fail owner))
             (setf (%nc-value owner 5 row) (load-reference model location)))
            ((eq strength :weak)
             (%nc-record-pair owner row nil (load-reference model location)))
            ((eq strength :ephemeron-key)
             (unless (eq :present (multiple-value-call #'%nc-single-receipt
                                   (call-with-ephemeron-companion model location owner))) (%nc-fail owner)))
            ((eq strength :ephemeron-value)
             (let* ((value (load-reference model location))
                    (active (not (reference-encoding-equal-p model value (%nc-value owner 2 row))))
                    (read-key (or active (and (null (%nc-value owner 0 row))
                      (= 1 (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row)))))))
               (setf (%nc-value owner 5 row) nil)
               (when read-key
                 (setf (%nc-part owner) :rebuild-key)
                 (unwind-protect
                   (unless (eq :present (multiple-value-call #'%nc-single-receipt
                                         (call-with-ephemeron-companion model location owner))) (%nc-fail owner))
                   (setf (%nc-part owner) :rebuild)))
               (setf (sbit (%nc-work owner) (+ (* 2 (%ni-capacity owner)) row)) (if read-key 1 0))
               (%nc-record-pair owner row (%nc-value owner 5 row) value)
               (setf (%nc-value owner 5 row) nil)))
            (t (%nc-fail owner))))) (values))
(defmethod rebuild-nursery-metadata :after ((space claimore-nursery-space) cycle incoming)
  (let ((owner (%plan-nursery-conditional-owner (%cycle-plan cycle))))
    (when owner
      (unless (and (eq owner incoming) (eq (%ni-space owner) space)
                   (eq (%nc-phase owner) :idle) (eq (%ni-phase owner) :idle)) (%nc-fail owner))
      ;; Only protected OVC reconstructs facts/coordinates and deletes sticky
      ;; conditional edges. MGC never reaches this capacity-wide rebuild.
      (setf (%nc-phase owner) :rebuilding)
      (let ((complete nil))
        (unwind-protect
          (progn
            (fill (%nc-heads owner) 0 :end (1+ (* 2 (%nc-nodes owner))))
            (fill (%nc-links owner) 0 :end (* 8 (%ni-capacity owner)))
            (fill (%nc-pins owner) 0 :end (%nc-nodes owner))
            (dotimes (row (%ni-capacity owner))
              (if (and (%ni-cell owner 0 row) (member (%ni-cell owner 2 row) '(:weak :ephemeron)))
                  (%nc-resolve owner row :rebuild)
                  (progn (setf (sbit (%nc-known owner) row) 0)
                         (dotimes (bank 7) (setf (%nc-value owner bank row) nil)))))
            (setf complete t))
          (unless complete (setf (%nc-phase owner) :failed))))
      (setf (%nc-phase owner) :idle)
      (multiple-value-call #'%nc-zero-receipt
        (rebuild-nursery-finalizer-pins (%plan-registry (%cycle-plan cycle)) cycle)))) (values))

(defmethod drain-component ((owner nursery-conditional-directory) configuration)
  (if (and (eq (%nc-phase owner) :idle) (zerop (%nc-journal owner)) (zerop (%nc-prepared owner)))
      (call-next-method)
      (values :retained :conditional-locations-still-owned)))
(defmethod deactivate-component :before ((owner nursery-conditional-directory) construction)
  (declare (ignore construction))
  (unless (and (eq (%nc-phase owner) :idle) (zerop (%nc-journal owner)) (zerop (%nc-prepared owner)))
    (%nc-fail owner)))
(defmethod deactivate-component :after ((owner nursery-conditional-directory) construction)
  (declare (ignore construction))
  (setf (%nc-heads owner) nil (%nc-links owner) nil (%nc-data owner) nil
        (%nc-known owner) nil (%nc-pins owner) nil (%nc-work owner) nil) (values))
