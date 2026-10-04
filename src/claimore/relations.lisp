;;;; Nursery-owned facts. No mature matrix, publication directory or checkpoint mark.
(in-package #:clamsara)

(defclass nursery-relations (component)
  ((space :initform nil :accessor %nr-space)
   (extent :initarg :extent :reader %nr-extent)
   (granule :initarg :granule :reader %nr-granule)
   (nodes :initarg :nodes :reader %nr-nodes)
   (quantum :initarg :quantum :reader %nr-quantum)
   ;; Seven separately acquired simple bit planes: relation, dirty, unknown,
   ;; root scratch, conservative external-strong pins, active and next scratch.
   (ids :initform (map 'vector (lambda (i) (declare (ignore i)) (gensym "NURSERY-"))
                      (make-array 9)) :reader %nr-ids)
   (planes :initform (make-array 7 :initial-element nil) :reader %nr-planes)
   ;; Four N-entry banks: union parents/ranks, occupied-object counts and
   ;; not-yet-scanned initialization counts. No per-object heap records.
   (indices :initform nil :accessor %nr-indices)
   (representatives :initform nil :accessor %nr-representatives)
   (visitor :initform nil :accessor %nr-visitor)
   (scan-row :initform -1 :accessor %nr-scan-row)
   (rule :initform nil :accessor %nr-rule)
   (rules :initform nil :accessor %nr-rules)))
(defclass nursery-relation-rule ()
  ((facts :initarg :facts :reader %nr-rule-facts)
   (refusal :initform (make-condition 'runtime-rejection :reason :invalid-reference-value)
            :reader %nr-refusal)))
(defclass claimore-nursery-space (marksweep-space)
  ((relations :initarg :relations :reader %nursery-relations)))

(defun make-nursery-relations (&key extent granule-size packing-quantum)
  (%check-space-extent extent packing-quantum)
  (unless (and (typep extent 'fixnum) (typep granule-size 'fixnum)
               (plusp granule-size))
    (%runtime-reject :invalid-nursery-granules))
  (let ((n (ceiling extent granule-size)))
    (unless (and (<= n (floor most-positive-fixnum n))
                 (<= n (floor (- most-positive-fixnum 16) 32)))
      (%runtime-reject :arithmetic-overflow))
    (let ((facts (make-instance 'nursery-relations :extent extent :nodes n :granule granule-size
                                :quantum packing-quantum)))
      (setf (%nr-rule facts) (make-instance 'nursery-relation-rule :facts facts)
            (%nr-rules facts) (list (%nr-rule facts))) facts)))

(defun make-claimore-nursery-space (&key name object-start-map marks extent
                                    packing-quantum descriptor-capacity relations)
  "Bind nursery facts to a nonmoving coarse-reclamation substrate.
This space is not a Claimore plan: precise OVC, local publication and collector
admission still require their actual bindings. Using an ordinary MarkSweep plan
retains its precise liveness; these facts do not relabel that collector as MGC."
  (%check-space-extent extent packing-quantum)
  (unless (and (typep relations 'nursery-relations) (null (%nr-space relations))
               (= extent (%nr-extent relations))
               (= packing-quantum (%nr-quantum relations))
               (typep descriptor-capacity '(integer 1 *)))
    (%runtime-reject :invalid-nursery-relations))
  (let ((space (make-instance 'claimore-nursery-space :name name
                 :object-start-map object-start-map :marks marks :extent extent
                 :packing-quantum packing-quantum :descriptor-capacity descriptor-capacity
                 :relations relations)))
    (setf (%nr-space relations) space) space))

(defmethod component-dependencies ((space claimore-nursery-space))
  (append (call-next-method) (list (%nursery-relations space))))
(defmethod component-barrier-contributions ((facts nursery-relations)) (%nr-rules facts))
(defmethod map-construction-auxiliary-storage ((facts nursery-relations) function)
  (call-next-method)
  (funcall function (%nr-ids facts)) (funcall function (%nr-planes facts))
  (%map-construction-cons-storage (%nr-rules facts) function)
  (funcall function (%nr-rule facts)) (funcall function (%nr-refusal (%nr-rule facts)))
  (when (%nr-visitor facts) (funcall function (%nr-visitor facts))) (values))

(defmethod component-resources ((facts nursery-relations))
  (let ((n (%nr-nodes facts)) (ids (%nr-ids facts)))
    (append
     (loop for i below 7 for entries = (if (zerop i) (* n n) n) collect
       (make-resource-contribution facts (aref ids i) :packed-bit-vector
         :minimum-physical-bytes (+ 16 (ceiling entries 8)) :logical-entry-bound entries
         :auxiliary-bytes 0 :allocation-context :construction-only
         :exhaustion-action :reject-before-publication))
     (loop for i from 7 below 9 for entries = (if (= i 7) (* 4 n) n) collect
       (make-resource-contribution facts (aref ids i) :runtime-index-vector
         :minimum-physical-bytes (+ 16 (* 8 entries)) :logical-entry-bound entries
         :auxiliary-bytes 0 :allocation-context :construction-only
         :exhaustion-action :reject-before-publication)))))

(defmethod initialize-component ((facts nursery-relations) construction)
  (let ((n (%nr-nodes facts)) (ids (%nr-ids facts)))
    (dotimes (i 9)
      (let ((expected (cond ((zerop i) (* n n)) ((= i 7) (* 4 n)) (t n))))
        (multiple-value-bind (handle present physical entries auxiliary)
            (construction-resource construction (aref ids i))
          (declare (ignore auxiliary))
          (unless (and present (typep handle (if (< i 7) 'simple-bit-vector 'simple-vector))
                       (>= entries expected) (>= (length handle) expected)
                       (>= physical (+ 16 (if (< i 7) (ceiling expected 8) (* 8 expected)))))
            (%runtime-reject :resource-capacity-mismatch))
          (fill handle 0 :end expected)
          (cond ((< i 7) (setf (aref (%nr-planes facts) i) handle))
                ((= i 7) (setf (%nr-indices facts) handle))
                (t (setf (%nr-representatives facts) handle))))))
    (dotimes (i n) (setf (aref (%nr-indices facts) i) i (aref (%nr-representatives facts) i) i))
    (setf (%nr-visitor facts)
          (lambda (identity location)
            (declare (ignore identity))
            (%nr-record-edge facts (%nr-scan-row facts)
                             (load-reference (%space-model (%nr-space facts)) location)))))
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

(defmethod %prepare-allocation-metadata ((space claimore-nursery-space) context address charged)
  (declare (ignore context))
  (let* ((facts (%nursery-relations space)) (n (%nr-nodes facts)) (indices (%nr-indices facts)))
    (multiple-value-bind (first end) (%nr-span facts address charged)
      (loop for row from first below end do
        (incf (aref indices (+ (* 2 n) row))) (%nr-join indices n first row))
      (incf (aref indices (+ (* 3 n) first)))
      (setf (sbit (aref (%nr-planes facts) 2) first) 1))) (values))
(defmethod %finish-allocation-metadata ((space claimore-nursery-space) context reference)
  (declare (ignore context))
  (let* ((facts (%nursery-relations space)) (n (%nr-nodes facts))
         (row (%nr-node facts (reference-address (%space-model space) reference)))
         (pending (+ (* 3 n) row)))
    (unless (plusp (aref (%nr-indices facts) pending)) (%runtime-reject :fatal-invariant))
    (setf (%nr-scan-row facts) row)
    (unwind-protect (map-reference-locations (%space-model space) reference (%nr-visitor facts))
      (setf (%nr-scan-row facts) -1))
    (when (zerop (decf (aref (%nr-indices facts) pending)))
      (setf (sbit (aref (%nr-planes facts) 2) row) 0))) (values))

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

(defmethod finish-space :before ((space claimore-nursery-space) cycle)
  ;; Deaths are frozen in the closed commit. Sizes remain available before the
  ;; primary clears authoritative starts/retires the actual representations.
  (let* ((facts (%nursery-relations space)) (n (%nr-nodes facts)) (indices (%nr-indices facts)))
    (dotimes (i (%cycle-death-count cycle))
      (when (eq space (aref (%cycle-death-spaces cycle) i))
        (let* ((start (aref (%cycle-death-starts cycle) i))
               (address (reference-address (%space-model space) start))
               (charged (%align-up (object-size (%space-model space) start) (%nr-quantum facts))))
          (multiple-value-bind (first end) (%nr-span facts address charged)
            (loop for row from first below end do
              (unless (plusp (aref indices (+ (* 2 n) row))) (%runtime-reject :fatal-invariant))
              (when (zerop (decf (aref indices (+ (* 2 n) row))))
                (fill (aref (%nr-planes facts) 0) 0 :start (* row n) :end (* (1+ row) n))
                (setf (sbit (aref (%nr-planes facts) 1) row) 0)))))))) (values))

(defun %query-nursery-relations (facts root-pins pass-limit &key (observed-external-p t))
  "Query real nursery facts into reused scratch under caller-owned exclusion.
ROOT-PINS must cover the selected protected root/conditional/finalizer view;
this helper cannot establish that coverage or admit reclamation. External
strong pins and stale rows/unions remain conservative until complete deletion
reconciliation. Only a binding with complete protected exact incoming coverage
may omit observed external pins. This does not erase their stored facts.
Result scratch cannot survive another query or facts mutation."
  (let* ((n (%nr-nodes facts)) (planes (%nr-planes facts)) (indices (%nr-indices facts)))
    (unless (and (typep root-pins 'simple-bit-vector) (>= (length root-pins) n)
                 (typep pass-limit 'fixnum) (<= 0 pass-limit (floor most-positive-fixnum (* n n))))
      (return-from %query-nursery-relations (values nil 0 nil 0 :invalid-query)))
    (when (find root-pins planes :test #'eq)
      (return-from %query-nursery-relations (values nil 0 nil 0 :scratch-alias)))
    (dotimes (row n)
      (setf (sbit (aref planes 3) row)
            (logior (sbit root-pins row) (if observed-external-p (sbit (aref planes 4) row) 0))
            (aref (%nr-representatives facts) row) (%nr-find indices row)))
    (%peel-retained-granules (aref planes 0) (aref planes 3) (%nr-representatives facts)
                           (aref planes 2) (aref planes 5) (aref planes 6) pass-limit n)))
