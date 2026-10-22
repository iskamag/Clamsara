(in-package #:clamsara.threst-hosted)

(export '(allocation-domain allocation-context make-hosted-allocation-context
          allocation-roots allocate-hosted-pair allocate-hosted-node
          mutator-allocator allocation-refill-actions))

;;; The caller bank belongs to this host interval, not to Threst's actor
;;; coverage. One cold context is admitted per exclusively driven domain.
(defclass allocation-domain (hosted-domain)
  ((allocation-context :initform nil)))
(defclass allocation-context ()
  ((family :initarg :family)
   (roots :initarg :roots :reader allocation-roots)
   (actions :initarg :actions)
   (inputs :initform nil)))

(defgeneric mutator-allocator (family)
  (:documentation "Current ordinary allocation route. This pure query must not
allocate, collect or drive events; it is repeated after every collection."))
(defmethod mutator-allocator ((family cheney)) (cheney-source family))
(defmethod mutator-allocator ((family mark-sweep)) (sweep-allocator family))
(defmethod mutator-allocator ((family copying-generation)) (generation-eden family))

(defgeneric allocation-refill-actions (family)
  (:documentation "Cold, finite order of existing family operations. Return
(:NORMAL) or (:NORMAL :MAJOR); no request object or runtime recovery policy."))
(defmethod allocation-refill-actions ((family collector)) '(:normal))
(defmethod allocation-refill-actions ((family sticky-mark-sweep)) '(:normal :major))

(defun make-hosted-allocation-context (family caller-roots)
  "Bind a persistent caller root bank to one serialized allocation domain.
CALLER-ROOTS must be a SIMPLE-VECTOR. Use ROOT-VALUES of ALLOCATION-ROOTS as
the canonical bank. Construction inputs are separate mutable caller vectors,
borrowed for the whole call and repaired in place. This is a cold factory."
  (let* ((domain (collector-domain family))
         (allocator (mutator-allocator family))
         (model (allocator-model allocator))
         (actions (allocation-refill-actions family)))
    (unless (and (typep domain 'allocation-domain)
                 (eq (hosted-state domain) :idle) (null (domain-owner domain))
                 (null (slot-value domain 'allocation-context))
                 (member (collector-phase family) '(:idle :complete))
                 (typep caller-roots 'simple-vector)
                 (eq domain (allocator-domain allocator))
                 (eq model (collector-model family))
                 (or (typep model 'clamsara.word-memory:pair-memory)
                     (typep model 'clamsara.word-memory:headered-memory))
                 (or (equal actions '(:normal)) (equal actions '(:normal :major))))
      (error "Invalid hosted allocation binding"))
    (validate-binding family)
    (let ((context (make-instance 'allocation-context :family family
                                 :roots (make-vector-roots domain caller-roots)
                                 :actions (coerce actions 'simple-vector))))
      (setf (slot-value domain 'allocation-context) context)
      context)))

(defmethod map-root-references ((domain allocation-domain) visitor)
  ;; The primary authenticates/accesses the actual borrowed actor selection.
  (call-next-method)
  (let ((context (slot-value domain 'allocation-context)))
    (when context
      (let* ((roots (allocation-roots context))
             (inputs (slot-value context 'inputs)))
        (map-root-references roots visitor)
        ;; Simple vectors have no displaced-storage alias. An identical bank
        ;; is already covered; never enumerate that same location twice.
        (when (and inputs (not (eq inputs (root-values roots))))
          (dotimes (index (length inputs))
            (visit-reference visitor context index)))))))

(defmethod load-reference ((context allocation-context) location)
  (borrowed-coverage (collector-domain (slot-value context 'family)))
  (aref (slot-value context 'inputs) location))
(defmethod store-reference ((context allocation-context) location value)
  (borrowed-coverage (collector-domain (slot-value context 'family)))
  (setf (aref (slot-value context 'inputs) location) value))

(defun attempt-hosted-allocation (context inputs payload pairp)
  ;; Query under :FORMATTING, with OWNER=NIL, and call the original formatter.
  ;; Both successful and failed attempts use the family's CURRENT route.
  (let ((allocator (mutator-allocator (slot-value context 'family))))
    (if pairp
        (clamsara.word-memory:allocate-pair allocator (aref inputs 0) (aref inputs 1))
        (clamsara.word-memory:allocate-node allocator inputs payload))))

(defun node-allocation-bytes (references payload)
  ;; Establish fixnum arithmetic before computing the physical extent.
  (let ((references-count (length references)) (payload-count (length payload)))
    (when (<= references-count (- (floor most-positive-fixnum 8) 2 payload-count))
      (* 8 (+ 2 references-count payload-count)))))

(defun run-hosted-allocation (context output-index inputs payload pairp)
  (let* ((family (slot-value context 'family))
         (domain (collector-domain family))
         (roots (allocation-roots context))
         (bank (root-values roots))
         (model (collector-model family)))
    ;; Invalid input/reentry does not quarantine an enclosing operation.
    (unless (and (eq context (slot-value domain 'allocation-context))
                 (eq (hosted-state domain) :idle) (null (domain-owner domain))
                 (null (slot-value context 'inputs))
                 (member (collector-phase family) '(:idle :complete))
                 (typep output-index 'fixnum) (<= 0 output-index) (< output-index (length bank))
                 (typep inputs 'simple-vector)
                 (if pairp
                     (and (= (length inputs) 2) (typep model 'clamsara.word-memory:pair-memory))
                     (and (typep model 'clamsara.word-memory:headered-memory)
                          (typep payload 'simple-vector)
                          ;; Empty payload has no cell whose semantics could
                          ;; be changed by an aliasing root repair.
                          (or (zerop (length payload))
                              (and (not (eq payload inputs)) (not (eq payload bank)))))))
      (error "Invalid or reentrant hosted allocation"))
    (let ((complete nil))
      (setf (slot-value domain 'state) :formatting)
      (unwind-protect
           (progn
             (let* ((bytes (if pairp 16 (node-allocation-bytes inputs payload)))
                    (valid (and bytes (allocation-request-valid-p (mutator-allocator family) bytes))))
               (cond ((null valid)
                      ;; A normal geometry refusal precedes any reservation.
                      (setf (slot-value domain 'state) :idle complete t)
                      (error "Invalid hosted allocation request geometry"))
                     ((not (eq valid t))
                      (error "Unknown allocation request geometry receipt"))))
             (multiple-value-bind (reference present)
                 (attempt-hosted-allocation context inputs payload pairp)
               (unless present
                 ;; RESERVE's clean miss precedes all reservation publication.
                 (setf (slot-value context 'inputs) inputs)
                 (loop for action across (slot-value context 'actions)
                       do (setf (slot-value domain 'state) :idle)
                          (collect-hosted family :major (eq action :major))
                          ;; Fence providers before querying or formatting again.
                          (setf (slot-value domain 'state) :formatting)
                          (multiple-value-setq (reference present)
                            (attempt-hosted-allocation context inputs payload pairp))
                       when present do (return)))
               (when present
                 ;; Publication itself is an entire public store CEM. If it
                 ;; writes and then exits, retain custody and quarantine.
                 (store-reference roots output-index reference)
                 (unless (eql (aref bank output-index) reference)
                   (error "Hosted allocation lacks established root publication")))
               (setf (slot-value context 'inputs) nil
                     (slot-value domain 'state) :idle
                     complete t)
               (values reference present)))
        (unless complete
          (setf (slot-value context 'inputs) inputs)
          (quarantine domain))))))

(defun allocate-hosted-pair (context output-index references)
  "Allocate from two mutable root cells and publish into an admitted bank cell.
REFERENCES is a SIMPLE-VECTOR of length two. Moving refill repairs it in place,
including on OOM; reload caller live references from their actual roots."
  (run-hosted-allocation context output-index references nil t))

(defun allocate-hosted-node (context output-index references &optional (payload #()))
  "Allocate a node and publish into the caller root bank before returning.
REFERENCES is a mutable SIMPLE-VECTOR, repaired in place on moving refill.
PAYLOAD is a separate stable SIMPLE-VECTOR of nonreference words. NIL,NIL is
bounded OOM; unknown/error/nonlocal exits quarantine with no rollback."
  (run-hosted-allocation context output-index references payload nil))
