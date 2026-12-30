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

(defgeneric %allocation-domain-p (domain))
(defmethod %allocation-domain-p (domain) (declare (ignore domain)) nil)
(defmethod %allocation-domain-p ((domain allocation-domain)) t)

(defgeneric %hosted-model-supported-p (model))
(defmethod %hosted-model-supported-p (model) (declare (ignore model)) nil)
(defmethod %hosted-model-supported-p ((model clamsara.word-memory:pair-memory)) t)
(defmethod %hosted-model-supported-p ((model clamsara.word-memory:headered-memory)) t)

(defgeneric %hosted-pair-inputs-valid-p (model inputs))
(defmethod %hosted-pair-inputs-valid-p (model inputs) (declare (ignore model inputs)) nil)
(defmethod %hosted-pair-inputs-valid-p ((model clamsara.word-memory:pair-memory) inputs)
  (= (length inputs) 2))

(defgeneric %hosted-node-inputs-valid-p (model inputs payload bank))
(defmethod %hosted-node-inputs-valid-p (model inputs payload bank)
  (declare (ignore model inputs payload bank)) nil)
(defmethod %hosted-node-inputs-valid-p ((model clamsara.word-memory:headered-memory) inputs payload bank)
  (and (typep payload 'simple-vector)
       (or (zerop (length payload))
           (and (not (eq payload inputs)) (not (eq payload bank))))))

(defgeneric %hosted-allocation-bytes (model inputs payload))
(defmethod %hosted-allocation-bytes ((model clamsara.word-memory:pair-memory) inputs payload)
  (declare (ignore model inputs payload)) 16)
(defmethod %hosted-allocation-bytes ((model clamsara.word-memory:headered-memory) inputs payload)
  (declare (ignore model))
  (node-allocation-bytes inputs payload))

(defgeneric %hosted-allocate-object (model allocator inputs payload))
(defmethod %hosted-allocate-object ((model clamsara.word-memory:pair-memory) allocator inputs payload)
  (declare (ignore model payload))
  (clamsara.word-memory:allocate-pair allocator (aref inputs 0) (aref inputs 1)))
(defmethod %hosted-allocate-object ((model clamsara.word-memory:headered-memory) allocator inputs payload)
  (declare (ignore model))
  (clamsara.word-memory:allocate-node allocator inputs payload))

(defun make-hosted-allocation-context (family caller-roots)
  "Bind a persistent caller root bank to one serialized allocation domain.
CALLER-ROOTS must be a SIMPLE-VECTOR. Use ROOT-VALUES of ALLOCATION-ROOTS as
the canonical bank. Construction inputs are separate mutable caller vectors,
borrowed for the whole call and repaired in place. This is a cold factory."
  (let* ((domain (collector-domain family))
         (allocator (mutator-allocator family))
         (model (allocator-model allocator))
         (actions (allocation-refill-actions family)))
    (unless (and (%allocation-domain-p domain)
                 (eq (hosted-state domain) :idle) (null (domain-owner domain))
                 (null (slot-value domain 'allocation-context))
                 (member (collector-phase family) '(:idle :complete))
                 (typep caller-roots 'simple-vector)
                 (eq domain (allocator-domain allocator))
                 (eq model (collector-model family))
                 (%hosted-model-supported-p model)
                 (or (equal actions '(:normal)) (equal actions '(:normal :major))))
      (error "Invalid hosted allocation binding"))
    (validate-binding family)
    (let ((context (make-instance 'allocation-context :family family
                                 :roots (make-vector-roots domain caller-roots)
                                 :actions (coerce actions 'simple-vector))))
      (setf (slot-value domain 'allocation-context) context)
      context)))

(defmethod map-root-references ((domain allocation-domain) fn)
  ;; The primary authenticates/accesses the actual borrowed actor selection.
  (call-next-method)
  (let ((context (slot-value domain 'allocation-context)))
    (when context
      (let* ((roots (allocation-roots context))
             (inputs (slot-value context 'inputs)))
        (map-root-references roots fn)
        ;; Simple vectors have no displaced-storage alias. An identical bank
        ;; is already covered; never enumerate that same location twice.
        (when (and inputs (not (eq inputs (root-values roots))))
          (dotimes (index (length inputs))
            (funcall fn context index)))))))

(defmethod load-reference ((context allocation-context) location)
  (borrowed-coverage (collector-domain (slot-value context 'family)))
  (aref (slot-value context 'inputs) location))
(defmethod store-reference ((context allocation-context) location value)
  (borrowed-coverage (collector-domain (slot-value context 'family)))
  (setf (aref (slot-value context 'inputs) location) value))

(defun attempt-hosted-allocation (context inputs payload)
  ;; Query under :FORMATTING, with OWNER=NIL, and call the original formatter.
  ;; Both successful and failed attempts use the family's CURRENT route.
  (let* ((family (slot-value context 'family))
         (allocator (mutator-allocator family)))
    (%hosted-allocate-object (collector-model family) allocator inputs payload)))

(defun node-allocation-bytes (references payload)
  ;; Establish fixnum arithmetic before computing the physical extent.
  (let ((references-count (length references)) (payload-count (length payload)))
    (when (<= references-count (- (floor most-positive-fixnum 8) 2 payload-count))
      (* 8 (+ 2 references-count payload-count)))))

(defun run-hosted-allocation (context output-index inputs payload inputs-valid-p)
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
                 inputs-valid-p)
      (error "Invalid or reentrant hosted allocation"))
    (let ((complete nil))
      (setf (slot-value domain 'state) :formatting)
      (unwind-protect
           (progn
             (let* ((bytes (%hosted-allocation-bytes model inputs payload))
                    (valid (and bytes (allocation-request-valid-p (mutator-allocator family) bytes))))
               (cond ((null valid)
                      ;; A normal geometry refusal precedes any reservation.
                      (setf (slot-value domain 'state) :idle complete t)
                      (error "Invalid hosted allocation request geometry"))
                     ((not (eq valid t))
                      (error "Unknown allocation request geometry receipt"))))
             (multiple-value-bind (reference present)
                 (attempt-hosted-allocation context inputs payload)
               (unless present
                 ;; RESERVE's clean miss precedes all reservation publication.
                 (setf (slot-value context 'inputs) inputs)
                 (loop for action across (slot-value context 'actions)
                       do (setf (slot-value domain 'state) :idle)
                          (collect-hosted family :major (eq action :major))
                          ;; Fence providers before querying or formatting again.
                          (setf (slot-value domain 'state) :formatting)
                          (multiple-value-setq (reference present)
                            (attempt-hosted-allocation context inputs payload))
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
  (let ((model (collector-model (slot-value context 'family))))
    (run-hosted-allocation context output-index references nil
                           (and (typep references 'simple-vector)
                                (%hosted-pair-inputs-valid-p model references)))))

(defun allocate-hosted-node (context output-index references &optional (payload #()))
  "Allocate a node and publish into the caller root bank before returning.
REFERENCES is a mutable SIMPLE-VECTOR, repaired in place on moving refill.
PAYLOAD is a separate stable SIMPLE-VECTOR of nonreference words. NIL,NIL is
bounded OOM; unknown/error/nonlocal exits quarantine with no rollback."
  (let ((model (collector-model (slot-value context 'family)))
        (bank (root-values (allocation-roots context))))
    (run-hosted-allocation context output-index references payload
                           (%hosted-node-inputs-valid-p model references payload bank))))
