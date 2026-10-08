;;;; Authoritative start populations and revocation without heap traversal.
(in-package #:clamsara)

(defmethod count-object-starts ((map object-start-map) start end)
  (declare (ignore start end))
  (error 'metadata-operation-error :metadata map :fact :bulk-start-count-unsupported))
(defmethod revoke-object-starts ((map object-start-map) start end)
  (declare (ignore start end))
  (error 'metadata-operation-error :metadata map :fact :bulk-start-revocation-unsupported))

(defun %start-range-indices (map start end)
  (%ensure-initialized map)
  (multiple-value-bind (checked-start checked-end cells)
      (%check-range-boundaries map start end)
    (declare (ignore checked-end))
    (let ((first (if (= checked-start (storage-limit map))
                     (storage-capacity map)
                     (%storage-cell-index map checked-start))))
      (values first (+ first cells) cells))))

(defgeneric %count-start-backing (map first end))
(defmethod %count-start-backing ((map object-start-marks) first end)
  ;; COUNT owns the exact bit interval, including unaligned word tails. This
  ;; profile delegates the word implementation to the native sequence backend.
  (count 1 (the simple-bit-vector (storage-vector map)) :start first :end end))
(defmethod %count-start-backing ((map scalar-object-start-marks) first end)
  ;; Independent scalar comparison profile. Validate every logical bit before
  ;; mutation; malformed carried backing must not disappear as an absent start.
  (let ((vector (storage-vector map)) (population 0))
    (loop for index from first below end for value = (aref vector index) do
      (cond ((eql value 1) (incf population))
            ((not (eql value 0))
             (error 'metadata-operation-error :metadata map
                    :fact :object-start-not-bit))))
    population))

(defun %count-start-range (map start end)
  (multiple-value-bind (first limit cells) (%start-range-indices map start end)
    (declare (ignore cells))
    (%begin-traversal map)
    (unwind-protect (%count-start-backing map first limit)
      (%end-traversal map))))

(defmethod count-object-starts ((map object-start-marks) start end)
  (%count-start-range map start end))
(defmethod count-object-starts ((map scalar-object-start-marks) start end)
  (%count-start-range map start end))

(defun %revoke-start-range (map start end)
  (%ensure-writable map)
  (multiple-value-bind (first limit cells) (%start-range-indices map start end)
    (%check-mutation-capacity map cells)
    (%begin-traversal map)
    (unwind-protect
         (let ((population (%count-start-backing map first limit))
               (backing (storage-vector map)) (generation (metadata-generation map)))
           ;; The complete logical range/count is admitted before any store. Match
           ;; the existing scalar reset stamp exactly, including already empty bits.
           (fill backing 0 :start first :end limit)
           (setf (slot-value map 'generation) (+ generation cells))
           population)
      (%end-traversal map))))

(defmethod revoke-object-starts ((map object-start-marks) start end)
  (%revoke-start-range map start end))
(defmethod revoke-object-starts ((map scalar-object-start-marks) start end)
  (%revoke-start-range map start end))
