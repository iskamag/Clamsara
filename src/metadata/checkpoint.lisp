;;;; Metadata validates its own finite geometry, interpretation and lifetime.
(in-package #:clamsara)

(%define-settled-checkpoint-owner side-marks)
(%define-settled-checkpoint-owner ordinal-side-marks)
(%define-settled-checkpoint-owner scalar-side-marks)
(%define-settled-checkpoint-owner epoch-marks)
(%define-settled-checkpoint-owner inline-marks)
(%define-settled-checkpoint-owner scalar-inline-marks)
(%define-settled-checkpoint-owner object-start-marks)
(%define-settled-checkpoint-owner scalar-object-start-marks)
(%define-settled-checkpoint-owner side-forwarding)
(%define-settled-checkpoint-owner side-forwarding-storage)

(defmethod checkpoint-owner-valid-p ((metadata metadata-storage) configuration mode)
  (declare (ignore configuration))
  (let ((valid
          (and (eq mode :settled) (metadata-initialized-p metadata)
               (not (metadata-traversal-active-p metadata))
               (typep (metadata-generation metadata) '(integer 0 #.most-positive-fixnum))
               (let ((base (storage-base metadata)) (limit (storage-limit metadata))
                     (granularity (storage-granularity metadata)))
                 ;; Ordinal owners have finite storage geometry without
                 ;; implementing the address-only METADATA-BOUNDS operation.
                 (and (typep base '(integer 0 #.most-positive-fixnum))
                      (typep limit '(integer 0 #.most-positive-fixnum)) (<= base limit)
                      (typep granularity '(integer 1 #.most-positive-fixnum))
                      (zerop (logand granularity (1- granularity)))
                      (zerop (mod (- limit base) granularity))
                      (= (storage-capacity metadata) (/ (- limit base) granularity))
                      (loop for key from base below limit by granularity always
                        (metadata-value-valid-p metadata key (metadata-ref metadata key))))))))
    (values (not (null valid)) (unless valid :restore-failed))))

(defmethod checkpoint-owner-valid-p ((metadata epoch-marks) configuration mode)
  ;; Counter validity is owned state even with no cells to enumerate. Logical
  ;; reads validate physical stamps through the existing storage interpretation.
  (if (typep (%marks-epoch metadata) '(integer 1 #.most-positive-fixnum))
      (call-next-method) (values nil :restore-failed)))
