(in-package #:clamsara)

;;; ---------------------------------------------------------------------------
;;; Large Object Space (Block-Granularity Non-Moving Space, 15 Effective Slots)
;;; ---------------------------------------------------------------------------

(defclass large-object-space (allocator)
  ((block-size  :type (and fixnum (integer 1 *)) :initarg :block-size :reader los-block-size)
   (block-shift :type (and fixnum (integer 0 *)) :initarg :block-shift :reader %los-block-shift)
   (occupied    :type shared-host-bit-stratum :initarg :occupied :reader los-occupied-stratum)
   (starts      :type shared-host-bit-stratum :initarg :starts :reader los-starts-stratum)
   (spans       :type host-word-stratum :initarg :spans :reader los-spans-stratum)))

(defun make-large-object-space (model base limit &key (block-size 4096) requests)
  (validate-extent model base limit)
  (unless (and (power-of-two-p block-size)
               (>= block-size (allocation-quantum model))
               (zerop (logand base (1- block-size)))
               (zerop (logand (- limit base) (1- block-size))))
    (error "Invalid LARGE-OBJECT-SPACE block geometry"))
  (let* ((bshift (power-of-two-shift block-size))
         (bcount (exact-stride-index limit base block-size))
         (q (allocation-quantum model))
         (lang (or requests (make-quantized-requests q q (- limit base)))))
    (admit-allocator
     (make-instance 'large-object-space
                    :model model :base base :limit limit :requests lang
                    :block-size block-size :block-shift bshift
                    :occupied (make-host-bit-stratum bcount :shared-p t)
                    :starts (make-host-bit-stratum bcount :shared-p t)
                    :spans (make-host-word-stratum bcount :shared-p t)))))

(defmethod allocator-start-stride ((space large-object-space)) (los-block-size space))
(defmethod allocation-capacity ((space large-object-space)) (stratum-cell-count (los-starts-stratum space)))
(defmethod allocator-reclaimable-p ((space large-object-space)) t)

(defmethod space-charge ((space bump-allocator))
  (stratum-charge (bump-starts-stratum space)))

(defmethod space-charge ((space large-object-space))
  (+ (stratum-charge (los-occupied-stratum space))
     (stratum-charge (los-starts-stratum space))
     (stratum-charge (los-spans-stratum space))))

(defun %los-claim-free-run-lock-free (occupied needed)
  "Lock-free contiguous bit-run claim in SHARED-HOST-BIT-STRATUM OCCUPIED with atomic rollback."
  (declare (type fixnum needed))
  (let ((total (stratum-cell-count occupied))
        (cursor 0))
    (declare (type fixnum total cursor))
    (loop for start = (stratum-next-clear occupied cursor total) while start do
      (let ((stop (or (stratum-next-set occupied start total) total)))
        (declare (type fixnum stop))
        (if (>= (- stop (the fixnum start)) needed)
            (let ((claimed 0))
              (declare (type fixnum claimed))
              (loop for k of-type fixnum below needed do
                (if (zerop (stratum-atomic-or occupied (+ (the fixnum start) k) 1))
                    (incf claimed)
                    (return)))
              (if (= claimed needed)
                  (return-from %los-claim-free-run-lock-free (the fixnum start))
                  (progn
                    ;; Contended: atomically rollback claimed prefix and advance!
                    (loop for k of-type fixnum below claimed do
                      (stratum-cas occupied (+ (the fixnum start) k) 1 0))
                    (setf cursor (+ (the fixnum start) claimed 1)))))
            (setf cursor stop))))
    nil))

(defmethod reserve ((space large-object-space) bytes &optional owner)
  (require-access (allocator-domain space) owner)
  (unless (eq t (allocation-request-valid-p space bytes))
    (error "Invalid LARGE-OBJECT-SPACE request"))
  (let* ((bsize (los-block-size space))
         (bshift (%los-block-shift space))
         (needed (ash (+ bytes (1- bsize)) (- bshift)))
         (first (%los-claim-free-run-lock-free (los-occupied-stratum space) needed)))
    (declare (type fixnum bsize bshift needed))
    (unless first (return-from reserve (values nil nil)))
    (setf (stratum-ref (los-spans-stratum space) first) needed)
    (stratum-atomic-or (los-starts-stratum space) first 1)
    (adjust-allocated-count space 1)
    (values (+ (allocator-base space) (ash (the fixnum first) bshift)) t)))

(defmethod allocator-start-p ((space large-object-space) address)
  (declare (type (unsigned-byte 64) address))
  (and (in-allocator-p space address)
       (let ((diff (- address (allocator-base space)))
             (bsize (los-block-size space)))
         (and (<= diff most-positive-fixnum)
              (zerop (logand (the fixnum diff) (1- bsize)))
              (= 1 (stratum-ref (los-starts-stratum space)
                                (ash (the fixnum diff) (- (%los-block-shift space)))))))))

(defmethod next-allocated ((space large-object-space) cursor)
  (let* ((base (allocator-base space))
         (bsize (los-block-size space))
         (bshift (%los-block-shift space))
         (diff (if (<= cursor base) 0 (- cursor base)))
         (start (ash (+ diff (1- bsize)) (- bshift)))
         (found (stratum-next-set (los-starts-stratum space) start)))
    (if found
        (let ((addr (+ base (ash (the fixnum found) bshift))))
          (values (reference-at (allocator-model space) addr) (+ addr bsize) t))
        (values nil (allocator-limit space) nil))))

(defmethod release-object ((space large-object-space) reference owner)
  (require-protection (allocator-domain space) owner)
  (multiple-value-bind (addr ptr) (reference-address (allocator-model space) reference)
    (unless (and ptr (allocator-start-p space addr))
      (error "Reference is not a live LARGE-OBJECT-SPACE allocation"))
    (let* ((bshift (%los-block-shift space))
           (idx (ash (- addr (allocator-base space)) (- bshift)))
           (nblocks (stratum-ref (los-spans-stratum space) idx)))
      (setf (stratum-ref (los-starts-stratum space) idx) 0
            (stratum-ref (los-spans-stratum space) idx) 0)
      (stratum-clear-range (los-occupied-stratum space) idx (+ idx nblocks))
      (retire-region (allocator-model space) addr (+ addr (ash nblocks bshift)))
      (adjust-allocated-count space -1))))

(defmethod containing-object-start ((space large-object-space) interior-address)
  (declare (type (unsigned-byte 64) interior-address))
  (unless (in-allocator-p space interior-address)
    (return-from containing-object-start (values 0 nil)))
  (let* ((base (allocator-base space))
         (bshift (%los-block-shift space))
         (idx (ash (- interior-address base) (- bshift)))
         (hit (stratum-prev-set (los-starts-stratum space) 0 (1+ idx))))
    (if hit
        (let* ((nblocks (stratum-ref (los-spans-stratum space) hit))
               (start (+ base (ash (the fixnum hit) bshift)))
               (end (+ start (ash nblocks bshift))))
          (if (< interior-address end)
              (values start t)
              (values 0 nil)))
        (values 0 nil))))
