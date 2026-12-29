(in-package #:clamsara.g1)

;;; Full STW G1 Collection (4 clean stages over pure AMOP phase visitors)

(defgeneric g1-full-gc-region-survived (family region)
  (:documentation "Finalize a non-empty non-humongous region surviving Full GC mark+sweep."))
(defmethod g1-full-gc-region-survived ((family g1-collector) region)
  (setf (region-role region) :old
        (region-live-bytes region) (region-marked-bytes region)))

(defgeneric g1-full-gc-after-sweep (family)
  (:documentation "Hook called after Full GC sweep (e.g. DLG-r cleans entries whose referents became public/free)."))
(defmethod g1-full-gc-after-sweep ((family g1-collector)) (values))

(defclass g1-satb-discard-visitor () ())
(defmethod satb-visit-word ((v g1-satb-discard-visitor) word)
  (declare (ignore word)) (values))
(defparameter *g1-satb-discard-visitor* (make-instance 'g1-satb-discard-visitor))

(defun %g1-full-gc-reset (family)
  (let* ((rspace (g1-space family))
         (barrier (g1-barrier-of family))
         (buf (g1-barrier-satb-buffer barrier)))
    (setf (g1-barrier-marking-active-p barrier) nil
          (g1-barrier-dirty-queue-count barrier) 0
          (g1-marking-state family) :idle
          (g1-mixed-pending-p family) nil
          (g1-current-eden family) nil
          (g1-current-survivor family) nil
          (g1-current-old family) nil
          (region-space-tlab-region rspace) nil)
    (unless (satb-buffer-empty-p buf)
      (flush-satb-buffer-to-visitor buf *g1-satb-discard-visitor*))
    (reset-shared-stratum (g1-barrier-dirty-cards barrier))
    (reset-pending (g1-mark-pool family))
    (clear-next-marks rspace)
    (do-regions (r rspace)
      (setf (region-marked-bytes r) 0
            (region-card-overflow-p r) nil
            (region-in-cset-p r) nil
            (region-evac-failed-p r) nil))))

(defun %g1-full-gc-mark (family roots)
  (let ((pool (g1-mark-pool family))
        (fvis (%g1-full-mark-visitor family))
        (*g1-mark-packet* nil)
        (*g1-mark-packet-bound-p* t))
    (unwind-protect
         (progn
           (map-root-references roots fvis)
           (g1-drain-all-mark-work family fvis nil)
           (let ((conds (g1-conditionals family)))
             (when conds (resolve-conditionals-for-collector conds fvis))))
      (setf *g1-mark-packet* (pool-flush-packet pool *g1-mark-packet*)))))

(defun %g1-full-gc-sweep (family)
  (let* ((rspace (g1-space family))
         (gshift (region-space-grain-shift rspace)))
    (declare (type fixnum gshift))
    (do-regions (r rspace)
      (let ((role (region-role r)))
        (cond
          ((or (eq role :free) (eq role :humongous-cont)) nil)
          ((eq role :humongous-start)
           (if (next-mark-bit-p rspace (region-base r))
               (setf (region-live-bytes r) (region-marked-bytes r))
               (progn
                 (%g1-stat-inc family +g1-stat-humongous+)
                 (release-region rspace r))))
          (t
           (let ((rbase (region-base r)))
             (do-set-bits (idx (region-starts r))
               (let ((addr (+ rbase (ash idx gshift))))
                 (unless (next-mark-bit-p rspace addr)
                   (region-clear-start rspace r addr)))))
           (if (zerop (region-allocated-objects r))
               (release-region rspace r)
               (g1-full-gc-region-survived family r))))))))

(defun %g1-full-gc-compact (family roots)
  (let* ((rspace (g1-space family))
         (scratch (%g1-cset-scratch family))
         (fwd (g1-forwarding family))
         (compact-count 0))
    (declare (type simple-vector scratch) (type fixnum compact-count))
    (when (zerop (region-space-free-count rspace))
      (return-from %g1-full-gc-compact (values)))
    (do-regions (r rspace)
      (when (and (eq (region-role r) :old)
                 (< (region-live-bytes r) (region-space-size rspace)))
        (setf (svref scratch compact-count) r)
        (incf compact-count)))
    (when (zerop compact-count)
      (return-from %g1-full-gc-compact (values)))
    (setf (%g1-evac-work-count family) 0
          (%g1-evac-work-overflow family) nil
          (%g1-evac-failed-any family) nil
          (%g1-scanning-region family) nil)
    (dotimes (i compact-count)
      (setf (region-in-cset-p (region-at scratch i)) t))
    (map-root-references roots family)
    (let ((conds (g1-conditionals family)))
      (when conds (conditionals-map-support-roots conds (collector-model family) family)))
    (do-regions (r rspace)
      (unless (or (region-in-cset-p r) (eq (region-role r) :free) (eq (region-role r) :humongous-cont))
        (map-region-card-objects rspace r (region-base r) (region-limit r) family)))
    (g1-drain-evac-work family)
    (let ((conds (g1-conditionals family)))
      (when conds (conditionals-repair-forwarded conds (collector-model family) fwd)))
    (g1-on-evac-repair-participants family fwd)
    (dotimes (i compact-count)
      (let ((r (region-at scratch i)))
        (setf (svref scratch i) nil)
        (if (region-evac-failed-p r)
            (g1-finalize-evac-failed-region family r)
            (release-region rspace r))))
    (when (%g1-evac-failed-any family)
      (stratum-clear (%g1-evac-failed-bits family))
      (setf (%g1-evac-failed-any family) nil))))

(defmethod collect-major-body ((family g1-collector) roots)
  (%g1-full-gc-reset family)
  (%g1-full-gc-mark family roots)
  (begin-collection-mutation family)
  (%g1-full-gc-sweep family)
  (g1-full-gc-after-sweep family)
  (%g1-full-gc-compact family roots)
  (let ((rspace (g1-space family)))
    (clear-prev-marks rspace)
    (clear-next-marks rspace)
    (g1-rebuild-rsets-for-space rspace (%g1-rset-builder family)))
  (%g1-stat-inc family +g1-stat-full+))

(defun g1-rebuild-rsets (family)
  (g1-rebuild-rsets-for-space (g1-space family) (%g1-rset-builder family)))

(defun g1-rebuild-region-rsets (family region)
  (map-region-card-objects (g1-space family) region (region-base region) (region-limit region)
                           (%g1-rset-builder family)))
