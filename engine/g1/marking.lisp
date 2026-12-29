(in-package #:clamsara.g1)

;;; Thread-Safe Concurrent SATB Marking Engine & Pure-AMOP Phase Drivers
;;;
;;; Zero mode flags:
;;;   - G1-COLLECTOR         = evacuation conditional driver
;;;   - G1-MARK-VISITOR      = concurrent SATB mark / remark visitor & driver
;;;   - G1-FULL-MARK-VISITOR = Full-GC mark visitor & driver
;;;   - REGION-SPACE         = non-free region liveness predicate

(defvar *g1-mark-packet* nil)
(defvar *g1-mark-packet-bound-p* nil)

(defclass g1-mark-visitor ()
  ((family :type g1-collector :initarg :family :reader %g1-vis-family)))

(defclass g1-full-mark-visitor (g1-mark-visitor) ())

(defmethod visitor-domain ((v g1-mark-visitor))
  (collector-domain (%g1-vis-family v)))
(defmethod collector-model ((v g1-mark-visitor))
  (collector-model (%g1-vis-family v)))

(defmethod visit-reference ((v g1-mark-visitor) owner location)
  (let* ((family (%g1-vis-family v))
         (val (load-reference owner location)))
    (with-heap-reference (addr (collector-model family) val)
      (g1-concurrent-mark-address family addr))
    val))

(defmethod visit-reference ((v g1-full-mark-visitor) owner location)
  (let* ((family (%g1-vis-family v))
         (val (load-reference owner location)))
    (with-heap-reference (addr (collector-model family) val)
      (g1-full-mark-address family addr))
    val))

(defmethod scan-object ((v g1-mark-visitor) ref)
  (map-object-references (collector-model (%g1-vis-family v)) ref v))

(defclass g1-satb-visitor ()
  ((family :type g1-collector :initarg :family :reader %g1-satb-family)))

(defmethod satb-visit-word ((v g1-satb-visitor) word)
  (g1-concurrent-mark-address (%g1-satb-family v) word)
  (values))

(defun g1-mark-push (family address)
  (declare (type (unsigned-byte 64) address))
  (let ((pool (g1-mark-pool family)))
    (if *g1-mark-packet-bound-p*
        (setf *g1-mark-packet*
              (nth-value 0 (pool-push-word-with-packet pool *g1-mark-packet* address)))
        (let ((pkt (claim-empty-packet pool)))
          (if pkt
              (progn
                (work-packet-push (the work-packet pkt) address)
                (publish-full-packet pool (the work-packet pkt)))
              (pool-mark-overflow pool)))))
  (values))

(defun g1-mark-pop (family)
  (multiple-value-bind (word next-pkt ok)
      (pool-pop-word-with-packet (g1-mark-pool family) *g1-mark-packet*)
    (setf *g1-mark-packet* next-pkt)
    (values word ok)))

(defun g1-mark-remaining (family)
  (let* ((pool (g1-mark-pool family))
         (pkt-n (if (and *g1-mark-packet-bound-p* *g1-mark-packet*)
                    (work-packet-count (the work-packet *g1-mark-packet*))
                    0)))
    (+ (if (pool-overflow-p pool) 1 0)
       (g1-barrier-satb-count (g1-barrier-of family))
       pkt-n
       (* (work-packet-pool-full-count pool)
          (work-packet-pool-packet-capacity pool)))))

(defun g1-mark-terminated-p (family)
  (work-terminated-p (g1-mark-termination family)))

(defun %g1-claim-mark (family region addr)
  (let ((rs (g1-space family)))
    (when (and (region-start-p rs addr) (set-next-mark-bit rs addr))
      (let ((model (collector-model family)))
        (region-add-marked-bytes region (object-span model (reference-at model addr))))
      (g1-mark-push family addr))))

(defun g1-concurrent-mark-address (family addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((rs (g1-space family)))
    (when (in-allocator-p rs addr)
      (let* ((r (region-of rs addr))
             (role (region-role r)))
        (when (and (or (eq role :old) (eq role :humongous-start))
                   (< addr (region-tams r)))
          (%g1-claim-mark family r addr))))))

(defun g1-full-mark-address (family addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((rs (g1-space family)))
    (when (in-allocator-p rs addr)
      (let* ((r (region-of rs addr))
             (role (region-role r)))
        (unless (or (eq role :free) (eq role :humongous-cont))
          (%g1-claim-mark family r addr))))))

(defun g1-drain-satb-into-mark-work (family)
  (flush-satb-buffer-to-visitor (g1-barrier-satb-buffer (g1-barrier-of family))
                                (%g1-satb-visitor family)))

(defun g1-rescan-mark-overflow (family visitor)
  (let* ((rs (g1-space family))
         (model (collector-model family))
         (base (allocator-base rs))
         (gshift (region-space-grain-shift rs)))
    (pool-clear-overflow (g1-mark-pool family))
    (do-set-bits (idx (region-space-next-marks rs))
      (let ((a (+ base (ash idx gshift))))
        (when (region-start-p rs a)
          (scan-object visitor (reference-at model a)))))))

(defun g1-drain-all-mark-work (family visitor drain-satb-p)
  (let ((rs (g1-space family))
        (model (collector-model family))
        (pool (g1-mark-pool family)))
    (loop
      (when drain-satb-p (g1-drain-satb-into-mark-work family))
      (loop
        (multiple-value-bind (addr ok) (g1-mark-pop family)
          (unless ok (return))
          (when (region-start-p rs addr)
            (scan-object visitor (reference-at model addr)))))
      (cond ((pool-overflow-p pool) (g1-rescan-mark-overflow family visitor))
            ((or (not drain-satb-p) (zerop (g1-barrier-satb-count (g1-barrier-of family))))
             (return))))))

(defun g1-concurrent-mark-worker-step (family &key (budget 256))
  (declare (type fixnum budget))
  (unless (eq (g1-marking-state family) :marking)
    (return-from g1-concurrent-mark-worker-step 0))
  (let ((term (g1-mark-termination family))
        (pool (g1-mark-pool family))
        (rs (g1-space family))
        (model (collector-model family))
        (mvis (%g1-mark-visitor family)))
    (worker-enter term)
    (let ((*g1-mark-packet* nil)
          (*g1-mark-packet-bound-p* t)
          (steps 0))
      (declare (type fixnum steps))
      (unwind-protect
           (progn
             (g1-drain-satb-into-mark-work family)
             (loop while (< steps budget) do
               (multiple-value-bind (addr ok) (g1-mark-pop family)
                 (unless ok
                   (if (pool-overflow-p pool)
                       (g1-rescan-mark-overflow family mvis)
                       (return)))
                 (when ok
                   (when (region-start-p rs addr)
                     (scan-object mvis (reference-at model addr)))
                   (incf steps))))
             (setf *g1-mark-packet* (pool-flush-packet pool *g1-mark-packet*))
             (g1-mark-remaining family))
        (setf *g1-mark-packet* (pool-flush-packet pool *g1-mark-packet*))
        (worker-leave term)))))

(defun g1-mark-step (family &key (budget 256))
  (g1-concurrent-mark-worker-step family :budget budget))

(defun g1-old-occupancy-percent (rs)
  (let ((used 0))
    (declare (type fixnum used))
    (do-regions (r rs (floor (* used 100) (region-space-count rs)))
      (let ((role (region-role r)))
        (when (or (eq role :old) (eq role :humongous-start) (eq role :humongous-cont))
          (incf used))))))

(defun g1-begin-mark-snapshot (family roots)
  (let ((rs (g1-space family))
        (barrier (g1-barrier-of family))
        (mvis (%g1-mark-visitor family))
        (pool (g1-mark-pool family)))
    (clear-next-marks rs)
    (reset-pending pool)
    (do-regions (r rs)
      (let ((role (region-role r)))
        (setf (region-marked-bytes r) 0
              (region-tams r) (if (or (eq role :old) (eq role :humongous-start))
                                  (region-cursor r)
                                  (region-base r)))))
    (setf (g1-barrier-marking-active-p barrier) t
          (g1-marking-state family) :marking)
    (let ((*g1-mark-packet* nil)
          (*g1-mark-packet-bound-p* t))
      (unwind-protect
           (progn
             (when roots (map-root-references roots mvis))
             (do-regions (r rs)
               (when (member (region-role r) '(:survivor :eden :local))
                 (map-region-card-objects rs r (region-base r) (region-limit r) mvis))))
        (setf *g1-mark-packet* (pool-flush-packet pool *g1-mark-packet*))))))

(defun g1-start-concurrent-mark (family roots)
  (require-protection (collector-domain family) family)
  (when (eq (g1-marking-state family) :idle)
    (setf (%g1-initial-mark-requested family) t)
    (unwind-protect (collect family roots)
      (setf (%g1-initial-mark-requested family) nil)))
  (g1-marking-state family))

(defun %g1-remark-cleanup-regions (family)
  (let* ((rs (g1-space family))
         (rsize (region-space-size rs))
         (live-cap (floor (* rsize (%g1-mixed-live-percent family)) 100))
         (mixed-cand nil)
         (reclaimed 0))
    (do-regions (r rs (values reclaimed mixed-cand))
      (let ((role (region-role r)))
        (when (or (eq role :old) (eq role :humongous-start))
          (let ((total-live (+ (region-marked-bytes r)
                               (max 0 (- (region-cursor r) (region-tams r))))))
            (setf (region-prev-tams r) (region-tams r)
                  (region-live-bytes r) total-live)
            (cond
              ((and (zerop total-live) (not (eq r (g1-current-old family))))
               (when (eq role :humongous-start) (%g1-stat-inc family +g1-stat-humongous+))
               (release-region rs r)
               (incf reclaimed))
              ((and (eq role :old) (not (eq r (g1-current-old family)))
                    (< total-live live-cap) (< total-live rsize))
               (setf mixed-cand t)))))))))

(defun g1-remark-body (family roots)
  (g1-refine-cards family)
  (let ((rs (g1-space family))
        (barrier (g1-barrier-of family))
        (mvis (%g1-mark-visitor family))
        (pool (g1-mark-pool family)))
    (setf (%g1-remark-reclaimed family) 0)
    (let ((*g1-mark-packet* nil)
          (*g1-mark-packet-bound-p* t))
      (unwind-protect
           (progn
             (map-root-references roots mvis)
             (do-regions (r rs)
               (when (member (region-role r) '(:eden :survivor :local))
                 (map-region-card-objects rs r (region-base r) (region-limit r) mvis)))
             (g1-drain-all-mark-work family mvis t)
             (let ((conds (g1-conditionals family)))
               (when conds (resolve-conditionals-for-collector conds mvis))))
        (setf *g1-mark-packet* (pool-flush-packet pool *g1-mark-packet*))))
    (begin-collection-mutation family)
    (setf (g1-barrier-marking-active-p barrier) nil
          (g1-marking-state family) :idle)
    (swap-region-mark-bitmaps rs)
    (%g1-stat-inc family +g1-stat-mark-cycles+)
    (multiple-value-bind (reclaimed mixed-cand) (%g1-remark-cleanup-regions family)
      (when (plusp reclaimed) (g1-clear-freed-region-conditionals family))
      (setf (g1-mixed-pending-p family) mixed-cand
            (%g1-remark-reclaimed family) reclaimed))))

(defun g1-remark (family roots)
  (require-protection (collector-domain family) family)
  (unless (eq (g1-marking-state family) :marking)
    (return-from g1-remark 0))
  (run-collection family roots #'g1-remark-body)
  (%g1-remark-reclaimed family))

;;; ---------------------------------------------------------------------------
;;; Pure-AMOP Conditional Liveness Drivers & Eager Humongous Reclaim
;;; ---------------------------------------------------------------------------
(defmethod collector-word-live-p ((rs region-space) address)
  (or (not (in-allocator-p rs address))
      (not (eq (region-role (region-of rs address)) :free))))

;; Evacuation phase driver (G1-COLLECTOR)
(defmethod collector-word-live-p ((family g1-collector) address)
  (let ((rs (g1-space family)))
    (unless (in-allocator-p rs address)
      (return-from collector-word-live-p t))
    (let ((r (region-of rs address)))
      (cond ((not (region-in-cset-p r)) t)
            ((nth-value 1 (forwarding-lookup (g1-forwarding family)
                                             (reference-at (collector-model family) address)))
             t)
            (t (and (%g1-evac-failed-any family)
                    (= 1 (host-bit-stratum-ref (%g1-evac-failed-bits family)
                                               (grain-index-of rs address)))))))))

(defmethod collector-mark-word ((family g1-collector) address)
  (trace-reference family (reference-at (collector-model family) address))
  (values))

(defmethod collector-drain-mark-work ((family g1-collector))
  (g1-drain-evac-work family)
  (values))

;; Remark phase driver (G1-MARK-VISITOR)
(defmethod collector-word-live-p ((v g1-mark-visitor) address)
  (let* ((family (%g1-vis-family v))
         (rs (g1-space family)))
    (if (in-allocator-p rs address)
        (let* ((r (region-of rs address))
               (role (region-role r)))
          (if (or (eq role :old) (eq role :humongous-start))
              (or (>= address (region-tams r)) (next-mark-bit-p rs address))
              t))
        t)))

(defmethod collector-mark-word ((v g1-mark-visitor) address)
  (g1-concurrent-mark-address (%g1-vis-family v) address)
  (values))

(defmethod collector-drain-mark-work ((v g1-mark-visitor))
  (g1-drain-all-mark-work (%g1-vis-family v) v t)
  (values))

;; Full-GC phase driver (G1-FULL-MARK-VISITOR)
(defmethod collector-word-live-p ((v g1-full-mark-visitor) address)
  (let ((rs (g1-space (%g1-vis-family v))))
    (or (not (in-allocator-p rs address))
        (next-mark-bit-p rs address))))

(defmethod collector-mark-word ((v g1-full-mark-visitor) address)
  (g1-full-mark-address (%g1-vis-family v) address)
  (values))

(defmethod collector-drain-mark-work ((v g1-full-mark-visitor))
  (g1-drain-all-mark-work (%g1-vis-family v) v nil)
  (values))

(defun g1-clear-freed-region-conditionals (family)
  (let ((conds (g1-conditionals family)))
    (when conds
      (conditionals-retire-dead-rc conds (collector-model family) (g1-space family))))
  (values))

(defun g1-eager-reclaim-humongous (family)
  (unless (eq (g1-marking-state family) :idle)
    (return-from g1-eager-reclaim-humongous 0))
  (let ((rs (g1-space family))
        (href (%g1-humongous-referenced family))
        (reclaimed 0))
    (let ((conds (g1-conditionals family)))
      (when conds
        (conditionals-map-support-roots conds (collector-model family) (%g1-humongous-pinner family))))
    (do-regions (r rs)
      (when (and (eq (region-role r) :humongous-start)
                 (zerop (host-bit-stratum-ref href (region-index r)))
                 (region-rset-empty-p r))
        (release-region rs r)
        (%g1-stat-inc family +g1-stat-humongous+)
        (incf reclaimed)))
    (when (plusp reclaimed) (g1-clear-freed-region-conditionals family))
    reclaimed))
