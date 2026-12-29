(in-package #:clamsara.iso)

;;; Iso Strong DLG Eager Transitive Publication & ISO-G1-BARRIER
;;;   - Actor-scoped overflow rescan, INIT-STORE enforcement, zero CL:POSITION

(defclass iso-publish-visitor ()
  ((rspace :type region-space :initarg :rspace :reader %pub-space)
   (model :type object-model :initarg :model :reader %pub-model)
   (barrier :type g1-barrier :initarg :barrier :reader %pub-barrier)
   (publish-lock :type (simple-array (unsigned-byte 64) (1))
                 :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                 :reader %pub-lock)
   (work :type (simple-array (unsigned-byte 64) (*)) :initarg :work :reader %pub-work)
   (count :type fixnum :initform 0 :accessor %pub-count)
   (overflow :type boolean :initform nil :accessor %pub-overflow)
   (target-actor :type t :initform nil :accessor %pub-target-actor)
   (published-count :type fixnum :initform 0 :accessor %pub-published-count)))

(defmethod visit-reference ((v iso-publish-visitor) owner location)
  (let* ((model (%pub-model v))
         (rs (%pub-space v))
         (val (load-reference owner location)))
    (with-heap-reference (dst model val rs)
      (unless (region-object-public-p rs dst)
        (iso-publish-enqueue v dst))
      (g1-record-cross-region-edge rs (reference-location-address model location) dst)
      (let ((g1 (g1-barrier-owner (%pub-barrier v))))
        (when (and g1 (eq (g1-marking-state g1) :marking))
          (let ((dr (region-of rs dst)))
            (when (and (or (eq (region-role dr) :old) (eq (region-role dr) :humongous-start))
                       (< dst (region-tams dr)))
              (g1-concurrent-mark-address g1 dst))))))
    val))

(defmethod scan-object ((v iso-publish-visitor) ref)
  (map-object-references (%pub-model v) ref v))

(defun iso-publish-enqueue (v addr)
  (declare (type (unsigned-byte 64) addr))
  (when (region-mark-public (%pub-space v) addr)
    (incf (%pub-published-count v))
    (let ((work (%pub-work v))
          (n (%pub-count v)))
      (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum n))
      (if (< n (length work))
          (setf (aref work n) addr
                (%pub-count v) (1+ n))
          (setf (%pub-overflow v) t)))))

(defun iso-publish-rescan-overflow (v)
  (let* ((rs (%pub-space v))
         (model (%pub-model v))
         (domain (allocator-domain rs))
         (scoped-p (typep domain 'scoped-protection-domain))
         (target (%pub-target-actor v))
         (gshift (region-space-grain-shift rs)))
    (setf (%pub-overflow v) nil)
    (do-regions (r rs)
      (when (and (eq (region-role r) :local)
                 (plusp (region-public-count r))
                 (if target
                     (eql (region-owner-actor r) target)
                     (not (and scoped-p (entity-stopped-p domain (region-owner-actor r))))))
        (let ((pbits (region-public-bits r))
              (rbase (region-base r)))
          (when pbits
            (do-set-bits (idx (the shared-host-bit-stratum pbits))
              (scan-object v (reference-at model (+ rbase (ash idx gshift)))))))))))

(defun iso-publish-graph (barrier root-addr)
  (declare (type (unsigned-byte 64) root-addr))
  (let ((rs (g1-barrier-space barrier)))
    (when (region-object-public-p rs root-addr)
      (return-from iso-publish-graph 0))
    (let* ((v (%iso-publish-visitor barrier))
           (model (allocator-model rs))
           (root-reg (region-of rs root-addr)))
      (with-spin-lock ((%pub-lock v))
        (when (region-object-public-p rs root-addr)
          (return-from iso-publish-graph 0))
        (setf (%pub-count v) 0
              (%pub-overflow v) nil
              (%pub-published-count v) 0
              (%pub-target-actor v) (when (eq (region-role root-reg) :local)
                                      (region-owner-actor root-reg)))
        (iso-publish-enqueue v root-addr)
        (loop
          (loop while (plusp (%pub-count v)) do
            (let* ((idx (1- (%pub-count v)))
                   (addr (aref (%pub-work v) idx)))
              (setf (%pub-count v) idx)
              (scan-object v (reference-at model addr))))
          (if (%pub-overflow v)
              (iso-publish-rescan-overflow v)
              (return)))
        (%pub-published-count v)))))

(defclass iso-publish-support ()
  ((publish-visitor :type t :initform nil :accessor %iso-publish-visitor)
   (pub-stats :type (simple-array (unsigned-byte 64) (1)) :initarg :pub-stats
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
              :reader %iso-pub-stats)))

(define-atomic-counters (%iso-pub-stats 1)
  (iso-barrier-publications :add %iso-add-publications-raw))

(defun %iso-add-publications (b d)
  (declare (type fixnum d))
  (when (plusp d) (%iso-add-publications-raw b d))
  (values))

(defclass iso-g1-barrier (iso-publish-support g1-barrier) ())

(defun %init-iso-publish-visitor (barrier rspace publish-work-capacity)
  (setf (%iso-publish-visitor barrier)
        (make-instance 'iso-publish-visitor
                       :rspace rspace :model (allocator-model rspace) :barrier barrier
                       :work (make-array publish-work-capacity
                                         :element-type '(unsigned-byte 64) :initial-element 0)))
  barrier)

(defun make-iso-g1-barrier (rspace &key (satb-capacity 1024) (publish-work-capacity 1024)
                                        (card-buffer-capacity 64))
  (unless (and (typep rspace 'region-space)
               (typep satb-capacity 'fixnum) (plusp satb-capacity)
               (typep publish-work-capacity 'fixnum) (plusp publish-work-capacity)
               (typep card-buffer-capacity 'fixnum) (plusp card-buffer-capacity))
    (error "Iso+G1 barrier requires a region-space and positive SATB/publish/card capacities"))
  (let* ((total-cards (* (region-space-count rspace) (region-space-cards-per-region rspace)))
         (b (make-instance 'iso-g1-barrier
                           :allocator rspace :space rspace
                           :satb-buffer (make-satb-buffer satb-capacity)
                           :dirty-cards (make-host-byte-stratum total-cards :shared-p t)
                           :dirty-queue (make-array card-buffer-capacity
                                                    :element-type '(unsigned-byte 32) :initial-element 0)
                           :rset-builder (make-instance 'g1-rset-builder
                                                        :rspace rspace :model (allocator-model rspace))
                           :pub-stats (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))))
    (%init-iso-publish-visitor b rspace publish-work-capacity)))

(defmethod barrier-tier ((b iso-g1-barrier)) :inline)
(defmethod barrier-fast-spec ((b iso-g1-barrier))
  (let ((rs (g1-barrier-space b)))
    (list :kind :iso-strong-dlg-g1 :space rs
          :region-invert-mask (region-space-invert-mask rs)
          :card-shift (region-space-card-shift rs)
          :region-indexer-desc (indexer-descriptor (region-space-region-indexer rs))
          :card-indexer-desc (indexer-descriptor (region-space-card-indexer rs))
          :satb-active-p (g1-barrier-marking-active-p b)
          :needs-old-value-p (barrier-needs-old-value-p b)
          :card-stratum (stratum-backing-descriptor (g1-barrier-dirty-cards b)))))

(defun %iso-enforce-strong-dlg (barrier model location new-value)
  (let ((rs (g1-barrier-space barrier)))
    (with-heap-reference (dst model new-value rs)
      (let ((src (reference-location-address model location)))
        (when (in-allocator-p rs src)
          (let* ((sr (region-of rs src))
                 (dr (region-of rs dst))
                 (src-local (eq (region-role sr) :local))
                 (dst-priv (and (eq (region-role dr) :local)
                                (not (region-object-public-p rs dst)))))
            (when dst-priv
              (cond
                ((not src-local)
                 (%iso-add-publications barrier (iso-publish-graph barrier dst)))
                ((and (plusp (region-public-count sr))
                      (multiple-value-bind (st ok) (containing-object-start rs src)
                        (unless ok (error "Write location does not lie inside any current object start"))
                        (region-object-public-p rs st)))
                 (%iso-add-publications barrier (iso-publish-graph barrier dst)))
                ((not (eql (region-owner-actor sr) (region-owner-actor dr)))
                 (error 'clamsara-error
                        :message "Iso isolation violation: cannot store foreign actor private object")))))))))
  (values))

(defmethod record-reference-pre-store ((b iso-g1-barrier) (m object-model) loc old new)
  (declare (ignore old))
  (%iso-enforce-strong-dlg b m loc new))

(defmethod record-reference-init-store ((b iso-g1-barrier) (m object-model) loc new)
  (%iso-enforce-strong-dlg b m loc new)
  (call-next-method))
