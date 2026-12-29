(in-package #:clamsara.iso)

;;; DLG-r: Read-Guarded Lazy Publication
;;;
;;; Stores canonical u64 addresses (not raw references) so DLG-r works
;;; uniformly across every OBJECT-MODEL (raw-word-model and guest-memory).

(defvar *dlg-r-epoch-slot* nil)
(defvar *dlg-r-child-container-addr* nil)

(defun call-with-dlg-r-epoch-slot (domain-or-collector thunk &optional (owner :dlg-r-reader))
  (let* ((domain (if (typep domain-or-collector 'epoch-domain)
                     domain-or-collector
                     (collector-domain domain-or-collector)))
         (slot (acquire-epoch-slot domain owner)))
    (unwind-protect
         (let ((*dlg-r-epoch-slot* slot))
           (funcall thunk))
      (release-epoch-slot domain slot))))

(defclass dlg-r-published-roots (reference-participant)
  ((locations :type (simple-array (unsigned-byte 64) (*)) :initarg :locations :reader %dlg-r-locations)
   (containers :type (simple-array (unsigned-byte 64) (*)) :initarg :containers :reader %dlg-r-containers)
   (has-container :type simple-bit-vector :initarg :has-container :reader %dlg-r-has-container)
   (offsets :type (simple-array (unsigned-byte 32) (*)) :initarg :offsets :reader %dlg-r-offsets)
   (referents :type (simple-array (unsigned-byte 64) (*)) :initarg :referents :reader %dlg-r-referents)
   (owners :type simple-vector :initarg :owners :reader %dlg-r-owners)
   (active :type host-bit-stratum :initarg :active :reader %dlg-r-active)
   (capacity :type fixnum :initarg :capacity :reader %dlg-r-capacity)
   (count :type fixnum :initform 0 :accessor %dlg-r-count :reader dlg-r-published-count)
   (guard-color :type (integer 1 7) :initarg :guard-color :initform 1 :reader %dlg-r-color)
   (table-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :table-lock :reader %dlg-r-table-lock)
   ;; [0]=unslotted active publishers [1]=publication epoch [2]=global seal flag
   (pub-words :type (simple-array (unsigned-byte 64) (3)) :initarg :pub-words :reader %dlg-r-pub-words)
   (seal-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :seal-lock :reader %dlg-r-seal-lock)
   (seal-actors :type simple-vector :initarg :seal-actors :reader %dlg-r-seal-actors)
   (seal-flags :type (simple-array (unsigned-byte 64) (*)) :initarg :seal-flags :reader %dlg-r-seal-flags)))

(defun make-dlg-r-published-roots (&key (capacity 256) (guard-color 1) (max-actors 64))
  (unless (and (typep capacity 'fixnum) (plusp capacity)
               (<= 1 guard-color 7)
               (typep max-actors 'fixnum) (plusp max-actors))
    (error 'clamsara-error :message "Invalid DLG-r published-roots parameters"))
  (make-instance 'dlg-r-published-roots
                 :locations (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :containers (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :has-container (make-array capacity :element-type 'bit :initial-element 0)
                 :offsets (make-array capacity :element-type '(unsigned-byte 32) :initial-element 0)
                 :referents (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :owners (make-array capacity :initial-element nil)
                 :active (make-host-bit-stratum capacity)
                 :capacity capacity
                 :guard-color guard-color
                 :table-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                 :pub-words (make-array 3 :element-type '(unsigned-byte 64) :initial-element 0)
                 :seal-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                 :seal-actors (make-array max-actors :initial-element nil)
                 :seal-flags (make-array max-actors :element-type '(unsigned-byte 64) :initial-element 0)))

(defun %dlg-r-actor-seal-slot (table actor-id create-p)
  (let ((actors (%dlg-r-seal-actors table)))
    (declare (type simple-vector actors))
    (dotimes (i (length actors))
      (when (eql (svref actors i) actor-id)
        (return-from %dlg-r-actor-seal-slot i)))
    (unless create-p
      (return-from %dlg-r-actor-seal-slot nil))
    (with-spin-lock ((%dlg-r-seal-lock table))
      (let ((free nil))
        (dotimes (i (length actors))
          (let ((cur (svref actors i)))
            (cond ((eql cur actor-id) (return-from %dlg-r-actor-seal-slot i))
                  ((and (null cur) (null free)) (setf free i)))))
        (unless free
          (error 'clamsara-error :message "DLG-r per-actor seal table full"))
        (setf (svref actors free) actor-id)
        (memory-fence-primitive :release)
        free))))

(defun %dlg-r-sealed-for-p (table actor-id)
  (memory-fence-primitive :acquire)
  (or (plusp (aref (the (simple-array (unsigned-byte 64) (3)) (%dlg-r-pub-words table)) 2))
      (let ((slot (when actor-id (%dlg-r-actor-seal-slot table actor-id nil))))
        (and slot
             (plusp (aref (the (simple-array (unsigned-byte 64) (*)) (%dlg-r-seal-flags table))
                          slot))))))

(defun %dlg-r-clear-entry (table i)
  (host-bit-stratum-clear-bit! (%dlg-r-active table) i)
  (setf (aref (%dlg-r-locations table) i) 0
        (aref (%dlg-r-containers table) i) 0
        (sbit (%dlg-r-has-container table) i) 0
        (aref (%dlg-r-referents table) i) 0
        (svref (%dlg-r-owners table) i) nil)
  (decf (%dlg-r-count table)))

(defun %dlg-r-register-unlocked (table owner loc ref-addr container-addr has-container off)
  (declare (type (unsigned-byte 64) loc ref-addr container-addr)
           (type fixnum off))
  (let ((locs (%dlg-r-locations table))
        (conts (%dlg-r-containers table))
        (hcont (%dlg-r-has-container table))
        (offs (%dlg-r-offsets table))
        (refs (%dlg-r-referents table))
        (owners (%dlg-r-owners table))
        (active (%dlg-r-active table))
        (hbit (if has-container 1 0)))
    (do-set-bits (i active)
      (when (= (aref locs i) loc)
        (setf (aref refs i) ref-addr
              (aref conts i) container-addr
              (sbit hcont i) hbit
              (aref offs i) off
              (svref owners i) owner)
        (return-from %dlg-r-register-unlocked i)))
    (let ((free (host-bit-stratum-next-zero active 0)))
      (unless free
        (error 'clamsara-error :message "DLG-r published-roots capacity exhausted"))
      (setf (aref locs free) loc
            (aref conts free) container-addr
            (sbit hcont free) hbit
            (aref offs free) off
            (aref refs free) ref-addr
            (svref owners free) owner)
      (host-bit-stratum-set-bit! active free)
      (incf (%dlg-r-count table))
      free)))

(defun %dlg-r-unregister-unlocked (table loc)
  (declare (type (unsigned-byte 64) loc))
  (let ((locs (%dlg-r-locations table))
        (active (%dlg-r-active table)))
    (do-set-bits (i active)
      (when (= (aref locs i) loc)
        (%dlg-r-clear-entry table i)
        (return t)))))

(defun dlg-r-register-edge (table owner loc ref-addr &optional (container-addr nil container-p) (off 0))
  (with-spin-lock ((%dlg-r-table-lock table))
    (%dlg-r-register-unlocked table owner loc ref-addr
                              (if (and container-p container-addr) container-addr 0)
                              (and container-p (not (null container-addr))
                                   (or (not (zerop container-addr)) (plusp off)))
                              off)))

(defun dlg-r-unregister-location (table loc)
  (with-spin-lock ((%dlg-r-table-lock table))
    (%dlg-r-unregister-unlocked table loc)))

(defun dlg-r-seal-publication (table &optional actor-id)
  (let ((pw (%dlg-r-pub-words table)))
    (declare (type (simple-array (unsigned-byte 64) (3)) pw))
    (if actor-id
        (setf (aref (the (simple-array (unsigned-byte 64) (*)) (%dlg-r-seal-flags table))
                    (%dlg-r-actor-seal-slot table actor-id t))
              1)
        (setf (aref pw 2) 1))
    (memory-fence-primitive :seq-cst)
    (unless (dotimes (i 100000 nil)
              (declare (ignorable i))
              (when (zerop (aref pw 0)) (return t))
              (spin-loop-hint))
      (dlg-r-unseal-publication table actor-id)
      (error 'clamsara-error :message "Cannot seal DLG-r publication while publishers remain active"))
    (nth-value 0 (atomic-inc-u64 pw 1))))

(defun dlg-r-unseal-publication (table &optional actor-id)
  (if actor-id
      (let ((slot (%dlg-r-actor-seal-slot table actor-id nil)))
        (when slot
          (setf (aref (the (simple-array (unsigned-byte 64) (*)) (%dlg-r-seal-flags table)) slot) 0)))
      (setf (aref (the (simple-array (unsigned-byte 64) (3)) (%dlg-r-pub-words table)) 2) 0))
  (memory-fence-primitive :release)
  t)

(defun dlg-r-seal-and-quiesce (table domain owner &optional actor-id (max-spins 100000))
  (dlg-r-seal-publication table actor-id)
  (let ((ok nil))
    (unwind-protect
         (prog1 (advance-and-await-epoch domain owner :max-spins max-spins)
           (setf ok t))
      (unless ok
        (dlg-r-unseal-publication table actor-id)))))

;;; ---------------------------------------------------------------------------
;;; REFERENCE-PARTICIPANT & G1 Relocation / Full-GC Cleanup Hooks
;;; ---------------------------------------------------------------------------
(defmethod participant-seed-roots ((table dlg-r-published-roots) scope visitor)
  (let ((locs (%dlg-r-locations table))
        (owners (%dlg-r-owners table))
        (model (collector-model visitor)))
    (with-spin-lock ((%dlg-r-table-lock table))
      (do-set-bits (i (%dlg-r-active table))
        (when (or (null scope) (eq scope :all) (eql scope (svref owners i)))
          (visit-reference visitor model (aref locs i)))))))

(defmethod participant-repair-forwarded ((table dlg-r-published-roots) model forwarding)
  (let ((locs (%dlg-r-locations table))
        (refs (%dlg-r-referents table))
        (gc (%dlg-r-color table)))
    (with-spin-lock ((%dlg-r-table-lock table))
      (do-set-bits (i (%dlg-r-active table))
        (let ((ref (reference-at model (aref refs i))))
          (multiple-value-bind (target fwd) (forwarding-lookup forwarding ref)
            (when fwd
              (let ((rebuilt (rebuild-reference model ref target)))
                (setf (aref refs i) target)
                (cas-reference model (aref locs i)
                               (with-reference-color model ref gc)
                               (with-reference-color model rebuilt gc)
                               :acq-rel))))))))
  (values))

(defmethod participant-retire-dead ((table dlg-r-published-roots) live-p-fn)
  (let ((refs (%dlg-r-referents table)))
    (with-spin-lock ((%dlg-r-table-lock table))
      (do-set-bits (i (%dlg-r-active table))
        (unless (funcall live-p-fn (aref refs i))
          (%dlg-r-clear-entry table i)))))
  (values))

(defun dlg-r-relocate-containers (table family forwarding)
  (let ((rs (g1-space family))
        (model (collector-model family))
        (locs (%dlg-r-locations table))
        (conts (%dlg-r-containers table))
        (hcont (%dlg-r-has-container table))
        (offs (%dlg-r-offsets table)))
    (with-spin-lock ((%dlg-r-table-lock table))
      (do-set-bits (i (%dlg-r-active table))
        (when (= 1 (sbit hcont i))
          (let ((ca (aref conts i)))
            (when (and (in-allocator-p rs ca)
                       (region-in-cset-p (region-of rs ca)))
              (let ((cref (reference-at model ca)))
                (multiple-value-bind (na fwd) (forwarding-lookup forwarding cref)
                  (cond (fwd
                         (setf (aref conts i) na
                               (aref locs i) (+ na (aref offs i))))
                        ((not (collector-word-live-p family ca))
                         (%dlg-r-clear-entry table i))))))))))
    (values)))

(defun dlg-r-cleanup-after-full-sweep (table family)
  (let ((rs (g1-space family))
        (model (collector-model family))
        (locs (%dlg-r-locations table))
        (conts (%dlg-r-containers table))
        (hcont (%dlg-r-has-container table))
        (refs (%dlg-r-referents table))
        (gc (%dlg-r-color table)))
    (with-spin-lock ((%dlg-r-table-lock table))
      (do-set-bits (i (%dlg-r-active table))
        (let* ((loc (aref locs i))
               (c-ok (or (zerop (sbit hcont i))
                         (region-start-p rs (aref conts i))))
               (ra (aref refs i))
               (r-priv (and (region-start-p rs ra)
                            (not (region-object-public-p rs ra)))))
          (unless (and c-ok r-priv)
            (when c-ok
              (let ((cur (load-reference model loc)))
                (when (= (reference-color model cur) gc)
                  (store-reference model loc (with-reference-color model cur 0)))))
            (%dlg-r-clear-entry table i))))))
  (values))

(defmethod g1-on-evac-repair-participants ((f iso-g1-collector) fwd)
  (let ((tab (iso-dlg-r-roots f)))
    (when tab (dlg-r-relocate-containers tab f fwd))))

(defmethod g1-full-gc-after-sweep ((f iso-g1-collector))
  (let ((tab (iso-dlg-r-roots f)))
    (when tab (dlg-r-cleanup-after-full-sweep tab f))))

;;; ---------------------------------------------------------------------------
;;; DLG-r Write & Read Barriers
;;; ---------------------------------------------------------------------------
(defclass dlg-r-write-barrier (write-barrier)
  ((space :type region-space :initarg :space :reader %dlg-r-wb-space)
   (published-roots :type dlg-r-published-roots :initarg :published-roots :reader %dlg-r-wb-table)
   (dlg-r-stats :type (simple-array (unsigned-byte 64) (1)) :initarg :dlg-r-stats
                :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                :reader %dlg-r-wb-stats)))

(define-atomic-counters (%dlg-r-wb-stats 1)
  (dlg-r-guarded-stores :inc %dlg-r-inc-guarded-stores))

(defun make-dlg-r-write-barrier (rspace published-roots)
  (make-instance 'dlg-r-write-barrier :allocator rspace :space rspace
                 :published-roots published-roots))

(defclass iso-dlg-r-g1-barrier (iso-publish-support g1-barrier dlg-r-write-barrier) ())

(defun make-iso-dlg-r-g1-barrier (rspace published-roots &key (satb-capacity 1024)
                                                              (publish-work-capacity 1024)
                                                              (card-buffer-capacity 64))
  (%init-iso-publish-visitor
   (make-instance 'iso-dlg-r-g1-barrier
                  :allocator rspace :space rspace :published-roots published-roots
                  :satb-buffer (make-satb-buffer satb-capacity)
                  :dirty-cards (make-host-byte-stratum
                                (* (region-space-count rspace)
                                   (region-space-cards-per-region rspace))
                                :shared-p t)
                  :dirty-queue (make-array card-buffer-capacity
                                           :element-type '(unsigned-byte 32) :initial-element 0)
                  :rset-builder (make-instance 'g1-rset-builder
                                               :rspace rspace :model (allocator-model rspace))
                  :pub-stats (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   rspace publish-work-capacity))

(defmethod barrier-tier ((b iso-dlg-r-g1-barrier)) :inline)
(defmethod barrier-fast-spec ((b iso-dlg-r-g1-barrier))
  (let ((rs (g1-barrier-space b)))
    (list :kind :iso-dlg-r-g1 :space rs
          :region-invert-mask (region-space-invert-mask rs)
          :card-shift (region-space-card-shift rs)
          :region-indexer-desc (indexer-descriptor (region-space-region-indexer rs))
          :card-indexer-desc (indexer-descriptor (region-space-card-indexer rs))
          :guard-color (%dlg-r-color (%dlg-r-wb-table b))
          :satb-active-p (g1-barrier-marking-active-p b)
          :needs-old-value-p (barrier-needs-old-value-p b)
          :card-stratum (stratum-backing-descriptor (g1-barrier-dirty-cards b)))))

(defmethod iso-dlg-r-table-of ((b dlg-r-write-barrier)) (%dlg-r-wb-table b))
(defmethod iso-prepare-dlg-r ((table dlg-r-published-roots) domain owner actor-id)
  (dlg-r-seal-and-quiesce table domain owner actor-id) t)
(defmethod iso-finish-dlg-r ((table dlg-r-published-roots) actor-id)
  (dlg-r-unseal-publication table actor-id))
(defmethod barrier-covers-p ((b dlg-r-write-barrier) (a region-space))
  (eq (%dlg-r-wb-space b) a))
(defmethod barrier-covers-model-p ((b dlg-r-write-barrier) (m object-model))
  (eq (allocator-model (%dlg-r-wb-space b)) m))

(defun %dlg-r-admit (b)
  (let ((domain (allocator-domain (%dlg-r-wb-space b)))
        (slot *dlg-r-epoch-slot*))
    (if (and slot (typep domain 'epoch-domain))
        (progn (enter-epoch-slot domain slot) 4)
        (progn
          (atomic-inc-u64 (%dlg-r-pub-words (%dlg-r-wb-table b)) 0)
          (memory-fence-primitive :seq-cst)
          2))))

(defun %dlg-r-leave (b)
  (let ((domain (allocator-domain (%dlg-r-wb-space b)))
        (slot *dlg-r-epoch-slot*))
    (if (and slot (typep domain 'epoch-domain))
        (leave-epoch-slot domain slot)
        (atomic-dec-u64 (%dlg-r-pub-words (%dlg-r-wb-table b)) 0)))
  (values))

(defun %dlg-r-rollback (b tok)
  (when (integerp tok)
    (cond ((logbitp 2 (the fixnum tok))
           (leave-epoch-slot (allocator-domain (%dlg-r-wb-space b)) *dlg-r-epoch-slot*))
          ((logbitp 1 (the fixnum tok))
           (atomic-dec-u64 (%dlg-r-pub-words (%dlg-r-wb-table b)) 0))))
  (values))

(defmethod barrier-pre-admit ((b dlg-r-write-barrier) (m object-model) loc)
  (declare (ignore m loc)) (%dlg-r-admit b))
(defmethod barrier-rollback-store ((b dlg-r-write-barrier) (m object-model) loc tok)
  (declare (ignore m loc)) (%dlg-r-rollback b tok))

(defmethod barrier-pre-admit ((b iso-dlg-r-g1-barrier) (m object-model) loc)
  (declare (ignore m loc))
  (let ((stok (%g1-satb-admit b))
        (ok nil))
    (unwind-protect
         (let ((tok (logior stok (%dlg-r-admit b))))
           (setf ok t)
           tok)
      (unless ok (%g1-satb-rollback b stok)))))

(defmethod barrier-rollback-store ((b iso-dlg-r-g1-barrier) (m object-model) loc tok)
  (declare (ignore m loc))
  (%dlg-r-rollback b tok)
  (%g1-satb-rollback b tok))

(defmethod barrier-transform-store-value ((b dlg-r-write-barrier) (model object-model) loc old new)
  (declare (ignore old))
  (let ((rs (%dlg-r-wb-space b))
        (table (%dlg-r-wb-table b)))
    (with-heap-reference (dst model new rs)
      (let ((src (reference-location-address model loc)))
        (when (in-allocator-p rs src)
          (let* ((sr (region-of rs src))
                 (dr (region-of rs dst))
                 (src-pub (or (not (eq (region-role sr) :local))
                              (and (plusp (region-public-count sr))
                                   (multiple-value-bind (st ok) (containing-object-start rs src)
                                     (and ok (region-object-public-p rs st))))))
                 (dst-priv (and (eq (region-role dr) :local)
                                (not (region-object-public-p rs dst)))))
            (when dst-priv
              (cond
                (src-pub
                 (when (%dlg-r-sealed-for-p table (region-owner-actor dr))
                   (spin-loop-hint)
                   (return-from barrier-transform-store-value (values new t)))
                 (return-from barrier-transform-store-value
                   (values (with-reference-color model
                             (with-reference-color model new 0)
                             (%dlg-r-color table))
                           nil)))
                ((not (eql (region-owner-actor sr) (region-owner-actor dr)))
                 (error 'clamsara-error
                        :message "Iso DLG-r violation: cannot store foreign actor private object")))))))))
  (values new nil))

(defun %dlg-r-register-validated (table rs model loc expected owner ref-addr &optional container-addr)
  (declare (type (unsigned-byte 64) ref-addr))
  (let ((la (reference-location-address model loc))
        (caddr 0)
        (has-c nil)
        (off 0))
    (declare (type (unsigned-byte 64) la caddr) (type fixnum off))
    (if container-addr
        (setf caddr (the (unsigned-byte 64) container-addr)
              has-c t
              off (- la caddr))
        (multiple-value-bind (st ok) (containing-object-start rs la)
          (when ok
            (setf caddr st has-c t off (- la st)))))
    (with-spin-lock ((%dlg-r-table-lock table))
      (when (eql (load-reference-ordered model loc :acquire) expected)
        (%dlg-r-register-unlocked table owner la ref-addr caddr has-c off)
        t))))

(defun %dlg-r-post-store-body (b model loc new)
  (let* ((table (%dlg-r-wb-table b))
         (rs (%dlg-r-wb-space b))
         (la (reference-location-address model loc))
         (gc (%dlg-r-color table)))
    (if (= (reference-color model new) gc)
        (with-heap-reference (dst model new rs)
          (when (%dlg-r-register-validated table rs model loc new
                                           (region-owner-actor (region-of rs dst))
                                           dst)
            (%dlg-r-inc-guarded-stores b)))
        (when (plusp (dlg-r-published-count table))
          (with-spin-lock ((%dlg-r-table-lock table))
            (unless (= (reference-color model (load-reference-ordered model loc :acquire)) gc)
              (%dlg-r-unregister-unlocked table la))))))
  (values))

(defmethod record-reference-post-store ((b dlg-r-write-barrier) (m object-model) loc old new)
  (declare (ignore old))
  (unwind-protect (%dlg-r-post-store-body b m loc new)
    (%dlg-r-leave b)))

(defmethod record-reference-post-store ((b iso-dlg-r-g1-barrier) (m object-model) loc old new)
  (declare (ignore old))
  (unwind-protect
       (progn
         (g1-log-cross-region-card b m loc new)
         (%dlg-r-post-store-body b m loc new))
    (%dlg-r-leave b)))

(defun %dlg-r-enforce-init-store (b model loc new)
  (loop
    (let ((tok (%dlg-r-admit b))
          (done nil))
      (unwind-protect
           (multiple-value-bind (final retry-p)
               (barrier-transform-store-value b model loc new new)
             (unless retry-p
               (unless (eql final new)
                 (when (nth-value 1 (cas-reference model loc new final :acq-rel))
                   (%dlg-r-post-store-body b model loc final)))
               (setf done t)))
        (if done (%dlg-r-leave b) (%dlg-r-rollback b tok)))
      (when done (return))))
  (values))

(defmethod record-reference-init-store ((b dlg-r-write-barrier) (m object-model) loc new)
  (%dlg-r-enforce-init-store b m loc new))

(defmethod record-reference-init-store ((b iso-dlg-r-g1-barrier) (m object-model) loc new)
  (%dlg-r-enforce-init-store b m loc new)
  (g1-log-cross-region-card b m loc new))

(defclass dlg-r-child-guard-visitor ()
  ((rspace :type region-space :initarg :rspace :reader %dlg-r-cg-space)
   (model :type object-model :initarg :model :reader %dlg-r-cg-model)
   (table :type dlg-r-published-roots :initarg :table :reader %dlg-r-cg-table)))

(defmethod visit-reference ((v dlg-r-child-guard-visitor) owner loc)
  (let* ((rs (%dlg-r-cg-space v))
         (model (%dlg-r-cg-model v))
         (table (%dlg-r-cg-table v))
         (gc (%dlg-r-color table)))
    (loop
      (let ((cur (load-reference-ordered owner loc :acquire)))
        (when (= (reference-color model cur) gc) (return cur))
        (multiple-value-bind (ca cp) (reference-address model cur)
          (unless (and cp (in-allocator-p rs ca)) (return cur))
          (let ((creg (region-of rs ca)))
            (unless (and (eq (region-role creg) :local)
                         (not (region-object-public-p rs ca)))
              (return cur))
            (let ((grd (with-reference-color model (with-reference-color model cur 0) gc)))
              (when (nth-value 1 (cas-reference model loc cur grd :acq-rel))
                (%dlg-r-register-validated table rs model loc grd
                                           (region-owner-actor creg)
                                           ca
                                           *dlg-r-child-container-addr*)
                (return grd)))))))))

(defclass dlg-r-read-barrier (read-barrier)
  ((space :type region-space :initarg :space :reader %dlg-r-rb-space)
   (published-roots :type dlg-r-published-roots :initarg :published-roots :reader %dlg-r-rb-table)
   (reader-actor :initarg :reader-actor :initform :foreign-reader :accessor %dlg-r-reader-actor)
   (child-visitor :type dlg-r-child-guard-visitor :initarg :child-visitor :reader %dlg-r-rb-child-visitor)
   (rb-stats :type (simple-array (unsigned-byte 64) (1)) :initarg :rb-stats
             :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
             :reader %dlg-r-rb-stats)))

(define-atomic-counters (%dlg-r-rb-stats 1)
  (dlg-r-lazy-promotions :inc %dlg-r-inc-lazy-promotions))

(defun make-dlg-r-read-barrier (rspace published-roots &key (reader-actor :foreign-reader))
  (make-instance 'dlg-r-read-barrier
                 :allocator rspace :space rspace
                 :published-roots published-roots :reader-actor reader-actor
                 :child-visitor (make-instance 'dlg-r-child-guard-visitor
                                               :rspace rspace
                                               :model (allocator-model rspace)
                                               :table published-roots)))

(defmethod barrier-covers-p ((b dlg-r-read-barrier) (a region-space))
  (eq (%dlg-r-rb-space b) a))
(defmethod read-barrier-covers-model-p ((b dlg-r-read-barrier) (m object-model))
  (eq (allocator-model (%dlg-r-rb-space b)) m))

(defmethod barrier-pre-load-admit ((b dlg-r-read-barrier) (m object-model) loc)
  (declare (ignore m loc))
  (let ((domain (allocator-domain (%dlg-r-rb-space b))))
    (when (typep domain 'epoch-domain)
      (let ((slot *dlg-r-epoch-slot*))
        (if slot
            (progn (enter-epoch-slot domain slot) slot)
            (let ((tmp (acquire-epoch-slot domain (%dlg-r-reader-actor b))))
              (enter-epoch-slot domain tmp)
              (lognot (the fixnum tmp))))))))

(defmethod barrier-post-load-release ((b dlg-r-read-barrier) (m object-model) loc tok)
  (declare (ignore m loc))
  (when (integerp tok)
    (let ((domain (allocator-domain (%dlg-r-rb-space b)))
          (tk (the fixnum tok)))
      (if (>= tk 0)
          (leave-epoch-slot domain tk)
          (let ((slot (lognot tk)))
            (leave-epoch-slot domain slot)
            (release-epoch-slot domain slot)))))
  (values))

(defmethod barrier-post-load-validate ((b dlg-r-read-barrier) (model object-model) loc raw token)
  (declare (ignore token))
  (let ((table (%dlg-r-rb-table b)))
    (unless (= (reference-color model raw) (%dlg-r-color table))
      (return-from barrier-post-load-validate t))
    (let ((rs (%dlg-r-rb-space b)))
      (with-heap-reference (addr model raw rs)
        (memory-fence-primitive :acquire)
        (let ((r (region-of rs addr)))
          (when (or (%dlg-r-sealed-for-p table (region-owner-actor r))
                    (eq (region-role r) :free)
                    (not (eql (load-reference-ordered model loc :acquire) raw)))
            (spin-loop-hint)
            (return-from barrier-post-load-validate nil))))
      t)))

(defmethod barrier-post-load-heal ((b dlg-r-read-barrier) (model object-model) loc raw)
  (let* ((table (%dlg-r-rb-table b))
         (gc (%dlg-r-color table)))
    (unless (= (reference-color model raw) gc)
      (return-from barrier-post-load-heal raw))
    (let ((rs (%dlg-r-rb-space b)))
      (multiple-value-bind (addr ptr) (reference-address model raw)
        (if ptr
            (let ((healed (with-reference-color model raw 0)))
              (when (region-mark-public rs addr)
                (%dlg-r-inc-lazy-promotions b))
              (memory-fence-primitive :seq-cst)
              (let ((*dlg-r-child-container-addr* addr))
                (map-object-references model healed (%dlg-r-rb-child-visitor b)))
              (when (nth-value 1 (cas-reference model loc raw healed :acq-rel))
                (dlg-r-unregister-location table (reference-location-address model loc)))
              healed)
            raw)))))
