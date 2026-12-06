(in-package #:clamsara.iso)

;;; ---------------------------------------------------------------------------
;;; DLG-r: Read-Guarded Lazy Publication (Zero Dynamic Allocation)
;;;
;;; Instead of eagerly promoting the transitive private subgraph on public store
;;; (Strong DLG), DLG-r:
;;;   1. Registers the exact public reference LOCATION in DLG-R-PUBLISHED-ROOTS
;;;      under a publication epoch handshake (BARRIER-PRE-ADMIT);
;;;   2. Transforms the stored reference into a guarded stand-in via edge color
;;;      bits (BARRIER-TRANSFORM-STORE-VALUE + WITH-REFERENCE-COLOR);
;;;   3. Lazily promotes ONLY on first foreign read through DLG-R-READ-BARRIER,
;;;      stripping the guard color and healing the exact public slot via CAS;
;;;   4. Seals the publication epoch & awaits reader epoch quiescence before
;;;      actor-local collection; repairs moved referents in both the directory
;;;      and the exact public locations via REFERENCE-PARTICIPANT!
;;; ---------------------------------------------------------------------------

(defclass dlg-r-published-roots (reference-participant)
  ((locations :type (simple-array (unsigned-byte 64) (*)) :initarg :locations)
   (referents :type (simple-array (unsigned-byte 64) (*)) :initarg :referents)
   (owners :type simple-vector :initarg :owners)
   (active :type simple-bit-vector :initarg :active)
   (capacity :type fixnum :initarg :capacity)
   (count :type fixnum :initform 0 :reader dlg-r-published-count)
   (guard-color :type (integer 1 7) :initarg :guard-color :initform 1 :reader %dlg-r-color)
   (sealed-p :type boolean :initform nil :accessor %dlg-r-sealed-p)
   ;; active-publishers[0] = active publisher count, active-publishers[1] = pub epoch
   (pub-words :type (simple-array (unsigned-byte 64) (2)) :initarg :pub-words)))

(defun make-dlg-r-published-roots (&key (capacity 256) (guard-color 1))
  (unless (and (typep capacity 'fixnum) (plusp capacity) (<= 1 guard-color 7))
    (error 'clamsara-error :message "Invalid DLG-r published-roots capacity or guard color"))
  (make-instance 'dlg-r-published-roots
                 :locations (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :referents (make-array capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :owners (make-array capacity :initial-element nil)
                 :active (make-array capacity :element-type 'bit :initial-element 0)
                 :capacity capacity
                 :guard-color guard-color
                 :pub-words (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)))

(defun dlg-r-register-edge (table owner-actor loc-addr referent-word)
  (declare (type (unsigned-byte 64) loc-addr referent-word))
  (let ((locs (slot-value table 'locations))
        (refs (slot-value table 'referents))
        (owners (slot-value table 'owners))
        (active (slot-value table 'active))
        (cap (slot-value table 'capacity))
        (free-slot nil))
    (dotimes (i cap)
      (cond
        ((= 1 (sbit active i))
         (when (= (aref locs i) loc-addr)
           (setf (aref refs i) referent-word
                 (svref owners i) owner-actor)
           (return-from dlg-r-register-edge i)))
        ((null free-slot)
         (setf free-slot i))))
    (unless free-slot
      (error 'clamsara-error :message "DLG-r published-roots capacity exhausted"))
    (setf (aref locs free-slot) loc-addr
          (aref refs free-slot) referent-word
          (svref owners free-slot) owner-actor
          (sbit active free-slot) 1)
    (incf (slot-value table 'count))
    free-slot))

(defun dlg-r-unregister-location (table loc-addr)
  (declare (type (unsigned-byte 64) loc-addr))
  (let ((locs (slot-value table 'locations))
        (owners (slot-value table 'owners))
        (active (slot-value table 'active))
        (cap (slot-value table 'capacity)))
    (dotimes (i cap nil)
      (when (and (= 1 (sbit active i)) (= (aref locs i) loc-addr))
        (setf (sbit active i) 0
              (svref owners i) nil)
        (decf (slot-value table 'count))
        (return t)))))

(defun dlg-r-seal-publication (table)
  (setf (%dlg-r-sealed-p table) t)
  (memory-fence-primitive :seq-cst)
  (unless (zerop (aref (slot-value table 'pub-words) 0))
    (error 'clamsara-error :message "Cannot seal DLG-r publication while publishers are active"))
  (incf (aref (slot-value table 'pub-words) 1)))

(defun dlg-r-unseal-publication (table)
  (setf (%dlg-r-sealed-p table) nil)
  (memory-fence-primitive :release)
  t)

(defun dlg-r-seal-and-quiesce (table domain owner)
  "Seal DLG-r publication epoch and await reader epoch quiescence before local collection."
  (dlg-r-seal-publication table)
  (advance-and-await-epoch domain owner))

;;; REFERENCE-PARTICIPANT methods on DLG-R-PUBLISHED-ROOTS
(defmethod participant-seed-roots ((table dlg-r-published-roots) scope visitor)
  "Visit every exact registered public location whose referent belongs to SCOPE."
  (let ((locs (slot-value table 'locations))
        (owners (slot-value table 'owners))
        (active (slot-value table 'active))
        (cap (slot-value table 'capacity)))
    (dotimes (i cap)
      (when (and (= 1 (sbit active i))
                 (or (null scope) (eq scope :all) (eql scope (svref owners i))))
        (visit-reference visitor (collector-model visitor) (aref locs i))))))

(defmethod participant-repair-forwarded ((table dlg-r-published-roots) model forwarding)
  "Repair moved private referents in both the directory and their exact registered public slots."
  (let ((locs (slot-value table 'locations))
        (refs (slot-value table 'referents))
        (active (slot-value table 'active))
        (cap (slot-value table 'capacity))
        (gcolor (%dlg-r-color table)))
    (dotimes (i cap)
      (when (= 1 (sbit active i))
        (let ((ref (aref refs i)))
          (multiple-value-bind (target fwd) (forwarding-lookup forwarding ref)
            (when fwd
              (let* ((rebuilt (rebuild-reference model ref target))
                     (guarded (with-reference-color model rebuilt gcolor))
                     (loc (aref locs i)))
                (setf (aref refs i) rebuilt)
                ;; Self-heal exact registered public location atomically!
                (cas-reference model loc (with-reference-color model ref gcolor) guarded :acq-rel))))))))
  (values))

;;; ---------------------------------------------------------------------------
;;; DLG-r Transactional Write Barrier (Stand-In Transform + Epoch Handshake)
;;; ---------------------------------------------------------------------------
(defclass dlg-r-write-barrier (write-barrier)
  ((space :type region-space :initarg :space :reader %dlg-r-wb-space)
   (published-roots :type dlg-r-published-roots :initarg :published-roots :reader %dlg-r-wb-table)
   (guarded-stores :type (integer 0 *) :initform 0 :accessor dlg-r-guarded-stores)))

(defun make-dlg-r-write-barrier (rspace published-roots)
  (make-instance 'dlg-r-write-barrier
                 :allocator rspace :space rspace :published-roots published-roots))

(defmethod barrier-covers-p ((b dlg-r-write-barrier) (a region-space))
  (eq (%dlg-r-wb-space b) a))
(defmethod barrier-covers-model-p ((b dlg-r-write-barrier) (m object-model))
  (eq (allocator-model (%dlg-r-wb-space b)) m))

(defmethod barrier-pre-admit ((b dlg-r-write-barrier) (model object-model) location)
  (declare (ignore model location))
  (let ((table (%dlg-r-wb-table b)))
    (when (%dlg-r-sealed-p table)
      (error 'clamsara-error :message "DLG-r publication epoch is sealed"))
    (incf (aref (slot-value table 'pub-words) 0))
    :entered))

(defmethod barrier-transform-store-value ((b dlg-r-write-barrier) (model object-model)
                                          location old-value new-value)
  (declare (ignore old-value))
  (let ((rspace (%dlg-r-wb-space b))
        (table (%dlg-r-wb-table b)))
    (multiple-value-bind (dst-addr dst-ptr) (reference-address model new-value)
      (when (and dst-ptr
                 (<= (allocator-base rspace) dst-addr)
                 (< dst-addr (allocator-limit rspace)))
        (let ((src-addr (reference-location-address model location)))
          (when (and (<= (allocator-base rspace) src-addr)
                     (< src-addr (allocator-limit rspace)))
            (let* ((src-region (region-of rspace src-addr))
                   (dst-region (region-of rspace dst-addr))
                   (src-public-p (or (not (eq (region-role src-region) :local))
                                     (and (plusp (region-public-count src-region))
                                          (multiple-value-bind (st ok)
                                              (containing-object-start rspace src-addr)
                                            (and ok (region-object-public-p rspace st))))))
                   (dst-private-p (and (eq (region-role dst-region) :local)
                                       (not (region-object-public-p rspace dst-addr)))))
              (when (and src-public-p dst-private-p)
                (let ((unguarded (with-reference-color model new-value 0)))
                  (dlg-r-register-edge table (region-owner-actor dst-region) src-addr unguarded)
                  (incf (dlg-r-guarded-stores b))
                  (return-from barrier-transform-store-value
                    (values (with-reference-color model unguarded (%dlg-r-color table)) nil))))))))))
  (values new-value nil))

(defmethod barrier-rollback-store ((b dlg-r-write-barrier) (model object-model) location token)
  (let ((table (%dlg-r-wb-table b)))
    (when (eq token :entered)
      (decf (aref (slot-value table 'pub-words) 0)))
    (dlg-r-unregister-location table (reference-location-address model location)))
  (values))

(defmethod record-reference-post-store ((b dlg-r-write-barrier) (model object-model)
                                        location old-value new-value)
  (declare (ignore model location old-value new-value))
  (let ((words (slot-value (%dlg-r-wb-table b) 'pub-words)))
    (when (plusp (aref words 0))
      (decf (aref words 0))))
  (values))

;;; ---------------------------------------------------------------------------
;;; DLG-r Read Barrier (Guarded Stand-In Trap -> Lazy Promotion + Slot Healing)
;;; ---------------------------------------------------------------------------
(defclass dlg-r-read-barrier (read-barrier)
  ((space :type region-space :initarg :space :reader %dlg-r-rb-space)
   (published-roots :type dlg-r-published-roots :initarg :published-roots :reader %dlg-r-rb-table)
   (reader-actor :initarg :reader-actor :initform :foreign-reader :accessor %dlg-r-reader-actor)
   (lazy-promotions :type (integer 0 *) :initform 0 :accessor dlg-r-lazy-promotions)))

(defun make-dlg-r-read-barrier (rspace published-roots &key (reader-actor :foreign-reader))
  (make-instance 'dlg-r-read-barrier
                 :allocator rspace :space rspace
                 :published-roots published-roots
                 :reader-actor reader-actor))

(defmethod barrier-covers-p ((b dlg-r-read-barrier) (a region-space))
  (eq (%dlg-r-rb-space b) a))
(defmethod read-barrier-covers-model-p ((b dlg-r-read-barrier) (m object-model))
  (eq (allocator-model (%dlg-r-rb-space b)) m))

(defmethod barrier-post-load-heal ((b dlg-r-read-barrier) (model object-model) location raw-value)
  "Fast path: 1 color check! On guarded stand-in, lazily promote referent under reader epoch
and self-heal the exact public slot via atomic CAS."
  (let* ((table (%dlg-r-rb-table b))
         (gcolor (%dlg-r-color table)))
    (unless (= (reference-color model raw-value) gcolor)
      (return-from barrier-post-load-heal raw-value))
    (let* ((rspace (%dlg-r-rb-space b))
           (domain (allocator-domain rspace))
           (actor (%dlg-r-reader-actor b))
           (epoch-p (typep domain 'epoch-domain)))
      (when epoch-p (enter-epoch domain actor))
      (unwind-protect
           (multiple-value-bind (addr ptr) (reference-address model raw-value)
             (if ptr
                 (progn
                   ;; Lazy promotion: promote ONLY this accessed object (not full closure upfront!)
                   (when (region-mark-public rspace addr)
                     (incf (dlg-r-lazy-promotions b)))
                   (let ((healed (with-reference-color model raw-value 0)))
                     (multiple-value-bind (obs won)
                         (cas-reference model location raw-value healed :acq-rel)
                       (declare (ignore obs))
                       (when won
                         (dlg-r-unregister-location table (reference-location-address model location))))
                     healed))
                 raw-value))
        (when epoch-p (leave-epoch domain actor))))))
