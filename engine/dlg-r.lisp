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
   (table-lock :type (simple-array (unsigned-byte 64) (1)) :initarg :table-lock)
   ;; pub-words[0] = active publisher count (atomic CAS), pub-words[1] = pub epoch
   (pub-words :type (simple-array (unsigned-byte 64) (2)) :initarg :pub-words)))

(defun %dlg-r-atomic-inc (words idx)
  (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
  (loop
    (let* ((old (aref words idx))
           (new (1+ old)))
      (when (= old (cas-u64-vector words idx old new))
        (return new)))))

(defun %dlg-r-atomic-dec (words idx)
  (declare (type (simple-array (unsigned-byte 64) (*)) words) (type fixnum idx))
  (loop
    (let ((old (aref words idx)))
      (when (zerop old) (return 0))
      (let ((new (1- old)))
        (when (= old (cas-u64-vector words idx old new))
          (return new))))))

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
                 :table-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                 :pub-words (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)))

(defun dlg-r-register-edge (table owner-actor loc-addr referent-word)
  (declare (type (unsigned-byte 64) loc-addr referent-word))
  (let ((lock (slot-value table 'table-lock)))
    (%iso-lock lock)
    (unwind-protect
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
           free-slot)
      (%iso-unlock lock))))

(defun dlg-r-unregister-location (table loc-addr)
  (declare (type (unsigned-byte 64) loc-addr))
  (let ((lock (slot-value table 'table-lock)))
    (%iso-lock lock)
    (unwind-protect
         (let ((locs (slot-value table 'locations))
               (owners (slot-value table 'owners))
               (active (slot-value table 'active))
               (cap (slot-value table 'capacity)))
           (dotimes (i cap nil)
             (when (and (= 1 (sbit active i)) (= (aref locs i) loc-addr))
               (setf (sbit active i) 0
                     (svref owners i) nil)
               (decf (slot-value table 'count))
               (return t))))
      (%iso-unlock lock))))

(defun dlg-r-seal-publication (table)
  (setf (%dlg-r-sealed-p table) t)
  (memory-fence-primitive :seq-cst)
  (unless (zerop (aref (slot-value table 'pub-words) 0))
    (setf (%dlg-r-sealed-p table) nil)
    (memory-fence-primitive :release)
    (error 'clamsara-error :message "Cannot seal DLG-r publication while publishers are active"))
  (%dlg-r-atomic-inc (slot-value table 'pub-words) 1))

(defun dlg-r-unseal-publication (table)
  (setf (%dlg-r-sealed-p table) nil)
  (memory-fence-primitive :release)
  t)

(defun dlg-r-seal-and-quiesce (table domain owner)
  "Seal DLG-r publication epoch and await reader epoch quiescence before local collection."
  (dlg-r-seal-publication table)
  (let ((ok nil))
    (unwind-protect
         (prog1 (advance-and-await-epoch domain owner)
           (setf ok t))
      (unless ok
        (dlg-r-unseal-publication table)))))

;;; REFERENCE-PARTICIPANT methods on DLG-R-PUBLISHED-ROOTS
(defmethod participant-seed-roots ((table dlg-r-published-roots) scope visitor)
  "Visit every exact registered public location whose referent belongs to SCOPE."
  (let ((locs (slot-value table 'locations))
        (owners (slot-value table 'owners))
        (active (slot-value table 'active))
        (cap (slot-value table 'capacity))
        (model (collector-model visitor)))
    (dotimes (i cap)
      (when (and (= 1 (sbit active i))
                 (or (null scope) (eq scope :all) (eql scope (svref owners i))))
        (visit-reference visitor model (aref locs i))))))

(defmethod participant-repair-forwarded ((table dlg-r-published-roots) model forwarding)
  "Repair moved private referents in both the directory and their exact registered public slots."
  (let ((lock (slot-value table 'table-lock)))
    (%iso-lock lock)
    (unwind-protect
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
      (%iso-unlock lock)))
  (values))

(defmethod participant-retire-dead ((table dlg-r-published-roots) live-p-fn)
  "Remove any published-root directory entries whose referent word is no longer live."
  (let ((lock (slot-value table 'table-lock)))
    (%iso-lock lock)
    (unwind-protect
         (let ((locs (slot-value table 'locations))
               (refs (slot-value table 'referents))
               (owners (slot-value table 'owners))
               (active (slot-value table 'active))
               (cap (slot-value table 'capacity))
               (removed 0))
           (dotimes (i cap)
             (when (and (= 1 (sbit active i))
                        (not (funcall live-p-fn (aref refs i))))
               (setf (sbit active i) 0
                     (aref locs i) 0
                     (aref refs i) 0
                     (svref owners i) nil)
               (incf removed)))
           (when (plusp removed)
             (decf (slot-value table 'count) removed)))
      (%iso-unlock lock)))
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

;;; Composable Iso + DLG-r + G1 write barrier: DLG-r stand-in guard + G1 SATB + card refinement
;;; + ISO-PUBLISH-SUPPORT (for mixed-region handoff & Full GC)!
(defclass iso-dlg-r-g1-barrier (iso-publish-support g1-barrier dlg-r-write-barrier) ())

(defun make-iso-dlg-r-g1-barrier (rspace published-roots &key (satb-capacity 1024)
                                                              (publish-work-capacity 1024)
                                                              (card-buffer-capacity 64))
  (let* ((total-cards (* (region-space-count rspace) (region-space-cards-per-region rspace)))
         (barrier
           (make-instance 'iso-dlg-r-g1-barrier
                          :allocator rspace
                          :space rspace
                          :published-roots published-roots
                          :satb-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                          :satb-words (make-array satb-capacity :element-type '(unsigned-byte 64)
                                                  :initial-element 0)
                          :dirty-cards (make-host-byte-stratum total-cards :shared-p t)
                          :queue-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                          :dirty-queue (make-array card-buffer-capacity :element-type '(unsigned-byte 32)
                                                   :initial-element 0))))
    (setf (slot-value barrier 'publish-visitor)
          (make-instance 'iso-publish-visitor
                         :rspace rspace
                         :model (allocator-model rspace)
                         :barrier barrier
                         :work (make-array publish-work-capacity :element-type '(unsigned-byte 64)
                                           :initial-element 0)))
    barrier))

(defmethod iso-dlg-r-table-of ((b dlg-r-write-barrier))
  (%dlg-r-wb-table b))

(defmethod iso-prepare-dlg-r ((table dlg-r-published-roots) domain owner)
  (unless (%dlg-r-sealed-p table)
    (dlg-r-seal-and-quiesce table domain owner)
    t))

(defmethod iso-finish-dlg-r ((table dlg-r-published-roots))
  (dlg-r-unseal-publication table))

(defmethod barrier-covers-p ((b dlg-r-write-barrier) (a region-space))
  (eq (%dlg-r-wb-space b) a))
(defmethod barrier-covers-model-p ((b dlg-r-write-barrier) (m object-model))
  (eq (allocator-model (%dlg-r-wb-space b)) m))

(defmethod barrier-pre-admit ((b dlg-r-write-barrier) (model object-model) location)
  (declare (ignore model location))
  (let* ((table (%dlg-r-wb-table b))
         (words (slot-value table 'pub-words)))
    ;; Dekker handshake: increment active publishers BEFORE checking SEALED-P!
    (%dlg-r-atomic-inc words 0)
    (memory-fence-primitive :seq-cst)
    (when (%dlg-r-sealed-p table)
      (%dlg-r-atomic-dec words 0)
      (error 'clamsara-error :message "DLG-r publication epoch is sealed"))
    :entered))

(defmethod barrier-transform-store-value ((b dlg-r-write-barrier) (model object-model)
                                          location old-value new-value)
  "Pure stand-in transform (zero directory mutation before commit so losing CAS NEVER deletes
or corrupts an existing published root!)."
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
                  (return-from barrier-transform-store-value
                    (values (with-reference-color model unguarded (%dlg-r-color table)) nil))))))))))
  (values new-value nil))

(defmethod barrier-rollback-store ((b dlg-r-write-barrier) (model object-model) location token)
  "Release publication epoch counter ONLY — never unregisters a pre-existing live published root!"
  (declare (ignore model location))
  (let ((table (%dlg-r-wb-table b)))
    (when (eq token :entered)
      (%dlg-r-atomic-dec (slot-value table 'pub-words) 0)))
  (values))

(defun %dlg-r-post-store-body (b model location new-value)
  (let* ((table (%dlg-r-wb-table b))
         (rspace (%dlg-r-wb-space b))
         (loc-addr (reference-location-address model location))
         (gcolor (%dlg-r-color table)))
    (if (= (reference-color model new-value) gcolor)
        (multiple-value-bind (dst-addr dst-ptr) (reference-address model new-value)
          (when (and dst-ptr
                     (<= (allocator-base rspace) dst-addr)
                     (< dst-addr (allocator-limit rspace)))
            (let ((dst-region (region-of rspace dst-addr))
                  (unguarded (with-reference-color model new-value 0)))
              (dlg-r-register-edge table (region-owner-actor dst-region) loc-addr unguarded)
              (incf (dlg-r-guarded-stores b)))))
        ;; Overwrote location with unguarded public ref or immediate -> clear any stale entry!
        (when (plusp (dlg-r-published-count table))
          (dlg-r-unregister-location table loc-addr))))
  (values))

(defmethod record-reference-post-store ((b dlg-r-write-barrier) (model object-model)
                                        location old-value new-value)
  "Commit-time directory update while PUB-WORDS[0] > 0 holds off publication sealing:
register guarded private stores, OR unregister stale entries when overwritten with immediate/public."
  (declare (ignore old-value))
  (let ((table (%dlg-r-wb-table b)))
    (unwind-protect
         (%dlg-r-post-store-body b model location new-value)
      (%dlg-r-atomic-dec (slot-value table 'pub-words) 0)))
  (values))

(defmethod record-reference-post-store ((b iso-dlg-r-g1-barrier) (model object-model)
                                        location old-value new-value)
  "Composed Iso+DLG-r+G1 post-store: runs G1 card refinement (after SATB :before) AND
updates DLG-r published-roots while PUB-WORDS[0] > 0 holds off publication sealing."
  (declare (ignore old-value))
  (let ((table (%dlg-r-wb-table b)))
    (unwind-protect
         (progn
           (call-next-method)
           (%dlg-r-post-store-body b model location new-value))
      (%dlg-r-atomic-dec (slot-value table 'pub-words) 0)))
  (values))

;;; ---------------------------------------------------------------------------
;;; DLG-r Read Barrier (Epoch-Guarded Load + Lazy Promotion + Child Guarding)
;;; ---------------------------------------------------------------------------
(defclass dlg-r-child-guard-visitor ()
  ((rspace :type region-space :initarg :rspace)
   (model :type object-model :initarg :model)
   (table :type dlg-r-published-roots :initarg :table)))

(defmethod visit-reference ((v dlg-r-child-guard-visitor) owner location)
  "Lazily guard any private child pointer inside a newly-promoted object so foreign readers
can NEVER traverse into unguarded private children!"
  (let* ((rspace (slot-value v 'rspace))
         (model (slot-value v 'model))
         (table (slot-value v 'table))
         (gcolor (%dlg-r-color table)))
    (loop
      (let ((cur (load-reference-ordered owner location :acquire)))
        (when (= (reference-color model cur) gcolor)
          (return cur))
        (multiple-value-bind (caddr cptr) (reference-address model cur)
          (unless (and cptr
                       (<= (allocator-base rspace) caddr)
                       (< caddr (allocator-limit rspace)))
            (return cur))
          (let ((creg (region-of rspace caddr)))
            (unless (and (eq (region-role creg) :local)
                         (not (region-object-public-p rspace caddr)))
              (return cur))
            (let* ((unguarded (with-reference-color model cur 0))
                   (guarded (with-reference-color model unguarded gcolor))
                   (loc-addr (reference-location-address model location)))
              (dlg-r-register-edge table (region-owner-actor creg) loc-addr unguarded)
              (multiple-value-bind (obs won) (cas-reference model location cur guarded :acq-rel)
                (declare (ignore obs))
                (when won
                  (return guarded))))))))))

(defclass dlg-r-read-barrier (read-barrier)
  ((space :type region-space :initarg :space :reader %dlg-r-rb-space)
   (published-roots :type dlg-r-published-roots :initarg :published-roots :reader %dlg-r-rb-table)
   (reader-actor :initarg :reader-actor :initform :foreign-reader :accessor %dlg-r-reader-actor)
   (child-visitor :type dlg-r-child-guard-visitor :initarg :child-visitor)
   (lazy-promotions :type (integer 0 *) :initform 0 :accessor dlg-r-lazy-promotions)))

(defun make-dlg-r-read-barrier (rspace published-roots &key (reader-actor :foreign-reader))
  (make-instance 'dlg-r-read-barrier
                 :allocator rspace :space rspace
                 :published-roots published-roots
                 :reader-actor reader-actor
                 :child-visitor (make-instance 'dlg-r-child-guard-visitor
                                               :rspace rspace
                                               :model (allocator-model rspace)
                                               :table published-roots)))

(defmethod barrier-covers-p ((b dlg-r-read-barrier) (a region-space))
  (eq (%dlg-r-rb-space b) a))
(defmethod read-barrier-covers-model-p ((b dlg-r-read-barrier) (m object-model))
  (eq (allocator-model (%dlg-r-rb-space b)) m))

(defmethod barrier-pre-load-admit ((b dlg-r-read-barrier) (model object-model) location)
  "Enter reader epoch BEFORE executing the raw load so private objects cannot move/reclaim mid-load."
  (declare (ignore model location))
  (let ((domain (allocator-domain (%dlg-r-rb-space b))))
    (when (typep domain 'epoch-domain)
      (enter-epoch domain (%dlg-r-reader-actor b))
      :epoch-entered)))

(defmethod barrier-post-load-release ((b dlg-r-read-barrier) (model object-model) location token)
  "Leave reader epoch cleanly after load+validate+heal completes or unwinds."
  (declare (ignore model location))
  (when (eq token :epoch-entered)
    (leave-epoch (allocator-domain (%dlg-r-rb-space b)) (%dlg-r-reader-actor b)))
  (values))

(defmethod barrier-post-load-heal ((b dlg-r-read-barrier) (model object-model) location raw-value)
  "Fast path: 1 color check! On guarded stand-in (already inside reader epoch), lazily promote
the accessed object, lazily guard its immediate private children, and self-heal LOCATION via CAS."
  (let* ((table (%dlg-r-rb-table b))
         (gcolor (%dlg-r-color table)))
    (unless (= (reference-color model raw-value) gcolor)
      (return-from barrier-post-load-heal raw-value))
    (let ((rspace (%dlg-r-rb-space b)))
      (multiple-value-bind (addr ptr) (reference-address model raw-value)
        (if ptr
            (let ((healed (with-reference-color model raw-value 0)))
              ;; Mark public, then ALWAYS guard immediate private children BEFORE healing/returning
              ;; so even concurrent readers racing on the same stand-in never observe unguarded children!
              (when (region-mark-public rspace addr)
                (incf (dlg-r-lazy-promotions b)))
              (map-object-references model healed (slot-value b 'child-visitor))
              (multiple-value-bind (obs won)
                  (cas-reference model location raw-value healed :acq-rel)
                (declare (ignore obs))
                (when won
                  (dlg-r-unregister-location table (reference-location-address model location))))
              healed)
            raw-value)))))
