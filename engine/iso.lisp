(in-package #:clamsara.iso)

;;; ---------------------------------------------------------------------------
;;; Iso + G1: Actor-Isolated Heaps with Strong DLG Eager Transitive Publication
;;; composed directly over CLAMSARA.G1 and CLAMSARA.REGIONS.
;;;
;;; Key invariants (Qiu & Blackburn, PLDI 2025):
;;;   1. Visibility /= physical placement: actor-local (:LOCAL) regions may hold
;;;      both private (public-bit = 0) and public (public-bit = 1) objects.
;;;   2. Strong DLG: no public object or cross-actor reference may ever point to
;;;      a private object. Enforced by ISO-G1-BARRIER pre-store via iterative
;;;      zero-consing eager transitive publication — zero read barrier required.
;;;   3. Independent actor-local GC: acquires a scoped (:ENTITIES #(actor-id))
;;;      stop so unrelated actors keep allocating/mutating concurrently; moves
;;;      live private objects into fresh :LOCAL regions; leaves public objects
;;;      stationary and hands mixed regions off to G1 as :OLD regions.
;;; ---------------------------------------------------------------------------

(defun %iso-lock (words)
  (declare (type (simple-array (unsigned-byte 64) (1)) words))
  (loop
    (when (and (zerop (aref words 0))
               (= 0 (cas-u64-vector words 0 0 1)))
      (memory-fence-primitive :acquire)
      (return))))

(defun %iso-unlock (words)
  (declare (type (simple-array (unsigned-byte 64) (1)) words))
  (memory-fence-primitive :release)
  (cas-u64-vector words 0 1 0)
  (values))

;;; 1. Iso Publication Visitor (iterative, zero-consing transitive closure)
(defclass iso-publish-visitor ()
  ((rspace :type region-space :initarg :rspace)
   (model :type object-model :initarg :model)
   (barrier :type g1-barrier :initarg :barrier)
   (publish-lock :type (simple-array (unsigned-byte 64) (1))
                 :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
   (work :type (simple-array (unsigned-byte 64) (*)) :initarg :work)
   (count :type fixnum :initform 0)
   (overflow :type boolean :initform nil)
   (published-count :type (integer 0 *) :initform 0)))

(defmethod visit-reference ((v iso-publish-visitor) owner location)
  (let* ((model (slot-value v 'model))
         (rspace (slot-value v 'rspace))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when (and ptr (<= (allocator-base rspace) dst-addr) (< dst-addr (allocator-limit rspace)))
        ;; Publish any newly reached private object transitively.
        (when (not (region-object-public-p rspace dst-addr))
          (iso-publish-enqueue v dst-addr))
        ;; Record outgoing cross-region edges for G1 RSets (and SATB if G1 marking active).
        (let ((src-addr (reference-location-address model location)))
          (g1-record-cross-region-edge rspace src-addr dst-addr))
        (let* ((barrier (slot-value v 'barrier))
               (g1 (g1-barrier-owner barrier)))
          (when (and g1 (eq (g1-marking-state g1) :marking))
            (let ((dst-region (region-of rspace dst-addr)))
              (when (and (or (eq (region-role dst-region) :old)
                             (eq (region-role dst-region) :humongous-start))
                         (< dst-addr (region-tams dst-region)))
                (g1-concurrent-mark-address g1 dst-addr)))))))
    val))

(defmethod scan-object ((v iso-publish-visitor) reference)
  (map-object-references (slot-value v 'model) reference v))

(defun iso-publish-enqueue (v address)
  (declare (type (unsigned-byte 64) address))
  (let ((rspace (slot-value v 'rspace)))
    (when (region-mark-public rspace address)
      (incf (slot-value v 'published-count))
      (let ((work (slot-value v 'work))
            (n (slot-value v 'count)))
        (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum n))
        (if (< n (length work))
            (setf (aref work n) address
                  (slot-value v 'count) (1+ n))
            (setf (slot-value v 'overflow) t))))))

(defun iso-publish-rescan-overflow (v)
  "Zero-consing fallback when publish work buffer overflows: rescan public bits in all :LOCAL regions."
  (let* ((rspace (slot-value v 'rspace))
         (model (slot-value v 'model))
         (regions (region-space-regions rspace))
         (gshift (region-space-grain-shift rspace)))
    (declare (type simple-vector regions) (type fixnum gshift))
    (setf (slot-value v 'overflow) nil)
    (dotimes (i (length regions))
      (let ((r (region-at regions i)))
        (when (and (eq (region-role r) :local) (plusp (region-public-count r)))
          (let ((pbits (region-public-bits r))
                (rbase (region-base r)))
            (declare (type simple-bit-vector pbits))
            (loop for idx = (position 1 pbits) then (position 1 pbits :start (1+ idx))
                  while idx do
              (scan-object v (reference-at model (+ rbase (ash idx gshift)))))))))))

(defun iso-publish-graph (barrier root-addr)
  "Thread-safe iterative publication of ROOT-ADDR and its entire reachable private subgraph
(including cycles) with zero dynamic allocation. Returns number of newly published objects."
  (declare (type (unsigned-byte 64) root-addr))
  (let ((rspace (g1-barrier-space barrier)))
    (when (region-object-public-p rspace root-addr)
      (return-from iso-publish-graph 0))
    (let* ((v (slot-value barrier 'publish-visitor))
           (lock (slot-value v 'publish-lock))
           (model (allocator-model rspace)))
      (%iso-lock lock)
      (unwind-protect
           (progn
             (when (region-object-public-p rspace root-addr)
               (return-from iso-publish-graph 0))
             (setf (slot-value v 'count) 0
                   (slot-value v 'overflow) nil
                   (slot-value v 'published-count) 0)
             (iso-publish-enqueue v root-addr)
             (loop
               (loop while (plusp (slot-value v 'count)) do
                 (let* ((idx (1- (slot-value v 'count)))
                        (addr (aref (slot-value v 'work) idx)))
                   (setf (slot-value v 'count) idx)
                   (scan-object v (reference-at model addr))))
               (if (slot-value v 'overflow)
                   (iso-publish-rescan-overflow v)
                   (return)))
             (slot-value v 'published-count))
        (%iso-unlock lock)))))

;;; 2. Iso Publication Support Mixin + Iso + G1 Composed Write Barrier
(defclass iso-publish-support ()
  ((publish-visitor :type t :initform nil)
   (total-publications :type (integer 0 *) :initform 0 :accessor iso-barrier-publications)))

(defclass iso-g1-barrier (iso-publish-support g1-barrier) ())

(defun make-iso-g1-barrier (rspace &key (satb-capacity 1024) (publish-work-capacity 1024)
                                        (card-buffer-capacity 64))
  (unless (and (typep rspace 'region-space)
               (typep satb-capacity 'fixnum) (plusp satb-capacity)
               (typep publish-work-capacity 'fixnum) (plusp publish-work-capacity)
               (typep card-buffer-capacity 'fixnum) (plusp card-buffer-capacity))
    (error "Iso+G1 barrier requires a region-space and positive SATB/publish/card capacities"))
  (let* ((total-cards (* (region-space-count rspace) (region-space-cards-per-region rspace)))
         (barrier (make-instance 'iso-g1-barrier
                                 :allocator rspace
                                 :space rspace
                                 :satb-words (make-array satb-capacity :element-type '(unsigned-byte 64)
                                                         :initial-element 0)
                                 :dirty-cards (make-host-byte-stratum total-cards :shared-p t)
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

;;; Enclosing object start resolution uses the shared CLAMSARA:CONTAINING-OBJECT-START protocol.

(defmethod barrier-tier ((barrier iso-g1-barrier)) :inline)
(defmethod barrier-fast-spec ((barrier iso-g1-barrier))
  (let* ((rspace (g1-barrier-space barrier))
         (base (allocator-base rspace))
         (limit (allocator-limit rspace))
         (rsize (region-space-size rspace))
         (csize (region-space-card-size rspace)))
    (list :kind :iso-strong-dlg-g1
          :space rspace
          :region-invert-mask (region-space-invert-mask rspace)
          :card-shift (region-space-card-shift rspace)
          :region-indexer-desc (list :kind :shift :base base :limit limit
                                     :granule-size rsize
                                     :shift (region-space-shift rspace)
                                     :invert-mask (region-space-invert-mask rspace))
          :card-indexer-desc (list :kind :shift :base base :limit limit
                                   :granule-size csize
                                   :shift (region-space-card-shift rspace)
                                   :invert-mask (lognot (1- csize)))
          :satb-active-p (g1-barrier-marking-active-p barrier)
          :needs-old-value-p (barrier-needs-old-value-p barrier)
          :card-stratum (stratum-backing-descriptor (g1-barrier-dirty-cards barrier)))))

(defmethod record-reference-pre-store ((barrier iso-g1-barrier) (model object-model)
                                       location old-value new-value)
  "Enforce Strong DLG and cross-actor isolation BEFORE committing the store or CAS,
then chain into G1-SATB-PRE-BARRIER via CALL-NEXT-METHOD.
Fast O(1) path for purely-private :LOCAL source regions (public-count = 0 skips start scan)."
  (declare (ignorable old-value))
  (let ((rspace (g1-barrier-space barrier)))
    (multiple-value-bind (dst-addr dst-ptr) (reference-address model new-value)
      (when (and dst-ptr
                 (<= (allocator-base rspace) dst-addr)
                 (< dst-addr (allocator-limit rspace)))
        (let ((src-addr (reference-location-address model location)))
          (when (and (<= (allocator-base rspace) src-addr)
                     (< src-addr (allocator-limit rspace)))
            (let* ((src-region (region-of rspace src-addr))
                   (dst-region (region-of rspace dst-addr))
                   (src-local-p (eq (region-role src-region) :local))
                   (dst-private-p (and (eq (region-role dst-region) :local)
                                       (not (region-object-public-p rspace dst-addr)))))
              (when dst-private-p
                (cond
                  ;; Source is in a shared G1 region -> public -> must publish target before store!
                  ((not src-local-p)
                   (incf (iso-barrier-publications barrier) (iso-publish-graph barrier dst-addr)))
                  ;; Source is inside a mixed :LOCAL region -> check if source object is public!
                  ;; When (zerop (region-public-count src-region)), source is GUARANTEED private: O(1) skip!
                  ((and (plusp (region-public-count src-region))
                        (multiple-value-bind (start ok) (containing-object-start rspace src-addr)
                          (unless ok (error "Write location does not lie inside any current object start"))
                          (region-object-public-p rspace start)))
                   (incf (iso-barrier-publications barrier) (iso-publish-graph barrier dst-addr)))
                  ;; Source is private in Actor A, target is private in Actor B -> reject BEFORE write!
                  ((not (eql (region-owner-actor src-region) (region-owner-actor dst-region)))
                   (error 'clamsara-error
                          :message "Iso isolation violation: cannot store foreign actor private object")))))))))
    ;; Chain into G1-SATB-PRE-BARRIER pre-store snapshot!
    (call-next-method)))

;;; 3. Iso Actor Context & Independent Local-GC Visitor
(defclass iso-local-gc-visitor ()
  ((family :type iso-g1-collector :initarg :family)
   (actor :type iso-actor :initarg :actor)
   (scanning-region :type (or null heap-region) :initform nil)))

(defmethod visitor-domain ((v iso-local-gc-visitor))
  (collector-domain (slot-value v 'family)))

(defmethod collector-model ((v iso-local-gc-visitor))
  (collector-model (slot-value v 'family)))

(defclass iso-actor ()
  ((id :initarg :id :reader iso-actor-id)
   (current-region :type (or null heap-region) :initform nil :accessor iso-actor-current-region)
   (current-local-old :type (or null heap-region) :initform nil :accessor iso-actor-current-local-old)
   (evac-young :type (or null heap-region) :initform nil :accessor iso-actor-evac-young)
   (max-local-regions :type fixnum :initarg :max-local-regions :initform 2)
   (local-tenuring-threshold :type fixnum :initarg :local-tenuring-threshold :initform 2
                             :reader iso-actor-local-tenuring-threshold)
   (max-local-old-regions :type fixnum :initarg :max-local-old-regions :initform 0)
   ;; Per-actor owned :LOCAL region table (O(actor regions) instead of O(global heap)!).
   (owned-regions :type (or null simple-vector) :initform nil)
   (owned-count :type fixnum :initform 0 :reader iso-actor-owned-count)
   (young-count :type fixnum :initform 0 :reader iso-actor-young-count)
   (local-old-count :type fixnum :initform 0 :reader iso-actor-local-old-count)
   (cset-scratch :type (or null simple-vector) :initform nil)
   (evac-work :type (simple-array (unsigned-byte 64) (*)) :initarg :evac-work)
   (evac-work-count :type fixnum :initform 0)
   (evac-work-overflow :type boolean :initform nil)
   (evac-failed-bits :type (or null simple-bit-vector) :initform nil)
   (evac-failed-any :type boolean :initform nil)
   (stop-owner :type t :initarg :stop-owner)
   (stop-scope :type t :initarg :stop-scope)
   (local-visitor :type t :initform nil)
   (local-collections :type (integer 0 *) :initform 0 :reader iso-actor-local-collections)
   (local-major-collections :type (integer 0 *) :initform 0 :reader iso-actor-local-major-collections)
   (local-promotions :type (integer 0 *) :initform 0 :reader iso-actor-local-promotions)
   (publications :type (integer 0 *) :initform 0 :reader iso-actor-publications)))

(defun make-iso-actor (id &key (max-local-regions 2) (local-tenuring-threshold 2)
                               (max-local-old-regions 0) (work-capacity 2048))
  (unless (and id
               (typep max-local-regions 'fixnum) (plusp max-local-regions)
               (typep local-tenuring-threshold 'fixnum) (plusp local-tenuring-threshold)
               (typep max-local-old-regions 'fixnum) (>= max-local-old-regions 0)
               (typep work-capacity 'fixnum) (plusp work-capacity))
    (error 'clamsara-error :message "Iso actor requires non-NIL id and positive capacities"))
  (make-instance 'iso-actor
                 :id id
                 :max-local-regions max-local-regions
                 :local-tenuring-threshold local-tenuring-threshold
                 :max-local-old-regions max-local-old-regions
                 :evac-work (make-array work-capacity :element-type '(unsigned-byte 64) :initial-element 0)
                 :stop-owner (cons :iso-local id)
                 :stop-scope (list :entities (vector id))))

;;; 4. Iso + G1 Collector Family (extends G1-COLLECTOR cleanly!)
(defclass dlg-verifier ()
  ((rspace :type region-space :initarg :rspace)
   (model :type object-model :initarg :model)
   (src-public :type boolean :initform nil)
   (src-actor :type t :initform nil)
   (violations :type (integer 0 *) :initform 0)))

(defmethod visitor-domain ((v dlg-verifier))
  (allocator-domain (slot-value v 'rspace)))

(defclass iso-g1-collector (g1-collector)
  ((actors :type list :initform nil :reader iso-actors)
   (dlg-verifier :type t :initform nil)
   (dlg-r-roots :type t :initform nil :accessor iso-dlg-r-roots)
   (in-header-fwd :type t :initform nil)
   (conds-lock :type (simple-array (unsigned-byte 64) (1))
               :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))))

(defgeneric iso-dlg-r-table-of (barrier)
  (:documentation "Return any DLG-R-PUBLISHED-ROOTS table attached to BARRIER, or NIL."))
(defmethod iso-dlg-r-table-of ((barrier write-barrier)) nil)

(defgeneric iso-prepare-dlg-r (table domain owner)
  (:documentation "Ensure DLG-r publication table is sealed and epoch-quiescent; return T if sealed here."))
(defmethod iso-prepare-dlg-r (table domain owner)
  (declare (ignore table domain owner)) nil)

(defgeneric iso-finish-dlg-r (table)
  (:documentation "Unseal DLG-r publication table after local collection."))
(defmethod iso-finish-dlg-r (table)
  (declare (ignore table)) nil)

(defun make-iso-g1-collector (rspace barrier &rest g1-keys &key dlg-r-roots &allow-other-keys)
  (unless (or (typep barrier 'iso-g1-barrier) (typep barrier 'g1-barrier))
    (error 'clamsara-error :message "Iso+G1 collector requires an ISO-G1-BARRIER or G1-BARRIER"))
  (let* ((filtered (loop for (k v) on g1-keys by #'cddr
                         unless (eq k :dlg-r-roots)
                         append (list k v)))
         (family (apply #'make-g1-collector rspace barrier :class 'iso-g1-collector filtered)))
    (setf (slot-value family 'dlg-verifier)
          (make-instance 'dlg-verifier :rspace rspace :model (allocator-model rspace))
          (slot-value family 'in-header-fwd)
          (make-in-header-forwarding (allocator-model rspace))
          (iso-dlg-r-roots family)
          (or dlg-r-roots (iso-dlg-r-table-of barrier)))
    family))

(defun iso-register-actor (family actor)
  (unless (and (typep family 'iso-g1-collector) (typep actor 'iso-actor))
    (error 'clamsara-error :message "Expected ISO-G1-COLLECTOR and ISO-ACTOR"))
  (when (find (iso-actor-id actor) (iso-actors family) :key #'iso-actor-id :test #'eql)
    (error 'clamsara-error :message "Duplicate Iso actor id"))
  (let* ((rspace (g1-space family))
         (rcount (region-space-count rspace)))
    (setf (slot-value actor 'local-visitor)
          (make-instance 'iso-local-gc-visitor :family family :actor actor)
          (slot-value actor 'evac-failed-bits)
          (make-array (allocation-capacity rspace) :element-type 'bit :initial-element 0)
          (slot-value actor 'owned-regions)
          (make-array rcount :initial-element nil)
          (slot-value actor 'cset-scratch)
          (make-array rcount :initial-element nil)
          (slot-value actor 'owned-count) 0
          (slot-value actor 'young-count) 0
          (slot-value actor 'local-old-count) 0)
    (when (zerop (slot-value actor 'max-local-old-regions))
      (setf (slot-value actor 'max-local-old-regions) (max 4 (ash rcount -1)))))
  (push actor (slot-value family 'actors))
  actor)

(defun iso-object-public-p (family value)
  (let* ((model (collector-model family))
         (rspace (g1-space family)))
    (multiple-value-bind (addr ptr) (reference-address model value)
      (if (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
          (region-object-public-p rspace addr)
          t))))

(defun iso-publish-value (family value &optional actor)
  "Explicitly publish VALUE (and its reachable private subgraph) before sending across actors
or storing into a shared root."
  (let* ((model (collector-model family))
         (rspace (g1-space family)))
    (multiple-value-bind (addr ptr) (reference-address model value)
      (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
        (let ((n (iso-publish-graph (g1-barrier-of family) addr)))
          (incf (iso-barrier-publications (g1-barrier-of family)) n)
          (when actor (incf (slot-value actor 'publications) n)))))
    value))

(defun iso-actor-registered-p (family actor)
  (dolist (a (iso-actors family) nil)
    (when (eq a actor) (return t))))

(defun iso-actor-track-region (actor region)
  (let ((vec (slot-value actor 'owned-regions))
        (n (slot-value actor 'owned-count)))
    (declare (type simple-vector vec) (type fixnum n))
    (setf (svref vec n) region
          (slot-value actor 'owned-count) (1+ n))
    (if (region-local-old-p region)
        (incf (slot-value actor 'local-old-count))
        (incf (slot-value actor 'young-count))))
  region)

(defun iso-actor-untrack-region (actor region)
  (let ((vec (slot-value actor 'owned-regions))
        (n (slot-value actor 'owned-count)))
    (declare (type simple-vector vec) (type fixnum n))
    (dotimes (i n)
      (when (eq (svref vec i) region)
        (let ((last (1- n)))
          (setf (svref vec i) (svref vec last)
                (svref vec last) nil
                (slot-value actor 'owned-count) last))
        (if (region-local-old-p region)
            (decf (slot-value actor 'local-old-count))
            (decf (slot-value actor 'young-count)))
        (return))))
  (when (eq (iso-actor-current-region actor) region)
    (setf (iso-actor-current-region actor) nil))
  (when (eq (iso-actor-current-local-old actor) region)
    (setf (iso-actor-current-local-old actor) nil))
  (when (eq (iso-actor-evac-young actor) region)
    (setf (iso-actor-evac-young actor) nil))
  (values))

(defun iso-actor-acquire-local-region (family actor local-old-p age)
  (let ((fresh (%acquire-free-region (g1-space family) :local (iso-actor-id actor))))
    (when fresh
      (let ((fresh (the heap-region fresh)))
        (setf (region-local-old-p fresh) local-old-p
              (region-age fresh) age)
        (iso-actor-track-region actor fresh)
        fresh))))

(defun iso-actor-rebuild-owned (family actor)
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (actor-id (iso-actor-id actor))
         (vec (slot-value actor 'owned-regions))
         (n 0)
         (yc 0)
         (oc 0))
    (declare (type simple-vector regions vec) (type fixnum n yc oc))
    (fill vec nil)
    (setf (iso-actor-current-region actor) nil
          (iso-actor-current-local-old actor) nil
          (iso-actor-evac-young actor) nil)
    (dotimes (i (length regions))
      (let ((r (svref regions i)))
        (when (and (eq (region-role r) :local) (eql (region-owner-actor r) actor-id))
          (setf (svref vec n) r)
          (incf n)
          (if (region-local-old-p r) (incf oc) (incf yc)))))
    (setf (slot-value actor 'owned-count) n
          (slot-value actor 'young-count) yc
          (slot-value actor 'local-old-count) oc)))

(defun %iso-reserve (family actor bytes allow-grow)
  "Fixed-arity actor-local allocation: checks entity access (so stopped actor blocks while
other actors run!), routes humongous objects directly to shared humongous regions, and
bump-allocates private objects in ACTOR's young :LOCAL region."
  (let* ((rspace (g1-space family))
         (domain (collector-domain family))
         (actor-id (iso-actor-id actor))
         (gmask (region-space-grain-mask rspace)))
    (require-access domain nil)
    (when (typep domain 'scoped-protection-domain)
      (require-entity-access domain actor-id))
    (unless (and (typep bytes 'fixnum) (plusp bytes) (zerop (logand bytes gmask)))
      (error 'clamsara-error :message "Invalid Iso allocation extent"))
    (if (> bytes (region-space-humongous-threshold rspace))
        ;; Humongous objects allocate directly into shared humongous regions (public).
        (multiple-value-bind (head addr) (%acquire-humongous-regions rspace bytes nil)
          (if head (values addr t) (values nil nil)))
        ;; Private actor-local bump allocation into young :LOCAL region.
        (let ((cur (iso-actor-current-region actor)))
          (when (and cur (eq (region-role cur) :local)
                     (not (region-local-old-p cur))
                     (eql (region-owner-actor cur) actor-id)
                     (<= bytes (region-bump-available cur)))
            (return-from %iso-reserve (region-reserve rspace cur bytes)))
          (when (or allow-grow
                    (< (slot-value actor 'young-count)
                       (slot-value actor 'max-local-regions)))
            (let ((fresh (iso-actor-acquire-local-region family actor nil 0)))
              (when fresh
                (setf (iso-actor-current-region actor) fresh)
                (return-from %iso-reserve (region-reserve rspace fresh bytes)))))
          (values nil nil)))))

(defun iso-reserve (family actor bytes &key allow-grow)
  "Actor-local allocation: checks entity access (so stopped actor blocks while other actors run!),
routes humongous objects directly to shared humongous regions, and bump-allocates private objects
in ACTOR's :LOCAL region. When ALLOW-GROW is true (e.g., after an actor-local GC when live
private data genuinely exceeds MAX-LOCAL-REGIONS), a fresh :LOCAL region may be acquired if free."
  (%iso-reserve family actor bytes allow-grow))

;;; 5. Independent Actor-Local Generational Minor/Major GC (Scoped Stop, Stationary Public Objects!)
(defun iso-actor-evac-push (actor addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((work (slot-value actor 'evac-work))
        (n (slot-value actor 'evac-work-count)))
    (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum n))
    (if (< n (length work))
        (setf (aref work n) addr
              (slot-value actor 'evac-work-count) (1+ n))
        (setf (slot-value actor 'evac-work-overflow) t))))

(defun iso-actor-evac-pop (actor)
  (let ((n (slot-value actor 'evac-work-count)))
    (declare (type fixnum n))
    (if (plusp n)
        (let ((idx (1- n)))
          (setf (slot-value actor 'evac-work-count) idx)
          (values (aref (slot-value actor 'evac-work) idx) t))
        (values 0 nil))))

(defun iso-local-alloc-target (family actor bytes promote-p next-age)
  (let ((rspace (g1-space family)))
    (if promote-p
        (let ((old (iso-actor-current-local-old actor)))
          (when old
            (let ((old (the heap-region old)))
              (when (and (not (region-in-cset-p old)) (<= bytes (region-bump-available old)))
                (multiple-value-bind (addr ok) (region-reserve rspace old bytes)
                  (when ok (return-from iso-local-alloc-target (values addr old)))))))
          (let ((fresh (iso-actor-acquire-local-region family actor t
                                                       (iso-actor-local-tenuring-threshold actor))))
            (when fresh
              (let ((fresh (the heap-region fresh)))
                (setf (iso-actor-current-local-old actor) fresh)
                (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                  (when ok (return-from iso-local-alloc-target (values addr fresh))))))))
        (progn
          (let ((cur (iso-actor-evac-young actor)))
            (when cur
              (let ((cur (the heap-region cur)))
                (when (and (not (region-in-cset-p cur)) (<= bytes (region-bump-available cur)))
                  (when (> next-age (region-age cur))
                    (setf (region-age cur) next-age))
                  (multiple-value-bind (addr ok) (region-reserve rspace cur bytes)
                    (when ok (return-from iso-local-alloc-target (values addr cur)))))))
            (let ((fresh (iso-actor-acquire-local-region family actor nil next-age)))
              (when fresh
                (let ((fresh (the heap-region fresh)))
                  (setf (iso-actor-evac-young actor) fresh)
                  (multiple-value-bind (addr ok) (region-reserve rspace fresh bytes)
                    (when ok (return-from iso-local-alloc-target (values addr fresh))))))))
          ;; Fallback: if 0 free regions remain, try existing non-CSet local-old before pinning!
          (let ((old (iso-actor-current-local-old actor)))
            (when old
              (let ((old (the heap-region old)))
                (when (and (not (region-in-cset-p old)) (<= bytes (region-bump-available old)))
                  (multiple-value-bind (addr ok) (region-reserve rspace old bytes)
                    (when ok (return-from iso-local-alloc-target (values addr old))))))))))
    (values nil nil)))

(defun iso-local-pin-in-place (actor rspace region addr gidx)
  (declare (ignore rspace))
  (setf (region-evac-failed-p region) t
        (slot-value actor 'evac-failed-any) t
        (sbit (the simple-bit-vector (slot-value actor 'evac-failed-bits)) gidx) 1)
  (iso-actor-evac-push actor addr))

(defun iso-local-trace-reference (v value)
  (let* ((family (slot-value v 'family))
         (actor (slot-value v 'actor))
         (actor-id (iso-actor-id actor))
         (model (collector-model family))
         (rspace (g1-space family)))
    (multiple-value-bind (addr ptr) (reference-address model value)
      (unless (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
        (return-from iso-local-trace-reference value))
      (let ((region (region-of rspace addr)))
        ;; Only evacuate PRIVATE objects in THIS actor's CSet :LOCAL regions!
        ;; Public objects (even inside this actor's :LOCAL regions) stay STATIONARY!
        (unless (and (eq (region-role region) :local)
                     (eql (region-owner-actor region) actor-id)
                     (region-in-cset-p region)
                     (not (region-object-public-p rspace addr)))
          (return-from iso-local-trace-reference value))
        ;; Validate that CSet reference points to an actual allocated start!
        (unless (region-start-p rspace addr)
          (error 'clamsara-error :message "Invalid non-start reference inside Iso local CSet"))
        ;; Already forwarded?
        (multiple-value-bind (target forwarded) (forwarded-address model value)
          (when forwarded
            (return-from iso-local-trace-reference (rebuild-reference model value target))))
        ;; Already pinned in place by evacuation failure in this pause?
        (let ((gidx (grain-index-of rspace addr))
              (failed-bits (slot-value actor 'evac-failed-bits)))
          (when (and (slot-value actor 'evac-failed-any)
                     (= 1 (sbit (the simple-bit-vector failed-bits) gidx)))
            (return-from iso-local-trace-reference value))
          (if (evacuation-permitted-p model value)
              (let* ((span (object-span model value))
                     (next-age (1+ (region-age region)))
                     (thresh (iso-actor-local-tenuring-threshold actor))
                     (promote-p (or (region-local-old-p region) (>= next-age thresh))))
                (multiple-value-bind (dest dest-region)
                    (iso-local-alloc-target family actor span promote-p next-age)
                  (unless dest
                    ;; 0 free regions: pin in place cleanly and scan its slots via evac-work
                    ;; (NEVER call iso-publish-graph mid-evacuation while tombstones exist!).
                    (iso-local-pin-in-place actor rspace region addr gidx)
                    (return-from iso-local-trace-reference value))
                  (let ((dest-region (the heap-region dest-region)))
                    (when (and (not (region-local-old-p region)) (region-local-old-p dest-region))
                      (incf (slot-value actor 'local-promotions))))
                  (copy-object model value dest)
                  (install-forwarding model value dest)
                  (iso-actor-evac-push actor dest)
                  (rebuild-reference model value dest)))
              (progn
                (iso-local-pin-in-place actor rspace region addr gidx)
                value)))))))

(defmethod visit-reference ((v iso-local-gc-visitor) owner location)
  (let* ((old (load-reference owner location))
         (new (iso-local-trace-reference v old)))
    (unless (eql old new)
      (store-reference owner location new))
    ;; Maintain G1 cross-region RSet if a moved/pinned private object points into another region!
    (when (slot-value v 'scanning-region)
      (let* ((family (slot-value v 'family))
             (model (collector-model family)))
        (multiple-value-bind (dst-addr ptr) (reference-address model new)
          (when ptr
            (g1-record-cross-region-edge (g1-space family)
                                         (reference-location-address model location)
                                         dst-addr)))))
    new))

(defmethod scan-object ((v iso-local-gc-visitor) reference)
  (let* ((family (slot-value v 'family))
         (model (collector-model family))
         (rspace (g1-space family))
         (prev (slot-value v 'scanning-region)))
    (multiple-value-bind (addr ptr) (reference-address model reference)
      (setf (slot-value v 'scanning-region)
            (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
              (region-of rspace addr))))
    (multiple-value-prog1 (map-object-references model reference v)
      (setf (slot-value v 'scanning-region) prev))))

(defun iso-scan-local-evac-failed (family actor region visitor)
  "Scan ONLY pinned evacuation-failed objects in REGION (never forwarded tombstones)."
  (let* ((rspace (g1-space family))
         (model (collector-model family))
         (failed-bits (slot-value actor 'evac-failed-bits))
         (rbase (region-base region))
         (gshift (region-space-grain-shift rspace))
         (start-gidx (ash (- rbase (allocator-base rspace)) (- gshift)))
         (end-gidx (ash (- (region-limit region) (allocator-base rspace)) (- gshift))))
    (declare (type simple-bit-vector failed-bits) (type fixnum gshift start-gidx end-gidx))
    (loop for gidx = (position 1 failed-bits :start start-gidx :end end-gidx)
            then (position 1 failed-bits :start (1+ gidx) :end end-gidx)
          while gidx do
      (let ((addr (+ rbase (ash (- gidx start-gidx) gshift))))
        (scan-object visitor (reference-at model addr))))))

(defun iso-handoff-mixed-region-to-old (family actor region)
  "Clear dead/evacuated private starts from a mixed :LOCAL region, leaving only
stationary public objects, and hand the region off to G1 as a shared :OLD region."
  (let* ((rspace (g1-space family))
         (model (collector-model family))
         (starts (region-starts region))
         (pbits (region-public-bits region))
         (rbase (region-base region))
         (gshift (region-space-grain-shift rspace))
         (live-bytes 0))
    (iso-actor-untrack-region actor region)
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (let ((addr (+ rbase (ash idx gshift))))
        (if (= 1 (sbit pbits idx))
            (incf live-bytes (object-span model (reference-at model addr)))
            (region-clear-start rspace region addr))))
    (setf (region-role region) :old
          (region-owner-actor region) nil
          (region-local-old-p region) nil
          (region-in-cset-p region) nil
          (region-evac-failed-p region) nil
          (region-live-bytes region) live-bytes
          ;; Above TAMS if G1 marking is active so newly promoted public objects stay live!
          (region-tams region) (region-base region))
    (fill pbits 0)
    (setf (region-public-count region) 0)
    ;; Rebuild outgoing RSets from the stationary public objects.
    (g1-rebuild-region-rsets family region)))

(defun iso-finalize-local-evac-failed (family actor region)
  "Finalize a :LOCAL CSet region that experienced evacuation failure AFTER evac-work drained.
All forwarded tombstones are stripped; pinned live survivors stay valid. If the region also
contains public objects, publish its pinned survivors (now safe!) and hand off to G1 :OLD;
otherwise retain it as a purely private :LOCAL region owned by ACTOR."
  (let* ((rspace (g1-space family))
         (model (collector-model family))
         (barrier (g1-barrier-of family))
         (starts (region-starts region))
         (pbits (region-public-bits region))
         (failed-bits (slot-value actor 'evac-failed-bits))
         (rbase (region-base region))
         (gshift (region-space-grain-shift rspace))
         (base-gidx (ash (- rbase (allocator-base rspace)) (- gshift)))
         (live-bytes 0))
    ;; Strip dead and forwarded starts, retaining ONLY pinned evac-failed + stationary public objects.
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (let ((gidx (+ base-gidx idx))
            (addr (+ rbase (ash idx gshift))))
        (if (or (= 1 (sbit pbits idx)) (= 1 (sbit failed-bits gidx)))
            (progn
              (setf (sbit failed-bits gidx) 0)
              (incf live-bytes (object-span model (reference-at model addr))))
            (region-clear-start rspace region addr))))
    (setf (region-in-cset-p region) nil
          (region-evac-failed-p region) nil
          (region-live-bytes region) live-bytes
          (region-cursor region) (region-limit region))
    (cond
      ((zerop (region-allocated-objects region))
       (iso-actor-untrack-region actor region)
       (release-region rspace region))
      ((plusp (region-public-count region))
       ;; Mixed region: publish every remaining live object (zero tombstones remain!)
       ;; before handing off to G1 :OLD so Strong DLG holds strictly.
       (iso-actor-untrack-region actor region)
       (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
             while idx do
         (let ((addr (+ rbase (ash idx gshift))))
           (unless (= 1 (sbit pbits idx))
             (incf (iso-barrier-publications barrier) (iso-publish-graph barrier addr)))))
       (setf (region-role region) :old
             (region-owner-actor region) nil
             (region-local-old-p region) nil
             (region-tams region) (region-base region))
       (fill pbits 0)
       (setf (region-public-count region) 0)
       (g1-rebuild-region-rsets family region))
      (t
       ;; Purely private pinned region: retain as :LOCAL owned by ACTOR!
       (g1-rebuild-region-rsets family region)))))

(defun iso-word-in-actor-cset-p (actor rspace model word)
  (multiple-value-bind (addr ptr) (reference-address model word)
    (when (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
      (let ((r (region-of rspace addr)))
        (and (eq (region-role r) :local)
             (eql (region-owner-actor r) (iso-actor-id actor))
             (region-in-cset-p r))))))

(defun iso-word-alive-in-local-pause-p (actor rspace model ebits word)
  "True iff WORD survived THIS actor's local CSet evacuation (non-heap, outside THIS actor's
CSet, public, forwarded, or pinned in ACTOR's EVAC-FAILED-BITS)."
  (multiple-value-bind (addr ptr) (reference-address model word)
    (unless (and ptr (<= (allocator-base rspace) addr) (< addr (allocator-limit rspace)))
      (return-from iso-word-alive-in-local-pause-p t))
    (let ((r (region-of rspace addr)))
      (unless (and (eq (region-role r) :local)
                   (eql (region-owner-actor r) (iso-actor-id actor))
                   (region-in-cset-p r))
        (return-from iso-word-alive-in-local-pause-p t))
      (when (region-object-public-p rspace addr)
        (return-from iso-word-alive-in-local-pause-p t))
      (multiple-value-bind (target fwd) (forwarded-address model word)
        (declare (ignore target))
        (when fwd (return-from iso-word-alive-in-local-pause-p t)))
      (and (slot-value actor 'evac-failed-any)
           (= 1 (sbit ebits (grain-index-of rspace addr)))))))

(defun iso-repair-actor-word (actor rspace model word)
  (declare (type (unsigned-byte 64) word))
  (if (iso-word-in-actor-cset-p actor rspace model word)
      (multiple-value-bind (target fwd) (forwarded-address model word)
        (if fwd (rebuild-reference model word target) word))
      word))

(defun iso-repair-actor-conditionals (conds actor rspace model)
  "Repair forwarded conditional entries belonging strictly to ACTOR's CSet (never touching
concurrent sibling actors' CSet entries!)."
  (let ((wt (conditional-weak-targets conds))
        (wa (conditional-weak-active conds))
        (wn (conditional-weak-count conds)))
    (dotimes (i wn)
      (when (= 1 (sbit wa i))
        (setf (aref wt i) (iso-repair-actor-word actor rspace model (aref wt i))))))
  (let ((ek (conditional-eph-keys conds))
        (ev (conditional-eph-vals conds))
        (ea (conditional-eph-active conds))
        (en (conditional-eph-count conds)))
    (dotimes (i en)
      (when (= 1 (sbit ea i))
        (setf (aref ek i) (iso-repair-actor-word actor rspace model (aref ek i))
              (aref ev i) (iso-repair-actor-word actor rspace model (aref ev i))))))
  (let ((ft (conditional-fin-targets conds))
        (fs (conditional-fin-support conds))
        (fa (conditional-fin-active conds))
        (fn (conditional-fin-count conds)))
    (dotimes (i fn)
      (when (= 1 (sbit fa i))
        (setf (aref ft i) (iso-repair-actor-word actor rspace model (aref ft i))
              (aref fs i) (iso-repair-actor-word actor rspace model (aref fs i))))))
  (let ((pt (conditional-pending-targets conds))
        (ps (conditional-pending-support conds))
        (pn (conditional-pending-count conds)))
    (dotimes (i pn)
      (setf (aref pt i) (iso-repair-actor-word actor rspace model (aref pt i))
            (aref ps i) (iso-repair-actor-word actor rspace model (aref ps i)))))
  (values))

(defun iso-drain-local-evac-work (family actor rspace owned visitor)
  (let ((model (collector-model family)))
    (loop
      (loop
        (multiple-value-bind (addr ok) (iso-actor-evac-pop actor)
          (unless ok (return))
          (scan-object visitor (reference-at model addr))))
      (unless (slot-value actor 'evac-work-overflow)
        (return))
      (setf (slot-value actor 'evac-work-overflow) nil)
      (let ((ocount (slot-value actor 'owned-count)))
        (dotimes (i ocount)
          (let ((r (region-at owned i)))
            (cond
              ((not (region-in-cset-p r))
               (map-region-card-objects rspace r (region-base r) (region-limit r) visitor))
              ((region-evac-failed-p r)
               (iso-scan-local-evac-failed family actor r visitor)))))))))

(defun %iso-collect-local (family actor actor-roots acquire-stop major-p)
  "Fixed-arity independent actor-local generational GC for ACTOR under a scoped
(:ENTITIES #(actor-id)) stop while unrelated actors remain runnable (zero consing).
Young pauses evacuate ONLY young :LOCAL regions (+ any mixed local-old regions), tenuring
long-lived private survivors into actor-local :LOCAL-OLD regions to eliminate copy thrashing!"
  (let* ((domain (collector-domain family))
         (rspace (g1-space family))
         (actor-id (iso-actor-id actor))
         (visitor (slot-value actor 'local-visitor))
         (stop-owner (the cons (slot-value actor 'stop-owner)))
         (stop-scope (slot-value actor 'stop-scope))
         (owned (slot-value actor 'owned-regions))
         (cset (slot-value actor 'cset-scratch))
         (stop-acquired nil)
         (cset-count 0))
    (declare (type simple-vector owned cset) (type fixnum cset-count))
    (unless (iso-actor-registered-p family actor)
      (error 'clamsara-error :message "Actor is not registered with this Iso+G1 collector"))
    (unwind-protect
         (progn
           (when (and acquire-stop (typep domain 'scoped-protection-domain))
             (%acquire-scoped-protection domain stop-owner stop-scope)
             (setf stop-acquired t))
           (let* ((yc (slot-value actor 'young-count))
                  (oc (slot-value actor 'local-old-count))
                  (do-major (or major-p
                                (and (zerop yc) (plusp oc))
                                (and (plusp oc)
                                     (or (>= oc (slot-value actor 'max-local-old-regions))
                                         (<= (region-space-free-count rspace) 1))))))
             (setf (iso-actor-current-region actor) nil
                   (iso-actor-evac-young actor) nil
                   (slot-value actor 'evac-work-count) 0
                   (slot-value actor 'evac-work-overflow) nil
                   (slot-value actor 'evac-failed-any) nil
                   (slot-value visitor 'scanning-region) nil)
             (when do-major
               (setf (iso-actor-current-local-old actor) nil))
             ;; O(actor owned regions) CSet selection (zero global heap scan!).
             (let ((ocount (slot-value actor 'owned-count)))
               (declare (type fixnum ocount))
               (dotimes (i ocount)
                 (let ((r (region-at owned i)))
                   (when (or do-major
                             (not (region-local-old-p r))
                             ;; Mixed local-old region must hand off public objects to G1 :OLD!
                             (plusp (region-public-count r)))
                     (setf (region-in-cset-p r) t
                           (region-evac-failed-p r) nil
                           (svref cset cset-count) r)
                     (incf cset-count)))))
             (when (plusp cset-count)
               ;; Refine THIS actor's non-CSet dirty cards BEFORE any CSet evacuation installs
               ;; forwarding tombstones, without touching shared or foreign-actor cards!
               (g1-refine-actor-cards family actor-id)
               ;; Under Strong DLG (or sealed DLG-r), only ACTOR-ROOTS, DLG-r published roots
               ;; for ACTOR-ID, and non-CSet LOCAL-OLD RSets of THIS actor can reach private CSet objects!
               (let ((dlg-r (iso-dlg-r-roots family))
                     (sealed-here nil))
                 (unwind-protect
                      (progn
                        (when dlg-r
                          (setf sealed-here (iso-prepare-dlg-r dlg-r domain stop-owner)))
                        (map-root-references actor-roots visitor)
                        (when dlg-r
                          (participant-seed-roots dlg-r actor-id visitor))
                        (when (and (not do-major) (plusp oc))
                          (dotimes (i cset-count)
                            (map-region-rset-local-objects rspace (region-at cset i) actor-id visitor)))
                        ;; Drain evacuated/pinned private objects transitively until both
                        ;; evac-work and overflow are completely empty!
                        (iso-drain-local-evac-work family actor rspace owned visitor)
                        ;; Process conditionals under conds-lock (stratified L vs S, fin-support,
                        ;; post-resurrection ephemerons, actor-scoped repair!).
                        (let ((conds (g1-conditionals family)))
                          (when conds
                            (let ((clock (slot-value family 'conds-lock))
                                  (conds (the conditional-registry conds))
                                  (model (collector-model family))
                                  (ebits (the simple-bit-vector (slot-value actor 'evac-failed-bits))))
                              (%iso-lock clock)
                              (unwind-protect
                                   (let ((nw (conditional-nil-word conds)))
                                     (let ((pt (conditional-pending-targets conds))
                                           (ps (conditional-pending-support conds))
                                           (pn (conditional-pending-count conds)))
                                       (declare (type (simple-array (unsigned-byte 64) (*)) pt ps)
                                                (type fixnum pn))
                                       (dotimes (i pn)
                                         (setf (aref pt i) (iso-local-trace-reference visitor (aref pt i))
                                               (aref ps i) (iso-local-trace-reference visitor (aref ps i)))))
                                     (let ((fs (conditional-fin-support conds))
                                           (fa (conditional-fin-active conds))
                                           (fn (conditional-fin-count conds)))
                                       (declare (type (simple-array (unsigned-byte 64) (*)) fs)
                                                (type simple-bit-vector fa) (type fixnum fn))
                                       (dotimes (i fn)
                                         (when (= 1 (sbit fa i))
                                           (setf (aref fs i) (iso-local-trace-reference visitor (aref fs i))))))
                                     (iso-drain-local-evac-work family actor rspace owned visitor)
                                     ;; Phase A: Ephemeron fixed-point -> L
                                     (let ((ek (conditional-eph-keys conds))
                                           (ev (conditional-eph-vals conds))
                                           (ea (conditional-eph-active conds))
                                           (en (conditional-eph-count conds)))
                                       (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                                                (type simple-bit-vector ea) (type fixnum en))
                                       (loop
                                         (let ((traced-any nil))
                                           (dotimes (i en)
                                             (when (and (= 1 (sbit ea i))
                                                        (iso-word-alive-in-local-pause-p actor rspace model ebits (aref ek i))
                                                        (not (iso-word-alive-in-local-pause-p actor rspace model ebits (aref ev i))))
                                               (setf (aref ev i) (iso-local-trace-reference visitor (aref ev i))
                                                     traced-any t)))
                                           (unless traced-any (return))
                                           (iso-drain-local-evac-work family actor rspace owned visitor))))
                                     ;; :WEAK-BEFORE-FINALIZER clears dead weaks against L now.
                                     (when (eq (conditional-weak-policy conds) :weak-before-finalizer)
                                       (let ((wt (conditional-weak-targets conds))
                                             (wa (conditional-weak-active conds))
                                             (wn (conditional-weak-count conds)))
                                         (declare (type (simple-array (unsigned-byte 64) (*)) wt)
                                                  (type simple-bit-vector wa) (type fixnum wn))
                                         (dotimes (i wn)
                                           (when (and (= 1 (sbit wa i))
                                                      (not (iso-word-alive-in-local-pause-p actor rspace model ebits (aref wt i))))
                                             (setf (sbit wa i) 0 (aref wt i) nw)))))
                                     ;; Phase B: Finalizer resurrection (preserving support) + post-resurrection ephemerons -> S!
                                     (let ((ft (conditional-fin-targets conds))
                                           (fg (conditional-fin-tags conds))
                                           (fs (conditional-fin-support conds))
                                           (fa (conditional-fin-active conds))
                                           (fn (conditional-fin-count conds))
                                           (resurrected nil))
                                       (declare (type (simple-array (unsigned-byte 64) (*)) ft fg fs)
                                                (type simple-bit-vector fa) (type fixnum fn))
                                       (dotimes (i fn)
                                         (when (and (= 1 (sbit fa i))
                                                    (not (iso-word-alive-in-local-pause-p actor rspace model ebits (aref ft i))))
                                           (let ((moved (iso-local-trace-reference visitor (aref ft i)))
                                                 (sw (aref fs i)))
                                             (setf (sbit fa i) 0 (aref ft i) nw (aref fs i) nw)
                                             (queue-pending-finalizer conds moved (aref fg i) sw)
                                             (setf resurrected t))))
                                       (when resurrected
                                         (iso-drain-local-evac-work family actor rspace owned visitor)
                                         (let ((ek (conditional-eph-keys conds))
                                               (ev (conditional-eph-vals conds))
                                               (ea (conditional-eph-active conds))
                                               (en (conditional-eph-count conds)))
                                           (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                                                    (type simple-bit-vector ea) (type fixnum en))
                                           (loop
                                             (let ((traced-any nil))
                                               (dotimes (i en)
                                                 (when (and (= 1 (sbit ea i))
                                                            (iso-word-alive-in-local-pause-p actor rspace model ebits (aref ek i))
                                                            (not (iso-word-alive-in-local-pause-p actor rspace model ebits (aref ev i))))
                                                   (setf (aref ev i) (iso-local-trace-reference visitor (aref ev i))
                                                         traced-any t)))
                                               (unless traced-any (return))
                                               (iso-drain-local-evac-work family actor rspace owned visitor))))))
                                     ;; :WEAK-AFTER-FINALIZER & dead ephemerons cleared against S!
                                     (when (eq (conditional-weak-policy conds) :weak-after-finalizer)
                                       (let ((wt (conditional-weak-targets conds))
                                             (wa (conditional-weak-active conds))
                                             (wn (conditional-weak-count conds)))
                                         (declare (type (simple-array (unsigned-byte 64) (*)) wt)
                                                  (type simple-bit-vector wa) (type fixnum wn))
                                         (dotimes (i wn)
                                           (when (and (= 1 (sbit wa i))
                                                      (not (iso-word-alive-in-local-pause-p actor rspace model ebits (aref wt i))))
                                             (setf (sbit wa i) 0 (aref wt i) nw)))))
                                     (let ((ek (conditional-eph-keys conds))
                                           (ev (conditional-eph-vals conds))
                                           (ea (conditional-eph-active conds))
                                           (en (conditional-eph-count conds)))
                                       (declare (type (simple-array (unsigned-byte 64) (*)) ek ev)
                                                (type simple-bit-vector ea) (type fixnum en))
                                       (dotimes (i en)
                                         (when (and (= 1 (sbit ea i))
                                                    (not (iso-word-alive-in-local-pause-p actor rspace model ebits (aref ek i))))
                                           (setf (sbit ea i) 0 (aref ek i) nw (aref ev i) nw))))
                                     (iso-repair-actor-conditionals conds actor rspace model))
                                (%iso-unlock clock)))))
                        (when dlg-r
                          (participant-repair-forwarded dlg-r (collector-model family)
                                                        (slot-value family 'in-header-fwd))))
                   (when sealed-here
                     (iso-finish-dlg-r dlg-r))))
               ;; Finalize all CSet regions belonging strictly to ACTOR (O(cset-count)!).
               (dotimes (i cset-count)
                 (let ((r (region-at cset i)))
                   (setf (svref cset i) nil)
                   (cond
                     ((region-evac-failed-p r)
                      (iso-finalize-local-evac-failed family actor r))
                     ((plusp (region-public-count r))
                      (iso-handoff-mixed-region-to-old family actor r))
                     (t
                      (iso-actor-untrack-region actor r)
                      (release-region rspace r)))))
               ;; If young-count already hits max-local-regions (e.g. max-local-regions = 1),
               ;; allow continuing allocation in evac-young; otherwise leave current-region NIL
               ;; so brand-new objects start in a fresh age=0 young region!
               (when (and (iso-actor-evac-young actor)
                          (>= (slot-value actor 'young-count) (slot-value actor 'max-local-regions)))
                 (setf (iso-actor-current-region actor) (iso-actor-evac-young actor)))
               (setf (iso-actor-evac-young actor) nil)
               (when (slot-value actor 'evac-failed-any)
                 (fill (the simple-bit-vector (slot-value actor 'evac-failed-bits)) 0)
                 (setf (slot-value actor 'evac-failed-any) nil))
               (incf (slot-value actor 'local-collections))
               (when do-major
                 (incf (slot-value actor 'local-major-collections))))))
      (when stop-acquired
        (release-scoped-protection domain stop-owner)))
    (iso-actor-local-collections actor)))

(defun iso-collect-local (family actor actor-roots &key (acquire-stop t) major)
  "Perform an independent actor-local generational GC for ACTOR under a scoped
(:ENTITIES #(actor-id)) stop while unrelated actors remain runnable (zero consing)."
  (%iso-collect-local family actor actor-roots acquire-stop major))

;;; Full GC on ISO-G1: reset actor current-regions AND preserve actor isolation on
;;; purely private :LOCAL regions while cleanly promoting mixed :LOCAL regions to :OLD!
(defmethod collect-major-body :before ((family iso-g1-collector) roots)
  (declare (ignore roots))
  (dolist (actor (iso-actors family))
    (setf (iso-actor-current-region actor) nil
          (iso-actor-current-local-old actor) nil
          (iso-actor-evac-young actor) nil)))

(defmethod collect-major-body :after ((family iso-g1-collector) roots)
  (declare (ignore roots))
  (dolist (actor (iso-actors family))
    (iso-actor-rebuild-owned family actor)))

(defmethod g1-full-gc-region-survived ((family iso-g1-collector) region)
  (if (eq (region-role region) :local)
      (if (plusp (region-public-count region))
          ;; Mixed :LOCAL region surviving Full GC: publish all remaining live starts
          ;; (dead starts were already cleared in step 2) and convert cleanly to :OLD!
          (let* ((rspace (g1-space family))
                 (barrier (g1-barrier-of family))
                 (starts (region-starts region))
                 (pbits (region-public-bits region))
                 (rbase (region-base region))
                 (gshift (region-space-grain-shift rspace)))
            (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                  while idx do
              (when (zerop (sbit pbits idx))
                (incf (iso-barrier-publications barrier)
                      (iso-publish-graph barrier (+ rbase (ash idx gshift))))))
            (setf (region-role region) :old
                  (region-owner-actor region) nil
                  (region-live-bytes region) (region-marked-bytes region))
            (fill pbits 0)
            (setf (region-public-count region) 0))
          ;; Purely private :LOCAL region: PRESERVE actor isolation & ownership!
          (setf (region-live-bytes region) (region-marked-bytes region)))
      (call-next-method)))

;;; Diagnostic verifier: asserts Strong DLG (no public object points to any private object),
;;; no cross-actor private-to-private pointers, no dangling/non-start references,
;;; exact public-bits/public-count integrity, and optional actor root isolation!
(defmethod visit-reference ((v dlg-verifier) owner location)
  (let* ((model (slot-value v 'model))
         (rspace (slot-value v 'rspace))
         (val (load-reference owner location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model val)
      (when (and ptr (<= (allocator-base rspace) dst-addr) (< dst-addr (allocator-limit rspace)))
        (if (not (region-start-p rspace dst-addr))
            ;; Dangling pointer into freed region, cleared start, interior, or :humongous-cont!
            (incf (slot-value v 'violations))
            (let* ((dst-region (region-of rspace dst-addr))
                   (dst-public (region-object-public-p rspace dst-addr)))
              (when (and (slot-value v 'src-public) (not dst-public))
                (incf (slot-value v 'violations)))
              (when (and (not (slot-value v 'src-public)) (not dst-public)
                         (not (eql (slot-value v 'src-actor) (region-owner-actor dst-region))))
                (incf (slot-value v 'violations)))))))
    val))

(defun iso-verify-strong-dlg (family &key actor-roots)
  "Audit the entire heap (and optional ACTOR-ROOTS alist ((actor . roots) ...)) and
return 0 iff Strong DLG, actor isolation, start validity, and public-bit metadata hold."
  (let* ((rspace (g1-space family))
         (regions (region-space-regions rspace))
         (model (collector-model family))
         (gshift (region-space-grain-shift rspace))
         (v (slot-value family 'dlg-verifier)))
    (declare (type simple-vector regions) (type fixnum gshift))
    (setf (slot-value v 'violations) 0)
    (dotimes (i (length regions))
      (let* ((r (svref regions i))
             (role (region-role r)))
        (unless (or (eq role :free) (eq role :humongous-cont))
          (let ((starts (region-starts r))
                (pbits (region-public-bits r))
                (rbase (region-base r)))
            (declare (type simple-bit-vector starts pbits))
            ;; Verify public-bits subset of starts and public-count accuracy on :LOCAL regions.
            (when (eq role :local)
              (let ((pcount 0))
                (declare (type fixnum pcount))
                (loop for idx = (position 1 pbits) then (position 1 pbits :start (1+ idx))
                      while idx do
                  (incf pcount)
                  (when (zerop (sbit starts idx))
                    (incf (slot-value v 'violations))))
                (unless (= pcount (region-public-count r))
                  (incf (slot-value v 'violations)))))
            ;; Zero-closure scan of every live start in R.
            (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
                  while idx do
              (let ((addr (+ rbase (ash idx gshift))))
                (setf (slot-value v 'src-public) (region-object-public-p rspace addr)
                      (slot-value v 'src-actor) (region-owner-actor r))
                (map-object-references model (reference-at model addr) v)))))))
    ;; Optional actor-root isolation audit.
    (dolist (entry actor-roots)
      (let ((actor (car entry))
            (roots (cdr entry)))
        (setf (slot-value v 'src-public) nil
              (slot-value v 'src-actor) (iso-actor-id actor))
        (map-root-references roots v)))
    (slot-value v 'violations)))
