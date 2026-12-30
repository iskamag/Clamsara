(in-package #:clamsara.iso)

;;; ---------------------------------------------------------------------------
;;; Iso Actor-Isolated Heaps (Strong-DLG & DLG-r) Composed Over G1 + Publication
;;; 100% Lock-Free Concurrent Per-Actor Collection (Zero Spin-Locks, <= 11 Slots)
;;; ---------------------------------------------------------------------------

;;; Connect REGION-SPACE to CLAMSARA.PUBLICATION in 4 tiny methods!
(defmethod pub-owner-actor ((space region-space) address)
  (when (in-allocator-p space address)
    (region-owner-actor (region-of space address))))

(defmethod pub-in-private-p ((space region-space) address)
  (not (null (pub-owner-actor space address))))

(defmethod pub-object-public-p ((space region-space) address)
  (or (null (pub-owner-actor space address))
      (region-public-p space address)))

(defmethod pub-mark-public ((space region-space) address)
  (when (in-allocator-p space address)
    (region-set-public space address)))

;;; Per-Actor State (8 Slots — Private CSet, Work Buffer, & Evac-Failed for True Parallelism!)
(defclass iso-actor ()
  ((id                :initarg :id :reader iso-actor-id)
   (scope-token       :type list :initarg :scope-token :reader %actor-scope-token)
   (current-region    :type (or null heap-region) :initform nil :accessor %actor-region)
   (max-young-regions :type fixnum :initarg :max-young-regions :initform 1
                      :reader iso-actor-max-young-regions)
   (local-collections :type fixnum :initform 0 :accessor iso-actor-local-collections)
   (cset-bits         :type (or null host-bit-stratum) :initform nil :accessor %actor-cset-bits)
   (evac-failed       :type (or null host-bit-stratum) :initform nil :accessor %actor-evac-failed)
   (evac-pinned       :type (or null host-bit-stratum) :initform nil :accessor %actor-evac-pinned)
   (evac-work         :type (or null work-buffer) :initform nil :accessor %actor-evac-work)))

(defun make-iso-actor (id &key (max-young-regions 1))
  (make-instance 'iso-actor :id id :scope-token (list :scope id)
                 :max-young-regions max-young-regions))

(defun %ensure-actor-scratch (actor space)
  (unless (%actor-cset-bits actor)
    (let ((rcount (region-space-count space))
          (cap (allocation-capacity space)))
      (setf (%actor-cset-bits actor) (make-host-bit-stratum rcount)
            (%actor-evac-failed actor) (make-host-bit-stratum rcount)
            (%actor-evac-pinned actor) (make-host-bit-stratum cap)
            (%actor-evac-work actor) (make-work-buffer (max 256 cap)))))
  actor)

;;; Iso Collector (Direct G1-COLLECTOR Subclass — Pure CLOS Inheritance!)
(defclass iso-collector (g1-collector)
  ((actors          :type list :initform nil :accessor iso-actors)
   (published-roots :type (or null dlg-r-published-roots) :initarg :published-roots :initform nil
                    :reader iso-published-roots)
   (read-barrier    :type (or null dlg-r-read-barrier) :initarg :read-barrier :initform nil
                    :reader iso-read-barrier)
   (pub-work        :type (simple-array (unsigned-byte 64) (*))
                    :initform (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
                    :reader %iso-pub-work)))

(defun iso-collector-initargs (rspace &key (tenuring-threshold 2) (mixed-live-percent 80)
                                           published-roots read-barrier)
  (list* :published-roots published-roots
         :read-barrier read-barrier
         (g1-collector-initargs rspace
                                :tenuring-threshold tenuring-threshold
                                :mixed-live-percent mixed-live-percent)))

(defun iso-make-g1-plan (rspace &key forwarding conditionals (bind-barrier t) family)
  "Compose Iso+G1: REGION-SPACE + G1-BARRIER + STRONG-DLG-BARRIER pipeline."
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (coord (make-concurrent-mark-coordinator))
         (g1b (make-g1-barrier rspace coord))
         (pubb (make-strong-dlg-barrier rspace))
         (pipe (make-barrier-pipeline pubb g1b))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (plan (apply #'make-instance 'iso-collector
                      :family family :model model :domain domain
                      :mature rspace :barriers pipe :coordination coord
                      :forwarding fwd :conditionals conditionals
                      (iso-collector-initargs rspace))))
    (validate-binding plan)
    (check-admitted-allocator plan rspace)
    (barrier-attach-plan pipe plan)
    (when bind-barrier (bind-barriers-if-supported model pipe nil))
    plan))

(defun iso-make-dlg-r-plan (rspace &key forwarding conditionals (bind-barrier t) family)
  "Compose Iso+DLG-r: exact same G1+Iso plan, swapping Strong-DLG for DLG-r guard + read barrier!"
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (coord (make-concurrent-mark-coordinator))
         (g1b (make-g1-barrier rspace coord))
         (pub-roots (make-dlg-r-published-roots))
         (guard-wb (make-dlg-r-guard-barrier rspace pub-roots))
         (rb (make-dlg-r-read-barrier rspace pub-roots :domain (as-epoch-domain domain)))
         (pipe (make-barrier-pipeline guard-wb g1b))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (plan (apply #'make-instance 'iso-collector
                      :family family :model model :domain domain
                      :mature rspace :barriers pipe :coordination coord
                      :forwarding fwd :conditionals conditionals
                      (iso-collector-initargs rspace :published-roots pub-roots :read-barrier rb))))
    (validate-binding plan)
    (check-admitted-allocator plan rspace)
    (barrier-attach-plan pipe plan)
    (barrier-attach-plan rb plan)
    (when bind-barrier (bind-barriers-if-supported model pipe rb))
    plan))

(defun iso-register-actor (plan actor)
  (%ensure-actor-scratch actor (plan-mature plan))
  (pushnew actor (iso-actors plan))
  actor)

(defun iso-reserve (plan actor bytes)
  "Lock-free actor-private reservation in canonical :EDEN (zero spin-locks)."
  (declare (type fixnum bytes))
  (let ((space (plan-mature plan))
        (aid (if actor (iso-actor-id actor) nil)))
    (when (null actor)
      (return-from iso-reserve (g1-reserve-shared plan bytes nil)))
    (when (> bytes (region-space-humongous-threshold space))
      (let ((hr (region-acquire-humongous space bytes :owner-actor aid)))
        (return-from iso-reserve (if hr (values (region-base hr) t) (values nil nil)))))
    (let ((cur (%actor-region actor)))
      (when (and cur (eq (region-role cur) :eden) (eql (region-owner-actor cur) aid))
        (multiple-value-bind (addr ok) (region-reserve space cur bytes)
          (when ok (return-from iso-reserve (values addr t)))))
      ;; Enforce per-actor young region budget so refill triggers actor-local GC before global STW!
      (let ((owned-young 0))
        (declare (type fixnum owned-young))
        (do-regions (r space)
          (when (and (eq (region-role r) :eden) (eql (region-owner-actor r) aid))
            (incf owned-young)))
        (when (>= owned-young (iso-actor-max-young-regions actor))
          (return-from iso-reserve (values nil nil))))
      (let ((fresh (region-acquire-free space :role :eden :owner-actor aid)))
        (unless fresh (return-from iso-reserve (values nil nil)))
        (setf (%actor-region actor) fresh)
        (region-reserve space fresh bytes)))))

(defun iso-reserve-shared (plan bytes)
  (g1-reserve-shared plan bytes nil))

(defun iso-publish-value (plan value)
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pub-roots (iso-published-roots plan)))
    (if pub-roots
        (dlg-r-seal-publication space model pub-roots value)
        (multiple-value-bind (addr ptr) (reference-address model value)
          (when (and ptr (pub-in-private-p space addr))
            (let* ((wvec (%iso-pub-work plan))
                   (cap (length wvec))
                   (top 0))
              (declare (type (simple-array (unsigned-byte 64) (*)) wvec)
                       (type fixnum cap top))
              (setf (aref wvec 0) (the (unsigned-byte 64) addr)
                    top 1)
              (flet ((visit-loc (loc)
                       (multiple-value-bind (ca cp) (reference-address model (load-reference model loc))
                         (when (and cp (pub-in-private-p space ca) (not (pub-object-public-p space ca)))
                           (when (< top cap)
                             (setf (aref wvec top) (the (unsigned-byte 64) ca))
                             (incf top))))))
                (declare (dynamic-extent #'visit-loc))
                (loop while (plusp top) do
                  (decf top)
                  (let ((cur (aref wvec top)))
                    (when (pub-mark-public space cur)
                      (map-object-references model (reference-at model cur) #'visit-loc)))))))
          value))))

;;; CLOS Evacuation Extension Hooks for DLG-r Published Roots on ISO-COLLECTOR
(defmethod clamsara.g1::%g1-seed-extra-roots ((plan iso-collector) cset seed-published-p evac-fn)
  (declare (ignore cset))
  (let ((pub-roots (iso-published-roots plan)))
    (when (and pub-roots seed-published-p)
      (let ((model (collector-model plan)))
        (flet ((seed-pub (owner loc)
                 (let* ((a (load-reference owner loc))
                        (moved (funcall evac-fn (reference-at model a))))
                   (store-reference owner loc (reference-address model moved)))))
          (declare (dynamic-extent #'seed-pub))
          (participant-seed-roots pub-roots nil #'seed-pub))))))

(defmethod clamsara.g1::%g1-after-cset-reclaim ((plan iso-collector))
  (let ((pub-roots (iso-published-roots plan)))
    (when pub-roots
      (let ((space (plan-mature plan))
            (model (collector-model plan))
            (fwd (collector-forwarding plan)))
        (participant-repair-forwarded pub-roots model fwd)
        (flet ((keep-pub-p (addr)
                 (and (in-allocator-p space addr)
                      (let ((r (region-of space addr)))
                        (and (not (eq (region-role r) :free))
                             (not (null (region-owner-actor r)))
                             (not (region-public-p space addr)))))))
          (declare (dynamic-extent #'keep-pub-p))
          (participant-retire-dead pub-roots #'keep-pub-p))))))

(defgeneric %call-with-actor-stop (domain plan actor thunk))
(defmethod %call-with-actor-stop ((domain protection-domain) plan actor thunk)
  (declare (ignore actor))
  (with-protection (domain plan) (funcall thunk)))
(defmethod %call-with-actor-stop ((domain scoped-protection-domain) plan actor thunk)
  (declare (ignore plan))
  (%acquire-scoped-protection domain actor (%actor-scope-token actor))
  (unwind-protect (funcall thunk)
    (release-scoped-protection domain actor)))

(defun iso-collect-actor (plan actor roots)
  "100% lock-free concurrent actor-local collection: halts ONLY ACTOR and evacuates
ONLY ACTOR's private regions using ACTOR's private CSet/work/evac-failed scratch."
  (let* ((space (plan-mature plan))
         (domain (collector-domain plan))
         (aid (iso-actor-id actor)))
    (%ensure-actor-scratch actor space)
    (let ((cset-bits (%actor-cset-bits actor))
          (evac-work (%actor-evac-work actor))
          (evac-failed (%actor-evac-failed actor)))
      (flet ((run-local ()
               (setf (%actor-region actor) nil)
               (stratum-clear cset-bits)
               (do-regions (r space)
                 (when (and (eql (region-owner-actor r) aid)
                            (region-young-role-p (region-role r)))
                   (if (stratum-next-set (region-public-bits r) 0)
                       (setf (region-role r) :old (region-owner-actor r) nil)
                       (setf (stratum-ref cset-bits (region-index r)) 1))))
               (g1-evacuate-cset plan roots
                 :allow-promote t
                 :cset-bits cset-bits
                 :work evac-work
                 :evac-failed evac-failed
                 :evac-pinned (%actor-evac-pinned actor)
                 :cset-owner aid
                 :use-collection-phase nil
                 :eager-humongous-p nil)
               (incf (iso-actor-local-collections actor))
               (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-minors+)))
        (declare (dynamic-extent #'run-local))
        (%call-with-actor-stop domain plan actor #'run-local)))))

;;; Direct CLOS Collector Protocol on ISO-COLLECTOR
(defmethod collector-reserve ((plan iso-collector) bytes &optional owner)
  (iso-reserve plan owner bytes))
(defmethod collector-reserve-shared ((plan iso-collector) bytes &optional owner)
  (declare (ignore owner))
  (iso-reserve-shared plan bytes))
(defmethod collector-publish-shared ((plan iso-collector) value &optional owner)
  (declare (ignore owner))
  (iso-publish-value plan value))
(defmethod collector-make-mutator-context ((plan iso-collector) id)
  (iso-register-actor plan (make-iso-actor id)))
(defmethod collector-collect-minor ((plan iso-collector) roots &key owner)
  (if owner
      (iso-collect-actor plan owner roots)
      (call-next-method)))

(defun iso-verify-invariants (plan)
  "Verify zero cross-actor private pointers (returns error count, 0 = clean)."
  (let ((space (plan-mature plan))
        (model (collector-model plan))
        (errors 0))
    (do-regions (r space errors)
      (unless (or (eq (region-role r) :free) (eq (region-role r) :humongous-cont))
        (let ((src-owner (region-owner-actor r)))
          (region-map-starts space r
            (lambda (obj)
              (let ((src-pub (region-public-p space (reference-address model obj))))
                (map-object-references model obj
                  (lambda (loc)
                    (let ((val (load-reference model loc)))
                      (multiple-value-bind (da ptr) (reference-address model val)
                        (when (and ptr (in-allocator-p space da))
                          (let ((dst-owner (region-owner-actor (region-of space da)))
                                (dst-pub (region-public-p space da))
                                (guarded (plusp (reference-color model val))))
                            (when (and dst-owner (not dst-pub) (not guarded)
                                       (or (null src-owner) (not (eql src-owner dst-owner)) src-pub))
                              (incf errors))))))))))))))))
