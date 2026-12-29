(in-package #:clamsara.iso)

;;; ---------------------------------------------------------------------------
;;; Iso Actor-Isolated Heaps (Strong-DLG & DLG-r) Composed Over G1 + Publication
;;; Zero monoliths, zero visitors, <= 9 slots per component!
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

;;; Per-Actor State (6 Slots)
(defclass iso-actor ()
  ((id                :initarg :id :reader iso-actor-id)
   (scope-token       :type list :initarg :scope-token :reader %actor-scope-token)
   (current-region    :type (or null heap-region) :initform nil :accessor %actor-region)
   (max-young-regions :type fixnum :initarg :max-young-regions :initform 1
                      :reader iso-actor-max-young-regions)
   (lock              :type (simple-array (unsigned-byte 64) (1))
                      :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                      :reader %actor-lock)
   (local-collections :type fixnum :initform 0 :accessor iso-actor-local-collections)))

(defun make-iso-actor (id &key (max-young-regions 1))
  (make-instance 'iso-actor :id id :scope-token (list :scope id)
                 :max-young-regions max-young-regions))

;;; Iso Policy (inherits G1-POLICY 6 + 4 = 10 Effective Slots)
(defclass iso-policy (g1-policy)
  ((actors          :type list :initform nil :accessor iso-policy-actors)
   (published-roots :type (or null dlg-r-published-roots) :initarg :published-roots :initform nil
                    :reader iso-policy-published-roots)
   (read-barrier    :type (or null dlg-r-read-barrier) :initarg :read-barrier :initform nil
                    :reader iso-policy-read-barrier)
   (pub-work        :type (simple-array (unsigned-byte 64) (*))
                    :initform (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
                    :reader %iso-pub-work)))

(defun make-iso-policy (rspace &key (tenuring-threshold 2) (mixed-live-percent 80)
                                    published-roots read-barrier)
  (let ((rcount (region-space-count rspace)))
    (make-instance 'iso-policy
                   :evac-failed (make-host-bit-stratum rcount)
                   :humongous-ref (make-host-bit-stratum rcount)
                   :evac-work (make-work-buffer (max 256 (allocation-capacity rspace)))
                   :tenuring-threshold tenuring-threshold
                   :mixed-live-percent mixed-live-percent
                   :published-roots published-roots
                   :read-barrier read-barrier)))

(defun iso-make-g1-plan (rspace &key forwarding conditionals (bind-barrier t) family)
  "Compose Iso+G1: REGION-SPACE + G1-BARRIER + STRONG-DLG-BARRIER pipeline."
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (coord (make-concurrent-mark-coordinator))
         (g1b (make-g1-barrier rspace coord))
         (pubb (make-strong-dlg-barrier rspace))
         (pipe (make-barrier-pipeline pubb g1b))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (pol (make-iso-policy rspace))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature rspace :barriers pipe :coordination coord
                              :forwarding fwd :conditionals conditionals :policy pol)))
    (validate-binding plan)
    (check-admitted-allocator plan rspace)
    (setf (barrier-collector pipe) plan)
    (when (and bind-barrier (typep model 'remembering-model) (null (model-write-barrier model)))
      (bind-write-barrier model pipe))
    plan))

(defun iso-make-dlg-r-plan (rspace &key forwarding conditionals (bind-barrier t) family)
  "Compose Iso+DLG-r: exact same G1+Iso plan, swapping Strong-DLG for DLG-r guard + read barrier!"
  (let* ((model (allocator-model rspace))
         (domain (allocator-domain rspace))
         (coord (make-concurrent-mark-coordinator))
         (g1b (make-g1-barrier rspace coord))
         (pub-roots (make-dlg-r-published-roots))
         (guard-wb (make-dlg-r-guard-barrier rspace pub-roots))
         (rb (make-dlg-r-read-barrier rspace pub-roots
                                      :domain (when (typep domain 'epoch-domain) domain)))
         (pipe (make-barrier-pipeline guard-wb g1b))
         (fwd (or forwarding (make-in-header-forwarding model)))
         (pol (make-iso-policy rspace :published-roots pub-roots :read-barrier rb))
         (plan (make-instance 'collector-plan
                              :family family :model model :domain domain
                              :mature rspace :barriers pipe :coordination coord
                              :forwarding fwd :conditionals conditionals :policy pol)))
    (validate-binding plan)
    (check-admitted-allocator plan rspace)
    (setf (barrier-collector pipe) plan
          (barrier-collector rb) plan)
    (when (and bind-barrier (typep model 'remembering-model))
      (when (null (model-write-barrier model)) (bind-write-barrier model pipe))
      (when (null (model-read-barrier model)) (bind-read-barrier model rb)))
    plan))

(defun iso-register-actor (plan actor)
  (let ((pol (plan-policy plan)))
    (pushnew actor (iso-policy-actors pol))
    actor))

(defun iso-reserve (plan actor bytes)
  (declare (type fixnum bytes))
  (let ((space (plan-mature plan))
        (aid (if actor (iso-actor-id actor) nil)))
    (when (null actor)
      (return-from iso-reserve (g1-reserve-shared plan bytes nil)))
    (when (> bytes (region-space-humongous-threshold space))
      (let ((hr (region-acquire-humongous space bytes :owner-actor aid)))
        (return-from iso-reserve (if hr (values (region-base hr) t) (values nil nil)))))
    (with-spin-lock ((%actor-lock actor))
      (let ((cur (%actor-region actor)))
        (when (and cur (eq (region-role cur) :young) (eql (region-owner-actor cur) aid))
          (multiple-value-bind (addr ok) (region-reserve space cur bytes)
            (when ok (return-from iso-reserve (values addr t)))))
        ;; Enforce per-actor young region budget so refill triggers actor-local GC before global STW!
        (let ((owned-young 0))
          (declare (type fixnum owned-young))
          (do-regions (r space)
            (when (and (eq (region-role r) :young) (eql (region-owner-actor r) aid))
              (incf owned-young)))
          (when (>= owned-young (iso-actor-max-young-regions actor))
            (return-from iso-reserve (values nil nil))))
        (let ((fresh (region-acquire-free space :role :young :owner-actor aid)))
          (unless fresh (return-from iso-reserve (values nil nil)))
          (setf (%actor-region actor) fresh)
          (region-reserve space fresh bytes))))))

(defun iso-reserve-shared (plan bytes)
  (g1-reserve-shared plan bytes nil))

(defun iso-publish-value (plan value)
  (let* ((space (plan-mature plan))
         (model (collector-model plan))
         (pol (plan-policy plan))
         (pub-roots (iso-policy-published-roots pol)))
    (if pub-roots
        (dlg-r-seal-publication space model pub-roots value)
        (multiple-value-bind (addr ptr) (reference-address model value)
          (when (and ptr (pub-in-private-p space addr))
            ;; Trigger Strong-DLG publication cleanly via preallocated u64 work stack (0.0 B consing!)
            (let* ((wvec (%iso-pub-work pol))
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
  "Scoped actor-local collection halting ONLY ACTOR (no global STW, 0.0 B consing!)."
  (let* ((space (plan-mature plan))
         (domain (collector-domain plan))
         (pol (plan-policy plan))
         (aid (iso-actor-id actor))
         (pub-roots (iso-policy-published-roots pol)))
    (flet ((run-local ()
             (setf (%actor-region actor) nil)
             (g1-clear-cset-flags space)
             (do-regions (r space)
               (when (and (eql (region-owner-actor r) aid)
                          (member (region-role r) '(:young :survivor)))
                 (if (stratum-next-set (region-public-bits r) 0)
                     (setf (region-role r) :old (region-owner-actor r) nil)
                     (setf (region-in-cset-p r) t))))
             (g1-evacuate-cset plan roots
               :allow-promote t
               :published-roots pub-roots)
             (incf (iso-actor-local-collections actor))
             (clamsara::%stat-inc (plan-stats plan) clamsara::+cstat-minors+)))
      (declare (dynamic-extent #'run-local))
      (flet ((run-phased () (call-in-collection-phase plan #'run-local)))
        (declare (dynamic-extent #'run-phased))
        (%call-with-actor-stop domain plan actor #'run-phased)))))

;;; Pure CLOS Policy Double-Dispatch for ISO-POLICY
(defmethod policy-reserve ((pol iso-policy) plan bytes owner)
  (declare (ignore pol))
  (iso-reserve plan owner bytes))
(defmethod policy-reserve-shared ((pol iso-policy) plan bytes owner)
  (declare (ignore pol owner))
  (iso-reserve-shared plan bytes))
(defmethod policy-publish-shared ((pol iso-policy) plan value owner)
  (declare (ignore pol owner))
  (iso-publish-value plan value))
(defmethod policy-make-mutator-context ((pol iso-policy) plan id)
  (declare (ignore pol))
  (iso-register-actor plan (make-iso-actor id)))
(defmethod policy-collect-minor ((pol iso-policy) plan roots &key owner)
  (declare (ignore pol))
  (if owner
      (iso-collect-actor plan owner roots)
      (g1-collect-young plan roots)))
(defmethod policy-collect-major ((pol iso-policy) plan roots)
  (g1-collect-full plan roots :published-roots (iso-policy-published-roots pol)))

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
