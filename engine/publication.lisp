(in-package #:clamsara.publication)

;;; ---------------------------------------------------------------------------
;;; Collector-Agnostic Publication Barriers: Strong-DLG & DLG-r (<= 10 Slots)
;;; Composes cleanly onto BOTH Iso+G1/Iso+DLG-r AND Claimore+DLG-r!
;;; Zero *-visitor classes, pure downward lexical closures, canonical u64 tables.
;;; ---------------------------------------------------------------------------

(defconstant +dlg-r-guard-color+ 1)

;;; Generic 4-method publication protocol implemented by spaces (region-space, superblock-space).
(defgeneric pub-owner-actor (space address)
  (:documentation "Return owning actor/nursery ID for ADDRESS if private, or NIL if shared/mature."))
(defgeneric pub-object-public-p (space address)
  (:documentation "Return T iff object at ADDRESS is already public/shared."))
(defgeneric pub-mark-public (space address)
  (:documentation "Atomically mark object at ADDRESS public; return T iff transitioned private -> public."))
(defgeneric pub-in-private-p (space address)
  (:documentation "Return T iff ADDRESS lies in an actor/nursery-private allocation."))
(defgeneric pub-promote-value (space model value)
  (:documentation "Optional hook to relocate/publish VALUE when promoted; default returns VALUE."))
(defmethod pub-promote-value (space model value)
  (declare (ignore space model))
  value)

;;; ---------------------------------------------------------------------------
;;; 1. Lock-Free Strong-DLG Eager Publication Barrier (7 Effective Slots)
;;; Uses lock-free claimed preallocated work buffers (0 locks, 0 B consing!).
;;; ---------------------------------------------------------------------------
(defclass strong-dlg-barrier (write-barrier)
  ((space     :initarg :space :reader %sdlg-space)
   (work-pool :type simple-vector :initarg :work-pool :reader %sdlg-work-pool)
   (in-use    :type shared-host-bit-stratum :initarg :in-use :reader %sdlg-in-use)
   (stats     :type (simple-array (unsigned-byte 64) (1))
              :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
              :reader %sdlg-stats)))

(define-atomic-counters (%sdlg-stats 1)
  (strong-dlg-publications :inc %sdlg-inc-pubs))

(defun make-strong-dlg-barrier (space &key (work-capacity 4096) (pool-slots 16))
  (let ((pool (make-array pool-slots)))
    (dotimes (i pool-slots)
      (setf (svref pool i) (make-array work-capacity :element-type '(unsigned-byte 64) :initial-element 0)))
    (make-instance 'strong-dlg-barrier
                   :allocator space :space space
                   :work-pool pool
                   :in-use (make-host-bit-stratum pool-slots :shared-p t))))

(defmethod barrier-covers-p ((b strong-dlg-barrier) (a allocator))
  (eq (barrier-allocator b) a))

(defun %strong-dlg-claim-work (b)
  (let* ((in-use (%sdlg-in-use b))
         (n (stratum-cell-count in-use)))
    (declare (type fixnum n))
    (dotimes (i n nil)
      (when (stratum-test-and-set! in-use i)
        (return i)))))

(defun %strong-dlg-publish-graph (b model root-val)
  (let ((space (%sdlg-space b)))
    (multiple-value-bind (root-addr ptr) (reference-address model root-val)
      (unless (and ptr (pub-in-private-p space root-addr) (not (pub-object-public-p space root-addr)))
        (return-from %strong-dlg-publish-graph (values)))
      (let* ((slot (%strong-dlg-claim-work b))
             (work (if slot
                       (the (simple-array (unsigned-byte 64) (*)) (svref (%sdlg-work-pool b) slot))
                       (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)))
             (top 0)
             (cap (length work)))
        (declare (type (simple-array (unsigned-byte 64) (*)) work) (type fixnum top cap))
        (unwind-protect
             (progn
               (when (pub-mark-public space root-addr)
                 (%sdlg-inc-pubs b)
                 (setf (aref work top) root-addr top (1+ top)))
               (flet ((visit-child (loc)
                        (let ((child (load-reference model loc)))
                          (multiple-value-bind (caddr cptr) (reference-address model child)
                            (when (and cptr (pub-in-private-p space caddr) (pub-mark-public space caddr))
                              (%sdlg-inc-pubs b)
                              (when (>= top cap)
                                (error 'clamsara-error :message "Strong-DLG publication work buffer exhausted"))
                              (setf (aref work top) caddr top (1+ top)))))))
                 (declare (dynamic-extent #'visit-child))
                 (loop while (plusp top) do
                   (decf top)
                   (let ((cur (aref work top)))
                     (declare (type (unsigned-byte 64) cur))
                     (map-object-references model (reference-at model cur) #'visit-child)))))
          (when slot
            (stratum-cas (%sdlg-in-use b) slot 1 0)))))))

(defmethod record-reference-pre-store ((b strong-dlg-barrier) (model object-model) location old-value new-value)
  (declare (ignore old-value))
  (let* ((space (%sdlg-space b))
         (src-addr (reference-location-address model location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
      (when (and ptr (pub-in-private-p space dst-addr))
        (let ((src-owner (pub-owner-actor space src-addr))
              (dst-owner (pub-owner-actor space dst-addr)))
          (when (or (null src-owner)
                    (not (eql src-owner dst-owner))
                    (pub-object-public-p space src-addr))
            (%strong-dlg-publish-graph b model new-value)))))))

(defmethod record-reference-post-store ((b strong-dlg-barrier) (model object-model) location old-value new-value)
  (declare (ignore location old-value new-value))
  (values))

;;; ---------------------------------------------------------------------------
;;; 2. Lock-Free DLG-r Published Root Table (4 Slots — Zero Spin-Locks!)
;;;    state-words: [0]=hwm  [1]=live-count
;;; ---------------------------------------------------------------------------
(defconstant +dlgr-empty+ #xffffffffffffffff)

(defclass dlg-r-published-roots (reference-participant)
  ((addrs       :type (simple-array (unsigned-byte 64) (*)) :initarg :addrs :reader %dlgr-addrs)
   (active      :type shared-host-bit-stratum :initarg :active :reader %dlgr-active)
   (state-words :type (simple-array (unsigned-byte 64) (2))
                :initform (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
                :reader %dlgr-state)))

(defun make-dlg-r-published-roots (&key (capacity 8192))
  (make-instance 'dlg-r-published-roots
                 :addrs (make-array capacity :element-type '(unsigned-byte 64) :initial-element +dlgr-empty+)
                 :active (make-host-bit-stratum capacity :shared-p t)))

(defun %dlgr-hwm (table)
  (let ((v (aref (the (simple-array (unsigned-byte 64) (2)) (%dlgr-state table)) 0)))
    (memory-fence-primitive :acquire)
    (the fixnum v)))

(defun %dlgr-raise-hwm (table min-hwm)
  (declare (type fixnum min-hwm))
  (let ((st (%dlgr-state table)))
    (declare (type (simple-array (unsigned-byte 64) (2)) st))
    (loop
      (let ((old (aref st 0)))
        (when (>= old min-hwm) (return))
        (when (= old (cas-u64-vector st 0 old (the (unsigned-byte 64) min-hwm))) (return))))))

(defun dlg-r-roots-count (table)
  (let ((v (aref (the (simple-array (unsigned-byte 64) (2)) (%dlgr-state table)) 1)))
    (memory-fence-primitive :acquire)
    (the fixnum v)))

(defun %dlgr-find-lock-free (table addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((addrs (%dlgr-addrs table))
        (active (%dlgr-active table))
        (hwm (%dlgr-hwm table)))
    (declare (type (simple-array (unsigned-byte 64) (*)) addrs) (type fixnum hwm))
    (flet ((check-i (i)
             (when (= (aref addrs i) addr)
               (return-from %dlgr-find-lock-free i))))
      (declare (dynamic-extent #'check-i))
      (stratum-map-set-range active 0 hwm #'check-i))
    nil))

(defun dlg-r-roots-contains-p (table addr)
  (declare (type (unsigned-byte 64) addr))
  (not (null (%dlgr-find-lock-free table addr))))

(defun dlg-r-roots-register (table addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((existing (%dlgr-find-lock-free table addr)))
    (when existing (return-from dlg-r-roots-register existing)))
  (let* ((addrs (%dlgr-addrs table))
         (active (%dlgr-active table))
         (cap (length addrs))
         (cursor 0))
    (declare (type (simple-array (unsigned-byte 64) (*)) addrs) (type fixnum cap cursor))
    (loop for cand = (stratum-next-clear active cursor cap) while cand do
      (if (stratum-test-and-set! active (the fixnum cand))
          (progn
            (setf (aref addrs (the fixnum cand)) addr)
            (memory-fence-primitive :release)
            (%dlgr-raise-hwm table (1+ (the fixnum cand)))
            (atomic-inc-u64 (%dlgr-state table) 1)
            (return-from dlg-r-roots-register (the fixnum cand)))
          (setf cursor (1+ (the fixnum cand)))))
    (error 'clamsara-error :message "DLG-r published roots capacity exhausted")))

(defun dlg-r-roots-remove (table addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((slot (%dlgr-find-lock-free table addr)))
    (when slot
      (let ((addrs (%dlgr-addrs table))
            (active (%dlgr-active table)))
        (declare (type (simple-array (unsigned-byte 64) (*)) addrs))
        (when (= addr (cas-u64-vector addrs slot addr +dlgr-empty+))
          (multiple-value-bind (prev won) (stratum-cas active slot 1 0)
            (declare (ignore prev))
            (when won (atomic-dec-u64 (%dlgr-state table) 1)))
          t)))))

(defmethod load-reference ((table dlg-r-published-roots) slot)
  (aref (%dlgr-addrs table) slot))

(defmethod store-reference ((table dlg-r-published-roots) slot value)
  (setf (aref (%dlgr-addrs table) slot) value))

(defmethod participant-seed-roots ((table dlg-r-published-roots) scope fn)
  (let ((addrs (%dlgr-addrs table))
        (hwm (%dlgr-hwm table)))
    (declare (type (simple-array (unsigned-byte 64) (*)) addrs) (type fixnum hwm))
    (flet ((visit (i)
             (let ((a (aref addrs i)))
               (when (and (/= a +dlgr-empty+)
                          (or (null scope) (scope-contains-address-p scope a)))
                 (funcall fn table i)))))
      (declare (dynamic-extent #'visit))
      (stratum-map-set-range (%dlgr-active table) 0 hwm #'visit))))

(defmethod participant-repair-forwarded ((table dlg-r-published-roots) model forwarding)
  (let ((addrs (%dlgr-addrs table))
        (hwm (%dlgr-hwm table)))
    (declare (type (simple-array (unsigned-byte 64) (*)) addrs) (type fixnum hwm))
    (flet ((visit (i)
             (let ((a (aref addrs i)))
               (when (/= a +dlgr-empty+)
                 (let ((ref (reference-at model a)))
                   (multiple-value-bind (target fwd)
                       (if forwarding (forwarding-lookup forwarding ref) (forwarded-address model ref))
                     (when fwd (cas-u64-vector addrs i a target))))))))
      (declare (dynamic-extent #'visit))
      (stratum-map-set-range (%dlgr-active table) 0 hwm #'visit))))

(defmethod participant-retire-dead ((table dlg-r-published-roots) live-p-fn)
  "Lock-free removal of all entries failing LIVE-P-FN (dead or already public) with 0 B consing."
  (let ((addrs (%dlgr-addrs table))
        (active (%dlgr-active table))
        (hwm (%dlgr-hwm table)))
    (declare (type (simple-array (unsigned-byte 64) (*)) addrs) (type fixnum hwm))
    (flet ((visit (i)
             (let ((a (aref addrs i)))
               (when (and (/= a +dlgr-empty+) (not (funcall live-p-fn a)))
                 (when (= a (cas-u64-vector addrs i a +dlgr-empty+))
                   (multiple-value-bind (prev won) (stratum-cas active i 1 0)
                     (declare (ignore prev))
                     (when won (atomic-dec-u64 (%dlgr-state table) 1))))))))
      (declare (dynamic-extent #'visit))
      (stratum-map-set-range active 0 hwm #'visit)))
  (values))

;;; ---------------------------------------------------------------------------
;;; 3. DLG-r Lazy Guard Write Barrier (6 Effective Slots)
;;; Marks private references stored into shared/foreign slots with +DLG-R-GUARD-COLOR+
;;; and records them in DLG-R-PUBLISHED-ROOTS (O(1) — zero transitive trace on store!).
;;; ---------------------------------------------------------------------------
(defclass dlg-r-guard-barrier (write-barrier)
  ((space :initarg :space :reader %dlgr-wb-space)
   (roots :type dlg-r-published-roots :initarg :roots :reader %dlgr-wb-roots)
   (stats :type (simple-array (unsigned-byte 64) (1))
          :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
          :reader %dlgr-wb-stats)))

(define-atomic-counters (%dlgr-wb-stats 1)
  (dlg-r-guard-publications :inc %dlgr-wb-inc-pubs))

(defun make-dlg-r-guard-barrier (space published-roots)
  (make-instance 'dlg-r-guard-barrier
                 :allocator space :space space :roots published-roots))

(defmethod barrier-covers-p ((b dlg-r-guard-barrier) (a allocator))
  (eq (barrier-allocator b) a))

(defmethod barrier-transform-store-value ((b dlg-r-guard-barrier) (model object-model)
                                          location old-value new-value)
  (declare (ignore old-value))
  (let* ((space (%dlgr-wb-space b))
         (src-addr (reference-location-address model location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
      (when (and ptr (pub-in-private-p space dst-addr) (not (pub-object-public-p space dst-addr)))
        (let ((src-owner (pub-owner-actor space src-addr))
              (dst-owner (pub-owner-actor space dst-addr)))
          (when (or (null src-owner)
                    (not (eql src-owner dst-owner))
                    (pub-object-public-p space src-addr))
            (dlg-r-roots-register (%dlgr-wb-roots b) dst-addr)
            (%dlgr-wb-inc-pubs b)
            (return-from barrier-transform-store-value
              (values (with-reference-color model new-value +dlg-r-guard-color+) nil)))))
      (values new-value nil))))

(defmethod record-reference-post-store ((b dlg-r-guard-barrier) (model object-model)
                                        location old-value new-value)
  (declare (ignore location old-value new-value))
  (values))

;;; ---------------------------------------------------------------------------
;;; 4. DLG-r Lazy Read Barrier (8 Effective Slots)
;;; Fast path: 1 bit test on REFERENCE-COLOR == 0 -> immediate return!
;;; Slow path: guards children lazily, marks object public, heals slot via CAS.
;;; ---------------------------------------------------------------------------
(defclass dlg-r-read-barrier (read-barrier)
  ((space  :initarg :space :reader %dlgr-rb-space)
   (roots  :type dlg-r-published-roots :initarg :roots :reader %dlgr-rb-roots)
   (domain :type (or null epoch-domain) :initarg :domain :initform nil :reader %dlgr-rb-domain)
   (stats  :type (simple-array (unsigned-byte 64) (1))
           :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
           :reader %dlgr-rb-stats)))

(define-atomic-counters (%dlgr-rb-stats 1)
  (dlg-r-read-traps :inc %dlgr-rb-inc-traps))

(defun make-dlg-r-read-barrier (space published-roots &key domain)
  (make-instance 'dlg-r-read-barrier
                 :allocator space :space space :roots published-roots :domain domain))

(defmethod barrier-covers-p ((b dlg-r-read-barrier) (a allocator))
  (eq (barrier-allocator b) a))

(defun dlg-r-seal-publication (space model published-roots ref)
  "Lazily publish one guarded REF: guard any private children first, mark REF public,
and return the unguarded reference."
  (multiple-value-bind (addr ptr) (reference-address model ref)
    (unless ptr (return-from dlg-r-seal-publication ref))
    (let ((clean (with-reference-color model ref 0)))
      (when (and (pub-in-private-p space addr) (not (pub-object-public-p space addr)))
        ;; Guard direct private children before publishing parent so no unguarded private ref escapes!
        (map-object-references model clean
          (lambda (child-loc)
            (let ((cval (load-reference-ordered model child-loc :acquire)))
              (multiple-value-bind (caddr cptr) (reference-address model cval)
                (when (and cptr (pub-in-private-p space caddr)
                           (not (pub-object-public-p space caddr))
                           (zerop (reference-color model cval)))
                  (dlg-r-roots-register published-roots caddr)
                  (cas-reference model child-loc cval
                                 (with-reference-color model cval +dlg-r-guard-color+)
                                 :acq-rel))))))
        (pub-mark-public space addr)
        (memory-fence-primitive :release)
        (dlg-r-roots-remove published-roots addr))
      (pub-promote-value space model clean))))

(defmethod barrier-post-load-heal ((b dlg-r-read-barrier) (model object-model) location raw-value)
  (if (zerop (reference-color model raw-value))
      raw-value
      (let* ((space (%dlgr-rb-space b))
             (roots (%dlgr-rb-roots b))
             (healed (dlg-r-seal-publication space model roots raw-value)))
        (%dlgr-rb-inc-traps b)
        (cas-reference model location raw-value healed :acq-rel)
        healed)))
