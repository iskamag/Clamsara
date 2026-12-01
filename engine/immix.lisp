(in-package #:clamsara)

;;; An Immix inventory is a start bitmap, not one host object per allocation.
;;; Extents may cross lines but never blocks. Whole free line runs are leased
;;; to a bump cursor; unused suffixes return at the next protected sweep.
(defclass immix-allocator (allocator)
  ((grain :type (and fixnum (integer 1 *)) :initarg :grain :reader immix-grain)
   (grain-shift :type (and fixnum (integer 0 *)) :initarg :grain-shift)
   (grain-mask :type (and fixnum (integer 0 *)) :initarg :grain-mask)
   (line-size :type (and fixnum (integer 1 *)) :initarg :line-size :reader immix-line-size)
   (line-shift :type (and fixnum (integer 0 *)) :initarg :line-shift)
   (line-mask :type (and fixnum (integer 0 *)) :initarg :line-mask)
   (block-size :type (and fixnum (integer 1 *)) :initarg :block-size :reader immix-block-size)
   (block-shift :type (and fixnum (integer 0 *)) :initarg :block-shift)
   (per-block-lines :type (and fixnum (integer 1 *)) :initarg :per-block-lines)
   (per-block-shift :type (and fixnum (integer 0 *)) :initarg :per-block-shift)
   (starts :type simple-bit-vector :initarg :starts)
   (lines :type simple-bit-vector :initarg :lines)
   (live-lines :type simple-bit-vector :initarg :live-lines)
   (candidates :type simple-bit-vector :initarg :candidates)
   (cursor :type (and fixnum (integer 0 *)) :initform 0)
   (end :type (and fixnum (integer 0 *)) :initform 0)
   ;; A search for HOLE-HINT-BYTES stopped at HOLE-HINT; no run of that length
   ;; exists earlier, so only requests at least that large may resume there.
   (hole-hint :type (and fixnum (integer 0 *)) :initform 0)
   (hole-hint-bytes :type (and fixnum (integer 0 *)) :initform 0)))

(defun make-immix-allocator (model base limit &key (grain (max 16 (allocation-quantum model)))
                                                 (line-size 256) (block-size 32768) requests)
  (validate-extent model base limit)
  (unless (and (power-of-two-p grain) (power-of-two-p line-size) (power-of-two-p block-size)
               (<= (allocation-quantum model) grain line-size block-size)
               (zerop (mod base block-size)) (zerop (mod (- limit base) block-size)))
    (error "Invalid Immix grain, line, or block geometry"))
  (let ((language (or requests (make-quantized-requests grain grain block-size)))
        (grain-shift (power-of-two-shift grain))
        (line-shift (power-of-two-shift line-size))
        (block-shift (power-of-two-shift block-size)))
    (unless (and (eq t (requests-aligned-p language grain))
                 (<= (request-maximum language) block-size))
      (error "Immix requests must preserve start grain and fit one block"))
    (flet ((bits (n) (make-array n :element-type 'bit :initial-element 0)))
      (admit-allocator
       (make-instance 'immix-allocator :model model :base base :limit limit :requests language
                      :grain grain :grain-shift grain-shift :grain-mask (1- grain)
                      :line-size line-size :line-shift line-shift :line-mask (1- line-size)
                      :block-size block-size :block-shift block-shift
                      :per-block-lines (ash block-size (- line-shift))
                      :per-block-shift (- block-shift line-shift)
                      :starts (bits (exact-stride-index limit base grain))
                      :lines (bits (exact-stride-index limit base line-size))
                      :live-lines (bits (exact-stride-index limit base line-size))
                      :candidates (bits (exact-stride-index limit base block-size)))))))

(defmethod allocator-start-stride ((allocator immix-allocator)) (immix-grain allocator))
(defmethod allocation-capacity ((allocator immix-allocator))
  (length (slot-value allocator 'starts)))
(defmethod allocator-reclaimable-p ((allocator immix-allocator)) t)
(defmethod make-pending-storage ((allocator immix-allocator))
  ;; One gray bit per possible start, not a host vector of NIL entries.
  (make-region-pending (vector allocator)))

(defun immix-start-index (allocator address)
  (declare (type fixnum address))
  (exact-shift-index address (allocator-base allocator)
                     (slot-value allocator 'grain-shift) (slot-value allocator 'grain-mask)))
(defun immix-block-index (allocator address)
  (declare (type fixnum address))
  (ash (- address (allocator-base allocator)) (- (the fixnum (slot-value allocator 'block-shift)))))
(defun immix-current-start-p (allocator address)
  (declare (type fixnum address))
  (shift-start-p (slot-value allocator 'starts)
                 (allocator-base allocator) (allocator-limit allocator)
                 (slot-value allocator 'grain-shift) (slot-value allocator 'grain-mask) address))

(defmethod allocator-start-p ((allocator immix-allocator) address)
  (immix-current-start-p allocator address))

(defun immix-hole (allocator lines bytes candidates hint hint-bytes)
  "Read-only search for a block-bounded free run of BYTES.
Return start, stop, next-hint, next-hint-bytes; failure changes neither
inventory nor allocation cursor. Resuming at HINT is sound only for requests
at least HINT-BYTES, which found no fitting run before it."
  (let* ((line-shift (slot-value allocator 'line-shift))
         (per-block-shift (slot-value allocator 'per-block-shift))
         (cursor (if (<= hint-bytes bytes) hint 0)))
    (declare (type simple-bit-vector lines) (type fixnum line-shift per-block-shift bytes cursor))
    ;; Search packed ranges rather than revisiting each occupied line on every
    ;; lease. Free runs still stop at block boundaries, even across two empty
    ;; blocks, and undersized earlier holes remain available to smaller requests.
    (loop for start = (position 0 lines :start cursor) while start do
      (let* ((block (ash start (- per-block-shift)))
             (end (ash (1+ block) per-block-shift)))
        (declare (type fixnum block end))
        (setf cursor end)
        (when (or (null candidates) (zerop (sbit (the simple-bit-vector candidates) block)))
          (let ((stop (or (position 1 lines :start start :end end) end)))
            (declare (type fixnum stop))
            (when (>= (ash (- stop start) line-shift) bytes)
              (return-from immix-hole (values start stop start bytes)))
            (setf cursor stop)))))
    (values nil nil (length lines) bytes)))

(defmethod reserve ((allocator immix-allocator) bytes &optional owner)
  (require-access (allocator-domain allocator) owner)
  (unless (eq t (allocation-request-valid-p allocator bytes)) (error "Invalid Immix extent"))
  (when (> bytes (- (slot-value allocator 'end) (slot-value allocator 'cursor)))
    (multiple-value-bind (run-start run-end hint hint-bytes)
        (immix-hole allocator (slot-value allocator 'lines) bytes (slot-value allocator 'candidates)
                    (slot-value allocator 'hole-hint) (slot-value allocator 'hole-hint-bytes))
      (setf (slot-value allocator 'hole-hint) hint
            (slot-value allocator 'hole-hint-bytes) hint-bytes)
      (unless run-start (return-from reserve (values nil nil)))
      (fill (the simple-bit-vector (slot-value allocator 'lines)) 1 :start run-start :end run-end)
      (setf (slot-value allocator 'cursor) (+ (allocator-base allocator) (* run-start (immix-line-size allocator)))
            (slot-value allocator 'end) (+ (allocator-base allocator) (* run-end (immix-line-size allocator))))))
  (let ((address (slot-value allocator 'cursor)))
    (setf (sbit (slot-value allocator 'starts) (immix-start-index allocator address)) 1)
    (incf (slot-value allocator 'cursor) bytes)
    (incf (slot-value allocator 'count))
    (values address t)))

(defmethod next-allocated ((allocator immix-allocator) cursor)
  (let ((index (position 1 (the simple-bit-vector (slot-value allocator 'starts))
                         :start (ceiling (- cursor (allocator-base allocator)) (immix-grain allocator)))))
    (if index
        (let ((address (+ (allocator-base allocator) (* index (immix-grain allocator)))))
          (values (reference-at (allocator-model allocator) address) (+ address (immix-grain allocator)) t))
        (values nil (allocator-limit allocator) nil))))

(defgeneric moving-marks-cover-p (marks allocator)
  (:documentation "Cold exact-T proof for optional movement in ALLOCATOR.
Besides ordinary coverage, marks must remain queryable at forwarded source
starts and those sources must remain unmarked after INSTALL-FORWARDING.
Copied destinations must support clearing/marking through this same provider.
Address coverage alone is insufficient for representation-owned header bits."))
(defmethod moving-marks-cover-p ((marks mark-storage) (allocator allocator)) nil)
(defmethod moving-marks-cover-p ((marks bit-marks) (allocator immix-allocator))
  (marks-cover-p marks allocator))

(defun immix-mark-live-lines (allocator marks &optional reclaim)
  "Build retained lines; optionally remove dead starts in the same inventory walk."
  (let ((lines (slot-value allocator 'live-lines)) (starts (slot-value allocator 'starts))
        (model (allocator-model allocator)) (base (allocator-base allocator))
        (grain-shift (slot-value allocator 'grain-shift))
        (line-shift (slot-value allocator 'line-shift))
        (line-mask (slot-value allocator 'line-mask)) (count 0))
    (declare (type simple-bit-vector lines starts)
             (type fixnum base grain-shift line-shift line-mask count))
    (fill lines 0)
    ;; Enumerate the provider's authoritative starts, skipping empty ranges.
    ;; Never read the overwritten extent of an unmarked forwarded source.
    (loop for index = (position 1 starts) then (position 1 starts :start (1+ index))
          while index do
      (let ((address (+ base (ash index grain-shift))))
        (declare (type fixnum address))
        (if (marked-p marks address)
            (let* ((reference (reference-at model address))
                   (span (object-span model reference))
                   (offset (- address base)))
              (declare (type fixnum span offset))
              (incf count)
              (fill lines 1 :start (ash offset (- line-shift))
                            :end (ash (+ offset span line-mask) (- line-shift))))
            (when reclaim (setf (sbit starts index) 0)))))
    (when reclaim (setf (slot-value allocator 'count) count))
    lines))

(defun immix-promotion-fits-p (allocator source source-marks owner &optional retained-marks)
  "Exact protected dry run of marked SOURCE allocations in inventory order.
With RETAINED-MARKS, plan after reclaiming unmarked mature allocations;
otherwise include the current bump suffix and free lines. Execution must
perform the same reclamation (if requested), then promote this population
in this inventory order before optional allocation.
Only allocator-owned scratch changes. No payload, roots or inventory change."
  (require-protection (allocator-domain allocator) owner)
  (unless (and (not (eq allocator source))
               (eq (allocator-model allocator) (allocator-model source))
               (marks-cover-p source-marks source)
               (or (null retained-marks) (marks-cover-p retained-marks allocator)))
    (error "Promotion planning requires one protected model and covered source/retained marks"))
  ;; An empty source has no placement demand; do not rebuild the mature map.
  (when (zerop (allocated-count source)) (return-from immix-promotion-fits-p t))
  (let* ((lines (if retained-marks (immix-mark-live-lines allocator retained-marks)
                    (replace (slot-value allocator 'live-lines) (slot-value allocator 'lines))))
         (model (allocator-model source))
         (remaining (if retained-marks 0 (- (slot-value allocator 'end) (slot-value allocator 'cursor))))
         (hint (if retained-marks 0 (slot-value allocator 'hole-hint)))
         (hint-bytes (if retained-marks 0 (slot-value allocator 'hole-hint-bytes)))
         (cursor (allocator-base source)))
    (loop
      (multiple-value-bind (reference address next present)
          (next-marked-object source-marks source cursor)
        (declare (ignore address))
        (unless present (return t))
        (setf cursor next)
        (let ((bytes (object-span model reference)))
          (unless (eq t (allocation-request-valid-p allocator bytes))
            (return nil))
          (when (> bytes remaining)
            (multiple-value-bind (run-start run-end next-hint next-hint-bytes)
                (immix-hole allocator lines bytes
                            (unless retained-marks (slot-value allocator 'candidates))
                            hint hint-bytes)
              (setf hint next-hint hint-bytes next-hint-bytes)
              (unless run-start (return nil))
              (fill (the simple-bit-vector lines) 1 :start run-start :end run-end)
              (setf remaining (* (- run-end run-start) (immix-line-size allocator)))))
          (decf remaining bytes))))))

(defun seal-immix (allocator)
  (setf (slot-value allocator 'cursor) 0 (slot-value allocator 'end) 0
        (slot-value allocator 'hole-hint) 0 (slot-value allocator 'hole-hint-bytes) 0))

(defmethod reclaim-unmarked ((allocator immix-allocator) marks owner)
  (require-protection (allocator-domain allocator) owner)
  (let ((live-lines (immix-mark-live-lines allocator marks t))
        (base (allocator-base allocator)))
    (declare (type simple-bit-vector live-lines) (type fixnum base))
    ;; Representation-owned side data need only retire before these lines are
    ;; reused. Garbage sharing a live line is not offered for allocation.
    (let ((cursor 0) (size (immix-line-size allocator)))
      (declare (type fixnum cursor size))
      (loop for start = (position 0 live-lines :start cursor) while start do
        (setf cursor (or (position 1 live-lines :start start) (length live-lines)))
        (retire-region (allocator-model allocator) (+ base (* start size)) (+ base (* cursor size)))))
    (replace (slot-value allocator 'lines) live-lines)
    (fill (slot-value allocator 'candidates) 0)
    (seal-immix allocator)))

(defgeneric select-evacuation-candidates (allocator owner)
  (:documentation "Protected preparation of optional evacuation. Preserve current
objects and exclude candidate blocks from subsequent destination reservations.
Batch reclamation resets candidates. Policy may select none."))
(defgeneric evacuation-candidate-p (allocator address)
  (:documentation "Whether a current object is in a selected evacuation source."))
(defmethod evacuation-candidate-p ((allocator immix-allocator) address)
  (= 1 (sbit (slot-value allocator 'candidates) (immix-block-index allocator address))))
(defmethod select-evacuation-candidates ((allocator immix-allocator) owner)
  ;; A deliberately simple, replaceable policy: evacuate partially occupied
  ;; blocks with at most half their lines used. No dedicated reserve is held.
  (require-protection (allocator-domain allocator) owner)
  (seal-immix allocator)
  (let* ((lines (slot-value allocator 'lines)) (candidates (slot-value allocator 'candidates))
         (per-block (truncate (immix-block-size allocator) (immix-line-size allocator)))
         (selected 0))
    ;; This is packed storage already; retaining its type lets the compiler
    ;; count words rather than dispatching a general sequence read per bit.
    (declare (type simple-bit-vector lines candidates) (type fixnum per-block selected))
    (dotimes (block (length candidates) selected)
      (let* ((used (count 1 lines :start (* block per-block) :end (* (1+ block) per-block)))
             (pick (<= 1 used (floor per-block 2))))
        (setf (sbit candidates block) (if pick 1 0))
        (when pick (incf selected))))))

(defgeneric evacuation-permitted-p (model reference)
  (:documentation "Protected mature-object mobility predicate; NIL pins in place.
Nursery allocations of GenImmix must be movable until their first promotion."))
(defmethod evacuation-permitted-p ((model object-model) reference)
  (declare (ignore reference)) t)

;;; Region dirtiness is conservative; one epoch suffices when a successful
;;; minor retires the entire nursery. Both providers share the same protocol.
(defclass immix-region-barrier (dirty-object-barrier)
  ((dirty :type simple-bit-vector :initarg :dirty)
   (size :type (and fixnum (integer 1 *)) :initarg :size)
   (size-shift :type (and fixnum (integer 0 *)) :initarg :size-shift)))
(defclass immix-block-barrier (immix-region-barrier) ())
(defclass immix-line-barrier (immix-region-barrier) ())

(defun make-immix-region-barrier (class allocator size)
  (make-instance class :allocator allocator :size size
                 :size-shift (power-of-two-shift size)
                 :dirty (make-array (allocator-slot-count allocator size)
                                    :element-type 'bit :initial-element 0)))
(defun make-immix-block-barrier (allocator)
  (make-immix-region-barrier 'immix-block-barrier allocator (immix-block-size allocator)))
(defun make-immix-line-barrier (allocator)
  (make-immix-region-barrier 'immix-line-barrier allocator (immix-line-size allocator)))
(defmethod barrier-covers-p ((barrier immix-region-barrier) (allocator immix-allocator))
  (let ((size (slot-value barrier 'size)))
    (and (eq (barrier-allocator barrier) allocator)
         (power-of-two-p size) (<= (immix-grain allocator) size (immix-block-size allocator))
         (= (length (slot-value barrier 'dirty))
            (allocator-slot-count allocator size)))))
(defmethod initialize-write-barrier ((barrier immix-region-barrier))
  ;; Include stores predating attachment, even in partially live regions.
  (fill (the simple-bit-vector (slot-value barrier 'dirty)) 1))
(defmethod remember-store ((barrier immix-region-barrier) address)
  (declare (type fixnum address))
  (let ((allocator (barrier-allocator barrier)))
    (when (in-allocator-p allocator address)
      (setf (sbit (the simple-bit-vector (slot-value barrier 'dirty))
                  (ash (- address (allocator-base allocator))
                       (- (the fixnum (slot-value barrier 'size-shift))))) 1))))
(defmethod clear-dirty-objects ((barrier immix-region-barrier))
  (fill (the simple-bit-vector (slot-value barrier 'dirty)) 0))
(defmethod map-dirty-objects ((barrier immix-region-barrier) visitor)
  "Scan current objects overlapping dirty regions, once per invocation."
  (let* ((allocator (barrier-allocator barrier)) (model (allocator-model allocator))
         (dirty (slot-value barrier 'dirty)) (starts (slot-value allocator 'starts))
         (base (allocator-base allocator)) (grain (immix-grain allocator))
         (size (slot-value barrier 'size)) (per-region (truncate size grain))
         (per-block (truncate (immix-block-size allocator) grain))
         (cursor 0) (scanned-through 0))
    (declare (type simple-bit-vector dirty starts)
             (type fixnum base grain size per-region per-block cursor scanned-through))
    (loop for first = (position 1 dirty :start cursor) while first do
      (setf cursor (or (position 0 dirty :start first) (length dirty)))
      (let* ((start (* first per-region)) (end (* cursor per-region))
             ;; Objects may begin on an earlier line, but never in an earlier
             ;; block. Consult authoritative starts, never interior/stale data.
             (previous (position 1 starts :from-end t
                                 :start (* (floor start per-block) per-block) :end start)))
        (when (and previous (>= previous scanned-through))
          (let* ((address (+ base (* previous grain))) (reference (reference-at model address)))
            (when (> (+ address (object-span model reference)) (+ base (* first size)))
              (scan-object visitor reference)
              (setf scanned-through (1+ previous)))))
        (loop for index = (position 1 starts :start (max start scanned-through) :end end)
                then (position 1 starts :start (1+ index) :end end)
              while index do
          (scan-object visitor (reference-at model (+ base (* index grain))))
          (setf scanned-through (1+ index)))))))
