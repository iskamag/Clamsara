(in-package #:clamsara)

;;; This family uses region age, not a universal object-age field: Eden
;;; survivors enter survivor-to; previous survivor-from objects promote.

(defclass remembering-model (object-model)
  ((cards :initform nil)))

;;; A sparse hierarchy has one summary bit per nonempty child word. Both the
;;; leaves and summaries use fixnum-width words: no bignum allocation is needed
;;; to update or find a bit. Empty traversal reads only the root word.
(defconstant +card-word-bits+ (min 32 (integer-length most-positive-fixnum)))
(defclass card-level ()
  ((words :initarg :words) (parent :initform nil) (child :initarg :child)))
(defclass card-set ()
  ((capacity :initarg :capacity) (leaf :initarg :leaf) (root :initarg :root)))

(defun make-card-set (capacity)
  (let* ((leaf (make-instance 'card-level :child nil
                              :words (make-array (ceiling capacity +card-word-bits+)
                                                 :element-type `(unsigned-byte ,+card-word-bits+)
                                                 :initial-element 0)))
         (root leaf))
    (loop while (> (length (slot-value root 'words)) 1)
          do (let ((parent (make-instance 'card-level :child root
                                         :words (make-array (ceiling (length (slot-value root 'words))
                                                                    +card-word-bits+)
                                                            :element-type `(unsigned-byte ,+card-word-bits+)
                                                            :initial-element 0))))
               (setf (slot-value root 'parent) parent root parent)))
    (make-instance 'card-set :capacity capacity :leaf leaf :root root)))

(defun card-level-set (level index value)
  (multiple-value-bind (word-index bit-index) (floor index +card-word-bits+)
    (let* ((words (slot-value level 'words)) (old (aref words word-index))
           (mask (ash 1 bit-index))
           (new (if (= value 1) (logior old mask) (logand old (lognot mask)))))
      (setf (aref words word-index) new)
      (when (and (slot-value level 'parent) (not (eq (zerop old) (zerop new))))
        (card-level-set (slot-value level 'parent) word-index (if (zerop new) 0 1))))))

(defun card-set-p (set index)
  (multiple-value-bind (word bit) (floor index +card-word-bits+)
    (logbitp bit (aref (slot-value (slot-value set 'leaf) 'words) word))))
(defun card-set-empty-p (set)
  (zerop (aref (slot-value (slot-value set 'root) 'words) 0)))
(defun card-set-write (set index value) (card-level-set (slot-value set 'leaf) index value))

(defun pop-first-card (set)
  (let ((level (slot-value set 'root)) (word-index 0))
    (when (card-set-empty-p set) (return-from pop-first-card (values nil nil)))
    (loop
      (let* ((word (aref (slot-value level 'words) word-index))
             (bit (1- (integer-length (logand word (- word)))))
             (index (+ (* word-index +card-word-bits+) bit)))
        (if (slot-value level 'child)
            (setf level (slot-value level 'child) word-index index)
            (progn (card-set-write set index 0) (return (values index t))))))))

(defclass object-cards ()
  ((allocator :initarg :allocator) (active :initarg :active) (incoming :initarg :incoming)
   (collector :initform nil)))

(defun make-object-cards (allocator)
  (require-access (allocator-domain allocator) nil)
  (make-instance 'object-cards :allocator allocator
                 :active (make-card-set (pool-capacity allocator))
                 :incoming (make-card-set (pool-capacity allocator))))

(defun bind-object-cards (model cards)
  (require-access (model-domain model) nil)
  (unless (and (typep model 'remembering-model)
               (eq (allocator-model (slot-value cards 'allocator)) model)
               (or (null (slot-value model 'cards)) (eq (slot-value model 'cards) cards)))
    (error "Remembered cards must belong to this model and its mature allocator"))
  ;; Seed at attachment, not card allocation: old objects may have been
  ;; allocated or initialized in between. Cold binding excludes mutators.
  (unless (slot-value model 'cards)
    (seed-current-cards cards))
  (setf (slot-value model 'cards) cards))

(defun seed-current-cards (cards)
  (let* ((allocator (slot-value cards 'allocator)) (model (allocator-model allocator))
         (cursor (allocator-base allocator)))
    (loop
      (multiple-value-bind (reference next present) (next-allocated allocator cursor)
        (unless present (return))
        (setf cursor next)
        (set-remembered cards (reference-address model reference) 1)))))

(defun card-index (cards address)
  (/ (- address (allocator-base (slot-value cards 'allocator)))
     (pool-stride (slot-value cards 'allocator))))
(defun remembered-p (cards object-address)
  (card-set-p (slot-value cards 'active) (card-index cards object-address)))
(defun set-remembered (cards object-address value)
  (card-set-write (slot-value cards 'active) (card-index cards object-address) value))
(defun forget-reused-card (cards object-address)
  (let ((index (card-index cards object-address)))
    (card-set-write (slot-value cards 'active) index 0)
    (card-set-write (slot-value cards 'incoming) index 0)))

(defmethod mutator-store-reference :before ((model remembering-model) location value)
  (declare (ignore value))
  (require-access (model-domain model) nil)
  (let ((cards (slot-value model 'cards)))
    (when cards
      (let ((allocator (slot-value cards 'allocator))
            (address (reference-location-address model location)))
        (when (and (<= (allocator-base allocator) address) (< address (allocator-limit allocator)))
          ;; Record before writing: a failed/partly visible store cannot lose
          ;; incoming evidence. Conservative recording needs no young decode.
          (card-set-write (slot-value cards 'active)
                          (floor (- address (allocator-base allocator)) (pool-stride allocator)) 1))))))

(defclass copying-generation (precise-collector)
  ((eden :initarg :eden :reader generation-eden)
   (survivor :initarg :survivor :reader generation-survivor)
   (spare :initarg :spare :reader generation-spare)
   (mature :initarg :mature :reader generation-mature)
   (cards :initarg :cards :reader generation-cards)
   (pending :initarg :pending :reader generation-pending)
   (scan :initform 0)
   (scanning-mature :initform nil)))

(defun make-copying-generation (eden survivor spare mature cards
                               &key (pending (make-pending-stack (allocation-capacity survivor))))
  (let ((collector (make-instance 'copying-generation :domain (allocator-domain eden)
                                  :model (allocator-model eden) :eden eden :survivor survivor
                                  :spare spare :mature mature :cards cards :pending pending)))
    (validate-binding collector)
    collector))

(defmethod validate-binding :after ((collector copying-generation))
  (let ((model (collector-model collector)) (domain (collector-domain collector))
        (eden (generation-eden collector)) (survivor (generation-survivor collector))
        (spare (generation-spare collector)) (mature (generation-mature collector))
        (cards (generation-cards collector)) (pending (generation-pending collector)))
    (unless (and (typep model 'remembering-model) (typep mature 'pool-allocator)
                 (eq model (allocator-model mature))
                 (eq mature (slot-value cards 'allocator)) (eq cards (slot-value model 'cards))
                 (= (slot-value (slot-value cards 'active) 'capacity) (pool-capacity mature))
                 (= (slot-value (slot-value cards 'incoming) 'capacity) (pool-capacity mature))
                 (or (null (slot-value cards 'collector)) (eq (slot-value cards 'collector) collector))
                 (not (eq eden survivor)) (not (eq eden spare)) (not (eq survivor spare)))
      (error "Incompatible copying-generation roles or uninstalled write barrier"))
    (dolist (buffer (list eden survivor spare))
      (unless (and (typep buffer 'bounded-bump-allocator) (eq (allocator-model buffer) model)
                   (member buffer (slot-value domain 'allocators))
                   (<= (buffer-object-limit buffer) (pool-stride mature)))
        (error "Young regions must be admitted and fit the mature promotion size class")))
    (unless (and (= (- (allocator-limit survivor) (allocator-base survivor))
                    (- (allocator-limit spare) (allocator-base spare)))
                 (<= (buffer-object-limit eden) (buffer-object-limit survivor))
                 (<= (buffer-object-limit eden) (buffer-object-limit spare))
                 (>= (- (allocator-limit spare) (allocator-base spare))
                     (- (allocator-limit eden) (allocator-base eden)))
                 (member mature (slot-value domain 'allocators))
                 (or (null (slot-value pending 'domain)) (eq (slot-value pending 'domain) domain)))
      (error "Invalid survivor geometry or pending protection domain"))
    (dolist (allocator (list eden survivor spare mature))
      (check-collection-user allocator collector))
    (dolist (allocator (list eden survivor spare mature))
      (bind-collection-user allocator collector))
    (setf (slot-value pending 'domain) domain (slot-value cards 'collector) collector)))

(defun in-used-buffer-p (buffer address)
  (and (<= (allocator-base buffer) address) (< address (bump-cursor buffer))))

(defun prepare-young-evacuation (collector promotion-bound)
  ;; Only the minor's complete-source bound or the major's just-proved live
  ;; count may enter here. This is not a public caller-supplied budget API.
  (let ((spare (generation-spare collector)) (mature (generation-mature collector)))
    ;; These bounds are route-specific. Eden never consumes promotion cells;
    ;; prior survivors never consume survivor-to bytes in this family.
    (unless (and (= (bump-cursor spare) (allocator-base spare)) (zerop (allocated-count spare))
                 (>= (- (pool-capacity mature) (allocated-count mature)) promotion-bound)
                 (>= (pending-capacity (generation-pending collector)) promotion-bound)
                 (card-set-empty-p (slot-value (generation-cards collector) 'incoming)))
      (error "Minor collection lacks empty survivor space or promotion capacity"))
    (rotatef (slot-value (generation-cards collector) 'active)
             (slot-value (generation-cards collector) 'incoming))
    (reset-pending (generation-pending collector))
    (setf (slot-value collector 'scan) (allocator-base spare)
          (slot-value collector 'scanning-mature) nil)))

(defmethod prepare-collection ((collector copying-generation))
  (prepare-young-evacuation collector (allocated-count (generation-survivor collector))))

(defmethod trace-reference ((collector copying-generation) value)
  (let ((model (collector-model collector)))
    (multiple-value-bind (address pointer) (reference-address model value)
      (let ((eden-p (and pointer (in-used-buffer-p (generation-eden collector) address)))
            (survivor-p (and pointer (in-used-buffer-p (generation-survivor collector) address))))
        (if (or eden-p survivor-p)
            (multiple-value-bind (target forwarded) (forwarded-address model value)
              (if forwarded (rebuild-reference model value target)
                  (multiple-value-bind (new present)
                      (reserve (if eden-p (generation-spare collector) (generation-mature collector))
                               (object-span model value) collector)
                    (unless present (error "Admitted young route exhausted"))
                    (when survivor-p (forget-reused-card (generation-cards collector) new))
                    (copy-object model value new)
                    (install-forwarding model value new)
                    (when survivor-p
                      (push-pending (generation-pending collector) (reference-at model new)))
                    (rebuild-reference model value new))))
            value)))))

(defmethod next-pending-object ((collector copying-generation))
  (let ((cursor (slot-value collector 'scan)) (spare (generation-spare collector))
        (model (collector-model collector)))
    (if (< cursor (bump-cursor spare))
        (let ((reference (reference-at model cursor)))
          (setf (slot-value collector 'scan) (+ cursor (object-span model reference)))
          (values reference t))
        (pop-pending (generation-pending collector)))))

(defmethod scan-object :around ((collector copying-generation) reference)
  (let* ((address (reference-address (collector-model collector) reference))
         (mature (generation-mature collector))
         (old-context (slot-value collector 'scanning-mature))
         (mature-p (and (<= (allocator-base mature) address) (< address (allocator-limit mature)))))
    (setf (slot-value collector 'scanning-mature) (when mature-p address))
    (when mature-p (set-remembered (generation-cards collector) address 0))
    (unwind-protect (call-next-method)
      (setf (slot-value collector 'scanning-mature) old-context))))

(defmethod visit-reference ((collector copying-generation) owner location)
  (let ((new (call-next-method)) (source (slot-value collector 'scanning-mature)))
    (when source
      (multiple-value-bind (address pointer) (reference-address (collector-model collector) new)
        (when (and pointer (in-used-buffer-p (generation-spare collector) address))
          (set-remembered (generation-cards collector) source 1))))
    new))

(defun scan-remembered-objects (collector)
  (let* ((cards (generation-cards collector)) (mature (generation-mature collector))
         (model (collector-model collector)))
    (loop
      (multiple-value-bind (index present) (pop-first-card (slot-value cards 'incoming))
        (unless present (return))
        (let ((address (+ (allocator-base mature) (* index (pool-stride mature)))))
          (unless (free-cell-p model address)
            (scan-object collector (reference-at model address))))))))

(defmethod collect-body ((collector copying-generation) roots)
  (prepare-collection collector)
  (map-root-references roots collector)
  ;; No promoted object is scanned/remembered until this old population pass
  ;; ends. Clearing a reused cell's card prevents stale free-cell membership.
  (scan-remembered-objects collector)
  (drain-pending collector)
  (finish-collection collector))

(defmethod finish-collection ((collector copying-generation))
  (let ((old-survivor (generation-survivor collector)))
    (reset-bump (generation-eden collector) collector)
    (reset-bump old-survivor collector)
    (setf (slot-value collector 'survivor) (generation-spare collector)
          (slot-value collector 'spare) old-survivor)))
