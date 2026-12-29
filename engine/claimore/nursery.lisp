(in-package #:clamsara.claimore)

;;; Reusable Per-Pause Scratch (Shared Shape for Nursery & Global), Visitors & Nurseries.

(defclass claimore-scratch ()
  ((peel-init :type claimore-bit-mask :initarg :peel-init :reader sc-peel-init)
   (peel-roots :type claimore-bit-mask :initarg :peel-roots :reader sc-peel-roots)
   (peel-out :type claimore-bit-mask :initarg :peel-out :reader sc-peel-out)
   (peel-scratch :type claimore-bit-mask :initarg :peel-scratch :reader sc-peel-scratch)
   (ovc-pool :type work-packet-pool :initarg :ovc-pool :reader sc-ovc-pool)
   (ovc-packet :type (or null work-packet) :initform nil :accessor sc-ovc-packet)
   (ovc-targets :type simple-vector :initarg :ovc-targets :reader sc-ovc-targets)
   (ovc-target-count :type fixnum :initform 0 :accessor sc-ovc-target-count)
   (evac-failed-any :type boolean :initform nil :accessor sc-evac-failed-any)
   (mutated-p :type boolean :initform nil :accessor sc-mutated-p)
   (block-scratch :type simple-vector :initarg :block-scratch :reader sc-block-scratch)))

(defclass claimore-nursery ()
  ((id :initarg :id :reader nursery-id)
   (current-block :type (or null claimore-block) :initform nil :accessor nursery-current-block)
   (max-nursery-blocks :type fixnum :initarg :max-nursery-blocks :initform 4 :reader nursery-max-blocks)
   (owned-blocks :type simple-vector :initarg :owned-blocks :accessor nursery-owned-blocks)
   (owned-count :type fixnum :initform 0 :accessor nursery-owned-count)
   (owned-block-roots :type claimore-bit-mask :initarg :owned-block-roots :reader nursery-owned-block-roots)
   (line-roots :type simple-vector :initarg :line-roots :accessor nursery-line-roots)
   (scratch :type claimore-scratch :initarg :scratch :reader nursery-scratch)
   (stop-owner :type cons :initarg :stop-owner :reader nursery-stop-owner)
   (stop-scope :type list :initarg :stop-scope :reader nursery-stop-scope)
   (edge-builder :type t :initform nil :accessor nursery-edge-builder)
   (rc-dec-visitor :type t :initform nil :accessor nursery-rc-dec-visitor)
   (root-marker :type t :initform nil :accessor nursery-root-marker)
   (ovc-visitor :type t :initform nil :accessor nursery-ovc-visitor)
   (ovc-driver :type t :initform nil :accessor nursery-ovc-driver)
   (mgc-collections :type (integer 0 *) :initform 0 :accessor %nursery-mgc-collections
                    :reader nursery-mgc-collections)
   (ovc-collections :type (integer 0 *) :initform 0 :accessor %nursery-ovc-collections
                    :reader nursery-ovc-collections)
   (peeled-objects :type (integer 0 *) :initform 0 :accessor %nursery-peeled-objects
                   :reader nursery-peeled-objects)))

(defun %make-ovc-work-pool (capacity)
  (if (>= capacity 256)
      (make-work-packet-pool :packet-count 4 :packet-capacity (max 1 (ash capacity -2)))
      (make-work-packet-pool :packet-count 1 :packet-capacity capacity)))

(defun make-claimore-scratch (block-cap work-cap)
  (make-instance 'claimore-scratch
                 :peel-init (make-bit-mask 256) :peel-roots (make-bit-mask 256)
                 :peel-out (make-bit-mask 256) :peel-scratch (make-bit-mask 256)
                 :ovc-pool (%make-ovc-work-pool work-cap)
                 :ovc-targets (make-array (+ block-cap 4) :initial-element nil)
                 :block-scratch (make-array block-cap :initial-element nil)))

(defun make-claimore-nursery (id &key (max-nursery-blocks 4) (ovc-work-capacity 2048))
  (unless (and id
               (typep max-nursery-blocks 'fixnum) (plusp max-nursery-blocks)
               (typep ovc-work-capacity 'fixnum) (plusp ovc-work-capacity))
    (error 'clamsara-error :message "Claimore nursery requires non-NIL id and positive capacities"))
  (let* ((cap (max 16 (* max-nursery-blocks 4)))
         (lroots (make-array cap :initial-element nil)))
    (dotimes (i cap) (setf (svref lroots i) (make-bit-mask 256)))
    (make-instance 'claimore-nursery
                   :id id :max-nursery-blocks max-nursery-blocks
                   :owned-blocks (make-array cap :initial-element nil)
                   :owned-block-roots (make-bit-mask cap)
                   :line-roots lroots
                   :scratch (make-claimore-scratch cap ovc-work-capacity)
                   :stop-owner (cons :claimore-nursery id)
                   :stop-scope (list :entities (vector id)))))

(defun nursery-track-block (nursery block)
  (let ((vec (nursery-owned-blocks nursery))
        (n (nursery-owned-count nursery)))
    (declare (type simple-vector vec) (type fixnum n))
    (dotimes (i n)
      (when (eq (svref vec i) block)
        (setf (block-nursery-slot block) i)
        (return-from nursery-track-block block)))
    (when (>= n (length vec))
      (error 'clamsara-error :message "Claimore nursery owned-blocks table full"))
    (setf (svref vec n) block
          (block-nursery-slot block) n
          (nursery-owned-count nursery) (1+ n))
    block))

(defun nursery-untrack-block (nursery block)
  (let ((vec (nursery-owned-blocks nursery))
        (n (nursery-owned-count nursery)))
    (declare (type simple-vector vec) (type fixnum n))
    (dotimes (i n)
      (when (eq (svref vec i) block)
        (let* ((last (1- n))
               (moved (blk-at vec last)))
          (setf (svref vec i) moved
                (svref vec last) nil
                (nursery-owned-count nursery) last
                (block-nursery-slot block) -1)
          (unless (eq moved block)
            (setf (block-nursery-slot moved) i)))
        (return)))))

(defclass claimore-edge-builder ()
  ((space :type claimore-space :initarg :space :reader %eb-space)
   (model :type object-model :initarg :model :reader %eb-model)
   (update-rc :type boolean :initform nil :accessor edge-builder-update-rc)))

(defmethod visit-reference ((v claimore-edge-builder) owner location)
  (let* ((model (%eb-model v))
         (val (load-reference owner location)))
    (with-heap-reference (da model val)
      (%claimore-record-edge (%eb-space v) (reference-location-address model location)
                             da (edge-builder-update-rc v)))
    val))

(defclass claimore-rc-dec-visitor ()
  ((space :type claimore-space :initarg :space :reader %rcdec-space)
   (model :type object-model :initarg :model :reader %rcdec-model)))

(defmethod visit-reference ((v claimore-rc-dec-visitor) owner location)
  (let* ((model (%rcdec-model v))
         (val (load-reference owner location)))
    (with-heap-reference (da model val)
      (claimore-drop-edge-rc (%rcdec-space v) (reference-location-address model location) da))
    val))

(defclass claimore-root-marker ()
  ((space :type claimore-space :initarg :space :reader %rm-space)
   (model :type object-model :initarg :model :reader %rm-model)
   (family :type t :initarg :family :initform nil :reader %rm-family)
   (target-nursery :type t :initarg :target-nursery :initform nil :accessor root-marker-target-nursery)
   (block-roots :type (or null claimore-bit-mask) :initarg :block-roots :initform nil :reader %rm-block-roots)
   (mb-roots :type (or null claimore-bit-mask) :initarg :mb-roots :initform nil :reader %rm-mb-roots)
   (sb-roots :type (or null claimore-bit-mask) :initarg :sb-roots :initform nil :reader %rm-sb-roots)))

(defmethod visitor-domain ((v claimore-root-marker))
  (allocator-domain (%rm-space v)))

(defun %mark-nursery-line-root (space n b addr mark-block-p)
  (let ((nslot (block-nursery-slot b)))
    (declare (type fixnum nslot))
    (when (and (>= nslot 0) (< nslot (length (nursery-line-roots n))))
      (when mark-block-p
        (host-bit-stratum-set-bit! (nursery-owned-block-roots n) nslot))
      (host-bit-stratum-set-bit! (the claimore-bit-mask (svref (nursery-line-roots n) nslot))
                                 (claimore-line-of space b addr)))))

(defun %root-mark-address (v addr)
  (let ((space (%rm-space v)))
    (when (in-allocator-p space addr)
      (let* ((b (claimore-normalize-block space (claimore-block-of space addr)))
             (role (block-role b)))
        (unless (eq role :free)
          (let ((tn (root-marker-target-nursery v)))
            (if tn
                (let ((tn (the claimore-nursery tn)))
                  (when (and (eq role :nursery) (eql (block-owner-nursery b) (nursery-id tn)))
                    (%mark-nursery-line-root space tn b addr t)))
                (progn
                  (let ((br (%rm-block-roots v))
                        (mr (%rm-mb-roots v))
                        (sr (%rm-sb-roots v)))
                    (when br (host-bit-stratum-set-bit! br (block-index b)))
                    (when mr (host-bit-stratum-set-bit! mr (block-mb-index b)))
                    (when sr (host-bit-stratum-set-bit! sr (block-sb-index b))))
                  (when (and (eq role :nursery) (%rm-family v))
                    (let ((n (claimore-find-nursery-by-id (%rm-family v) (block-owner-nursery b))))
                      (when n (%mark-nursery-line-root space (the claimore-nursery n) b addr nil))))))))))))

(defmethod visit-reference ((v claimore-root-marker) owner location)
  (let* ((model (%rm-model v))
         (val (load-reference owner location)))
    (with-heap-reference (addr model val)
      (%root-mark-address v addr))
    val))

(defmethod collector-mark-word ((v claimore-root-marker) addr)
  (%root-mark-address v addr))
