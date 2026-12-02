(in-package #:clamsara.regions)

;;; ---------------------------------------------------------------------------
;;; Dynamic Equal-Size Region Space (shared substrate for G1, Iso+G1, Claimore)
;;;   - O(1) shift-indexed region lookup (zero linear scans per edge)
;;;   - Dynamic role assignment (:free :eden :survivor :old :humongous-start
;;;     :humongous-cont :local)
;;;   - Two-tier per-region remembered sets (sparse UB32 card list -> coarse
;;;     source-region bitmap)
;;;   - Per-region start bitmaps, Iso public-visibility bitmaps, and swappable
;;;     prev/next mark bitmaps for SATB concurrent marking
;;; ---------------------------------------------------------------------------

(defconstant +rset-sparse-capacity+ 64)

(defclass heap-region ()
  ((index :type fixnum :initarg :index :reader region-index)
   (base :type (unsigned-byte 64) :initarg :base :reader region-base)
   (limit :type (integer 1 #x10000000000000000) :initarg :limit :reader region-limit)
   (cursor :type (integer 0 #x10000000000000000) :initarg :cursor :accessor region-cursor)
   (tams :type (integer 0 #x10000000000000000) :initarg :tams :accessor region-tams)
   (prev-tams :type (integer 0 #x10000000000000000) :initarg :prev-tams :accessor region-prev-tams)
   (role :type (member :free :eden :survivor :old :humongous-start :humongous-cont :local)
         :initform :free :accessor region-role)
   (owner-actor :type t :initform nil :accessor region-owner-actor)
   (age :type fixnum :initform 0 :accessor region-age)
   (local-old-p :type boolean :initform nil :accessor region-local-old-p)
   (humongous-span :type fixnum :initform 0 :accessor region-humongous-span)
   (live-bytes :type fixnum :initform 0 :accessor region-live-bytes)
   (marked-bytes :type fixnum :initform 0 :accessor region-marked-bytes)
   (allocated-objects :type fixnum :initform 0 :accessor region-allocated-objects)
   (public-count :type fixnum :initform 0 :accessor region-public-count)
   (in-cset-p :type boolean :initform nil :accessor region-in-cset-p)
   (evac-failed-p :type boolean :initform nil :accessor region-evac-failed-p)
   (starts :type simple-bit-vector :initarg :starts :reader region-starts)
   (public-bits :type simple-bit-vector :initarg :public-bits :reader region-public-bits)
   ;; Two-tier incoming remembered set: sparse card indices -> coarse source-region bitmap.
   (rset-sparse :type (simple-array (unsigned-byte 32) (*)) :initarg :rset-sparse)
   (rset-sparse-count :type fixnum :initform 0)
   (rset-coarse :type simple-bit-vector :initarg :rset-coarse)
   (rset-coarse-p :type boolean :initform nil :reader region-rset-coarse-p)))

(defclass region-space (allocator)
  ((region-size :type (and fixnum (integer 1 *)) :initarg :region-size :reader region-space-size)
   (region-shift :type (and fixnum (integer 0 *)) :initarg :region-shift :reader region-space-shift)
   (region-mask :type (and fixnum (integer 0 *)) :initarg :region-mask :reader region-space-mask)
   (region-invert-mask :type (unsigned-byte 64) :initarg :region-invert-mask :reader region-space-invert-mask)
   (grain :type (and fixnum (integer 1 *)) :initarg :grain :reader region-space-grain)
   (grain-shift :type (and fixnum (integer 0 *)) :initarg :grain-shift :reader region-space-grain-shift)
   (grain-mask :type (and fixnum (integer 0 *)) :initarg :grain-mask :reader region-space-grain-mask)
   (card-size :type (and fixnum (integer 1 *)) :initarg :card-size :reader region-space-card-size)
   (card-shift :type (and fixnum (integer 0 *)) :initarg :card-shift :reader region-space-card-shift)
   (cards-per-region :type (and fixnum (integer 1 *)) :initarg :cards-per-region :reader region-space-cards-per-region)
   (regions :type simple-vector :initarg :regions :reader region-space-regions)
   (region-count :type (and fixnum (integer 1 *)) :initarg :region-count :reader region-space-count)
   (free-count :type (and fixnum (integer 0 *)) :initarg :free-count :accessor region-space-free-count)
   ;; O(1) preallocated free-region stack (with bitvector dedup for humongous runs).
   (free-stack :type (simple-array (unsigned-byte 32) (*)) :initarg :free-stack)
   (free-sp :type fixnum :initarg :free-sp :accessor region-space-free-sp)
   (in-free-stack :type simple-bit-vector :initarg :in-free-stack)
   (humongous-threshold :type (and fixnum (integer 1 *)) :initarg :humongous-threshold
                        :reader region-space-humongous-threshold)
   ;; Swappable dual mark bitmaps covering all grain slots across the entire space.
   (prev-marks :type simple-bit-vector :initarg :prev-marks :accessor region-space-prev-marks)
   (next-marks :type simple-bit-vector :initarg :next-marks :accessor region-space-next-marks)))

(defun make-region-space (model base limit &key (region-size 32768)
                                              (grain (max 16 (allocation-quantum model)))
                                              (card-size 256)
                                              humongous-threshold)
  (unless (and (power-of-two-p region-size)
               (power-of-two-p grain)
               (power-of-two-p card-size)
               (<= (allocation-quantum model) grain card-size region-size)
               (zerop (logand base (1- region-size)))
               (zerop (logand (- limit base) (1- region-size))))
    (error "Invalid region-space geometry (region-size, grain, or card-size)"))
  (let* ((total-bytes (- limit base))
         (rshift (power-of-two-shift region-size))
         (gshift (power-of-two-shift grain))
         (cshift (power-of-two-shift card-size))
         (rcount (ash total-bytes (- rshift)))
         (grains-per-region (ash region-size (- gshift)))
         (total-grains (ash total-bytes (- gshift)))
         (hthresh (or humongous-threshold (ash region-size -1)))
         (regions (make-array rcount :initial-element nil))
         (requests (make-quantized-requests grain grain total-bytes)))
    (unless (and (>= rcount 2)
                 (<= grain hthresh region-size)
                 (< (ash total-bytes (- cshift)) (ash 1 32)))
      (error "Region space requires >= 2 regions, valid humongous threshold, and < 2^32 cards"))
    (dotimes (i rcount)
      (let ((rbase (+ base (ash i rshift))))
        (setf (svref regions i)
              (make-instance 'heap-region
                             :index i
                             :base rbase
                             :limit (+ rbase region-size)
                             :cursor rbase
                             :tams rbase
                             :prev-tams rbase
                             :starts (make-array grains-per-region :element-type 'bit :initial-element 0)
                             :public-bits (make-array grains-per-region :element-type 'bit :initial-element 0)
                             :rset-sparse (make-array +rset-sparse-capacity+ :element-type '(unsigned-byte 32)
                                                      :initial-element 0)
                             :rset-coarse (make-array rcount :element-type 'bit :initial-element 0)))))
    (let ((free-stack (make-array rcount :element-type '(unsigned-byte 32) :initial-element 0))
          (in-free (make-array rcount :element-type 'bit :initial-element 1)))
      (dotimes (i rcount)
        (setf (aref free-stack i) (- rcount 1 i)))
      (admit-allocator
       (make-instance 'region-space
                      :model model :base base :limit limit :requests requests
                      :region-size region-size :region-shift rshift :region-mask (1- region-size)
                      :region-invert-mask (logand #xffffffffffffffff (lognot (1- region-size)))
                      :grain grain :grain-shift gshift :grain-mask (1- grain)
                      :card-size card-size :card-shift cshift
                      :cards-per-region (ash region-size (- cshift))
                      :regions regions :region-count rcount :free-count rcount
                      :free-stack free-stack :free-sp rcount :in-free-stack in-free
                      :humongous-threshold hthresh
                      :prev-marks (make-array total-grains :element-type 'bit :initial-element 0)
                      :next-marks (make-array total-grains :element-type 'bit :initial-element 0))))))

(defmethod allocator-start-stride ((rspace region-space)) (region-space-grain rspace))
(defmethod allocation-capacity ((rspace region-space))
  (length (region-space-prev-marks rspace)))
(defmethod allocator-reclaimable-p ((rspace region-space)) nil)
(defmethod allocator-tlab-supported-p ((rspace region-space)) nil)

(defun region-index-of (rspace address)
  (declare (type (unsigned-byte 64) address))
  (let ((diff (- address (allocator-base rspace))))
    (declare (type fixnum diff))
    (ash diff (- (the fixnum (region-space-shift rspace))))))

(defun region-at (regions index)
  (declare (type simple-vector regions) (type fixnum index))
  (the heap-region (svref regions index)))

(defun region-of (rspace address)
  (declare (type (unsigned-byte 64) address))
  (the heap-region (svref (region-space-regions rspace) (region-index-of rspace address))))

(defun same-region-p (rspace a b)
  (declare (type (unsigned-byte 64) a b))
  (zerop (logandc2 (logxor a b) (the fixnum (region-space-mask rspace)))))

(defun card-index-of (rspace address)
  (declare (type (unsigned-byte 64) address))
  (let ((diff (- address (allocator-base rspace))))
    (declare (type fixnum diff))
    (ash diff (- (the fixnum (region-space-card-shift rspace))))))

(defun grain-index-of (rspace address)
  (declare (type (unsigned-byte 64) address))
  (exact-shift-index address (allocator-base rspace)
                     (region-space-grain-shift rspace)
                     (region-space-grain-mask rspace)))

(defun region-start-index (rspace region address)
  (declare (type (unsigned-byte 64) address))
  (exact-shift-index address (region-base region)
                     (region-space-grain-shift rspace)
                     (region-space-grain-mask rspace)))

(defun region-start-p (rspace address)
  (declare (type (unsigned-byte 64) address))
  (and (<= (allocator-base rspace) address)
       (< address (allocator-limit rspace))
       (let ((region (region-of rspace address)))
         (and (not (eq (region-role region) :free))
              (not (eq (region-role region) :humongous-cont))
              (shift-start-p (region-starts region)
                             (region-base region) (region-limit region)
                             (region-space-grain-shift rspace)
                             (region-space-grain-mask rspace)
                             address)))))

(defmethod allocator-start-p ((rspace region-space) address)
  (region-start-p rspace address))

(defun region-set-start (rspace region address)
  (let ((idx (region-start-index rspace region address))
        (starts (region-starts region)))
    (declare (type fixnum idx) (type simple-bit-vector starts))
    (when (zerop (sbit starts idx))
      (setf (sbit starts idx) 1)
      (incf (region-allocated-objects region))
      (adjust-allocated-count rspace 1)))
  address)

(defun region-clear-start (rspace region address)
  (let ((idx (region-start-index rspace region address))
        (starts (region-starts region))
        (pbits (region-public-bits region)))
    (declare (type fixnum idx) (type simple-bit-vector starts pbits))
    (when (= 1 (sbit starts idx))
      (setf (sbit starts idx) 0)
      (when (= 1 (sbit pbits idx))
        (setf (sbit pbits idx) 0)
        (decf (region-public-count region)))
      (decf (region-allocated-objects region))
      (adjust-allocated-count rspace -1)))
  nil)

(defun region-object-public-p (rspace address)
  "True iff ADDRESS is a public object (either in any non-:LOCAL region, or public-bit=1 in :LOCAL)."
  (let ((region (region-of rspace address)))
    (if (eq (region-role region) :local)
        (= 1 (sbit (region-public-bits region) (region-start-index rspace region address)))
        (not (eq (region-role region) :free)))))

(defun region-mark-public (rspace address)
  "Mark a current private object start in a :LOCAL region as public; returns T iff newly published."
  (let ((region (region-of rspace address)))
    (when (eq (region-role region) :local)
      (let ((idx (region-start-index rspace region address))
            (starts (region-starts region))
            (pbits (region-public-bits region)))
        (declare (type fixnum idx) (type simple-bit-vector starts pbits))
        (when (and (= 1 (sbit starts idx)) (zerop (sbit pbits idx)))
          (setf (sbit pbits idx) 1)
          (incf (region-public-count region))
          t)))))

;;; Two-tier per-region incoming remembered sets (sparse card indices -> coarse source regions)
(defun region-rset-count (region)
  (if (region-rset-coarse-p region)
      (count 1 (the simple-bit-vector (slot-value region 'rset-coarse)))
      (slot-value region 'rset-sparse-count)))

(defun region-rset-empty-p (region)
  (if (region-rset-coarse-p region)
      (null (position 1 (the simple-bit-vector (slot-value region 'rset-coarse))))
      (zerop (slot-value region 'rset-sparse-count))))

(defun region-rset-clear (region)
  (setf (slot-value region 'rset-sparse-count) 0
        (slot-value region 'rset-coarse-p) nil)
  (fill (the simple-bit-vector (slot-value region 'rset-coarse)) 0)
  (values))

(defun region-rset-coarsen (rspace region)
  (let ((sparse (slot-value region 'rset-sparse))
        (count (slot-value region 'rset-sparse-count))
        (coarse (slot-value region 'rset-coarse))
        (cpr-shift (- (region-space-shift rspace) (region-space-card-shift rspace))))
    (declare (type (simple-array (unsigned-byte 32) (*)) sparse)
             (type simple-bit-vector coarse)
             (type fixnum count cpr-shift))
    (dotimes (i count)
      (setf (sbit coarse (ash (aref sparse i) (- cpr-shift))) 1))
    (setf (slot-value region 'rset-sparse-count) 0
          (slot-value region 'rset-coarse-p) t)))

(defun region-rset-add-card (rspace target-region source-card-index)
  "Record SOURCE-CARD-INDEX as containing a pointer into TARGET-REGION."
  (declare (type fixnum source-card-index))
  (let ((cpr-shift (- (region-space-shift rspace) (region-space-card-shift rspace))))
    (declare (type fixnum cpr-shift))
    (if (region-rset-coarse-p target-region)
        (setf (sbit (the simple-bit-vector (slot-value target-region 'rset-coarse))
                    (ash source-card-index (- cpr-shift)))
              1)
        (let ((sparse (slot-value target-region 'rset-sparse))
              (count (slot-value target-region 'rset-sparse-count)))
          (declare (type (simple-array (unsigned-byte 32) (*)) sparse)
                   (type fixnum count))
          (dotimes (i count)
            (when (= (aref sparse i) source-card-index)
              (return-from region-rset-add-card nil)))
          (if (< count (length sparse))
              (setf (aref sparse count) source-card-index
                    (slot-value target-region 'rset-sparse-count) (1+ count))
              (progn
                (region-rset-coarsen rspace target-region)
                (setf (sbit (the simple-bit-vector (slot-value target-region 'rset-coarse))
                            (ash source-card-index (- cpr-shift)))
                      1))))))
  t)

;;; Mark bitmap helpers (swappable prev/next bitmaps)
(defun next-mark-bit-p (rspace address)
  (= 1 (sbit (region-space-next-marks rspace) (grain-index-of rspace address))))

(defun set-next-mark-bit (rspace address)
  (let ((bits (region-space-next-marks rspace))
        (idx (grain-index-of rspace address)))
    (declare (type simple-bit-vector bits) (type fixnum idx))
    (when (zerop (sbit bits idx))
      (setf (sbit bits idx) 1)
      t)))

(defun prev-mark-bit-p (rspace address)
  (= 1 (sbit (region-space-prev-marks rspace) (grain-index-of rspace address))))

(defun clear-prev-marks (rspace)
  (fill (region-space-prev-marks rspace) 0)
  (values))

(defun clear-next-marks (rspace)
  (fill (region-space-next-marks rspace) 0)
  (values))

(defun clear-region-marks (rspace region)
  (let* ((gshift (region-space-grain-shift rspace))
         (start (ash (- (region-base region) (allocator-base rspace)) (- gshift)))
         (end (ash (- (region-limit region) (allocator-base rspace)) (- gshift))))
    (declare (type fixnum gshift start end))
    (fill (region-space-prev-marks rspace) 0 :start start :end end)
    (fill (region-space-next-marks rspace) 0 :start start :end end))
  (values))

(defun swap-region-mark-bitmaps (rspace)
  (rotatef (region-space-prev-marks rspace) (region-space-next-marks rspace))
  (values))

;;; Dynamic region lifecycle & allocation
(defun reset-region-fields (region role owner-actor)
  (setf (region-role region) role
        (region-owner-actor region) owner-actor
        (region-cursor region) (region-base region)
        (region-tams region) (region-base region)
        (region-prev-tams region) (region-base region)
        (region-age region) 0
        (region-local-old-p region) nil
        (region-humongous-span region) 0
        (region-live-bytes region) 0
        (region-marked-bytes region) 0
        (region-allocated-objects region) 0
        (region-public-count region) 0
        (region-in-cset-p region) nil
        (region-evac-failed-p region) nil)
  (fill (region-starts region) 0)
  (fill (region-public-bits region) 0)
  (region-rset-clear region)
  region)

(defun region-push-free-index (rspace idx)
  (declare (type fixnum idx))
  (let ((in-stack (slot-value rspace 'in-free-stack)))
    (declare (type simple-bit-vector in-stack))
    (when (zerop (sbit in-stack idx))
      (let ((sp (region-space-free-sp rspace))
            (stack (slot-value rspace 'free-stack)))
        (declare (type fixnum sp) (type (simple-array (unsigned-byte 32) (*)) stack))
        (setf (sbit in-stack idx) 1
              (aref stack sp) idx
              (region-space-free-sp rspace) (1+ sp))))))

(defun region-pop-free (rspace)
  "O(1) amortized pop of a :FREE region from RSPACE's preallocated FREE-STACK."
  (let ((regions (region-space-regions rspace))
        (stack (slot-value rspace 'free-stack))
        (in-stack (slot-value rspace 'in-free-stack)))
    (declare (type simple-vector regions)
             (type (simple-array (unsigned-byte 32) (*)) stack)
             (type simple-bit-vector in-stack))
    (loop
      (let ((sp (region-space-free-sp rspace)))
        (declare (type fixnum sp))
        (when (zerop sp)
          (return nil))
        (let* ((next-sp (1- sp))
               (idx (aref stack next-sp)))
          (setf (region-space-free-sp rspace) next-sp
                (sbit in-stack idx) 0)
          (let ((r (the heap-region (svref regions idx))))
            (when (eq (region-role r) :free)
              (return r))))))))

(defun %acquire-free-region (rspace role owner-actor)
  "Fixed-arity O(1) amortized claim of one :FREE region from RSPACE."
  (when (zerop (region-space-free-count rspace))
    (return-from %acquire-free-region nil))
  (let ((r (region-pop-free rspace)))
    (when r
      (let ((r (the heap-region r)))
        (reset-region-fields r role owner-actor)
        (decf (region-space-free-count rspace))
        r))))

(defun acquire-free-region (rspace role &key owner-actor)
  "Claim one :FREE region from RSPACE and assign it ROLE."
  (%acquire-free-region rspace role owner-actor))

(defun %acquire-humongous-regions (rspace span-bytes owner-actor)
  "Fixed-arity reserve of contiguous :FREE regions spanning SPAN-BYTES for a humongous object.
Returns (VALUES start-region address) or (VALUES NIL NIL)."
  (unless (and (typep span-bytes 'fixnum) (plusp span-bytes))
    (error "Humongous span-bytes must be a positive fixnum"))
  (let* ((rsize (region-space-size rspace))
         (rshift (region-space-shift rspace))
         (rmask (region-space-mask rspace))
         (needed (ash (+ span-bytes rmask) (- rshift)))
         (regions (region-space-regions rspace))
         (total (length regions)))
    (declare (type fixnum rsize rshift rmask needed total) (type simple-vector regions))
    (when (> needed (region-space-free-count rspace))
      (return-from %acquire-humongous-regions (values nil nil)))
    (let ((run-start nil) (run-len 0))
      (declare (type fixnum run-len))
      (dotimes (i total)
        (if (eq (region-role (the heap-region (svref regions i))) :free)
            (progn
              (unless run-start (setf run-start i))
              (incf run-len)
              (when (= run-len needed) (return)))
            (setf run-start nil run-len 0)))
      (unless (= run-len needed)
        (return-from %acquire-humongous-regions (values nil nil)))
      (let ((head (the heap-region (svref regions run-start))))
        (reset-region-fields head :humongous-start owner-actor)
        (setf (region-humongous-span head) needed
              (region-cursor head) (+ (region-base head) (min span-bytes rsize)))
        (loop for k from 1 below needed do
          (let* ((cont (the heap-region (svref regions (+ run-start k))))
                 (rem (- span-bytes (ash k rshift))))
            (reset-region-fields cont :humongous-cont owner-actor)
            (setf (region-cursor cont) (+ (region-base cont) (min rem rsize)))))
        (decf (region-space-free-count rspace) needed)
        (region-set-start rspace head (region-base head))
        (values head (region-base head))))))

(defun acquire-humongous-regions (rspace span-bytes &key owner-actor)
  "Reserve contiguous :FREE regions spanning SPAN-BYTES for a humongous object.
Returns (VALUES start-region address) or (VALUES NIL NIL)."
  (%acquire-humongous-regions rspace span-bytes owner-actor))

(defun release-single-region (rspace region)
  (let ((count (region-allocated-objects region)))
    (when (plusp count)
      (adjust-allocated-count rspace (- count))))
  (when (> (region-cursor region) (region-base region))
    (retire-region (allocator-model rspace) (region-base region) (region-cursor region)))
  (clear-region-marks rspace region)
  (reset-region-fields region :free nil)
  (region-push-free-index rspace (region-index region))
  (incf (region-space-free-count rspace))
  (values))

(defun release-region (rspace region)
  "Retire and return REGION (or an entire humongous run) to :FREE."
  (when (eq (region-role region) :free)
    (return-from release-region (values)))
  (if (eq (region-role region) :humongous-start)
      (let ((idx (region-index region))
            (span (region-humongous-span region))
            (regions (region-space-regions rspace)))
        (dotimes (k span)
          (release-single-region rspace (the heap-region (svref regions (+ idx k))))))
      (release-single-region rspace region))
  (values))

(defun region-bump-available (region)
  (- (region-limit region) (region-cursor region)))

(defmethod reserve ((rspace region-space) bytes &optional owner)
  (declare (ignore bytes owner))
  (error "REGION-SPACE allocates per-region via REGION-RESERVE, G1-RESERVE, or ISO-RESERVE"))

(defun region-reserve (rspace region bytes)
  "O(1) bump allocation inside REGION; updates starts and counts."
  (declare (type fixnum bytes))
  (let ((start (region-cursor region)))
    (if (<= bytes (- (region-limit region) start))
        (progn
          (region-set-start rspace region start)
          (incf (region-cursor region) bytes)
          (values start t))
        (values nil nil))))

;;; Fast bit-vector object enumeration per region & per card
(defun map-region-objects (rspace region fn)
  "Invoke (FUNCALL FN reference address) for every current start in REGION."
  (let ((starts (region-starts region))
        (model (allocator-model rspace))
        (base (region-base region))
        (gshift (region-space-grain-shift rspace)))
    (declare (type simple-bit-vector starts) (type fixnum gshift))
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (let ((addr (+ base (ash idx gshift))))
        (funcall fn (reference-at model addr) addr)))))

(defun map-region-card-objects (rspace region card-start card-end visitor)
  "Scan every object in REGION overlapping [CARD-START, CARD-END) via (SCAN-OBJECT VISITOR ref)."
  (let* ((role (region-role region)))
    (when (eq role :free) (return-from map-region-card-objects nil))
    (when (or (eq role :humongous-start) (eq role :humongous-cont))
      ;; Find head of humongous object and scan it once (no SETQ-widening).
      (let* ((regions (region-space-regions rspace))
             (head (if (eq role :humongous-cont)
                       (loop for idx of-type fixnum from (1- (region-index region)) downto 0 do
                         (let ((cand (region-at regions idx)))
                           (unless (eq (region-role cand) :humongous-cont)
                             (return cand))))
                       region)))
        (let ((head (the heap-region head)))
          (when (and (eq (region-role head) :humongous-start)
                     (plusp (region-allocated-objects head)))
            (scan-object visitor (reference-at (allocator-model rspace) (region-base head)))))
        (return-from map-region-card-objects nil)))
    (let* ((model (allocator-model rspace))
           (starts (region-starts region))
           (rbase (region-base region))
           (rlimit (region-limit region))
           (cstart (max rbase card-start))
           (cend (min rlimit card-end)))
      (when (>= cstart cend)
        (return-from map-region-card-objects nil))
      (let* ((gshift (region-space-grain-shift rspace))
             (gmask (region-space-grain-mask rspace))
             (start-idx (ash (- cstart rbase) (- gshift)))
             (end-idx (ash (+ (- cend rbase) gmask) (- gshift)))
             (prev (when (plusp start-idx)
                     (position 1 starts :from-end t :start 0 :end start-idx))))
        (declare (type simple-bit-vector starts) (type fixnum gshift gmask start-idx end-idx))
        ;; One preceding object in the same region may span across CSTART.
        (when prev
          (let* ((addr (+ rbase (ash prev gshift)))
                 (ref (reference-at model addr)))
            (when (> (+ addr (object-span model ref)) cstart)
              (scan-object visitor ref))))
        (loop for idx = (when (< start-idx end-idx)
                          (position 1 starts :start start-idx :end end-idx))
                then (position 1 starts :start (1+ idx) :end end-idx)
              while idx do
          (let ((addr (+ rbase (ash idx gshift))))
            (scan-object visitor (reference-at model addr))))))))

(defun scan-region-objects (rspace region visitor)
  "Zero-closure scan of every current start in REGION via (SCAN-OBJECT VISITOR ref)."
  (let ((starts (region-starts region))
        (model (allocator-model rspace))
        (base (region-base region))
        (gshift (region-space-grain-shift rspace)))
    (declare (type simple-bit-vector starts) (type fixnum gshift))
    (loop for idx = (position 1 starts) then (position 1 starts :start (1+ idx))
          while idx do
      (scan-object visitor (reference-at model (+ base (ash idx gshift)))))))

(defun map-region-rset-objects (rspace target-region visitor)
  "Scan all non-CSet source objects remembered by TARGET-REGION's incoming RSet."
  (let ((regions (region-space-regions rspace))
        (base (allocator-base rspace))
        (cshift (region-space-card-shift rspace))
        (csize (region-space-card-size rspace)))
    (declare (type simple-vector regions) (type fixnum cshift csize))
    (if (region-rset-coarse-p target-region)
        (let ((coarse (slot-value target-region 'rset-coarse)))
          (declare (type simple-bit-vector coarse))
          (loop for src-idx = (position 1 coarse) then (position 1 coarse :start (1+ src-idx))
                while src-idx do
            (let ((src (the heap-region (svref regions src-idx))))
              (unless (or (region-in-cset-p src) (eq (region-role src) :free))
                (scan-region-objects rspace src visitor)))))
        (let ((sparse (slot-value target-region 'rset-sparse))
              (count (slot-value target-region 'rset-sparse-count)))
          (declare (type (simple-array (unsigned-byte 32) (*)) sparse) (type fixnum count))
          (dotimes (i count)
            (let* ((card-idx (aref sparse i))
                   (card-start (+ base (ash card-idx cshift)))
                   (src (region-of rspace card-start)))
              (unless (or (region-in-cset-p src) (eq (region-role src) :free))
                (map-region-card-objects rspace src card-start (+ card-start csize) visitor))))))))

(defun map-region-rset-local-objects (rspace target-region actor-id visitor)
  "Scan ONLY non-CSet :LOCAL source objects owned by ACTOR-ID remembered by TARGET-REGION's RSet.
Safe during an independent scoped actor-local GC without touching shared G1 or foreign actor regions!"
  (let ((regions (region-space-regions rspace))
        (base (allocator-base rspace))
        (cshift (region-space-card-shift rspace))
        (csize (region-space-card-size rspace)))
    (declare (type simple-vector regions) (type fixnum cshift csize))
    (if (region-rset-coarse-p target-region)
        (let ((coarse (slot-value target-region 'rset-coarse)))
          (declare (type simple-bit-vector coarse))
          (loop for src-idx = (position 1 coarse) then (position 1 coarse :start (1+ src-idx))
                while src-idx do
            (let ((src (the heap-region (svref regions src-idx))))
              (when (and (eq (region-role src) :local)
                         (eql (region-owner-actor src) actor-id)
                         (not (region-in-cset-p src)))
                (scan-region-objects rspace src visitor)))))
        (let ((sparse (slot-value target-region 'rset-sparse))
              (count (slot-value target-region 'rset-sparse-count)))
          (declare (type (simple-array (unsigned-byte 32) (*)) sparse) (type fixnum count))
          (dotimes (i count)
            (let* ((card-idx (aref sparse i))
                   (card-start (+ base (ash card-idx cshift)))
                   (src (region-of rspace card-start)))
              (when (and (eq (region-role src) :local)
                         (eql (region-owner-actor src) actor-id)
                         (not (region-in-cset-p src)))
                (map-region-card-objects rspace src card-start (+ card-start csize) visitor))))))))

;;; Basic NEXT-ALLOCATED / MAP-ALLOCATOR-RANGE support over the whole REGION-SPACE
(defmethod next-allocated ((rspace region-space) cursor)
  (let* ((base (allocator-base rspace))
         (limit (allocator-limit rspace))
         (gshift (region-space-grain-shift rspace))
         (gmask (region-space-grain-mask rspace))
         (grain (region-space-grain rspace))
         (regions (region-space-regions rspace))
         (cur (max base cursor)))
    (when (>= cur limit)
      (return-from next-allocated (values nil limit nil)))
    (loop for ridx from (region-index-of rspace cur) below (length regions) do
      (let* ((r (the heap-region (svref regions ridx)))
             (role (region-role r)))
        (unless (or (eq role :free) (eq role :humongous-cont))
          (let* ((rbase (region-base r))
                 (diff (if (<= cur rbase) 0 (- cur rbase)))
                 (sidx (ash (+ diff gmask) (- gshift)))
                 (starts (region-starts r))
                 (hit (when (< sidx (length starts))
                        (position 1 starts :start sidx))))
            (when hit
              (let ((addr (+ rbase (ash hit gshift))))
                (return-from next-allocated
                  (values (reference-at (allocator-model rspace) addr)
                          (+ addr grain) t))))))))
    (values nil limit nil)))
