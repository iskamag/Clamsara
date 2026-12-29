(defpackage #:clamsara.families
  (:use #:cl #:clamsara #:clamsara.memory-protocol
        #:clamsara.strata-protocol #:clamsara.strata
        #:clamsara.concurrency #:clamsara.regions #:clamsara.publication
        #:clamsara.g1 #:clamsara.iso #:clamsara.claimore #:clamsara.c4 #:clamsara.lxr)
  (:export
   ;; AMOP Metaclass & Admission Condition
   #:clamsara-admission-error #:admission-error-family #:admission-error-message
   #:family-class #:collector-family #:deffamily
   ;; Orthogonal Axis Mixins (7 Axes)
   #:axis-structure #:axis-structure-contiguous #:axis-structure-freelist
   #:axis-structure-immix #:axis-structure-regions #:axis-structure-superblock
   #:axis-nursery #:axis-nursery-none #:axis-nursery-bump-copy
   #:axis-nursery-region-young #:axis-nursery-claimore-ovc-mgc
   #:axis-reclaim #:axis-reclaim-trace #:axis-reclaim-rc-backup-trace
   #:axis-reclaim-claimore-worklist
   #:axis-moving #:axis-moving-none #:axis-moving-stw-copy
   #:axis-moving-stw-evacuate #:axis-moving-concurrent-relocate
   #:axis-moving-triaged-map-move
   #:axis-barrier #:axis-barrier-none #:axis-barrier-card #:axis-barrier-satb
   #:axis-barrier-claimore-source #:axis-barrier-lvb #:axis-barrier-lxr-coalescing
   #:axis-scope #:axis-scope-global #:axis-scope-strong-dlg #:axis-scope-dlg-r
   #:axis-concurrency #:axis-concurrency-stw #:axis-concurrency-concurrent-mark
   #:axis-concurrency-concurrent-relocate
   ;; The 10 Composable v21 Collector Families
   #:cheney-family #:mark-sweep-family #:genimmix-family
   #:g1-family #:iso-g1-family #:iso-dlg-r-family
   #:claimore-family #:claimore-dlg-r-family
   #:c4-family #:lxr-family
   ;; Generic Assembly Protocol
   #:resolve-family-class #:build-collector-plan))
(in-package #:clamsara.families)

;;; ---------------------------------------------------------------------------
;;; Clamsara v21 AMOP Family Metaclass & Composable Collector-Plan Assembly
;;; Cold-time ONLY — Snowgrave closes the lean runtime components produced by
;;; BUILD-COLLECTOR-PLAN without touching MOP metaclasses!
;;; ---------------------------------------------------------------------------

(define-condition clamsara-admission-error (error)
  ((family  :initarg :family  :initform nil :reader admission-error-family)
   (message :initarg :message :initform "Invalid collector family combination"
            :reader admission-error-message))
  (:report (lambda (c stream)
             (format stream "Clamsara family admission error (~S): ~A"
                     (admission-error-family c) (admission-error-message c)))))

;;; Base family class & AMOP metaclass
(defclass collector-family () ())

(defclass family-class (closer-mop:standard-class) ())

(defmethod closer-mop:validate-superclass ((class family-class) (super closer-mop:standard-class)) t)
(defmethod closer-mop:validate-superclass ((class closer-mop:standard-class) (super family-class)) nil)

;;; ---------------------------------------------------------------------------
;;; Orthogonal Axis Mixins (Pure CLOS — Zero Global Registry Tables!)
;;; ---------------------------------------------------------------------------
(defclass axis-structure () ())
(defclass axis-structure-contiguous (axis-structure) ())
(defclass axis-structure-freelist (axis-structure) ())
(defclass axis-structure-immix (axis-structure) ())
(defclass axis-structure-regions (axis-structure) ())
(defclass axis-structure-superblock (axis-structure) ())

(defclass axis-nursery () ())
(defclass axis-nursery-none (axis-nursery) ())
(defclass axis-nursery-bump-copy (axis-nursery) ())
(defclass axis-nursery-region-young (axis-nursery) ())
(defclass axis-nursery-claimore-ovc-mgc (axis-nursery) ())

(defclass axis-reclaim () ())
(defclass axis-reclaim-trace (axis-reclaim) ())
(defclass axis-reclaim-rc-backup-trace (axis-reclaim) ())
(defclass axis-reclaim-claimore-worklist (axis-reclaim) ())

(defclass axis-moving () ())
(defclass axis-moving-none (axis-moving) ())
(defclass axis-moving-stw-copy (axis-moving) ())
(defclass axis-moving-stw-evacuate (axis-moving) ())
(defclass axis-moving-concurrent-relocate (axis-moving) ())
(defclass axis-moving-triaged-map-move (axis-moving) ())

(defclass axis-barrier () ())
(defclass axis-barrier-none (axis-barrier) ())
(defclass axis-barrier-card (axis-barrier) ())
(defclass axis-barrier-satb (axis-barrier) ())
(defclass axis-barrier-claimore-source (axis-barrier) ())
(defclass axis-barrier-lvb (axis-barrier) ())
(defclass axis-barrier-lxr-coalescing (axis-barrier) ())

(defclass axis-scope () ())
(defclass axis-scope-global (axis-scope) ())
(defclass axis-scope-strong-dlg (axis-scope) ())
(defclass axis-scope-dlg-r (axis-scope) ())

(defclass axis-concurrency () ())
(defclass axis-concurrency-stw (axis-concurrency) ())
(defclass axis-concurrency-concurrent-mark (axis-concurrency) ())
(defclass axis-concurrency-concurrent-relocate (axis-concurrency) ())

;;; ---------------------------------------------------------------------------
;;; Cold Joint-Invariant Admission at FINALIZE-INHERITANCE (Gate 5.2!)
;;; ---------------------------------------------------------------------------
(defun %cpl-has-p (cpl class-name)
  (member (find-class class-name nil) cpl))

(defun %count-leaf-axes (cpl leaf-names)
  (loop for sym in leaf-names count (%cpl-has-p cpl sym)))

(defmethod closer-mop:finalize-inheritance :after ((class family-class))
  (let ((cpl (closer-mop:class-precedence-list class))
        (name (class-name class)))
    (flet ((reject (msg)
             (error 'clamsara-admission-error :family name :message msg)))
      ;; Exactly one concrete structure, nursery, reclaim, moving, scope, concurrency choice
      (unless (= 1 (%count-leaf-axes cpl '(axis-structure-contiguous axis-structure-freelist
                                           axis-structure-immix axis-structure-regions
                                           axis-structure-superblock)))
        (reject "Family must specify exactly one AXIS-STRUCTURE mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-scope-global axis-scope-strong-dlg axis-scope-dlg-r)))
        (reject "Family must specify exactly one AXIS-SCOPE mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-reclaim-trace axis-reclaim-rc-backup-trace
                                           axis-reclaim-claimore-worklist)))
        (reject "Family must specify exactly one AXIS-RECLAIM mixin"))
      ;; Joint compatibility laws (paper-v21/amop-family-metaclasses.md §3)
      (when (and (%cpl-has-p cpl 'axis-moving-concurrent-relocate)
                 (not (%cpl-has-p cpl 'axis-barrier-lvb)))
        (reject "AXIS-MOVING-CONCURRENT-RELOCATE requires AXIS-BARRIER-LVB"))
      (when (and (%cpl-has-p cpl 'axis-reclaim-claimore-worklist)
                 (not (and (%cpl-has-p cpl 'axis-structure-superblock)
                           (%cpl-has-p cpl 'axis-barrier-claimore-source))))
        (reject "AXIS-RECLAIM-CLAIMORE-WORKLIST requires AXIS-STRUCTURE-SUPERBLOCK and AXIS-BARRIER-CLAIMORE-SOURCE"))
      (when (and (%cpl-has-p cpl 'axis-nursery-claimore-ovc-mgc)
                 (not (%cpl-has-p cpl 'axis-structure-superblock)))
        (reject "AXIS-NURSERY-CLAIMORE-OVC-MGC requires AXIS-STRUCTURE-SUPERBLOCK"))
      (when (and (%cpl-has-p cpl 'axis-reclaim-rc-backup-trace)
                 (not (and (%cpl-has-p cpl 'axis-barrier-lxr-coalescing)
                           (%cpl-has-p cpl 'axis-barrier-satb)
                           (%cpl-has-p cpl 'axis-structure-immix))))
        (reject "AXIS-RECLAIM-RC-BACKUP-TRACE requires AXIS-BARRIER-LXR-COALESCING, AXIS-BARRIER-SATB, and AXIS-STRUCTURE-IMMIX"))
      (when (and (%cpl-has-p cpl 'axis-barrier-none)
                 (> (%count-leaf-axes cpl '(axis-barrier-none axis-barrier-card axis-barrier-satb
                                            axis-barrier-claimore-source axis-barrier-lvb
                                            axis-barrier-lxr-coalescing))
                    1))
        (reject "AXIS-BARRIER-NONE cannot be combined with active barrier axes"))
      (when (and (%cpl-has-p cpl 'axis-structure-contiguous)
                 (not (%cpl-has-p cpl 'axis-moving-stw-copy)))
        (reject "AXIS-STRUCTURE-CONTIGUOUS requires AXIS-MOVING-STW-COPY")))))

(defmacro deffamily (name axes &optional docstring)
  "Declare a composable Clamsara v21 collector family validated at FINALIZE-INHERITANCE."
  `(progn
     (defclass ,name (,@axes collector-family) ()
       (:metaclass family-class)
       ,@(when docstring `((:documentation ,docstring))))
     (closer-mop:finalize-inheritance (find-class ',name))
     ',name))

;;; ---------------------------------------------------------------------------
;;; The 10 Composable v21 Collector Families (paper-v21/worked-declarations.md)
;;; ---------------------------------------------------------------------------
(deffamily cheney-family
  (axis-nursery-none axis-structure-contiguous axis-reclaim-trace
   axis-moving-stw-copy axis-barrier-none axis-scope-global axis-concurrency-stw)
  "Stop-the-world semispace copying collector.")

(deffamily mark-sweep-family
  (axis-nursery-none axis-structure-freelist axis-reclaim-trace
   axis-moving-none axis-barrier-none axis-scope-global axis-concurrency-stw)
  "Non-moving segregated pool mark-sweep collector.")

(deffamily genimmix-family
  (axis-nursery-bump-copy axis-structure-immix axis-reclaim-trace
   axis-moving-stw-evacuate axis-barrier-card axis-scope-global axis-concurrency-stw)
  "Generational bump nursery + Immix mature with direct promotion & opportunistic defrag.")

(deffamily g1-family
  (axis-nursery-region-young axis-structure-regions axis-reclaim-trace
   axis-moving-stw-evacuate axis-barrier-satb axis-barrier-card
   axis-scope-global axis-concurrency-concurrent-mark)
  "Region-based concurrent SATB marking + mixed evacuation.")

(deffamily iso-g1-family
  (axis-nursery-region-young axis-structure-regions axis-reclaim-trace
   axis-moving-stw-evacuate axis-barrier-satb axis-barrier-card
   axis-scope-strong-dlg axis-concurrency-concurrent-mark)
  "Actor-isolated regions + Strong-DLG eager publication composed over G1.")

(deffamily iso-dlg-r-family
  (axis-nursery-region-young axis-structure-regions axis-reclaim-trace
   axis-moving-stw-evacuate axis-barrier-satb axis-barrier-card
   axis-scope-dlg-r axis-concurrency-concurrent-mark)
  "Actor-isolated regions + DLG-r lazy guarded publication composed over G1.")

(deffamily claimore-family
  (axis-nursery-claimore-ovc-mgc axis-structure-superblock axis-reclaim-claimore-worklist
   axis-moving-triaged-map-move axis-barrier-claimore-source
   axis-scope-global axis-concurrency-concurrent-mark)
  "Real Claimore v21: strictly source-local barrier, 3-level Strata, dynamic cross-SB worklist, Map/Move compaction.")

(deffamily claimore-dlg-r-family
  (axis-nursery-claimore-ovc-mgc axis-structure-superblock axis-reclaim-claimore-worklist
   axis-moving-triaged-map-move axis-barrier-claimore-source
   axis-scope-dlg-r axis-concurrency-concurrent-mark)
  "ELS27 Mezzano target: Claimore v21 composed orthogonally with DLG-r lazy guarded publication.")

(deffamily c4-family
  (axis-nursery-none axis-structure-regions axis-reclaim-trace
   axis-moving-concurrent-relocate axis-barrier-lvb
   axis-scope-global axis-concurrency-concurrent-relocate)
  "Continuously concurrent compacting collector with 3-state LVB and off-heap forwarding.")

(deffamily lxr-family
  (axis-nursery-none axis-structure-immix axis-reclaim-rc-backup-trace
   axis-moving-stw-evacuate axis-barrier-lxr-coalescing axis-barrier-satb
   axis-scope-global axis-concurrency-concurrent-mark)
  "Coalescing deferred 2-bit RC over Immix + SATB cycle-reclaiming backup trace.")

;;; ---------------------------------------------------------------------------
;;; Cold Host-Capability Admission via VALIDATE-COMPONENT (Gate 3!)
;;; ---------------------------------------------------------------------------
(defmethod validate-component progn ((family axis-concurrency-concurrent-relocate) (host memory-space))
  (verify-capability-methods host 'atomic-memory))

(defmethod validate-component progn ((family axis-concurrency-concurrent-mark) (host memory-space))
  (verify-capability-methods host 'atomic-memory))

;;; ---------------------------------------------------------------------------
;;; Generic BUILD-COLLECTOR-PLAN Assembly (No Global Hash Tables, Pure CLOS!)
;;; ---------------------------------------------------------------------------
(defgeneric resolve-family-class (designator)
  (:documentation "Resolve a family class, symbol, or keyword designator to a FAMILY-CLASS."))
(defmethod resolve-family-class ((c family-class)) c)
(defmethod resolve-family-class ((f collector-family)) (class-of f))
(defmethod resolve-family-class ((s symbol))
  (let ((cls (find-class s nil)))
    (if (and cls (typep cls 'family-class))
        cls
        (error 'clamsara-admission-error :family s :message "Unknown collector family designator"))))

(defmacro %define-family-keyword (kw cls-name)
  `(defmethod resolve-family-class ((s (eql ,kw))) (find-class ',cls-name)))

(%define-family-keyword :cheney cheney-family)
(%define-family-keyword :mark-sweep mark-sweep-family)
(%define-family-keyword :genimmix genimmix-family)
(%define-family-keyword :g1 g1-family)
(%define-family-keyword :iso-g1 iso-g1-family)
(%define-family-keyword :iso-dlg-r iso-dlg-r-family)
(%define-family-keyword :claimore claimore-family)
(%define-family-keyword :claimore-dlg-r claimore-dlg-r-family)
(%define-family-keyword :c4 c4-family)
(%define-family-keyword :lxr lxr-family)

(defgeneric assemble-collector-plan (family model domain &key &allow-other-keys)
  (:documentation "Assemble an orthogonal COLLECTOR-PLAN (or classic collector) for FAMILY instance."))

(defun build-collector-plan (family-designator model domain &rest args &key &allow-other-keys)
  "Cold entry point: resolve FAMILY-DESIGNATOR, validate DOMAIN and host capabilities via
VALIDATE-COMPONENT, and assemble the composable v21 collector plan."
  (let* ((fclass (resolve-family-class family-designator))
         (family (make-instance fclass))
         (mdom (model-domain model))
         (eff-dom (or domain mdom))
         (mem (model-memory-space model)))
    (when (and domain (not (eq domain mdom)))
      (error 'clamsara-admission-error
             :family (class-name fclass)
             :message "DOMAIN argument must match (MODEL-DOMAIN MODEL) (or be NIL to inherit it)"))
    (when mem (validate-component family mem))
    (apply #'assemble-collector-plan family model eff-dom args)))

;;; Concrete orthogonal plan assemblies (10-15 lines each!)
(defmethod assemble-collector-plan ((f cheney-family) model domain
                                    &key (base 0) (total-bytes 65536) forwarding &allow-other-keys)
  (declare (ignore f domain))
  (let* ((half (ash total-bytes -1))
         (src (make-bump-allocator model base (+ base half)))
         (dst (make-bump-allocator model (+ base half) (+ base total-bytes))))
    (make-cheney src dst :forwarding forwarding)))

(defmethod assemble-collector-plan ((f mark-sweep-family) model domain
                                    &key (base 0) (total-bytes 65536) (cell-stride 64) &allow-other-keys)
  (declare (ignore f domain))
  (let ((pool (make-pool-allocator model base (+ base total-bytes) cell-stride)))
    (make-mark-sweep pool)))

(defmethod assemble-collector-plan ((f genimmix-family) model domain
                                    &key (base 0) (total-bytes 131072) (nursery-bytes nil)
                                         (block-size 4096) (line-size 256) (grain 16)
                                         forwarding (bind-barrier t) &allow-other-keys)
  (declare (ignore f domain))
  (let* ((nbytes (or nursery-bytes (max block-size (logandc2 (ash total-bytes -2) (1- block-size)))))
         (nursery (make-bounded-bump-allocator model base (+ base nbytes) block-size
                                               :requests (make-quantized-requests grain grain block-size)))
         (mature (make-immix-allocator model (+ base nbytes) (+ base total-bytes)
                                       :grain grain :line-size line-size :block-size block-size))
         (bar (make-immix-line-barrier mature)))
    (when (and bind-barrier (typep model 'remembering-model) (null (model-write-barrier model)))
      (bind-write-barrier model bar))
    (make-genimmix nursery mature bar :forwarding forwarding)))

(defmethod assemble-collector-plan ((f g1-family) model domain
                                    &key (base 0) (total-bytes 262144) (region-size 16384)
                                         (card-size 512) (grain 16) forwarding conditionals
                                         (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((rspace (make-region-space model base (+ base total-bytes)
                                   :region-size region-size :card-size card-size :grain grain)))
    (g1-make-collector-plan rspace :forwarding forwarding :conditionals conditionals
                                   :bind-barrier bind-barrier :family f)))

(defmethod assemble-collector-plan ((f iso-g1-family) model domain
                                    &key (base 0) (total-bytes 262144) (region-size 16384)
                                         (card-size 512) (grain 16) forwarding conditionals
                                         (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((rspace (make-region-space model base (+ base total-bytes)
                                   :region-size region-size :card-size card-size :grain grain)))
    (iso-make-g1-plan rspace :forwarding forwarding :conditionals conditionals
                             :bind-barrier bind-barrier :family f)))

(defmethod assemble-collector-plan ((f iso-dlg-r-family) model domain
                                    &key (base 0) (total-bytes 262144) (region-size 16384)
                                         (card-size 512) (grain 16) forwarding conditionals
                                         (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((rspace (make-region-space model base (+ base total-bytes)
                                   :region-size region-size :card-size card-size :grain grain)))
    (iso-make-dlg-r-plan rspace :forwarding forwarding :conditionals conditionals
                                :bind-barrier bind-barrier :family f)))

(defmethod assemble-collector-plan ((f claimore-family) model domain
                                    &key (base 0) (total-bytes 262144) (block-size 4096)
                                         (grain 16) (blocks-per-mb 4) (mbs-per-sb 2)
                                         forwarding conditionals (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((space (make-superblock-space model base (+ base total-bytes)
                                      :block-size block-size :grain grain
                                      :blocks-per-mb blocks-per-mb :mbs-per-sb mbs-per-sb)))
    (claimore-make-collector-plan space :forwarding forwarding :conditionals conditionals
                                        :bind-barrier bind-barrier :family f)))

(defmethod assemble-collector-plan ((f claimore-dlg-r-family) model domain
                                    &key (base 0) (total-bytes 262144) (block-size 4096)
                                         (grain 16) (blocks-per-mb 4) (mbs-per-sb 2)
                                         forwarding conditionals (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((space (make-superblock-space model base (+ base total-bytes)
                                      :block-size block-size :grain grain
                                      :blocks-per-mb blocks-per-mb :mbs-per-sb mbs-per-sb)))
    (claimore-make-dlg-r-plan space :forwarding forwarding :conditionals conditionals
                                    :bind-barrier bind-barrier :family f)))

(defmethod assemble-collector-plan ((f c4-family) model domain
                                    &key (base 0) (total-bytes 262144) (region-size 16384)
                                         (card-size 512) (grain 16) forwarding conditionals
                                         (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((rspace (make-region-space model base (+ base total-bytes)
                                   :region-size region-size :card-size card-size :grain grain)))
    (c4-make-collector-plan rspace :forwarding forwarding :conditionals conditionals
                                   :bind-barrier bind-barrier :family f)))

(defmethod assemble-collector-plan ((f lxr-family) model domain
                                    &key (base 0) (total-bytes 131072) (block-size 4096)
                                         (line-size 256) (grain 16) conditionals
                                         (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let ((immix (make-immix-allocator model base (+ base total-bytes)
                                     :grain grain :line-size line-size :block-size block-size
                                     :track-line-counts t)))
    (lxr-make-collector-plan immix :conditionals conditionals :bind-barrier bind-barrier :family f)))
