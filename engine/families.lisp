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
   #:claimore-family #:claimore-strong-dlg-family
   #:c4-family #:lxr-family
   ;; Generic Axis Composition & Assembly Protocol (ZERO leaf-family builders!)
   #:resolve-family-class #:build-collector-plan
   #:axis-build-space #:axis-build-coordination #:axis-build-forwarding
   #:axis-build-publication #:axis-build-policy
   #:axis-publication-write-barriers #:axis-collector-write-barriers
   #:axis-read-barriers #:axis-wire-plan))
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
      ;; Exactly one concrete choice for each of the 6 exclusive axes, and >= 1 barrier axis
      (unless (= 1 (%count-leaf-axes cpl '(axis-structure-contiguous axis-structure-freelist
                                           axis-structure-immix axis-structure-regions
                                           axis-structure-superblock)))
        (reject "Family must specify exactly one AXIS-STRUCTURE mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-nursery-none axis-nursery-bump-copy
                                           axis-nursery-region-young axis-nursery-claimore-ovc-mgc)))
        (reject "Family must specify exactly one AXIS-NURSERY mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-reclaim-trace axis-reclaim-rc-backup-trace
                                           axis-reclaim-claimore-worklist)))
        (reject "Family must specify exactly one AXIS-RECLAIM mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-moving-none axis-moving-stw-copy
                                           axis-moving-stw-evacuate axis-moving-concurrent-relocate
                                           axis-moving-triaged-map-move)))
        (reject "Family must specify exactly one AXIS-MOVING mixin"))
      (unless (plusp (%count-leaf-axes cpl '(axis-barrier-none axis-barrier-card axis-barrier-satb
                                             axis-barrier-claimore-source axis-barrier-lvb
                                             axis-barrier-lxr-coalescing)))
        (reject "Family must specify at least one AXIS-BARRIER mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-scope-global axis-scope-strong-dlg axis-scope-dlg-r)))
        (reject "Family must specify exactly one AXIS-SCOPE mixin"))
      (unless (= 1 (%count-leaf-axes cpl '(axis-concurrency-stw axis-concurrency-concurrent-mark
                                           axis-concurrency-concurrent-relocate)))
        (reject "Family must specify exactly one AXIS-CONCURRENCY mixin"))
      ;; Joint compatibility laws (paper-v21/amop-family-metaclasses.md §3)
      (when (and (%cpl-has-p cpl 'axis-moving-concurrent-relocate)
                 (not (and (%cpl-has-p cpl 'axis-structure-regions)
                           (%cpl-has-p cpl 'axis-nursery-none)
                           (%cpl-has-p cpl 'axis-barrier-lvb)
                           (= 1 (%count-leaf-axes cpl '(axis-barrier-none axis-barrier-card axis-barrier-satb
                                                        axis-barrier-claimore-source axis-barrier-lvb
                                                        axis-barrier-lxr-coalescing)))
                           (%cpl-has-p cpl 'axis-scope-global)
                           (%cpl-has-p cpl 'axis-concurrency-concurrent-relocate))))
        (reject "AXIS-MOVING-CONCURRENT-RELOCATE requires AXIS-STRUCTURE-REGIONS, AXIS-NURSERY-NONE, sole AXIS-BARRIER-LVB, AXIS-SCOPE-GLOBAL, and AXIS-CONCURRENCY-CONCURRENT-RELOCATE"))
      (when (and (%cpl-has-p cpl 'axis-structure-regions)
                 (not (%cpl-has-p cpl 'axis-moving-concurrent-relocate))
                 (not (and (%cpl-has-p cpl 'axis-nursery-region-young)
                           (%cpl-has-p cpl 'axis-barrier-card)
                           (%cpl-has-p cpl 'axis-barrier-satb)
                           (%cpl-has-p cpl 'axis-moving-stw-evacuate)
                           (%cpl-has-p cpl 'axis-concurrency-concurrent-mark))))
        (reject "AXIS-STRUCTURE-REGIONS (non-C4) requires AXIS-NURSERY-REGION-YOUNG, AXIS-BARRIER-CARD, AXIS-BARRIER-SATB, AXIS-MOVING-STW-EVACUATE, and AXIS-CONCURRENCY-CONCURRENT-MARK"))
      (when (and (%cpl-has-p cpl 'axis-concurrency-concurrent-relocate)
                 (not (%cpl-has-p cpl 'axis-moving-concurrent-relocate)))
        (reject "AXIS-CONCURRENCY-CONCURRENT-RELOCATE requires AXIS-MOVING-CONCURRENT-RELOCATE"))
      (when (and (%cpl-has-p cpl 'axis-barrier-lvb)
                 (not (%cpl-has-p cpl 'axis-moving-concurrent-relocate)))
        (reject "AXIS-BARRIER-LVB requires AXIS-MOVING-CONCURRENT-RELOCATE"))
      (when (and (%cpl-has-p cpl 'axis-nursery-region-young)
                 (not (%cpl-has-p cpl 'axis-structure-regions)))
        (reject "AXIS-NURSERY-REGION-YOUNG requires AXIS-STRUCTURE-REGIONS"))
      (when (and (%cpl-has-p cpl 'axis-nursery-bump-copy)
                 (not (%cpl-has-p cpl 'axis-structure-immix)))
        (reject "AXIS-NURSERY-BUMP-COPY requires AXIS-STRUCTURE-IMMIX"))
      (when (and (%cpl-has-p cpl 'axis-moving-triaged-map-move)
                 (not (%cpl-has-p cpl 'axis-structure-superblock)))
        (reject "AXIS-MOVING-TRIAGED-MAP-MOVE requires AXIS-STRUCTURE-SUPERBLOCK"))
      (when (and (%cpl-has-p cpl 'axis-reclaim-claimore-worklist)
                 (not (and (%cpl-has-p cpl 'axis-structure-superblock)
                           (%cpl-has-p cpl 'axis-barrier-claimore-source))))
        (reject "AXIS-RECLAIM-CLAIMORE-WORKLIST requires AXIS-STRUCTURE-SUPERBLOCK and AXIS-BARRIER-CLAIMORE-SOURCE"))
      (when (and (%cpl-has-p cpl 'axis-nursery-claimore-ovc-mgc)
                 (not (and (%cpl-has-p cpl 'axis-structure-superblock)
                           (not (%cpl-has-p cpl 'axis-scope-global)))))
        (reject "AXIS-NURSERY-CLAIMORE-OVC-MGC requires AXIS-STRUCTURE-SUPERBLOCK and a publication scope (e.g. AXIS-SCOPE-DLG-R or AXIS-SCOPE-STRONG-DLG)"))
      (when (and (%cpl-has-p cpl 'axis-reclaim-rc-backup-trace)
                 (not (and (%cpl-has-p cpl 'axis-barrier-lxr-coalescing)
                           (%cpl-has-p cpl 'axis-barrier-satb)
                           (%cpl-has-p cpl 'axis-structure-immix)
                           (%cpl-has-p cpl 'axis-scope-global)
                           (%cpl-has-p cpl 'axis-moving-stw-evacuate)
                           (%cpl-has-p cpl 'axis-concurrency-concurrent-mark))))
        (reject "AXIS-RECLAIM-RC-BACKUP-TRACE requires AXIS-BARRIER-LXR-COALESCING, AXIS-BARRIER-SATB, AXIS-STRUCTURE-IMMIX, AXIS-SCOPE-GLOBAL, AXIS-MOVING-STW-EVACUATE, and AXIS-CONCURRENCY-CONCURRENT-MARK"))
      (when (and (%cpl-has-p cpl 'axis-barrier-none)
                 (> (%count-leaf-axes cpl '(axis-barrier-none axis-barrier-card axis-barrier-satb
                                            axis-barrier-claimore-source axis-barrier-lvb
                                            axis-barrier-lxr-coalescing))
                    1))
        (reject "AXIS-BARRIER-NONE cannot be combined with active barrier axes"))
      (when (and (%cpl-has-p cpl 'axis-barrier-claimore-source)
                 (not (%cpl-has-p cpl 'axis-structure-superblock)))
        (reject "AXIS-BARRIER-CLAIMORE-SOURCE requires AXIS-STRUCTURE-SUPERBLOCK"))
      (when (and (%cpl-has-p cpl 'axis-structure-superblock)
                 (not (and (%cpl-has-p cpl 'axis-reclaim-claimore-worklist)
                           (%cpl-has-p cpl 'axis-barrier-claimore-source)
                           (%cpl-has-p cpl 'axis-moving-triaged-map-move)
                           (not (%cpl-has-p cpl 'axis-scope-global)))))
        (reject "AXIS-STRUCTURE-SUPERBLOCK requires AXIS-RECLAIM-CLAIMORE-WORKLIST, AXIS-BARRIER-CLAIMORE-SOURCE, AXIS-MOVING-TRIAGED-MAP-MOVE, and a publication scope (not AXIS-SCOPE-GLOBAL)"))
      (when (and (%cpl-has-p cpl 'axis-barrier-lxr-coalescing)
                 (not (%cpl-has-p cpl 'axis-reclaim-rc-backup-trace)))
        (reject "AXIS-BARRIER-LXR-COALESCING requires AXIS-RECLAIM-RC-BACKUP-TRACE"))
      (when (and (%cpl-has-p cpl 'axis-structure-immix)
                 (%cpl-has-p cpl 'axis-reclaim-trace)
                 (not (%cpl-has-p cpl 'axis-nursery-bump-copy)))
        (reject "AXIS-STRUCTURE-IMMIX with AXIS-RECLAIM-TRACE requires AXIS-NURSERY-BUMP-COPY"))
      (when (and (%cpl-has-p cpl 'axis-structure-contiguous)
                 (not (and (%cpl-has-p cpl 'axis-moving-stw-copy)
                           (%cpl-has-p cpl 'axis-nursery-none)
                           (%cpl-has-p cpl 'axis-reclaim-trace)
                           (%cpl-has-p cpl 'axis-barrier-none)
                           (%cpl-has-p cpl 'axis-scope-global)
                           (%cpl-has-p cpl 'axis-concurrency-stw))))
        (reject "AXIS-STRUCTURE-CONTIGUOUS requires STW global non-barrier copying trace axes"))
      (when (and (%cpl-has-p cpl 'axis-structure-freelist)
                 (not (and (%cpl-has-p cpl 'axis-moving-none)
                           (%cpl-has-p cpl 'axis-nursery-none)
                           (%cpl-has-p cpl 'axis-reclaim-trace)
                           (%cpl-has-p cpl 'axis-barrier-none)
                           (%cpl-has-p cpl 'axis-scope-global)
                           (%cpl-has-p cpl 'axis-concurrency-stw))))
        (reject "AXIS-STRUCTURE-FREELIST requires STW global non-moving non-barrier trace axes"))
      (when (and (%cpl-has-p cpl 'axis-nursery-bump-copy)
                 (not (and (%cpl-has-p cpl 'axis-reclaim-trace)
                           (%cpl-has-p cpl 'axis-moving-stw-evacuate)
                           (%cpl-has-p cpl 'axis-barrier-card)
                           (%cpl-has-p cpl 'axis-scope-global)
                           (%cpl-has-p cpl 'axis-concurrency-stw))))
        (reject "AXIS-NURSERY-BUMP-COPY requires STW global evacuating card-barrier trace axes")))))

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
   axis-scope-dlg-r axis-concurrency-concurrent-mark)
  "Claimore v21: DLG-r guarded thread-local nurseries (5-pass inverse peel + OVC), source-local non-atomic barrier, 3-level Strata, Map/Move compaction.")

(deffamily claimore-strong-dlg-family
  (axis-nursery-claimore-ovc-mgc axis-structure-superblock axis-reclaim-claimore-worklist
   axis-moving-triaged-map-move axis-barrier-claimore-source
   axis-scope-strong-dlg axis-concurrency-concurrent-mark)
  "Claimore v21 composed orthogonally with Strong-DLG eager publication.")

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
(%define-family-keyword :claimore-strong-dlg claimore-strong-dlg-family)
(%define-family-keyword :c4 c4-family)
(%define-family-keyword :lxr lxr-family)

(defgeneric assemble-collector-plan (family model domain &key &allow-other-keys)
  (:documentation "Assemble an orthogonal COLLECTOR-PLAN (or classic collector) for FAMILY instance."))

(defgeneric validate-family-host (family model domain base)
  (:method-combination progn)
  (:documentation "Cold CLOS host-contract admission specialized directly on axis mixins (zero TYPEP!)."))

(defmethod validate-family-host progn ((family collector-family) model domain base)
  (declare (ignore family model domain base))
  (values))

(defgeneric %require-scoped-domain (family domain))
(defmethod %require-scoped-domain ((family collector-family) (domain scoped-protection-domain))
  (declare (ignore family domain)) (values))
(defmethod %require-scoped-domain ((family collector-family) domain)
  (declare (ignore domain))
  (error 'clamsara-admission-error
         :family (class-name (class-of family))
         :message "Scoped publication families (Strong-DLG / DLG-r) require a SCOPED-PROTECTION-DOMAIN"))

(defmethod validate-family-host progn ((family axis-scope-strong-dlg) model domain base)
  (declare (ignore model base))
  (%require-scoped-domain family domain))

(defmethod validate-family-host progn ((family axis-scope-dlg-r) model domain base)
  (%require-scoped-domain family domain)
  (unless (eql 1 (reference-color model (with-reference-color model (reference-at model base) 1)))
    (error 'clamsara-admission-error
           :family (class-name (class-of family))
           :message "DLG-r publication requires an OBJECT-MODEL with pointer color bits")))

(defmethod validate-family-host progn ((family axis-barrier-lvb) model domain base)
  (declare (ignore domain))
  (unless (eql 1 (reference-color model (with-reference-color model (reference-at model base) 1)))
    (error 'clamsara-admission-error
           :family (class-name (class-of family))
           :message "C4 LVB requires an OBJECT-MODEL with pointer color bits")))

(defun build-collector-plan (family-designator model domain &rest args &key (base 0) &allow-other-keys)
  "Cold entry point: resolve FAMILY-DESIGNATOR, validate host contracts via VALIDATE-FAMILY-HOST
and VALIDATE-COMPONENT, and assemble the composable v21 COLLECTOR-PLAN."
  (let* ((fclass (resolve-family-class family-designator))
         (family (make-instance fclass))
         (mdom (model-domain model))
         (eff-dom (or domain mdom))
         (mem (model-memory-space model)))
    (when (and domain (not (eq domain mdom)))
      (error 'clamsara-admission-error
             :family (class-name fclass)
             :message "DOMAIN argument must match (MODEL-DOMAIN MODEL) (or be NIL to inherit it)"))
    (validate-family-host family model eff-dom base)
    (when mem (validate-component family mem))
    (apply #'assemble-collector-plan family model eff-dom args)))

;;; ---------------------------------------------------------------------------
;;; Mechanical AMOP Axis Composition Protocol (ZERO leaf-family builders!)
;;; Every family is assembled strictly by CLOS dispatch & method combinations
;;; over its inherited AXIS-* mixins (paper-v21/amop-family-metaclasses.md §4).
;;; ---------------------------------------------------------------------------
(defgeneric axis-build-space (family model domain &key &allow-other-keys)
  (:documentation "Construct the primary space(s) for FAMILY's AXIS-STRUCTURE mixin."))

(defgeneric axis-build-coordination (family space &key &allow-other-keys)
  (:documentation "Construct concurrency coordination for FAMILY's concurrency/reclaim axes."))
(defmethod axis-build-coordination ((f collector-family) space &key &allow-other-keys)
  (declare (ignore f space)) nil)

(defgeneric axis-build-forwarding (family space model &key &allow-other-keys)
  (:documentation "Construct forwarding storage for FAMILY's AXIS-MOVING mixin."))
(defmethod axis-build-forwarding ((f collector-family) space model &key forwarding &allow-other-keys)
  (declare (ignore f space model)) forwarding)

(defgeneric axis-build-publication (family space domain &key &allow-other-keys)
  (:documentation "Construct scope publication state: (VALUES published-roots read-barrier)."))
(defmethod axis-build-publication ((f collector-family) space domain &key &allow-other-keys)
  (declare (ignore f space domain)) (values nil nil))

(defgeneric axis-build-policy (family space coord pub-roots read-barrier &key &allow-other-keys)
  (:documentation "Construct the collector policy component for FAMILY's reclaim/scope/moving axes."))

(defgeneric axis-publication-write-barriers (family space policy pub-roots &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Ordered list of scope/publication write barriers (run BEFORE collector write barriers)."))
(defmethod axis-publication-write-barriers append ((f collector-family) space policy pub-roots &key &allow-other-keys)
  (declare (ignore f space policy pub-roots)) nil)

(defgeneric axis-collector-write-barriers (family space policy coord &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Ordered list of collector write barriers contributed by FAMILY's barrier axes."))
(defmethod axis-collector-write-barriers append ((f collector-family) space policy coord &key &allow-other-keys)
  (declare (ignore f space policy coord)) nil)

(defgeneric axis-read-barriers (family space policy domain pub-roots read-barrier &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Ordered list of read barriers contributed by FAMILY's scope/barrier axes."))
(defmethod axis-read-barriers append ((f collector-family) space policy domain pub-roots read-barrier &key &allow-other-keys)
  (declare (ignore f space policy domain pub-roots read-barrier)) nil)

(defgeneric axis-wire-plan (family plan write-bar read-bar &key &allow-other-keys)
  (:method-combination progn)
  (:documentation "Bind barriers, active policy hooks, and validate the assembled COLLECTOR-PLAN."))

;;; Space axis methods (specialized strictly on disjoint AXIS-STRUCTURE-* mixins!)
(defgeneric axis-track-line-counts-p (family))
(defmethod axis-track-line-counts-p ((f collector-family)) nil)
(defmethod axis-track-line-counts-p ((f axis-reclaim-rc-backup-trace)) t)

(defmethod axis-build-space ((f axis-structure-superblock) model domain
                             &key (base 0) (total-bytes 262144) (block-size 4096)
                                  (grain 16) (blocks-per-mb 4) (mbs-per-sb 2) &allow-other-keys)
  (declare (ignore f domain))
  (make-superblock-space model base (+ base total-bytes)
                         :block-size block-size :grain grain
                         :blocks-per-mb blocks-per-mb :mbs-per-sb mbs-per-sb))

(defmethod axis-build-space ((f axis-structure-regions) model domain
                             &key (base 0) (total-bytes 262144) (region-size 16384)
                                  (card-size 512) (grain 16) &allow-other-keys)
  (declare (ignore f domain))
  (make-region-space model base (+ base total-bytes)
                     :region-size region-size :card-size card-size :grain grain))

(defmethod axis-build-space ((f axis-structure-immix) model domain
                             &key (base 0) (total-bytes 131072) (block-size 4096)
                                  (line-size 256) (grain 16) &allow-other-keys)
  (declare (ignore domain))
  (make-immix-allocator model base (+ base total-bytes)
                        :grain grain :line-size line-size :block-size block-size
                        :track-line-counts (axis-track-line-counts-p f)))

;;; Coordination axis methods (CPL-order-independent!)
(defmethod axis-build-coordination ((f axis-concurrency-concurrent-mark) space &key &allow-other-keys)
  (declare (ignore f space))
  (make-concurrent-mark-coordinator))

(defmethod axis-build-coordination ((f axis-concurrency-concurrent-relocate) space &key &allow-other-keys)
  (declare (ignore f space))
  (make-concurrent-mark-coordinator :satb-capacity nil))

(defmethod axis-build-coordination :around ((f axis-reclaim-claimore-worklist) space &key &allow-other-keys)
  (declare (ignore f space))
  (make-concurrent-mark-coordinator :packet-count 32 :packet-capacity 128 :satb-capacity nil))

;;; Forwarding axis methods (disjoint AXIS-MOVING-* mixins!)
(defmethod axis-build-forwarding ((f axis-moving-stw-evacuate) space model &key forwarding &allow-other-keys)
  (declare (ignore f space))
  (or forwarding (make-in-header-forwarding model)))

(defmethod axis-build-forwarding ((f axis-moving-triaged-map-move) space model &key forwarding &allow-other-keys)
  (declare (ignore f))
  (or forwarding (make-off-heap-forwarding-table model (allocator-indexer space))))

(defmethod axis-build-forwarding ((f axis-moving-concurrent-relocate) space model &key forwarding &allow-other-keys)
  (declare (ignore f))
  (or forwarding (make-off-heap-forwarding-table model (allocator-indexer space))))

;;; Scope publication axis methods (disjoint AXIS-SCOPE-* mixins!)
(defmethod axis-build-publication ((f axis-scope-dlg-r) space domain &key &allow-other-keys)
  (declare (ignore f))
  (let* ((pub-roots (make-dlg-r-published-roots))
         (rb (make-dlg-r-read-barrier space pub-roots :domain (as-epoch-domain domain))))
    (values pub-roots rb)))

;;; Policy axis methods (dispatched strictly on disjoint AXIS-STRUCTURE-* / sub-axes!)
(defmethod axis-build-policy ((f axis-structure-superblock) space coord pub-roots read-barrier
                              &key (stale-threshold 4) &allow-other-keys)
  (declare (ignore f))
  (make-claimore-policy :published-roots pub-roots :read-barrier read-barrier
                        :space space :coord coord :stale-threshold stale-threshold))

(defmethod axis-build-policy ((f axis-reclaim-rc-backup-trace) space coord pub-roots read-barrier
                              &key &allow-other-keys)
  (declare (ignore f coord pub-roots read-barrier))
  (make-lxr-policy space))

(defgeneric %axis-build-region-policy (family space pub-roots read-barrier &key &allow-other-keys))
(defmethod %axis-build-region-policy ((f axis-scope-global) space pub-roots read-barrier
                                      &key (tenuring-threshold 2) (mixed-live-percent 80) &allow-other-keys)
  (declare (ignore f pub-roots read-barrier))
  (make-g1-policy space :tenuring-threshold tenuring-threshold :mixed-live-percent mixed-live-percent))
(defmethod %axis-build-region-policy ((f axis-scope-strong-dlg) space pub-roots read-barrier
                                      &key (tenuring-threshold 2) (mixed-live-percent 80) &allow-other-keys)
  (declare (ignore f pub-roots read-barrier))
  (make-iso-policy space :tenuring-threshold tenuring-threshold :mixed-live-percent mixed-live-percent))
(defmethod %axis-build-region-policy ((f axis-scope-dlg-r) space pub-roots read-barrier
                                      &key (tenuring-threshold 2) (mixed-live-percent 80) &allow-other-keys)
  (declare (ignore f))
  (make-iso-policy space :tenuring-threshold tenuring-threshold :mixed-live-percent mixed-live-percent
                         :published-roots pub-roots :read-barrier read-barrier))
(defmethod %axis-build-region-policy :around ((f axis-moving-concurrent-relocate) space pub-roots read-barrier
                                              &key (reloc-live-percent 80) &allow-other-keys)
  (declare (ignore f pub-roots read-barrier))
  (make-c4-policy space :reloc-live-percent reloc-live-percent))

(defmethod axis-build-policy ((f axis-structure-regions) space coord pub-roots read-barrier
                              &rest args &key &allow-other-keys)
  (declare (ignore coord))
  (apply #'%axis-build-region-policy f space pub-roots read-barrier args))

;;; Orthogonal Write & Read Barrier Contribution Methods (APPEND method combination!)
(defmethod axis-publication-write-barriers append ((f axis-scope-strong-dlg) space policy pub-roots &key &allow-other-keys)
  (declare (ignore f policy pub-roots))
  (list (make-strong-dlg-barrier space)))

(defmethod axis-publication-write-barriers append ((f axis-scope-dlg-r) space policy pub-roots &key &allow-other-keys)
  (declare (ignore f policy))
  (list (make-dlg-r-guard-barrier space pub-roots)))

(defmethod axis-collector-write-barriers append ((f axis-barrier-claimore-source) space policy coord &key &allow-other-keys)
  (declare (ignore f coord))
  (list (make-claimore-source-barrier space policy)))

(defgeneric %axis-card-barrier-for-space (space coord))
(defmethod %axis-card-barrier-for-space (space coord)
  (declare (ignore space coord)) nil)
(defmethod %axis-card-barrier-for-space ((space region-space) coord)
  (when coord (list (make-g1-barrier space coord))))

(defmethod axis-collector-write-barriers append ((f axis-barrier-card) space policy coord &key &allow-other-keys)
  (declare (ignore f policy))
  (%axis-card-barrier-for-space space coord))

(defmethod axis-collector-write-barriers append ((f axis-barrier-lxr-coalescing) space policy coord &key &allow-other-keys)
  (declare (ignore f policy))
  (list (make-lxr-coalescing-barrier space coord)))

(defmethod axis-read-barriers append ((f axis-scope-dlg-r) space policy domain pub-roots read-barrier &key &allow-other-keys)
  (declare (ignore f space policy domain pub-roots))
  (when read-barrier (list read-barrier)))

(defmethod axis-read-barriers append ((f axis-barrier-lvb) space policy domain pub-roots read-barrier &key &allow-other-keys)
  (declare (ignore f policy domain pub-roots read-barrier))
  (list (make-c4-lvb-barrier space)))

;;; Plan Wiring Methods (PROGN method combination — pure CLOS, zero TYPEP!)
(defmethod axis-wire-plan progn ((f collector-family) plan write-bar read-bar &key (bind-barrier t) &allow-other-keys)
  (declare (ignore f))
  (barrier-attach-plan write-bar plan)
  (barrier-attach-plan read-bar plan)
  (when bind-barrier
    (bind-barriers-if-supported (collector-model plan) write-bar read-bar)))

(defmethod axis-wire-plan progn ((f axis-structure-superblock) plan write-bar read-bar &key &allow-other-keys)
  (declare (ignore f write-bar read-bar))
  (setf (clamsara.claimore::%cfp-active-policy (clamsara.claimore::%sbs-pool (plan-mature plan)))
        (plan-policy plan)))

(defun %compose-write-barrier-stages (stages)
  (cond ((null stages) nil)
        ((null (cdr stages)) (car stages))
        (t (apply #'make-barrier-pipeline stages))))

(defun %compose-read-barrier-stages (stages)
  (cond ((null stages) nil)
        ((null (cdr stages)) (car stages))
        (t (apply #'make-read-barrier-pipeline stages))))

;;; ONE General Composed Collector Plan Assembler (ZERO leaf-family builders!)
(defmethod assemble-collector-plan ((f collector-family) model domain
                                    &rest args &key conditionals &allow-other-keys)
  (let* ((space (apply #'axis-build-space f model domain args))
         (coord (apply #'axis-build-coordination f space args))
         (fwd (apply #'axis-build-forwarding f space model args)))
    (multiple-value-bind (pub-roots pub-rb)
        (apply #'axis-build-publication f space domain args)
      (let* ((pol (apply #'axis-build-policy f space coord pub-roots pub-rb args))
             (wb-stages (append (apply #'axis-publication-write-barriers f space pol pub-roots args)
                                (apply #'axis-collector-write-barriers f space pol coord args)))
             (rb-stages (apply #'axis-read-barriers f space pol domain pub-roots pub-rb args))
             (write-bar (%compose-write-barrier-stages wb-stages))
             (read-bar (%compose-read-barrier-stages rb-stages))
             (plan (make-instance 'collector-plan
                                  :family f :model model :domain domain
                                  :mature space
                                  :barriers (or write-bar read-bar)
                                  :coordination coord
                                  :forwarding fwd
                                  :conditionals conditionals
                                  :policy pol)))
        (validate-binding plan)
        (check-admitted-allocator plan space)
        (apply #'axis-wire-plan f plan write-bar read-bar args)
        plan))))

;;; Classic Plan Adapters (Specialized on Axis Mixins — Always Return COLLECTOR-PLAN!)
(defmethod assemble-collector-plan ((f axis-structure-contiguous) model domain
                                    &key (base 0) (total-bytes 65536) forwarding conditionals &allow-other-keys)
  (let* ((half (ash total-bytes -1))
         (src (make-bump-allocator model base (+ base half)))
         (dst (make-bump-allocator model (+ base half) (+ base total-bytes)))
         (col (make-cheney src dst :forwarding forwarding)))
    (make-instance 'collector-plan
                   :family f :model model :domain domain
                   :mature src :forwarding (collector-forwarding col)
                   :conditionals conditionals :policy col)))

(defmethod assemble-collector-plan ((f axis-structure-freelist) model domain
                                    &key (base 0) (total-bytes 65536) (cell-stride 64) conditionals &allow-other-keys)
  (let* ((pool (make-pool-allocator model base (+ base total-bytes) cell-stride))
         (col (make-mark-sweep pool)))
    (make-instance 'collector-plan
                   :family f :model model :domain domain
                   :mature pool :conditionals conditionals :policy col)))

(defmethod assemble-collector-plan ((f axis-nursery-bump-copy) model domain
                                    &key (base 0) (total-bytes 131072) (nursery-bytes nil)
                                         (block-size 4096) (line-size 256) (grain 16)
                                         forwarding conditionals (bind-barrier t) &allow-other-keys)
  (let* ((nbytes (or nursery-bytes (max block-size (logandc2 (ash total-bytes -2) (1- block-size)))))
         (nursery (make-bounded-bump-allocator model base (+ base nbytes) block-size
                                               :requests (make-quantized-requests grain grain block-size)))
         (mature (make-immix-allocator model (+ base nbytes) (+ base total-bytes)
                                       :grain grain :line-size line-size :block-size block-size))
         (bar (make-immix-line-barrier mature))
         (col (make-genimmix nursery mature bar :forwarding forwarding))
         (plan (make-instance 'collector-plan
                              :family f :model model :domain domain
                              :nursery nursery :mature mature :barriers bar
                              :forwarding (collector-forwarding col)
                              :conditionals conditionals :policy col)))
    (barrier-attach-plan bar plan)
    (when bind-barrier (bind-barriers-if-supported model bar nil))
    plan))
