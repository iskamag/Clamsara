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
   #:axis-build-publication #:axis-collector-class #:axis-collector-initargs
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
;;; Declarative Cold Joint-Invariant Admission at FINALIZE-INHERITANCE (Gate 5.2!)
;;; ---------------------------------------------------------------------------
(defun %cpl-has-p (cpl class-name)
  (member (find-class class-name nil) cpl))

(defun %count-leaf-axes (cpl leaf-names)
  (loop for sym in leaf-names count (%cpl-has-p cpl sym)))

(defparameter *barrier-leaf-axes*
  '(axis-barrier-none axis-barrier-card axis-barrier-satb
    axis-barrier-claimore-source axis-barrier-lvb axis-barrier-lxr-coalescing))

(defparameter *exclusive-axis-groups*
  '(("AXIS-STRUCTURE"   (axis-structure-contiguous axis-structure-freelist
                         axis-structure-immix axis-structure-regions axis-structure-superblock))
    ("AXIS-NURSERY"     (axis-nursery-none axis-nursery-bump-copy
                         axis-nursery-region-young axis-nursery-claimore-ovc-mgc))
    ("AXIS-RECLAIM"     (axis-reclaim-trace axis-reclaim-rc-backup-trace
                         axis-reclaim-claimore-worklist))
    ("AXIS-MOVING"      (axis-moving-none axis-moving-stw-copy axis-moving-stw-evacuate
                         axis-moving-concurrent-relocate axis-moving-triaged-map-move))
    ("AXIS-SCOPE"       (axis-scope-global axis-scope-strong-dlg axis-scope-dlg-r))
    ("AXIS-CONCURRENCY" (axis-concurrency-stw axis-concurrency-concurrent-mark
                         axis-concurrency-concurrent-relocate))))

(defun %eval-axis-expr (cpl expr)
  (cond ((symbolp expr) (%cpl-has-p cpl expr))
        ((eq (car expr) 'not) (not (%eval-axis-expr cpl (cadr expr))))
        ((eq (car expr) 'and) (every (lambda (sub) (%eval-axis-expr cpl sub)) (cdr expr)))
        ((eq (car expr) 'or) (some (lambda (sub) (%eval-axis-expr cpl sub)) (cdr expr)))
        ((eq (car expr) 'sole-barrier) (= 1 (%count-leaf-axes cpl *barrier-leaf-axes*)))
        (t (error "Unknown axis law expression: ~S" expr))))

;;; Joint compatibility laws: (when-expr must-hold-expr message)
(defparameter *axis-compatibility-laws*
  '((axis-moving-concurrent-relocate
     (and axis-structure-regions axis-nursery-none axis-barrier-lvb (sole-barrier)
          axis-scope-global axis-concurrency-concurrent-relocate)
     "AXIS-MOVING-CONCURRENT-RELOCATE requires AXIS-STRUCTURE-REGIONS, AXIS-NURSERY-NONE, sole AXIS-BARRIER-LVB, AXIS-SCOPE-GLOBAL, and AXIS-CONCURRENCY-CONCURRENT-RELOCATE")
    ((and axis-structure-regions (not axis-moving-concurrent-relocate))
     (and axis-nursery-region-young axis-barrier-card axis-barrier-satb
          axis-moving-stw-evacuate axis-concurrency-concurrent-mark)
     "AXIS-STRUCTURE-REGIONS (non-C4) requires AXIS-NURSERY-REGION-YOUNG, AXIS-BARRIER-CARD, AXIS-BARRIER-SATB, AXIS-MOVING-STW-EVACUATE, and AXIS-CONCURRENCY-CONCURRENT-MARK")
    (axis-concurrency-concurrent-relocate axis-moving-concurrent-relocate
     "AXIS-CONCURRENCY-CONCURRENT-RELOCATE requires AXIS-MOVING-CONCURRENT-RELOCATE")
    (axis-barrier-lvb axis-moving-concurrent-relocate
     "AXIS-BARRIER-LVB requires AXIS-MOVING-CONCURRENT-RELOCATE")
    (axis-nursery-region-young axis-structure-regions
     "AXIS-NURSERY-REGION-YOUNG requires AXIS-STRUCTURE-REGIONS")
    (axis-nursery-bump-copy axis-structure-immix
     "AXIS-NURSERY-BUMP-COPY requires AXIS-STRUCTURE-IMMIX")
    (axis-moving-triaged-map-move axis-structure-superblock
     "AXIS-MOVING-TRIAGED-MAP-MOVE requires AXIS-STRUCTURE-SUPERBLOCK")
    (axis-reclaim-claimore-worklist (and axis-structure-superblock axis-barrier-claimore-source)
     "AXIS-RECLAIM-CLAIMORE-WORKLIST requires AXIS-STRUCTURE-SUPERBLOCK and AXIS-BARRIER-CLAIMORE-SOURCE")
    (axis-nursery-claimore-ovc-mgc (and axis-structure-superblock (not axis-scope-global))
     "AXIS-NURSERY-CLAIMORE-OVC-MGC requires AXIS-STRUCTURE-SUPERBLOCK and a publication scope")
    (axis-reclaim-rc-backup-trace
     (and axis-barrier-lxr-coalescing axis-barrier-satb axis-structure-immix
          axis-scope-global axis-moving-stw-evacuate axis-concurrency-concurrent-mark)
     "AXIS-RECLAIM-RC-BACKUP-TRACE requires AXIS-BARRIER-LXR-COALESCING, AXIS-BARRIER-SATB, AXIS-STRUCTURE-IMMIX, AXIS-SCOPE-GLOBAL, AXIS-MOVING-STW-EVACUATE, and AXIS-CONCURRENCY-CONCURRENT-MARK")
    (axis-barrier-none (sole-barrier)
     "AXIS-BARRIER-NONE cannot be combined with active barrier axes")
    (axis-barrier-claimore-source axis-structure-superblock
     "AXIS-BARRIER-CLAIMORE-SOURCE requires AXIS-STRUCTURE-SUPERBLOCK")
    (axis-structure-superblock
     (and axis-reclaim-claimore-worklist axis-barrier-claimore-source
          axis-moving-triaged-map-move (not axis-scope-global))
     "AXIS-STRUCTURE-SUPERBLOCK requires AXIS-RECLAIM-CLAIMORE-WORKLIST, AXIS-BARRIER-CLAIMORE-SOURCE, AXIS-MOVING-TRIAGED-MAP-MOVE, and a publication scope")
    (axis-barrier-lxr-coalescing axis-reclaim-rc-backup-trace
     "AXIS-BARRIER-LXR-COALESCING requires AXIS-RECLAIM-RC-BACKUP-TRACE")
    ((and axis-structure-immix axis-reclaim-trace) axis-nursery-bump-copy
     "AXIS-STRUCTURE-IMMIX with AXIS-RECLAIM-TRACE requires AXIS-NURSERY-BUMP-COPY")
    (axis-structure-contiguous
     (and axis-moving-stw-copy axis-nursery-none axis-reclaim-trace
          axis-barrier-none axis-scope-global axis-concurrency-stw)
     "AXIS-STRUCTURE-CONTIGUOUS requires STW global non-barrier copying trace axes")
    (axis-structure-freelist
     (and axis-moving-none axis-nursery-none axis-reclaim-trace
          axis-barrier-none axis-scope-global axis-concurrency-stw)
     "AXIS-STRUCTURE-FREELIST requires STW global non-moving non-barrier trace axes")
    (axis-nursery-bump-copy
     (and axis-reclaim-trace axis-moving-stw-evacuate axis-barrier-card
          axis-scope-global axis-concurrency-stw)
     "AXIS-NURSERY-BUMP-COPY requires STW global evacuating card-barrier trace axes")))

(defmethod closer-mop:finalize-inheritance :after ((class family-class))
  (let ((cpl (closer-mop:class-precedence-list class))
        (name (class-name class)))
    (flet ((reject (msg) (error 'clamsara-admission-error :family name :message msg)))
      (dolist (group *exclusive-axis-groups*)
        (unless (= 1 (%count-leaf-axes cpl (second group)))
          (reject (format nil "Family must specify exactly one ~A mixin" (first group)))))
      (unless (plusp (%count-leaf-axes cpl *barrier-leaf-axes*))
        (reject "Family must specify at least one AXIS-BARRIER mixin"))
      (dolist (law *axis-compatibility-laws*)
        (when (and (%eval-axis-expr cpl (first law))
                   (not (%eval-axis-expr cpl (second law))))
          (reject (third law)))))))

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

(defgeneric axis-collector-class (family)
  (:documentation "Return the concrete COLLECTOR-PLAN subclass for FAMILY's axes."))

(defgeneric axis-collector-initargs (family space coord pub-roots read-barrier &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Collect extra MAKE-INSTANCE initargs for FAMILY's concrete COLLECTOR-PLAN subclass."))
(defmethod axis-collector-initargs append ((f collector-family) space coord pub-roots read-barrier
                                           &key &allow-other-keys)
  (declare (ignore f space coord pub-roots read-barrier)) nil)

(defgeneric axis-publication-write-barriers (family space pub-roots &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Ordered list of scope/publication write barriers (run BEFORE collector write barriers)."))
(defmethod axis-publication-write-barriers append ((f collector-family) space pub-roots &key &allow-other-keys)
  (declare (ignore f space pub-roots)) nil)

(defgeneric axis-collector-write-barriers (family space coord &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Ordered list of collector write barriers contributed by FAMILY's barrier axes."))
(defmethod axis-collector-write-barriers append ((f collector-family) space coord &key &allow-other-keys)
  (declare (ignore f space coord)) nil)

(defgeneric axis-read-barriers (family space domain pub-roots read-barrier &key &allow-other-keys)
  (:method-combination append)
  (:documentation "Ordered list of read barriers contributed by FAMILY's scope/barrier axes."))
(defmethod axis-read-barriers append ((f collector-family) space domain pub-roots read-barrier &key &allow-other-keys)
  (declare (ignore f space domain pub-roots read-barrier)) nil)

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

;;; Concrete Collector Class & Initargs Selection (Direct COLLECTOR-PLAN Subclasses!)
(defmethod axis-collector-class ((f axis-structure-superblock)) 'claimore-collector)
(defmethod axis-collector-class ((f axis-reclaim-rc-backup-trace)) 'lxr-collector)
(defgeneric %axis-region-collector-class (family))
(defmethod %axis-region-collector-class ((f axis-scope-global)) 'g1-collector)
(defmethod %axis-region-collector-class ((f axis-scope-strong-dlg)) 'iso-collector)
(defmethod %axis-region-collector-class ((f axis-scope-dlg-r)) 'iso-collector)
(defmethod %axis-region-collector-class :around ((f axis-moving-concurrent-relocate)) 'c4-collector)
(defmethod axis-collector-class ((f axis-structure-regions)) (%axis-region-collector-class f))

(defmethod axis-collector-initargs append ((f axis-structure-superblock) space coord pub-roots read-barrier
                                           &key (stale-threshold 4) &allow-other-keys)
  (declare (ignore f coord pub-roots read-barrier))
  (claimore-collector-initargs :space space :stale-threshold stale-threshold))

(defmethod axis-collector-initargs append ((f axis-reclaim-rc-backup-trace) space coord pub-roots read-barrier
                                           &key &allow-other-keys)
  (declare (ignore f coord pub-roots read-barrier))
  (lxr-collector-initargs space))

(defmethod axis-collector-initargs append ((f axis-nursery-region-young) space coord pub-roots read-barrier
                                           &key (tenuring-threshold 2) (mixed-live-percent 80) &allow-other-keys)
  (declare (ignore f coord pub-roots read-barrier))
  (g1-collector-initargs space :tenuring-threshold tenuring-threshold
                               :mixed-live-percent mixed-live-percent))

(defmethod axis-collector-initargs append ((f axis-scope-dlg-r) space coord pub-roots read-barrier
                                           &key &allow-other-keys)
  (declare (ignore f space coord))
  (list :published-roots pub-roots :read-barrier read-barrier))

(defmethod axis-collector-initargs append ((f axis-moving-concurrent-relocate) space coord pub-roots read-barrier
                                           &key (reloc-live-percent 80) &allow-other-keys)
  (declare (ignore f coord pub-roots read-barrier))
  (c4-collector-initargs space :reloc-live-percent reloc-live-percent))

;;; Orthogonal Write & Read Barrier Contribution Methods (APPEND method combination!)
(defmethod axis-publication-write-barriers append ((f axis-scope-strong-dlg) space pub-roots &key &allow-other-keys)
  (declare (ignore f pub-roots))
  (list (make-strong-dlg-barrier space)))

(defmethod axis-publication-write-barriers append ((f axis-scope-dlg-r) space pub-roots &key &allow-other-keys)
  (declare (ignore f))
  (list (make-dlg-r-guard-barrier space pub-roots)))

(defmethod axis-collector-write-barriers append ((f axis-barrier-claimore-source) space coord &key &allow-other-keys)
  (declare (ignore f coord))
  (list (make-claimore-source-barrier space)))

(defgeneric %axis-card-barrier-for-space (space coord))
(defmethod %axis-card-barrier-for-space (space coord)
  (declare (ignore space coord)) nil)
(defmethod %axis-card-barrier-for-space ((space region-space) coord)
  (when coord (list (make-g1-barrier space coord))))

(defmethod axis-collector-write-barriers append ((f axis-barrier-card) space coord &key &allow-other-keys)
  (declare (ignore f))
  (%axis-card-barrier-for-space space coord))

(defmethod axis-collector-write-barriers append ((f axis-barrier-lxr-coalescing) space coord &key &allow-other-keys)
  (declare (ignore f))
  (list (make-lxr-coalescing-barrier space coord)))

(defmethod axis-read-barriers append ((f axis-scope-dlg-r) space domain pub-roots read-barrier &key &allow-other-keys)
  (declare (ignore f space domain pub-roots))
  (when read-barrier (list read-barrier)))

(defmethod axis-read-barriers append ((f axis-barrier-lvb) space domain pub-roots read-barrier &key &allow-other-keys)
  (declare (ignore f domain pub-roots read-barrier))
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
        plan))

(defun %compose-write-barrier-stages (stages)
  (cond ((null stages) nil)
        ((null (cdr stages)) (car stages))
        (t (apply #'make-barrier-pipeline stages))))

(defun %compose-read-barrier-stages (stages)
  (cond ((null stages) nil)
        ((null (cdr stages)) (car stages))
        (t (apply #'make-read-barrier-pipeline stages))))

;;; ONE General Composed Collector Plan Assembler (ZERO wrapper plans, ZERO leaf builders!)
(defmethod assemble-collector-plan ((f collector-family) model domain
                                    &rest args &key conditionals &allow-other-keys)
  (let* ((space (apply #'axis-build-space f model domain args))
         (coord (apply #'axis-build-coordination f space args))
         (fwd (apply #'axis-build-forwarding f space model args)))
    (multiple-value-bind (pub-roots pub-rb)
        (apply #'axis-build-publication f space domain args)
      (let* ((wb-stages (append (apply #'axis-publication-write-barriers f space pub-roots args)
                                (apply #'axis-collector-write-barriers f space coord args)))
             (rb-stages (apply #'axis-read-barriers f space domain pub-roots pub-rb args))
             (write-bar (%compose-write-barrier-stages wb-stages))
             (read-bar (%compose-read-barrier-stages rb-stages))
             (extra-initargs (apply #'axis-collector-initargs f space coord pub-roots pub-rb args))
             (plan (apply #'make-instance (axis-collector-class f)
                          :family f :model model :domain domain
                          :mature space
                          :barriers (or write-bar read-bar)
                          :coordination coord
                          :forwarding fwd
                          :conditionals conditionals
                          extra-initargs)))
        (validate-binding plan)
        (check-admitted-allocator plan space)
        (apply #'axis-wire-plan f plan write-bar read-bar args)
        plan))))

;;; Classic Collectors (Direct COLLECTOR-PLAN Subclasses — Zero Wrapper Objects!)
(defmethod assemble-collector-plan ((f axis-structure-contiguous) model domain
                                    &key (base 0) (total-bytes 65536) forwarding conditionals &allow-other-keys)
  (declare (ignore domain))
  (let* ((half (ash total-bytes -1))
         (src (make-bump-allocator model base (+ base half)))
         (dst (make-bump-allocator model (+ base half) (+ base total-bytes))))
    (make-cheney src dst :forwarding forwarding :family f :conditionals conditionals)))

(defmethod assemble-collector-plan ((f axis-structure-freelist) model domain
                                    &key (base 0) (total-bytes 65536) (cell-stride 64) conditionals &allow-other-keys)
  (declare (ignore domain))
  (let ((pool (make-pool-allocator model base (+ base total-bytes) cell-stride)))
    (make-mark-sweep pool :family f :conditionals conditionals)))

(defmethod assemble-collector-plan ((f axis-nursery-bump-copy) model domain
                                    &key (base 0) (total-bytes 131072) (nursery-bytes nil)
                                         (block-size 4096) (line-size 256) (grain 16)
                                         forwarding conditionals (bind-barrier t) &allow-other-keys)
  (declare (ignore domain))
  (let* ((nbytes (or nursery-bytes (max block-size (logandc2 (ash total-bytes -2) (1- block-size)))))
         (nursery (make-bounded-bump-allocator model base (+ base nbytes) block-size
                                               :requests (make-quantized-requests grain grain block-size)))
         (mature (make-immix-allocator model (+ base nbytes) (+ base total-bytes)
                                       :grain grain :line-size line-size :block-size block-size))
         (bar (make-immix-line-barrier mature))
         (plan (make-genimmix nursery mature bar :forwarding forwarding
                                                 :family f :conditionals conditionals)))
    (barrier-attach-plan bar plan)
    (when bind-barrier (bind-barriers-if-supported model bar nil))
    plan))
