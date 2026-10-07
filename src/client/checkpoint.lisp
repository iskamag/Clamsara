;;;; Collector-owned image boundary and opaque host coverage. No target fallback.
(in-package #:clamsara)

(defgeneric begin-collector-checkpoint (plan mode actors))
(defgeneric prepare-checkpoint-actor (plan lease actor coverage))
(defgeneric map-checkpoint-ranges (plan lease actor visit))
(defgeneric end-collector-checkpoint (plan lease))
(defgeneric restore-collector-checkpoint (plan mode))
(defgeneric activate-collector-checkpoint (plan))

;;; Irreversibly fence new collector entry without acquiring a stop or lease.
;;; This is not quiescence: in-flight work and root coverage remain host-owned.
;;; Success returns :CLOSED and the first reason; unsupported owners acquire
;;; nothing and return NIL, :UNSUPPORTED-PROFILE.
(defgeneric close-collector-admission (plan reason))
(defmethod close-collector-admission ((plan t) reason)
  (declare (ignore plan reason)) (values nil :unsupported-profile))

;;; Every distinct owner in the frozen component graph validates its own
;;; carried state. Support is explicit: an unadmitted subclass must not inherit
;;; a parent's approval for additional state. Validators are read-only, bounded
;;; and return exactly T/NIL, with NIL reason only on success.
(defgeneric checkpoint-owner-supported-p (owner configuration mode))
(defgeneric checkpoint-owner-valid-p (owner configuration mode))
(defmethod checkpoint-owner-supported-p ((owner t) configuration mode)
  (declare (ignore owner configuration mode)) nil)
(defmethod checkpoint-owner-valid-p ((owner t) configuration mode)
  (declare (ignore owner configuration mode)) (values nil :restore-failed))

;;; Owner-local opt-in, not a central list or registry. Extensions supply their
;;; own public methods and may combine inherited invariant validators.
(defmacro %define-settled-checkpoint-owner (class)
  `(defmethod checkpoint-owner-supported-p ((owner ,class) configuration mode)
     (declare (ignore configuration))
     (and (eq mode :settled) (eq (class-of owner) (find-class ',class)))))

;;; The host freezes complete membership before Begin. Admission checks that
;;; same vector; it must not construct a second actor set from a later snapshot.
(defgeneric checkpoint-actors-admitted-p (coordinator plan actors))
(defgeneric checkpoint-actor-gated-p (plan actor))
(defgeneric collector-execution-admitted-p (coordinator plan))
;;; A successful pin retains both writable-root coverage and the dispatch gate
;;; for this actor/generation. Root snapshot acceptance alone is insufficient.
(defgeneric retain-checkpoint-actor-coverage (coordinator plan actor coverage))
(defgeneric release-checkpoint-actor-coverage (coordinator pin))

(defmethod checkpoint-actors-admitted-p ((coordinator t) plan actors)
  (declare (ignore coordinator plan actors))
  (values nil :unsupported-mode))
(defmethod checkpoint-actor-gated-p ((plan t) actor)
  (declare (ignore plan actor)) nil)
(defmethod collector-execution-admitted-p ((coordinator t) plan)
  (declare (ignore coordinator plan)) nil)
(defmethod retain-checkpoint-actor-coverage ((coordinator t) plan actor coverage)
  (declare (ignore coordinator plan actor coverage))
  (values nil :incomplete-coverage))

;;; Object representations validate their own carried tables, planes, handles
;;; and epochs. The runtime does not interpret a concrete model's slots.
(defgeneric object-model-checkpoint-supported-p (model mode))
(defgeneric object-model-checkpoint-valid-p (model configuration mode))
(defgeneric object-model-checkpoint-root-valid-p (model value))
(defmethod object-model-checkpoint-supported-p ((model t) mode)
  (declare (ignore model mode)) nil)
(defmethod object-model-checkpoint-valid-p ((model t) configuration mode)
  (declare (ignore model configuration mode))
  (values nil :restore-failed))
(defmethod object-model-checkpoint-root-valid-p ((model t) value)
  (declare (ignore model value)) nil)
