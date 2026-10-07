;;;; Client-owned read operations over actual active staging receipts.
;;;; No live object-start interpretation is consulted, and no mutable location
;;;; or stage receipt escapes through the value visitor.
(in-package #:clamsara)

(defgeneric read-staged-object-byte (model stage offset)
  (:documentation "Read an active owned staged payload byte. A standalone read
admits the complete interval; an existing protected stage borrow permits bounded
scalar validation. This operation does not grant installation or source liveness."))
(defgeneric map-staged-object-bytes (model stage visitor)
  (:documentation "Under one complete staged interval admission, hold a real
stage borrow and visit each payload byte in ascending offset order. The visitor
receives values, never stage/location handles. Release and install refuse until
all callbacks leave; ERROR/THROW preserve the original exit and balance the borrow."))
(defgeneric visit-staged-object-byte (visitor offset value))
(defmethod visit-staged-object-byte ((visitor function) offset value)
  (funcall visitor offset value))

(defun %host-read-stage-byte-valid (model stage offset)
  (unless (and (host-staged-object-p stage)
               (eq model (host-staged-object-model stage))
               (eq :active (host-staged-object-state stage))
               (typep offset 'fixnum) (<= 0 offset) (< offset (host-staged-object-size stage)))
    (%staging-buffer-reject :invalid-staged-byte))
  ;; Positive borrows exist only inside an admitted model mapper. They exclude
  ;; release/install, so scalar access does not rescan its complete source span.
  (unless (plusp (host-staged-object-borrows stage))
    (%host-validate-active-stage model stage))
  stage)
(defmethod read-staged-object-byte ((model host-object-model) stage offset)
  (%host-bound-model model)
  (%host-read-stage-byte-valid model stage offset)
  (aref (%host-stage-byte-storage stage) (+ (%host-stage-byte-offset stage) offset)))
(defmethod map-staged-object-bytes ((model host-object-model) stage visitor)
  (%host-bound-model model)
  (%host-validate-active-stage model stage)
  (incf (host-staged-object-borrows stage))
  (unwind-protect
       (dotimes (offset (host-staged-object-size stage))
         (visit-staged-object-byte visitor offset (read-staged-object-byte model stage offset)))
    (decf (host-staged-object-borrows stage)))
  (values))

(defun %word-read-stage-byte-valid (model stage offset)
  (unless (and (clamsara.word-model::staged-object-p stage)
               (eq model (clamsara.word-model::staged-object-owner stage))
               (eq :active (clamsara.word-model::staged-object-state stage))
               (typep offset 'fixnum) (<= 0 offset)
               (< offset (clamsara.word-model::staged-object-size stage)))
    (%staging-buffer-reject :invalid-staged-byte))
  (unless (plusp (clamsara.word-model::staged-object-borrows stage))
    (clamsara.word-model::check-stage model stage))
  stage)
(defmethod read-staged-object-byte ((model clamsara.word-model::bound-word-object-model) stage offset)
  (%word-read-stage-byte-valid model stage offset)
  (aref (clamsara.word-model::stage-byte-storage stage)
        (+ (clamsara.word-model::stage-byte-offset stage) offset)))
(defmethod map-staged-object-bytes ((model clamsara.word-model::bound-word-object-model) stage visitor)
  (clamsara.word-model::check-stage model stage)
  (incf (clamsara.word-model::staged-object-borrows stage))
  (unwind-protect
       (dotimes (offset (clamsara.word-model::staged-object-size stage))
         (visit-staged-object-byte visitor offset (read-staged-object-byte model stage offset)))
    (decf (clamsara.word-model::staged-object-borrows stage)))
  (values))
