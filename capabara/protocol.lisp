(in-package #:capabara)

;;; Shared vocabulary only. Runtime libraries extend these generic protocols;
;;; Capabara owns no scheduler, collector, pager, store, or closure mechanism.

(defconstant +capability-level-0+ :t0)
(defconstant +capability-level-1+ :t1)
(defconstant +capability-level-2+ :t2)

(defconstant +phase-open+ :open)
(defconstant +phase-sealed+ :sealed)
(defconstant +phase-in-use+ :in-use)
(defconstant +phase-retired+ :retired)
(defconstant +phase-failed+ :failed)

(defgeneric capability-of (object)
  (:documentation "Return the shared capability vocabulary entry for OBJECT, or NIL."))
(defmethod capability-of (object) (declare (ignore object)) nil)

(defgeneric owner-of (object)
  (:documentation "Return the party accountable for OBJECT, or NIL."))
(defmethod owner-of (object) (declare (ignore object)) nil)

(defgeneric coverage-of (object)
  (:documentation "Return the declared coverage boundary for OBJECT, or NIL."))
(defmethod coverage-of (object) (declare (ignore object)) nil)

(defgeneric phase-of (object)
  (:documentation "Return the shared phase of OBJECT, or NIL."))
(defmethod phase-of (object) (declare (ignore object)) nil)

(defgeneric charge-of (object)
  (:documentation "Return the charged resource cost of OBJECT, or NIL."))
(defmethod charge-of (object) (declare (ignore object)) nil)

(defgeneric custody-of (object)
  (:documentation "Return the failure-custody owner of OBJECT, or NIL."))
(defmethod custody-of (object) (declare (ignore object)) nil)

(defgeneric capability-level (object)
  (:documentation "Return a shared capability level for OBJECT, or NIL."))
(defmethod capability-level (object) (declare (ignore object)) nil)

(defgeneric admitted-p (object requirement)
  (:documentation "Return true when OBJECT admits REQUIREMENT under its protocol."))
(defmethod admitted-p (object requirement)
  (declare (ignore object requirement))
  nil)

(defstruct (protocol-report (:constructor make-protocol-report
                              (object capability owner coverage phase charge custody)))
  object capability owner coverage phase charge custody)
