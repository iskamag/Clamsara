;;;; src/client/atomics.lisp -- paper-v14 atomic operations.
;;;; Order validation and width/alignment capability checks belong to binding.
;;;; There are intentionally no host-read/write fallbacks.

(in-package #:clamsara)

(defgeneric atomic-load (atomics place order))
(defgeneric atomic-store (atomics place value order))
(defgeneric atomic-cas (atomics place old new order))
(defgeneric atomic-fetch-add (atomics place delta order))
(defgeneric atomic-bit-set (atomics place index order))
(defgeneric atomic-bit-clear (atomics place index order))
(defgeneric fence (atomics order))

;; Optional cold construction and authority for genuinely concurrent clients.
;; The serialized hosted client deliberately does not opt in.
(defgeneric atomic-word-limit (atomics))
(defgeneric make-atomic-word (atomics initial-value))
(defgeneric atomic-execution-identity (atomics))
(defmethod atomic-word-limit ((atomics t)) nil)
(defmethod make-atomic-word ((atomics t) initial-value)
  (declare (ignore initial-value)) (values nil :unsupported))
(defmethod atomic-execution-identity ((atomics t)) nil)

;;; One actual typed word, without a separately allocated place per element.
;;; Exact full-call receipt: observed UB32 value, :COMPLETE, NIL. Sequential
;;; ordering includes both the vector operation and publication-control words.
(defgeneric atomic-u32-vector-supported-p (atomics))
(defmethod atomic-u32-vector-supported-p ((atomics t)) nil)
(defgeneric atomic-u32-load (atomics vector index))
(defgeneric atomic-u32-cas (atomics vector index old new))
