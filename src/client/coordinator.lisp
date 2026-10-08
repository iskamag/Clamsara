;;;; src/client/coordinator.lisp -- paper-v14 threst coordinator protocol.
;;;; The COORDINATOR class itself is part of the construction component graph;
;;;; this file declares only the host-callable protocol so it can be loaded
;;;; before concrete component implementations.

(in-package #:clamsara)

(defgeneric request-safepoint (coordinator scope reason))
(defgeneric await-safepoint (coordinator token))
(defgeneric release-safepoint (coordinator token))
(defgeneric raw-allocation-execution-admitted-p (coordinator plan allocator)
  (:documentation "Certify the actual caller's raw allocator authority, including
collector preparation while the plan is collecting. Ordinary actor admission
does not imply administrative allocation authority. Return T/NIL and optionally
an owner-preallocated condition on a normal no-effect NIL refusal. The complete
qualified query precedes delivery; unknown exits propagate unchanged. Unsupported
or malformed clients retain the legacy refusal/native-admission boundary."))
(defmethod raw-allocation-execution-admitted-p ((coordinator t) plan allocator)
  (declare (ignore coordinator plan allocator)) nil)
