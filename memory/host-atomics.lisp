(in-package #:clamsara.memory-protocol)

;;; Minimal 2-primitive host-atomic seam for 64-bit word vectors.
;;; Declared as :EXTERNAL-OPERATIONS when closing Clamsara with Snowgrave, and
;;; swapped out on Mezzano for supervisor hardware CAS / memory fences / PAUSE.
;;; Portable higher-level helpers (POWER-OF-TWO-P, ATOMIC-ADD/INC/DEC-U64,
;;; SPIN-LOCK/UNLOCK-U64, SPIN-LOOP-HINT) live in memory/protocol.lisp so
;;; Snowgrave closes them directly into every unit without extra external ops.

#-(or sbcl ccl mezzano)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (error "CLAMSARA.MEMORY-PROTOCOL requires real atomic primitives (SBCL, CCL, or Mezzano)."))

#+ccl
(defparameter *ccl-atomic-locks*
  (let ((locks (make-array 64)))
    (dotimes (i 64 locks)
      (setf (svref locks i) (ccl:make-lock "clamsara-u64-atomic")))))

#+ccl
(defparameter *ccl-fence-cell* (vector 0))

(declaim (inline cas-u64-vector memory-fence-primitive))

(defun cas-u64-vector (words index expected new)
  "Hardware atomic compare-and-swap on (SIMPLE-ARRAY (UNSIGNED-BYTE 64) (*)) WORDS at INDEX.
Returns the previous 64-bit word observed at INDEX."
  (declare (optimize (speed 3) (safety 1))
           (type (simple-array (unsigned-byte 64) (*)) words)
           (type fixnum index)
           (type (unsigned-byte 64) expected new))
  #+sbcl
  (sb-ext:cas (aref words index) expected new)
  #+ccl
  (let ((lock (svref (the simple-vector *ccl-atomic-locks*) (logand index 63))))
    (ccl:with-lock-grabbed (lock)
      (let ((old (aref words index)))
        (when (= old expected)
          (setf (aref words index) new))
        old)))
  #+mezzano
  (mezzano.extensions:compare-and-swap (aref words index) expected new))

(defun memory-fence-primitive (order)
  "Emit a hardware memory barrier matching C11 ORDER semantics, or a CPU
spin-wait pause/relax hint when ORDER is :PAUSE."
  #+sbcl
  (cond
    ((eq order :pause) (sb-ext:spin-loop-hint))
    ((not (eq order :relaxed)) (sb-thread:barrier (:memory))))
  #+ccl
  (cond
    ((eq order :pause) (ccl:process-allow-schedule))
    ((not (eq order :relaxed))
     (ccl::conditional-store (svref (the simple-vector *ccl-fence-cell*) 0) 0 0)))
  #+mezzano
  (cond
    ((eq order :pause) (mezzano.internals::cpu-relax))
    ((not (eq order :relaxed)) (mezzano.internals::%memory-barrier)))
  (values))
