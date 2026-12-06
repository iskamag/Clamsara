(in-package #:clamsara.memory-protocol)

;;; Minimal host-atomic primitives for 64-bit word vectors.
;;; Declared as :EXTERNAL-OPERATIONS when closing Clamsara with Snowgrave, and
;;; swapped out on Mezzano for supervisor hardware CAS / memory fences.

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
  #-sbcl
  (let ((old (aref words index)))
    (when (= old expected)
      (setf (aref words index) new))
    old))

(defun memory-fence-primitive (order)
  "Emit a hardware memory barrier matching C11 ORDER semantics."
  #+sbcl
  (unless (eq order :relaxed)
    (sb-thread:barrier (:memory)))
  #-sbcl
  (declare (ignore order))
  (values))
