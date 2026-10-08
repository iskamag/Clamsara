;;;; Descending nursery relation query, independent of publication/liveness owners.
;;;; The CPU algorithm in ../bitmatrices is the reference, not a rooted trace.
(in-package #:clamsara)

(defun %peel-retained-granules (matrix roots representatives unknown active next pass-limit
                                &optional (node-count nil node-count-p))
  "Compute a conservative descending relation query in caller-owned scratch.
MATRIX is a row-major simple bit vector. ROOTS and UNKNOWN are N-bit simple
vectors; UNKNOWN marks source rows whose outgoing relation is incomplete.
REPRESENTATIVES is a canonical N-fixnum map in a simple general, fixnum or UB8/16/32 vector,
describing indivisible spanning components:
every member maps directly to a representative which maps to itself. Ordinary
edges within a component cannot sustain that component's liveness.

ACTIVE and NEXT are distinct N-bit simple scratch vectors, distinct from all
inputs. Start with all granules retained. Each pass keeps root components and
components targeted by retained different components. Any pass count, including
zero, conservatively retains the rooted graph when incoming/row/span coverage
is complete. Unrooted cycles between components can remain at convergence.

Return ACTIVE, passes performed, fixed-point boolean, relation cells examined,
and NIL. Refusal returns NIL, 0, NIL, 0 and a reason without changing scratch.
This query neither validates semantic coverage nor acquires an epoch, scans
objects, registers publication locations, reclaims storage or advances a
checkpoint. The caller supplies stable inputs and owns those obligations.
Without NODE-COUNT all input capacities must match exactly. When supplied,
NODE-COUNT selects the first N nodes and row-major N*N matrix bits from handles
with at least those capacities. No input or scratch tail is read or changed."
  ;; Validation precedes all scratch mutation. No CLOS, callbacks, consing,
  ;; general graph records, or hidden per-pass storage belong to this kernel.
  (unless (and (typep matrix 'simple-bit-vector) (typep roots 'simple-bit-vector)
               (typep unknown 'simple-bit-vector) (typep active 'simple-bit-vector)
               (typep next 'simple-bit-vector)
               (or (typep representatives 'simple-vector)
                   (typep representatives '(simple-array fixnum (*)))
                   (typep representatives '(simple-array (unsigned-byte 8) (*)))
                   (typep representatives '(simple-array (unsigned-byte 16) (*)))
                   (typep representatives '(simple-array (unsigned-byte 32) (*)))))
    (return-from %peel-retained-granules (values nil 0 nil 0 :invalid-representation)))
  (let ((n (if node-count-p node-count (length roots))))
    (unless (and (typep n 'fixnum) (plusp n)
                 (<= n (floor most-positive-fixnum n)))
      (return-from %peel-retained-granules (values nil 0 nil 0 :invalid-domain)))
    (unless (if node-count-p
                (and (>= (length matrix) (* n n)) (>= (length roots) n)
                     (>= (length unknown) n) (>= (length representatives) n)
                     (>= (length active) n) (>= (length next) n))
                (and (= (length matrix) (* n n)) (= (length unknown) n)
                     (= (length representatives) n) (= (length active) n) (= (length next) n)))
      (return-from %peel-retained-granules (values nil 0 nil 0 :capacity-mismatch)))
    (unless (and (typep pass-limit 'fixnum) (<= 0 pass-limit)
                 (<= pass-limit (floor most-positive-fixnum (* n n))))
      (return-from %peel-retained-granules (values nil 0 nil 0 :invalid-pass-bound)))
    (when (or (eq active next) (eq active matrix) (eq active roots) (eq active unknown)
              (eq next matrix) (eq next roots) (eq next unknown))
      (return-from %peel-retained-granules (values nil 0 nil 0 :scratch-alias)))
    (dotimes (row n)
      (let ((representative (aref representatives row)))
        (unless (and (typep representative 'fixnum)
                     (<= 0 representative) (< representative n)
                     (eql (aref representatives representative) representative))
          (return-from %peel-retained-granules (values nil 0 nil 0 :invalid-span-map)))))
    (dotimes (row n) (setf (sbit active row) 1))
    (let ((visited 0))
      (declare (type fixnum visited pass-limit))
      (dotimes (pass pass-limit)
        (dotimes (row n) (setf (sbit next row) (sbit roots row)))
        (dotimes (row n)
          (when (= 1 (sbit active row))
            (let ((source (aref representatives row)) (offset (* row n))
                  (unknown-p (= 1 (sbit unknown row))))
              (declare (type fixnum source offset))
              (dotimes (column n)
                (incf visited)
                (when (and (/= source (aref representatives column))
                           (or unknown-p (= 1 (sbit matrix (+ offset column)))))
                  (setf (sbit next column) 1))))))
        ;; Expand the component constraint without adding fake reference
        ;; cycles. This also pins every member when any member is a root.
        (dotimes (row n)
          (when (= 1 (sbit next row))
            (setf (sbit next (aref representatives row)) 1)))
        (let ((changed nil))
          (dotimes (row n)
            (let ((kept (logand (sbit active row)
                               (sbit next (aref representatives row)))))
              (unless (= kept (sbit active row)) (setf changed t))
              (setf (sbit active row) kept)))
          (unless changed
            (return-from %peel-retained-granules (values active (1+ pass) t visited nil)))))
      (values active pass-limit nil visited nil))))
