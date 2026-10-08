;;;; Descending nursery relation query, independent of publication/liveness owners.
;;;; The CPU algorithm in ../bitmatrices is the reference, not a rooted trace.
(in-package #:clamsara)

(defun %peel-query-refusal (matrix roots representatives unknown active next pass-limit
                            node-count node-count-p)
  ;; Shared admission for both implementations. Refusal precedes all writes.
  (unless (and (typep matrix 'simple-bit-vector) (typep roots 'simple-bit-vector)
               (typep unknown 'simple-bit-vector) (typep active 'simple-bit-vector)
               (typep next 'simple-bit-vector)
               (or (typep representatives 'simple-vector)
                   (typep representatives '(simple-array fixnum (*)))
                   (typep representatives '(simple-array (unsigned-byte 8) (*)))
                   (typep representatives '(simple-array (unsigned-byte 16) (*)))
                   (typep representatives '(simple-array (unsigned-byte 32) (*)))))
    (return-from %peel-query-refusal :invalid-representation))
  (let ((n (if node-count-p node-count (length roots))))
    (unless (and (typep n 'fixnum) (plusp n)
                 (<= n (floor most-positive-fixnum n)))
      (return-from %peel-query-refusal :invalid-domain))
    (unless (if node-count-p
                (and (>= (length matrix) (* n n)) (>= (length roots) n)
                     (>= (length unknown) n) (>= (length representatives) n)
                     (>= (length active) n) (>= (length next) n))
                (and (= (length matrix) (* n n)) (= (length unknown) n)
                     (= (length representatives) n) (= (length active) n) (= (length next) n)))
      (return-from %peel-query-refusal :capacity-mismatch))
    (unless (and (typep pass-limit 'fixnum) (<= 0 pass-limit)
                 (<= pass-limit (floor most-positive-fixnum (* n n))))
      (return-from %peel-query-refusal :invalid-pass-bound))
    (when (or (eq active next) (eq active matrix) (eq active roots) (eq active unknown)
              (eq next matrix) (eq next roots) (eq next unknown))
      (return-from %peel-query-refusal :scratch-alias))
    (dotimes (row n)
      (let ((representative (aref representatives row)))
        (unless (and (typep representative 'fixnum)
                     (<= 0 representative) (< representative n)
                     (eql (aref representatives representative) representative))
          (return-from %peel-query-refusal :invalid-span-map)))))
  nil)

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
  (let ((reason (%peel-query-refusal matrix roots representatives unknown active next
                                     pass-limit node-count node-count-p)))
    (when reason (return-from %peel-retained-granules (values nil 0 nil 0 reason))))
  (let ((n (if node-count-p node-count (length roots))))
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

(defun %contiguous-peel-components-p (representatives n)
  (declare (optimize (speed 3) (safety 1)))
  ;; Canonical representatives must lie inside each equal-representative run.
  ;; A repeated noncontiguous component cannot satisfy that in both runs.
  ;; Allocation spans join intervals, so real nursery components have this form.
  (loop for first = 0 then end while (< first n)
        for representative = (aref representatives first)
        for end = (loop for i from (1+ first) below n
                        while (= representative (aref representatives i))
                        finally (return i))
        always (<= first representative (1- end))))

(defun %peel-bitvector-granules (matrix roots representatives unknown active next
                                rows views group-mask row-work changed pass-limit
                                &optional (node-count nil node-count-p))
  "Descending query using cold row/prefix views and three caller-owned N-bit planes.
ROWS are displaced views into MATRIX; VIEWS are ROOTS, UNKNOWN, ACTIVE, NEXT
prefixes. The owning component binds these once during construction, inventories
every header and scratch backing, and keeps them private. No allocation or heap
object traversal occurs here. General noncontiguous component maps retain the
scalar reference semantics; allocation-span components use native bit operations."
  (declare (optimize (speed 3) (safety 1)))
  (let ((reason (%peel-query-refusal matrix roots representatives unknown active next
                                     pass-limit node-count node-count-p)))
    (when reason (return-from %peel-bitvector-granules (values nil 0 nil 0 reason))))
  (let ((n (if node-count-p node-count (length roots))))
    (unless (%contiguous-peel-components-p representatives n)
      (return-from %peel-bitvector-granules
        (%peel-retained-granules matrix roots representatives unknown active next pass-limit n)))
    (locally
      ;; The cold owner supplies these private views, after public input
      ;; admission above. No declaration weakens malformed-input refusal.
      (declare (type simple-vector rows views)
               (type bit-vector group-mask row-work changed)
               (type (simple-array * (*)) representatives))
      (let ((root-view (aref views 0)) (unknown-view (aref views 1))
            (active-view (aref views 2)) (next-view (aref views 3)) (visited 0)
            (singletons-p (loop for row below n always (= row (aref representatives row)))))
        (declare (type fixnum n pass-limit visited)
                 (type bit-vector root-view unknown-view active-view next-view))
        (fill active-view 1)
        (fill group-mask 0)
        (dotimes (pass pass-limit)
          (bit-ior root-view root-view next-view)
          (if singletons-p
              (dotimes (row n)
                (when (= 1 (bit active-view row))
                  (incf visited n)
                  (if (= 1 (bit unknown-view row))
                      (fill row-work 1)
                      (bit-ior (aref rows row) (aref rows row) row-work))
                  (setf (bit row-work row) 0)
                  (bit-ior row-work next-view next-view)))
              (progn
                (loop for first = 0 then end while (< first n)
                      for representative = (aref representatives first)
                      for end = (loop for i from (1+ first) below n
                                      while (= representative (aref representatives i))
                                      finally (return i)) do
                  ;; A span is indivisible, not a fake self-root/cycle.
                  (fill group-mask 1 :start first :end end)
                  (loop for row from first below end when (= 1 (bit active-view row)) do
                    (incf visited n)
                    (if (= 1 (bit unknown-view row))
                        (bit-not group-mask row-work)
                        (bit-andc2 (aref rows row) group-mask row-work))
                    (bit-ior row-work next-view next-view))
                  (fill group-mask 0 :start first :end end))
                (loop for first = 0 then end while (< first n)
                      for representative = (aref representatives first)
                      for end = (loop for i from (1+ first) below n
                                      while (= representative (aref representatives i))
                                      finally (return i)) do
                  (when (position 1 next-view :start first :end end)
                    (fill next-view 1 :start first :end end)))))
          (bit-and active-view next-view next-view)
          (bit-xor active-view next-view changed)
          (bit-and next-view next-view active-view)
          (unless (position 1 changed)
            (return-from %peel-bitvector-granules (values active (1+ pass) t visited nil))))
        (values active pass-limit nil visited nil)))))
