;;;; Shared geometry for backend retirement; no object or field traversal.
(in-package #:clamsara)

(defun %nursery-retirement-authority-values
    (model space cycle &optional (facts nil fp) (retained nil rp)
                                (coverage nil cp) (valid nil vp) &rest excess)
  (declare (dynamic-extent excess))
  (unless (and fp rp cp vp (null excess)) (%runtime-reject :fatal-invariant))
  (when (and (null facts) (null retained) (null coverage) (null valid))
    (return-from %nursery-retirement-authority-values (values nil nil)))
  (unless (and (eq valid t) (typep facts 'nursery-relations)
               (eq space (%nr-space facts)) (eq facts (%nursery-relations space))
               (eq model (%space-model space))
               (eq (%cycle-configuration cycle) (%space-configuration space))
               (eq coverage (%cycle-coverage cycle)) coverage
               (eq retained (aref (%nr-planes facts) 5))
               (typep retained 'simple-bit-vector)
               (>= (length retained) (%nr-nodes facts)))
    (%runtime-reject :fatal-invariant))
  ;; The query must select complete allocation-span components. A retained
  ;; adjacent granule may contain a live allocation in a different Q cell;
  ;; it does not forbid reclaiming an empty boundary cell in that granule.
  (let ((representatives (%nr-representatives facts)) (n (%nr-nodes facts)))
    (dotimes (row n)
      (let ((representative (aref representatives row)))
        (unless (and (typep representative 'fixnum) (<= 0 representative) (< representative n)
                     (= (sbit retained row) (sbit retained representative)))
          (%runtime-reject :fatal-invariant)))))
  (values facts retained))

(defun %nursery-retirement-inputs (model space cycle)
  (unless (and (typep cycle 'sequential-cycle) (typep space 'claimore-nursery-space)
               (eq model (%space-model space)))
    (return-from %nursery-retirement-inputs (values nil nil)))
  (multiple-value-call #'%nursery-retirement-authority-values
    (values model space cycle)
    (%nursery-granule-retirement-authority (%cycle-plan cycle) space cycle)))

(defun %enter-nursery-model-retirement (model space cycle)
  ;; The driver admits one full GF invocation. Claim before its first callback;
  ;; a second NEXT or recursive primary cannot retire/debit the same starts.
  (unless (and (typep cycle 'sequential-cycle) (typep space 'claimore-nursery-space)
               (eq model (%space-model space)) (%cycle-commit-started-p cycle)
               (eq (%cycle-configuration cycle) (%space-configuration space))
               (eq (%plan-state (%cycle-plan cycle)) :collecting))
    (return-from %enter-nursery-model-retirement nil))
  (unless (eq (%cycle-phase cycle) :nursery-model-retirement-admitted)
    (%runtime-reject :fatal-invariant))
  (setf (%cycle-phase cycle) :nursery-model-retirement-entered)
  t)

(defun %finish-nursery-model-retirement (cycle)
  (unless (eq (%cycle-phase cycle) :nursery-model-retirement-entered)
    (%runtime-reject :fatal-invariant))
  ;; Physical completion is visible before outer qualifiers finish; only their
  ;; full normal receipt plus this marker admits the driver's bitmap mutation.
  (setf (%cycle-phase cycle) :nursery-model-retired)
  (values))

(defun %next-nursery-dead-range (facts retained cursor)
  "Return the union of Q-expanded dead granules as nonoverlapping ranges.
The authority owner separately proves complete allocation-span selection.
Every allocation occupying a selected Q cell charges that whole cell, touches
its dead granule and therefore belongs to a completely dead span component."
  (let* ((n (%nr-nodes facts))
         (first (position 0 retained :start cursor :end n)))
    (unless first (return-from %next-nursery-dead-range (values nil nil n)))
    (let* ((end (or (position 1 retained :start first :end n) n))
           (g (%nr-granule facts)) (q (%nr-quantum facts)) (extent (%nr-extent facts))
           (start-offset (* q (floor (* first g) q)))
           (end-offset (min extent (* q (ceiling (min extent (* end g)) q)))))
      ;; Several dead runs can select the same empty boundary Q cell even when
      ;; a conservative retained granule separates them. Merge before counting.
      (loop for next = (position 0 retained :start end :end n)
            while (and next (<= (* q (floor (* next g) q)) end-offset)) do
              (setf end (or (position 1 retained :start next :end n) n)
                    end-offset (min extent (* q (ceiling (min extent (* end g)) q)))))
      (values start-offset end-offset end))))

(defun %nursery-start-population-values (bound &optional (count nil present) &rest excess)
  (declare (dynamic-extent excess))
  (unless (and present (null excess) (typep count '(integer 0 #.most-positive-fixnum))
               (<= count bound))
    (%runtime-reject :fatal-invariant))
  count)

(defun %count-nursery-dead-starts (space facts retained)
  (let ((population 0) (cursor 0) (base (%space-base space)) (q (%nr-quantum facts)))
    (loop
      (multiple-value-bind (start end next) (%next-nursery-dead-range facts retained cursor)
        (unless start (return population))
        (incf population
              (multiple-value-call #'%nursery-start-population-values
                (values (/ (- end start) q))
                (count-object-starts (%space-object-start-map space) (+ base start) (+ base end))))
        (setf cursor next)))))
