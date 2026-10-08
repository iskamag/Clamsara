;;;; Reuse the existing staged destination lease ABI; no duplicate copying path.
(in-package #:clamsara)
(defun %ni-staged-handoff-admitted-p (directory cycle row marker)
  (and (eq (%ni-configuration directory) (%cycle-configuration cycle))
       (eq (%ni-phase directory) :preparing)
       (typep row 'fixnum) (<= 0 row) (< row (%ni-capacity directory))
       (eql row (aref (%ni-cursor directory) 2))
       (eq marker (aref (%ni-cursor directory) 6))))
(defmethod %prepare-nursery-incoming-handle ((plan claimore-sliding-plan) cycle directory source row)
  (unless (eq (%cycle-algorithm cycle) :ovc) (return-from %prepare-nursery-incoming-handle (call-next-method)))
  (let* ((slide (%plan-slide plan)) (model (%slide-model slide)))
    ;; Claim the existing invocation cell before source/getter/client callbacks.
    ;; A nested request must not overwrite an already logged successor receipt.
    (unless (and (%ni-staged-handoff-admitted-p directory cycle row nil)
                 (null (%ni-cell directory 7 row))) (error (%slide-refusal slide)))
    (setf (aref (%ni-cursor directory) 6) :staged-handoff)
    (let ((complete nil))
      (unwind-protect
        (multiple-value-prog1
          (let ((index (%slide-index slide (reference-address model source))))
            (unless (%ni-staged-handoff-admitted-p directory cycle row :staged-handoff)
              (error (%slide-refusal slide)))
            (if (null index)
                (call-next-method)
                (progn
                  (unless (and (eq (%slide-cycle slide) cycle) (%slide-map-ready-p slide)
                               (%slide-cell slide 1 index) (%slide-cell slide 2 index)) (error (%slide-refusal slide)))
                  (let* ((stage (%slide-cell slide 1 index)) (future (%slide-cell slide 2 index))
                         (generation (multiple-value-call #'%ni-installation-incarnation-values
                                       (object-staging-installation-incarnation model stage future))))
                    (unless (and (%ni-staged-handoff-admitted-p directory cycle row :staged-handoff)
                                 (null (%ni-cell directory 7 row))) (error (%slide-refusal slide)))
                    (multiple-value-call #'%ni-staged-client-values (values directory generation)
                      (make-staged-reference-location-handle model stage
                        (ecase (%ni-cell directory 2 row) (:strong :strong) (:weak :weak) (:ephemeron :ephemeron-key))
                        (%ni-cell directory 3 row) future))))))
          (unless (%ni-staged-handoff-admitted-p directory cycle row :staged-handoff)
            (error (%slide-refusal slide)))
          (setf complete t))
        ;; Unknown full-call exits preserve the invocation cell and every
        ;; reported prefix. A later outer qualifier cannot make it reusable.
        (when complete (setf (aref (%ni-cursor directory) 6) nil))))))
(defun %ni-staged-client-values (directory generation &optional (handle nil hp) (status nil sp) (reason nil rp) &rest excess)
  (declare (dynamic-extent excess))
  ;; Retain the actual returned prefix before checking the complete client ABI.
  (when hp (setf (%ni-cell directory 7 (aref (%ni-cursor directory) 2)) handle))
  (unless (and hp sp rp (null excess)) (%runtime-reject :fatal-invariant))
  (when handle (setf (%ni-cell directory 9 (aref (%ni-cursor directory) 2)) generation))
  (values handle (when handle generation) status reason))
(defun %ni-installation-incarnation-values (&optional (generation nil gp) (valid nil vp) &rest excess)
  (declare (dynamic-extent excess))
  (unless (and gp vp (null excess) (typep generation '(integer 1 #.most-positive-fixnum)) (eq valid t))
    (%runtime-reject :fatal-invariant)) generation)
