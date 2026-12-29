(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v21 Strictly Source-Local Mutator Write Barrier (4 Effective Slots)
;;; Law (paper-v21/claimore-v21.md §3):
;;;   - NEVER loads old slot value (BARRIER-NEEDS-OLD-VALUE-P = NIL)
;;;   - NEVER writes target block, target MB, target SB, or sb-rc!
;;;   - ONLY updates source-local strata:
;;;       1. fine-metablocks[src-SB][src-MB] := 0  (Fine demotion)
;;;       2. blk-points-forward[src-MB][src-B] := 1 if dst-B > src-B
;;;       3. Same MB: blk-points-to[src-MB][src-B, dst-B] := 1 (or nursery line matrix)
;;;       4. Same SB, diff MB: blk-points-to-foreign[src-MB][src-B] := 1,
;;;                            mb-points-to[src-SB][src-MB, dst-MB] := 1
;;;       5. Diff SB: blk-points-to-foreign[src-MB][src-B] := 1,
;;;                   mb-points-to-foreign[src-SB][src-MB] := 1
;;; ---------------------------------------------------------------------------

(defclass claimore-source-barrier (write-barrier)
  ((space :type superblock-space :initarg :space :reader %csb-space)))

(defun make-claimore-source-barrier (space)
  (make-instance 'claimore-source-barrier :allocator space :space space))

(defmethod barrier-covers-p ((b claimore-source-barrier) (a superblock-space))
  (eq (%csb-space b) a))

(defmethod barrier-needs-old-value-p ((b claimore-source-barrier)) nil)

(defun record-source-local-edge (space src-addr dst-addr)
  "Strictly source-local OR-only metadata update for pointer store SRC-ADDR -> DST-ADDR."
  (declare (type (unsigned-byte 64) src-addr dst-addr))
  (unless (in-allocator-p space src-addr) (return-from record-source-local-edge (values)))
  (let* ((src-blk (sb-space-normalize-block space (sb-space-block-of space src-addr)))
         (src-mb-idx (block-mb-index src-blk))
         (src-sb-idx (block-sb-index src-blk))
         (src-mb (mb-at (sb-space-metablocks space) src-mb-idx))
         (src-sb (sb-at (sb-space-superblocks space) src-sb-idx))
         (src-loc (block-local-index src-blk)))
    ;; 1. Source-local Fine demotion (even when storing an immediate or nil, MB was mutated)
    (setf (stratum-ref (sb-fine-metablocks src-sb) (mb-local-index src-mb)) 0)
    (unless (in-allocator-p space dst-addr) (return-from record-source-local-edge (values)))
    (let* ((dst-blk (sb-space-normalize-block space (sb-space-block-of space dst-addr)))
           (src-bi (block-index src-blk))
           (dst-bi (block-index dst-blk))
           (dst-mb-idx (block-mb-index dst-blk))
           (dst-sb-idx (block-sb-index dst-blk)))
      ;; 2. Source-local forward pointer bit (for forward-scoped collection!)
      (when (> dst-bi src-bi)
        (stratum-atomic-or (mb-blk-points-forward src-mb) src-loc 1))
      (cond
        ;; Same block: update leased nursery line-relation matrix if :nursery!
        ((= src-bi dst-bi)
         (let ((lbm (sb-space-nursery-matrix space src-blk)))
           (when lbm
             (let ((sl (sb-space-line-of space src-blk src-addr))
                   (dl (sb-space-line-of space dst-blk dst-addr)))
               (when (/= sl dl)
                 (bitmatrix-set-edge lbm sl dl))))))
        ;; Same MB, different block: source-local blk-points-to ONLY
        ((= src-mb-idx dst-mb-idx)
         (bitmatrix-set-edge (mb-blk-points-to src-mb) src-loc (block-local-index dst-blk)))
        ;; Same SB, different MB: source-local blk-points-to-foreign + mb-points-to ONLY
        ((= src-sb-idx dst-sb-idx)
         (stratum-atomic-or (mb-blk-points-to-foreign src-mb) src-loc 1)
         (bitmatrix-set-edge (sb-mb-points-to src-sb)
                             (mb-local-index src-mb)
                             (mb-local-index (mb-at (sb-space-metablocks space) dst-mb-idx))))
        ;; Cross-Superblock: source-local blk-points-to-foreign + mb-points-to-foreign ONLY!
        ;; ZERO writes to dst-blk, dst-mb, dst-sb, or sb-rc!
        (t
         (stratum-atomic-or (mb-blk-points-to-foreign src-mb) src-loc 1)
         (stratum-atomic-or (sb-mb-points-to-foreign src-sb) (mb-local-index src-mb) 1)))))
  (values))

(defmethod record-reference-post-store ((b claimore-source-barrier) (model object-model)
                                        location old-value new-value)
  (declare (ignore old-value))
  (let ((space (%csb-space b))
        (src-addr (reference-location-address model location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
      (record-source-local-edge space src-addr (if ptr dst-addr (allocator-limit space))))))

(defmethod record-reference-init-store ((b claimore-source-barrier) (model object-model)
                                        location new-value)
  (let ((space (%csb-space b))
        (src-addr (reference-location-address model location)))
    (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
      (when ptr (record-source-local-edge space src-addr dst-addr)))))
