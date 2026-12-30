(in-package #:clamsara.claimore)

;;; ---------------------------------------------------------------------------
;;; Claimore v21 Non-Atomic Dirty/Fine-Demotion Mutator Write Barrier
;;; Law (paper-v21/claimore-v21.md §3):
;;;   - NEVER loads old slot value (BARRIER-NEEDS-OLD-VALUE-P = NIL)
;;;   - NEVER writes target block, target MB, target SB, or sb-rc!
;;;   - NEVER writes global remsets/foreign/forward bits (all remsets are GC-built
;;;     and updated lazily ONLY when metadata gets too stale).
;;;   - Mature steady state: 2 plain non-atomic byte stores (CLAIMORE-MARK-BLOCK-DIRTY)
;;;     + 1 plain load of cycle-active (0 outside mature GC). ZERO atomics, ZERO fences!
;;;   - Nursery: blocks remain blk-dirty = 1 permanently; barrier updates thread-local
;;;     line-relation matrix for same-block edges + Dijkstra shade during active mature GC.
;;; ---------------------------------------------------------------------------

(defclass claimore-source-barrier (write-barrier)
  ((space :type superblock-space :initarg :space :reader %csb-space)))

(defun make-claimore-source-barrier (space &optional policy)
  (declare (ignore policy))
  (make-instance 'claimore-source-barrier :allocator space :space space))

(defmethod barrier-covers-p ((b claimore-source-barrier) (a superblock-space))
  (eq (%csb-space b) a))

(defmethod barrier-needs-old-value-p ((b claimore-source-barrier)) nil)

(defun %claimore-barrier-store (space model src-addr new-value)
  (declare (type (unsigned-byte 64) src-addr))
  (unless (in-allocator-p space src-addr)
    (return-from %claimore-barrier-store (values)))
  (let* ((src-blk (sb-space-normalize-block space (sb-space-block-of space src-addr)))
         (pool (%sbs-pool space)))
    (if (eq (block-role src-blk) :nursery)
        ;; Nursery blocks stay blk-dirty = 1 permanently (never cleared by mature GC).
        ;; Update intra-block line matrix for MGC, and shade cross-block targets mid-mature-cycle!
        (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
          (when (and ptr (in-allocator-p space dst-addr))
            (let ((dst-blk (sb-space-normalize-block space (sb-space-block-of space dst-addr))))
              (if (eq src-blk dst-blk)
                  (let ((lbm (sb-space-nursery-matrix space src-blk)))
                    (when lbm
                      (let ((sl (sb-space-line-of space src-blk src-addr))
                            (dl (sb-space-line-of space dst-blk dst-addr)))
                        (when (/= sl dl)
                          (bitmatrix-set-edge lbm sl dl)))))
                  (when (plusp (aref (%cfp-state pool) 2))
                    (let ((pol (%cfp-active-policy pool)))
                      (when pol (%claimore-barrier-on-edge pol space src-blk dst-blk))))))))
        ;; Mature / large: 2 plain non-atomic byte stores + 1 plain cycle-active load!
        (progn
          (claimore-mark-block-dirty space src-blk)
          (when (plusp (aref (%cfp-state pool) 2))
            (let ((pol (%cfp-active-policy pool)))
              (when pol
                (multiple-value-bind (dst-addr ptr) (reference-address model new-value)
                  (when (and ptr (in-allocator-p space dst-addr))
                    (%claimore-barrier-on-edge
                     pol space src-blk
                     (sb-space-normalize-block space (sb-space-block-of space dst-addr)))))))))))
  (values))

(defmethod record-reference-post-store ((b claimore-source-barrier) (model object-model)
                                        location old-value new-value)
  (declare (ignore old-value))
  (%claimore-barrier-store (%csb-space b) model
                           (reference-location-address model location) new-value))

(defmethod record-reference-init-store ((b claimore-source-barrier) (model object-model)
                                        location new-value)
  (when (nth-value 1 (reference-address model new-value))
    (%claimore-barrier-store (%csb-space b) model
                             (reference-location-address model location) new-value)))
