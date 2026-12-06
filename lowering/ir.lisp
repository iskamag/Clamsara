(in-package #:clamsara.lowering)

;;; ---------------------------------------------------------------------------
;;; Effect-Annotated Reflective Lowering IR (Inspired by Sethrho's Sea-of-Nodes)
;;;
;;; Cold compile-time IR for Strata and Barrier Transaction fusion.
;;; Every node declares explicit READS, WRITES, and CHI-P (commitment boundary),
;;; enabling sound Stratum evaporation, GVN/CSE fusion, and dead-op elision.
;;; ---------------------------------------------------------------------------

(defstruct (ir-node (:copier %copy-ir-node))
  (id 0 :type fixnum)
  (op :nop :type keyword)
  (inputs nil :type list)      ; list of node-id (integer) or (:lit val)
  (attrs nil :type list)       ; plist of compile-time attributes / descriptors
  (reads nil :type list)       ; resource tags read
  (writes nil :type list)      ; resource tags written (NIL => pure!)
  (chi-p nil :type boolean)    ; T => commitment boundary (irreversible!)
  (dead-p nil :type boolean))

(defstruct (ir-graph (:constructor %make-ir-graph) (:copier nil))
  (name :anonymous)
  (params nil :type list)
  (nodes nil :type list)       ; stored in forward order after finish, built via tail or vector
  (next-id 0 :type fixnum)
  (result-id nil :type (or null fixnum)))

(defun make-ir-graph (name params)
  (let ((g (%make-ir-graph :name name :params (copy-list params) :nodes nil :next-id 0)))
    (dolist (p params)
      (ir-add-node g :param nil :attrs (list :name p)))
    g))

(defun copy-ir-graph (graph)
  (%make-ir-graph
   :name (ir-graph-name graph)
   :params (copy-list (ir-graph-params graph))
   :nodes (mapcar (lambda (n)
                    (%copy-ir-node
                     (make-ir-node :id (ir-node-id n)
                                   :op (ir-node-op n)
                                   :inputs (copy-list (ir-node-inputs n))
                                   :attrs (copy-list (ir-node-attrs n))
                                   :reads (copy-list (ir-node-reads n))
                                   :writes (copy-list (ir-node-writes n))
                                   :chi-p (ir-node-chi-p n)
                                   :dead-p (ir-node-dead-p n))))
                  (ir-graph-nodes graph))
   :next-id (ir-graph-next-id graph)
   :result-id (ir-graph-result-id graph)))

(defun ir-add-node (graph op inputs &key attrs reads writes chi-p)
  (let* ((id (ir-graph-next-id graph))
         (node (make-ir-node :id id :op op :inputs inputs :attrs attrs
                             :reads reads :writes writes :chi-p (not (null chi-p)))))
    (incf (ir-graph-next-id graph))
    (setf (ir-graph-nodes graph) (nconc (ir-graph-nodes graph) (list node)))
    id))

(defun ir-find-node (graph id)
  (find id (ir-graph-nodes graph) :key #'ir-node-id :test #'eql))

(defun ir-set-result (graph id)
  (setf (ir-graph-result-id graph) id)
  id)

(defun ir-graph-live-nodes (graph)
  (remove-if #'ir-node-dead-p (ir-graph-nodes graph)))

(defun ir-param (graph name)
  (let ((node (find-if (lambda (n)
                         (and (eq (ir-node-op n) :param)
                              (eq (getf (ir-node-attrs n) :name) name)))
                       (ir-graph-nodes graph))))
    (unless node (error "Unknown IR parameter ~S" name))
    (ir-node-id node)))

(defun ir-const (graph value)
  (ir-add-node graph :const nil :attrs (list :value value)))

(defun ir-op (graph op inputs &key attrs reads writes chi-p)
  (ir-add-node graph op inputs :attrs attrs :reads reads :writes writes :chi-p chi-p))

(defun ir-indexer-index (graph indexer-descriptor addr-id)
  (ir-add-node graph :indexer-index (list addr-id)
               :attrs (list :descriptor indexer-descriptor)))

(defun ir-same-granule-p (graph indexer-descriptor a-id b-id)
  (ir-add-node graph :same-granule-p (list a-id b-id)
               :attrs (list :descriptor indexer-descriptor)))

(defun ir-stratum-ref (graph stratum-descriptor key-id &key (resource :stratum))
  (ir-add-node graph :stratum-ref (list key-id)
               :attrs (list :descriptor stratum-descriptor)
               :reads (list resource)))

(defun ir-stratum-set (graph stratum-descriptor key-id val-id &key (resource :stratum))
  (ir-add-node graph :stratum-set (list key-id val-id)
               :attrs (list :descriptor stratum-descriptor)
               :writes (list resource)))

(defun ir-stratum-atomic-or (graph stratum-descriptor key-id mask-id &key (resource :stratum))
  (ir-add-node graph :stratum-atomic-or (list key-id mask-id)
               :attrs (list :descriptor stratum-descriptor)
               :reads (list resource)
               :writes (list resource)))

(defun ir-old-load (graph model-id loc-id)
  "Speculative pre-store old-value load. Elided automatically if no surviving rule reads it."
  (ir-add-node graph :old-load (list model-id loc-id)
               :attrs (list :speculative-old-load t)
               :reads (list :heap)))

(defun ir-raw-store (graph model-id loc-id val-id)
  "Commitment boundary (chi): sole raw store to location."
  (ir-add-node graph :raw-store (list model-id loc-id val-id)
               :writes (list :heap)
               :chi-p t))

(defun ir-raw-cas (graph model-id loc-id expected-id new-id)
  "Commitment boundary (chi): sole raw CAS to location."
  (ir-add-node graph :raw-cas (list model-id loc-id expected-id new-id)
               :reads (list :heap)
               :writes (list :heap)
               :chi-p t))

(defun ir-guard-effect (graph cond-id effect-fn-key args &key (writes '(:barrier-effect)) chi-p)
  "Guarded cold/slow-path barrier effect. Elided if COND-ID folds to constant NIL."
  (ir-add-node graph :when-guard (cons cond-id args)
               :attrs (list :hook effect-fn-key)
               :reads (list :heap :stratum)
               :writes writes
               :chi-p chi-p))

(defun ir-hook (graph hook-key args &key reads (writes '(:hook)) chi-p)
  (ir-add-node graph :call-hook args
               :attrs (list :hook hook-key)
               :reads reads :writes writes :chi-p chi-p))
