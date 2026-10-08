;;;; Bulk revocation of the hosted nursery namespace after a queried MGC cut.
(in-package #:clamsara)

(defun %host-nursery-retirement-route (model space facts)
  (%host-bound-model model)
  (let ((route (%host-route-at-address model (%space-base space))))
    (unless (and route (eq space (host-route-space route))
                 (eq (%space-object-start-map space) (host-route-map route))
                 (= (%space-base space) (host-route-base route))
                 (= (%space-limit space) (host-route-limit route))
                 (= (%nr-quantum facts) (host-route-granularity route)))
      (%runtime-reject :fatal-invariant))
    route))

(defun %host-nursery-futures-idle-p (model route facts retained)
  ;; Inspect raw reservation metadata, never stage objects or source headers.
  ;; Independent saved-stage backing is untouched and does not forbid reuse.
  (loop with cursor = 0 do
    (multiple-value-bind (start end next) (%next-nursery-dead-range facts retained cursor)
      (unless start (return t))
      (let* ((q (host-route-granularity route))
             (first (+ (host-route-descriptor-offset route) (/ start q)))
             (limit (+ (host-route-descriptor-offset route) (/ end q))))
        (unless (= (- limit first)
                   (count 0 (host-model-future-stages model) :start first :end limit))
          (return nil)))
      (setf cursor next))))

(defun %host-nursery-retirement-preflight (model space cycle)
  (multiple-value-bind (facts retained) (%nursery-retirement-inputs model space cycle)
    (unless facts (return-from %host-nursery-retirement-preflight
                    (values nil nil nil nil :unsupported-granule-retirement)))
    (let* ((route (%host-nursery-retirement-route model space facts))
           (population (%count-nursery-dead-starts space facts retained)))
      (unless (<= population (host-model-live-count model)) (%runtime-reject :fatal-invariant))
      ;; All qualified metadata counts complete before the final physical
      ;; destination-ownership check. No callback follows it before revocation.
      (unless (%host-nursery-futures-idle-p model route facts retained)
        (return-from %host-nursery-retirement-preflight
          (values nil nil nil nil :object-model-leases-held)))
      (values facts retained route population nil))))

(defmethod prepare-nursery-granule-retirement ((model host-bound-object-model) space cycle)
  (multiple-value-bind (facts retained route population reason)
      (%host-nursery-retirement-preflight model space cycle)
    (declare (ignore retained route population))
    (if facts (values :ready nil) (values :retained reason))))

(defmethod retire-nursery-granules ((model host-bound-object-model) space cycle)
  (unless (%enter-nursery-model-retirement model space cycle)
    (return-from retire-nursery-granules (values :retained :preflight-failed)))
  (multiple-value-bind (facts retained route population reason)
      (%host-nursery-retirement-preflight model space cycle)
    (unless facts (return-from retire-nursery-granules (values :retained reason)))
      (loop with cursor = 0 do
        (multiple-value-bind (start end next) (%next-nursery-dead-range facts retained cursor)
          (unless start (return))
          (let* ((q (host-route-granularity route))
                 (first (+ (host-route-descriptor-offset route) (/ start q)))
                 (limit (+ (host-route-descriptor-offset route) (/ end q)))
                 (byte-start (+ (host-route-arena-offset route) start))
                 (byte-end (+ (host-route-arena-offset route) end)))
            (fill (host-model-header-bits model) 0 :start first :end limit)
            (fill (host-model-sizes model) 0 :start first :end limit)
            (fill (host-model-alignments model) 0 :start first :end limit)
            (fill (host-model-descriptor-kinds model) 0 :start first :end limit)
            (fill (host-model-descriptor-counts model) 0 :start first :end limit)
            (fill (host-model-stage-receipts model) 0 :start first :end limit)
            (fill (host-model-arena model) 0 :start byte-start :end byte-end)
            (fill (host-model-words model) nil :start (/ byte-start 8) :end (/ byte-end 8)))
          (setf cursor next)))
      ;; Count real starts once, rather than adding overlapping span counts.
      ;; Historical generations/immutable encodings and saved stages survive.
      (decf (host-model-live-count model) population)
      (%finish-nursery-model-retirement cycle)
      (values :complete population)))
