;;;; Actual builder admission and lifetime for the independent keyword provider.
(defpackage #:clamsara.metadata.protocol.construction.test
  (:use #:cl #:clamsara)
  (:export #:run-metadata-protocol-construction-tests))
(in-package #:clamsara.metadata.protocol.construction.test)

(defclass keyword-plan (clamsara::nogc-plan)
  ((providers :initarg :providers :reader keyword-providers)))
(defmethod component-dependencies ((plan keyword-plan))
  (append (call-next-method) (keyword-providers plan)))
(defmethod clamsara::map-construction-auxiliary-storage :after ((plan keyword-plan) function)
  (clamsara::%map-construction-cons-storage (keyword-providers plan) function))

(defun run-metadata-protocol-construction-tests ()
  (let* ((source (make-instance 'clamsara.metadata.protocol.test::keyword-cells :order #(2 0 3 1)))
         (destination (make-instance 'clamsara.metadata.protocol.test::keyword-cells :order #(1 3 0 2)))
         (roots (make-simulator-root-client :provider-capacity 2 :root-capacity 32))
         (coordinator (make-simulator-coordinator roots :stop-capacity 8))
         (diagnostics (make-simulator-diagnostics))
         (space (make-nogc-space :name :keyword-protocol :extent 64 :packing-quantum 16
                  :object-start-map (make-object-start-marks
                    :domain (make-metadata-domain :base 4096 :limit 4160 :granularity 16))))
         (plan (make-nogc-plan :space space :root-client roots :coordinator coordinator
                 :diagnostics diagnostics :registry (make-sequential-finalizer-registry :capacity 8 :root-client roots)
                 :trace-capacity 16 :conditional-capacity 8 :finalizer-capacity 8 :packing-quantum 16))
         (clients (make-simulator-clients
                    :model (make-host-object-model :capacity 8 :variant-capacity 0)
                    :roots roots :coordinator coordinator :diagnostics diagnostics :atomics (make-host-atomics)
                    :address-space (make-simulator-address-space :coordinator coordinator :byte-extent 4096)))
         (configuration nil))
    (change-class plan 'keyword-plan :providers (list source destination source))
    (unwind-protect
         (progn
           (setf configuration (construct-plan plan clients))
           (dolist (provider (list source destination))
             (assert (not (typep provider 'clamsara::metadata-storage)))
             (let ((entries (remove provider (coerce (clamsara::%configuration-capacity-account configuration) 'list)
                              :key #'clamsara::%capacity-account-entry-identity :test-not #'eq)))
               (assert (= 1 (length entries)))
               (assert (= 4 (clamsara::%capacity-account-entry-entry-capacity (first entries))))))
           (metadata-set-bit source :north)
           (metadata-transfer source :north destination :south)
           (assert (= 1 (metadata-ref source :north) (metadata-ref destination :south)))
           (metadata-project source destination #'logior)
           (assert (= 2 (metadata-fold destination nil #'+ 0)))
           ;; This metadata dependency also coexists with an actual complete
           ;; collector cycle; it does not add a new collector algorithm.
           (let ((record (make-cycle-result-record plan)))
             (collect configuration :all :explicit record)
             (assert (eq :complete (cycle-result-status record))))
           (multiple-value-bind (status reason) (shutdown-configuration configuration)
             (assert (and (eq status :complete) (null reason))))
           (setf configuration nil)
           (clamsara.metadata.protocol.test::rejects
            (lambda () (metadata-ref source :north)) 'clamsara::metadata-operation-error :retired)
           (clamsara.metadata.protocol.test::rejects
            (lambda () (metadata-transfer source :north destination :south)) 'clamsara::metadata-operation-error :retired))
      (when configuration (shutdown-configuration configuration))))
  (format t "~&METADATA-INDEPENDENT-CONSTRUCTION-PASS~%")
  t)
