;;;; Corruption and valid carried history, through actual built-in collectors.
(defpackage #:clamsara.runtime.checkpoint-state.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-checkpoint-state-tests #:run-checkpoint-state-allocation-rounds))
(in-package #:clamsara.runtime.checkpoint-state.test)

(defun word-offer () (clamsara.word-model:make-word-object-model :max-object-bytes 256))
(defmacro corrupt-reject ((place replacement plan) &body after)
  `(let ((old ,place))
     (unwind-protect
          (progn (setf ,place ,replacement)
                 (check (not (clamsara::%settled-checkpoint-state-valid-p ,plan))
                        "Carried corruption was accepted: ~S" ',place) ,@after)
       (setf ,place old))))
(defun valid (plan)
  (check (clamsara::%settled-checkpoint-supported-p plan) "Built-in owner was unsupported")
  (check (clamsara::%settled-checkpoint-state-valid-p plan) "Valid carried state rejected"))
(defun noop-finalizer (reference) (declare (ignore reference)) (values))
(defclass unsupported-space (clamsara::marksweep-space) ())

(defun run-world-state (algorithm starts factory)
  (with-quality-world (world :algorithm algorithm :object-starts starts :extent 512
                             :model-factory factory :stop-capacity 128)
    (let* ((plan (world-plan world)) (configuration (world-configuration world))
           (space (world-space world)) (a (allocate-node world 1)) (b (allocate-node world 2))
           (dead (allocate-node world 3)))
      (declare (ignore dead))
      (set-node-slot world a 1 b) (set-world-root world 0 a) (valid plan)
      ;; One execution may bind multiple allocation contexts. Generations are
      ;; distinct context identities; execution identity is the shared actor.
      (let ((second (bind-mutator configuration :quality-mutator :default)))
        (unwind-protect (valid plan)
          (check (eq :unbound (unbind-mutator configuration second))
                 "Second context of one execution did not unbind")))
      (let* ((components (clamsara::%configuration-component-order configuration))
             (index (position space components :test #'eq)))
        (corrupt-reject ((aref components index) (make-instance 'unsupported-space) plan)))
      (let ((model (world-model world)) (handle nil))
        (map-reference-locations model a
          (lambda (identity location)
            (declare (ignore identity))
            (unless handle (setf handle (make-reference-location-handle model a location)))
            (check (not (object-model-checkpoint-valid-p model configuration :settled))
                   "Outstanding borrowed location was admitted")))
        (valid plan)
        (check (eq :present (call-with-reference-location model handle #'values))
               "Stable carried handle failed")
        (check (equal '(:released :complete nil)
                      (multiple-value-list (release-reference-location-handle model handle)))
               "Checkpoint fixture did not release its exact carried handle"))
      (let ((record (collect-world world))) (check (eq (cycle-result-status record) :complete) "Collection failed"))
      (valid plan)
      ;; Historical cycle phase/flags are retained and validation leaves them so.
      (check (eq :release (clamsara::%cycle-phase (clamsara::%plan-cycle plan))) "Cycle history was reset")
      (let ((cycle (clamsara::%plan-cycle plan)))
        (corrupt-reject ((clamsara::%cycle-stop-token cycle) 1 plan))
        (corrupt-reject ((clamsara::%cycle-retained-p cycle) t plan))
        (corrupt-reject ((clamsara::%cycle-movement-count cycle) 1000 plan))
        (corrupt-reject ((clamsara::%cycle-phase cycle) :reclaim/correct plan))
        (corrupt-reject ((clamsara::%cycle-phase cycle) :unknown-phase plan))
        (corrupt-reject ((aref (clamsara::%cycle-spaces cycle) 0)
                        (make-instance 'unsupported-space) plan))
        (when (> (length (clamsara::%cycle-spaces cycle)) 1)
          (corrupt-reject ((aref (clamsara::%cycle-spaces cycle) 0) nil plan)))
        (let* ((trace (clamsara::%cycle-trace cycle))
               (states (clamsara::%trace-states trace))
               (index (position-if #'identity states))
               (generation (clamsara::%trace-generation trace)))
          (check index "No actual traced source state")
          ;; Unlike cleared scratch, a carried future generation can become a
          ;; false :seen claim in a later collection. Validation must reject it
          ;; without consuming or repairing the carried state.
          (corrupt-reject ((aref states index) (+ (* 4 (1+ generation)) 2) plan))
          (corrupt-reject ((aref states index) (* 4 generation) plan))
          (corrupt-reject ((aref states index) :committed plan))
          (check (= generation (clamsara::%trace-generation trace))
                 "Carried validation advanced the trace generation")))
      (corrupt-reject ((clamsara::%plan-barrier-pin-count plan) 1 plan))
      (corrupt-reject ((clamsara::%context-barrier-state (world-context world)) :exposing plan))
      (corrupt-reject ((clamsara::%context-finalizer-depth (world-context world)) 1 plan))
      (corrupt-reject ((clamsara::%plan-active-context-count plan) 0 plan))
      (let ((map (space-object-start-map space)))
        (corrupt-reject ((clamsara::metadata-initialized-p map) nil plan)))
      ;; A phantom authoritative start must not be repaired by validation.
      (let* ((model (world-model world)) (live (read-world-root world 0))
             (owner (space-of-reference (clamsara::configuration-layout configuration) model live))
             (map (space-object-start-map owner))
             (address (+ (reference-address model live) 16)))
        (unwind-protect
             (progn (metadata-set map address 1)
                    (check (not (clamsara::%settled-checkpoint-state-valid-p plan)) "Interior start accepted")
                    (check (= 1 (metadata-ref map address)) "Validator changed carried starts"))
          (metadata-reset map address)))
      (when (eq algorithm :marksweep)
        (let* ((allocator (clamsara::%space-allocator space)) (index 0))
          (corrupt-reject ((aref (clamsara::%free-starts allocator) index)
                          (clamsara::%space-base space) plan))))
      (let ((registry (world-registry world)))
        (corrupt-reject ((clamsara::%registry-pending-count registry)
                        (1+ (clamsara::%registry-capacity registry)) plan))
        ;; Cancelled history remains consumed; issued identity is not recycled.
        (let ((token (register-finalizer registry (world-context world) (read-world-root world 0) #'noop-finalizer)))
          (cancel-finalizer registry (world-context world) token)
          (valid plan)
          (corrupt-reject ((clamsara::%registry-next-token registry) 0 plan))))
      (valid plan))))

(defun run-pending-state (factory)
  (with-quality-world (world :algorithm :marksweep :extent 512 :model-factory factory :stop-capacity 128)
    (let* ((plan (world-plan world)) (registry (world-registry world))
           (object (allocate-node world 7)))
      (register-finalizer registry (world-context world) object #'noop-finalizer)
      (collect-world world) (valid plan)
      (check (= 1 (clamsara::%registry-pending-count registry)) "No actual pending finalizer")
      (corrupt-reject ((aref (clamsara::%registry-states registry)
                            (aref (clamsara::%registry-pending registry) (clamsara::%registry-pending-head registry)))
                      :running plan))
      (check (= 1 (drain-pending-finalizers registry (world-context world))) "Pending callback lost")
      (valid plan))))

(defun make-single-world (algorithm factory)
  (let* ((base 4096) (extent 512) (q 16)
         (roots (make-simulator-root-client :provider-capacity 8))
         (provider (make-simulator-root-provider 4))
         (token (register-root-provider roots :checkpoint-test 4 provider))
         (coordinator (make-simulator-coordinator roots :stop-capacity 128 :await-bound 16))
         (address (make-simulator-address-space :base base :byte-extent extent :alignment q
                                               :page-size 256 :coordinator coordinator))
         (model (if factory (funcall factory)
                    (make-host-object-model :capacity 64 :slot-capacity 8 :handle-capacity 64
                                            :max-object-bytes 256)))
         (kind (make-object-kind-description model :quality-node :size-rule 32 :alignment-rule q
                                             :strong-layout '(:quality-id :left :right)))
         (clients (make-simulator-clients :model model :roots roots :coordinator coordinator
                                         :address-space address :atomics (make-host-atomics)
                                         :diagnostics (make-simulator-diagnostics)))
         (domain (make-metadata-domain :base base :limit (+ base extent) :granularity q))
         (map (make-object-start-marks :domain domain))
         (space (ecase algorithm
                  (:nogc (make-nogc-space :name :heap :object-start-map map :extent extent :packing-quantum q))
                  (:immix (make-immix-space :name :heap :object-start-map map
                                           :marks (make-epoch-marks :domain domain)
                                           :extent extent :packing-quantum q :line-size 64 :block-size 256))))
         (registry (make-sequential-finalizer-registry :capacity 4 :root-client roots))
         (plan (funcall (ecase algorithm (:nogc #'make-nogc-plan) (:immix #'make-immix-plan))
                        :space space :root-client roots :coordinator coordinator
                        :diagnostics (make-simulator-diagnostics) :registry registry
                        :trace-capacity 32 :conditional-capacity 32 :finalizer-capacity 4 :packing-quantum q))
         (configuration (construct-plan plan clients))
         (context (bind-mutator configuration :checkpoint-test :default)))
    (clamsara.quality.support::%make-quality-world
     :algorithm algorithm :configuration configuration :context context :plan plan :space space
     :model (configuration-object-model configuration) :node-kind kind :roots roots :root-provider provider
     :root-token token :root-count 4 :registry registry :coordinator coordinator :packing-quantum q)))

(defun run-single-state (algorithm factory)
  (let* ((world (make-single-world algorithm factory)) (plan (world-plan world))
         (space (world-space world)) (model (world-model world)) (a (allocate-node world 1)))
    (unwind-protect
         (progn
           (set-world-root world 0 a) (valid plan) (collect-world world) (valid plan)
           (corrupt-reject ((clamsara::%allocator-cursor (clamsara::%space-allocator space))
                           (clamsara::%space-base space) plan))
           (when (eq algorithm :immix)
             (let ((marks (clamsara::%space-marks space)))
               (corrupt-reject ((clamsara::%marks-epoch marks) 0 plan))
               ;; Logical reads may hide valid stale stamps, but a corrupt
               ;; future/negative/noninteger stamp must still reject restore.
               (dolist (stamp (list (1+ (clamsara::%marks-epoch marks)) -1 :invalid))
                 (corrupt-reject ((aref (clamsara::storage-vector marks) 0) stamp plan)
                   (check (eql stamp (aref (clamsara::storage-vector marks) 0))
                          "Checkpoint validation repaired carried corruption"))))
             ;; A future free line containing a live start is unavailable.
             (corrupt-reject ((clamsara::%immix-cursor-line (clamsara::%space-allocator space)) 1 plan)))
           (check (object-model-checkpoint-root-valid-p model a) "Live root rejected")
           (check (not (object-model-checkpoint-root-valid-p model #())) "Opaque root accepted")
           (when factory (check (not (object-model-checkpoint-root-valid-p model -1)) "Unowned negative word accepted"))
           (valid plan))
      (when (eq algorithm :nogc)
        ;; NoGC never reclaims. This fixture owner explicitly discharges its
        ;; one admitted object after dropping the root, before shutdown.
        (set-world-root world 0 nil)
        (metadata-reset (space-object-start-map space) (reference-address model a))
        (retire-object-representation model a))
      (close-quality-world world))))


(defun run-generation-state (provider factory)
  (let ((clamsara.quality.generational::*generation-mature-kind* provider)
        (clamsara.quality.generational::*generation-nursery-kind* :semispace))
    (let* ((world (clamsara.quality.generational::make-generation-world
                   :model-factory factory :card-granularity 16 :stop-capacity 128))
           (plan (world-plan world)) (parent (allocate-node world 1)))
      (unwind-protect
           (progn
             (set-world-root world 0 parent) (valid plan)
             (clamsara.quality.generational::complete-cycle world :minor) (valid plan)
             (let ((young (clamsara.quality.generational::allocate-leaf world)))
               (set-node-slot world (read-world-root world 0) 1 young) (valid plan)
               (let* ((marks (clamsara::%gen-card-marks plan))
                      (index (clamsara::%gen-mature-card-index plan
                              (reference-address (world-model world) (read-world-root world 0)))))
                 (corrupt-reject ((sbit marks index) 0 plan))))
             (clamsara.quality.generational::complete-cycle world :minor) (valid plan)
             (clamsara.quality.generational::complete-cycle world :all) (valid plan)
             (allocate-node world 9) (valid plan))
        (close-quality-world world)))))

(defun run-stable-stage-state (factory)
  ;; Stable templates and immutable handles are carried owner state. This
  ;; example has no pending copier continuation claiming the staging record.
  (with-quality-world (world :algorithm :marksweep :extent 512 :model-factory factory)
    (let* ((plan (world-plan world)) (model (world-model world))
           (a (allocate-node world 1)) (b (allocate-node world 2)))
      (set-node-slot world a 1 b) (set-world-root world 0 a)
      (multiple-value-bind (stage bytes) (copy-object-to-staging model a 8320 128)
        (check (and stage (= bytes 32)) "Actual stable staging failed")
        (valid plan)
        (map-staged-reference-locations model stage
          (lambda (identity location)
            (declare (ignore identity location))
            (check (not (object-model-checkpoint-valid-p model (world-configuration world) :settled))
                   "Borrowed staging location admitted")))
        (valid plan)
        (check (equal '(:released :complete nil)
                      (multiple-value-list (release-staged-object model stage)))
               "Checkpoint fixture did not release its exact stable stage")))))

(defun configure-abort-model (model)
  (make-object-kind-description model :checkpoint-weak :size-rule 32 :alignment-rule 16
    :weak-descriptions (list (make-weak-location-description model :weak nil :cleared))))
(defun run-safe-abort-state (factory)
  (with-quality-world (world :algorithm :marksweep :extent 512 :model-factory factory :await-fail-after 1)
    (let ((plan (world-plan world)) (a (allocate-node world 1)))
      (set-world-root world 0 a)
      (let ((record (collect-world world)))
        (check (and (eq :retained (cycle-result-status record))
                    (eq :coverage-failed (cycle-result-reason record))
                    (eq :open (clamsara::%plan-state plan))
                    (eq :preparing (clamsara::%cycle-phase (clamsara::%plan-cycle plan))))
               "Expected actual safely reopened partial Await failure"))
      (valid plan)
      (setf (clamsara::simulator-await-fail-after (world-coordinator world)) nil)))
  (with-quality-world (world :algorithm :marksweep :extent 512 :model-factory factory
                             :conditional-capacity 0 :configure-model #'configure-abort-model)
    (let* ((plan (world-plan world)) (model (world-model world)) (a (allocate-node world 1))
           (holder (allocate-object (world-context world) :checkpoint-weak 32 16
                                    (object-kind-descriptor model :checkpoint-weak))))
      (map-weak-descriptors model holder
        (lambda (identity location cleared)
          (declare (ignore identity cleared))
          (check (eq :stored (nth-value 1 (barrier-store (configuration-barrier (world-configuration world))
                                                        (world-context world) location a))) "Weak setup failed")))
      (set-world-root world 0 holder)
      (let ((record (collect-world world)))
        (check (and (eq :retained (cycle-result-status record))
                    (eq :weak-storage-exhausted (cycle-result-reason record))
                    (eq :open (clamsara::%plan-state plan))
                    (eq :finalizer-retention (clamsara::%cycle-phase (clamsara::%plan-cycle plan))))
               "Expected actual safely reopened conditional staging failure"))
      (valid plan))))

(defun run-checkpoint-state-tests ()
  (dolist (factory (list nil #'word-offer))
    (dolist (algorithm '(:marksweep :semispace))
      (dolist (starts '(:packed :scalar)) (run-world-state algorithm starts factory)))
    (run-pending-state factory) (run-stable-stage-state factory) (run-safe-abort-state factory)
    (dolist (algorithm '(:nogc :immix)) (run-single-state algorithm factory))
    (dolist (provider '(:marksweep :immix :semispace)) (run-generation-state provider factory)))
  (format t "CHECKPOINT-STATE-PASS: five built-in plans, host/word owners, packed/scalar starts, stable templates/handles, borrowed-location rejection, pending/history, cards/epochs, contexts and corruption.~%") t)

(defun state-allocation-valid-round (plan)
  (unless (clamsara::%settled-checkpoint-state-valid-p plan) (error "Valid profiling state rejected")))
(defun state-allocation-root-round (model)
  (when (object-model-checkpoint-root-valid-p model #()) (error "Malformed profiling root accepted")))
(defun state-allocation-rejected-round (plan)
  (when (clamsara::%settled-checkpoint-state-valid-p plan) (error "Invalid profiling state accepted")))
#+sbcl
(defun state-allocation-zero (label function)
  ;; Library construction and generic establishment occur before this measured
  ;; repeated scope. The caller tool separately establishes positive control.
  (sb-sys:without-gcing
    (dotimes (i 256) (funcall function))
    (let ((bytes (sb-aprof:aprof-run (lambda () (dotimes (i 256) (funcall function))) :stream nil)))
      (check (and (integerp bytes) (zerop bytes)) "Checkpoint state ~S allocated ~S" label bytes)
      (format t "~&CHECKPOINT-STATE-ALLOCATION ~S: ~D bytes / 256 calls~%" label bytes))))
#+sbcl
(defun profile-carried-state (world label)
  (let ((plan (world-plan world)))
    (state-allocation-zero label (lambda () (state-allocation-valid-round plan)))))
(defun run-checkpoint-state-allocation-rounds ()
  #-sbcl (error "Exact checkpoint-state allocation probe requires instrumented SBCL")
  #+sbcl
  (progn
    (dolist (factory (list nil #'word-offer))
      (let* ((world (make-quality-world :algorithm :marksweep :model-factory factory :extent 512))
             (plan (world-plan world)) (model (world-model world)) (registry (world-registry world)))
        (unwind-protect
             (progn
               (set-world-root world 0 (allocate-node world 1)) (collect-world world)
               (profile-carried-state world (list :marksweep factory))
               (state-allocation-zero (list :malformed-root factory)
                                      (lambda () (state-allocation-root-round model)))
               (let ((old (clamsara::%registry-pending-count registry)))
                 (unwind-protect
                      (progn (setf (clamsara::%registry-pending-count registry)
                                   (1+ (clamsara::%registry-capacity registry)))
                             (state-allocation-zero (list :invalid-pending-counter factory)
                                                    (lambda () (state-allocation-rejected-round plan))))
                   (setf (clamsara::%registry-pending-count registry) old))))
          (close-quality-world world)))
      (dolist (algorithm '(:nogc :immix))
        (let* ((world (make-single-world algorithm factory)) (object (allocate-node world 1)))
          (unwind-protect
               (progn (set-world-root world 0 object) (collect-world world)
                      (profile-carried-state world (list algorithm factory)))
            (when (eq algorithm :nogc)
              (set-world-root world 0 nil)
              (metadata-reset (space-object-start-map (world-space world))
                              (reference-address (world-model world) object))
              (retire-object-representation (world-model world) object))
            (close-quality-world world))))
      (dolist (provider '(:marksweep :immix :semispace))
        (let ((clamsara.quality.generational::*generation-mature-kind* provider)
              (clamsara.quality.generational::*generation-nursery-kind* :semispace))
          (let* ((world (clamsara.quality.generational::make-generation-world
                         :model-factory factory :card-granularity 16))
                 (parent (allocate-node world 1)))
            (unwind-protect
                 (progn
                   (set-world-root world 0 parent)
                   (clamsara.quality.generational::complete-cycle world :minor)
                   (set-node-slot world (read-world-root world 0) 1
                                  (clamsara.quality.generational::allocate-leaf world))
                   (profile-carried-state world (list :generational provider factory)))
              (close-quality-world world))))))
    (format t "~&CHECKPOINT-STATE-ALLOCATION-PASS~%") t))
