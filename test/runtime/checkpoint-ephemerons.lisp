;;;; Real collection and settled checkpoint over value-first pair interpretation.
(defpackage #:clamsara.runtime.checkpoint-ephemerons.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-checkpoint-ephemeron-tests))
(in-package #:clamsara.runtime.checkpoint-ephemerons.test)

(defun configure (model)
  (let ((host-p (typep model 'clamsara::host-object-model)))
    (make-object-kind-description
     model :checkpoint-pairs :size-rule 64 :alignment-rule 16
     :strong-layout '(:strong)
     :weak-descriptions
     (vector (make-weak-location-description
              model (if host-p (clamsara::make-host-slot-description :identity :weak :offset 8) :weak)
              :object :weak-cleared))
     :ephemeron-descriptions
     (map 'vector
          (lambda (identity clear-p offset)
            (make-ephemeron-description
             model (if host-p (clamsara::make-host-ephemeron-location-description
                               :identity identity :key-offset offset :value-offset (+ offset 8)) identity)
             clear-p :key-cleared :value-cleared))
          #(:uncleared :cleared) #(nil t) #(16 32)))))

(defun under-stop (world function)
  (multiple-value-bind (token reason) (request-safepoint (world-coordinator world) :all :checkpoint)
    (check (and token (null reason)) "Pair stop request ~S" reason)
    (multiple-value-bind (same coverage why) (await-safepoint (world-coordinator world) token)
      (check (and (eq same token) coverage (null why)) "Pair stop coverage ~S" why)
      (unwind-protect (funcall function coverage)
        (check (eq :released (release-safepoint (world-coordinator world) token)) "Pair stop release")))))

(defun with-pair (world holder identity function)
  (let ((found nil))
    (map-ephemeron-descriptors (world-model world) holder
      (lambda (id key value clear-p cleared-key cleared-value)
        (when (eql id identity)
          (setf found t)
          (funcall function key value clear-p cleared-key cleared-value))))
    (check found "Pair identity missing ~S" identity)))

(defun model-valid (world)
  (check (equal '(t nil) (multiple-value-list
                          (object-model-checkpoint-valid-p (world-model world)
                                                          (world-configuration world) :settled)))
         "Value-first carried model rejected"))

(defun checkpoint-round (world)
  (let ((plan (world-plan world)))
    (multiple-value-bind (lease reason) (begin-collector-checkpoint plan :settled #(:quality-mutator))
      (check (and lease (null reason)) "Inactive pair Begin failed ~S" reason)
      (under-stop world
        (lambda (coverage)
          (check (equal '(:park nil) (multiple-value-list
                                      (prepare-checkpoint-actor plan lease :quality-mutator coverage)))
                 "Inactive pair Prepare failed")
          (end-collector-checkpoint plan lease))))
    (check (equal '(t nil) (multiple-value-list (restore-collector-checkpoint plan :settled)))
           "Inactive pair Restore failed")
    (signals-runtime-reason
     (lambda () (allocate-object (world-context world) :quality-node 32 16 (world-node-kind world)))
     :collection-busy)
    (check (equal '(t nil) (multiple-value-list (activate-collector-checkpoint plan)))
           "Inactive pair activation failed")))

(defun stored-pairs (world holder dead)
  (under-stop world
    (lambda (coverage)
      (declare (ignore coverage))
      (map-ephemeron-descriptors (world-model world) holder
        (lambda (id key value clear-p cleared-key cleared-value)
          (check (reference-encoding-equal-p (world-model world)
                   (if clear-p cleared-key dead) (load-reference (world-model world) key))
                 "Inactive key changed ~S" id)
          (check (reference-encoding-equal-p (world-model world)
                   cleared-value (load-reference (world-model world) value))
                 "Inactive value changed ~S" id))))))

(defun inject-carried-word (model location value)
  ;; Test-only corruption of the actual owned word, bypassing the raw store's
  ;; scalar guard. No mirrored candidate or alternate validator is involved.
  (etypecase location
    (clamsara::host-reference-location
     (setf (clamsara::%host-location-value location) value))
    (clamsara.word-model::word-location
     (setf (aref (clamsara.word-model::words model)
                 (+ (clamsara.word-model::word-location-cell location)
                    (clamsara.word-model::word-location-offset location))) value))))

(defun refusal-round (world holder replacement-key replacement-value)
  ;; Inject carried corruption through actual raw locations, then demand both
  ;; read-only Begin refusal and closed Restore/activation refusal. Repair only
  ;; the injected fields; no collector or validator may repair the candidate.
  (let ((model (world-model world)) (plan (world-plan world)) (old-key nil) (old-value nil))
    (under-stop world
      (lambda (coverage)
        (declare (ignore coverage))
        (with-pair world holder :uncleared
          (lambda (key value cp ck cv)
            (declare (ignore cp ck cv))
            (setf old-key (load-reference model key) old-value (load-reference model value))
            (if (vectorp replacement-key) (inject-carried-word model key replacement-key)
                (store-reference-raw model key replacement-key))
            (if (vectorp replacement-value) (inject-carried-word model value replacement-value)
                (store-reference-raw model value replacement-value))))))
    (check (equal '(nil :restore-failed)
                  (multiple-value-list (object-model-checkpoint-valid-p model (world-configuration world) :settled)))
           "Malformed pair model accepted")
    (check (equal '(nil :collector-busy)
                  (multiple-value-list (begin-collector-checkpoint plan :settled #(:quality-mutator))))
           "Malformed pair acquired a checkpoint lease")
    (check (equal '(nil :restore-failed) (multiple-value-list (restore-collector-checkpoint plan :settled)))
           "Malformed pair Restore accepted")
    (check (equal '(nil :restore-failed) (multiple-value-list (activate-collector-checkpoint plan)))
           "Malformed pair activated")
    (under-stop world
      (lambda (coverage)
        (declare (ignore coverage))
        (with-pair world holder :uncleared
          (lambda (key value cp ck cv)
            (declare (ignore cp ck cv))
            (check (and (reference-encoding-equal-p model replacement-key (load-reference model key))
                        (reference-encoding-equal-p model replacement-value (load-reference model value)))
                   "Rejected checkpoint changed pair fields")
            (store-reference-raw model key old-key) (store-reference-raw model value old-value)))))
    (model-valid world)
    (check (restore-collector-checkpoint plan :settled) "Repaired owner rejected")
    (check (activate-collector-checkpoint plan) "Repaired owner activation rejected")))

(defun stage-round (world holder dead)
  ;; Legacy construction-owned fallback scratch is also carried model state.
  ;; This is not a retained historical view or a resumable external-H stage.
  (let ((model (world-model world)) (stage nil))
    (under-stop world
      (lambda (coverage)
        (declare (ignore coverage))
        (multiple-value-bind (copied used) (copy-object-to-staging model holder 16384 64)
          (check (and copied (= used 64)) "Pair stage copy failed")
          (setf stage copied))))
    (model-valid world)
    (checkpoint-round world)
    (under-stop world
      (lambda (coverage)
        (declare (ignore coverage))
        (map-staged-ephemeron-descriptors model stage
          (lambda (id key value cp ck cv)
            (declare (ignore cp ck))
            (when (eql id :uncleared)
              (check (reference-encoding-equal-p model dead (load-reference model key)) "Stage lost inactive bits")
              (store-reference-raw model value :active-value))))))
    (check (equal '(nil :restore-failed) (multiple-value-list
                                         (object-model-checkpoint-valid-p model (world-configuration world) :settled)))
           "Stage active pair resolved its dead key")
    (check (equal '(nil :collector-busy) (multiple-value-list
                                         (begin-collector-checkpoint (world-plan world) :settled #(:quality-mutator))))
           "Malformed active stage admitted")
    (under-stop world
      (lambda (coverage)
        (declare (ignore coverage))
        (map-staged-ephemeron-descriptors model stage
          (lambda (id key value cp ck cv)
            (declare (ignore key cp ck))
            (when (eql id :uncleared) (store-reference-raw model value cv))))
        (check (equal '(:released :complete nil) (multiple-value-list (release-staged-object model stage)))
               "Pair stage release failed")))
    (model-valid world)))

(defun history (factory starts algorithm)
  (with-quality-world
      (world :algorithm algorithm :object-starts starts :model-factory factory
             :configure-model #'configure :extent 1024 :stop-capacity 128)
    (let* ((model (world-model world)) (dead (allocate-node world 11))
           (holder (allocate-object (world-context world) :checkpoint-pairs 64 16
                     (object-kind-descriptor model :checkpoint-pairs))))
      (set-world-root world 0 holder)
      (map-ephemeron-descriptors model holder
        (lambda (id key value cp ck cv) (declare (ignore id cp ck))
          (store-reference-raw model key dead) (store-reference-raw model value cv)))
      (model-valid world)
      (check (eq :complete (cycle-result-status (collect-world world))) "Pair collection failed")
      (setf holder (read-world-root world 0))
      (check (stale-reference-p world dead) "Inactive key retained its dead referent")
      (stored-pairs world holder dead)
      (model-valid world)
      (checkpoint-round world)
      (stored-pairs world holder dead)
      (check (stale-reference-p world dead) "Checkpoint resurrected its inactive key referent")
      (stage-round world holder dead)
      ;; Inactivity requires exact cleared value, never a merely similar word.
      (refusal-round world holder dead :active-value)
      ;; An active value must itself be valid, even with an immediate/live key.
      (refusal-round world holder :live-key dead)
      ;; Raw scalar/encoding admission still applies to an inactive key. An
      ;; arbitrary host object is not a represented word in either model.
      (let ((bad (vector :not-a-word)))
        (refusal-round world holder bad :value-cleared)
        (refusal-round world holder :live-key bad))
      ;; Valid active pairs still carry actual live references through restore.
      (under-stop world
        (lambda (coverage)
          (declare (ignore coverage))
          (with-pair world holder :uncleared
            (lambda (key value cp ck cv)
              (declare (ignore cp ck cv))
              (store-reference-raw model key holder) (store-reference-raw model value holder)))))
      (model-valid world)
      (checkpoint-round world)
      (check (eq :complete (cycle-result-status (collect-world world))) "Post-checkpoint pair collection failed")
      (format t "~&CHECKPOINT-INACTIVE-EPHEMERON ~A/~A/~A PASS~%" (if factory :word :host) starts algorithm))))

(defun run-checkpoint-ephemeron-tests ()
  (dolist (factory (list nil #'clamsara.word-model:make-word-object-model))
    (dolist (starts '(:packed :scalar))
      (dolist (algorithm '(:marksweep :semispace)) (history factory starts algorithm))))
  t)
