;;;; Actual staged scalar work under a mapper-owned protected borrow.
(defpackage #:clamsara.runtime.staged-borrow.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:local-nicknames (#:w #:clamsara.word-model))
  (:export #:run-staged-borrow-tests #:run-staged-borrow-allocation-rounds))
(in-package #:clamsara.runtime.staged-borrow.test)

(defun offer (abi external maximum)
  (ecase abi
    (:host (make-host-object-model :capacity 256 :slot-capacity 64 :kind-capacity 4
              :max-object-bytes maximum :stage-capacity 2 :external-staging-only-p external))
    (:word (w:make-word-object-model :max-object-bytes maximum :stage-capacity 2
              :external-staging-only-p external))))
(defun dense-kind (model count)
  (make-object-kind-description model :dense :size-rule (* 8 count) :alignment-rule 16
    :strong-layout (loop for i below count collect i)))
(defun source (world kind size)
  (let ((model (world-model world)))
    (allocate-object (world-context world) kind size 16 (object-kind-descriptor model kind))))
(defun copied (model source address size)
  (multiple-value-bind (stage used status reason) (copy-object-to-staging model source address size)
    (check (and stage (= size used) (eq :complete status) (null reason)) "Copy failed") stage))
(defun released (model stage)
  (check-equal '(:released :complete nil) (multiple-value-list (release-staged-object model stage)) "Stage release"))
(defun call-stopped (world function)
  (let ((token (request-safepoint (world-coordinator world) :all :staged-borrow)))
    (multiple-value-bind (same coverage reason) (await-safepoint (world-coordinator world) token)
      (check (and (eq same token) coverage (null reason)) "Actual stop failed"))
    (unwind-protect (funcall function) (release-safepoint (world-coordinator world) token))))
(defun word-rejection (function reason)
  (handler-case (progn (funcall function) (error "Expected Word refusal ~S" reason))
    (w:word-model-error (condition)
      (check (eq reason (w:word-model-error-reason condition)) "Wrong Word refusal"))))
(defun interval-rejection (function)
  (handler-case (progn (funcall function) (error "Lost full interval admitted"))
    (clamsara::staging-buffer-error (condition)
      (check (eq :staging-reservation-lost (clamsara::staging-buffer-error-reason condition))
             "Wrong interval refusal"))))

;; Observe the real full-interval operation without replacing its algorithm.
;; Restoration is unconditional; no production owner operation is mocked.
(defun call-counted (function)
  (let ((original (fdefinition 'clamsara::%staging-interval-owned-p)) (calls 0) (cells 0))
    (unwind-protect
      (progn
        (setf (fdefinition 'clamsara::%staging-interval-owned-p)
              (lambda (model address size owner)
                (incf calls)
                (incf cells (ceiling size (clamsara::fixed-staging-buffer-quantum
                                           (clamsara::fixed-staging-address-buffer address))))
                (funcall original model address size owner)))
        (funcall function)
        (values calls cells))
      (setf (fdefinition 'clamsara::%staging-interval-owned-p) original))))

(defun scaling-history (abi external starts count)
  (let ((size (* 8 count)))
    (with-quality-world (world :algorithm :marksweep :extent 1024 :object-starts starts
      :model-factory (lambda () (offer abi external size))
      :configure-model (lambda (model) (dense-kind model count)))
      (let* ((model (world-model world)) (source (source world :dense size))
             (buffer (make-object-staging-buffer model size 16))
             (address (if external (object-staging-address model buffer 0) 16384)) escaped)
        (map-reference-locations model source
          (lambda (id loc) (store-reference-raw model loc (+ 10 id))))
        (call-stopped world
          (lambda ()
            (let ((stage (copied model source address size)) (visited 0))
              (multiple-value-bind (calls cells)
                  (call-counted
                    (lambda ()
                      (map-staged-reference-locations model stage
                        (lambda (id loc)
                          (incf visited) (setf escaped loc)
                          (check (= (+ 10 id) (load-reference model loc)) "Copied field changed")
                          (store-reference-raw model loc (+ 20 id))
                          (multiple-value-bind (old changed)
                              (cas-reference-raw model loc (+ 20 id) (+ 30 id) :relaxed)
                            (check (and (= old (+ 20 id)) changed) "Actual staged CAS failed"))))))
                (check (and (= visited count) (= calls (if external 1 0))
                            (= cells (if external (ceiling size 16) 0)))
                       "Scalar work rescanned scratch: ~S/~S/~S count=~D calls=~D cells=~D"
                       abi external starts count calls cells)
                (format t "~&STAGED-BORROW-SCALING ~S/~S/~S refs=~D full-span-calls=~D cells=~D~%"
                        abi external starts count calls cells))
              (when (eq abi :word)
                (word-rejection (lambda () (load-reference model escaped)) :location-not-borrowed))
              (map-staged-reference-locations model stage
                (lambda (id loc) (check (= (+ 30 id) (load-reference model loc)) "CAS result lost")))
              (released model stage))))
        (map-reference-locations model source
          (lambda (id loc) (check (= (+ 10 id) (load-reference model loc)) "Staged write changed old heap")))))))

(defun mixed-kind (model)
  (make-object-kind-description model :mixed :size-rule 64 :alignment-rule 16 :strong-layout '(0)
    :weak-descriptions (list (make-weak-location-description model :weak :weak nil))
    :ephemeron-descriptions (list (make-ephemeron-description model :pair nil nil nil))))
(define-condition injected-borrow-exit (error) ())
(defun held-history (starts external)
  (with-quality-world (world :algorithm :marksweep :object-starts starts
    :model-factory (lambda () (offer :word external 64)) :configure-model #'mixed-kind)
    (with-quality-world (foreign :algorithm :marksweep :model-factory (lambda () (offer :word external 64)))
      (let* ((model (world-model world)) (other (world-model foreign)) (source (source world :mixed 64))
             (buffer (make-object-staging-buffer model 64 16))
             (address (if external (object-staging-address model buffer 0) 16384)))
        (call-stopped world
          (lambda ()
            (let* ((stage (copied model source address 64))
                   (generation (w::staged-object-generation stage)) escaped)
              (flet ((held (loc)
                       (setf escaped loc)
                       (check-equal '(nil :failed :stage-borrowed)
                         (multiple-value-list (release-staged-object model stage)) "Borrowed release")
                       (check-equal '(nil :failed :stage-borrowed)
                         (multiple-value-list (reserve-staged-object-destination model stage
                                                (reference-address model source))) "Borrowed reservation")
                       (word-rejection (lambda () (install-staged-object model stage source)) :stage-borrowed)
                       (word-rejection (lambda () (load-reference other loc)) :location-not-borrowed)
                       ;; Corrupt the carried generation, not the object payload;
                       ;; all scalar operations must fail before touching storage.
                       (unwind-protect
                         (progn
                           (incf (w::word-location-stage-generation loc))
                           (word-rejection (lambda () (load-reference model loc)) :stale-location)
                           (word-rejection (lambda () (store-reference-raw model loc :bad)) :stale-location)
                           (word-rejection (lambda () (cas-reference-raw model loc nil :bad :relaxed)) :stale-location))
                         (setf (w::word-location-stage-generation loc) generation))
                       (check (null (load-reference model loc)) "Refusal changed borrowed word")))
                (map-staged-reference-locations model stage (lambda (id loc) (declare (ignore id)) (held loc)))
                (map-staged-weak-descriptors model stage (lambda (id loc cleared) (declare (ignore id cleared)) (held loc)))
                (map-staged-ephemeron-descriptors model stage
                  (lambda (id key value clear-p clear-key clear-value)
                    (declare (ignore id clear-p clear-key clear-value)) (held key) (held value))))
              (word-rejection (lambda () (load-reference model escaped)) :location-not-borrowed)
              (dolist (exit '(:error :throw))
                (let ((original (make-condition 'injected-borrow-exit)))
                  (flet ((leave (id loc)
                           (declare (ignore id)) (setf escaped loc)
                           (store-reference-raw model loc :retained)
                           (if (eq exit :throw) (throw 'borrow-exit original) (error original))))
                    (if (eq exit :throw)
                        (check (eq original (catch 'borrow-exit (map-staged-reference-locations model stage #'leave)))
                               "Borrow cleanup replaced THROW")
                        (handler-case (progn (map-staged-reference-locations model stage #'leave) (error "Missing ERROR"))
                          (injected-borrow-exit (observed) (check (eq original observed) "Borrow cleanup replaced ERROR")))))
                  (check (and (eq :active (w::staged-object-state stage))
                              (zerop (w::staged-object-borrows stage))
                              (= generation (w::staged-object-generation stage))) "Unknown exit released stage")
                  (when external
                    (check (every (lambda (owner) (eq stage owner)) (clamsara::fixed-staging-buffer-owners buffer))
                           "Unknown exit released scratch"))
                  (word-rejection (lambda () (load-reference model escaped)) :location-not-borrowed)
                  (map-staged-reference-locations model stage
                    (lambda (id loc) (declare (ignore id)) (check (eq :retained (load-reference model loc)) "Unknown write lost")))))
              (released model stage))))))))

(defun lost-owner-history (starts)
  (with-quality-world (world :algorithm :marksweep :object-starts starts
    :model-factory (lambda () (offer :word t 64)) :configure-model #'mixed-kind)
    (let* ((model (world-model world)) (source (source world :mixed 64))
           (buffer (make-object-staging-buffer model 64 16))
           (owners (clamsara::fixed-staging-buffer-owners buffer)))
      (call-stopped world
        (lambda ()
          (let* ((stage (copied model source (object-staging-address model buffer 0) 64))
                 (bytes (copy-seq (clamsara::fixed-staging-buffer-bytes buffer)))
                 (words (copy-seq (clamsara::fixed-staging-buffer-words buffer))) (visits 0))
            ;; Lose the last cell: checking just a prefix cannot admit this stage.
            (unwind-protect
              (progn
                (setf (aref owners 3) nil)
                (interval-rejection (lambda () (map-staged-reference-locations model stage
                                                 (lambda (id loc) (declare (ignore id loc)) (incf visits)))))
                (interval-rejection (lambda () (map-staged-weak-descriptors model stage
                                                 (lambda (id loc cleared) (declare (ignore id loc cleared)) (incf visits)))))
                (interval-rejection (lambda () (map-staged-ephemeron-descriptors model stage
                                                 (lambda (&rest args) (declare (ignore args)) (incf visits)))))
                (interval-rejection (lambda () (install-staged-object model stage source)))
                (check-equal '(nil :failed :reservation-lost) (multiple-value-list (release-staged-object model stage))
                             "Lost owner release")
                (check (and (zerop visits) (eq :active (w::staged-object-state stage))
                            (zerop (w::staged-object-borrows stage))
                            (loop for i below 3 always (eq stage (aref owners i)))
                            (equalp bytes (clamsara::fixed-staging-buffer-bytes buffer))
                            (equalp words (clamsara::fixed-staging-buffer-words buffer)))
                       "Lost ownership caused callback or guessed prefix cleanup"))
              (setf (aref owners 3) stage))
            (map-staged-reference-locations model stage #'values)
            (released model stage)))))))

(defun run-staged-borrow-tests ()
  (dolist (abi '(:host :word)) (dolist (external '(nil t))
    (dolist (starts '(:packed :scalar)) (dolist (count '(8 16 32))
      (scaling-history abi external starts count)))))
  (dolist (starts '(:packed :scalar))
    (dolist (external '(nil t)) (held-history starts external))
    (lost-owner-history starts))
  (format t "~&STAGED-BORROW 24 scalar scaling + 4 held/unknown + 2 lost-owner histories PASS~%") t)

(defun run-staged-borrow-allocation-rounds ()
  (dolist (external '(nil t))
    (with-quality-world (world :algorithm :marksweep
      :model-factory (lambda () (offer :word external 256))
      :configure-model (lambda (model) (dense-kind model 32)))
      (let* ((model (world-model world)) (source (source world :dense 256))
             (buffer (make-object-staging-buffer model 256 16))
             (address (if external (object-staging-address model buffer 0) 16384))
             (visitor (lambda (id loc) (declare (ignore id))
                        (let ((old (load-reference model loc)))
                          (store-reference-raw model loc old) (cas-reference-raw model loc old old :relaxed)))))
        (call-stopped world
          (lambda ()
            (let ((stage (copied model source address 256)))
              (unwind-protect
                (flet ((rounds () (dotimes (i 256) (map-staged-reference-locations model stage visitor))))
                  (rounds)
                  (let ((bytes (sb-aprof:aprof-run #'rounds :stream nil)))
                    (check (eql 0 bytes) "Staged scalar loop allocated ~S" bytes)
                    (format t "~&STAGED-BORROW-ALLOCATION external=~S bytes=~D/256 dense-maps~%" external bytes)))
                (released model stage)))))))) t)
