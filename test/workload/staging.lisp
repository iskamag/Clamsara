;;;; The workload owns stage descriptors; a staged consumer owns its payload.
(defpackage #:clamsara.workload.staging.test
  (:use #:cl #:clamsara)
  (:export #:run-workload-staging-tests))
(in-package #:clamsara.workload.staging.test)

(defclass scratch-consumer (movement-participant)
  ((buffer :initform nil :accessor consumer-buffer)))
(defmethod clamsara::component-requires-bound-object-model-p ((owner scratch-consumer))
  (declare (ignore owner)) t)
(defmethod initialize-component ((owner scratch-consumer) construction)
  (setf (consumer-buffer owner)
        (make-object-staging-buffer
         (configuration-object-model (clamsara::construction-configuration construction))
         8192 16)))
(defmethod clamsara::map-construction-auxiliary-storage ((owner scratch-consumer) function)
  (call-next-method)
  (clamsara::%map-construction-auxiliary-once (consumer-buffer owner) function)
  (values))
(defmethod prepare-movement-participant ((owner scratch-consumer) cycle)
  (declare (ignore owner cycle)) (values :ready nil))
(defmethod cancel-movement-participant ((owner scratch-consumer) cycle)
  (declare (ignore owner cycle)) (values))
(defmethod finish-movement-participant ((owner scratch-consumer) cycle)
  (declare (ignore owner cycle)) (values))
(defmethod drain-component ((owner scratch-consumer) configuration)
  (declare (ignore configuration))
  (if (every #'null (clamsara::fixed-staging-buffer-owners (consumer-buffer owner)))
      (values :complete nil) (values :retained :scratch-still-owned)))
(defmethod deactivate-component ((owner scratch-consumer) construction)
  (declare (ignore construction))
  (clamsara::%retire-fixed-staging-buffer (consumer-buffer owner)))

(defun consumer-plan (owner &key base byte-extent packing-quantum trace-capacity
                            conditional-capacity finalizer-capacity root-client
                            coordinator diagnostics registry &allow-other-keys)
  (let* ((extent (/ byte-extent 2))
         (from (make-semispace-space
                :name :from :extent extent :packing-quantum packing-quantum :role :allocation
                :object-start-map (make-object-start-marks
                                   :domain (make-metadata-domain :base base :limit (+ base extent)
                                                                :granularity packing-quantum))
                :forwarding (make-side-forwarding
                             :domain (make-metadata-domain :base base :limit (+ base extent)
                                                          :granularity packing-quantum))))
         (to (make-semispace-space
              :name :to :extent extent :packing-quantum packing-quantum :role :reserve
              :object-start-map (make-object-start-marks
                                 :domain (make-metadata-domain :base (+ base extent)
                                                              :limit (+ base byte-extent)
                                                              :granularity packing-quantum))
              :forwarding (make-side-forwarding
                           :domain (make-metadata-domain :base (+ base extent)
                                                        :limit (+ base byte-extent)
                                                        :granularity packing-quantum)))))
    (make-semispace-plan :from-space from :to-space to :packing-quantum packing-quantum
      :trace-capacity trace-capacity :conditional-capacity conditional-capacity
      :finalizer-capacity finalizer-capacity :root-client root-client :coordinator coordinator
      :diagnostics diagnostics :registry registry :movement-participants (list owner))))

(defun make-runtime (owner)
  (make-workload-runtime :extent 16384 :max-object-bytes 8192 :root-capacity 512
    :plan-factory (lambda (&rest arguments) (apply #'consumer-plan owner arguments))))

(defun assert-capacity (model free)
  (assert (equal (list 8 free 8192) (multiple-value-list (object-staging-capacity model))))
  (assert (clamsara::host-model-external-staging-only-p model))
  (map nil (lambda (stage)
             (assert (zerop (length (clamsara::host-staged-object-bytes stage))))
             (assert (zerop (length (clamsara::host-staged-object-words stage)))))
       (clamsara::host-model-stages model)))

(defun array-source (environment)
  (workload-eval environment
                 '(let ((a (make-array 19 :initial-element 17)))
                    (setf (aref a 7) (cons 11 22)) a)))

(defun external-copy-history ()
  (let* ((owner (make-instance 'scratch-consumer)) (runtime (make-runtime owner))
         (environment (workload-runtime-environment runtime))
         (configuration (workload-runtime-configuration runtime))
         (model (configuration-object-model configuration))
         (source (array-source environment)) (buffer (consumer-buffer owner))
         (head (clamsara::host-model-free-stages model)))
    (assert-capacity model 8)
    ;; The consumer's real buffer and every backing were inventoried before
    ;; publication; zero model payload does not omit the consumer's capacity.
    (clamsara::map-construction-auxiliary-storage buffer
      (lambda (object)
        (assert (clamsara::%simulator-auxiliary-retains-object-p
                 (clamsara::configuration-construction-context configuration) object))))
    (assert (= 168 (object-size model source)))
    (assert (equal '(nil 0 :failed :external-scratch-required)
                   (multiple-value-list (copy-object-to-staging model source 32768 256))))
    (assert (eq head (clamsara::host-model-free-stages model)))
    (assert-capacity model 8)
    (assert (every #'null (clamsara::fixed-staging-buffer-owners buffer)))
    (assert (every #'zerop (clamsara::fixed-staging-buffer-bytes buffer)))
    (let* ((values (multiple-value-list
                    (copy-object-to-staging model source (object-staging-address model buffer 0) 256)))
           (stage (first values)) (seen 0))
      (assert (equal (rest values) '(168 :complete nil)))
      (assert-capacity model 7)
      (map-staged-reference-locations model stage
        (lambda (index location)
          (let ((value (load-reference model location)))
            (if (= index 7)
                (assert (eq value (clamsara::%guest-array-ref environment source 7)))
                (assert (= value 17))))
          (incf seen)))
      (assert (= seen 19))
      (assert (equal '(:released :complete nil)
                     (multiple-value-list (release-staged-object model stage)))))
    (assert-capacity model 8)
    ;; A nonempty variable representation and its strong element really move
    ;; via the direct semispace path while all private payload lengths stay zero.
    (let ((result (make-cycle-result-record (workload-runtime-plan runtime))))
      (collect configuration :all :explicit result)
      (assert (eq :complete (cycle-result-status result)))
      (assert (= 2 (cycle-result-count result :objects-moved))))
    (let ((moved (first (maclina.vm-cross::vm-values
                         (clamsara::workload-provider-vm
                          (clamsara::workload-runtime-root-provider runtime))))))
      (assert (= 19 (clamsara::%guest-length environment moved)))
      (assert (= 17 (clamsara::%guest-array-ref environment moved 18)))
      (assert (= 22 (workload-read-slot environment
                                     (clamsara::%guest-array-ref environment moved 7) :cdr))))
    (assert-capacity model 8)
    ;; The maximum object size remains executable, not merely a capacity query.
    (let* ((maximum (workload-eval environment '(make-array 1022 :initial-element 29)))
           (values (multiple-value-list
                    (copy-object-to-staging model maximum (object-staging-address model buffer 0) 8192))))
      (assert (= 8192 (object-size model maximum)))
      (assert (equal (rest values) '(8192 :complete nil)))
      (assert (equal '(:released :complete nil)
                     (multiple-value-list (release-staged-object model (first values)))))
      (let ((result (make-cycle-result-record (workload-runtime-plan runtime))))
        (collect configuration :all :explicit result)
        (assert (eq :complete (cycle-result-status result)))
        (assert (= 1 (cycle-result-count result :objects-moved))))
      (let ((moved (first (maclina.vm-cross::vm-values
                           (clamsara::workload-provider-vm
                            (clamsara::workload-runtime-root-provider runtime))))))
        (assert (= 1022 (clamsara::%guest-length environment moved)))
        (assert (= 29 (clamsara::%guest-array-ref environment moved 1021)))))
    (workload-eval environment nil)
    (close-workload-runtime runtime)
    (assert (eq :complete (clamsara::%configuration-state configuration))))
  t)

(define-condition original-copy-error (error) ())
(defvar *copy-exit* nil)
(defvar *copy-marker* nil)
(defvar *copy-prefix* nil)
(defvar *unknown-owners* nil)

(defun unknown-copy-history (exit)
  (let* ((owner (make-instance 'scratch-consumer)) (runtime (make-runtime owner))
         (environment (workload-runtime-environment runtime))
         (model (configuration-object-model (workload-runtime-configuration runtime)))
         (source (array-source environment)) (buffer (consumer-buffer owner))
         (*copy-exit* exit) (*copy-marker* (make-condition 'original-copy-error))
         (*copy-prefix* nil))
    (flet ((copy-now ()
             (copy-object-to-staging model source (object-staging-address model buffer 0) 256)))
      (if (eq exit :error)
          (assert (eq *copy-marker* (handler-case (copy-now)
                                      (original-copy-error (condition) condition))))
          (assert (equal (list *copy-marker* :original 23)
                         (multiple-value-list (catch 'copy-exit (copy-now)))))))
    (assert (equal (rest *copy-prefix*) '(168 :complete nil)))
    (let ((stage (first *copy-prefix*)))
      (assert-capacity model 7)
      (assert (find stage (clamsara::fixed-staging-buffer-owners buffer) :test #'eq))
      (assert (eq :active (clamsara::host-staged-object-state stage)))
      ;; The whole copy did not acknowledge. Retain the exact consumer and
      ;; scratch; do not manufacture successful release from the primary tuple.
      (push (list runtime owner source stage *copy-marker*) *unknown-owners*)))
  t)

(defun run-workload-staging-tests ()
  (external-copy-history)
  (let* ((generic #'copy-object-to-staging)
         (specializers (list (find-class 'clamsara::host-bound-object-model)
                             (find-class t) (find-class t) (find-class t))))
    (assert (null (find-method generic '(:around) specializers nil)))
    (let ((method
            (eval '(defmethod copy-object-to-staging :around
                       ((model clamsara::host-bound-object-model) source address capacity)
                     (if *copy-exit*
                         (progn
                           (setf *copy-prefix* (multiple-value-list (call-next-method)))
                           (if (eq *copy-exit* :error) (error *copy-marker*)
                               (throw 'copy-exit (values *copy-marker* :original 23))))
                         (call-next-method))))))
      (unwind-protect (progn (unknown-copy-history :error) (unknown-copy-history :throw))
        (when (eq generic (closer-mop:method-generic-function method))
          (remove-method generic method)))))
  (format t "~&WORKLOAD-STAGING 3 consumer-backed/direct-copy/unknown histories PASS~%")
  t)
