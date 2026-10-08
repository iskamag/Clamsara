;;;; A completed runtime identity must not own expired root/coordination services.
(defpackage #:clamsara.workload.runtime-retirement.test
  (:use #:cl #:clamsara)
  (:import-from #:clamsara.workload.provider-retirement.test
                #:make-runtime #:produced #:with-hook-method)
  (:export #:run-runtime-retirement-reachability #:run-runtime-retirement-tests
           #:query-substitution-history))
(in-package #:clamsara.workload.runtime-retirement.test)

(defstruct retained-runtime runtime offer weak configuration raw)
(defvar *kept* nil)
(defparameter *roles*
  '(roots clients plan coordinator address-space from-space to-space
    providers tokens entries registration-scratch directory registration-seen
    coverage joined wake-counts))

(defun service-links (runtime)
  (list (workload-runtime-roots runtime) (clamsara::workload-runtime-clients runtime)
        (workload-runtime-plan runtime) (workload-runtime-coordinator runtime)
        (workload-runtime-address-space runtime)
        (clamsara::workload-runtime-from-space runtime)
        (clamsara::workload-runtime-to-space runtime)))

(defun service-objects (runtime)
  (let ((roots (workload-runtime-roots runtime))
        (coordinator (workload-runtime-coordinator runtime)))
    (append (service-links runtime)
            (list (clamsara::simulator-root-providers roots)
                  (clamsara::simulator-root-token-reserve roots)
                  (clamsara::simulator-root-entry-reserve roots)
                  (clamsara::simulator-root-registration-scratch roots)
                  (clamsara::simulator-root-directory roots)
                  (clamsara::simulator-root-registration-seen roots)
                  (clamsara::simulator-coordinator-coverage coordinator)
                  (clamsara::simulator-joined-providers coordinator)
                  (clamsara::simulator-wake-counts coordinator)))))

(defun live-roles (owner)
  (loop for role in *roles* for pointer in (retained-runtime-weak owner)
        when (nth-value 1 (sb-ext:weak-pointer-value pointer)) collect role))

(defun closed-configuration-service-roles ()
  ;; The completed CFG still owns the actual root service and numeric wake
  ;; diagnostics, while its retired coordinator has disposed of bulk reserve.
  (remove-if (lambda (role) (member role '(coverage joined))) *roles*))

(defun watch-runtime (runtime &optional keep-configuration-p)
  (make-retained-runtime
   :runtime runtime :offer (workload-runtime-model runtime)
   :configuration (when keep-configuration-p (workload-runtime-configuration runtime))
   :weak (mapcar #'sb-ext:make-weak-pointer (service-objects runtime))))

(defun assert-closed-diagnostics (owner)
  (let ((runtime (retained-runtime-runtime owner)))
    (assert (every #'null (service-links runtime)))
    (assert (null (workload-runtime-configuration runtime)))
    (assert (eq (retained-runtime-offer owner) (workload-runtime-model runtime)))
    (assert (= 2048 (clamsara::host-model-capacity (workload-runtime-model runtime))))
    (assert (not (clamsara::host-model-bound-p (workload-runtime-model runtime))))
    (assert (eq runtime
                (clamsara::provider-retirement-runtime
                 (clamsara::workload-provider-retirement
                  (clamsara::workload-runtime-root-provider runtime)))))
    (close-workload-runtime runtime)))

(defun produce-closed-runtime ()
  (let* ((runtime (make-runtime)) (owner (watch-runtime runtime)))
    (assert (= 42 (workload-eval (workload-runtime-environment runtime) '(+ 19 23))))
    (close-workload-runtime runtime)
    ;; This producer returns no CFG/plan/service/raw loan. The exact runtime
    ;; and its small provider/unbound-offer diagnostic identities stay held.
    owner))

(defun run-runtime-retirement-reachability ()
  (let ((owner (produced #'produce-closed-runtime)))
    (push owner *kept*)
    ;; Disclosed isolated reachability observation; no SCRUB/stack surgery or
    ;; collection added to production close or a public-default gate.
    (sb-ext:gc :full t)
    (let ((live (live-roles owner)))
      (format t "~&RUNTIME-RETIREMENT runtime-only identity; live service roles=~S~%" live)
      (assert (null live) () "Closed runtime retains actual service backing: ~S" live))
    (assert-closed-diagnostics owner)
    t))

(defun raw-registration-history ()
  (let ((owner
          (produced
           (lambda ()
             (let* ((runtime (make-runtime)) (owner (watch-runtime runtime))
                    (roots (workload-runtime-roots runtime))
                    ;; The factory reserves every entry for workload/finalizer
                    ;; locations. An independent zero-location registration
                    ;; uses a real spare provider slot, without resizing them.
                    (external (clamsara::make-simulator-root-provider 0))
                    (token (register-root-provider roots :external-runtime-owner 0 external))
                    (arrays (list (clamsara::simulator-root-providers roots)
                                  (clamsara::simulator-root-token-reserve roots)
                                  (clamsara::simulator-root-entry-reserve roots))))
               (close-workload-runtime runtime)
               (assert (every #'eq arrays
                              (list (clamsara::simulator-root-providers roots)
                                    (clamsara::simulator-root-token-reserve roots)
                                    (clamsara::simulator-root-entry-reserve roots))))
               (assert (clamsara::simulator-provider-token-active-p token))
               (assert (eq external (clamsara::simulator-provider-token-provider token)))
               (setf (retained-runtime-raw owner) (list roots external token arrays))
               owner)))))
    (push owner *kept*)
    (sb-ext:gc :full t)
    (assert (member 'roots (live-roles owner)))
    (assert-closed-diagnostics owner)
    (destructuring-bind (roots external token arrays) (retained-runtime-raw owner)
      (declare (ignore arrays))
      (assert (eq external (clamsara::simulator-provider-token-provider token)))
      (unregister-root-provider roots token)
      ;; Runtime unregister freed its own entries. The externally retained
      ;; real service can now register/load/unregister an actual exact location.
      (let* ((successor-provider (clamsara::make-simulator-root-provider 1))
             (location (clamsara::simulator-root-location successor-provider 0))
             (successor (register-root-provider roots :successor-runtime-owner 1 successor-provider)))
        (assert (not (eq token successor)))
        ;; The external location owner still implements its public raw store
        ;; primitive. The closed runtime's barrier context is not resurrected.
        (provider-root-store location nil)
        (assert (null (root-provider-load roots successor location)))
        (unregister-root-provider roots successor)))
    (format t "~&RUNTIME-RETIREMENT raw root service/actual registration unchanged and usable~%")
    t))

(defun produce-qualified-runtime (qualifier mode count)
  (produced
   (lambda ()
     (let* ((runtime (make-runtime)) (owner (watch-runtime runtime t))
            (configuration (retained-runtime-configuration owner))
            (hook-owner (clamsara.workload.provider-retirement.test::watch-runtime runtime))
            (clamsara.workload.provider-retirement.test::*hook-owner* hook-owner)
            (clamsara.workload.provider-retirement.test::*hook-mode* mode)
            (clamsara.workload.provider-retirement.test::*hook-seen* nil))
       (with-hook-method 'clamsara::retire-workload-runtime-services qualifier runtime '(configuration)
         (lambda () (clamsara.workload.provider-retirement.test::capture-close hook-owner)) count)
       (unless count
         (assert clamsara.workload.provider-retirement.test::*hook-seen*)
         (ecase mode
           (:error (assert (eq (clamsara.workload.provider-retirement.test::owner-marker hook-owner)
                              (first (clamsara.workload.provider-retirement.test::owner-outcome hook-owner)))))
           (:throw (assert (equal (list :original 71
                                  (clamsara.workload.provider-retirement.test::owner-marker hook-owner))
                                 (clamsara.workload.provider-retirement.test::owner-outcome hook-owner))))))
       (assert (eq configuration (workload-runtime-configuration runtime)))
       (assert (eq :complete (clamsara::%configuration-state configuration)))
       (assert (not (clamsara::provider-retirement-active-p
                     (clamsara::workload-provider-retirement
                      (clamsara::workload-runtime-root-provider runtime)))))
       (assert (clamsara::%workload-runtime-service-custody-p
                runtime (clamsara::%configuration-clients configuration)
                (clamsara::%configuration-plan configuration)
                (clamsara::construction-root-client (clamsara::%configuration-clients configuration))
                (clamsara::construction-stop-coordinator (clamsara::%configuration-clients configuration))
                (clamsara::construction-address-space-client (clamsara::%configuration-clients configuration))
                (clamsara::%plan-spaces (clamsara::%configuration-plan configuration))))
       owner))))

(defun qualified-history (qualifier mode &optional count)
  (let ((owner (produce-qualified-runtime qualifier mode count)))
    (push owner *kept*)
    ;; Producer locals have genuinely expired. Keep the exact unresolved CFG,
    ;; not a hidden list of original service objects, through ordinary FULL.
    (sb-ext:gc :full t)
    (assert (equal (closed-configuration-service-roles) (live-roles owner)))
    (when (member qualifier '(:after :around))
      (assert (every #'null (service-links (retained-runtime-runtime owner)))))
    (produced (lambda () (close-workload-runtime (retained-runtime-runtime owner))))
    (assert-closed-diagnostics owner)
    ;; This independent closed CFG remains deliberately held after ACK. Its
    ;; actual root service remains a positive owner, without expired bank.
    (sb-ext:gc :full t)
    (assert (equal (closed-configuration-service-roles) (live-roles owner))))
  (format t "~&RUNTIME-RETIREMENT ~S/~S/~S exact CFG custody; retry full-GF ACK~%" qualifier mode count)
  t)

(defun reentry-history ()
  (produced
   (lambda ()
     (let* ((runtime (make-runtime)) (owner (watch-runtime runtime))
            (hook-owner (clamsara.workload.provider-retirement.test::watch-runtime runtime))
            (other (make-runtime))
            (clamsara.workload.provider-retirement.test::*hook-owner* hook-owner)
            (clamsara.workload.provider-retirement.test::*hook-mode* :reenter)
            (clamsara.workload.provider-retirement.test::*hook-seen* nil)
            (clamsara.workload.provider-retirement.test::*independent* other))
       (with-hook-method 'clamsara::retire-workload-runtime-services :after runtime '(configuration)
         (lambda () (close-workload-runtime runtime)))
       (assert clamsara.workload.provider-retirement.test::*hook-seen*)
       (assert-closed-diagnostics owner)
       (assert (null (workload-runtime-configuration other)))
       (push owner *kept*))))
  (format t "~&RUNTIME-RETIREMENT reentry refused; independent runtime closes normally~%")
  t)

(defun substitution-history (reader)
  (produced
   (lambda ()
     (let* ((runtime (make-runtime)) (other (make-runtime))
            (configuration (workload-runtime-configuration runtime))
            (original (funcall reader runtime)) (replacement (funcall reader other))
            (writer (fdefinition (list 'setf reader)))
            (generic #'clamsara::retire-workload-runtime-services)
            (method
              (eval `(defmethod clamsara::retire-workload-runtime-services :before
                         ((runtime (eql ',runtime)) configuration)
                       (declare (ignore configuration))
                       (funcall ',writer ',replacement runtime)))))
       (unwind-protect
            (assert (handler-case (progn (close-workload-runtime runtime) nil)
                      (clamsara::workload-error (condition)
                        (eq :workload-runtime-still-owned (clamsara::workload-error-reason condition)))))
         (when (eq generic (sb-mop:method-generic-function method)) (remove-method generic method)))
       (assert (eq replacement (funcall reader runtime)))
       (assert (eq replacement (funcall reader other)))
       (assert (eq configuration (workload-runtime-configuration runtime)))
       (funcall writer original runtime)
       (close-workload-runtime runtime)
       (close-workload-runtime other)
       (push (list runtime other configuration original replacement) *kept*))))
  (format t "~&RUNTIME-RETIREMENT foreign ~S refused without dropping either real owner~%" reader)
  t)

(defun preflight-history ()
  (let* ((runtime (make-runtime)) (configuration (workload-runtime-configuration runtime))
         (before (service-links runtime)))
    (assert (handler-case
                (progn (clamsara::retire-workload-runtime-services runtime configuration) nil)
              (clamsara::workload-error (condition)
                (eq :workload-runtime-still-owned (clamsara::workload-error-reason condition)))))
    (assert (every #'eq before (service-links runtime)))
    (assert (= 42 (workload-eval (workload-runtime-environment runtime) '(+ 19 23))))
    (close-workload-runtime runtime))
  (format t "~&RUNTIME-RETIREMENT pre-ACK direct retirement refused; execution still usable~%")
  t)

(defun query-substitution-history (reader)
  (produced
   (lambda ()
     (let* ((runtime (make-runtime)) (other (make-runtime))
            (configuration (workload-runtime-configuration runtime))
            (clients (clamsara::workload-runtime-clients runtime))
            (original (funcall reader runtime)) (replacement (funcall reader other))
            (writer (fdefinition (list 'setf reader)))
            (generic #'clamsara::construction-address-space-client)
            (method
              (eval `(defmethod clamsara::construction-address-space-client :after
                         ((clients (eql ',clients)))
                       (declare (ignore clients))
                       (funcall ',writer ',replacement ',runtime)))))
       (unwind-protect
            (assert (handler-case (progn (close-workload-runtime runtime) nil)
                      (clamsara::workload-error (condition)
                        (eq :workload-runtime-still-owned (clamsara::workload-error-reason condition))))
                    () "Late owner query dropped an uncustodied replacement: ~S" reader)
         (when (eq generic (sb-mop:method-generic-function method)) (remove-method generic method)))
       (assert (eq replacement (funcall reader runtime)))
       (assert (eq replacement (funcall reader other)))
       (assert (eq configuration (workload-runtime-configuration runtime)))
       (funcall writer original runtime)
       (close-workload-runtime runtime)
       (close-workload-runtime other)
       (push (list runtime other configuration original replacement) *kept*))))
  (format t "~&RUNTIME-RETIREMENT later owner query cannot hide foreign ~S~%" reader)
  t)

(defun run-runtime-retirement-tests ()
  (run-runtime-retirement-reachability)
  (raw-registration-history)
  (dolist (qualifier '(:before :after :around))
    (dolist (mode '(:error :throw)) (qualified-history qualifier mode)))
  (dolist (count '(0 1 3)) (qualified-history :around :error count))
  (reentry-history)
  (dolist (reader '(clamsara::workload-runtime-roots clamsara::workload-runtime-clients
                    clamsara::workload-runtime-plan clamsara::workload-runtime-coordinator
                    clamsara::workload-runtime-address-space clamsara::workload-runtime-from-space
                    clamsara::workload-runtime-to-space))
    (substitution-history reader))
  (preflight-history)
  (query-substitution-history 'clamsara::workload-runtime-plan)
  (query-substitution-history 'clamsara::workload-runtime-clients)
  (format t "~&RUNTIME-RETIREMENT 22 actual runtime-only/custody/raw-service/qualified histories PASS~%")
  t)
