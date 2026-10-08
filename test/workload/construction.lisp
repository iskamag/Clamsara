;;;; Exact caller-owned runtime across real Maclina installation exits.
(defpackage #:clamsara.workload.construction.test
  (:use #:cl #:clamsara)
  (:export #:run-workload-construction-tests))
(in-package #:clamsara.workload.construction.test)

(define-condition original-construction-error (error) ())
(defvar *failed-runtime-receivers* nil)
(defvar *reentrant-receiver* nil)
(defvar *reentrant-attempts* 0)
(defvar *foreign-environment* nil)
(defvar *valid-subclass* nil)
(defclass validated-workload-environment (workload-environment) ())

(defun make-runtime (&key receiver)
  (make-workload-runtime :receiver receiver :extent 16384
                         :max-object-bytes 8192 :root-capacity 512))

(defun runtime-inventory (runtime)
  (mapcar (lambda (reader) (funcall reader runtime))
          (list #'clamsara::workload-runtime-roots
                #'clamsara::workload-runtime-root-provider
                #'clamsara::workload-runtime-root-token
                #'clamsara::workload-runtime-configuration
                #'clamsara::workload-runtime-context
                #'clamsara::workload-runtime-environment
                #'clamsara::workload-runtime-model
                #'clamsara::workload-runtime-clients
                #'clamsara::workload-runtime-plan
                #'clamsara::workload-runtime-coordinator
                #'clamsara::workload-runtime-address-space
                #'clamsara::workload-runtime-from-space
                #'clamsara::workload-runtime-to-space)))

(defun rejects-reused-receiver-p (runtime)
  (handler-case (progn (make-runtime :receiver runtime) nil)
    (workload-capability-error (condition)
      (eq :runtime-receiver-not-fresh
          (clamsara::workload-error-reason condition)))))

(defun constructor-initialize-after (environment)
  (when *foreign-environment*
    ;; A real same-class result with foreign initialized service references.
    (dolist (slot '(clamsara::configuration clamsara::model clamsara::barrier
                   clamsara::root-client clamsara::root-provider clamsara::root-token
                   clamsara::root-locations clamsara::execution clamsara::allocation-domain
                   clamsara::context clamsara::kinds))
      (setf (slot-value environment slot) (slot-value *foreign-environment* slot))))
  (when *valid-subclass*
    (change-class environment 'validated-workload-environment))
  (when *reentrant-receiver*
    ;; The ordinary environment constructor runs before installation. It must
    ;; not let a nested factory consume the same supplied runtime identity.
    (incf *reentrant-attempts*)
    (assert (eq :constructing
                (workload-runtime-configuration *reentrant-receiver*)))
    (assert (rejects-reused-receiver-p *reentrant-receiver*))))

(defun successful-receiver-history ()
  (let* ((receiver (make-workload-runtime-receiver))
         (runtime (make-runtime :receiver receiver))
         (inventory (runtime-inventory runtime))
         (configuration (workload-runtime-configuration runtime)))
    (assert (eq receiver runtime))
    (assert (every #'identity inventory))
    (assert (rejects-reused-receiver-p receiver))
    (assert (every #'eq inventory (runtime-inventory runtime)))
    (assert (= 42 (workload-eval (workload-runtime-environment runtime) '(+ 19 23))))
    (close-workload-runtime runtime)
    (assert (eq :complete (clamsara::%configuration-state configuration)))
    ;; A retired record still has its actual service history. It is not a
    ;; fresh receiver and cannot silently acquire a different installation.
    (assert (rejects-reused-receiver-p receiver))) t)

(defun reentrant-construction-history ()
  (let* ((receiver (make-workload-runtime-receiver))
         (*reentrant-receiver* receiver)
         (*reentrant-attempts* 0)
         (runtime (make-runtime :receiver receiver)))
    (assert (= 1 *reentrant-attempts*))
    (assert (eq receiver runtime))
    (assert (= 43 (workload-eval (workload-runtime-environment runtime) '(+ 20 23))))
    (close-workload-runtime runtime)) t)

(defun failed-installation-history (kind)
  (let* ((receiver (make-workload-runtime-receiver))
         (original (fdefinition 'extrinsicl::install-format))
         (marker (make-condition 'original-construction-error)))
    ;; The failure is in the real upstream installer, after six native generic
    ;; definitions. Do not intercept setup to smuggle out its hidden environment.
    (unwind-protect
         (progn
           (setf (fdefinition 'extrinsicl::install-format)
                 (lambda (client environment)
                   (declare (ignore client environment))
                   (if (eq kind :error) (error marker)
                       (throw 'construction-exit (values marker :original)))))
           (if (eq kind :error)
               (assert (eq marker (handler-case (make-runtime :receiver receiver)
                                    (original-construction-error (condition) condition))))
               (assert (equal (list marker :original)
                              (multiple-value-list
                               (catch 'construction-exit (make-runtime :receiver receiver)))))))
      (setf (fdefinition 'extrinsicl::install-format) original))
    (let* ((inventory (runtime-inventory receiver))
           (environment (workload-runtime-environment receiver))
           (configuration (workload-runtime-configuration receiver))
           (installation (slot-value environment 'clamsara::extrinsicl-installation))
           (bindings (extrinsicl::installation-bindings installation)))
      (assert (every #'identity inventory))
      (assert (eq :published (clamsara::%configuration-state configuration)))
      (assert (eq configuration (workload-configuration environment)))
      (assert (eq (workload-runtime-roots receiver) (workload-root-client environment)))
      (assert (eq (clamsara::workload-runtime-root-provider receiver)
                  (workload-root-provider environment)))
      (assert (eq :failed (extrinsicl::installation-state installation)))
      (assert (= 6 (length bindings)))
      (dolist (binding bindings)
        (assert (eq (fdefinition (extrinsicl::installation-binding-name binding))
                    (extrinsicl::installation-binding-generic binding))))
      (assert (rejects-reused-receiver-p receiver))
      (assert (every #'eq inventory (runtime-inventory receiver)))
      (assert (handler-case (progn (close-workload-runtime receiver) nil)
                (workload-error (condition)
                  (eq :installed-function-consumers
                      (clamsara::workload-error-reason condition)))))
      (assert (every #'eq inventory (runtime-inventory receiver)))
      (assert (eq :failed (extrinsicl::installation-state installation)))
      (assert (eq bindings (extrinsicl::installation-bindings installation)))
      ;; Preserve the real partial owner for inspection; no guessed reset or
      ;; successful-close substitution is part of this failure test.
      (push receiver *failed-runtime-receivers*))) t)

(defun foreign-environment-history ()
  (let* ((b (make-runtime)) (environment-b (workload-runtime-environment b))
         (configuration-b (workload-runtime-configuration b))
         (context-b (workload-context environment-b))
         (installation-b (slot-value environment-b 'clamsara::extrinsicl-installation))
         (receiver (make-workload-runtime-receiver)))
    (let ((*foreign-environment* environment-b))
      (assert (handler-case (progn (make-runtime :receiver receiver) nil)
                (workload-capability-error (condition)
                  (eq :environment-binding-substituted
                      (clamsara::workload-error-reason condition))))))
    ;; No foreign owner is published into A's receiver or retired on refusal.
    ;; The earlier construction prefix remains deliberately incomplete.
    (assert (null (workload-runtime-environment receiver)))
    (assert (eq :constructing (workload-runtime-configuration receiver)))
    (assert (handler-case (progn (close-workload-runtime receiver) nil)
              (workload-error (condition)
                (eq :incomplete-runtime-construction
                    (clamsara::workload-error-reason condition)))))
    (assert (eq :bound (clamsara::%context-state context-b)))
    (assert (eq :published (clamsara::%configuration-state configuration-b)))
    (assert (not (clamsara::workload-closed-p environment-b)))
    (assert (eq installation-b (slot-value environment-b 'clamsara::extrinsicl-installation)))
    (assert (extrinsicl:cl-installation-live-p installation-b))
    (assert (= 42 (workload-eval environment-b '(+ 19 23))))
    (close-workload-runtime b)) t)

(defun valid-subclass-history ()
  (let* ((*valid-subclass* t) (receiver (make-workload-runtime-receiver))
         (runtime (make-runtime :receiver receiver)))
    (assert (eq receiver runtime))
    (assert (typep (workload-runtime-environment runtime) 'validated-workload-environment))
    (assert (eq (workload-runtime-configuration runtime)
                (workload-configuration (workload-runtime-environment runtime))))
    (assert (= 43 (workload-eval (workload-runtime-environment runtime) '(+ 20 23))))
    (close-workload-runtime runtime)) t)

(defun run-workload-construction-tests ()
  ;; This exact native hook belongs to these histories. Do not leave a public
  ;; class method installed for later adapter fixtures or replace a foreign
  ;; same-signature method just to obtain our constructor observation.
  (let ((generic #'initialize-instance)
        (specializers (list (find-class 'workload-environment))))
    (assert (null (find-method generic '(:after) specializers nil)))
    (let ((method
            (eval '(defmethod initialize-instance :after
                       ((environment workload-environment) &key)
                     (constructor-initialize-after environment)))))
      (unwind-protect
           (progn
             (successful-receiver-history)
             (reentrant-construction-history)
             (failed-installation-history :error)
             (failed-installation-history :throw)
             (foreign-environment-history)
             (valid-subclass-history)
             (format t "~&WORKLOAD-CONSTRUCTION 6 real caller-owner histories PASS~%")
             t)
        ;; Exact receipt ownership; a replacement/foreign method is untouched.
        (when (eq generic (closer-mop:method-generic-function method))
          (remove-method generic method))))))
