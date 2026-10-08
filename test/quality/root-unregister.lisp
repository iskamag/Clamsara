(defpackage #:clamsara.quality.root-unregister.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-finalizer-unregister-tests))
(in-package #:clamsara.quality.root-unregister.test)

(defvar *marker* nil)
(defvar *mode* nil)

(defun run-finalizer-unregister-tests ()
  (dolist (mode '(:nil :extra :error :throw))
    (let* ((world (make-quality-world :extent 512 :finalizer-capacity 2))
           (configuration (world-configuration world))
           (registry (world-registry world))
           (client (world-roots world))
           (token (clamsara::%registry-provider-token registry))
           (originals (list (clamsara::%registry-registrations registry)
                            (clamsara::%registry-referents registry)
                            (clamsara::%registry-locations registry)))
           (*mode* mode)
           (*marker* (make-condition 'simple-error :format-control "original registry unregister"))
           (generic #'unregister-root-provider)
           (method
             (eval `(defmethod unregister-root-provider :around
                        ((client (eql ',client)) (token (eql ',token)))
                      (declare (ignore client token))
                      (call-next-method)
                      (ecase *mode*
                        (:nil (values nil)) (:extra (values :complete nil :extra))
                        (:error (error *marker*))
                        (:throw (throw 'registry-exit (values :original 71 *marker*))))))))
      (assert (eq :unbound (unbind-mutator configuration (world-context world))))
      (unwind-protect
           (let ((outcome (multiple-value-list
                           (catch 'registry-exit
                             (handler-case (shutdown-configuration configuration)
                               (error (condition) condition))))))
             (if (eq mode :throw)
                 (assert (and (= 3 (length outcome)) (eq :original (first outcome))
                              (= 71 (second outcome)) (eq *marker* (third outcome))))
                 (progn
                   (assert (typep (first outcome) 'error))
                   (when (eq mode :error) (assert (eq *marker* (first outcome))))))
             (assert (eq token (clamsara::%registry-provider-token registry)))
             (assert (every #'eq originals
                            (list (clamsara::%registry-registrations registry)
                                  (clamsara::%registry-referents registry)
                                  (clamsara::%registry-locations registry))))
             (assert (not (eq :complete (clamsara::%configuration-state configuration)))))
        (when (eq generic (sb-mop:method-generic-function method)) (remove-method generic method)))
      ;; Same registry/configuration/token, new whole-GF acknowledgement.
      (multiple-value-bind (status reason) (shutdown-configuration configuration)
        (assert (and (eq status :complete) (null reason))))
      (assert (null (clamsara::%registry-provider-token registry)))
      (assert (null (clamsara::%registry-locations registry)))))
  (format t "~&FINALIZER-UNREGISTER malformed/ERROR/THROW retains exact registry; retry ACK PASS~%")
  t)
