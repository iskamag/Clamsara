;;;; Retained administrative runtime/provider identities after actual close.
(defpackage #:clamsara.workload.provider-retirement.test
  (:use #:cl #:clamsara)
  (:export #:run-provider-retirement-reachability #:run-provider-retirement-tests))
(in-package #:clamsara.workload.provider-retirement.test)

(defstruct owner runtime provider configuration roles weak raw-alias tokens marker outcome)
(defvar *kept* nil)

(defun make-runtime ()
  (make-workload-runtime :extent 16384 :max-object-bytes 8192 :root-capacity 512))

(defun provider-objects (provider)
  (let* ((vm (clamsara::workload-provider-vm provider))
         (control (clamsara::workload-provider-control-walk provider))
         (census (clamsara::workload-provider-census-walk provider)))
    (list vm (maclina.vm-cross::vm-stack vm)
          (clamsara::workload-provider-environment provider)
          (clamsara::workload-provider-client provider)
          (clamsara::workload-provider-locations provider)
          (clamsara::workload-provider-functions provider)
          (clamsara::workload-provider-saved-values provider)
          (clamsara::workload-provider-native-cells provider)
          (clamsara::workload-root-walk-queue control)
          (clamsara::workload-root-walk-seen control)
          (clamsara::workload-root-walk-queue census)
          (clamsara::workload-root-walk-seen census))))

(defun produce-closed-owner (&optional raw-alias-p)
  (let* ((runtime (make-runtime))
         (provider (clamsara::workload-runtime-root-provider runtime))
         (configuration (workload-runtime-configuration runtime))
         (objects (provider-objects provider))
         (owner (make-owner :runtime runtime :provider provider
                           :configuration configuration
                           :roles '(vm vm-stack native-environment client locations
                                    functions saved-values native-cells
                                    control-queue control-seen census-queue census-seen)
                           :weak (mapcar #'sb-ext:make-weak-pointer objects)
                           :tokens (coerce (clamsara::workload-provider-locations provider) 'list)
                           :raw-alias (when raw-alias-p (second objects)))))
    (when raw-alias-p (setf (aref (owner-raw-alias owner) 65535) 907))
    (assert (= 42 (workload-eval (workload-runtime-environment runtime) '(+ 19 23))))
    (workload-eval (workload-runtime-environment runtime) nil)
    (close-workload-runtime runtime)
    (assert (null (workload-runtime-configuration runtime)))
    (assert (eq :complete (clamsara::%configuration-state configuration)))
    (assert (eq provider (clamsara::workload-runtime-root-provider runtime)))
    owner))

(defun produced (function)
  ;; JOIN expires this producer's ordinary lexical ownership. It does not
  ;; assert a native stack census or alter failed owners/stack roots.
  (sb-thread:join-thread (sb-thread:make-thread function)))

(defun live-roles (owner)
  (loop for role in (owner-roles owner) for weak in (owner-weak owner)
        when (nth-value 1 (sb-ext:weak-pointer-value weak)) collect role))

(defun run-provider-retirement-reachability (&optional (expected :expired))
  (let ((owner (produced #'produce-closed-owner)))
    (push owner *kept*)
    ;; Isolated reachability observation only. No SCRUB, root deletion, heap
    ;; flags, pressure/default gate or collection in the production close path.
    (sb-ext:gc :full t)
    (let ((live (live-roles owner)))
      (format t "~&PROVIDER-RETIREMENT retained CLOSED runtime/provider; live roles=~S~%" live)
      (assert (eq (owner-provider owner)
                  (clamsara::workload-runtime-root-provider (owner-runtime owner))))
      (ecase expected
        (:expired
         (assert (null live) () "Closed provider retains actual backing: ~S" live)
         (dolist (token (owner-tokens owner))
           (assert (eq :inactive (clamsara::workload-location-source-kind token)))
           (assert (null (clamsara::workload-location-source token)))
           (assert (null (clamsara::workload-location-value token))))
         (dolist (operation (list (lambda () (clamsara::workload-provider-location (owner-provider owner) 0))
                                 (lambda () (clamsara::workload-provider-temporary-locations (owner-provider owner)))
                                 (lambda () (map-provider-roots (owner-provider owner)
                                              (lambda (location) (declare (ignore location)) (error "Expired mapper visited"))))))
           (assert (handler-case (progn (funcall operation) nil)
                     (clamsara::workload-error (condition)
                       (eq :retired-root-provider (clamsara::workload-error-reason condition)))))))
        (:retained (assert (equal live (owner-roles owner))))))
    t))

(defun raw-alias-history ()
  (let ((owner (produced (lambda () (produce-closed-owner t)))))
    (push owner *kept*)
    (sb-ext:gc :full t)
    (assert (eq (owner-raw-alias owner) (sb-ext:weak-pointer-value (second (owner-weak owner)))))
    (assert (= 65536 (length (owner-raw-alias owner))))
    (assert (= 907 (aref (owner-raw-alias owner) 65535)))
    (assert (not (null (member 'vm-stack (live-roles owner)))))
    (format t "~&PROVIDER-RETIREMENT actual raw stack alias remains valid~%")
    t))

(defvar *hook-owner* nil)
(defvar *hook-mode* nil)
(defvar *independent* nil)
(defvar *hook-seen* nil)

(defun hook ()
  (setf *hook-seen* t)
  (ecase *hook-mode*
    (:error (error (owner-marker *hook-owner*)))
    (:throw (throw 'provider-exit (values :original 71 (owner-marker *hook-owner*))))
    (:reenter
     (assert (handler-case (progn (close-workload-runtime (owner-runtime *hook-owner*)) nil)
               (clamsara::workload-error (condition)
                 (eq :workload-close-busy (clamsara::workload-error-reason condition)))))
     (when *independent*
       (close-workload-runtime *independent*)
       (assert (null (workload-runtime-configuration *independent*)))))))

(defun with-hook-method (name qualifier target tail function &optional result-count second-target)
  (let* ((generic (fdefinition name))
         (specializers (cons (sb-mop:intern-eql-specializer target)
                             (mapcar (lambda (x) (declare (ignore x))
                                       (if second-target (sb-mop:intern-eql-specializer second-target)
                                           (find-class 't))) tail))))
    (assert (null (find-method generic (list qualifier) specializers nil)))
    (let ((method
            (eval `(defmethod ,name ,qualifier
                       ((object (eql ',target))
                        ,@(if second-target
                              (list `(,(first tail) (eql ',second-target))) tail))
                     (declare (ignore object ,@tail))
                     ,@(when (eq qualifier :around) '((call-next-method)))
                     ,(if result-count
                          (ecase result-count
                            (0 '(values)) (1 '(values :complete)) (3 '(values :complete nil :extra)))
                          '(hook))))))
      (unwind-protect (funcall function)
        (when (eq generic (sb-mop:method-generic-function method))
          (remove-method generic method))))))

(defun watch-runtime (runtime)
  (let* ((provider (clamsara::workload-runtime-root-provider runtime))
         (objects (provider-objects provider)))
    (make-owner :runtime runtime :provider provider
                :configuration (workload-runtime-configuration runtime)
                :roles '(vm vm-stack native-environment client locations functions
                         saved-values native-cells control-queue control-seen census-queue census-seen)
                :weak (mapcar #'sb-ext:make-weak-pointer objects)
                :tokens (coerce (clamsara::workload-provider-locations provider) 'list)
                :marker (make-condition 'simple-error :format-control "original close qualifier"))))

(defun capture-close (owner)
  (setf (owner-outcome owner)
        (multiple-value-list
         (catch 'provider-exit
           (handler-case (progn (close-workload-runtime (owner-runtime owner)) :returned)
             (error (condition) condition))))))

(defun installation-generic (installation)
  ;; Observe one exact native generic/method receipt really installed by the
  ;; source installer, not an invented release GF (that public entry is DEFUN).
  (or (loop for binding in (extrinsicl::installation-bindings installation)
            when (plusp (length (extrinsicl::installation-binding-methods binding)))
              return (extrinsicl::installation-binding-generic binding))
      (error "Installed owner has no actual method receipt")))

(defun qualified-owner (kind qualifier mode &optional result-count)
  (let* ((runtime (make-runtime)) (owner (watch-runtime runtime))
         (environment (workload-runtime-environment runtime))
         (*hook-owner* owner) (*hook-mode* mode) (*hook-seen* nil))
    (assert (= 42 (workload-eval environment '(+ 19 23))))
    (let ((name (ecase kind
                  (:provider 'clamsara::retire-workload-root-provider)
                  (:installation 'remove-method)
                  (:unregister 'unregister-root-provider)))
          (target (ecase kind
                    (:provider (owner-provider owner))
                    (:installation (installation-generic (clamsara::workload-extrinsicl-installation environment)))
                    (:unregister (clamsara::workload-runtime-roots runtime))))
          (tail (ecase kind (:installation '(method)) (:provider '(runtime)) (:unregister '(token)))))
      (with-hook-method name qualifier target tail
        (lambda () (capture-close owner)) result-count
        (when (eq kind :unregister) (clamsara::workload-runtime-root-token runtime))))
    (unless result-count
      (assert *hook-seen*)
      (ecase mode
        (:error (assert (eq (owner-marker owner) (first (owner-outcome owner)))))
        (:throw (assert (equal (list :original 71 (owner-marker owner)) (owner-outcome owner))))))
    (assert (eq :complete (clamsara::%configuration-state (owner-configuration owner))))
    (assert (eq (owner-configuration owner) (workload-runtime-configuration runtime)))
    (assert (not (clamsara::provider-retirement-active-p
                  (clamsara::workload-provider-retirement (owner-provider owner)))))
    owner))

(defun qualified-history (kind qualifier mode &optional result-count)
  (let ((owner (produced (lambda () (qualified-owner kind qualifier mode result-count)))))
    (push owner *kept*)
    (sb-ext:gc :full t)
    (assert (equal (owner-roles owner) (live-roles owner)))
    (when (or (member kind '(:installation :unregister))
              (and (eq kind :provider) (eq qualifier :before)))
      ;; Every destructive full invocation keeps custody after ACTIVE unwinds,
      ;; including installation/unregister exits before provider retirement.
      ;; Replacement between retries is a real cold bind, not a fabricated VM.
      (produced
       (lambda ()
         (let* ((other (make-runtime))
                (provider (clamsara::workload-runtime-root-provider other))
                (services (provider-objects provider)))
           (dolist (operation
                    (list (lambda () (clamsara::workload-provider-bind-vm (owner-provider owner) (first services)))
                          (lambda () (clamsara::workload-provider-bind-maclina
                                       (owner-provider owner) (fourth services) (third services)))))
             (assert (handler-case (progn (funcall operation) nil)
                       (clamsara::workload-error (condition)
                         (eq :workload-close-pending (clamsara::workload-error-reason condition))))))
           (assert (every #'eq services (provider-objects provider)))
           (close-workload-runtime other))))
      (assert (equal (owner-roles owner) (live-roles owner))))
    (if (eq kind :installation)
        ;; REMOVE-METHOD's unknown full invocation remains unresolved here.
        ;; No inactive method is used to manufacture an installation ACK.
        (progn
          (assert (clamsara::workload-runtime-root-token (owner-runtime owner)))
          (assert (handler-case (progn (close-workload-runtime (owner-runtime owner)) nil)
                    (error () t)))
          (assert (clamsara::workload-provider-vm (owner-provider owner))))
        (progn
          (produced (lambda () (close-workload-runtime (owner-runtime owner))))
          (sb-ext:gc :full t)
          (assert (null (live-roles owner)))
          (assert (null (workload-runtime-configuration (owner-runtime owner))))))
    (format t "~&PROVIDER-RETIREMENT ~S/~S/~S/~S original ownership retained; ~A~%"
            kind qualifier mode result-count (if (eq kind :installation) :unresolved :retry-ack))
    t))

(defun reentry-history (kind)
  (produced
   (lambda ()
     (let* ((runtime (make-runtime)) (owner (watch-runtime runtime))
            (*hook-owner* owner) (*hook-mode* :reenter) (*hook-seen* nil)
            (*independent* (make-runtime))
            (environment (workload-runtime-environment runtime)))
       (with-hook-method
         (ecase kind (:provider 'clamsara::retire-workload-root-provider)
                 (:installation 'remove-method) (:unregister 'unregister-root-provider))
         :after
         (ecase kind (:provider (owner-provider owner))
                 (:installation (installation-generic (clamsara::workload-extrinsicl-installation environment)))
                 (:unregister (clamsara::workload-runtime-roots runtime)))
         (ecase kind (:provider '(runtime)) (:installation '(method)) (:unregister '(token)))
         (lambda () (close-workload-runtime runtime)) nil
         (when (eq kind :unregister) (clamsara::workload-runtime-root-token runtime)))
       (assert *hook-seen*)
       (assert (null (workload-runtime-configuration runtime)))
       (push owner *kept*))))
  (format t "~&PROVIDER-RETIREMENT ~S reentry refused; independent owner close acknowledged~%" kind)
  t)

(defun held-installation-history ()
  (let* ((runtime (make-runtime)) (environment (workload-runtime-environment runtime))
         (provider (clamsara::workload-runtime-root-provider runtime))
         (objects (provider-objects provider))
         (loan (extrinsicl:retain-cl-installation (clamsara::workload-extrinsicl-installation environment))))
    (assert (handler-case (progn (close-workload-runtime runtime) nil)
              (clamsara::workload-error (condition)
                (eq :installed-function-consumers (clamsara::workload-error-reason condition)))))
    (assert (every #'eq objects (provider-objects provider)))
    (assert (eq :released (extrinsicl:release-cl-installation-loan loan)))
    (close-workload-runtime runtime)
    (assert (null (workload-runtime-configuration runtime)))
    (format t "~&PROVIDER-RETIREMENT held installation preserves actual provider storage~%")
    t))

(defun rebind-history ()
  (produced
   (lambda ()
     (let* ((runtime (make-runtime)) (owner (watch-runtime runtime))
            (other (make-runtime)) (other-provider (clamsara::workload-runtime-root-provider other))
            (originals (provider-objects (owner-provider owner)))
            (new-services (provider-objects other-provider))
            (*hook-owner* owner) (*hook-mode* :reenter) (*hook-seen* nil))
       (let* ((generic #'clamsara::retire-workload-root-provider)
              (provider (owner-provider owner))
              (method
                (eval `(defmethod clamsara::retire-workload-root-provider :before
                           ((provider (eql ',provider)) runtime)
                         (declare (ignore runtime))
                         (dolist (operation
                                  (list (lambda () (clamsara::workload-provider-bind-vm provider ',(first new-services)))
                                        (lambda () (clamsara::workload-provider-bind-maclina
                                                     provider ',(fourth new-services) ',(third new-services)))))
                           (assert (handler-case (progn (funcall operation) nil)
                                     (clamsara::workload-error (condition)
                                       (eq :workload-close-busy (clamsara::workload-error-reason condition))))))))))
         (unwind-protect (close-workload-runtime runtime)
           (when (eq generic (sb-mop:method-generic-function method)) (remove-method generic method))))
       ;; Old/new aliases are actual native objects. Provider retirement never
       ;; edits their payload or steals the other runtime's service binding.
       (assert (every #'eq new-services (provider-objects other-provider)))
       (assert (eq (second originals) (maclina.vm-cross::vm-stack (first originals))))
       (assert (eq (fourth originals) (maclina.vm-cross::vm-client (first originals))))
       (assert (= 43 (workload-eval (workload-runtime-environment other) '(+ 20 23))))
       (close-workload-runtime other)
       (setf (owner-raw-alias owner) (list (first originals) (first new-services)))
       (push owner *kept*))))
  (format t "~&PROVIDER-RETIREMENT qualified rebinding refused; real old/new raw services preserved~%")
  t)

(defun run-provider-retirement-tests ()
  (run-provider-retirement-reachability)
  (raw-alias-history)
  (held-installation-history)
  (dolist (qualifier '(:before :after :around))
    (dolist (mode '(:error :throw)) (qualified-history :provider qualifier mode)))
  (dolist (count '(0 1 3)) (qualified-history :provider :around :error count))
  (dolist (mode '(:error :throw))
    (qualified-history :installation :after mode)
    (dolist (qualifier '(:before :after :around))
      (qualified-history :unregister qualifier mode)))
  ;; The primary may already be retired; extra normal return values still
  ;; retain the exact token/backing until a later whole zero-value ACK.
  (dolist (count '(1 3)) (qualified-history :unregister :around :error count))
  (dolist (kind '(:provider :installation :unregister)) (reentry-history kind))
  (rebind-history)
  (format t "~&PROVIDER-RETIREMENT 26 actual retained-identity/alias/qualifier/reentry histories PASS~%")
  t)
