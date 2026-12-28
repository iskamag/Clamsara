(defpackage #:clamsara.maclina
  (:use #:cl #:clamsara #:clamsara.threst-hosted #:clamsara.concurrency)
  (:export #:make-runtime #:make-client #:runtime #:lisp-domain
           #:scoped-lisp-domain #:make-scoped-lisp-domain #:domain-clients
           #:client-root-source #:make-client-root-source
           #:evaluate #:load-program #:collect-runtime
           #:runtime-family #:runtime-memory #:runtime-inputs #:runtime-execution
           #:allocation-count #:copy-count
           #:minor-count #:major-count #:release-results))
(in-package #:clamsara.maclina)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (and (find-symbol "MAP-EXECUTION-ROOTS" :maclina.vm-cross)
               (find-symbol "CALL-WITH-LITERAL-CONTEXT" :maclina.compile))
    (error "Maclina needs tools/patches/maclina-execution-roots.patch")))

(defgeneric copy-count (memory))
(defgeneric minor-count (family))
(defgeneric major-count (family))

(defclass runtime (clamsara.lisp-client:client maclina.vm-cross:client)
  ((family :initarg :family :reader runtime-family)
   (memory :initarg :memory :reader runtime-memory)
   (execution :accessor runtime-execution)
   (environment :initform (make-instance 'clostrum-basic:run-time-environment)
                :reader runtime-environment)
   (inputs :initform (vector nil nil) :reader runtime-inputs)
   (results :initform (make-array 16 :initial-element nil) :reader runtime-results)
   (cells :initform (make-array 4096 :initial-element nil) :reader runtime-cells)
   (cell-count :initform 0 :accessor runtime-cell-count)
   (bridge :accessor runtime-bridge)
   (actions :initarg :actions :reader runtime-actions)
   (allocations :initform 0 :reader allocation-count)
   (busy :initform nil :accessor runtime-busy)))

(defclass lisp-domain (hosted-domain) ((client :accessor domain-client)))

;;; Multi-actor scoped domain for G1 and Iso+G1 Maclina simulations.
(defclass scoped-lisp-domain (scoped-protection-domain)
  ((clients :initform nil :accessor domain-clients)))

(defun make-scoped-lisp-domain (&key (max-stops 16) (max-readers 64))
  (admit-protection-domain
   (make-instance 'scoped-lisp-domain
                  :epoch-words (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
                  :stop-lock (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                  :stop-owners (make-array max-stops :initial-element nil)
                  :stop-scopes (make-array max-stops :initial-element nil)
                  :stop-continues (make-array max-stops :initial-element nil)
                  :reader-actors (make-array max-readers :initial-element nil)
                  :reader-epochs (make-array max-readers :element-type '(unsigned-byte 64) :initial-element 0)
                  :reader-depths (make-array max-readers :element-type '(unsigned-byte 64) :initial-element 0))))

(defclass client-root-source ()
  ((client :initarg :client :reader root-source-client)))

(defun make-client-root-source (client)
  (make-instance 'client-root-source :client client))

(defclass root-bridge ()
  ((visitor :initform nil :accessor bridge-visitor)
   (source :initform nil :accessor bridge-source)
   (active :initform nil :accessor bridge-active)))
(defmethod load-reference ((bridge root-bridge) location)
  (unless (bridge-active bridge) (error "Root location is outside its visit"))
  (maclina.vm-cross:root-value (bridge-source bridge) location))
(defmethod store-reference ((bridge root-bridge) location value)
  (unless (bridge-active bridge) (error "Root location is outside its visit"))
  (setf (maclina.vm-cross:root-value (bridge-source bridge) location) value))
(defmethod maclina.vm-cross:visit-root ((bridge root-bridge) source location)
  ;; Only the current borrowed location is needed by the collector callback.
  (when (bridge-active bridge) (error "Root bridge is already borrowed"))
  (setf (bridge-source bridge) source (bridge-active bridge) t)
  (unwind-protect (visit-reference (bridge-visitor bridge) bridge location)
    (setf (bridge-source bridge) nil (bridge-active bridge) nil)))
(defun map-single-client-roots (client visitor)
  (let ((bridge (runtime-bridge client))
        (execution (runtime-execution client)))
    (setf (bridge-visitor bridge) visitor)
    (unwind-protect
         (maclina.vm-cross:call-with-execution
          execution
          (lambda ()
            (maclina.vm-cross:map-execution-roots execution bridge)))
      (setf (bridge-visitor bridge) nil))))
(defmethod map-root-references ((source client-root-source) visitor)
  (let* ((client (root-source-client source))
         (domain (collector-domain (runtime-family client))))
    (unless (eq domain (visitor-domain visitor))
      (error "Client root source domain does not match visitor domain"))
    (map-single-client-roots client visitor)))
(defmethod map-root-references ((domain scoped-lisp-domain) visitor)
  (unless (eq domain (visitor-domain visitor))
    (error "Scoped Lisp domain does not match visitor domain"))
  (dolist (client (domain-clients domain))
    (map-single-client-roots client visitor)))
(defmethod map-root-references :after ((domain lisp-domain) visitor)
  (map-single-client-roots (domain-client domain) visitor))

;;; Clostrum's public cell factories and access protocol own global storage.
;;; No environment hash tables or VM slots are inspected here.
(defstruct external-cell client cell operator-p)
(defun register-cell (client cell operator-p)
  (let ((count (runtime-cell-count client)))
    (when (= count (length (runtime-cells client))) (error "Global cell capacity exhausted"))
    (setf (aref (runtime-cells client) count)
          (make-external-cell :client client :cell cell :operator-p operator-p)
          (runtime-cell-count client) (1+ count)))
  cell)
(defmethod clostrum-basic:make-variable-cell :around ((client runtime) environment name)
  (declare (ignore environment name)) (register-cell client (call-next-method) nil))
(defmethod clostrum-basic:make-operator-cell :around ((client runtime) environment name)
  (declare (ignore environment name)) (register-cell client (call-next-method) t))
(defmethod maclina.vm-cross:root-value ((source external-cell) location)
  (declare (ignore location))
  (let ((client (external-cell-client source)) (cell (external-cell-cell source)))
    (if (external-cell-operator-p source)
        (clostrum-sys:operator-cell-value client cell)
        (clostrum-sys:variable-cell-value client cell))))
(defmethod (setf maclina.vm-cross:root-value) (value (source external-cell) location)
  (declare (ignore location))
  (let ((client (external-cell-client source)) (cell (external-cell-cell source)))
    (if (external-cell-operator-p source)
        (setf (clostrum-sys:operator-cell-value client cell) value)
        (setf (clostrum-sys:variable-cell-value client cell) value))))
(defmethod maclina.vm-cross:map-client-roots ((client runtime) visitor)
  (dotimes (index (runtime-cell-count client))
    (let* ((source (aref (runtime-cells client) index)) (cell (external-cell-cell source)))
      (when (if (external-cell-operator-p source)
                (clostrum-sys:operator-cell-boundp client cell)
                (clostrum-sys:variable-cell-boundp client cell))
        (maclina.vm-cross:visit-root visitor source nil))))
  (dotimes (index (length (runtime-inputs client)))
    (maclina.vm-cross:visit-root visitor (runtime-inputs client) index))
  (dotimes (index (length (runtime-results client)))
    (maclina.vm-cross:visit-root visitor (runtime-results client) index)))

(defmethod maclina.vm-cross:listify-rest-args ((client runtime) nfixed stack argsi nargs)
  (loop with tail = nil
        for index downfrom (1- (+ argsi nargs)) to (+ argsi nfixed)
        do (setf tail (clamsara.lisp-client:cons-value client (aref stack index) tail))
        finally (return tail)))

(defmethod clamsara.lisp-client:environment ((client runtime))
  (runtime-environment client))
(defmethod clamsara.lisp-client:evaluate-form ((client runtime) form)
  (evaluate client form))

(defun install-language (client)
  (clamsara.lisp-client:install-environment client)
  (multiple-value-bind (read write boundp makunbound)
      (maclina.vm-cross:make-variable-access-closures client (runtime-environment client))
    (setf (clostrum:fdefinition client (runtime-environment client) 'symbol-value) read
          (clostrum:fdefinition client (runtime-environment client) '(setf symbol-value)) write
          (clostrum:fdefinition client (runtime-environment client) 'boundp) boundp
          (clostrum:fdefinition client (runtime-environment client) 'makunbound) makunbound))
  (clamsara.lisp-client:install-cons-library client))

(defun make-client (family memory &key (class 'runtime) (stack-size 65536) initargs)
  "Bind a hosted execution client to supplied collector services.
The domain must be a LISP-DOMAIN or SCOPED-LISP-DOMAIN. CLASS can supply another
implementation of CLAMSARA.LISP-CLIENT's representation operations."
  (let* ((domain (collector-domain family))
         (client (apply #'make-instance class :family family :memory memory
                        :actions (coerce (allocation-refill-actions family) 'simple-vector)
                        initargs)))
    (unless (and (or (typep domain 'lisp-domain) (typep domain 'scoped-lisp-domain))
                 (eq memory (collector-model family)))
      (error "Execution domain/model do not match the supplied collector"))
    (cond
      ((typep domain 'lisp-domain)
       (when (slot-boundp domain 'client) (error "Domain already belongs to an execution"))
       (setf (domain-client domain) client))
      ((typep domain 'scoped-lisp-domain)
       (push client (domain-clients domain))))
    (validate-binding family)
    (setf (runtime-bridge client) (make-instance 'root-bridge)
          (runtime-execution client)
          (maclina.vm-cross:make-execution client :stack-size stack-size))
    (install-language client)
    client))

(defun release-results (client)
  (maclina.vm-cross:clear-execution-results (runtime-execution client))
  (fill (runtime-results client) nil)
  (values))
(defun evaluate (client form)
  "Compile and execute a source form in this hosted Maclina runtime.
Results stay rooted until the next EVALUATE or RELEASE-RESULTS. Execution is
serialized; guest heap fields admit no foreign captures."
  (when (runtime-busy client) (error "Reentrant Lisp execution"))
  (setf (runtime-busy client) t)
  (unwind-protect
       (maclina.vm-cross:call-with-execution
        (runtime-execution client)
        (lambda ()
          (release-results client)
          (let ((values (multiple-value-list
                         (clamsara.lisp-client:call-with-evaluation
                          client (lambda ()
                                   (maclina.compile:eval form (runtime-environment client) client))))))
            (dolist (value values) (clamsara.lisp-client:check-value client value))
            (when (> (length values) (length (runtime-results client)))
              (error "Result root capacity exhausted"))
            (replace (runtime-results client) values)
            (values-list values))))
    (setf (runtime-busy client) nil)))

(defun load-program (client path)
  (clamsara.lisp-client:load-source client path))
(defun collect-runtime (client &key (major t))
  (when (runtime-busy client) (error "Reentrant Lisp collection"))
  (let* ((family (runtime-family client))
         (domain (collector-domain family)))
    (maclina.vm-cross:call-with-execution
     (runtime-execution client)
     (lambda ()
       (if (typep domain 'hosted-domain)
           (collect-hosted family :major major)
           (progn
             (acquire-protection domain family)
             (unwind-protect
                  (if major (collect-major family domain) (collect family domain))
               (unless (eq (collector-phase family) :failed)
                 (release-protection domain family)))))))))
