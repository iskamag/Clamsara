(defpackage #:clamsara.maclina-guest
  (:use #:cl #:clamsara #:clamsara.threst-hosted #:clamsara.concurrency
        #:clamsara.regions #:clamsara.g1 #:clamsara.iso #:clamsara.claimore)
  (:local-nicknames (#:gm #:clamsara.guest-memory)
                    (#:language #:clamsara.lisp-client)
                    (#:adapter #:clamsara.maclina)
                    (#:vm #:maclina.vm-cross)
                    (#:machine #:maclina.machine))
  (:export #:guest-runtime #:make-guest-runtime #:write-guest #:guest-kind
           #:guest-actor #:guest-nursery #:guest-inbox #:iso-maclina-cluster #:make-iso-maclina-cluster
           #:cluster-family #:cluster-memory #:cluster-domain #:cluster-actors
           #:cluster-actor #:iso-send-value #:cluster-collect-actor #:cluster-collect-global
           #:make-record #:record-p #:record-tag #:record-length #:record-ref #:recv-inbox
           #:guest-collector-reserve #:guest-collector-refill))
(in-package #:clamsara.maclina-guest)

(defclass guest-shared-tables ()
  ((symbols :initform (make-hash-table :test #'eq) :reader shared-source-symbols)
   (symbol-info :initform (make-array 64 :adjustable t :fill-pointer 0) :reader shared-symbol-info)
   (packages :initform (make-hash-table :test #'eq) :reader shared-source-packages)
   (package-roots :initform (make-array 64 :adjustable t :fill-pointer 0) :reader shared-package-roots)))

(defclass guest-runtime (adapter:runtime)
  ((actor :initarg :actor :initform nil :accessor guest-actor)
   (nursery :initarg :nursery :initform nil :accessor guest-nursery)
   (actor-root-source :initform nil :accessor guest-actor-root-source)
   (local-uninterned-refs :initform (make-hash-table :test #'eq) :reader local-uninterned-refs)
   (shared-tables :initarg :shared-tables :initform (make-instance 'guest-shared-tables)
                  :reader guest-shared-tables)
   (inbox :initform (vector nil) :reader guest-inbox)
   (roots :initform nil :accessor guest-roots)
   ;; Preallocated shadow root stack for 0-byte host-consing GC root protection.
   (root-stack :initform (make-array 4096 :initial-element nil) :reader guest-root-stack)
   (root-sp :initform 0 :accessor guest-root-sp)
   (constant-names :initform (vector nil nil) :reader constant-names)
   (programs :initform (make-array 64 :adjustable t :fill-pointer 0) :reader programs)
   (program-ids :initform (make-hash-table :test #'eq) :reader program-ids)
   (modules :initform (make-hash-table :test #'eq) :reader source-modules)
   (literal-context :initform nil :accessor literal-context)
   (targets :initform (make-array 65536 :initial-element nil) :reader control-targets)
   (target-generations :initform (make-array 65536 :initial-element 0) :reader target-generations)
   (target-cursor :initform 0 :accessor target-cursor)
   (target-serial :initform 0 :accessor target-serial)
   (allocations :initform 0 :reader adapter:allocation-count)))

(defun source-symbols (client) (shared-source-symbols (guest-shared-tables client)))
(defun symbol-info (client) (shared-symbol-info (guest-shared-tables client)))
(defun source-packages (client) (shared-source-packages (guest-shared-tables client)))
(defun package-roots (client) (shared-package-roots (guest-shared-tables client)))

(defclass guest-memory (gm:guest-memory)
  ((shared-tables :initarg :shared-tables :initform nil :accessor memory-shared-tables)))

(defun read-interned-symbol-entry (memory reference)
  "If REFERENCE is an interned guest symbol, return its shared-symbol-info entry."
  (when (= (gm:object-kind memory reference) gm:+symbol+)
    (let ((tables (memory-shared-tables memory)))
      (when tables
        (let* ((index (gm:word-at memory (+ (gm:reference-offset reference) 16)))
               (entry (aref (shared-symbol-info tables) index)))
          (when (symbol-package (aref entry 0))
            entry))))))

(defmethod install-forwarding :before ((memory guest-memory) reference destination)
  ;; Keep interned-symbol weak identity cache updated across moving collections.
  ;; Uninterned symbols stay strictly per-actor to prevent cross-actor leaks.
  (let ((entry (read-interned-symbol-entry memory reference)))
    (when entry
      (setf (aref entry 1) (reference-at memory destination)))))

(defmethod try-install-forwarding :around ((memory guest-memory) reference destination)
  ;; Hook TRY-INSTALL-FORWARDING directly as well so interned symbol caches stay
  ;; consistent even if TRY-INSTALL-FORWARDING does not delegate to INSTALL-FORWARDING.
  (let ((entry (read-interned-symbol-entry memory reference)))
    (multiple-value-bind (winner won) (call-next-method)
      (when (and won entry)
        (setf (aref entry 1) (reference-at memory winner)))
      (values winner won))))

(defmethod adapter:copy-count ((memory guest-memory)) (gm:copy-count memory))

(defmethod vm:map-client-roots :after ((client guest-runtime) visitor)
  (let ((stack (guest-root-stack client))
        (sp (guest-root-sp client)))
    (dotimes (i sp) (vm:visit-root visitor stack i)))
  (dolist (roots (guest-roots client))
    (dotimes (i (length roots)) (vm:visit-root visitor roots i)))
  (vm:visit-root visitor (guest-inbox client) 0)
  (dotimes (i 2) (vm:visit-root visitor (constant-names client) i))
  (loop for root across (package-roots client) do (vm:visit-root visitor root 0)))

(defun hosted-idle-p (client)
  "True when the client's collector is not failed and its protection domain has no active stop."
  (let* ((family (adapter:runtime-family client))
         (domain (collector-domain family)))
    (and (not (eq (collector-phase family) :failed))
         (cond
           ((typep domain 'hosted-domain) (eq (hosted-state domain) :idle))
           ((typep domain 'scoped-protection-domain)
            (and (null (domain-owner domain))
                 (zerop (domain-active-stop-count domain))))
           (t (null (domain-owner domain)))))))

(defmacro with-guest-roots (client bindings &body body)
  "Zero-host-consing GC root frame on CLIENT's preallocated shadow root stack.
BINDINGS is a list of (var init-form) pairs; each VAR is bound via SYMBOL-MACROLET
to its live root-stack slot so moving GCs update it transparently with 0 B host consing."
  (let ((cvar (gensym "CLIENT"))
        (svar (gensym "STACK"))
        (bvar (gensym "BASE"))
        (n (length bindings)))
    `(let* ((,cvar ,client)
            (,svar (guest-root-stack ,cvar))
            (,bvar (guest-root-sp ,cvar)))
       (declare (type simple-vector ,svar) (type fixnum ,bvar))
       (when (> (+ ,bvar ,n) (length ,svar))
         (error "Guest shadow root stack overflow"))
       (setf (guest-root-sp ,cvar) (+ ,bvar ,n))
       (unwind-protect
            (progn
              ,@(loop for (var init) in bindings for k from 0
                      collect `(setf (svref ,svar (+ ,bvar ,k)) ,init))
              (symbol-macrolet
                  ,(loop for (var nil) in bindings for k from 0
                         collect `(,var (svref ,svar (+ ,bvar ,k))))
                ,@body))
         (when (hosted-idle-p ,cvar)
           (fill ,svar nil :start ,bvar :end (+ ,bvar ,n))
           (setf (guest-root-sp ,cvar) ,bvar))))))

(defun call-with-roots (client roots thunk)
  (push roots (guest-roots client))
  (unwind-protect (funcall thunk roots)
    (when (hosted-idle-p client)
      (setf (guest-roots client) (delete roots (guest-roots client) :test #'eq :count 1)))))

(defun guest-kind (client object)
  (and (gm:guest-reference-p object)
       (gm:object-kind (adapter:runtime-memory client) object)))
(defun field (client object offset) (gm:field (adapter:runtime-memory client) object offset))
(defun (setf field) (value client object offset)
  (setf (gm:field (adapter:runtime-memory client) object offset) value))
(defun raw (client object offset)
  (gm:word-at (adapter:runtime-memory client) (+ (gm:reference-offset object) offset)))
(defun (setf raw) (value client object offset)
  (setf (gm:word-at (adapter:runtime-memory client) (+ (gm:reference-offset object) offset)) value))
(defun round-object (bytes) (* 16 (ceiling bytes 16)))

;;; Generic collector-mutator reserve/refill protocol (extensible for :c4, :lxr, etc.).
(defgeneric guest-collector-reserve (family client bytes shared)
  (:documentation "Attempt fast-path reservation of BYTES from FAMILY for CLIENT."))
(defgeneric guest-collector-refill (family client bytes shared)
  (:documentation "Run collector-specific refill/collection steps and reserve BYTES."))
(defgeneric guest-collector-can-allocate-p (family client bytes)
  (:documentation "True if FAMILY can admit a single object of rounded BYTES."))

(defmethod guest-collector-can-allocate-p (family client bytes)
  (declare (ignore client))
  (eq t (allocation-request-valid-p (mutator-allocator family) bytes)))

(defmethod guest-collector-can-allocate-p ((family g1-collector) client bytes)
  (declare (ignore client))
  (let ((space (g1-space family)))
    (<= bytes (* (region-space-count space) (region-space-size space)))))

(defmethod guest-collector-can-allocate-p ((family claimore-collector) client bytes)
  (declare (ignore client))
  (let ((space (claimore-space-of family)))
    (<= bytes (* (claimore-space-block-count space) (claimore-space-block-size space)))))

(defmacro with-family-protection ((family domain) &body body)
  `(progn
     (acquire-protection ,domain ,family)
     (unwind-protect (progn ,@body)
       (unless (eq (collector-phase ,family) :failed)
         (release-protection ,domain ,family)))))

(defmethod guest-collector-reserve (family client bytes shared)
  (declare (ignore client shared))
  (reserve (mutator-allocator family) bytes))

(defmethod guest-collector-refill (family client bytes shared)
  (declare (ignore client shared))
  (dolist (major '(nil t) (values nil nil))
    (collect-hosted family :major major)
    (multiple-value-bind (addr ok) (reserve (mutator-allocator family) bytes)
      (when ok (return (values addr t))))))

(defun pace-g1-marking (family domain)
  "Advance active G1 SATB marking incrementally, completing STW remark when drained."
  (when (eq (g1-marking-state family) :marking)
    (when (zerop (g1-mark-step family :budget 512))
      (with-family-protection (family domain)
        (g1-remark family domain))
      t)))

(defmethod guest-collector-reserve ((family g1-collector) client bytes shared)
  (declare (ignore client))
  (if shared
      (g1-reserve-old family bytes)
      (g1-reserve family bytes)))

(defmethod guest-collector-refill ((family g1-collector) client bytes shared)
  (declare (ignore client))
  (let ((domain (collector-domain family)))
    (pace-g1-marking family domain)
    (dolist (major '(nil t) (values nil nil))
      (with-family-protection (family domain)
        (if major (collect-major family domain) (collect family domain)))
      (multiple-value-bind (addr ok)
          (if shared (g1-reserve-old family bytes) (g1-reserve family bytes))
        (when ok (return (values addr t)))))))

(defmethod guest-collector-reserve ((family iso-g1-collector) client bytes shared)
  (let ((actor (guest-actor client)))
    (if (and actor (not shared))
        (iso-reserve family actor bytes)
        (call-next-method))))

(defmethod guest-collector-refill ((family iso-g1-collector) client bytes shared)
  (let ((actor (guest-actor client)))
    (unless (and actor (not shared))
      (return-from guest-collector-refill (call-next-method)))
    (let ((domain (collector-domain family)))
      (when (<= bytes (region-space-humongous-threshold (g1-space family)))
        (iso-collect-local family actor (guest-actor-root-source client))
        (multiple-value-bind (addr ok) (iso-reserve family actor bytes :allow-grow t)
          (when ok (return-from guest-collector-refill (values addr t)))))
      (when (pace-g1-marking family domain)
        (multiple-value-bind (addr ok) (iso-reserve family actor bytes :allow-grow t)
          (when ok (return-from guest-collector-refill (values addr t)))))
      (dolist (major '(nil t) (values nil nil))
        (with-family-protection (family domain)
          (if major (collect-major family domain) (collect family domain)))
        (multiple-value-bind (addr ok) (iso-reserve family actor bytes :allow-grow t)
          (when ok (return (values addr t))))))))

(defmethod guest-collector-reserve ((family claimore-collector) client bytes shared)
  (claimore-reserve family (if shared nil (guest-nursery client)) bytes))

(defmethod guest-collector-refill ((family claimore-collector) client bytes shared)
  (let* ((domain (collector-domain family))
         (target-nursery (if shared nil (guest-nursery client)))
         (space (claimore-space-of family))
         (low-free (max 2 (ash (claimore-space-block-count space) -2))))
    (when (and target-nursery (<= bytes (claimore-space-large-threshold space)))
      (claimore-collect-nursery family target-nursery (guest-actor-root-source client) :mode :auto)
      (multiple-value-bind (addr ok) (claimore-reserve family target-nursery bytes)
        (when ok (return-from guest-collector-refill (values addr t)))))
    (with-family-protection (family domain)
      (claimore-collect-mature family domain
                               :compact (<= (claimore-space-free-count space) low-free)))
    (multiple-value-bind (addr ok) (claimore-reserve family target-nursery bytes)
      (when ok (return-from guest-collector-refill (values addr t))))
    (dolist (major '(nil t) (values nil nil))
      (with-family-protection (family domain)
        (if major (collect-major family domain) (collect family domain)))
      (multiple-value-bind (addr ok) (claimore-reserve family target-nursery bytes :allow-grow major)
        (when ok (return (values addr t))))
      (when (and major target-nursery)
        (multiple-value-bind (addr ok) (claimore-reserve family nil bytes)
          (when ok (return (values addr t))))))))

(defun runtime-reserve-bytes (client bytes &optional shared)
  (guest-collector-reserve (adapter:runtime-family client) client bytes shared))

(defun runtime-refill-collect (client bytes &optional shared)
  (guest-collector-refill (adapter:runtime-family client) client bytes shared))

(defun allocate (client kind bytes &optional shared)
  (let ((bytes (round-object bytes)))
    (multiple-value-bind (address present) (runtime-reserve-bytes client bytes shared)
      (unless present
        (multiple-value-setq (address present) (runtime-refill-collect client bytes shared)))
      (unless present (error "Guest arena exhausted"))
      (incf (slot-value client 'allocations))
      (gm:initialize-object (adapter:runtime-memory client) address kind bytes))))

(defmethod language:check-value ((client guest-runtime) value)
  (unless (or (null value) (eq value t) (characterp value)
              (and (typep value 'fixnum) (typep value '(signed-byte 61)))
              (and (gm:guest-reference-p value)
                   (eq (gm:reference-memory value) (adapter:runtime-memory client))))
    (error "A host object escaped into guest execution: ~S" value))
  value)

(defun check-kind (client value kind)
  (unless (eql (guest-kind client value) kind) (error "Wrong guest object kind")) value)

;;; Managed guest conses
(defmethod language:cons-value ((client guest-runtime) car cdr)
  ;; Construction is serialized; reuse adapter inputs to avoid host consing.
  (let ((roots (adapter:runtime-inputs client)))
    (setf (aref roots 0) car (aref roots 1) cdr)
    (unwind-protect
         (let ((result (allocate client gm:+cons+ 32)))
           (setf (field client result 16) (aref roots 0)
                 (field client result 24) (aref roots 1))
           result)
      (when (hosted-idle-p client) (fill roots nil)))))
(defmethod language:cons-value-p ((client guest-runtime) value)
  (eql (guest-kind client value) gm:+cons+))
(defmethod language:car-value ((client guest-runtime) value)
  (if (null value) nil (field client (check-kind client value gm:+cons+) 16)))
(defmethod language:cdr-value ((client guest-runtime) value)
  (if (null value) nil (field client (check-kind client value gm:+cons+) 24)))
(defmethod (setf language:car-value) (value (client guest-runtime) pair)
  (setf (field client (check-kind client pair gm:+cons+) 16) value))
(defmethod (setf language:cdr-value) (value (client guest-runtime) pair)
  (setf (field client (check-kind client pair gm:+cons+) 24) value))

;;; Managed guest vectors
(defun make-vector (client length &optional initial)
  (check-type length (integer 0))
  (with-guest-roots client ((init initial))
    (let ((array (allocate client gm:+vector+ (+ 24 (* length 8)))))
      (setf (raw client array 16) length)
      (dotimes (i length array) (setf (field client array (+ 24 (* 8 i))) init)))))
(defun vector-length (client array) (raw client (check-kind client array gm:+vector+) 16))
(defun vector-ref (client array index)
  (let ((len (vector-length client array)))
    (unless (and (typep index '(integer 0)) (< index len))
      (error "Guest vector index out of bounds"))
    (field client array (+ 24 (* 8 index)))))
(defun (setf vector-ref) (value client array index)
  (let ((len (vector-length client array)))
    (unless (and (typep index '(integer 0)) (< index len))
      (error "Guest vector index out of bounds"))
    (setf (field client array (+ 24 (* 8 index))) value)))

;;; Managed guest strings
(defun import-string (client string &optional shared)
  (let* ((length (length string)) (value (allocate client gm:+string+ (+ 24 (* 4 length)) shared)))
    (setf (raw client value 16) length)
    (dotimes (i length value)
      (let* ((offset (+ 24 (* 8 (floor i 2)))) (bits (byte 32 (* 32 (mod i 2)))))
        (setf (raw client value offset) (dpb (char-code (char string i)) bits (raw client value offset)))))))
(defun string-length (client string) (raw client (check-kind client string gm:+string+) 16))
(defun string-ref (client string index)
  (let ((len (string-length client string)))
    (unless (< -1 index len) (error "Guest string index out of bounds"))
    (code-char (ldb (byte 32 (* 32 (mod index 2))) (raw client string (+ 24 (* 8 (floor index 2))))))))
(defun (setf string-ref) (value client string index)
  (check-type value character)
  (let ((len (string-length client string)))
    (unless (< -1 index len) (error "Guest string index out of bounds"))
    (let ((offset (+ 24 (* 8 (floor index 2)))))
      (setf (raw client string offset) (dpb (char-code value) (byte 32 (* 32 (mod index 2)))
                                          (raw client string offset)))))
  value)
(defmethod language:string-value-p ((client guest-runtime) object)
  (eql (guest-kind client object) gm:+string+))
(defmethod language:sequence-length ((client guest-runtime) object)
  (case (guest-kind client object)
    (#.gm:+string+ (string-length client object))
    (#.gm:+vector+ (vector-length client object))
    (otherwise (error "Not a supported sequence"))))
(defmethod language:character-at ((client guest-runtime) string index) (string-ref client string index))

;;; Managed guest packages, symbols, records, and functions
(defun maybe-publish-shared (client value)
  (let ((family (adapter:runtime-family client)))
    (when (typep family 'iso-g1-collector)
      (iso-publish-value family value (guest-actor client))))
  value)

(defun import-package (client package)
  (when package
    (let ((cell (gethash package (source-packages client))))
      (unless cell
        ;; Allocate name and package BEFORE registering in SOURCE-PACKAGES so OOM
        ;; can never leave a poisoned #(NIL) entry behind.
        (with-guest-roots client ((name (import-string client (package-name package) t))
                                  (pkg nil))
          (setf pkg (allocate client gm:+package+ 32 t)
                (field client pkg 16) name)
          (maybe-publish-shared client pkg)
          (setf cell (vector pkg)
                (gethash package (source-packages client)) cell)
          (vector-push-extend cell (package-roots client))))
      (aref cell 0))))

(defun current-object-p (client object)
  (let ((memory (adapter:runtime-memory client)))
    (when (and (gm:guest-reference-p object) (eq (gm:reference-memory object) memory))
      (multiple-value-bind (address pointer) (reference-address memory object)
        (when pointer
          (collector-contains-start-p (adapter:runtime-family client) address))))))

(defun import-symbol (client symbol)
  (when (or (null symbol) (eq symbol t)) (return-from import-symbol symbol))
  (let* ((interned-p (not (null (symbol-package symbol))))
         (index (or (gethash symbol (source-symbols client))
                    (setf (gethash symbol (source-symbols client))
                          (vector-push-extend (vector symbol nil) (symbol-info client)))))
         (entry (aref (symbol-info client) index))
         (old (if interned-p
                  (aref entry 1)
                  (gethash symbol (local-uninterned-refs client)))))
    (when (and old (current-object-p client old)
               (eql (guest-kind client old) gm:+symbol+) (= index (raw client old 16)))
      (return-from import-symbol old))
    (with-guest-roots client ((pkg nil) (sname nil) (sym nil))
      (setf pkg (import-package client (symbol-package symbol))
            sname (import-string client (symbol-name symbol) interned-p)
            sym (allocate client gm:+symbol+ 48 interned-p))
      (setf (raw client sym 16) index
            (field client sym 24) sname
            (field client sym 32) pkg)
      (if interned-p
          (setf (aref entry 1) sym)
          (setf (gethash symbol (local-uninterned-refs client)) sym))
      (when pkg
        (let ((link (allocate client gm:+cons+ 32 t)))
          (setf (field client link 16) sym
                (field client link 24) (field client pkg 24)
                (field client pkg 24) link)
          (maybe-publish-shared client sym)))
      sym)))

(defun source-symbol (client symbol)
  (if (or (null symbol) (eq symbol t)) symbol
      (aref (aref (symbol-info client) (raw client (check-kind client symbol gm:+symbol+) 16)) 0)))

;;; Managed guest records: +16 = exact slot length (raw u64), +24 = tag, +32.. = slots.
(defun make-guest-record (client tag length &optional initial)
  (check-type length (integer 0))
  (with-guest-roots client ((rtag tag) (init initial))
    (let ((rec (allocate client gm:+record+ (+ 32 (* length 8)))))
      (setf (raw client rec 16) length
            (field client rec 24) rtag)
      (dotimes (i length rec)
        (setf (field client rec (+ 32 (* i 8))) init)))))

(defun guest-record-p (client value) (eql (guest-kind client value) gm:+record+))
(defun guest-record-tag (client rec) (field client (check-kind client rec gm:+record+) 24))
(defun guest-record-length (client rec) (raw client (check-kind client rec gm:+record+) 16))
(defun guest-record-ref (client rec index)
  (let ((len (guest-record-length client rec)))
    (unless (and (typep index '(integer 0)) (< index len))
      (error "Guest record slot index out of bounds"))
    (field client rec (+ 32 (* index 8)))))
(defun (setf guest-record-ref) (value client rec index)
  (let ((len (guest-record-length client rec)))
    (unless (and (typep index '(integer 0)) (< index len))
      (error "Guest record slot index out of bounds"))
    (setf (field client rec (+ 32 (* index 8))) value)))

;;; Managed guest function records
(defun program-id (client code kind)
  (or (gethash code (program-ids client))
      (setf (gethash code (program-ids client))
            (vector-push-extend (vector kind code) (programs client)))))

(defun function-record (client id module environment &optional name)
  (with-guest-roots client ((mod module) (env environment) (nm name))
    (let ((function (allocate client gm:+function+ 48)))
      (setf (raw client function 16) id
            (field client function 24) mod
            (field client function 32) env
            (field client function 40) nm)
      function)))

(defun function-program (client function)
  (aref (programs client) (raw client (check-kind client function gm:+function+) 16)))
