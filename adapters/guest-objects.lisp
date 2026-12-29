(defpackage #:clamsara.maclina-guest
  (:use #:cl #:clamsara #:clamsara.threst-hosted #:clamsara.concurrency
        #:clamsara.families #:clamsara.publication
        #:clamsara.regions #:clamsara.g1 #:clamsara.iso #:clamsara.claimore
        #:clamsara.c4 #:clamsara.lxr)
  (:local-nicknames (#:gm #:clamsara.guest-memory)
                    (#:language #:clamsara.lisp-client)
                    (#:adapter #:clamsara.maclina)
                    (#:vm #:maclina.vm-cross)
                    (#:machine #:maclina.machine))
  (:export #:guest-runtime #:make-guest-runtime #:make-guest-collector-heap
           #:write-guest #:guest-kind
           #:guest-actor #:guest-nursery #:guest-inbox #:guest-mailbox
           #:iso-maclina-cluster #:make-iso-maclina-cluster #:cluster-mode
           #:cluster-family #:cluster-memory #:cluster-domain #:cluster-actors
           #:cluster-actor #:iso-send-value #:cluster-collect-actor #:cluster-collect-global
           #:make-record #:record-p #:record-tag #:record-length #:record-ref #:recv-inbox))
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
   (mailbox :initform (vector nil) :reader guest-mailbox)
   (roots :initform nil :accessor guest-roots)
   ;; Preallocated shadow root stack for 0-byte host-consing GC root protection.
   (root-stack :initform (make-array 4096 :initial-element nil) :reader guest-root-stack)
   (root-sp :initform 0 :accessor guest-root-sp)
   (constant-names :initform (vector nil nil) :reader constant-names)
   (constant-plists :initform (vector nil nil) :reader constant-plists)
   (gensym-counter :initform 0 :accessor guest-gensym-counter)
   (gentemp-counter :initform 0 :accessor guest-gentemp-counter)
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

(defmethod adapter:copy-count ((memory guest-memory)) (gm:copy-count memory))

(defun guest-mutator-context (client)
  (or (guest-actor client) (guest-nursery client)))

(defmethod vm:map-client-roots :after ((client guest-runtime) visitor)
  (let ((stack (guest-root-stack client))
        (sp (guest-root-sp client)))
    (dotimes (i sp) (vm:visit-root visitor stack i)))
  (dolist (roots (guest-roots client))
    (dotimes (i (length roots)) (vm:visit-root visitor roots i)))
  (vm:visit-root visitor (guest-inbox client) 0)
  (vm:visit-root visitor (guest-mailbox client) 0)
  (dotimes (i 2)
    (vm:visit-root visitor (constant-names client) i)
    (vm:visit-root visitor (constant-plists client) i))
  (loop for root across (package-roots client) do (vm:visit-root visitor root 0))
  ;; Interned symbols are already kept alive by package-roots; visiting their
  ;; cache slots lets every moving collector (including C4 off-heap forwarding)
  ;; relocate and recolor cached symbols cleanly without forwarding hooks.
  (loop for entry across (symbol-info client)
        when (and (symbol-package (svref entry 0)) (svref entry 1))
        do (vm:visit-root visitor entry 1)))

(defun hosted-idle-p (client)
  "True when the client's collector is not failed and its protection domain is idle."
  (let ((family (adapter:runtime-family client)))
    (and (not (eq (collector-phase family) :failed))
         (domain-idle-p (collector-domain family)))))

(defmacro with-shadow-root-frame ((client stack-var base-var count) &body body)
  "Reserve COUNT contiguous slots on CLIENT's preallocated shadow root stack with 0 B host consing."
  (let ((cvar (gensym "CLIENT"))
        (nvar (gensym "COUNT")))
    `(let* ((,cvar ,client)
            (,nvar ,count)
            (,stack-var (guest-root-stack ,cvar))
            (,base-var (guest-root-sp ,cvar)))
       (declare (type simple-vector ,stack-var) (type fixnum ,base-var ,nvar))
       (when (> (+ ,base-var ,nvar) (length ,stack-var))
         (error "Guest shadow root stack overflow"))
       (setf (guest-root-sp ,cvar) (+ ,base-var ,nvar))
       (unwind-protect (progn ,@body)
         (when (hosted-idle-p ,cvar)
           (fill ,stack-var nil :start ,base-var :end (+ ,base-var ,nvar))
           (setf (guest-root-sp ,cvar) ,base-var))))))

(defmacro with-guest-roots (client bindings &body body)
  "Zero-host-consing GC root frame on CLIENT's preallocated shadow root stack."
  (let ((svar (gensym "STACK"))
        (bvar (gensym "BASE"))
        (n (length bindings)))
    `(with-shadow-root-frame (,client ,svar ,bvar ,n)
       ,@(loop for (var init) in bindings for k from 0
               collect `(setf (svref ,svar (+ ,bvar ,k)) ,init))
       (symbol-macrolet
           ,(loop for (var nil) in bindings for k from 0
                  collect `(,var (svref ,svar (+ ,bvar ,k))))
         ,@body))))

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

(defun allocate (client kind bytes &optional shared)
  (let* ((bytes (round-object bytes))
         (family (adapter:runtime-family client))
         (owner (unless shared (guest-mutator-context client))))
    (multiple-value-bind (address present)
        (if shared
            (collector-reserve-shared family bytes)
            (collector-reserve family bytes owner))
      (unless present
        (multiple-value-setq (address present)
          (collector-refill family bytes (collector-domain family)
                            :owner owner :shared shared
                            :context-roots (guest-actor-root-source client))))
      (unless present (error "Guest arena exhausted"))
      (incf (slot-value client 'allocations))
      (gm:initialize-object (adapter:runtime-memory client) address kind bytes)
      (collector-format-reference family address))))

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
  (collector-publish-shared (adapter:runtime-family client) value (guest-mutator-context client)))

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
               (eql old (collector-format-reference (adapter:runtime-family client)
                                                    (gm:reference-offset old)))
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

(defmethod language:symbol-plist-value ((client guest-runtime) symbol)
  (cond ((null symbol) (svref (constant-plists client) 0))
        ((eq symbol t) (svref (constant-plists client) 1))
        (t (field client (check-kind client symbol gm:+symbol+) 40))))

(defmethod (setf language:symbol-plist-value) (value (client guest-runtime) symbol)
  (cond ((null symbol) (setf (svref (constant-plists client) 0) value))
        ((eq symbol t) (setf (svref (constant-plists client) 1) value))
        (t (setf (field client (check-kind client symbol gm:+symbol+) 40) value))))

(defmethod language:make-record-value ((client guest-runtime) tag length &optional initial)
  (make-guest-record client tag length initial))
(defmethod language:record-value-p ((client guest-runtime) object)
  (guest-record-p client object))
(defmethod language:record-tag-value ((client guest-runtime) record)
  (guest-record-tag client record))
(defmethod language:record-ref-value ((client guest-runtime) record index)
  (guest-record-ref client record index))
(defmethod (setf language:record-ref-value) (value (client guest-runtime) record index)
  (setf (guest-record-ref client record index) value))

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
