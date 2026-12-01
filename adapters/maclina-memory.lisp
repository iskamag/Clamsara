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

;;; A hosted Lisp-value representation. Symbols, numbers and code remain host
;;; values; guest cons payload lives only in this client's arena. Cold handles
;;; distinguish references from arbitrary Lisp integers without changing VM
;;; arithmetic. Handles are immutable and canonical per physical pair slot.
;;; Their host storage is additional to the reported managed arena capacity.
(defstruct (pair-reference (:constructor %pair-reference (memory address)))
  (memory nil :read-only t) (address 0 :type fixnum :read-only t))
(defclass lisp-memory (remembering-model)
  ((words :initarg :words :reader memory-words)
   (references :initarg :references :reader memory-references)
   (copies :initform 0 :reader copy-count)))
(defvar +forwarded-pair+ (make-symbol "FORWARDED-PAIR"))
(defvar +free-pair+ (make-symbol "FREE-PAIR"))

;;; Address arithmetic is shift/mask, never generic rational division.
(declaim (inline word-index reference-index))
(defun word-index (address)
  (declare (type fixnum address)) (ash address -3))
(defun reference-index (address)
  (declare (type fixnum address)) (ash address -4))

(defun make-lisp-memory (domain bytes)
  (unless (and (typep bytes '(integer 16)) (zerop (mod bytes 16)))
    (error "Lisp arena size must be a positive multiple of 16"))
  (let ((memory (make-instance 'lisp-memory :domain domain
                   :words (make-array (word-index bytes) :initial-element nil)
                   :references (make-array (reference-index bytes)))))
    (dotimes (index (reference-index bytes) memory)
      (setf (aref (memory-references memory) index)
            (%pair-reference memory (ash index 4))))))

(defmethod allocation-quantum ((memory lisp-memory)) 16)
(defmethod model-covers-extent-p ((memory lisp-memory) base limit)
  (<= 0 base limit (* 8 (length (memory-words memory)))))
(defmethod reference-address ((memory lisp-memory) value)
  (cond ((not (pair-reference-p value)) (values nil nil))
        ((eq (pair-reference-memory value) memory)
         (values (pair-reference-address value) t))
        (t (error "Reference belongs to another Lisp arena"))))
(defmethod reference-at ((memory lisp-memory) address)
  (aref (memory-references memory) (reference-index address)))
(defmethod rebuild-reference ((memory lisp-memory) original address)
  (declare (ignore original)) (reference-at memory address))
(defmethod object-span ((memory lisp-memory) reference)
  (declare (ignore reference)) 16)
(defmethod load-reference ((memory lisp-memory) location)
  (aref (memory-words memory) location))
(defmethod store-reference ((memory lisp-memory) location value)
  (setf (aref (memory-words memory) location) value))
(defmethod reference-location-address ((memory lisp-memory) location) (* location 8))
(defmethod map-object-references ((memory lisp-memory) reference visitor)
  (let ((index (word-index (pair-reference-address reference))))
    (visit-reference visitor memory index)
    (visit-reference visitor memory (1+ index))))
(defmethod copy-object ((memory lisp-memory) reference destination)
  (let ((source (word-index (pair-reference-address reference)))
        (target (word-index destination)))
    (store-reference memory target (load-reference memory source))
    (store-reference memory (1+ target) (load-reference memory (1+ source))))
  (incf (slot-value memory 'copies)))
(defmethod install-forwarding ((memory lisp-memory) reference destination)
  (let ((index (word-index (pair-reference-address reference))))
    (store-reference memory index +forwarded-pair+)
    (store-reference memory (1+ index) destination)))
(defmethod forwarded-address ((memory lisp-memory) reference)
  (let ((index (word-index (pair-reference-address reference))))
    (if (eq (load-reference memory index) +forwarded-pair+)
        (values (load-reference memory (1+ index)) t)
        (values nil nil))))
(defmethod free-cell-minimum-span ((memory lisp-memory)) 16)
(defmethod initialize-free-cell ((memory lisp-memory) address next)
  (let ((index (word-index address)))
    (store-reference memory index +free-pair+)
    (store-reference memory (1+ index) next)))
(defmethod free-cell-p ((memory lisp-memory) address)
  (eq (load-reference memory (word-index address)) +free-pair+))
(defmethod free-cell-next ((memory lisp-memory) address)
  (load-reference memory (1+ (word-index address))))
(defmethod retire-region ((memory lisp-memory) base limit)
  ;; Retired host words must not retain code/closures outside the guest heap.
  (fill (memory-words memory) nil :start (word-index base) :end (word-index limit)))

(defun pair-location (memory reference field)
  (unless (and (pair-reference-p reference) (eq memory (pair-reference-memory reference)))
    (error 'type-error :datum reference :expected-type 'pair-reference))
  (+ (word-index (pair-reference-address reference)) field))
(defun pair-field (memory reference field)
  (if (null reference) nil (load-reference memory (pair-location memory reference field))))
(defun (setf pair-field) (value memory reference field)
  (mutator-store-reference memory (pair-location memory reference field) value))
