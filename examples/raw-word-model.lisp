;;;; Pure 64-bit tagged-word object model over CLAMSARA.MEMORY-PROTOCOL:MEMORY-SPACE.
;;;; Every managed reference is an unboxed (unsigned-byte 64) word — zero host
;;;; wrapper structs, zero Lisp-vector heap, works on flat or 57-bit paged VM spaces.
(defpackage #:clamsara.raw-word-model
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.concurrency)
  (:export
   #:raw-word-model #:make-raw-word-model #:raw-model-space
   #:raw-model-base #:raw-model-limit
   #:+raw-nil+ #:+raw-t+ #:+raw-forwarded+ #:+raw-free+
   #:encode-raw-fixnum #:decode-raw-fixnum #:raw-pointer-p #:tag-raw-pointer
   #:format-raw-object #:allocate-raw-object
   #:raw-ref-slot #:raw-payload-word #:raw-ref-count
   #:raw-model-copies #:raw-model-scans))
(in-package #:clamsara.raw-word-model)

(defconstant +raw-nil+ #x2)
(defconstant +raw-t+ #x6)
(defconstant +raw-forwarded+ #xffffffffffffffff)
(defconstant +raw-free+ #xfffffffffffffffe)
(defconstant +raw-addr-mask+ #xfffffffffffffff8)

(defun encode-raw-fixnum (n)
  (declare (type (signed-byte 61) n))
  (ldb (byte 64 0) (ash n 3)))

(defun decode-raw-fixnum (word)
  (declare (type (unsigned-byte 64) word))
  (unless (zerop (logand word 7))
    (error "Not a tagged raw fixnum word: #x~X" word))
  (ash (if (logbitp 63 word) (- word (ash 1 64)) word) -3))

(defun raw-pointer-p (word)
  (and (typep word '(unsigned-byte 64)) (logbitp 0 word)))

(defun tag-raw-pointer (address &optional (flavor 1))
  (declare (type (unsigned-byte 64) address))
  (unless (and (zerop (logand address 7)) (member flavor '(1 3 5 7)))
    (error "Invalid raw pointer address #x~X or flavor ~S" address flavor))
  (logior address flavor))

(defclass raw-word-model (remembering-model)
  ((space :type memory-space :initarg :space :reader raw-model-space)
   (base :type (unsigned-byte 64) :initarg :base :reader raw-model-base)
   (limit :type (unsigned-byte 64) :initarg :limit :reader raw-model-limit)
   (copies :type (integer 0 *) :initform 0 :reader raw-model-copies)
   (scans :type (integer 0 *) :initform 0 :reader raw-model-scans)))

(defun make-raw-word-model (domain space base limit)
  (unless (and (typep space 'memory-space)
               (typep base '(unsigned-byte 64))
               (typep limit '(unsigned-byte 64))
               (< base limit)
               (zerop (logand base 7))
               (zerop (logand (- limit base) 7)))
    (error "Invalid raw-word-model extent"))
  (make-instance 'raw-word-model :domain domain :space space :base base :limit limit))

(defmethod allocation-quantum ((model raw-word-model)) 8)
(defmethod model-covers-extent-p ((model raw-word-model) base limit)
  (and (<= (raw-model-base model) base) (<= limit (raw-model-limit model))))
(defmethod free-cell-minimum-span ((model raw-word-model)) 16)

(defmethod reference-address ((model raw-word-model) value)
  (declare (ignore model))
  (if (and (typep value '(unsigned-byte 64)) (logbitp 0 value))
      (values (logand value +raw-addr-mask+) t)
      (values nil nil)))

(defmethod rebuild-reference ((model raw-word-model) original address)
  (declare (ignore model) (type (unsigned-byte 64) original address))
  (logior address (logand original 7)))

(defmethod reference-at ((model raw-word-model) address)
  (declare (ignore model) (type (unsigned-byte 64) address))
  (logior address 1))

(defmethod object-span ((model raw-word-model) reference)
  (declare (type (unsigned-byte 64) reference))
  (let ((header (mem-u64 (raw-model-space model) (logand reference +raw-addr-mask+))))
    (ldb (byte 32 0) header)))

(defun raw-ref-count (model reference)
  (declare (type (unsigned-byte 64) reference))
  (let ((header (mem-u64 (raw-model-space model) (logand reference +raw-addr-mask+))))
    (ldb (byte 31 32) header)))

(defmethod forwarded-address ((model raw-word-model) reference)
  (declare (type (unsigned-byte 64) reference))
  (let* ((space (raw-model-space model))
         (address (logand reference +raw-addr-mask+)))
    (if (= (mem-u64 space address) +raw-forwarded+)
        (values (mem-u64 space (+ address 8)) t)
        (values nil nil))))

(defmethod install-forwarding ((model raw-word-model) reference destination)
  (declare (type (unsigned-byte 64) reference destination))
  (let ((space (raw-model-space model))
        (address (logand reference +raw-addr-mask+)))
    (setf (mem-u64 space (+ address 8)) destination
          (mem-u64 space address) +raw-forwarded+)))

(defmethod copy-object ((model raw-word-model) reference destination)
  (declare (type (unsigned-byte 64) reference destination))
  (let* ((space (raw-model-space model))
         (source (logand reference +raw-addr-mask+))
         (span (object-span model reference)))
    (mem-copy space destination source span))
  (incf (slot-value model 'copies)))

(defmethod initialize-free-cell ((model raw-word-model) address next)
  (let ((space (raw-model-space model)))
    (setf (mem-u64 space address) +raw-free+
          (mem-u64 space (+ address 8)) (or next +raw-nil+))))

(defmethod free-cell-p ((model raw-word-model) address)
  (= (mem-u64 (raw-model-space model) address) +raw-free+))

(defmethod free-cell-next ((model raw-word-model) address)
  (let ((next (mem-u64 (raw-model-space model) (+ address 8))))
    (if (= next +raw-nil+) nil next)))

(defmethod retire-region ((model raw-word-model) base limit)
  (declare (ignore model base limit))
  (values))

(defmethod model-memory-space ((model raw-word-model))
  (raw-model-space model))

(defmethod format-tlab-filler ((model raw-word-model) address bytes)
  ;; 0-reference inert filler header so dense bump walks step across alignment/tail gaps.
  (setf (mem-u64 (raw-model-space model) address) bytes)
  (values))

(defmethod load-reference ((model raw-word-model) location)
  (mem-u64 (raw-model-space model) location))

(defmethod store-reference ((model raw-word-model) location value)
  (setf (mem-u64 (raw-model-space model) location) value))

(defmethod reference-location-address ((model raw-word-model) location)
  (declare (ignore model))
  location)

(defmethod map-object-references ((model raw-word-model) reference visitor)
  (declare (type (unsigned-byte 64) reference))
  (incf (slot-value model 'scans))
  (let* ((address (logand reference +raw-addr-mask+))
         (count (raw-ref-count model reference)))
    (dotimes (i count)
      (visit-reference visitor model (+ address 8 (ash i 3))))))

(defun format-raw-object (model address ref-count &optional (payload-words 0) span)
  "Format a raw 64-bit object at ADDRESS with REF-COUNT reference slots (+RAW-NIL+)
and PAYLOAD-WORDS zeroed scalar words. Minimum span is 16 bytes."
  (let* ((space (raw-model-space model))
         (min-span (max 16 (ash (+ 1 ref-count payload-words) 3)))
         (actual-span (or span min-span)))
    (unless (and (>= actual-span min-span) (zerop (logand actual-span 7)))
      (error "Invalid raw object span ~D (minimum ~D)" actual-span min-span))
    (setf (mem-u64 space address) (logior actual-span (ash ref-count 32)))
    (dotimes (i ref-count)
      (setf (mem-u64 space (+ address 8 (ash i 3))) +raw-nil+))
    (let ((payload-base (+ address 8 (ash ref-count 3))))
      (dotimes (i payload-words)
        (setf (mem-u64 space (+ payload-base (ash i 3))) 0)))
    (reference-at model address)))

(defun allocate-raw-object (allocator ref-words &optional (payload-words #()))
  "Reserve and format an object in ALLOCATOR with REF-WORDS and PAYLOAD-WORDS,
rounding extent up to the allocator's request quantum when needed."
  (let* ((model (allocator-model allocator))
         (nrefs (length ref-words))
         (npayload (length payload-words))
         (raw-span (max 16 (ash (+ 1 nrefs npayload) 3)))
         (reqs (allocator-requests allocator))
         (q (if (typep reqs 'quantized-requests) (request-quantum reqs) 8))
         (span (* (ceiling raw-span q) q)))
    (multiple-value-bind (address present) (reserve allocator span)
      (unless present (return-from allocate-raw-object nil))
      (let ((ref (format-raw-object model address nrefs npayload span)))
        (dotimes (i nrefs)
          (mutator-store-reference model (+ address 8 (ash i 3)) (elt ref-words i)))
        (let ((pbase (+ address 8 (ash nrefs 3))))
          (dotimes (i npayload)
            (setf (mem-u64 (raw-model-space model) (+ pbase (ash i 3)))
                  (elt payload-words i))))
        ref))))

(defun raw-ref-slot (model reference index)
  (load-reference model (+ (logand reference +raw-addr-mask+) 8 (ash index 3))))

(defun (setf raw-ref-slot) (value model reference index)
  (mutator-store-reference model (+ (logand reference +raw-addr-mask+) 8 (ash index 3)) value))

(defun raw-payload-word (model reference index)
  (let* ((addr (logand reference +raw-addr-mask+))
         (nrefs (raw-ref-count model reference)))
    (mem-u64 (raw-model-space model) (+ addr 8 (ash (+ nrefs index) 3)))))

(defun (setf raw-payload-word) (value model reference index)
  (let* ((addr (logand reference +raw-addr-mask+))
         (nrefs (raw-ref-count model reference)))
    (setf (mem-u64 (raw-model-space model) (+ addr 8 (ash (+ nrefs index) 3))) value)))
