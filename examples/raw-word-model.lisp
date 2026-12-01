;;;; Pure 64-bit tagged-word object model over CLAMSARA.MEMORY-PROTOCOL:MEMORY-SPACE.
;;;; Every managed reference is an unboxed (unsigned-byte 64) word — zero host
;;;; wrapper structs, zero Lisp-vector heap, works on flat or 57-bit/64-bit paged VM spaces.
;;;;
;;;; Header word ABI (64-bit little-endian, 8-byte aligned):
;;;;   - Normal object header:  low 3 bits = #b000; bits 0..31 = span (multiple of 8, >= 8),
;;;;                            bits 32..63 = ref-count (< 2^32).
;;;;   - Atomic forwarding ptr: low 3 bits = #b001; bits 3..63 = canonical 64-bit destination
;;;;                            (lossless across low-half AND high-half 64-bit VAs, single-word
;;;;                            atomic install via :RELEASE and load via :ACQUIRE).
;;;;   - Free pool cell header: #xfffffffffffffffe (low 3 bits = #b110), next link at +8.
(defpackage #:clamsara.raw-word-model
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.concurrency)
  (:export
   #:raw-word-model #:make-raw-word-model #:raw-model-space
   #:raw-model-base #:raw-model-limit
   #:+raw-nil+ #:+raw-t+ #:+raw-forward-tag+ #:+raw-free+
   #:encode-raw-fixnum #:decode-raw-fixnum #:raw-pointer-p #:tag-raw-pointer
   #:try-install-forwarding
   #:format-raw-object #:allocate-raw-object
   #:raw-ref-slot #:raw-payload-word #:raw-ref-count
   #:raw-model-copies #:raw-model-scans))
(in-package #:clamsara.raw-word-model)

(defconstant +raw-nil+ #x2)
(defconstant +raw-t+ #x6)
(defconstant +raw-forward-tag+ #x1)
(defconstant +raw-free+ #xfffffffffffffffe)
(defconstant +raw-addr-mask+ #xfffffffffffffff8)
(defconstant +raw-u64-space-limit+ #x10000000000000000)

(defun encode-raw-fixnum (n)
  (declare (type (signed-byte 61) n))
  (ldb (byte 64 0) (ash n 3)))

(defun decode-raw-fixnum (word)
  (declare (type (unsigned-byte 64) word))
  (unless (zerop (logand word 7))
    (error "Not a tagged raw fixnum word"))
  (ash (if (logbitp 63 word) (- word +raw-u64-space-limit+) word) -3))

(defun raw-pointer-p (word)
  (and (typep word '(unsigned-byte 64)) (logbitp 0 word)))

(defun tag-raw-pointer (address &optional (flavor 1))
  (declare (type (unsigned-byte 64) address))
  (unless (and (zerop (logand address 7)) (member flavor '(1 3 5 7)))
    (error "Invalid raw pointer address or flavor"))
  (logior address flavor))

(defclass raw-word-model (remembering-model)
  ((space :type memory-space :initarg :space :reader raw-model-space)
   (base :type (unsigned-byte 64) :initarg :base :reader raw-model-base)
   (limit :type (integer 1 #x10000000000000000) :initarg :limit :reader raw-model-limit)
   ;; Atomic 64-bit stats: index 0 = copies, index 1 = scans (thread-safe under parallel GC!).
   (stats :type (simple-array (unsigned-byte 64) (2))
          :initform (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))))

(defun raw-model-copies (model)
  (aref (slot-value model 'stats) 0))

(defun raw-model-scans (model)
  (aref (slot-value model 'stats) 1))

(defun raw-stat-incf (model idx)
  (declare (type fixnum idx))
  (let ((stats (slot-value model 'stats)))
    (declare (type (simple-array (unsigned-byte 64) (2)) stats))
    #+sbcl
    (loop
      (let* ((old (aref stats idx))
             (new (logand (1+ old) #xffffffffffffffff))
             (prev (sb-ext:cas (aref stats idx) old new)))
        (when (= prev old)
          (return new))))
    #-sbcl
    (incf (aref stats idx))))

(defun make-raw-word-model (domain space base limit)
  (unless (and (typep space 'memory-space)
               (typep base '(unsigned-byte 64))
               (typep limit '(integer 1 #x10000000000000000))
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

(defun read-raw-header (space address)
  (declare (type (unsigned-byte 64) address))
  (if (typep space 'atomic-memory)
      (mem-atomic-load-u64 space address :acquire)
      (mem-u64 space address)))

(defmethod object-span ((model raw-word-model) reference)
  (declare (type (unsigned-byte 64) reference))
  (let ((header (read-raw-header (raw-model-space model) (logand reference +raw-addr-mask+))))
    (unless (zerop (logand header 7))
      (error "Cannot read object-span of forwarded or free raw header"))
    (ldb (byte 32 0) header)))

(defun raw-ref-count (model reference)
  (declare (type (unsigned-byte 64) reference))
  (let ((header (read-raw-header (raw-model-space model) (logand reference +raw-addr-mask+))))
    (unless (zerop (logand header 7))
      (error "Cannot read ref-count of forwarded or free raw header"))
    (ldb (byte 32 32) header)))

(defmethod forwarded-address ((model raw-word-model) reference)
  "Single-word acquire load checking low tag #b001 for lossless 64-bit forwarding target."
  (declare (type (unsigned-byte 64) reference))
  (let* ((space (raw-model-space model))
         (address (logand reference +raw-addr-mask+))
         (header (read-raw-header space address)))
    (if (= (logand header 7) +raw-forward-tag+)
        (values (logand header +raw-addr-mask+) t)
        (values nil nil))))

(defmethod try-install-forwarding ((model raw-word-model) reference destination)
  "Atomically install a single-word tagged forwarding pointer via :ACQ-REL CAS.
Returns (VALUES winner-destination won-p): if another worker already forwarded
REFERENCE, returns the winning destination and NIL."
  (declare (type (unsigned-byte 64) reference destination))
  (unless (zerop (logand destination 7))
    (error "Forwarding destination must be 8-byte aligned"))
  (let* ((space (raw-model-space model))
         (address (logand reference +raw-addr-mask+))
         (fwd-word (logior destination +raw-forward-tag+))
         (header (read-raw-header space address)))
    (when (= (logand header 7) +raw-forward-tag+)
      (return-from try-install-forwarding (values (logand header +raw-addr-mask+) nil)))
    (if (typep space 'atomic-memory)
        (multiple-value-bind (old won)
            (mem-cas-u64 space address header fwd-word :acq-rel)
          (if won
              (values destination t)
              (if (= (logand old 7) +raw-forward-tag+)
                  (values (logand old +raw-addr-mask+) nil)
                  (error "Unexpected header mutation during forwarding CAS"))))
        (progn
          (setf (mem-u64 space address) fwd-word)
          (values destination t)))))

(defmethod install-forwarding ((model raw-word-model) reference destination)
  "Single-word atomic release publish of tagged forwarding pointer in header word."
  (declare (type (unsigned-byte 64) reference destination))
  (unless (zerop (logand destination 7))
    (error "Forwarding destination must be 8-byte aligned"))
  (let ((space (raw-model-space model))
        (address (logand reference +raw-addr-mask+))
        (fwd-word (logior destination +raw-forward-tag+)))
    (if (typep space 'atomic-memory)
        (mem-atomic-store-u64 space address fwd-word :release)
        (setf (mem-u64 space address) fwd-word))
    destination))

(defmethod copy-object ((model raw-word-model) reference destination)
  (declare (type (unsigned-byte 64) reference destination))
  (let* ((space (raw-model-space model))
         (source (logand reference +raw-addr-mask+))
         (header (read-raw-header space source)))
    ;; Under parallel evacuation, a sibling worker may install a forwarding word
    ;; before our speculative copy runs. Abort cleanly so TRY-INSTALL-FORWARDING
    ;; observes the winning destination without crashing or copying a forwarding word!
    (when (= (logand header 7) +raw-forward-tag+)
      (return-from copy-object nil))
    (unless (zerop (logand header 7))
      (error "Cannot copy free or malformed raw header"))
    (let ((span (ldb (byte 32 0) header)))
      (setf (mem-u64 space destination) header)
      (when (> span 8)
        (mem-copy space (+ destination 8) (+ source 8) (- span 8)))))
  (raw-stat-incf model 0))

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
  ;; 0-reference inert filler header (low 3 bits = 0) so dense bump walks step across gaps.
  (unless (and (typep bytes 'fixnum) (>= bytes 8) (<= bytes #xfffffff8)
               (zerop (logand bytes 7)))
    (error "Invalid raw TLAB filler span"))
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
  (raw-stat-incf model 1)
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
    (unless (and (integerp ref-count) (<= 0 ref-count #xffffffff)
                 (integerp payload-words) (>= payload-words 0)
                 (<= min-span actual-span #xfffffff8)
                 (zerop (logand actual-span 7)))
      (error "Invalid raw object span or reference count"))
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
