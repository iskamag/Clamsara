(defpackage #:clamsara.word-memory
  (:use #:cl #:clamsara)
  (:export #:headered-memory #:pair-memory #:make-headered-memory #:make-pair-memory
           #:remembered-headered-memory #:remembered-pair-memory
           #:make-remembered-headered-memory #:make-remembered-pair-memory
           #:allocate-node #:allocate-pair #:word-at #:payload-word #:reference-field
           #:memory-copy-count #:memory-scan-count #:word-reference-location))
(in-package #:clamsara.word-memory)

;;; Two physical formats, neither using a per-object host object or start map.
;;; The vector simulates addressable words; it is not native Mezzano memory.
;;; Private symbols stand for bit patterns reserved by each representation.

(defparameter +free+ (make-symbol "FREE-CELL"))
(defparameter +forwarded+ (make-symbol "FORWARDED-CELL"))

(defclass word-memory (object-model)
  ((words :initarg :words)
   (copies :initform 0 :reader memory-copy-count)
   (scans :initform 0 :reader memory-scan-count)))
(defclass headered-memory (word-memory) ())
(defclass pair-memory (word-memory) ())
(defclass remembered-headered-memory (remembering-model headered-memory) ())
(defclass remembered-pair-memory (remembering-model pair-memory) ())

(defun make-memory (class domain bytes)
  (unless (and (typep bytes 'fixnum) (plusp bytes) (zerop (mod bytes 16)))
    (error "Memory size must be a positive multiple of 16 bytes"))
  (make-instance class :domain domain :words (make-array (/ bytes 8) :initial-element nil)))
(defun make-headered-memory (domain bytes) (make-memory 'headered-memory domain bytes))
(defun make-pair-memory (domain bytes) (make-memory 'pair-memory domain bytes))
(defun make-remembered-headered-memory (domain bytes) (make-memory 'remembered-headered-memory domain bytes))
(defun make-remembered-pair-memory (domain bytes) (make-memory 'remembered-pair-memory domain bytes))

(defun word-at (memory address) (aref (slot-value memory 'words) (ash address -3)))
(defun (setf word-at) (value memory address)
  (setf (aref (slot-value memory 'words) (ash address -3)) value))

(defgeneric word-reference-location (memory address)
  (:documentation "This word client's address-to-borrowed-location encoding."))
(defmethod word-reference-location ((memory word-memory) address) address)

(defmethod reference-address ((memory word-memory) value)
  (declare (ignore memory))
  (if (and (typep value 'fixnum) (<= 0 value))
      (values (logand value -8) t) (values nil nil)))
(defmethod rebuild-reference ((memory word-memory) original address)
  (declare (ignore memory))
  (logior address (logand original 7)))
(defmethod allocation-quantum ((memory headered-memory)) 8)
(defmethod allocation-quantum ((memory pair-memory)) 16)
(defmethod model-covers-extent-p ((memory word-memory) base limit)
  (and (<= 0 base) (<= limit (* 8 (length (slot-value memory 'words))))))
(defmethod free-cell-minimum-span ((memory word-memory)) 16)
(defmethod reference-at ((memory headered-memory) address) (logior address 1))
(defmethod reference-at ((memory pair-memory) address) address)
(defmethod object-span ((memory headered-memory) reference)
  (word-at memory (logand reference -8)))
(defmethod object-span ((memory pair-memory) reference)
  (declare (ignore memory reference)) 16)

(defmethod forwarded-address ((memory word-memory) reference)
  (let ((address (logand reference -8)))
    (if (eq (word-at memory address) +forwarded+)
        (values (word-at memory (+ address 8)) t)
        (values nil nil))))
(defmethod install-forwarding ((memory word-memory) reference destination)
  (let ((address (logand reference -8)))
    (setf (word-at memory address) +forwarded+
          (word-at memory (+ address 8)) destination)))
(defmethod copy-object ((memory word-memory) reference destination)
  (let ((source (logand reference -8)) (span (object-span memory reference)))
    (loop for offset from 0 below span by 8
          do (setf (word-at memory (+ destination offset)) (word-at memory (+ source offset)))))
  (incf (slot-value memory 'copies)))

(defmethod initialize-free-cell ((memory word-memory) address next)
  (setf (word-at memory address) +free+ (word-at memory (+ address 8)) next))
(defmethod free-cell-p ((memory word-memory) address) (eq (word-at memory address) +free+))
(defmethod free-cell-next ((memory word-memory) address) (word-at memory (+ address 8)))
(defmethod retire-region ((memory word-memory) base limit)
  ;; This format has no auxiliary per-allocation layout or forwarding state.
  (declare (ignore memory base limit)) (values))

(defmethod load-reference ((memory word-memory) location) (word-at memory location))
(defmethod reference-location-address ((memory word-memory) location) location)
(defmethod store-reference ((memory word-memory) location value)
  (setf (word-at memory location) value))
(defmethod map-object-references ((memory headered-memory) reference visitor)
  (incf (slot-value memory 'scans))
  (let ((address (logand reference -8)))
    (dotimes (index (word-at memory (+ address 8)))
      (visit-reference visitor memory (word-reference-location memory (+ address 16 (* index 8)))))))
(defmethod map-object-references ((memory pair-memory) reference visitor)
  (incf (slot-value memory 'scans))
  (let ((address (logand reference -8)))
    (visit-reference visitor memory (word-reference-location memory address))
    (visit-reference visitor memory (word-reference-location memory (+ address 8)))))

(defun allocate-node (allocator references &optional (payload #()))
  "Mutator example: REFERENCES/PAYLOAD are supplied sequences, not built here."
  (let* ((memory (allocator-model allocator))
         (span (* 8 (+ 2 (length references) (length payload)))))
    (unless (typep memory 'headered-memory) (error "Nodes require the headered format"))
    (multiple-value-bind (address present) (reserve allocator span)
      (unless present (return-from allocate-node (values nil nil)))
      (setf (word-at memory address) span (word-at memory (+ address 8)) (length references))
      (dotimes (index (length references))
        (mutator-store-reference memory (word-reference-location memory (+ address 16 (* index 8)))
                                 (elt references index)))
      (dotimes (index (length payload))
        (setf (word-at memory (+ address 16 (* (+ index (length references)) 8))) (elt payload index)))
      (values (reference-at memory address) t))))

(defun allocate-pair (allocator car-value cdr-value)
  (let ((memory (allocator-model allocator)))
    (unless (typep memory 'pair-memory) (error "Pairs require the segregated pair format"))
    (multiple-value-bind (address present) (reserve allocator 16)
      (unless present (return-from allocate-pair (values nil nil)))
      (mutator-store-reference memory (word-reference-location memory address) car-value)
      (mutator-store-reference memory (word-reference-location memory (+ address 8)) cdr-value)
      (values address t))))

(defun reference-field (memory reference index)
  (word-at memory (+ (logand reference -8) (if (typep memory 'pair-memory) 0 16) (* index 8))))
(defun (setf reference-field) (value memory reference index)
  (mutator-store-reference memory
                           (word-reference-location memory (+ (logand reference -8)
                                                             (if (typep memory 'pair-memory) 0 16) (* index 8)))
                           value))
(defun payload-word (memory reference index)
  (let ((address (logand reference -8)))
    (word-at memory (+ address 16 (* 8 (+ index (word-at memory (+ address 8))))))))
