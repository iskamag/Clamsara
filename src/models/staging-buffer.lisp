;;;; Construction-owned shared payload scratch for the reference object clients.
;;;; No object ABI, heap traversal, allocation map or checkpoint lifetime lives here.
(in-package #:clamsara)

(define-condition staging-buffer-error (error)
  ((reason :initarg :reason :reader staging-buffer-error-reason)))
(defun %staging-buffer-reject (reason)
  (error 'staging-buffer-error :reason reason))

(defstruct (fixed-staging-address (:constructor %make-staging-address (buffer offset)))
  (buffer nil :read-only t) (offset 0 :type fixnum :read-only t))
(defstruct (fixed-staging-buffer (:constructor %make-staging-buffer))
  (model nil :read-only t) bytes words
  (quantum 8 :type fixnum :read-only t) addresses owners)

(defun %retire-fixed-staging-buffer (buffer)
  (when buffer
    (unless (every #'null (fixed-staging-buffer-owners buffer))
      (%staging-buffer-reject :staging-interval-owned))
    ;; Retained opaque addresses keep this small owner/geometry, not H payload.
    (setf (fixed-staging-buffer-bytes buffer) nil
          (fixed-staging-buffer-words buffer) nil
          (fixed-staging-buffer-addresses buffer) nil
          (fixed-staging-buffer-owners buffer) nil))
  (values))

(defun %make-fixed-staging-buffer (model capacity quantum)
  ;; Fresh payload ownership prevents two wrappers from reserving the same bytes
  ;; through independent owner planes. The construction owner inventories all
  ;; backing; the word plane is explicit reference-ABI support, not an H copy.
  (unless (and (typep capacity '(integer 0 #.most-positive-fixnum))
               (typep quantum '(integer 8 #.most-positive-fixnum))
               (zerop (logand quantum (1- quantum)))
               (zerop (mod capacity quantum)))
    (%staging-buffer-reject :invalid-staging-buffer))
  (let* ((n (/ capacity quantum))
         (buffer (%make-staging-buffer :model model :quantum quantum
                   :bytes (make-array capacity :element-type '(unsigned-byte 8) :initial-element 0)
                   :words (make-array (/ capacity 8) :initial-element nil)
                   :addresses (make-array n) :owners (make-array n :initial-element nil))))
    (dotimes (i n)
      (setf (aref (fixed-staging-buffer-addresses buffer) i)
            (%make-staging-address buffer (* i quantum))))
    buffer))

(defun %fixed-staging-address (model buffer offset)
  (unless (and (fixed-staging-buffer-p buffer)
               (eq model (fixed-staging-buffer-model buffer)))
    (%staging-buffer-reject :foreign-staging-buffer))
  (let ((quantum (fixed-staging-buffer-quantum buffer)))
    (unless (and (typep offset 'fixnum) (<= 0 offset)
                 (< offset (length (fixed-staging-buffer-bytes buffer)))
                 (zerop (mod offset quantum)))
      (%staging-buffer-reject :invalid-staging-offset))
    (aref (fixed-staging-buffer-addresses buffer) (/ offset quantum))))

(defun %staging-interval (model address size)
  ;; Admit the complete rounded interval before any owner/byte changes.
  (unless (and (fixed-staging-address-p address)
               (eq model (fixed-staging-buffer-model (fixed-staging-address-buffer address))))
    (return-from %staging-interval (values nil nil :foreign-staging-buffer)))
  (let* ((buffer (fixed-staging-address-buffer address))
         (offset (fixed-staging-address-offset address))
         (quantum (fixed-staging-buffer-quantum buffer))
         (capacity (length (fixed-staging-buffer-bytes buffer))))
    (unless (and (typep size '(integer 1 #.most-positive-fixnum))
                 (<= size (- capacity offset)))
      (return-from %staging-interval (values nil nil :staging-capacity-exhausted)))
    (let ((first (/ offset quantum)) (end (+ (/ offset quantum) (ceiling size quantum))))
      (unless (<= end (length (fixed-staging-buffer-owners buffer)))
        (return-from %staging-interval (values nil nil :staging-capacity-exhausted)))
      (values first end nil))))

(defun %staging-interval-free-p (model address size)
  (multiple-value-bind (first end reason) (%staging-interval model address size)
    (when reason (return-from %staging-interval-free-p (values nil reason)))
    (let ((owners (fixed-staging-buffer-owners (fixed-staging-address-buffer address))))
      (loop for i from first below end
            when (aref owners i)
              do (return-from %staging-interval-free-p (values nil :staging-interval-owned))))
    (values t nil)))

(defun %claim-staging-interval (model address size owner)
  (multiple-value-bind (free reason) (%staging-interval-free-p model address size)
    (unless free (%staging-buffer-reject reason)))
  (multiple-value-bind (first end) (%staging-interval model address size)
    (fill (fixed-staging-buffer-owners (fixed-staging-address-buffer address))
          owner :start first :end end))
  (values))

(defun %staging-interval-owned-p (model address size owner)
  (multiple-value-bind (first end reason) (%staging-interval model address size)
    (and (null reason)
         (loop with owners = (fixed-staging-buffer-owners (fixed-staging-address-buffer address))
               for i from first below end always (eq owner (aref owners i))))))

(defun %require-staging-interval (model address size owner)
  ;; Called at protected mapper/installation admission, never once per slot.
  (when (and address (not (%staging-interval-owned-p model address size owner)))
    (%staging-buffer-reject :staging-reservation-lost))
  (values))

(defun %release-staging-interval (model address size owner)
  ;; Never clear a prefix on a lost ownership receipt.
  (unless (%staging-interval-owned-p model address size owner)
    (%staging-buffer-reject :staging-reservation-lost))
  (let* ((buffer (fixed-staging-address-buffer address))
         (offset (fixed-staging-address-offset address)))
    (fill (fixed-staging-buffer-bytes buffer) 0 :start offset :end (+ offset size))
    (fill (fixed-staging-buffer-words buffer) nil
          :start (/ offset 8) :end (+ (/ offset 8) (ceiling size 8)))
    (multiple-value-bind (first end) (%staging-interval model address size)
      (fill (fixed-staging-buffer-owners buffer) nil :start first :end end)))
  (values))

(defmethod map-construction-auxiliary-storage ((buffer fixed-staging-buffer) function)
  (call-next-method)
  (funcall function (fixed-staging-buffer-bytes buffer))
  (funcall function (fixed-staging-buffer-words buffer))
  (funcall function (fixed-staging-buffer-owners buffer))
  (let ((addresses (fixed-staging-buffer-addresses buffer)))
    (funcall function addresses) (map nil function addresses))
  (values))
