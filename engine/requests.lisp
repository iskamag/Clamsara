(in-package #:clamsara)

;;; One immutable cold owner supplies both request membership and inclusion.
;;; MAXIMUM is a finite upper bound, not a current-capacity reservation.
(defclass request-language ()
  ((maximum :type (and fixnum (integer 1 *)) :initarg :maximum :reader request-maximum)))
(defclass quantized-requests (request-language)
  ((quantum :type (and fixnum (integer 1 *)) :initarg :quantum :reader request-quantum)
   (minimum :type (and fixnum (integer 1 *)) :initarg :minimum :reader request-minimum)))

(defgeneric valid-request-p (language bytes)
  (:documentation "Pure membership in the immutable request language. Return
exactly T or NIL. Members are positive fixnum extents no greater than MAXIMUM.
QUANTIZED-REQUESTS denotes exactly its Q multiples in [MINIMUM,MAXIMUM];
an independently narrowed language must supply its own representation/proofs."))
(defgeneric requests-aligned-p (language quantum)
  (:documentation "Exact-T cold proof that every member is a multiple of the
physical model's QUANTUM. Unknown representations refuse by default."))
(defgeneric requests-cover-p (destination source span-bound)
  (:documentation "Exact-T cold proof that DESTINATION accepts every SOURCE
member no greater than the source region's physical SPAN-BOUND. This proves
request geometry, independently of free bytes/cells or pending capacity."))
(defmethod requests-aligned-p ((language request-language) quantum)
  (declare (ignore quantum)) nil)
(defmethod requests-cover-p ((destination request-language) (source request-language) span-bound)
  (declare (ignore span-bound)) nil)

(defun power-of-two-p (n)
  (and (integerp n) (plusp n) (zerop (logand n (1- n)))))

(defun quantized-request-geometry-p (quantum minimum maximum)
  (and (typep quantum 'fixnum) (power-of-two-p quantum)
       (typep minimum 'fixnum) (plusp minimum)
       (typep maximum 'fixnum) (<= minimum maximum)
       (zerop (mod minimum quantum)) (zerop (mod maximum quantum))))

(defun make-quantized-requests (quantum minimum maximum)
  (unless (quantized-request-geometry-p quantum minimum maximum)
    (error "Invalid quantized request language"))
  (make-instance 'quantized-requests :quantum quantum :minimum minimum :maximum maximum))

(defmethod valid-request-p ((language quantized-requests) bytes)
  (and (typep bytes 'fixnum)
       (<= (request-minimum language) bytes (request-maximum language))
       (zerop (mod bytes (request-quantum language)))))

(defun stock-quantized-requests-p (language)
  ;; An arbitrary subtype can override membership. It must supply its own
  ;; inclusion/alignment proof rather than inherit a positive stock proof.
  (and (eq (class-of language) (find-class 'quantized-requests))
       ;; Direct CLOS construction must establish the same shape as the maker.
       (quantized-request-geometry-p (request-quantum language)
                                     (request-minimum language) (request-maximum language))))

(defmethod requests-aligned-p ((language quantized-requests) quantum)
  (and (stock-quantized-requests-p language)
       (zerop (mod (request-minimum language) quantum))
       (or (= (request-minimum language) (request-maximum language))
           (zerop (mod (request-quantum language) quantum)))))

(defmethod requests-cover-p ((destination quantized-requests) (source quantized-requests) span-bound)
  (and (stock-quantized-requests-p destination) (stock-quantized-requests-p source)
       (let* ((step (request-quantum source)) (first (request-minimum source))
              (last (* step (floor (min span-bound (request-maximum source)) step)))
              (destination-step (request-quantum destination)))
         (or (< last first)
             (and (<= (request-minimum destination) first last (request-maximum destination))
                  (zerop (mod first destination-step))
                  ;; A singleton language needs only its actual member aligned.
                  (or (= first last) (zerop (mod step destination-step))))))))
