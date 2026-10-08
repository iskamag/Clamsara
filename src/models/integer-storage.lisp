;;;; Cold finite scalar storage. Physical widths follow the admitted domain.
(in-package #:clamsara)

(defun %integer-plane-element-type (minimum maximum)
  (unless (and (integerp minimum) (integerp maximum) (<= minimum maximum))
    (error "Invalid scalar storage domain ~S..~S" minimum maximum))
  (if (minusp minimum)
      `(signed-byte ,(max 1 (1+ (integer-length (lognot minimum)))
                            (1+ (integer-length (max 0 maximum)))))
      `(unsigned-byte ,(max 1 (integer-length maximum)))))

(defun %make-integer-plane (cells minimum maximum &optional (initial-element minimum))
  (unless (<= minimum initial-element maximum)
    (error "Initial scalar value is outside its admitted storage domain"))
  (make-array cells :element-type (%integer-plane-element-type minimum maximum)
                    :initial-element initial-element))

(defun %integer-plane-covers-p (plane minimum maximum)
  ;; Compare widths, not shifted endpoints: a fixnum-domain proof must not
  ;; allocate an intermediate bignum at its upper boundary.
  (and (typep plane '(simple-array * (*)))
       (integerp minimum) (integerp maximum) (<= minimum maximum)
       (let ((type (array-element-type plane)))
         (or (and (eq type 'bit) (<= 0 minimum) (<= maximum 1))
             (and (consp type) (consp (cdr type)) (null (cddr type))
                  (typep (second type) '(integer 1 #.most-positive-fixnum))
                  (case (first type)
                    (unsigned-byte
                     (and (not (minusp minimum))
                          (>= (second type) (max 1 (integer-length maximum)))))
                    (signed-byte
                     (>= (second type)
                         (max 1 (if (minusp minimum)
                                    (1+ (integer-length (lognot minimum))) 1)
                              (1+ (integer-length (max 0 maximum))))))))))))
