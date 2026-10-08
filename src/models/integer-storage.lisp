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

(defun %integer-plane-domain-fits-width-p (minimum maximum signed-p width)
  (if signed-p
      (<= (max 1 (if (minusp minimum)
                      (1+ (integer-length (lognot minimum))) 1)
                 (1+ (integer-length (max 0 maximum)))) width)
      (and (not (minusp minimum))
           (<= (max 1 (integer-length maximum)) width))))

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
                     (%integer-plane-domain-fits-width-p minimum maximum nil (second type)))
                    (signed-byte
                     (%integer-plane-domain-fits-width-p minimum maximum t (second type)))))
             ;; Some implementations report native aliases as ARRAY-ELEMENT-TYPE
             ;; (ECL's EXT:BYTE8, for example). Standard array TYPEP performs
             ;; their upgrading without hardcoding private names. A general
             ;; vector still refuses; constant type tests allocate no type forms.
             (and (not (eq type t))
                  (macrolet ((covers (signed-p width)
                               `(and (%integer-plane-domain-fits-width-p
                                      minimum maximum ,signed-p ,width)
                                     (typep plane
                                            '(simple-array
                                              (,(if signed-p 'signed-byte 'unsigned-byte) ,width)
                                              (*))))))
                    (or (covers nil 8) (covers nil 16) (covers nil 32) (covers nil 64)
                        (covers t 8) (covers t 16) (covers t 32) (covers t 64))))))))
