(in-package #:clamsara.maclina-guest)

;;; Declarative, table-driven primitive adaptation and guest library installation.
(defun function-name (client value)
  (if (language:cons-value-p client value)
      (let ((operator (source-symbol client (language:car-value client value)))
            (tail (language:cdr-value client value)))
        (unless (and (eq operator 'setf) (null (language:cdr-value client tail)))
          (error "Invalid function name"))
        (list 'setf (source-symbol client (language:car-value client tail))))
      (source-symbol client value)))

(defun declaration-syntax (client value)
  ;; Compiler environment protocol conversion only (never used for guest data export).
  (cond ((language:cons-value-p client value)
         (cons (declaration-syntax client (language:car-value client value))
               (declaration-syntax client (language:cdr-value client value))))
        ((eql (guest-kind client value) gm:+symbol+) (source-symbol client value))
        (t value)))

(defmethod language:export-value ((client guest-runtime) value)
  (declare (ignore value))
  (error "Guest data is not exported to host backing; use direct guest access or WRITE-GUEST"))

;;; Numeric operator tables & zero-consing 1/2-arg immediate fixnum adapter.
(defparameter *numeric-value-ops*
  '(+ - * / 1+ 1- mod rem abs min max expt sqrt sin cos ash logand logior logxor lognot))
(defparameter *numeric-predicate-ops*
  '(= /= < > <= >= zerop plusp minusp oddp evenp))
(defparameter *numeric-two-value-ops*
  '(floor ceiling truncate round))

(defun make-numeric-primitive (client function predicate-p two-val-p)
  (flet ((wrap-result (r1 r2)
           (if two-val-p
               (with-guest-roots client ((g1 (host->guest-number client r1)))
                 (let ((g2 (host->guest-number client r2)))
                   (values g1 g2)))
               (host->guest-number client r1))))
    (lambda (&rest arguments)
      (declare (dynamic-extent arguments))
      (let ((a1 (first arguments))
            (a2 (second arguments))
            (rest2 (cddr arguments)))
        (cond
          ((and arguments (null (cdr arguments)))
           (let ((h1 (if (guest-fixnum-p a1) a1 (guest-number->host client a1))))
             (if predicate-p
                 (funcall function h1)
                 (multiple-value-bind (r1 r2) (funcall function h1)
                   (wrap-result r1 r2)))))
          ((and (cdr arguments) (null rest2))
           (let ((h1 (if (guest-fixnum-p a1) a1 (guest-number->host client a1)))
                 (h2 (if (guest-fixnum-p a2) a2 (guest-number->host client a2))))
             (if predicate-p
                 (funcall function h1 h2)
                 (multiple-value-bind (r1 r2) (funcall function h1 h2)
                   (wrap-result r1 r2)))))
          ((every #'guest-fixnum-p arguments)
           (if predicate-p
               (apply function arguments)
               (multiple-value-bind (r1 r2) (apply function arguments)
                 (wrap-result r1 r2))))
          (t
           (let ((decoded (mapcar (lambda (x) (guest-number->host client x)) arguments)))
             (if predicate-p
                 (apply function decoded)
                 (multiple-value-bind (r1 r2) (apply function decoded)
                   (wrap-result r1 r2))))))))))

(defun make-symbol-var-adapter (client name function)
  (lambda (symbol)
    (let* ((source (source-symbol client symbol))
           (constant (or (null source) (eq source t) (keywordp source))))
      (case name
        (symbol-value (if constant symbol (funcall function source)))
        (boundp (or constant (funcall function source)))
        (makunbound
         (when constant (error "Cannot unbind a constant"))
         (funcall function source) symbol)))))

(defparameter *primitive-adapter-table*
  (list
   (cons 'get-internal-real-time
         (lambda (client fn) (declare (ignore fn))
           (lambda () (host->guest-number client (get-internal-real-time)))))
   (cons '%report-time
         (lambda (client fn) (declare (ignore fn))
           (lambda (start)
             (format *trace-output* "~&Elapsed ~,3F seconds~%"
                     (/ (- (get-internal-real-time) (guest-number->host client start))
                        internal-time-units-per-second)))))
   (cons 'eql (lambda (client fn) (declare (ignore fn)) (lambda (a b) (guest-eql client a b))))
   (cons 'symbolp
         (lambda (client fn) (declare (ignore fn))
           (lambda (v) (or (null v) (eq v t) (eql (guest-kind client v) gm:+symbol+)))))
   (cons 'numberp (lambda (client fn) (declare (ignore fn)) (lambda (v) (guest-number-p client v))))
   (cons 'integerp (lambda (client fn) (declare (ignore fn)) (lambda (v) (guest-integer-p client v))))
   (cons 'fdefinition
         (lambda (client fn) (declare (ignore fn))
           (lambda (v) (clostrum:fdefinition client (language:environment client) (function-name client v)))))
   (cons '(setf fdefinition)
         (lambda (client fn) (declare (ignore fn))
           (lambda (v n)
             (setf (clostrum:fdefinition client (language:environment client) (function-name client n)) v))))
   (cons 'proclaim
         (lambda (client fn) (declare (ignore fn))
           (lambda (v) (language:proclaim-declaration client (declaration-syntax client v)))))
   (cons 'symbol-value (lambda (client fn) (make-symbol-var-adapter client 'symbol-value fn)))
   (cons 'boundp (lambda (client fn) (make-symbol-var-adapter client 'boundp fn)))
   (cons 'makunbound (lambda (client fn) (make-symbol-var-adapter client 'makunbound fn)))
   (cons '(setf symbol-value)
         (lambda (client fn)
           (lambda (value symbol)
             (let ((source (source-symbol client symbol)))
               (when (or (null source) (eq source t) (keywordp source))
                 (error "Cannot set a constant"))
               (funcall fn value source)))))
   (cons 'print
         (lambda (client fn) (declare (ignore fn))
           (lambda (value &optional (stream *standard-output*))
             (terpri stream) (write-guest client value stream) (write-char #\Space stream) value)))
   (cons 'error
         (lambda (client fn) (declare (ignore fn))
           (lambda (&rest arguments)
             (dolist (arg arguments) (write-guest client arg *error-output*) (terpri *error-output*))
             (error "Guest ERROR"))))))

(defun adapt-primitive (client name function)
  (cond
    ((member name *numeric-predicate-ops*)
     (make-numeric-primitive client function t nil))
    ((member name *numeric-two-value-ops*)
     (make-numeric-primitive client function nil t))
    ((member name *numeric-value-ops*)
     (make-numeric-primitive client function nil nil))
    (t
     (let ((entry (assoc name *primitive-adapter-table* :test #'equal)))
       (if entry
           (funcall (cdr entry) client function)
           function)))))

(defmethod (setf clostrum:fdefinition) :around (value (client guest-runtime) environment name)
  (call-next-method
   (if (functionp value)
       (function-record client (program-id client (adapt-primitive client name value) :primitive) nil nil)
       (language:check-value client value))
   client environment name))

;;; Cohesive guest primitive installers
(defun install-primitive-table (client table)
  (let ((env (language:environment client)))
    (dolist (entry table)
      (setf (clostrum:fdefinition client env (car entry)) (cdr entry)))))

(defun install-array-and-string-primitives (client)
  (install-primitive-table
   client
   (list
    (cons 'make-array
          (lambda (dimension &rest keys)
            (unless (evenp (length keys)) (error "Odd number of array options"))
            (let ((initial nil) (contents nil) (contents-p nil))
              (loop for (key value) on keys by #'cddr do
                (case (source-symbol client key)
                  (:initial-element (setf initial value))
                  (:initial-contents (setf contents value contents-p t))
                  (:element-type
                   (unless (or (eq value t)
                               (and (eql (guest-kind client value) gm:+symbol+)
                                    (member (source-symbol client value)
                                            '(single-float double-float float fixnum))))
                     (error "Unsupported array element-type")))
                  (otherwise (error "Unsupported array option"))))
              (if (not contents-p)
                  (make-vector client dimension initial)
                  (with-guest-roots client ((src contents) (vec nil))
                    (setf vec (make-vector client dimension nil))
                    (cond
                      ((or (null src) (language:cons-value-p client src))
                       (loop for tail = src then (language:cdr-value client tail)
                             for i from 0 below dimension
                             do (unless (language:cons-value-p client tail)
                                  (error "INITIAL-CONTENTS shorter than array dimension"))
                                (setf (vector-ref client vec i) (language:car-value client tail))))
                      ((eql (guest-kind client src) gm:+vector+)
                       (unless (= (vector-length client src) dimension)
                         (error "INITIAL-CONTENTS length mismatch"))
                       (dotimes (i dimension)
                         (setf (vector-ref client vec i) (vector-ref client src i))))
                      (t (error "Unsupported INITIAL-CONTENTS sequence")))
                    vec)))))
    (cons 'svref (lambda (array index) (vector-ref client array index)))
    (cons '(setf svref) (lambda (value array index) (setf (vector-ref client array index) value)))
    (cons 'aref (lambda (array index) (vector-ref client array index)))
    (cons '(setf aref) (lambda (value array index) (setf (vector-ref client array index) value)))
    (cons 'array-dimension
          (lambda (array axis) (unless (zerop axis) (error "Invalid axis")) (vector-length client array)))
    (cons 'vectorp
          (lambda (object) (or (eql (guest-kind client object) gm:+vector+)
                               (eql (guest-kind client object) gm:+string+))))
    (cons 'make-string
          (lambda (length &rest keys)
            (check-type length (integer 0))
            (unless (evenp (length keys)) (error "Odd number of string options"))
            (let ((initial #\Space))
              (loop for (key value) on keys by #'cddr do
                (unless (eq (source-symbol client key) :initial-element)
                  (error "Unsupported string option"))
                (setf initial value))
              (check-type initial character)
              (let ((string (allocate client gm:+string+ (+ 24 (* length 4)))))
                (setf (raw client string 16) length)
                (dotimes (i length string) (setf (string-ref client string i) initial))))))
    (cons 'char (lambda (string index) (string-ref client string index)))
    (cons '(setf char) (lambda (value string index) (setf (string-ref client string index) value)))
    (cons 'schar (lambda (string index) (string-ref client string index)))
    (cons '(setf schar) (lambda (value string index) (setf (string-ref client string index) value)))
    (cons 'char= (lambda (a b) (char= a b)))
    (cons 'string= (lambda (a b) (guest-string= client a b))))))

(defun install-symbol-and-predicate-primitives (client)
  (setf (aref (constant-names client) 0) (import-string client "NIL")
        (aref (constant-names client) 1) (import-string client "T"))
  (install-primitive-table
   client
   (list
    (cons 'symbol-name
          (lambda (symbol)
            (cond ((null symbol) (aref (constant-names client) 0))
                  ((eq symbol t) (aref (constant-names client) 1))
                  (t (field client (check-kind client symbol gm:+symbol+) 24)))))
    (cons 'symbol-package
          (lambda (symbol)
            (if (or (null symbol) (eq symbol t)) (import-package client (find-package :cl))
                (field client (check-kind client symbol gm:+symbol+) 32))))
    (cons 'functionp (lambda (object) (eql (guest-kind client object) gm:+function+)))
    (cons 'equal (lambda (a b) (guest-equal client a b)))
    (cons 'gensym
          (lambda (&optional (prefix "G"))
            (let* ((pfx (cond ((stringp prefix) prefix)
                              ((eql (guest-kind client prefix) gm:+string+)
                               (with-output-to-string (s)
                                 (dotimes (i (string-length client prefix))
                                   (write-char (string-ref client prefix i) s))))
                              (t "G")))
                   (n (incf (guest-gensym-counter client))))
              (import-symbol client (make-symbol (format nil "~A~D" pfx n))))))
    (cons 'gentemp
          (lambda (&optional (prefix "T"))
            (let* ((pfx (cond ((stringp prefix) prefix)
                              ((eql (guest-kind client prefix) gm:+string+)
                               (with-output-to-string (s)
                                 (dotimes (i (string-length client prefix))
                                   (write-char (string-ref client prefix i) s))))
                              (t "T")))
                   (n (incf (guest-gentemp-counter client))))
              (import-symbol client (make-symbol (format nil "~A~D" pfx n))))))
    (cons 'princ
          (lambda (value &optional (stream *standard-output*))
            (write-guest client value stream) value)))))

(defun install-numeric-primitives (client)
  (let ((env (language:environment client)))
    (clostrum:make-variable client env 'pi (make-guest-double-float client pi))
    (dolist (op '(ash logand logior logxor lognot))
      (setf (clostrum:fdefinition client env op) (fdefinition op))))
  (install-primitive-table
   client
   (list
    (cons 'rationalp (lambda (x) (guest-rational-p client x)))
    (cons 'floatp (lambda (x) (guest-float-p client x)))
    (cons 'realp (lambda (x) (guest-real-p client x)))
    (cons 'complexp (lambda (x) (guest-complex-p client x)))
    (cons 'numerator
          (lambda (x)
            (cond ((guest-ratio-p client x) (field client x 16))
                  ((guest-integer-p client x) x)
                  (t (error "Not a guest rational")))))
    (cons 'denominator
          (lambda (x)
            (cond ((guest-ratio-p client x) (field client x 24))
                  ((guest-integer-p client x) 1)
                  (t (error "Not a guest rational")))))
    (cons 'realpart
          (lambda (x)
            (cond ((guest-complex-p client x) (field client x 16))
                  ((guest-real-p client x) x)
                  (t (error "Not a guest number")))))
    (cons 'imagpart
          (lambda (x)
            (cond ((guest-complex-p client x) (field client x 24))
                  ((guest-single-float-p client x) (make-guest-single-float client 0.0f0))
                  ((guest-double-float-p client x) (make-guest-double-float client 0.0d0))
                  ((guest-real-p client x) 0)
                  (t (error "Not a guest number")))))
    (cons 'complex
          (lambda (re &optional (im 0))
            (host->guest-number client (complex (guest-number->host client re)
                                                (guest-number->host client im)))))
    (cons 'float
          (lambda (n &optional proto)
            (host->guest-number client
                                (if proto
                                    (float (guest-number->host client n)
                                           (guest-number->host client proto))
                                    (float (guest-number->host client n)))))))))

(defun parse-guest-hash-table-test (client designator)
  (let ((env (language:environment client)))
    (cond
      ((eql (guest-kind client designator) gm:+symbol+)
       (case (source-symbol client designator)
         (eq +ht-test-eq+)
         (eql +ht-test-eql+)
         (equal +ht-test-equal+)
         (otherwise (error "Unsupported MAKE-HASH-TABLE :TEST"))))
      ((eql (guest-kind client designator) gm:+function+)
       (cond
         ((eq designator (clostrum:fdefinition client env 'eq)) +ht-test-eq+)
         ((eq designator (clostrum:fdefinition client env 'eql)) +ht-test-eql+)
         ((eq designator (clostrum:fdefinition client env 'equal)) +ht-test-equal+)
         (t (error "Unsupported MAKE-HASH-TABLE :TEST"))))
      (t (error "Unsupported MAKE-HASH-TABLE :TEST")))))

(defun install-record-and-table-primitives (client)
  (install-primitive-table
   client
   (list
    (cons 'make-record (lambda (tag length &optional initial) (make-guest-record client tag length initial)))
    (cons 'record-p (lambda (x) (guest-record-p client x)))
    (cons 'record-tag (lambda (r) (guest-record-tag client r)))
    (cons 'record-length (lambda (r) (guest-record-length client r)))
    (cons 'record-ref (lambda (r i) (guest-record-ref client r i)))
    (cons '(setf record-ref) (lambda (v r i) (setf (guest-record-ref client r i) v)))
    (cons 'make-hash-table
          (lambda (&rest keys)
            (when (oddp (length keys))
              (error "Odd number of keyword arguments to MAKE-HASH-TABLE"))
            (let ((size 16)
                  (test +ht-test-eql+))
              (loop for (k v) on keys by #'cddr do
                (case (source-symbol client k)
                  (:size
                   (unless (and (guest-fixnum-p v) (>= v 0))
                     (error "MAKE-HASH-TABLE :SIZE must be a non-negative fixnum"))
                   (setf size v))
                  (:test
                   (setf test (parse-guest-hash-table-test client v)))
                  (otherwise nil)))
              (make-guest-hash-table client :size size :test test))))
    (cons 'hash-table-p (lambda (x) (guest-hash-table-p client x)))
    (cons 'hash-table-test (lambda (ht) (import-symbol client (guest-hash-table-test-symbol client ht))))
    (cons 'hash-table-count (lambda (ht) (guest-hash-table-count client ht)))
    (cons 'gethash (lambda (key ht &optional default) (guest-gethash client key ht default)))
    (cons '(setf gethash) (lambda (val key ht &optional default)
                            (setf (guest-gethash client key ht default) val)))
    (cons 'remhash (lambda (key ht) (guest-remhash client key ht)))
    (cons 'clrhash (lambda (ht) (guest-clrhash client ht)))
    (cons 'recv-inbox
          (lambda ()
            (let ((mb (svref (guest-mailbox client) 0)))
              (if mb (field client mb 16) (aref (guest-inbox client) 0))))))))

(defun install-guest-primitives (client)
  (install-array-and-string-primitives client)
  (install-symbol-and-predicate-primitives client)
  (install-numeric-primitives client)
  (install-record-and-table-primitives client)
  client)
