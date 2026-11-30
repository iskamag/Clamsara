(defpackage #:clamsara.storage-audit
  (:use #:cl)
  (:export #:retained-bytes #:check-budget #:budget-report
           #:budget-heap #:budget-auxiliary #:budget-reserve #:budget-stack
           #:budget-overhead #:budget-within-limit-p))
(in-package #:clamsara.storage-audit)

;;; Cold SBCL diagnostic. Counts actual instance/slot-vector and array backing,
;;; not logical bit counts. It never runs in allocation or collection.
(defun retained-bytes (&rest roots)
  #-sbcl (declare (ignore roots))
  #-sbcl (error "Physical retained-size audit requires an implemented host adapter")
  #+sbcl
  (let ((seen (make-hash-table :test 'eq)) (bytes 0) (pending (copy-list roots)))
    (loop while pending do
      (let ((object (pop pending)))
        (unless (or (null object) (symbolp object) (typep object 'fixnum)
                    (characterp object) (gethash object seen))
          (setf (gethash object seen) t)
          (incf bytes (sb-ext:primitive-object-size object))
          (typecase object
            (cons (push (car object) pending) (push (cdr object) pending))
            (standard-object
             ;; SBCL stores ordinary CLOS slots in a separate vector.
             ;; Charge it once as well as the instance wrapper.
             (push (sb-pcl::std-instance-slots object) pending))
            (simple-vector
             (map nil (lambda (value)
                        (unless (or (symbolp value) (typep value 'fixnum) (characterp value))
                          (push value pending))) object))
            ((simple-array * (*)) nil)
            (t (error "No physical retained-size rule for ~S" (type-of object)))))))
    bytes))

(defstruct (budget-report (:conc-name budget-))
  heap auxiliary reserve stack overhead within-limit-p)

(defun check-budget (heap auxiliary &key (reserve 0) (stack 0))
  "Check the strict two-percent budget. HEAP excludes dedicated reserve.
AUXILIARY includes retained metadata/objects/headers and peak nonstack scratch.
RESERVE and actual peak STACK bytes are charged, never added to HEAP.
This arithmetic consumes measured/bounded inputs; it does not discover them."
  (unless (and (integerp heap) (plusp heap)
               (every (lambda (n) (and (integerp n) (not (minusp n))))
                      (list auxiliary reserve stack)))
    (error "Budget requires positive heap and nonnegative byte charges"))
  (let* ((overhead (+ auxiliary reserve stack)) (passes (<= (* overhead 50) heap))
         (report (make-budget-report :heap heap :auxiliary auxiliary :reserve reserve
                                     :stack stack :overhead overhead :within-limit-p passes)))
    (values report passes)))
