(in-package #:clamsara.maclina)

;;; Hosted test composition; the VM adapter accepts an already bound collector.
(defclass measured-family ()
  ((minors :initform 0 :reader minor-count)
   (majors :initform 0 :reader major-count)))
(defmethod collect-body :around ((family measured-family) roots)
  (let ((majors (major-count family)))
    (multiple-value-prog1 (call-next-method)
      (when (= majors (major-count family)) (incf (slot-value family 'minors))))))
(defmethod collect-major-body :before ((family measured-family) roots)
  (declare (ignore roots)) (incf (slot-value family 'majors)))
(defclass measured-generation (measured-family full-copying-generation) ())
(defclass measured-genimmix (measured-family genimmix) ())

(defun make-cons-runtime (&key (collector :generation) (nursery-pairs 128) (mature-pairs 1024)
                         (client-class 'runtime)
                         (stack-size 65536) (root-capacity 131072))
  (unless (and (typep nursery-pairs '(integer 1)) (typep mature-pairs '(integer 1)))
    (error "Heap capacities must be positive pair counts"))
  (let* ((domain (make-hosted-domain :class 'lisp-domain))
         (young (* nursery-pairs 16))
         (old-base (ecase collector (:generation (* young 3)) (:genimmix young)))
         (end (+ old-base (* mature-pairs 16)))
         (memory (make-lisp-memory domain end))
         (eden (make-bounded-bump-allocator memory 0 young 16))
         (family
           (ecase collector
             (:generation
              (let* ((a (make-bounded-bump-allocator memory young (* young 2) 16))
                     (b (make-bounded-bump-allocator memory (* young 2) old-base 16))
                     (mature (make-pool-allocator memory old-base end 16))
                     (cards (make-object-cards mature)))
                (bind-object-cards memory cards)
                (change-class (make-full-copying-generation eden a b mature cards)
                              'measured-generation)))
             (:genimmix
              (let* ((mature (make-immix-allocator memory old-base end :block-size 256 :line-size 64))
                     (barrier (make-immix-block-barrier mature)))
                (bind-write-barrier memory barrier)
                (change-class (make-genimmix eden mature barrier) 'measured-genimmix)))))
         (client (make-client family memory :class client-class
                             :stack-size stack-size :root-capacity root-capacity)))
    client))
