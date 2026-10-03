;;;; Independent paper-v14 acceptance tests for concrete metadata stores.
;;;; Load after construction protocol/records, client metadata, and
;;;; src/metadata/metadata.lisp. These exercise externally stated effects.

(defpackage #:clamsara.acceptance.metadata
  (:use #:cl #:clamsara)
  (:export #:run-metadata-safety-acceptance))
(in-package #:clamsara.acceptance.metadata)

(defun check (value control &rest arguments)
  (unless value
    (error "v14 metadata acceptance failure: ~?" control arguments))
  t)

(defclass acceptance-resource-context ()
  ((handles :initform (make-hash-table :test #'eq)
            :reader acceptance-resource-handles)))
(defmethod construction-resource
    ((context acceptance-resource-context) identity)
  (let* ((table (acceptance-resource-handles context))
         (present (nth-value 1 (gethash identity table)))
         (handle (gethash identity table))
         (capacity (clamsara::storage-capacity identity)))
    (unless present
      (setf handle
            (cond ((typep identity 'clamsara::packed-bit-storage)
                   (make-array capacity :element-type 'bit :initial-element 0))
                  ((typep identity 'clamsara::side-forwarding)
                   (make-array capacity :initial-element nil))
                  (t (make-array capacity :initial-element 0)))
            (gethash identity table) handle))
    (values handle t
            (+ (clamsara::%storage-bytes identity) 16)
            capacity 16)))

(defun make-domain ()
  (clamsara::make-metadata-domain
   :base 4096 :limit 4160 :granularity 16))
(defun initialize-side (class)
  (let ((value (make-instance class :domain (make-domain))))
    (initialize-component value (make-instance 'acceptance-resource-context))
    value))

(defclass acceptance-field-model ()
  ((values :initform (make-hash-table :test #'equal)
           :reader acceptance-field-values)
   (legal :initarg :legal :initform '(0 1) :reader acceptance-field-legal)
   (operations :initarg :operations :initform '(:read :write :cas)
               :reader acceptance-field-operations)
   (orders :initarg :orders :initform '(:relaxed)
           :reader acceptance-field-orders)))
(defmethod describe-metadata-field-offer
    ((model acceptance-field-model) field)
  (values field 1 (acceptance-field-legal model)
          (acceptance-field-operations model) (acceptance-field-orders model)
          '(:acceptance-object) nil :clear :preserve))
(defmethod field-read ((model acceptance-field-model) field key)
  (gethash (list field key) (acceptance-field-values model) 0))
(defmethod field-cell-identity ((model acceptance-field-model) field key)
  (values (acceptance-field-values model) field key))
(defmethod field-write ((model acceptance-field-model) field key value)
  (setf (gethash (list field key) (acceptance-field-values model)) value))
(defmethod field-cas ((model acceptance-field-model) field key old new)
  (let ((observed (field-read model field key)))
    (if (eql observed old)
        (progn (field-write model field key new) (values observed t))
        (values observed nil))))

(defun make-inline (&optional (model (make-instance 'acceptance-field-model)))
  (let ((value (make-instance 'inline-marks :domain (make-domain)
                              :model model :field :marks)))
    (initialize-component value (make-instance 'acceptance-resource-context))
    value))

(defun metadata-condition-p (thunk &optional class)
  (handler-case (progn (funcall thunk) nil)
    (clamsara::metadata-error (condition)
      (and (or (null class) (typep condition class)) condition))))

(defun test-two-side-representations ()
  (dolist (class '(side-marks clamsara::scalar-side-marks))
    (let ((marks (initialize-side class)))
      (check (= 0 (metadata-set-bit marks 4112))
             "~S first set did not return zero" class)
      (check (= 1 (metadata-set-bit marks 4112))
             "~S repeated set did not return one" class)
      (metadata-transfer marks 4112 marks 4128)
      (check (and (= 1 (metadata-ref marks 4112))
                  (= 1 (metadata-ref marks 4128)))
             "~S transfer cleared source or missed destination" class)
      (metadata-reset-range marks (cons 4096 4160))
      (check (= 0 (metadata-fold marks (cons 4096 4160) #'+ 0))
             "~S reset did not establish defaults" class)))
  t)

(defun test-empty-range-at-exact-limit ()
  ;; The paper explicitly admits END equal to a short/exact bound limit, and an
  ;; empty valid range visits nothing. LIMIT is not a scalar key.
  (let ((marks (initialize-side 'side-marks))
        (called nil))
    (check (eq :initial
               (metadata-fold marks (cons 4160 4160)
                              (lambda (value accumulator)
                                (declare (ignore value accumulator))
                                (setf called t)
                                :wrong)
                              :initial))
           "empty limit range changed fold result")
    (check (not called) "empty limit range invoked callback")
    (check (eq marks (metadata-reset-range marks (cons 4160 4160)))
           "empty reset did not return metadata"))
  t)

(defun test-invalid-range-preflight ()
  (let ((marks (initialize-side 'side-marks))
        (called nil))
    (metadata-set-bit marks 4112)
    (check (metadata-condition-p
            (lambda ()
              (metadata-fold marks (cons 4096 4113)
                             (lambda (value accumulator)
                               (declare (ignore value accumulator))
                               (setf called t)) nil))
            'clamsara::metadata-key-error)
           "misaligned bulk range did not reject")
    (check (and (not called) (= 1 (metadata-ref marks 4112)))
           "invalid bulk range called back or mutated state"))
  t)

(defun test-fold-callback-cannot-mutate-traversed-metadata ()
  (let ((marks (initialize-side 'side-marks)))
    (check (metadata-condition-p
            (lambda ()
              (metadata-fold marks (cons 4096 4112)
                             (lambda (value accumulator)
                               (declare (ignore value accumulator))
                               (metadata-set marks 4096 1)
                               nil)
                             nil))
            'clamsara::metadata-operation-error)
           "mutating fold callback was not rejected")
    (check (= 0 (metadata-ref marks 4096))
           "rejected fold callback left forbidden metadata mutation"))
  t)

(defun test-project-reducer-cannot-mutate-either-input ()
  (let ((source (initialize-side 'side-marks))
        (destination (initialize-side 'side-marks)))
    (check (metadata-condition-p
            (lambda ()
              (metadata-project source destination
                                (lambda (source-value destination-value)
                                  (declare (ignore source-value destination-value))
                                  (metadata-set source 4096 1)
                                  0)))
            'clamsara::metadata-operation-error)
           "mutating projection reducer was not rejected")
    (check (and (= 0 (metadata-ref source 4096))
                (= 0 (metadata-ref destination 4096)))
           "rejected projection reducer changed source or destination"))
  t)

(defun test-inline-interior-address-selects-containing-cell ()
  (let ((marks (make-inline)))
    (metadata-set marks 4113 1)
    (check (= 1 (metadata-ref marks 4112))
           "interior inline key did not select canonical containing cell")
    (check (= 1 (metadata-ref marks 4113))
           "interior inline read did not select containing cell"))
  t)

(defun test-inline-offer-must-prove-required-operations ()
  (let* ((model (make-instance 'acceptance-field-model
                               :legal nil :operations nil :orders nil))
         (marks (make-inline model)))
    ;; NIL capability sets prove no admitted legal value/operation/order. The
    ;; consumer cannot interpret missing evidence as wildcard support.
    (check (metadata-condition-p
            (lambda () (validate-component marks nil))
            'clamsara::metadata-invalid)
           "inline provider with no declared capabilities was admitted"))
  t)

(defun test-transfer-and-alias-preflight ()
  (let ((marks (initialize-side 'side-marks)))
    (metadata-set-bit marks 4096)
    (check (metadata-condition-p
            (lambda () (metadata-transfer marks 4096 marks 4096))
            'clamsara::metadata-alias-error)
           "same-cell transfer did not reject")
    (check (= 1 (metadata-ref marks 4096))
           "rejected same-cell transfer changed source"))
  t)

(defun test-projection-nested-guard-does-not-pin-other-input ()
  (let ((source (initialize-side 'side-marks))
        (destination (initialize-side 'side-marks)))
    (metadata-fold destination (cons 4096 4112)
                   (lambda (value accumulator)
                     (declare (ignore value))
                     (check (metadata-condition-p
                             (lambda () (metadata-project source destination #'logior))
                             'clamsara::metadata-operation-error)
                            "Projection entered a traversed destination")
                     ;; Rejecting the second input cannot pin the first input.
                     (metadata-set source 4096 1)
                     accumulator) nil)
    (metadata-set destination 4096 1))
  t)

(defun test-projection-invalid-result-keeps-only-earlier-updates ()
  (let ((source (initialize-side 'side-marks))
        (destination (initialize-side 'side-marks))
        (calls 0))
    (check (metadata-condition-p
            (lambda ()
              (metadata-project source destination
                                (lambda (sv dv)
                                  (declare (ignore sv dv))
                                  (incf calls)
                                  (if (= calls 1) 1 2)))))
           "Invalid projection result reported completion")
    (check (and (= calls 2) (= 1 (metadata-ref destination 4096))
                (= 0 (metadata-ref destination 4112)))
           "Projection failure violated scalar-update boundary")
    ;; The failed traversal releases both guards.
    (metadata-set source 4096 1)
    (metadata-set destination 4112 1))
  t)

(defun test-traversal-and-retirement-do-not-allocate ()
  #+sbcl
  (let* ((source (initialize-side 'side-marks))
         (destination (initialize-side 'side-marks))
         (range (cons 4096 4160))
         (owned-range (clamsara::%full-range source)))
    (flet ((one-round ()
             (metadata-set source 4096 1)
             (metadata-fold source range #'+ 0)
             (metadata-map-present source range #'values)
             (metadata-project source destination #'logior)
             (marks-retire source)
             (marks-retire destination)))
      (dotimes (i 2048) (one-round))
      (sb-ext:gc :full t)
      (sb-sys:without-gcing
        (dotimes (i 2048) (one-round))
        (let ((before (sb-ext:get-bytes-consed)))
          (dotimes (i 256) (one-round))
          (check (zerop (- (sb-ext:get-bytes-consed) before))
                 "Metadata traversal/retirement allocated ~D warm bytes"
                 (- (sb-ext:get-bytes-consed) before))))
      (check (eq owned-range (clamsara::%full-range source))
             "Mark retirement replaced its preprovided range")))
  t)

;;; These field names are real aliases of one bit plane, not EQ offer tokens.
(defclass alias-field-model ()
  ((cells :initform (make-array 4 :initial-element 0) :reader alias-field-cells)))
(defun alias-field-bit (field)
  (ecase field ((:left :right) 0) (:neighbor 1)))
(defun alias-field-index (key)
  (unless (and (integerp key) (<= 4096 key) (< key 4160)
               (zerop (mod (- key 4096) 16)))
    (error 'clamsara::metadata-key-error :key key :fact :invalid-field-key))
  (/ (- key 4096) 16))
(defmethod describe-metadata-field-offer ((model alias-field-model) field)
  (declare (ignore model))
  (alias-field-bit field)
  (values field 1 '(0 1) '(:read :write :cas) '(:relaxed) '(:alias-object)
          (case field (:left '(:right)) (:right '(:left))) :clear :preserve))
(defmethod field-cell-identity ((model alias-field-model) field key)
  (values (alias-field-cells model) (alias-field-bit field) (alias-field-index key)))
(defmethod field-read ((model alias-field-model) field key)
  (if (logbitp (alias-field-bit field) (aref (alias-field-cells model) (alias-field-index key))) 1 0))
(defmethod field-write ((model alias-field-model) field key value)
  (unless (or (eql value 0) (eql value 1)) (error "Invalid alias bit"))
  (let* ((index (alias-field-index key)) (mask (ash 1 (alias-field-bit field)))
         (old (aref (alias-field-cells model) index)))
    (setf (aref (alias-field-cells model) index)
          (if (zerop value) (logandc2 old mask) (logior old mask))))
  value)
(defmethod field-cas ((model alias-field-model) field key old new)
  (unless (or (eql new 0) (eql new 1)) (error "Invalid alias bit"))
  (let ((observed (field-read model field key)))
    (if (eql old observed)
        (progn (field-write model field key new) (values observed t))
        (values observed nil))))

(defun test-offered-physical-alias-preflight ()
  (let* ((model (make-instance 'alias-field-model))
         (left (make-instance 'inline-marks :domain (make-domain) :model model :field :left
                              :keys '(4096 4112 4128 4144)))
         (right (make-instance 'inline-marks :domain (make-domain) :model model :field :right
                               :keys '(4096 4112 4128 4144)))
         (context (make-instance 'acceptance-resource-context)))
    (initialize-component left context) (initialize-component right context)
    (validate-component left nil) (validate-component right nil)
    (metadata-set-bit left 4112)
    (field-write model :neighbor 4112 1)
    (check (metadata-condition-p (lambda () (metadata-transfer left 4112 right 4112))
                                'clamsara::metadata-alias-error)
           "Different field offers hid the same physical cell")
    (check (metadata-condition-p (lambda () (metadata-project left right #'logior))
                                'clamsara::metadata-alias-error)
           "Projection admitted aliased field planes")
    (check (and (= 1 (metadata-ref left 4112)) (= 1 (field-read model :neighbor 4112)))
           "Alias preflight changed source or neighbor")
    (metadata-transfer left 4112 right 4128)
    (check (and (= 1 (metadata-ref left 4112)) (= 1 (metadata-ref right 4128))
                (= 1 (field-read model :neighbor 4112)))
           "Distinct cell transfer lost source or neighbor"))
  t)

(defclass late-invalid-default (side-marks) ())
(defmethod metadata-default-value ((marks late-invalid-default) key)
  (declare (ignore marks)) (if (eql key 4128) 2 0))
(defun test-complete-dense-logical-coverage ()
  (let ((marks (initialize-side 'side-marks)))
    ;; Corrupt logical interpretation after a valid construction, so the
    ;; admission check itself must inspect the later cell.
    (change-class marks 'late-invalid-default)
    (check (metadata-condition-p (lambda () (validate-component marks nil))
                                'clamsara::metadata-invalid)
           "First-key validation hid a later invalid logical default"))
  t)

(defclass default-one-bits (bit-metadata packed-bit-storage) ())
(defmethod metadata-default-value ((bits default-one-bits) key) (declare (ignore bits key)) 1)
(defmethod metadata-value-valid-p ((bits default-one-bits) key value)
  (declare (ignore bits key)) (or (eql value 0) (eql value 1)))
(defmethod metadata-value-equal-p ((bits default-one-bits) key a b)
  (declare (ignore bits key)) (eql a b))
(defmethod metadata-reset ((bits default-one-bits) key) (metadata-set bits key 1))
(defun test-storage-initializes-logical-defaults ()
  (let ((bits (initialize-side 'default-one-bits)))
    (validate-component bits nil)
    (check (= 4 (metadata-fold bits '(4096 . 4160) #'+ 0))
           "Packed storage ignored the logical role's default")
    (metadata-clear-bit bits 4112)
    (check (= 0 (metadata-ref bits 4112)) "Bit clear lost its own semantics")
    (metadata-reset bits 4112)
    (check (= 1 (metadata-ref bits 4112)) "Role reset did not restore its default"))
  t)

(defun call-test (name function failures)
  (handler-case (progn (funcall function) failures)
    (error (condition) (acons name condition failures))))

(defun run-metadata-safety-acceptance ()
  (let ((failures nil))
    (setf failures (call-test :logical-initialization
                              #'test-storage-initializes-logical-defaults failures)
          failures (call-test :offered-physical-alias
                              #'test-offered-physical-alias-preflight failures)
          failures (call-test :complete-dense-logical-coverage
                              #'test-complete-dense-logical-coverage failures)
          failures (call-test :nested-projection-guard
                              #'test-projection-nested-guard-does-not-pin-other-input failures)
          failures (call-test :partial-projection-failure
                              #'test-projection-invalid-result-keeps-only-earlier-updates failures)
          failures (call-test :bounded-traversal-storage
                              #'test-traversal-and-retirement-do-not-allocate failures)
          failures (call-test :two-side-representations
                              #'test-two-side-representations failures)
          failures (call-test :empty-limit-range
                              #'test-empty-range-at-exact-limit failures)
          failures (call-test :invalid-range-preflight
                              #'test-invalid-range-preflight failures)
          failures (call-test :fold-callback-guard
                              #'test-fold-callback-cannot-mutate-traversed-metadata
                              failures)
          failures (call-test :projection-callback-guard
                              #'test-project-reducer-cannot-mutate-either-input
                              failures)
          failures (call-test :inline-interior
                              #'test-inline-interior-address-selects-containing-cell
                              failures)
          failures (call-test :inline-capability-proof
                              #'test-inline-offer-must-prove-required-operations
                              failures)
          failures (call-test :transfer-preflight
                              #'test-transfer-and-alias-preflight failures))
    (when failures
      (error "v14 metadata acceptance failures: ~{~S: ~A~^; ~}"
             (loop for (name . condition) in (nreverse failures)
                   append (list name condition))))
    (values t :complete)))
