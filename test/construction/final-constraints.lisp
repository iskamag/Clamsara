;;;; Public construction must certify constraints against closed capacities.
(defpackage #:clamsara.construction.final-constraints.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-final-constraint-tests #:final-capacity-history))
(in-package #:clamsara.construction.final-constraints.test)

(defclass capacity-probe (component)
  ((initial-auxiliary :initarg :initial-auxiliary :reader initial-auxiliary)
   (limit :initarg :limit :reader capacity-limit)
   (initialized :initform 0 :accessor initialized)
   (activated :initform 0 :accessor activated)
   (payload :initform nil :accessor payload)))
(defclass capacity-plan (clamsara::semispace-plan)
  ((probe :initarg :probe :reader plan-probe)))
(defclass capacity-address (clamsara.construction.host-acquisition.test::observed-address)
  ((samples :initform (make-array 4 :initial-element 0) :reader samples)
   (sample-count :initform 0 :accessor sample-count)))
(defvar *capacity-tag* nil)
(defvar *retained-histories* nil)

(defmethod component-dependencies ((plan capacity-plan))
  (append (call-next-method) (list (plan-probe plan))))
(defmethod component-resources ((probe capacity-probe))
  (list (make-resource-contribution
         probe :final-capacity-probe :runtime-object-vector
         :minimum-physical-bytes 16 :logical-entry-bound 0
         :auxiliary-bytes (initial-auxiliary probe)
         :allocation-context :construction-only
         :exhaustion-action :reject-before-publication)))
(defmethod component-constraints ((probe capacity-probe))
  (list (make-construction-constraint
         probe :final-capacity-limit '((:resource :final-capacity-probe))
         :parameters (capacity-limit probe))))
(defmethod initialize-component ((probe capacity-probe) construction)
  (call-next-method)
  (incf (initialized probe))
  ;; A real owned primitive enters the resource's auxiliary inventory during
  ;; initialization; closing that manifest raises its final capacity receipt.
  (setf (payload probe) (make-array 8192 :element-type '(unsigned-byte 8)
                                  :initial-element 37))
  (clamsara::%register-resource-auxiliary construction :final-capacity-probe
                                         (payload probe))
  (values))
(defmethod activate-component :after ((probe capacity-probe) construction)
  (declare (ignore construction)) (incf (activated probe)) (values))
(defmethod clamsara::map-construction-auxiliary-storage :after
    ((address capacity-address) function)
  (funcall function (samples address)) (values))
(defmethod clamsara::%evaluate-construction-constraint
    ((address capacity-address) kind tagged-values parameter)
  (if (not (eq kind :final-capacity-limit))
      (call-next-method)
      (let* ((receipt (second (first tagged-values)))
             (total (+ (getf receipt :physical-bytes)
                       (getf receipt :auxiliary-bytes)))
             (index (sample-count address)))
        (check (< index (length (samples address))) "Unexpected constraint replay count")
        (setf (aref (samples address) index) total)
        (incf (sample-count address))
        ;; Only the closed, enlarged receipt triggers these nonlocal exits.
        (when (> total 8192)
          (case (clamsara.construction.host-acquisition.test::mode address)
            (:capacity-error
             (error (clamsara.construction.host-acquisition.test::original address)))
            (:capacity-throw
             (throw *capacity-tag* (values :capacity-original 57 address)))))
        (values (<= total parameter) t))))

(defun capacity-fixture (mode limit initial-auxiliary)
  (multiple-value-bind (plan clients address)
      (clamsara.construction.host-acquisition.test::host-fixture :normal)
    (let ((probe (make-instance 'capacity-probe :limit limit
                               :initial-auxiliary initial-auxiliary)))
      (change-class plan 'capacity-plan :probe probe)
      (change-class address 'capacity-address
                    :mode mode)
      (values plan clients address probe))))

(defun final-capacity-history (mode)
  (let* ((success-p (eq mode :positive))
         (initial-p (eq mode :initial-refusal))
         (limit (if success-p 65536 1024)))
    (multiple-value-bind (plan clients address probe)
        (capacity-fixture mode limit (if initial-p 4096 0))
      (let* ((*capacity-tag* (gensym)) (caught nil) (configuration nil)
             (outcome
               (handler-case
                   (multiple-value-list
                    (catch *capacity-tag*
                      (setf configuration (construct-plan plan clients))))
                 (error (condition) (setf caught condition)))))
        (when success-p
          (check (and configuration (null caught)
                      (= 1 (initialized probe)) (= 1 (activated probe))
                      (= 2 (sample-count address))
                      (< (aref (samples address) 0) (aref (samples address) 1))
                      (<= (aref (samples address) 1) limit))
                 "Successful construction did not certify final actual capacity")
          (check (eq :complete (shutdown-configuration configuration))
                 "Positive final-capacity configuration did not close"))
        (unless success-p
          ;; Old source publishes here after seeing only the smaller receipt.
          ;; Close that actual configuration before reporting the regression;
          ;; never erase an owner to make the assertion pass.
          (when configuration
            (let ((entry (find :final-capacity-probe
                               (clamsara::%configuration-capacity-account configuration)
                               :key #'clamsara::%capacity-account-entry-identity)))
              (format t "~&FINAL-CAPACITY ERRONEOUS-PUBLICATION initial=~D final=~D limit=~D~%"
                      (aref (samples address) 0)
                      (+ (clamsara::%capacity-account-entry-physical-bytes entry)
                         (clamsara::%capacity-account-entry-auxiliary-bytes entry))
                      limit))
            (check (eq :complete (shutdown-configuration configuration))
                   "Erroneously published baseline configuration did not close"))
          (check (null configuration)
                 "Published configuration ignored its false final capacity constraint")
          (check (zerop (activated probe)) "Rejected capacity activated a component")
          (check (= (initialized probe) (if initial-p 0 1))
                 "Wrong initialization boundary for resource constraint")
          (if (eq mode :capacity-throw)
              (check (and (null caught)
                          (equal outcome (list :capacity-original 57 address)))
                     "Final solver THROW lost original values")
              (check (and (typep caught 'clamsara::construction-rejected)
                          (eq (clamsara::construction-rejection-reason caught)
                              (if (eq mode :capacity-error)
                                  :constraint-solver-signaled
                                  :construction-constraint-false))
                          (or (not (eq mode :capacity-error))
                              (eq (clamsara::construction-rejection-cause caught)
                                  (clamsara.construction.host-acquisition.test::original address))))
                     "Final constraint rejection lost its reason/original condition"))
          (let* ((construction
                   (clamsara.construction.host-acquisition.test::host-construction address))
                 (cfg (clamsara::construction-configuration construction)))
            (check (and construction
                        (eq :released (clamsara::%context-state construction))
                        (not (eq :published (clamsara::%configuration-state cfg)))
                        (null (clamsara::%simulator-active-layout address))
                        (loop for state being the hash-values of
                              (clamsara::%context-resources construction)
                              always (clamsara::%resource-state-released-p state)))
                   "Final capacity failure lost real resource/layout cleanup")))
        (when (payload probe)
          (check (and (= 8192 (length (payload probe)))
                      (= 37 (aref (payload probe) 0)))
                 "Test discarded or altered the genuine owned auxiliary payload"))
        (format t "~&FINAL-CAPACITY ~S samples=~S initialized=~D activated=~D~%"
                mode (subseq (samples address) 0 (sample-count address))
                (initialized probe) (activated probe))
        (push (list plan clients address probe caught outcome) *retained-histories*)
        t))))

(defun run-final-constraint-tests ()
  (clamsara.construction.host-acquisition.test::with-host-methods
   (lambda ()
     (dolist (mode '(:initial-refusal :final-refusal :capacity-error
                    :capacity-throw :positive))
       (final-capacity-history mode))
     (format t "~&FINAL-CAPACITY 5 actual public-construction histories PASS~%")
     t)))
