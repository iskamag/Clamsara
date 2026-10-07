;;;; Actual object-owner queries, reuse and pre-load barriers through both ABIs.
(defpackage #:clamsara.runtime.location-identity.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-location-identity-tests #:run-location-query-allocation-rounds))
(in-package #:clamsara.runtime.location-identity.test)

(defun rejected-p (function)
  (handler-case (progn (funcall function) nil) (error () t)))
(defun configure-model (model)
  ;; One opaque ID in four roles: only the strength-tagged key is exact.
  (make-object-kind-description
   model :location-holder :size-rule 48 :alignment-rule 16 :strong-layout '(:same)
   :weak-descriptions
   (vector (make-weak-location-description
            model (if (typep model 'clamsara::host-object-model)
                      (clamsara::make-host-slot-description :identity :same :offset 8)
                      :same) :object :cleared))
   :ephemeron-descriptions
   (vector (make-ephemeron-description
            model (if (typep model 'clamsara::host-object-model)
                      (clamsara::make-host-ephemeron-location-description
                       :identity :same :key-offset 16 :value-offset 24)
                      :same) t :cleared-key :cleared-value)))
  (when (typep model 'clamsara::host-object-model)
    (make-object-kind-description
     model :location-numeric :alignment-rule 16
     :size-rule (clamsara::make-host-variable-size-rule
                 :header-bytes 16 :element-bytes 8 :minimum-elements 2
                 :maximum-elements 2 :element-kind :numeric))))
(defun word-offer () (clamsara.word-model:make-word-object-model :max-object-bytes 128))
(defun allocate-holder (world)
  (multiple-value-bind (object status reason)
      (allocate-object (world-context world) :location-holder 48 16
                       (object-kind-descriptor (world-model world) :location-holder))
    (check (eq status :allocated) "Holder allocation: ~S/~S" status reason) object))
(defun description (model location address strength identity &optional generation)
  (multiple-value-bind (source incarnation role key) (describe-reference-location model location)
    (unless (and (= source address) (typep incarnation '(integer 0 #.most-positive-fixnum))
                 (or (null generation) (= incarnation generation))
                 (eq role strength) (eql identity key))
      (error "Wrong protected source/descriptor identity"))
    incarnation))
(defun map-holder (model holder function)
  (map-reference-locations model holder
    (lambda (id loc) (funcall function :strong id loc 0)))
  (map-weak-descriptors model holder
    (lambda (id loc clear) (declare (ignore clear)) (funcall function :weak id loc 8)))
  (map-ephemeron-descriptors model holder
    (lambda (id key value clear-p ck cv)
      (declare (ignore clear-p ck cv))
      (funcall function :ephemeron-key id key 16)
      (funcall function :ephemeron-value id value 24)))
  (values))

;; Observe real primaries, sharing the existing two-event observation path.
(defmethod load-reference :before
    ((model clamsara.word-model::bound-word-object-model) loc &optional order)
  (declare (ignore model loc order))
  (when clamsara.quality.support::*reference-operation-observer*
    (funcall clamsara.quality.support::*reference-operation-observer* :load)))
(defmethod store-reference-raw :before
    ((model clamsara.word-model::bound-word-object-model) loc value &optional order)
  (declare (ignore model loc value order))
  (when clamsara.quality.support::*reference-operation-observer*
    (funcall clamsara.quality.support::*reference-operation-observer* :store)))

(defun owner-history (factory starts)
  (with-quality-world (world :algorithm :marksweep :object-starts starts
                             :model-factory factory :configure-model #'configure-model)
    (with-quality-world (foreign :algorithm :marksweep :model-factory factory)
      (let* ((model (world-model world)) (holder (allocate-holder world))
             (address (reference-address model holder)) (generation nil)
             (handle nil) (escaped nil) (calls 0) (raw-operations 0)
             (clamsara.quality.support::*reference-operation-observer*
               (lambda (operation) (declare (ignore operation)) (incf raw-operations))))
        (unwind-protect
             (progn
        (map-holder model holder
          (lambda (strength id location offset)
            (let ((actual (description model location address strength id generation)))
              (unless generation (setf generation actual)))
            (check (= (+ address offset) (clamsara::reference-location-object-address model location))
                   "Field address confused with source address")
            (check (rejected-p (lambda () (describe-reference-location (world-model foreign) location)))
                   "Foreign owner accepted live borrow")
            (incf calls)
            (when (eq strength :strong)
              ;; Even an active borrow fails if its authoritative start disappears.
              (let ((map (space-object-start-map (world-space world))))
                (metadata-reset map address)
                (unwind-protect
                     (check (rejected-p (lambda () (describe-reference-location model location)))
                            "Absent authoritative start accepted")
                  (metadata-set map address 1)))
              (setf escaped location)
              (multiple-value-bind (made status reason)
                  (make-reference-location-handle
                   model (reference-from-start model (world-space world) address) location)
                (check (and made (eq :complete status) (null reason)) "Key cannot make handle")
                (setf handle made)))))
        (check (= calls 4) "Missing descriptor role")
        (check (zerop raw-operations) "Description performed a reference operation")
        ;; Escapes are deliberately invalid test inputs, never index storage.
        (check (rejected-p (lambda () (describe-reference-location model escaped))) "Expired borrow accepted")
        (check (rejected-p (lambda () (describe-reference-location model nil))) "Nonlocation accepted")
        (check (rejected-p (lambda () (describe-reference-location
                                     model (simulator-root-location (world-root-provider world) 0))))
               "Root-provider location treated as object field")
        (check (eq :present (call-with-reference-location
                             model handle
                             (lambda (loc) (description model loc address :strong :same generation))))
               "Resolver query lost identity")
        (multiple-value-bind (stage bytes) (copy-object-to-staging model holder 16384 128)
          (unwind-protect
               (progn
          (check (= bytes 48) "Stage size")
          (flet ((reject-stage (loc)
                   (check (rejected-p (lambda () (describe-reference-location model loc)))
                          "Staged borrow accepted as ordinary source")
                   (check (rejected-p (lambda () (clamsara::reference-location-object-address model loc)))
                          "Staged field address accepted")))
            (map-staged-reference-locations model stage
              (lambda (id loc) (declare (ignore id)) (reject-stage loc)))
            (map-staged-weak-descriptors model stage
              (lambda (id loc clear) (declare (ignore id clear)) (reject-stage loc)))
            (map-staged-ephemeron-descriptors model stage
              (lambda (id key value clear-p ck cv)
                (declare (ignore id clear-p ck cv)) (reject-stage key) (reject-stage value)))))
            (check (equal '(:released :complete nil)
                          (multiple-value-list (release-staged-object model stage)))
                   "Identity fixture did not release its exact stage")))
        (when (typep model 'clamsara::host-object-model)
          (multiple-value-bind (numeric status reason)
              (allocate-object (world-context world) :location-numeric 32 16
                               (object-kind-descriptor model :location-numeric))
            (check (eq :allocated status) "Numeric allocation: ~S/~S" status reason)
            (clamsara::%call-with-simulator-array-element
             model numeric 0 (lambda (loc)
                               (check (rejected-p (lambda () (describe-reference-location model loc)))
                                      "Numeric payload treated as managed field")))))
        ;; Description/handle ownership must not keep the actual source alive.
        (check (eq :complete (cycle-result-status (collect-world world))) "Source death failed")
        (check (eq :stale (call-with-reference-location model handle #'values)) "Handle rooted source")
        (let ((replacement (allocate-holder world)))
          (check (= address (reference-address model replacement)) "Fixture did not reuse actual start")
          (map-reference-locations model replacement
            (lambda (id loc)
              (check (> (description model loc address :strong id) generation) "Incarnation aliased")))
          (check (eq :stale (call-with-reference-location model handle #'values)) "Old handle resolved new source")))
          (when handle
            (check (equal '(:released :complete nil)
                          (multiple-value-list (release-reference-location-handle model handle)))
                   "Identity fixture did not release its exact location handle")))))))

(defun movement-history (factory)
  (with-quality-world (world :model-factory factory :configure-model #'configure-model)
    (let* ((model (world-model world)) (holder (allocate-holder world))
           (address (reference-address model holder)) (handle nil))
      (unwind-protect
           (progn
      (map-reference-locations model holder
        (lambda (id loc)
          (description model loc address :strong id)
          (setf handle (make-reference-location-handle model holder loc))))
      (set-world-root world 0 holder)
      (check (eq :complete (cycle-result-status (collect-world world))) "Move failed")
      (let* ((moved (read-world-root world 0)) (new-address (reference-address model moved)))
        (check (/= address new-address) "Fixture did not move source")
        (map-holder model moved
          (lambda (strength id loc offset)
            (declare (ignore offset))
            ;; Different starts may have equal generation integers: use the tuple.
            (description model loc new-address strength id)))
        (check (eq :stale (call-with-reference-location model handle #'values)) "Old handle mutated")))
        (when handle
          (check (equal '(:released :complete nil)
                        (multiple-value-list (release-reference-location-handle model handle)))
                 "Movement fixture did not release its exact old handle"))))))

(defclass query-rule (clamsara.quality.barrier-history::rule) ())
(defvar *query-count* 0)
(defvar *query-address* nil)
(defvar *query-loads* 0)
(defvar *query-stores* 0)
(defmethod barrier-contribution-admit :before ((rule query-rule) token context operation location)
  (declare (ignore rule token operation))
  (when *query-address*
    (check (zerop *query-loads*) "Source query ran after raw load")
    (description (configuration-object-model (clamsara::%context-configuration context))
                 location *query-address* :strong :left)
    (incf *query-count*)))
(defun pre-load-history (factory)
  (let* ((clamsara.quality.barrier-history::*events* (make-array 1024))
         (clamsara.quality.barrier-history::*event-count* 0)
         (clamsara.quality.barrier-history::*rules*
           (list (make-instance 'query-rule :name :query-read :events '(:read))
                 (make-instance 'query-rule :name :query-write :events '(:store :cas))))
         (world (clamsara.quality.barrier-history::make-review-world :model-factory factory)))
    (unwind-protect
         (let* ((source (allocate-node world 10)) (old (allocate-node world 11))
                (new (allocate-node world 12)) (model (world-model world)))
           (dolist (operation '(:read :store :match :mismatch))
             (set-node-slot world source 1 old)
             (let ((*query-address* (reference-address model source))
                   (*query-count* 0) (*query-loads* 0) (*query-stores* 0)
                   (clamsara.quality.support::*reference-operation-observer*
                     (lambda (op) (ecase op (:load (incf *query-loads*)) (:store (incf *query-stores*))))))
               (multiple-value-bind (a b c)
                   (clamsara.quality.barrier-history::invoke world source operation old new)
                 (check (ecase operation
                          (:read (and (reference-equal model old a) (eq b :complete)))
                          (:store (and (reference-equal model new a) (eq b :stored)))
                          (:match (and (reference-equal model old a) b (eq c :complete)))
                          (:mismatch (and (reference-equal model old a) (null b) (eq c :complete))))
                        "Query changed barrier result"))
               (check (plusp *query-count*) "No actual pre-load query")
               ;; The actual managed CAS uses the guarded sole load/store path.
               (check (= *query-loads* 1)
                      "Query introduced an old-value load")
               (check (= *query-stores* (if (member operation '(:store :match)) 1 0)) "Query changed stores"))))
      (close-quality-world world))))

(defun run-location-query-allocation-rounds (factory)
  (with-quality-world (world :algorithm :marksweep :model-factory factory :configure-model #'configure-model)
    (let* ((model (world-model world)) (holder (allocate-holder world))
           (address (reference-address model holder)) (generation nil))
      (map-reference-locations model holder
        (lambda (id loc) (setf generation (description model loc address :strong id))))
      ;; Provision caller callbacks before measuring the actual mappers/query.
      ;; MAP-HOLDER is a cold semantic convenience that constructs closures.
      (let ((strong (lambda (id loc) (description model loc address :strong id generation)))
            (weak (lambda (id loc clear)
                    (declare (ignore clear)) (description model loc address :weak id generation)))
            (pair (lambda (id key value clear-p ck cv)
                    (declare (ignore clear-p ck cv))
                    (description model key address :ephemeron-key id generation)
                    (description model value address :ephemeron-value id generation))))
        (flet ((one-round ()
                 (map-reference-locations model holder strong)
                 (map-weak-descriptors model holder weak)
                 (map-ephemeron-descriptors model holder pair)))
          (dotimes (i 128) (one-round))
          (let ((bytes (sb-aprof:aprof-run (lambda () (dotimes (i 256) (one-round))) :stream nil)))
            (check (eql bytes 0) "Query allocated ~S bytes" bytes)
            (format t "~&LOCATION-QUERY-ALLOCATION ~A bytes=~D rounds=256~%"
                    (if factory :word :host) bytes)))))))
(defun run-location-identity-tests ()
  (dolist (factory (list nil #'word-offer))
    (dolist (starts '(:packed :scalar)) (owner-history factory starts))
    (movement-history factory) (pre-load-history factory))
  (format t "~&LOCATION-IDENTITY-PASS owner-histories=4 movement=2 preload=8~%") t)
