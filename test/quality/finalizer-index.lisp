;;;; Actual collection histories with an owner-defined ordinal projection.
(defpackage #:clamsara.quality.finalizer-index
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-finalizer-index-tests #:run-finalizer-index-allocation-rounds))
(in-package #:clamsara.quality.finalizer-index)
(defvar *retained-index-worlds* nil)

(defclass permuted-registry (clamsara::sequential-finalizer-registry)
  ((enumerations :initform 0 :accessor enumerations)
   (queries :initform 0 :accessor queries)
   (fault :initform nil :accessor fault)))

(defmethod finalizer-registration-index ((registry permuted-registry) token)
  (incf (queries registry))
  (let ((index (call-next-method)))
    (and index
         (case (fault registry)
           (:outside (finalizer-capacity registry))
           (:collision 0)
           ;; Deliberately different from the token owner's physical slot.
           (otherwise (- (finalizer-capacity registry) 1 index))))))

(defmethod map-finalizer-registrations :around
    ((registry permuted-registry) function)
  (if (oddp (incf (enumerations registry)))
      (call-next-method)
      ;; This implementation belongs to the test provider. Its consumers use
      ;; only the public protocol; no collector reads these physical slots.
      (loop for index downfrom (1- (finalizer-capacity registry)) to 0
            when (eq :active
                     (aref (clamsara::%registry-states registry) index)) do
              (let ((token (aref (clamsara::%registry-tokens registry) index))
                    (referent (aref (clamsara::%registry-registrations registry) index)))
                (unless (and (eq (fault registry) :missing) (zerop index))
                  (visit-finalizer-registration function token referent))
                (when (and (eq (fault registry) :duplicate) (zerop index))
                  (visit-finalizer-registration function token referent)))))
  (values))

(defun make-index-world (algorithm starts count &key (extra-staging 0))
  (make-quality-world
   :algorithm algorithm :object-starts starts :root-count count
   :extent (* 64 count) :trace-capacity (* 4 count)
   :conditional-capacity 0 :finalizer-capacity count
   :finalizer-registration-capacity (* 2 count) :stop-capacity 2048
   :object-capacity (max 1024 (* 8 count))
   :configure-plan
   (lambda (plan)
     (incf (slot-value plan 'clamsara::finalizer-capacity) extra-staging)
     (change-class (clamsara::%plan-registry plan) 'permuted-registry))))

(defun assert-complete (world)
  (let ((record (collect-world world)))
    (check (eq :complete (cycle-result-status record))
           "Indexed collection failed ~S/~S"
           (cycle-result-phase record) (cycle-result-reason record))
    record))

(defun populate (world count callback)
  (let ((tokens (make-array count)))
    (dotimes (index count)
      (let ((node (allocate-node world index)))
        (set-world-root world index node)
        (setf (aref tokens index)
              (register-finalizer (world-registry world) (world-context world)
                                 node callback))))
    tokens))

(defun reordered-history (algorithm starts)
  (let* ((count 24) (world (make-index-world algorithm starts count))
         (registry (world-registry world)) (calls 0)
         (tokens (populate world count
                           (lambda (reference)
                             (declare (ignore reference)) (incf calls)))))
    (unwind-protect
         (progn
           (dotimes (round 3)
             (setf (queries registry) 0)
             (assert-complete world)
             (check (= (* 2 count) (queries registry))
                    "Registry lookup count is not linear in active registrations")
             (dotimes (index count)
               (check (= index (read-node-slot world (read-world-root world index) 0))
                      "Reordered finalizer collection corrupted a live payload")))
           (dotimes (index count)
             (check (= (- count 1 index)
                       (finalizer-registration-index registry (aref tokens index)))
                    "Owner ordinal projection changed under movement"))
           ;; Reuse a physical cell; the old token must not acquire its successor.
           (let ((old (aref tokens 7)))
             (check (eq :canceled (cancel-finalizer registry (world-context world) old))
                    "Cancellation failed")
             (let ((replacement
                     (register-finalizer registry (world-context world)
                                         (read-world-root world 7) #'values)))
               (check (null (finalizer-registration-index registry old))
                      "Stale token acquired a successor's ordinal")
               (check (= 16 (finalizer-registration-index registry replacement))
                      "Replacement is not in the retained ordinal domain")))
           (check (null (finalizer-registration-index registry :foreign))
                  "Malformed token was admitted")
           (assert-complete world)
           (dotimes (index count) (set-world-root world index nil))
           (assert-complete world)
           (check (= count (drain-pending-finalizers registry (world-context world)))
                  "Indexed staging lost pending registrations")
           (check (= (1- count) calls) "A canceled callback ran or a callback was lost")
           (dotimes (index count)
             (check (null (finalizer-registration-index registry (aref tokens index)))
                    "Terminal token still names an active registration")))
      (close-quality-world world))))

(defun faulty-enumeration (algorithm starts failure)
  (let* ((count 12)
         ;; An invalid ordinal inside the larger plan plane still rejects.
         (world (make-index-world algorithm starts count
                                  :extra-staging (if (eq failure :outside) count 0)))
         (registry (world-registry world)) (calls 0) (tokens nil))
    (unwind-protect
         (progn
           (setf tokens
                 (populate world count
                           (lambda (reference)
                             (declare (ignore reference)) (incf calls))))
           (setf (fault registry) failure)
           (let ((record (collect-world world)))
             (check (and (member (cycle-result-status record) '(:failed :retained))
                         (eq :weak-storage-exhausted (cycle-result-reason record)))
                    "Faulty ~S enumeration was accepted: ~S/~S" failure
                    (cycle-result-status record) (cycle-result-reason record)))
           (check (zerop calls) "Failed preflight ran a callback")
           (check (every (lambda (state) (eq state :active))
                         (clamsara::%registry-states registry))
                  "Failed preflight published a partial candidate batch")
           (let ((retained (clamsara::%plan-retained-cycle (world-plan world)))
                 (seen (make-array count :element-type 'bit :initial-element 0)))
             (if retained
                 (progn
                   (with-root-snapshot
                    (world-roots world) (clamsara::%cycle-coverage retained)
                    (lambda (snapshot)
                      (map-root-locations
                       snapshot
                       (lambda (client location)
                         (let ((value (load-root client location)))
                           (when (valid-reference-p (world-model world) value)
                             ;; The observer already holds actual collector
                             ;; coverage. Ordinary mutator reads remain closed.
                             (let ((id (clamsara.quality.support::%call-node-location
                                        world value 0
                                        (lambda (location)
                                          (load-reference (world-model world)
                                                          location :relaxed)))))
                               (check (and (typep id 'fixnum) (<= 0 id) (< id count)
                                           (zerop (sbit seen id)))
                                      "Retained preflight damaged its root set")
                               (setf (sbit seen id) 1))))))))
                   (check (every (lambda (bit) (= bit 1)) seen)
                          "Retained preflight lost a root"))
                 (dotimes (index count)
                   (check (= index (read-node-slot world (read-world-root world index) 0))
                          "Failed preflight damaged a root"))))
           ;; A moving precommit failure can retain its stop/forwarding state;
           ;; only a released failure admits another ordinary collection.
           (unless (clamsara::%plan-retained-cycle (world-plan world))
             (setf (fault registry) nil (enumerations registry) 0)
             (loop for token across tokens do
               (check (eq :canceled (cancel-finalizer registry (world-context world) token))
                      "Released failed batch lost an active registration"))
             (assert-complete world)))
      (if (clamsara::%plan-retained-cycle (world-plan world))
          (progn
            (check (eq :retry (unbind-mutator (world-configuration world)
                                            (world-context world)))
                   "Retained failure allowed mutator unbinding")
            (signals-runtime-reason
             (lambda () (shutdown-configuration (world-configuration world)))
             :active-mutator-contexts)
            (push world *retained-index-worlds*))
          (close-quality-world world)))))

(defun foreign-query ()
  (let* ((left (make-index-world :marksweep :packed 2))
         (right (make-index-world :marksweep :packed 2))
         (left-tokens (populate left 2 #'values))
         (right-tokens (populate right 2 #'values)))
    (unwind-protect
         (progn
           (check (null (finalizer-registration-index
                         (world-registry left) (aref right-tokens 0)))
                  "Foreign token acquired a local ordinal")
           (check (null (finalizer-registration-index
                         (world-registry right) (aref left-tokens 0)))
                  "Local token acquired a foreign ordinal"))
      (loop for token across left-tokens do
        (cancel-finalizer (world-registry left) (world-context left) token))
      (loop for token across right-tokens do
        (cancel-finalizer (world-registry right) (world-context right) token))
      (close-quality-world left)
      (close-quality-world right))))

(defun run-finalizer-index-tests ()
  (foreign-query)
  (run-profile
   (lambda (algorithm starts)
     (reordered-history algorithm starts)
     (dolist (failure '(:outside :collision :missing :duplicate))
       (faulty-enumeration algorithm starts failure))))
  (dolist (count '(16 64 256))
    (let* ((world (make-index-world :marksweep :packed count))
           (registry (world-registry world)) (tokens nil))
      (unwind-protect
           (progn
             (setf tokens (populate world count #'values))
             (setf (queries registry) 0)
             (assert-complete world)
             (check (= (* 2 count) (queries registry))
                    "Lookup work grew faster than registrations")
             (format t "~&FINALIZER-INDEX-SCALE registrations=~D lookups=~D~%"
                     count (queries registry)))
        (when tokens
          (loop for token across tokens do
            (cancel-finalizer registry (world-context world) token)))
        (close-quality-world world))))
  (format t "~&FINALIZER-INDEX-HISTORIES-PASS profiles=4~%")
  t)

(defun run-finalizer-index-allocation-rounds ()
  #+sbcl
  (dolist (algorithm '(:marksweep :semispace))
    (let* ((world (make-index-world algorithm :packed 24))
           (record (make-cycle-result-record (world-plan world))) (tokens nil))
      (unwind-protect
           (progn
             (setf tokens (populate world 24 #'values))
             (flet ((one-round ()
                      (collect (world-configuration world) :all :explicit record)
                      (check (eq :complete (cycle-result-status record))
                             "Indexed profiler collection failed")))
               (dotimes (round 64) (one-round))
               (sb-ext:gc :full t)
               (sb-sys:without-gcing
                 (let ((bytes (sb-aprof:aprof-run
                               (lambda () (dotimes (round 256) (one-round)))
                               :stream nil)))
                   (check (eql bytes 0) "Indexed finalizer collection allocated ~D bytes" bytes)
                   (format t "~&FINALIZER-INDEX-ALLOCATION ~S bytes=~D rounds=256~%"
                           algorithm bytes)))))
        (when tokens
          (loop for token across tokens do
            (cancel-finalizer (world-registry world) (world-context world) token)))
        (close-quality-world world))))
  t)
