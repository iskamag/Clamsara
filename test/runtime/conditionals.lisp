;;;; Actual heap effects and callback counts, with hostile mapper replay.
;;;; Observer closures and reordered test providers are not allocation evidence.
(defpackage #:clamsara.runtime.conditionals.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-conditional-tests))
(in-package #:clamsara.runtime.conditionals.test)

(defvar *world* nil)
(defvar *counts* nil)
(defvar *stage-callbacks* nil)
(defvar *reverse-replay* nil)
(defvar *fault* nil)
(defvar *fault-phase* :validate)
(defvar *fault-used* nil)
(defvar *pair-key* nil)
(defvar *replacement* nil)
(defvar *verify-after-commit* nil)
(defvar *retained-verification-worlds* nil)

;; Exercise installed replay while the actual public collector still owns its
;; closed commit and covering stop. The ordinary collectors need no extra pass.
(defmethod clamsara::%commit-plan-cycle :around
    ((plan clamsara::sequential-runtime-plan) cycle)
  (multiple-value-bind (status reason) (call-next-method)
    (if (and *verify-after-commit* (eq status :complete))
        (clamsara::%check-or-commit-conditionals cycle :verify)
        (values status reason))))

(defun replay-phase (model)
  (when (and *world* (eq model (world-model *world*)))
    (clamsara::%cycle-conditional-mode (clamsara::%plan-cycle (world-plan *world*)))))

(defun observed-map (model callback primary strength)
  (let ((operation (ecase strength (:weak #'visit-weak-descriptor) (:ephemeron #'visit-ephemeron-descriptor)))
        (phase
          (or (when (and *world* (eq model (world-model *world*)))
                (let ((cycle (clamsara::%plan-cycle (world-plan *world*))))
                  (when (and (eq callback cycle) (eq :stage (clamsara::%cycle-conditional-mode cycle)))
                    :stage)))
              (replay-phase model))))
    (labels ((deliver (&rest arguments)
               (when (and *stage-callbacks* (eq phase :stage))
                 (incf (car *stage-callbacks*)))
               (when (and *counts* (member phase '(:validate :commit)))
                 (incf (aref *counts* (+ (if (eq phase :commit) 2 0)
                                         (if (eq strength :weak) 0 1)))))
               (let ((*pair-key* (and (eq strength :ephemeron) (second arguments))))
                 (if (and (eq strength :weak) (eq phase *fault-phase*)
                          (not *fault-used*) (member *fault* '(:duplicate :missing :identity :value)))
                     (progn
                       (setf *fault-used* t)
                       (case *fault*
                         (:duplicate (apply operation callback arguments) (apply operation callback arguments))
                         (:missing nil)
                         (:identity (apply operation callback (+ 1000 (first arguments)) (rest arguments)))
                         (:value (store-reference-raw model (second arguments) *replacement*)
                                 (apply operation callback arguments))))
                     (apply operation callback arguments)))))
      (cond
        ((and (eq *fault* :empty) (eq phase *fault-phase*))
         (setf *fault-used* t))
        ((and *reverse-replay* (eq phase :validate))
          ;; Retain IDs only. Every delivery obtains fresh live owner borrows;
          ;; the deliberately slow test wrapper makes no complexity claim.
          (let ((ids nil))
            (funcall primary (lambda (&rest arguments) (push (first arguments) ids)))
            (dolist (wanted ids)
              (funcall primary
                       (lambda (&rest arguments)
                         (when (eql wanted (first arguments))
                           (apply #'deliver arguments)))))))
        (t (funcall primary #'deliver))))))

(defmacro define-observers (class)
  `(progn
     (defmethod map-weak-descriptors :around ((model ,class) source callback)
       (if (eq model (and *world* (world-model *world*)))
           (observed-map model callback
                         (lambda (next) (call-next-method model source next)) :weak)
           (call-next-method)))
     (defmethod map-ephemeron-descriptors :around ((model ,class) source callback)
       (if (eq model (and *world* (world-model *world*)))
           (observed-map model callback
                         (lambda (next) (call-next-method model source next)) :ephemeron)
           (call-next-method)))
     (defmethod clamsara::conditional-descriptor-count :around ((model ,class) source)
       (let ((count (call-next-method)))
         (if (and (eq (replay-phase model) *fault-phase*) (not *fault-used*)
                  (member *fault* '(:count-negative :count-increased :count-decreased)))
             (progn (setf *fault-used* t)
                    (case *fault* (:count-negative -1)
                          (:count-increased (1+ count)) (:count-decreased (max 0 (1- count)))))
             count)))
     (defmethod clamsara::conditional-location-ordinal :around
         ((model ,class) source location)
       (multiple-value-bind (ordinal count) (call-next-method)
         (if (and (eq (replay-phase model) *fault-phase*) (not *fault-used*)
                  (or (member *fault* '(:negative :range :cardinality))
                      (and (eq *fault* :pair) (eq location *pair-key*))))
             (progn
               (setf *fault-used* t)
               (values (case *fault* (:negative -1) (:range count)
                             (:pair (mod (1+ ordinal) count)) (t ordinal))
                       (if (eq *fault* :cardinality) (1+ count) count)))
             (values ordinal count))))))
(define-observers clamsara::host-bound-object-model)
(define-observers clamsara.word-model::bound-word-object-model)

(defun model-offer (owner)
  (ecase owner
    (:host (make-host-object-model :capacity 1024 :max-object-bytes 1024
                                  :kind-capacity 16 :slot-capacity 256
                                  :variant-capacity 0 :location-capacity 32
                                  :handle-capacity 256 :stage-capacity 16))
    (:word (clamsara.word-model:make-word-object-model :max-object-bytes 1024))))

(defun configure-wide (model weak-count pair-count)
  (make-object-kind-description
   model :wide :size-rule (* 16 (ceiling (* 8 (+ weak-count (* 2 pair-count))) 16))
   :alignment-rule 16
   :weak-descriptions
   (map 'vector (lambda (id)
                  (make-weak-location-description
                   model (if (typep model 'clamsara::host-object-model)
                             (list :identity id :offset (* 8 id)) id)
                   :quality-node :cleared))
        (loop for i below weak-count collect i))
   :ephemeron-descriptions
   (map 'vector (lambda (id)
                  (make-ephemeron-description
                   model (if (typep model 'clamsara::host-object-model)
                             (clamsara::make-host-ephemeron-location-description
                              :identity id :key-offset (* 8 (+ weak-count (* 2 id)))
                              :value-offset (* 8 (+ weak-count (* 2 id) 1))) id)
                   t :key-cleared :value-cleared))
        (loop for i below pair-count collect i))))

(defun allocate-wide (world weak-count pair-count)
  (multiple-value-bind (object status reason)
      (allocate-object (world-context world) :wide
                       (* 16 (ceiling (* 8 (+ weak-count (* 2 pair-count))) 16)) 16
                       (object-kind-descriptor (world-model world) :wide))
    (check (eq status :allocated) "Wide allocation ~S/~S" status reason)
    object))

(defun populate (world holder dead live)
  (let ((model (world-model world)))
    (map-weak-descriptors model holder
      (lambda (id location cleared) (declare (ignore cleared))
        (store-reference-raw model location (if (evenp id) dead live))))
    (map-ephemeron-descriptors model holder
      (lambda (id key value clear-p ck cv) (declare (ignore clear-p ck cv))
        (store-reference-raw model key dead)
        (store-reference-raw model value (if (evenp id) dead live))))))

(defun check-corrected (model holder live)
  (map-weak-descriptors model holder
    (lambda (id location cleared)
      (check (eql (load-reference model location) (if (evenp id) cleared live))
             "Wrong weak correction ~S" id)))
  (map-ephemeron-descriptors model holder
    (lambda (id key value clear-p ck cv) (declare (ignore id clear-p))
      (check (and (eql (load-reference model key) ck)
                  (eql (load-reference model value) cv)) "Dead-key pair retained"))))

(defun run-wide (algorithm owner &key reverse (weak-count 64) (pair-count 16)
                                    expected-counts)
  (with-quality-world
      (world :algorithm algorithm :extent 4096 :trace-capacity 256
             :stop-capacity 512 :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model weak-count pair-count)))
    (let* ((model (world-model world)) (dead (allocate-node world 11))
           (live (allocate-node world 12)) (holder (allocate-wide world weak-count pair-count)))
      (set-world-root world 0 holder) (set-world-root world 1 live)
      (populate world holder dead live)
      (let* ((*world* world) (*counts* (make-array 4 :initial-element 0))
             (*reverse-replay* reverse) (result (collect-world world)))
        (check (eq :complete (cycle-result-status result)) "Wide collection ~S/~S"
               (cycle-result-status result) (cycle-result-reason result))
        (check-equal (+ weak-count pair-count) (cycle-result-count result :weak-corrections))
        (check-equal (or expected-counts (list weak-count pair-count weak-count pair-count))
                     (coerce *counts* 'list) "replay callback counts")
        (format t "~&CONDITIONAL-REPLAY ~S/~S callbacks=~S reversed=~S~%"
                owner algorithm *counts* reverse))
      (setf holder (read-world-root world 0) live (read-world-root world 1))
      (check-corrected model holder live)
      (check (stale-reference-p world dead) "Dead referent survived")
      (check-equal 12 (read-node-slot world live 0)))))

(defun run-multiple-sources (owner algorithm)
  (with-quality-world
      (world :algorithm algorithm :extent 1024 :stop-capacity 512
             :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model 4 2)))
    (let ((dead (allocate-node world 11)) (live (allocate-node world 12)))
      (set-world-root world 3 live)
      (dotimes (i 3)
        (let ((holder (allocate-wide world 4 2)))
          (set-world-root world i holder) (populate world holder dead live)))
      (let* ((*world* world) (*reverse-replay* t) (*counts* (make-array 4 :initial-element 0))
             (record (collect-world world)))
        (check (eq :complete (cycle-result-status record)) "Multiple source replay failed")
        (check-equal 18 (cycle-result-count record :weak-corrections))
        (check-equal '(12 6 12 6) (coerce *counts* 'list)))
      (dotimes (i 3)
        (check-corrected (world-model world) (read-world-root world i) (read-world-root world 3)))
      (check (stale-reference-p world dead) "Multiple source dead referent survived"))))

(defun run-invalid-replay (owner fault phase)
  (with-quality-world
      (world :algorithm :marksweep :extent 1024 :stop-capacity 512
             :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model 4 2)))
    (let* ((model (world-model world)) (dead (allocate-node world 11))
           (live (allocate-node world 12)) (holder (allocate-wide world 4 2)))
      (set-world-root world 0 holder) (set-world-root world 1 live)
      (populate world holder dead live)
      (let* ((*world* world) (*fault* fault) (*fault-phase* phase) (*fault-used* nil)
             (*replacement* live) (result (collect-world world)))
        (check *fault-used* "Fault ~S/~S did not reach actual replay" fault phase)
        (check (and (eq :retained (cycle-result-status result))
                    (eq :weak-storage-exhausted (cycle-result-reason result)))
               "Malformed replay ~S/~S accepted: ~S/~S" fault phase
               (cycle-result-status result) (cycle-result-reason result)))
      ;; A failed precommit batch may not publish any correction or reclamation.
      (map-weak-descriptors model holder
        (lambda (id location cleared) (declare (ignore cleared))
          (check (eql (load-reference model location)
                      (if (or (oddp id) (and (eq fault :value) (zerop id))) live dead))
                 "Failed replay changed weak ~S" id)))
      (map-ephemeron-descriptors model holder
        (lambda (id key value clear-p ck cv) (declare (ignore clear-p ck cv))
          (check (and (eql (load-reference model key) dead)
                      (eql (load-reference model value) (if (evenp id) dead live)))
                 "Failed replay changed pair ~S" id)))
      (check-equal 11 (read-node-slot world dead 0)))))

(defun run-installed-verification (owner fault)
  (let ((world (make-quality-world :algorithm :marksweep :extent 1024 :stop-capacity 512
             :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model 4 2)))))
    (let* ((dead (allocate-node world 11)) (live (allocate-node world 12))
           (holder (allocate-wide world 4 2)))
      (set-world-root world 0 holder) (set-world-root world 1 live)
      (populate world holder dead live)
      (let* ((*world* world) (*verify-after-commit* t) (*fault* fault)
             (*fault-phase* :verify) (*fault-used* nil) (*replacement* live)
             (result (collect-world world)))
        (if fault
            (progn
              (check *fault-used* "Installed fault ~S did not run" fault)
              (check (and (eq :retained (cycle-result-status result))
                          (eq :post-publication-failure (cycle-result-reason result))
                          (clamsara::%cycle-stop-token
                           (clamsara::%plan-cycle (world-plan world))))
                     "Installed replay accepted ~S: ~S/~S" fault
                     (cycle-result-status result) (cycle-result-reason result))
              (push world *retained-verification-worlds*))
            (progn
              (check (eq :complete (cycle-result-status result)) "Installed replay failed")
              (check-corrected (world-model world) holder live)
              (close-quality-world world)))))))

(defun check-query-rejection (owner thunk reason fragment)
  (ecase owner
    (:word
     (handler-case (progn (funcall thunk) (error "Expected query rejection"))
       (clamsara.word-model:word-model-error (e)
         (check (eq reason (clamsara.word-model:word-model-error-reason e))
                "Wrong word query rejection ~S" e))))
    (:host
     (let ((condition (handler-case (progn (funcall thunk) nil) (simple-error (e) e))))
       (check (and condition (search fragment (princ-to-string condition)))
              "Wrong host query rejection ~S" condition)))))

(defun run-capacity (owner)
  (with-quality-world
      (world :algorithm :marksweep :extent 1024 :conditional-capacity 5 :stop-capacity 512
             :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model 4 2)))
    (set-world-root world 0 (allocate-wide world 4 2))
    (let* ((*world* world) (*stage-callbacks* (list 0)) (result (collect-world world)))
      (check (and (eq :retained (cycle-result-status result))
                  (eq :weak-storage-exhausted (cycle-result-reason result)))
             "Insufficient whole-source capacity accepted")
      (check-equal 0 (car *stage-callbacks*) "callbacks before capacity rejection"))))

(defun run-query (owner algorithm)
  (with-quality-world
      (world :algorithm algorithm :extent 1024 :stop-capacity 512
             :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model 4 2)))
    (let* ((model (world-model world)) (holder (allocate-wide world 4 2))
           (other (allocate-wide world 4 2)) (node (allocate-node world 1))
           (escaped nil) (seen nil))
      (check-equal 0 (clamsara::conditional-descriptor-count model node))
      (labels ((weak (source mapper)
                 (check-equal 6 (clamsara::conditional-descriptor-count model source))
                 (funcall mapper model source
                   (lambda (id location clear) (declare (ignore clear))
                     (multiple-value-bind (ordinal count)
                         (clamsara::conditional-location-ordinal model source location)
                       (check-equal 6 count) (check-equal id ordinal) (push ordinal seen))
                     (setf escaped location))))
               (pair (source mapper)
                 (funcall mapper model source
                   (lambda (id key value clear-p ck cv) (declare (ignore clear-p ck cv))
                     (multiple-value-bind (ko kc) (clamsara::conditional-location-ordinal model source key)
                       (multiple-value-bind (vo vc) (clamsara::conditional-location-ordinal model source value)
                         (check-equal (list (+ 4 id) 6 (+ 4 id) 6) (list ko kc vo vc))
                         (push ko seen)))))))
        (weak holder #'map-weak-descriptors) (pair holder #'map-ephemeron-descriptors)
        (check-equal '(0 1 2 3 4 5) (sort seen #'<))
        (check-query-rejection owner
          (lambda () (clamsara::conditional-location-ordinal model holder escaped))
          :location-not-borrowed "expired")
        (map-weak-descriptors model holder
          (lambda (id location clear) (declare (ignore id clear))
            (check-query-rejection owner
              (lambda () (clamsara::conditional-location-ordinal model other location))
              :substituted-conditional-source "Substituted")))
        (map-reference-locations model node
          (lambda (id location) (declare (ignore id))
            (check-query-rejection owner
              (lambda () (clamsara::conditional-location-ordinal model node location))
              :not-conditional-location "Not a borrowed conditional")))
        (multiple-value-bind (stage bytes) (copy-object-to-staging model holder 8192 1024)
          (check-equal 64 bytes) (setf seen nil)
          (weak stage #'map-staged-weak-descriptors)
          (pair stage #'map-staged-ephemeron-descriptors)
          (check-equal '(0 1 2 3 4 5) (sort seen #'<))
          (check-query-rejection owner
            (lambda () (clamsara::conditional-location-ordinal model stage escaped))
            :location-not-borrowed "expired")
          (map-staged-weak-descriptors model stage
            (lambda (id location clear) (declare (ignore id clear))
              (check-query-rejection owner
                (lambda () (clamsara::conditional-location-ordinal model holder location))
                :substituted-conditional-source "Substituted")))
          (let ((destination (allocate-wide world 4 2)))
            (install-staged-object model stage destination))
          (check (equal '(:released :complete nil)
                        (multiple-value-list (release-staged-object model stage)))
                 "Conditional query fixture did not release its exact stage"))
        (set-world-root world 0 holder)
        (check (eq :complete (cycle-result-status (collect-world world))) "Query movement failed")
        (setf holder (read-world-root world 0) seen nil)
        (weak holder #'map-weak-descriptors) (pair holder #'map-ephemeron-descriptors)
        (check-equal '(0 1 2 3 4 5) (sort seen #'<))))))

(defun run-foreign-query (owner)
  (flet ((configure (model) (configure-wide model 4 2)))
    (with-quality-world
        (a :algorithm :marksweep :extent 1024 :stop-capacity 512
           :model-factory (lambda () (model-offer owner)) :configure-model #'configure)
      (with-quality-world
          (b :algorithm :marksweep :extent 1024 :stop-capacity 512
             :model-factory (lambda () (model-offer owner)) :configure-model #'configure)
        (let ((source-a (allocate-wide a 4 2)) (source-b (allocate-wide b 4 2)))
          (map-weak-descriptors (world-model a) source-a
            (lambda (id location clear) (declare (ignore id clear))
              (check-query-rejection owner
                (lambda () (clamsara::conditional-location-ordinal
                            (world-model b) source-b location))
                :location-not-borrowed "Invalid"))))))))

(defun run-conditional-allocation-rounds (owner)
  ;; Cold construction, records and warm-up precede profiling. Observers are
  ;; installed but inactive (*WORLD* is NIL); no callback wraps the actual pass.
  (with-quality-world
      (world :algorithm :marksweep :extent 4096 :trace-capacity 256 :stop-capacity 10000
             :model-factory (lambda () (model-offer owner))
             :configure-model (lambda (model) (configure-wide model 64 16)))
    (let* ((record (make-cycle-result-record (world-plan world)))
           (holder (allocate-wide world 64 16)) (dead (allocate-node world 1))
           (live (allocate-node world 2)))
      (set-world-root world 0 holder) (set-world-root world 1 live)
      (populate world holder dead live)
      (flet ((rounds (count)
               (dotimes (i count)
                 (collect (world-configuration world) :all :explicit record)
                 (unless (eq :complete (cycle-result-status record))
                   (error "Conditional allocation round failed")))))
        (rounds 2048)
        #+sbcl
        (progn
          (sb-ext:gc :full t) (sb-kernel:run-pending-finalizers)
          (sb-sys:without-gcing
            (rounds 2048)
            (let ((bytes (sb-aprof:aprof-run (lambda () (rounds 256)) :stream nil)))
              (check (eql 0 bytes) "Conditional ~S allocated ~S bytes" owner bytes)
              (format t "~&CONDITIONAL-ALLOCATION ~S bytes=~D rounds=256~%" owner bytes))))))))

(defun run-conditional-tests ()
  (dolist (owner '(:host :word))
    (dolist (fault '(nil :duplicate :missing :empty :identity :value
                    :count-negative :count-increased :count-decreased))
      (run-installed-verification owner fault))
    (run-capacity owner)
    (run-foreign-query owner)
    (dolist (algorithm '(:marksweep :semispace))
      (run-query owner algorithm)
      (run-multiple-sources owner algorithm)
      (run-wide algorithm owner)
      (run-wide algorithm owner :reverse t :weak-count 8 :pair-count 4))
    (dolist (phase '(:stage :validate))
      (dolist (fault '(:duplicate :missing :empty :identity :negative :range :cardinality :pair
                      :count-negative :count-increased :count-decreased))
        (run-invalid-replay owner fault phase)))
    (run-invalid-replay owner :value :validate))
  t)
