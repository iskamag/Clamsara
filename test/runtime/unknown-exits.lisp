;;;; Faults occur after actual public client operations, under real COLLECT.
;;;; Failed worlds retain their owners; this suite never manufactures recovery.
(defpackage #:clamsara.runtime.unknown-exits.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-unknown-exit-tests #:run-unknown-exit-allocation-rounds))
(in-package #:clamsara.runtime.unknown-exits.test)

(defvar *world* nil)
(defvar *point* nil)
(defvar *exit* nil)
(defvar *fired* nil)
(defvar *destination* nil)
(defvar *destination-address* nil)
(defvar *retained-worlds* nil)
(defvar *baseline* nil)
(defvar *condition* (make-condition 'simple-error :format-control "Unknown cycle client exit"))

(defun fault (point)
  (when (and *world* (eq *point* point) (not *fired*))
    (setf *fired* t)
    (ecase *exit*
      (:error (error *condition*))
      (:throw (throw 'unknown-cycle-exit :original-exit)))))
(defun own-model-p (model) (and *world* (eq model (world-model *world*))))
(defun cycle () (clamsara::%plan-cycle (world-plan *world*)))

;; Qualifiers and specializers coexist with other test observers. They neither
;; replace client primaries nor retain borrowed reference locations.
(defmacro model-observers (initializer-class &optional (operation-class initializer-class))
  `(progn
     (defmethod initialize-object :after ((model ,initializer-class) address kind bytes descriptor)
       (declare (ignore kind bytes descriptor))
       (when (own-model-p model)
         (setf *destination-address* address)
         (fault :initialize)))
     (defmethod copy-object-representation :after ((model ,operation-class) source destination)
       (declare (ignore source))
       (when (own-model-p model)
         (setf *destination* destination)
         (fault :copy)))
     (defmethod map-reference-locations :after ((model ,operation-class) source callback)
       (declare (ignore source))
       (when (and (own-model-p model) (eq callback (cycle)))
         (fault :strong-map)))
     (defmethod store-reference-raw :after ((model ,operation-class) location value &optional order)
       (declare (ignore location order))
       (when (and (own-model-p model) (clamsara::%trace-active-index (clamsara::%cycle-trace (cycle)))
                  (valid-reference-p model value))
         (fault :strong-store)))))

(model-observers clamsara::host-bound-object-model clamsara::host-object-model)
(model-observers clamsara.word-model::bound-word-object-model)

(defmethod metadata-set-bit :after ((marks clamsara::mark-map) key)
  (declare (ignore key))
  (when (and *world* (typep (world-space *world*) 'clamsara::marking-space)
             (eq marks (space-marks (world-space *world*))))
    (fault :mark)))
(defmethod trace-commit-object :after
    ((context clamsara::sequential-trace-context) claim reservation space start)
  (declare (ignore claim reservation space start))
  (when (and *world* (eq context (clamsara::%cycle-trace (cycle)))
             (typep (world-space *world*) 'clamsara::marking-space))
    (fault :mark-commit)))
(defmethod metadata-set :after ((map clamsara::object-start-map) key value)
  (declare (ignore value))
  (when (and *world* *destination-address* (= key *destination-address*))
    (fault :destination-start)))
(defmethod metadata-set :after ((map clamsara::side-forwarding) key value)
  (declare (ignore key))
  (when (and *world* *destination* (eql value *destination*)
             (eq map (clamsara::%space-forwarding (world-space *world*))))
    (fault :forwarding)))
(defmethod metadata-map-present :after ((map clamsara::object-start-map) range callback)
  (declare (ignore range))
  (when (and *world* (typep (world-space *world*) 'clamsara::immix-space)
             (eq map (space-object-start-map (world-space *world*)))
             (typep callback 'clamsara::immix-occupy-visitor)
             (eq (clamsara::%immix-visitor-space callback) (world-space *world*)))
    (fault :candidate-map)))

(defun offer (owner)
  (ecase owner
    (:host (make-host-object-model :capacity 32 :kind-capacity 8 :slot-capacity 8
                                  :variant-capacity 0 :stage-capacity 4
                                  :location-capacity 16 :handle-capacity 64
                                  :max-object-bytes 128))
    (:word (clamsara.word-model:make-word-object-model :kind-capacity 8
             :location-capacity 16 :handle-capacity 64 :stage-capacity 4
             :max-object-bytes 128))))

(defun unknown-history (owner algorithm starts point exit)
  (let* ((world (make-quality-world :algorithm algorithm :object-starts starts
                                   :extent 256 :object-capacity 128
                                   :model-factory (lambda () (offer owner))))
         (plan (world-plan world)) (space (world-space world))
         (a (allocate-node world 17)) (b (allocate-node world 22))
         (record (make-cycle-result-record plan)))
    (set-node-slot world a 1 b) (set-world-root world 0 a)
    (push world *retained-worlds*)
    (let* ((*world* world) (*point* point) (*exit* exit) (*fired* nil)
           (*destination* nil) (*destination-address* nil)
           (result (catch 'unknown-cycle-exit
                     (collect (world-configuration world) :all :explicit record))))
      (check *fired* "Fault not reached: ~S/~S/~S/~S" owner algorithm starts point)
      (when *baseline*
        (format t "~&UNKNOWN-BASELINE ~S/~S/~S/~S/~S result=~S reason=~S plan=~S stop=~S raw=~S~%"
                owner algorithm starts point exit
                (if (eq result :original-exit) result (cycle-result-status result))
                (unless (eq result :original-exit) (cycle-result-reason result))
                (clamsara::%plan-state plan)
                (clamsara::simulator-stop-state (world-coordinator world))
                (when (eq algorithm :semispace)
                  (clamsara::%allocator-last-valid-p
                   (clamsara::%space-allocator (clamsara::%copying-partner space)))))
        (return-from unknown-history t))
      (check (if (eq exit :throw)
                 (and (eq result :original-exit) (eq :uninitialized (cycle-result-status record)))
                 (and (eq :retained (cycle-result-status result))
                      (eq (if (member point '(:strong-map :strong-store))
                              (if (eq algorithm :semispace) :post-publication-failure :fatal-invariant)
                              :fatal-invariant)
                          (cycle-result-reason result))))
             "Unknown exit became clean receipt: ~S/~S/~S/~S/~S" owner algorithm starts point exit)
      (check (and (eq :retained (clamsara::%plan-state plan))
                  (eq (cycle) (clamsara::%plan-retained-cycle plan))
                  (clamsara::%cycle-retained-p (cycle))
                  (clamsara::%cycle-stop-token (cycle)) (clamsara::%cycle-coverage (cycle))
                  (eq :covered (clamsara::simulator-stop-state (world-coordinator world)))
                  (live-reference-p world a) (live-reference-p world b))
             "Unknown exit lost covering/source ownership")
      (when (member point '(:initialize :copy :destination-start :forwarding))
        (let* ((destination (clamsara::%copying-partner space))
               (allocator (clamsara::%space-allocator destination)))
          (check (and (clamsara::%allocator-last-valid-p allocator)
                      (= (+ *destination-address* 32) (clamsara::%allocator-cursor allocator))
                      (= (metadata-ref (space-object-start-map destination) *destination-address*)
                         (if (member point '(:destination-start :forwarding)) 1 0)))
                 "Unknown copy exit guessed destination rollback")
          (when *destination*
            (check (= 17 (etypecase (world-model world)
                           (clamsara::host-bound-object-model
                            (aref (clamsara::host-model-words (world-model world))
                                  (clamsara::%host-arena-word-index-at-address
                                   (world-model world) *destination-address*)))
                           (clamsara.word-model::bound-word-object-model
                            (aref (clamsara.word-model::words (world-model world))
                                  (clamsara.word-model::address-cell
                                   (world-model world) *destination-address*)))))
                   "Retained copy lost its real payload"))))
      (when (eq point :mark)
        (check (and (marks-active-p (space-marks space) (reference-address (world-model world) a))
                    (= 1 (clamsara::%trace-reserved-count (clamsara::%cycle-trace (cycle))))
                    (zerop (clamsara::%trace-committed-count (clamsara::%cycle-trace (cycle)))))
               "Unknown marking exit abandoned its actual claim"))
      (when (eq point :forwarding)
        (check (eql *destination*
                    (metadata-ref (clamsara::%space-forwarding space)
                                  (reference-address (world-model world) a)))
               "Unknown forwarding exit erased an actual published edge"))
      (when (member point '(:strong-map :strong-store))
        (check (clamsara::%trace-active-index (clamsara::%cycle-trace (cycle)))
               "Unknown scan exit erased its active work item"))
      (when (eq point :candidate-map)
        (check (and (not (clamsara::%immix-candidate-ready-p space))
                    (zerop (aref (clamsara::%immix-candidate-free-lines space) 0)))
               "Unknown Immix candidate lost its partial state"))
      (let ((fresh (make-cycle-result-record plan)))
        (signals-runtime-reason
         (lambda () (collect (world-configuration world) :all :explicit fresh)) :collection-busy)
        (check (eq :uninitialized (cycle-result-status fresh)) "Reentry overwrote report"))
      (signals-runtime-reason (lambda () (allocate-node world 33)) :collection-busy)
      (check (eq :retry (unbind-mutator (world-configuration world) (world-context world)))
             "Unknown cycle unbound its mutator")
      (check (equal '(nil :collector-busy)
                    (multiple-value-list (begin-collector-checkpoint plan :settled #(:quality-mutator))))
             "Unknown cycle admitted a settled checkpoint"))))

(defun known-refusal-history (owner algorithm starts)
  (with-quality-world
      (world :algorithm algorithm :object-starts starts :extent 256
             :await-fail-after 1 :object-capacity 128
             :model-factory (lambda () (offer owner)))
    (let ((source (allocate-node world 17)))
      (set-world-root world 0 source)
      (let ((record (collect-world world)))
        (check (and (eq :retained (cycle-result-status record))
                    (eq :coverage-failed (cycle-result-reason record))
                    (eq :open (clamsara::%plan-state (world-plan world)))
                    (null (clamsara::%cycle-stop-token
                           (clamsara::%plan-cycle (world-plan world))))
                    (eq :cancelled (clamsara::simulator-stop-state (world-coordinator world)))
                    (live-reference-p world source)
                    (= 17 (read-node-slot world source 0)))
               "Known pre-effect refusal retained or changed the heap"))
      (setf (clamsara::simulator-await-fail-after (world-coordinator world)) nil)
      (allocate-node world 22)
      (set-world-root world 0 nil))))

(defun run-unknown-exit-tests ()
  (let ((histories 0))
    (dolist (owner '(:host :word))
      (dolist (starts '(:packed :scalar))
        (dolist (algorithm '(:semispace :marksweep :immix))
          (unless *baseline* (known-refusal-history owner algorithm starts))
          (dolist (point (append '(:strong-map :strong-store)
                                 (if (eq algorithm :semispace)
                                     '(:initialize :copy :destination-start :forwarding)
                                     '(:mark :mark-commit))
                                 (when (eq algorithm :immix) '(:candidate-map))))
            (dolist (exit '(:error :throw))
              (unknown-history owner algorithm starts point exit)
              (incf histories))))))
    (format t (if *baseline*
                  "~&UNKNOWN-CYCLE-EXITS-OBSERVED unknown-histories=~D~%"
                  "~&UNKNOWN-CYCLE-EXITS-PASS unknown-histories=~D known-refusals=12~%")
            histories))
  t)

#+sbcl
(defun run-unknown-exit-allocation-rounds (owner algorithm point)
  ;; Every invocation owns a fresh real cycle: no reset/recovery/reuse of failed
  ;; worlds. Builders, roots, closures and the signalling condition are cold.
  ;; SBCL compiles/caches CLOS effective methods lazily. Prime ordinary dispatch
  ;; with a successful world before measuring the first fault (never prime a
  ;; fault or describe this hosted evidence as native first-entry admission).
  (with-quality-world
      (world :algorithm algorithm :extent 256 :object-capacity 32
             :trace-capacity 32 :conditional-capacity 16 :finalizer-capacity 4
             :model-factory (lambda () (offer owner)))
    (let ((a (allocate-node world 17)) (b (allocate-node world 22)))
      (set-node-slot world a 1 b) (set-world-root world 0 a)
      (check (eq :complete (cycle-result-status (collect-world world)))
             "Ordinary dispatch priming failed")))
  (let ((worlds (make-array 257)) (records (make-array 257)) (index 0))
    (dotimes (i 257)
      (let* ((world (make-quality-world :algorithm algorithm :extent 256
                                       :object-capacity 32 :trace-capacity 32
                                       :conditional-capacity 16 :finalizer-capacity 4
                                       :model-factory (lambda () (offer owner))))
             (a (allocate-node world 17)) (b (allocate-node world 22)))
        (set-node-slot world a 1 b) (set-world-root world 0 a)
        (setf (aref worlds i) world
              (aref records i) (make-cycle-result-record (world-plan world)))
        (push world *retained-worlds*)))
    (labels ((one-round ()
               (let* ((*world* (aref worlds index)) (*point* point) (*exit* :error)
                      (*fired* nil) (*destination* nil) (*destination-address* nil)
                      (record (aref records index)))
                 (incf index)
                 (collect (world-configuration *world*) :all :explicit record)
                 (check (and *fired* (eq :retained (cycle-result-status record))
                             (eq :retained (clamsara::%plan-state (world-plan *world*)))
                             (eq :covered (clamsara::simulator-stop-state
                                           (world-coordinator *world*))))
                        "Allocation probe lost unknown-exit ownership"))))
      (let ((first (sb-aprof:aprof-run #'one-round :stream nil))
            (batch (sb-aprof:aprof-run (lambda () (dotimes (i 256) (one-round))) :stream nil)))
        (format t "~&ALLOCATION-PROBE :UNKNOWN-EXIT ~S/~S/~S first-fault-after-hosted-dispatch=~D bytes=~D rounds=256~%"
                owner algorithm point first batch)
        ;; Report the first fault honestly: host CLOS may compile further
        ;; accessor effective methods on the retained path. The bounded batch
        ;; checks Clamsara's recurring work, not native supervisor admission.
        (check (eql 0 batch) "Unknown exit batch allocated instrumented bytes"))))
  t)
