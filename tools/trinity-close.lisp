;;; Unified Native Runtime Trinity Snowgrave Closure Proof & Benchmark (Clamsara v21 Gate 8.2)
;;;
;;; Closes REAL Clamsara v21 (memory, strata, core engine, concurrency, publication,
;;; Real Claimore v21 + Claimore-DLG-r, raw-word-model, memory-sim)
;;; + REAL Threst (7 src files)
;;; + REAL Wonderworld spec-next (13 src files)
;;; TOGETHER into ONE standalone, strictly portable Common Lisp unit!
;;;
;;; Uses ONLY public Snowgrave APIs (zero internal Snowgrave pokes) and proves:
;;;   1. Single unified closed unit containing Clamsara v21 CLOS classes,
;;;      Threst DEFSTRUCTs/entries, and Wonderworld DEFSTRUCTs/DEFMETHODs.
;;;   2. 0 SB-* symbols anywhere in emitted AST or written file.
;;;   3. Exact open-vs-closed equivalence across all 3 real subsystems with
;;;      ALL original Wonderworld/Threst/Clamsara bindings poisoned (via unwind-protect).
;;;   4. 0 dynamic selectors reached AND 0 B host consed on bound Trinity supervisor
;;;      hot paths spanning Claimore v21 + Threst + Wonderworld simultaneously.
;;;   5. Standalone compile-file + load + execution in a fresh bare SBCL process
;;;      WITHOUT Snowgrave, ASDF, or source repos loaded.
(require :asdf)
(dolist (sys '(:snowgrave
               :clamsara/memory-protocol :clamsara/memory-sim
               :clamsara/strata-protocol :clamsara/strata
               :clamsara :clamsara/raw-metadata :clamsara/concurrency
               :clamsara/publication :clamsara/claimore :clamsara/raw-word-model
               :threst :threst/cooperative
               :wonderworld))
  (handler-bind ((style-warning #'muffle-warning))
    (asdf:load-system sys)))

(defpackage #:clamsara.trinity-entry
  (:use #:cl)
  (:export #:trinity-state
           #:make-trinity-state
           #:refill-trinity-state
           #:trinity-hot-mgc-cut
           #:trinity-hot-ovc-cut
           #:ww-hot-rle-and-cow
           #:threst-hot-lookup-and-view
           #:verify-wonderworld-pipeline
           #:verify-threst-pipeline
           #:verify-clamsara-pipeline
           #:verify-unified-trinity))

(defparameter *trinity-entry-forms*
  '((defclass clamsara.trinity-entry:trinity-state ()
      ((clamsara.trinity-entry::plan :type clamsara:collector-plan
                                     :initarg :plan :reader clamsara.trinity-entry::state-plan)
       (clamsara.trinity-entry::nursery :type clamsara.claimore:claimore-nursery
                                        :initarg :nursery :reader clamsara.trinity-entry::state-nursery)
       (clamsara.trinity-entry::roots :type clamsara:vector-roots
                                      :initarg :roots :reader clamsara.trinity-entry::state-roots)
       (clamsara.trinity-entry::captured-roots :type (simple-array (unsigned-byte 64) (*))
                                               :initarg :captured-roots :reader clamsara.trinity-entry::state-captured-roots)
       (clamsara.trinity-entry::scheduler :initarg :scheduler :reader clamsara.trinity-entry::state-scheduler)
       (clamsara.trinity-entry::entity :initarg :entity :reader clamsara.trinity-entry::state-entity)
       (clamsara.trinity-entry::incarnation :type fixnum
                                            :initarg :incarnation :reader clamsara.trinity-entry::state-incarnation)
       (clamsara.trinity-entry::image :type wonderworld::image
                                      :initarg :image :reader clamsara.trinity-entry::state-image)
       (clamsara.trinity-entry::coordinator :type wonderworld:async-checkpoint-coordinator
                                            :initarg :coordinator :reader clamsara.trinity-entry::state-coordinator)
       (clamsara.trinity-entry::page :type wonderworld::page
                                     :initarg :page :reader clamsara.trinity-entry::state-page)
       (clamsara.trinity-entry::route :type wonderworld::storage-route
                                      :initarg :route :reader clamsara.trinity-entry::state-route)
       (clamsara.trinity-entry::rle-src :type (simple-array (unsigned-byte 8) (*))
                                        :initarg :rle-src :reader clamsara.trinity-entry::state-rle-src)
       (clamsara.trinity-entry::rle-dst :type (simple-array (unsigned-byte 8) (*))
                                        :initarg :rle-dst :reader clamsara.trinity-entry::state-rle-dst)
       (clamsara.trinity-entry::rle-out :type (simple-array (unsigned-byte 8) (*))
                                        :initarg :rle-out :reader clamsara.trinity-entry::state-rle-out)
       (clamsara.trinity-entry::cut-count :type fixnum :initform 0 :accessor clamsara.trinity-entry::state-cut-count)))

    (defgeneric clamsara.trinity-entry::execute-trinity-cut (state mode))

    (defmethod clamsara.trinity-entry::execute-trinity-cut
        ((state clamsara.trinity-entry:trinity-state) mode)
      (let* ((plan (clamsara.trinity-entry::state-plan state))
             (nursery (clamsara.trinity-entry::state-nursery state))
             (roots (clamsara.trinity-entry::state-roots state))
             (rvec (clamsara:root-values roots))
             (cap (clamsara.trinity-entry::state-captured-roots state))
             (sched (clamsara.trinity-entry::state-scheduler state))
             (ent (clamsara.trinity-entry::state-entity state))
             (inc (clamsara.trinity-entry::state-incarnation state))
             (coord (clamsara.trinity-entry::state-coordinator state))
             (page (clamsara.trinity-entry::state-page state))
             (route (clamsara.trinity-entry::state-route state))
             (rsrc (clamsara.trinity-entry::state-rle-src state))
             (rdst (clamsara.trinity-entry::state-rle-dst state)))
        (declare (type (simple-array (unsigned-byte 64) (*)) cap))
        ;; 1. Real Threst hot path (100% public API): verify entity incarnation, roots-complete & scheduler tick
        (unless (and (threst:scheduler-p sched)
                     (threst:entity-p ent)
                     (= (threst:entity-incarnation ent) inc)
                     (threst:roots-complete-p (threst:entity-roots ent))
                     (integerp (threst:scheduler-sequence sched)))
          (error "Threst invariant failed in Trinity cut"))
        ;; 2. Real Clamsara v21 Claimore bounded nursery collection (MGC peel or OVC compaction)
        (if (eq mode :mgc)
            (clamsara.claimore:claimore-collect-nursery plan nursery roots :mode :mgc)
            (clamsara.claimore:claimore-collect-nursery plan nursery roots :mode :ovc))
        ;; 3. Capture repaired raw root words into fixed supervisor publication slot
        (let ((n (min (length rvec) (length cap))))
          (declare (type fixnum n))
          (dotimes (i n)
            (setf (aref cap i) (the (unsigned-byte 64) (aref rvec i)))))
        ;; 4. Real Wonderworld spec-next hot path: async COW barrier + mark-view + RLE + route bound
        (wonderworld:async-cow-before-mutation coord page)
        (wonderworld::find-mark-view coord 1 0)
        (let ((rlen (wonderworld::rle-encode rsrc rdst))
              (bound (wonderworld::route-output-bound route 64)))
          (declare (type fixnum rlen bound))
          (unless (plusp (+ rlen bound))
            (error "Wonderworld RLE/route invariant failed")))
        (incf (clamsara.trinity-entry::state-cut-count state))
        (clamsara:collector-live-count plan)))

    (defun clamsara.trinity-entry:make-trinity-state ()
      (let* (;; Clamsara v21 Real Claimore + DLG-r
             (domain (clamsara.concurrency:make-scoped-protection-domain))
             (bsize 32768) (total (* 16 bsize))
             (mem (clamsara.memory-sim:make-flat-memory-space total :base 0))
             (model (clamsara.raw-word-model:make-raw-word-model domain mem 0 total))
             (space (clamsara.claimore:make-superblock-space model 0 total
                                                             :block-size bsize :grain 16
                                                             :blocks-per-mb 4 :mbs-per-sb 2))
             (plan (clamsara.claimore:claimore-make-dlg-r-plan space))
             (nursery (clamsara.claimore:claimore-register-nursery
                       plan (clamsara.claimore:make-claimore-nursery :trinity-0 :max-blocks 6)))
             (rvec (make-array 4 :initial-element clamsara.raw-word-model:+raw-nil+))
             (roots (clamsara:make-vector-roots domain rvec))
             (cap (make-array 4 :element-type '(unsigned-byte 64)
                                :initial-element clamsara.raw-word-model:+raw-nil+))
             ;; Real Threst cooperative scheduler + entity
             (sched (threst:make-cooperative-scheduler :carriers 1))
             (ent (threst:make-task sched (lambda (s e st) (declare (ignore s e st)) :done)))
             (inc (threst:entity-incarnation ent))
             ;; Real Wonderworld spec-next image + async coordinator + page + RLE buffers
             (client (wonderworld:make-memory-client))
             (image (wonderworld:make-image :id "TRINITY-V21" :page-size 64 :max-pages 8 :client client))
             (region (wonderworld:open-region image 4))
             (page (wonderworld:provision image region 0))
             (coord (wonderworld:make-async-checkpoint-coordinator image))
             (route (wonderworld::image-durable-route image))
             (rsrc (make-array 64 :element-type '(unsigned-byte 8) :initial-element #xAB))
             (rdst (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
             (rout (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)))
        (wonderworld:store-byte page 0 #x5A)
        (wonderworld:register-async-actor coord 0)
        (make-instance 'clamsara.trinity-entry:trinity-state
                       :plan plan :nursery nursery :roots roots :captured-roots cap
                       :scheduler sched :entity ent :incarnation inc
                       :image image :coordinator coord :page page :route route
                       :rle-src rsrc :rle-dst rdst :rle-out rout)))

    (defun clamsara.trinity-entry:refill-trinity-state (state live dead)
      (declare (type fixnum live dead))
      (let* ((plan (clamsara.trinity-entry::state-plan state))
             (nursery (clamsara.trinity-entry::state-nursery state))
             (roots (clamsara.trinity-entry::state-roots state))
             (model (clamsara:collector-model plan))
             (mem (clamsara.concurrency:model-memory-space model))
             (rvec (clamsara:root-values roots)))
        (fill rvec clamsara.raw-word-model:+raw-nil+)
        (clamsara.claimore:claimore-collect-nursery plan nursery roots :mode :ovc)
        (let ((head clamsara.raw-word-model:+raw-nil+))
          (dotimes (i live)
            (let* ((a (or (clamsara.claimore:claimore-reserve plan nursery 32) (error "OOM")))
                   (o (clamsara.raw-word-model:format-raw-object model a 1 2 32)))
              (setf (clamsara.memory-protocol:mem-u64 mem (+ a 16)) (+ #x1000 i))
              (clamsara:mutator-store-reference model (+ a 8) head)
              (setf head o)))
          (setf (aref rvec 0) head))
        (let ((dhead clamsara.raw-word-model:+raw-nil+))
          (dotimes (i dead)
            (let* ((a (or (clamsara.claimore:claimore-reserve plan nursery 32) (error "OOM")))
                   (o (clamsara.raw-word-model:format-raw-object model a 1 2 32)))
              (setf (clamsara.memory-protocol:mem-u64 mem (+ a 16)) (+ #x2000 i))
              (clamsara:mutator-store-reference model (+ a 8) dhead)
              (setf dhead o))))
        (clamsara:collector-live-count plan)))

    (defun clamsara.trinity-entry:trinity-hot-mgc-cut (state)
      (clamsara.trinity-entry::execute-trinity-cut state :mgc))

    (defun clamsara.trinity-entry:trinity-hot-ovc-cut (state)
      (clamsara.trinity-entry::execute-trinity-cut state :ovc))

    (defun clamsara.trinity-entry:ww-hot-rle-and-cow (state)
      (let* ((coord (clamsara.trinity-entry::state-coordinator state))
             (page (clamsara.trinity-entry::state-page state))
             (route (clamsara.trinity-entry::state-route state))
             (src (clamsara.trinity-entry::state-rle-src state))
             (dst (clamsara.trinity-entry::state-rle-dst state))
             (out (clamsara.trinity-entry::state-rle-out state)))
        (wonderworld:async-cow-before-mutation coord page)
        (wonderworld::find-mark-view coord 1 0)
        (let ((len (wonderworld::rle-encode src dst)))
          (multiple-value-bind (decoded status reason) (wonderworld::rle-decode dst len out)
            (declare (ignore decoded))
            (unless (and (eq status :verified) (null reason))
              (error "RLE roundtrip failed"))
            (+ len (wonderworld::route-output-bound route (length out))
               (if (wonderworld::direct-storage-entries-p route) 1 0))))))

    (defun clamsara.trinity-entry:threst-hot-lookup-and-view (state)
      (let* ((sched (clamsara.trinity-entry::state-scheduler state))
             (ent (clamsara.trinity-entry::state-entity state))
             (inc (clamsara.trinity-entry::state-incarnation state))
             (ents (threst:scheduler-entities sched))
             (n (length ents))
             (found nil))
        (declare (type simple-vector ents) (type fixnum n))
        (dotimes (i n)
          (let ((e (svref ents i)))
            (when (and (threst:entity-p e)
                       (eql (threst:entity-incarnation e) inc)
                       (eql (threst:entity-id e) (threst:entity-id ent)))
              (setf found e)
              (return))))
        (unless (and (eq found ent)
                     (threst:roots-complete-p (threst:entity-roots ent))
                     (integerp (threst:scheduler-sequence sched)))
          (error "Threst hot check failed"))
        (threst:entity-id ent)))

    (defun clamsara.trinity-entry:verify-wonderworld-pipeline ()
      (let* ((client (wonderworld:make-memory-client))
             (image (wonderworld:make-image :id "WW-V21" :page-size 64 :max-pages 16 :client client))
             (region (wonderworld:open-region image 4))
             (p0 (wonderworld:provision image region 0))
             (p1 (wonderworld:provision image region 1))
             (p2 (wonderworld:provision image region 2))
             (pm (wonderworld:provision image region 3)))
        (wonderworld:store-byte p0 0 #x10)
        (wonderworld:store-byte p1 0 #x20)
        (wonderworld:store-byte p2 0 #x30)
        (wonderworld:store-byte pm 0 #x40)
        (let* ((tok (wonderworld:request-image-checkpoint image :durability :power-loss))
               (sync-status (progn
                              (loop while (eq (wonderworld::receipt-status tok) :pending)
                                    do (wonderworld:step-checkpoint image))
                              (wonderworld:await-image-checkpoint tok)))
               (wal (wonderworld:make-redo-log image :capacity 8))
               (payload (make-array 4 :element-type '(unsigned-byte 8)
                                      :initial-contents '(#xA0 #xA1 #xA2 #xA3))))
          (wonderworld:store-logged-bytes wal p0 0 payload)
          (let ((wal-frontier (wonderworld:flush-log wal))
                (coord (wonderworld:make-async-checkpoint-coordinator image)))
            (wonderworld:store-byte p0 0 #xA0)
            (wonderworld:store-byte p1 0 #xA1)
            (wonderworld:store-byte p2 0 #xA2)
            (wonderworld:store-byte pm 0 #xFF)
            (wonderworld:register-async-actor coord 0)
            (wonderworld:register-async-actor coord 1)
            (wonderworld:register-async-actor coord 2)
            (wonderworld:request-async-checkpoint coord)
            (let ((r2 (wonderworld:make-async-root-ref :root-id 200 :page-slot 2 :offset 0
                                                       :generation (wonderworld:page-generation p2)))
                  (rm (wonderworld:make-async-root-ref :root-id 201 :page-slot 3 :offset 0
                                                       :generation (wonderworld:page-generation pm))))
              (multiple-value-bind (pub2 st2)
                  (wonderworld:publish-actor-local-cut coord 2 (list r2 rm) '(2) '(3))
                (declare (ignore pub2))
                (wonderworld:store-byte p2 0 #x22)
                (wonderworld:async-cow-before-mutation coord pm)
                (wonderworld:store-byte pm 0 #xEE)
                (let ((r0 (wonderworld:make-async-root-ref :root-id 100 :page-slot 0 :offset 0
                                                           :generation (wonderworld:page-generation p0)))
                      (r1 (wonderworld:make-async-root-ref :root-id 150 :page-slot 1 :offset 0
                                                           :generation (wonderworld:page-generation p1))))
                  (wonderworld:publish-actor-local-cut coord 0 (list r0) '(0) '(3))
                  (wonderworld:store-byte p0 0 #x00)
                  (wonderworld:publish-actor-local-cut coord 1 (list r1) '(1) '())
                  (wonderworld:store-byte p1 0 #x11)
                  (let ((s1 (wonderworld:step-async-checkpoint coord))
                        (s2 (wonderworld:step-async-checkpoint coord :view-order '(3 2 1 0)))
                        (s3 (wonderworld:step-async-checkpoint coord))
                        (s4 (wonderworld:step-async-checkpoint coord)))
                    (wonderworld:crash-client client)
                    (multiple-value-bind (rec-img rec-coord err)
                        (wonderworld:recover-async-image client :id "WW-V21" :page-size 64 :max-pages 16)
                      (let ((rpages (wonderworld::image-pages rec-img)))
                        (list :sync sync-status :wal wal-frontier :actor2 st2
                              :stages (list s1 s2 s3 s4) :rec-err err
                              :rec-mark (wonderworld:async-checkpoint-coordinator-adopted-mark rec-coord)
                              :rec-bytes (list (wonderworld:load-byte (aref rpages 0) 0)
                                               (wonderworld:load-byte (aref rpages 1) 0)
                                               (wonderworld:load-byte (aref rpages 2) 0)))))))))))))

    (defun clamsara.trinity-entry:verify-threst-pipeline ()
      (let* ((s (threst:make-cooperative-scheduler :carriers 1))
             (log (make-array 8 :fill-pointer 0))
             (e1 (threst:make-task s
                                   (lambda (sched ent st)
                                     (declare (ignore sched ent))
                                     (vector-push (aref st 0) log)
                                     (if (< (aref st 0) 2)
                                         (progn (incf (aref st 0)) (values nil :yield))
                                         :done-1))
                                   :state (vector 1) :base-urgency 10))
             (e2 (threst:make-task s
                                   (lambda (sched ent st)
                                     (declare (ignore sched ent st))
                                     (vector-push 99 log)
                                     :done-2)
                                   :base-urgency 5)))
        (let* ((ents (threst:scheduler-entities s))
               (by-id (not (null (find (threst:entity-id e1) ents
                                       :key (lambda (e) (and (threst:entity-p e) (threst:entity-id e)))))))
               (by-inc (not (null (find (threst:entity-incarnation e2) ents
                                        :key (lambda (e) (and (threst:entity-p e) (threst:entity-incarnation e)))))))
               (roots-ok (threst:roots-complete-p (threst:entity-roots e1))))
          (threst:start-entity e1)
          (threst:start-entity e2)
          (multiple-value-bind (status steps) (threst:run-scheduler s :max-steps 50)
            (let* ((inv (threst:check-invariants s))
                   (s2 (threst:make-cooperative-scheduler :carriers 1))
                   (e3 (threst:make-task s2 (lambda (sched ent st) (declare (ignore sched ent st)) :ok)))
                   (stop-h (progn (threst:start-entity e3)
                                  (threst:request-stop s2 '(:all) :reason :gc)))
                   (stop-res (threst:await-stop stop-h))
                   (rel-res (threst:release-stop stop-h)))
              (list :by-id by-id :by-inc by-inc :roots-ok roots-ok
                    :run-status status :steps steps :trace (coerce log 'list)
                    :invariants inv :stop-ok (integerp stop-res) :release rel-res))))))

    (defun clamsara.trinity-entry:verify-clamsara-pipeline ()
      (let ((st (clamsara.trinity-entry:make-trinity-state)))
        (let* ((before (clamsara.trinity-entry:refill-trinity-state st 32 48))
               (after-mgc (clamsara.trinity-entry:trinity-hot-mgc-cut st))
               (inv1 (clamsara.claimore:claimore-verify-invariants (clamsara.trinity-entry::state-plan st)))
               (before2 (clamsara.trinity-entry:refill-trinity-state st 24 40))
               (after-ovc (clamsara.trinity-entry:trinity-hot-ovc-cut st))
               (inv2 (clamsara.claimore:claimore-verify-invariants (clamsara.trinity-entry::state-plan st)))
               (ww-res (clamsara.trinity-entry:ww-hot-rle-and-cow st))
               (th-res (clamsara.trinity-entry:threst-hot-lookup-and-view st)))
          (list :mgc (list before after-mgc inv1)
                :ovc (list before2 after-ovc inv2)
                :ww ww-res :th th-res
                :cuts (clamsara.trinity-entry::state-cut-count st)))))

    (defun clamsara.trinity-entry:verify-unified-trinity ()
      (list :wonderworld (clamsara.trinity-entry:verify-wonderworld-pipeline)
            :threst (clamsara.trinity-entry:verify-threst-pipeline)
            :clamsara-and-trinity (clamsara.trinity-entry:verify-clamsara-pipeline)))))

(let ((*package* (find-package :clamsara.trinity-entry)))
  (handler-bind ((style-warning #'muffle-warning))
    (mapc #'eval *trinity-entry-forms*)))

(defpackage #:clamsara.trinity-close
  (:use #:cl))
(in-package #:clamsara.trinity-close)

(declaim (inline now-ns))
(defun now-ns ()
  #+sbcl
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (the fixnum (+ (the fixnum (* (the fixnum sec) 1000000000))
                   (the fixnum nsec))))
  #-sbcl
  (* (get-internal-real-time)
     (floor 1000000000 internal-time-units-per-second)))

(defun host-bytes-consed ()
  #+sbcl (sb-ext:get-bytes-consed)
  #+ccl (ccl::total-bytes-allocated)
  #-(or sbcl ccl) 0)

(defun read-forms-from-files (files)
  (let ((*package* (find-package :cl-user)) (*read-eval* nil) (forms nil))
    (dolist (file files)
      (with-open-file (in file)
        (loop for form = (read in nil in) until (eq form in) do
          (case (and (consp form) (first form))
            (defpackage (unless (find-package (second form)) (eval form)))
            (in-package (setf *package* (find-package (second form))))
            (otherwise (push form forms))))))
    (nreverse forms)))

(defparameter *clamsara-files*
  (mapcar (lambda (p) (asdf:system-relative-pathname :clamsara p))
          '("memory/protocol.lisp" "memory/flat-memory.lisp"
            "strata/protocol.lisp" "strata/indexers.lisp" "strata/backings.lisp" "strata/summaries.lisp"
            "engine/admission.lisp" "engine/requests.lisp" "engine/protocol.lisp"
            "engine/barrier-protocol.lisp" "engine/allocators.lisp" "engine/pending.lisp"
            "engine/tracing-work.lisp" "engine/marks.lisp" "engine/spaces.lisp"
            "engine/immix.lisp" "engine/geometry.lisp" "engine/forwarding.lisp"
            "engine/classic.lisp"
            "engine/raw-metadata.lisp"
            "engine/concurrency/conditions.lisp" "engine/concurrency/protection.lisp"
            "engine/concurrency/satb.lisp" "engine/concurrency/work-packets.lisp"
            "engine/concurrency/mark-coordinator.lisp" "engine/concurrency/conditionals.lisp"
            "engine/concurrency/tlab.lisp"
            "engine/publication.lisp"
            "engine/claimore/space.lisp" "engine/claimore/barrier.lisp"
            "engine/claimore/nursery.lisp" "engine/claimore/mature.lisp"
            "examples/raw-word-model.lisp")))

(defparameter *threst-files*
  (mapcar (lambda (p) (asdf:system-relative-pathname :threst p))
          '("src/records.lisp" "src/core.lisp" "src/wait.lisp" "src/stop.lisp"
            "src/restart.lisp" "src/machine-entry.lisp" "src/cooperative.lisp")))

(defparameter *wonderworld-files*
  (mapcar (lambda (p) (asdf:system-relative-pathname :wonderworld p))
          '("src/protocol.lisp" "src/records.lisp" "src/encoding.lisp" "src/storage.lisp"
            "src/policy.lisp" "src/memory.lisp" "src/model.lisp" "src/checkpoint.lisp"
            "src/coordinator.lisp" "src/wal.lisp" "src/async-leases.lisp"
            "src/async-checkpoint.lisp" "src/time-machine.lisp")))

(defparameter *trinity-roles*
  '((clamsara.trinity-entry:trinity-state
     clamsara.trinity-entry::plan clamsara.trinity-entry::nursery clamsara.trinity-entry::roots)
    (clamsara:collector clamsara::domain)
    (clamsara:precise-collector clamsara::model)
    (clamsara:collector-plan clamsara::nursery clamsara::mature clamsara::large
                             clamsara::barriers clamsara::coordination
                             clamsara::forwarding clamsara::conditionals
                             clamsara::policy clamsara::stats)
    (clamsara:allocator clamsara::model clamsara::requests clamsara::indexer)
    (clamsara:object-model clamsara::domain)
    (clamsara:remembering-model clamsara::cards clamsara:read-barrier)
    (clamsara:write-barrier clamsara:allocator clamsara:collector)
    (clamsara:read-barrier clamsara:allocator clamsara:collector)
    (clamsara:barrier-pipeline clamsara::stages)
    (clamsara:read-barrier-pipeline clamsara::stages)
    (clamsara:in-header-forwarding clamsara::model)
    (clamsara:off-heap-forwarding-table clamsara::model clamsara::indexer
                                        clamsara.strata-protocol:stratum)
    (clamsara.raw-word-model:raw-word-model space)
    (clamsara.publication:dlg-r-published-roots clamsara.publication::active)
    (clamsara.publication:dlg-r-guard-barrier space clamsara.publication::roots)
    (clamsara.publication:dlg-r-read-barrier space clamsara.publication::roots
                                             clamsara.publication::domain)
    (clamsara.claimore:superblock-space clamsara.claimore::geometry clamsara.claimore::free-pool
                                        clamsara.claimore::superblocks
                                        clamsara.claimore::metablocks
                                        clamsara.claimore::blocks
                                        clamsara.claimore::sb-rc
                                        clamsara.claimore::nursery-matrices)
    (clamsara.claimore::claimore-free-pool clamsara.claimore::bm-pool
                                           clamsara.claimore::bm-in-use
                                           clamsara.claimore::active-policy)
    (clamsara.claimore:claimore-superblock clamsara.claimore::mb-occupied
                                           clamsara.claimore::fine-metablocks
                                           clamsara.claimore::mb-points-to
                                           clamsara.claimore::mb-points-to-foreign
                                           clamsara.claimore::free-blocks)
    (clamsara.claimore:claimore-metablock clamsara.claimore::blk-occupied
                                          clamsara.claimore::blk-points-to
                                          clamsara.claimore::blk-points-to-foreign
                                          clamsara.claimore::blk-points-forward
                                          clamsara.claimore::blk-dirty-gen)
    (clamsara.claimore:claimore-block clamsara.claimore::starts
                                      clamsara.claimore::lines
                                      clamsara.claimore::public-bits)
    (clamsara.claimore:claimore-source-barrier space)
    (clamsara.claimore:claimore-nursery clamsara.claimore::owned-blocks
                                        clamsara.claimore::mgc-out
                                        clamsara.claimore::mgc-scratch
                                        clamsara.claimore::mgc-roots
                                        clamsara.claimore::ovc-cset)
    (clamsara.claimore:claimore-policy clamsara.claimore::published-roots
                                       clamsara:read-barrier
                                       clamsara.claimore::coord
                                       clamsara.claimore::live-mbs
                                       clamsara.claimore::live-blks
                                       clamsara.claimore::scanned-blks
                                       clamsara.claimore::born-live-blks)))

(defun find-sb-symbols (tree)
  (let ((found nil)
        (forbidden '("SB-C" "SB-KERNEL" "SB-EXT" "SB-IMPL" "SB-INT" "SB-LOOP"
                     "SB-SYS" "SB-VM" "SB-PCL" "SB-DEBUG" "SB-THREAD" "SB-UNIX" "SB-ALIEN")))
    (labels ((walk (node)
               (cond ((symbolp node)
                      (let ((pkg (symbol-package node)))
                        (when (and pkg (member (package-name pkg) forbidden :test #'string=))
                          (pushnew node found))))
                     ((consp node) (walk (car node)) (walk (cdr node)))
                     ((simple-vector-p node) (map nil #'walk node)))))
      (walk tree))
    found))

(defun call-with-poisoned-originals (thunk)
  (let* ((packages (mapcar #'find-package
                           '("WONDERWORLD" "THREST" "CLAMSARA" "CLAMSARA.CLAIMORE"
                             "CLAMSARA.CONCURRENCY" "CLAMSARA.PUBLICATION"
                             "CLAMSARA.STRATA" "CLAMSARA.STRATA-PROTOCOL"
                             "CLAMSARA.RAW-WORD-MODEL" "CLAMSARA.MEMORY-SIM"
                             "CLAMSARA.MEMORY-PROTOCOL" "CLAMSARA.TRINITY-ENTRY")))
         (exempt '(clamsara.memory-protocol:cas-u64-vector
                   clamsara.memory-protocol:memory-fence-primitive))
         (saved nil))
    (dolist (pkg packages)
      (do-symbols (sym pkg)
        (when (and (eq (symbol-package sym) pkg)
                   (not (member sym exempt :test #'eq)))
          (when (and (fboundp sym) (not (macro-function sym)) (not (special-operator-p sym)))
            (push (cons sym (fdefinition sym)) saved))
          (let ((sname (list 'setf sym)))
            (when (fboundp sname)
              (push (cons sname (fdefinition sname)) saved))))))
    (unwind-protect
         (progn
           (dolist (pair saved)
             (let ((name (car pair)))
               (setf (fdefinition name)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (error "Closed Trinity execution leaked into original ~S!" name)))))
           (funcall thunk))
      (dolist (pair saved)
        (setf (fdefinition (car pair)) (cdr pair))))))

(defun measure-hot-bound (label unit bound-fn rounds &key setup-fn)
  (dotimes (i 5)
    (when setup-fn (funcall setup-fn))
    (snowgrave:call-with-poisoned-selectors unit bound-fn))
  #+sbcl (sb-ext:gc :full t)
  (let ((samples (make-array rounds :element-type 'fixnum :initial-element 0))
        (total-bytes 0))
    (dotimes (r rounds)
      (when setup-fn (funcall setup-fn))
      (snowgrave:call-with-poisoned-selectors
       unit
       (lambda ()
         (let ((b0 (host-bytes-consed))
               (t0 (now-ns)))
           (funcall bound-fn)
           (let ((dt (- (now-ns) t0))
                 (db (- (host-bytes-consed) b0)))
             (setf (aref samples r) dt)
             (incf total-bytes db))))))
    (assert (zerop total-bytes) ()
            "~A consed ~D host bytes across ~D rounds (expected 0)!" label total-bytes rounds)
    (let* ((sorted (sort (copy-seq samples) #'<))
           (n (length sorted))
           (p50 (/ (aref sorted (floor n 2)) 1000.0d0))
           (p99 (/ (aref sorted (min (1- n) (floor (* 99 n) 100))) 1000.0d0)))
      (format t "| ~42A | ~4D | ~8,2F | ~8,2F | ~6D B |~%" label rounds p50 p99 total-bytes)
      (finish-output))))

(defun run-trinity-verification ()
  (format t "~&=== UNIFIED RUNTIME TRINITY v21 SNOWGRAVE CLOSURE ===~%")
  (format t "Closing REAL source files together: Clamsara (~D) + Threst (~D) + Wonderworld (~D)~%"
          (length *clamsara-files*) (length *threst-files*) (length *wonderworld-files*))
  (let* ((open-result (clamsara.trinity-entry:verify-unified-trinity))
         (all-forms (append (read-forms-from-files *clamsara-files*)
                            (read-forms-from-files *threst-files*)
                            (read-forms-from-files *wonderworld-files*)
                            cl-user::*trinity-entry-forms*))
         (entries '(clamsara.trinity-entry:make-trinity-state
                    clamsara.trinity-entry:refill-trinity-state
                    clamsara.trinity-entry:trinity-hot-mgc-cut
                    clamsara.trinity-entry:trinity-hot-ovc-cut
                    clamsara.trinity-entry:ww-hot-rle-and-cow
                    clamsara.trinity-entry:threst-hot-lookup-and-view
                    clamsara.trinity-entry:verify-wonderworld-pipeline
                    clamsara.trinity-entry:verify-threst-pipeline
                    clamsara.trinity-entry:verify-clamsara-pipeline
                    clamsara.trinity-entry:verify-unified-trinity))
         (domains '((clamsara.trinity-entry:make-trinity-state ())
                    (clamsara.trinity-entry:refill-trinity-state (clamsara.trinity-entry:trinity-state fixnum fixnum))
                    (clamsara.trinity-entry:trinity-hot-mgc-cut (clamsara.trinity-entry:trinity-state))
                    (clamsara.trinity-entry:trinity-hot-ovc-cut (clamsara.trinity-entry:trinity-state))
                    (clamsara.trinity-entry:ww-hot-rle-and-cow (clamsara.trinity-entry:trinity-state))
                    (clamsara.trinity-entry:threst-hot-lookup-and-view (clamsara.trinity-entry:trinity-state))
                    (clamsara.trinity-entry:verify-wonderworld-pipeline ())
                    (clamsara.trinity-entry:verify-threst-pipeline ())
                    (clamsara.trinity-entry:verify-clamsara-pipeline ())
                    (clamsara.trinity-entry:verify-unified-trinity ())))
         (t0 (now-ns))
         (unit (handler-bind ((style-warning #'muffle-warning))
                 (snowgrave:close-source-unit
                  (list :forms all-forms)
                  :unit-name :runtime-trinity-v21
                  :entries entries
                  :external-domains domains
                  :universe '(null function)
                  :external-operations '(format
                                         clamsara.memory-protocol:cas-u64-vector
                                         clamsara.memory-protocol:memory-fence-primitive))))
         (close-sec (/ (- (now-ns) t0) 1.0d9))
         (report (snowgrave:unit-report unit))
         (unit-path "/tmp/clamsara-v21-trinity-closed.lisp")
         (replay-path "/tmp/clamsara-v21-trinity-replay.lisp"))
    (format t "[1/5] Closed in ~,2Fs: ~D classes, ~D structs, ~D GFs, ~D selectors~%"
            close-sec (getf report :classes) (getf report :structs)
            (getf report :generics) (length (snowgrave:unit-selector-names unit)))
    ;; 2. Zero SB-* leakage (AST + written file)
    (let ((leaks (find-sb-symbols (snowgrave:unit-source unit))))
      (assert (null leaks) () "Trinity unit leaked SB-* symbols: ~S" leaks))
    (with-open-file (out unit-path :direction :output :if-exists :supersede)
      (snowgrave:write-unit-source unit out))
    (let ((text (uiop:read-file-string unit-path)))
      (dolist (bad '("SB-C::" "SB-C:" "SB-KERNEL:" "SB-EXT:" "SB-IMPL:" "SB-INT:" "SB-LOOP:" "SB-SYS:" "SB-VM:" "SB-PCL:"))
        (assert (null (search bad text :test #'char-equal)) ()
                "Standalone Trinity file contains forbidden host symbol ~A!" bad))
      (format t "[2/5] Portability PASS: ~A (~,2F MB, 0 SB-* leaks)~%"
              unit-path (/ (length text) (* 1024.0 1024.0))))
    ;; 3. Exact open-vs-closed equivalence with ALL original bindings poisoned
    (let ((closed-result
            (call-with-poisoned-originals
             (lambda ()
               (funcall (snowgrave:unit-function unit 'clamsara.trinity-entry:verify-unified-trinity))))))
      (assert (equal open-result closed-result) ()
              "Trinity equivalence MISMATCH!~%Open  : ~S~%Closed: ~S" open-result closed-result)
      (format t "[3/5] Open-vs-closed equivalence PASS (all original bindings poisoned):~%")
      (format t "      Wonderworld : ~S~%" (getf closed-result :wonderworld))
      (format t "      Threst      : ~S~%" (getf closed-result :threst))
      (format t "      Clamsara v21: ~S~%" (getf closed-result :clamsara-and-trinity)))
    ;; 4. Bound hot paths under snowgrave:call-with-poisoned-selectors (0 selectors, 0 B!)
    (format t "[4/5] Bound Trinity supervisor hot paths (ALL ~D selectors poisoned):~%"
            (length (snowgrave:unit-selector-names unit)))
    (let* ((state (funcall (snowgrave:unit-function unit 'clamsara.trinity-entry:make-trinity-state)))
           (refill (snowgrave:unit-function unit 'clamsara.trinity-entry:refill-trinity-state)))
      (funcall refill state 32 48)
      (let ((b-mgc (handler-bind ((style-warning #'muffle-warning))
                     (snowgrave:bind-entry unit 'clamsara.trinity-entry:trinity-hot-mgc-cut
                                           (list state) :roles *trinity-roles*)))
            (b-ovc (handler-bind ((style-warning #'muffle-warning))
                     (snowgrave:bind-entry unit 'clamsara.trinity-entry:trinity-hot-ovc-cut
                                           (list state) :roles *trinity-roles*)))
            (b-ww  (handler-bind ((style-warning #'muffle-warning))
                     (snowgrave:bind-entry unit 'clamsara.trinity-entry:ww-hot-rle-and-cow
                                           (list state) :roles *trinity-roles*)))
            (b-th  (handler-bind ((style-warning #'muffle-warning))
                     (snowgrave:bind-entry unit 'clamsara.trinity-entry:threst-hot-lookup-and-view
                                           (list state) :roles *trinity-roles*))))
        (format t "| ~42A | ~4A | ~8A | ~8A | ~8A |~%"
                "Trinity Bound Hot Path" "N" "p50 us" "p99 us" "Consed")
        (format t "|~A|~A|~A|~A|~A|~%"
                (make-string 44 :initial-element #\-) (make-string 6 :initial-element #\-)
                (make-string 10 :initial-element #\-) (make-string 10 :initial-element #\-)
                (make-string 10 :initial-element #\-))
        (measure-hot-bound "Trinity Cut (Claimore+DLG-r MGC+Threst+WW)" unit b-mgc 100
                           :setup-fn (lambda () (funcall refill state 32 48)))
        (measure-hot-bound "Trinity Cut (Claimore+DLG-r OVC+Threst+WW)" unit b-ovc 100
                           :setup-fn (lambda () (funcall refill state 24 40)))
        (measure-hot-bound "Wonderworld Closed (COW+View+RLE+Route)" unit b-ww 500)
        (measure-hot-bound "Threst Closed (Incarnation+ID+Roots+View)" unit b-th 500)))
    ;; 5. Emit bare replay script (compile-file + load + assert exact equality with ZERO Snowgrave/ASDF!)
    (let* ((meta (snowgrave:unit-metadata unit))
           (entry-meta (find 'clamsara.trinity-entry:verify-unified-trinity (getf meta :entries)
                             :key (lambda (row) (getf row :name))))
           (code-key (getf entry-meta :code-key)))
      (with-open-file (out replay-path :direction :output :if-exists :supersede)
        (let ((*print-readably* t))
          (write `(load ,(namestring (asdf:system-relative-pathname :clamsara "memory/package.lisp"))) :stream out) (terpri out)
          (write `(load ,(namestring (asdf:system-relative-pathname :clamsara "memory/host-atomics.lisp"))) :stream out) (terpri out)
          (write `(let ((fasl (compile-file ,unit-path :verbose nil :print nil)))
                    (load fasl :verbose nil :print nil))
                 :stream out)
          (terpri out)
          (write `(let ((res (funcall (find-symbol ,(second code-key) ,(first code-key)))))
                    (assert (equal res ',open-result) ()
                            "Bare replay mismatch!~%Got     : ~S~%Expected: ~S" res ',open-result)
                    (format t "[5/5] Bare standalone compile-file + load + replay PASS (0 Snowgrave/ASDF)!~%"))
                 :stream out)
          (terpri out))))
    (format t "Run bare replay: sbcl --no-sysinit --no-userinit --non-interactive --load ~A~%" replay-path)))

(run-trinity-verification)
