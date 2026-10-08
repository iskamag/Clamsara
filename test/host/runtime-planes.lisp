;;;; Independent physical planes through the real construction/provider path.
(defpackage #:clamsara.host.runtime-planes.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-runtime-plane-tests))
(in-package #:clamsara.host.runtime-planes.test)

(defclass plane-clients (clamsara::simulator-clients)
  ((mode :initarg :mode :reader mode) (plan :initarg :plan :reader plan)
   (acquired :initform nil :accessor acquired) (released :initform nil :accessor released)
   (construction :initform nil :accessor construction)
   (receipts :initform nil :accessor receipts)
   (first-handle :initform nil :accessor first-handle)))

(defmethod clamsara::%acquire-construction-resource :around
    ((clients plane-clients) context description placement)
  (setf (construction clients) context)
  (let* ((index (position (clamsara::%resource-description-identity description)
                          (clamsara::%plan-object-resource-ids (plan clients)) :test #'eql))
         (mode (mode clients)) (actual description))
    (when (and (eql index 3) (eq mode :throw))
      (throw :plane-exit (values :original-exit 17)))
    (when (and index (integerp mode) (= index mode))
      (error "Known no-effect acquisition failure at plane ~D" index))
    (when (and index (eq mode :oversized))
      (setf actual (copy-structure description))
      (incf (clamsara::%resource-description-logical-entry-bound actual) 3)
      (incf (clamsara::%resource-description-minimum-physical-bytes actual) 24))
    (multiple-value-bind (handle physical entries auxiliary release)
        (call-next-method clients context actual placement)
      (push (clamsara::%resource-description-identity description) (acquired clients))
      (push release (receipts clients))
      (when (eql index 0) (setf (first-handle clients) handle))
      (when (or (and (eq mode :suffix-alias) (eql index 7))
                (and (eq mode :offset-alias) (eql index 2))
                (and (eq mode :index-alias)
                     (eql (clamsara::%resource-description-identity description)
                          (clamsara::%plan-index-resource-id (plan clients)))))
        (setf handle (first-handle clients)))
      (when (and (eql index 3) (member mode '(:short :bad-type :small-handle :bad-aux :alias)))
        (ecase mode
          (:short (decf entries)) (:bad-type (setf handle (make-string entries)))
          (:small-handle (setf handle (make-array (1- entries))))
          (:bad-aux (setf auxiliary 0)) (:alias (setf handle (first-handle clients)))))
      (when (and (eql index 2)
                 (member mode '(:offset-short :offset-bad-type :offset-bad-width
                                :offset-small-handle :offset-bad-aux)))
        (ecase mode
          (:offset-short (decf entries))
          (:offset-bad-type (setf handle (make-array entries :initial-element 0)))
          (:offset-bad-width
           (setf handle (make-array entries :element-type '(unsigned-byte 16) :initial-element 0)))
          (:offset-small-handle
           (setf handle (make-array (1- entries) :element-type '(unsigned-byte 32) :initial-element 0)))
          (:offset-bad-aux (setf auxiliary 0))))
      (values handle physical entries auxiliary release))))

(defmethod clamsara::%release-acquired-construction-resource :before
    ((clients plane-clients) (receipt clamsara::%simulator-resource))
  (push (clamsara::%simulator-resource-identity receipt) (released clients)))

(defun fixture (mode)
  (let* ((roots (make-simulator-root-client :provider-capacity 4 :root-capacity 64))
         (coordinator (make-simulator-coordinator roots :stop-capacity 32 :await-bound 32))
         (model (make-host-object-model :capacity 32 :max-object-bytes 256
                                       :stage-capacity 1 :handle-capacity 4))
         (from (make-semispace-space :name :from
                :object-start-map (make-object-start-marks :domain (make-metadata-domain :base 4096 :limit 4352 :granularity 16))
                :forwarding (make-side-forwarding :domain (make-metadata-domain :base 4096 :limit 4352 :granularity 16))
                :extent 256 :packing-quantum 16 :role :allocation))
         (to (make-semispace-space :name :to
              :object-start-map (make-object-start-marks :domain (make-metadata-domain :base 4352 :limit 4608 :granularity 16))
              :forwarding (make-side-forwarding :domain (make-metadata-domain :base 4352 :limit 4608 :granularity 16))
              :extent 256 :packing-quantum 16 :role :reserve))
         (registry (make-sequential-finalizer-registry :capacity 4 :root-client roots))
         (diagnostics (make-simulator-diagnostics))
         (plan (make-semispace-plan :from-space from :to-space to :root-client roots
                                   :coordinator coordinator :diagnostics diagnostics :registry registry
                                   :trace-capacity 95 :conditional-capacity 4 :finalizer-capacity 4 :packing-quantum 16))
         (clients (make-instance 'plane-clients :mode mode :plan plan :model model :roots roots
                   :coordinator coordinator :address-space (make-simulator-address-space
                       :base 4096 :byte-extent 512 :alignment 16 :page-size 256 :coordinator coordinator)
                   :atomics (make-host-atomics) :diagnostics diagnostics :profile :sequential-host)))
    (values plan clients)))

(defun check-released-receipts (clients)
  (check (equal (reverse (acquired clients)) (released clients)) "Resource reverse-release order changed")
  (check (= (length (acquired clients)) (length (receipts clients))) "Returned receipt inventory incomplete")
  (dolist (receipt (receipts clients))
    (check (and (clamsara::%simulator-resource-released-p receipt)
                (null (clamsara::%simulator-resource-handle receipt))
                (null (clamsara::%simulator-resource-manifest receipt))
                (null (clamsara::%simulator-resource-manifest-seen receipt))
                (null (clamsara::%simulator-resource-physical-padding receipt))
                (null (clamsara::%simulator-resource-auxiliary-reserve receipt)))
           "Attempted cleanup did not settle actual returned receipt")))

(defun positive-history (mode)
  (multiple-value-bind (plan clients) (fixture mode)
    (let* ((configuration (construct-plan plan clients)) (cycle (clamsara::%plan-cycle plan))
           (ids (clamsara::%plan-object-resource-ids plan)) (handles nil) (total 0))
      (check (clamsara::%checkpoint-runtime-object-family-p plan) "Actual independent family invalid")
      ;; Matching vectors cannot make a context with a different decoding
      ;; role admissible. Restore the actual cold role before any collection.
      (let ((trace (clamsara::%cycle-trace cycle)))
        (unwind-protect
             (progn
               (change-class trace 'clamsara::sequential-trace-context)
               (check (not (clamsara::%checkpoint-runtime-object-family-p plan))
                      "Absolute decoder admitted for relative vectors"))
          (change-class trace 'clamsara::relative-address-trace-context)))
      (loop for id across ids for i from 0 do
        (multiple-value-bind (handle present physical entries auxiliary)
            (construction-resource (construction clients) id)
          (let ((expected (clamsara::%runtime-object-resource-entry-count plan i)))
            (check (and present (= entries (+ expected (if (eq mode :oversized) 3 0)))
                        (>= physical (clamsara::%runtime-object-resource-minimum plan i entries))
                        (>= auxiliary (clamsara::%runtime-object-resource-auxiliary i)))
                   "Plane capacity/account changed")
            (check (not (member handle handles :test #'eq)) "Plane backing aliases")
            (push handle handles) (incf total expected)
            (when (< i 7)
              (let ((view (clamsara::%runtime-object-plane cycle i)))
                (check (clamsara::%runtime-object-view-bound-p
                        view handle 0 expected
                        (clamsara::%runtime-object-resource-element-type plan i))
                       "Exact prefix view missing")
                (setf (aref view (1- expected)) i)
                (when (eq mode :oversized)
                  (check (eql (if (member i '(0 2)) 0 nil) (aref handle expected))
                         "Unclaimed overprovision tail overwritten")))))))
      (check (= total (clamsara::%runtime-object-entry-count 95 4 4 2)) "Logical total changed")
      (loop for i below 7 do
        (check (= i (aref (clamsara::%runtime-object-plane cycle i) 94)) "Independent tail write aliased")
        (setf (aref (clamsara::%runtime-object-plane cycle i) 94)
              (if (member i '(0 2)) 0 nil)))
      ;; Carried all-zero vectors must stay tied to exact acquired owner IDs.
      (loop for i below 7
            for slot in '(clamsara::source-addresses clamsara::states clamsara::work-addresses
                          clamsara::movement-old clamsara::movement-new
                          clamsara::death-starts clamsara::retirement-starts) do
        (let* ((owner (if (< i 3) (clamsara::%cycle-trace cycle) cycle))
               (old (slot-value owner slot)))
          (dolist (replacement (list (make-array 95 :initial-element nil)
                                    (make-array 94 :initial-element nil)
                                    (clamsara::%runtime-object-plane cycle (mod (1+ i) 7))))
            (unwind-protect
                 (progn (setf (slot-value owner slot) replacement)
                        (check (not (clamsara::%checkpoint-runtime-object-family-p plan)) "Foreign/truncated/swapped checkpoint plane accepted"))
              (setf (slot-value owner slot) old)))))
      (let ((old (clamsara::%conditional-kind cycle))
            (source (clamsara::%conditional-source cycle)))
        (unwind-protect
             (progn (setf (slot-value cycle 'clamsara::conditional-kind) source)
                    (check (not (clamsara::%checkpoint-runtime-object-family-p plan)) "Suffix views overlap"))
          (setf (slot-value cycle 'clamsara::conditional-kind) old)))
      (let ((old (aref ids 3)))
        (unwind-protect
             (progn (setf (aref ids 3) (aref ids 2))
                    (check (not (clamsara::%checkpoint-runtime-object-family-p plan)) "Duplicate carried IDs accepted"))
          (setf (aref ids 3) old)))
      (dolist (slot '(clamsara::conditional-capacity clamsara::finalizer-capacity))
        (let ((old (slot-value plan slot)))
          (unwind-protect
               (dolist (value (list most-positive-fixnum :invalid -1))
                 (setf (slot-value plan slot) value)
                 (check (not (clamsara::%checkpoint-runtime-object-family-p plan)) "Malformed suffix capacity validated"))
            (setf (slot-value plan slot) old))))
      (check (eq :complete (shutdown-configuration configuration)) "Independent family shutdown refused")
      (check-released-receipts clients))))

(defun negative-history (mode)
  (multiple-value-bind (plan clients) (fixture mode)
    (if (eq mode :throw)
        (check (equal '(:original-exit 17) (multiple-value-list (catch :plane-exit (construct-plan plan clients))))
               "Unknown original exit changed")
        (check (handler-case (progn (construct-plan plan clients) nil) (error () t)) "Malformed/failed plane published"))
    (when (integerp mode)
      (check (= (1+ mode) (length (acquired clients))) "Failure did not occur at exact plane")
      (check (not (member (aref (clamsara::%plan-object-resource-ids plan) mode) (acquired clients) :test #'eql))
             "No-effect failed acquisition returned a receipt"))
    (check (and (construction clients)
                (not (eq :published (clamsara::%configuration-state
                                     (clamsara::construction-configuration (construction clients))))))
           "Failed construction published")
    (check-released-receipts clients)
    (check (null (clamsara::%simulator-active-layout (clamsara::construction-address-space-client clients)))
           "Failed construction retained installed layout")))

(defun relative-address-history (algorithm base)
  ;; Actual relocation/reuse at addresses wider than 32 bits. The packed
  ;; representation constrains byte offsets, never absolute managed addresses.
  (with-quality-world (world :algorithm algorithm :base base :extent 256
                            :trace-capacity 32 :conditional-capacity 16)
    (let* ((a (allocate-node world 11)) (b (allocate-node world 12))
           (plan (world-plan world)) (trace (clamsara::%cycle-trace (clamsara::%plan-cycle plan))))
      (set-world-root world 0 a)
      (set-node-slot world a 1 b)
      (set-node-slot world b 2 a)
      (allocate-node world 99)
      (dotimes (round 3)
        (check (eq :complete (cycle-result-status (collect-world world)))
               "Relative-address ~S cycle ~D failed" algorithm round)
        (let* ((current (read-world-root world 0))
               (child (read-node-slot world current 1)))
          (check (= 11 (read-node-slot world current 0)) "Root payload changed")
          (check (= 12 (read-node-slot world child 0)) "Child payload changed")
          (check (eql current (read-node-slot world child 2)) "Cycle reference changed")
          (check (<= base (reference-address (world-model world) current))
                 "Absolute address was narrowed"))
        (dolist (storage (list (clamsara::%trace-source-addresses trace)
                              (clamsara::%trace-work-addresses trace)))
          (check (and (not (eq t (array-element-type storage)))
                      (typep storage '(array (unsigned-byte 32) (*))))
                 "Offset storage remained a full object plane")
          (check (= 32 (length storage)) "Logical trace capacity changed")
          (check (loop for code across storage always (<= 0 code 256))
                 "Absolute address leaked into offset storage"))
        (check (clamsara::%checkpoint-runtime-object-family-p plan)
               "Real packed owner family invalid after collection")
        (allocate-node world (+ 100 round)))
      ;; Corruption is rejected before a work reference is reconstructed.
      (let* ((offsets (clamsara::%trace-work-addresses trace))
             (original (aref offsets 0))
             (space (clamsara::%runtime-space-ref (clamsara::%trace-work-spaces trace) 0))
             (first (clamsara::%space-base space))
             (limit (clamsara::%space-limit space)))
        (unwind-protect
             (progn
               ;; Both endpoints round-trip without narrowing the actual base.
               (setf (clamsara::%trace-work-address-at trace 0) first)
               (check (= 1 (aref offsets 0)) "First address did not use code one")
               (check (= first (clamsara::%trace-work-address-at trace 0)) "First address changed")
               (setf (clamsara::%trace-work-address-at trace 0) (1- limit))
               (check (= 256 (aref offsets 0)) "Final byte offset was truncated")
               (check (= (1- limit) (clamsara::%trace-work-address-at trace 0)) "Final address changed")
               (dolist (address (list (1- first) limit (ash 1 80) :invalid))
                 (signals-runtime-reason
                  (lambda () (setf (clamsara::%trace-work-address-at trace 0) address)) :fatal-invariant)
                 (check (= 256 (aref offsets 0)) "Refused address changed the backing"))
               (dolist (code '(0 257))
                 (setf (aref offsets 0) code)
                 (signals-runtime-reason
                  (lambda () (clamsara::%trace-work-address-at trace 0)) :fatal-invariant))
               (signals-runtime-reason
                (lambda ()
                  (clamsara::%trace-recorded-address
                   (clamsara::%trace-work-spaces trace) (vector (ash 1 80)) 0))
                :fatal-invariant)
               (setf (aref offsets 0) 1)
               (dolist (slot '(clamsara::base clamsara::limit clamsara::extent))
                 (let ((saved (slot-value space slot)))
                   (unwind-protect
                        (dolist (value (list (ash 1 80) :invalid))
                          (setf (slot-value space slot) value)
                          (signals-runtime-reason
                           (lambda () (clamsara::%trace-work-address-at trace 0)) :fatal-invariant))
                     (setf (slot-value space slot) saved)))))
          (setf (aref offsets 0) original))))))

(defun cold-relative-admission-history ()
  (multiple-value-bind (plan clients) (fixture nil)
    (declare (ignore clients))
    (let ((descriptions (component-resources plan)))
      (loop for id across (clamsara::%plan-object-resource-ids plan) for i from 0 do
        (let ((description (find id descriptions :test #'eql
                                 :key (lambda (value)
                                        (nth-value 0 (describe-resource-contribution value))))))
          (multiple-value-bind (identity representation placement minimum entries)
              (describe-resource-contribution description)
            (declare (ignore identity placement minimum))
            (check (= entries (clamsara::%runtime-object-resource-entry-count plan i))
                   "Cold admission changed a logical plane capacity")
            (check (equal representation
                          (if (member i '(0 2)) '(simple-array (unsigned-byte 32) (*))
                              :runtime-object-vector))
                   "Cold admission selected a different physical role")))))
    (check (not (clamsara::%runtime-relative-address-bounds-p nil))
           "Unproved geometry acquired a relative representation")
    (let* ((space (first (clamsara::%plan-spaces plan)))
           (saved (slot-value space 'clamsara::object-start-map)))
      (unwind-protect
           (progn
             (setf (slot-value space 'clamsara::object-start-map) nil)
             (dolist (i '(0 2))
               (check (eq :runtime-object-vector
                          (clamsara::%runtime-object-resource-representation plan i))
                      "An unproved source geometry did not retain the absolute fallback")))
        (setf (slot-value space 'clamsara::object-start-map) saved)))))

(defun absolute-address-fallback-history ()
  ;; Syntax/geometry projection only: simulator address-space admission does
  ;; not admit this bignum base. Independent targets must keep old AREF reads.
  (multiple-value-bind (plan clients) (fixture nil)
    (declare (ignore clients))
    (let* ((base (ash 1 80))
           (source (vector base)) (work (vector base))
           (trace (make-instance 'clamsara::sequential-trace-context
                    :source-addresses source :work-addresses work)))
      (dolist (space (clamsara::%plan-spaces plan))
        (setf (slot-value space 'clamsara::object-start-map)
              (make-object-start-marks
               :domain (make-metadata-domain :base base :limit (+ base 256) :granularity 16))))
      (dolist (index '(0 2))
        (check (eq :runtime-object-vector
                   (clamsara::%runtime-object-resource-representation plan index))
               "Bignum geometry acquired a reconstructing offset representation"))
      (check (eq base (clamsara::%trace-source-address-at trace 0))
             "Source read allocated/reconstructed a bignum")
      (check (eq base (clamsara::%trace-work-address-at trace 0))
             "Work read allocated/reconstructed a bignum"))))

(defun run-runtime-plane-tests ()
  (positive-history nil) (positive-history :oversized)
  (dotimes (i 8) (negative-history i))
  (dolist (mode '(:short :bad-type :small-handle :bad-aux :alias :suffix-alias :index-alias :throw
                 :offset-short :offset-bad-type :offset-bad-width
                 :offset-small-handle :offset-bad-aux :offset-alias))
    (negative-history mode))
  (dolist (algorithm '(:semispace :marksweep :immix))
    (dolist (base (list 4096 (ash 1 40))) (relative-address-history algorithm base)))
  (absolute-address-fallback-history)
  (cold-relative-admission-history)
  (format t "~&RUNTIME-PLANES 2 full/prefix, 22 failed-acquisition/shape/alias/exit, 6 actual wide/base relocation/reuse and cold/fallback histories PASS~%")
  t)
