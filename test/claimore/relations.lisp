;;;; Actual allocation, borrowed locations and closed death batches; no MGC label.
(defpackage #:clamsara.claimore.relations.test
  (:use #:cl #:clamsara)
  (:export #:run-relation-tests #:run-relation-allocation-rounds))
(in-package #:clamsara.claimore.relations.test)
(defun check (value text) (unless value (error "~A" text)) value)
(defstruct rig configuration plan space outside facts model ca cb roots provider token incoming)
(defvar *observer* nil)
(defvar *retained-rigs* nil)
(defgeneric test-finalizer-registry (incoming roots))
(defmethod test-finalizer-registry ((incoming t) roots)
  (declare (ignore incoming))
  (make-sequential-finalizer-registry :capacity 8 :root-client roots))
(defmethod clamsara::%prepare-allocation-metadata :after
    ((space clamsara::claimore-nursery-space) context address charged)
  (when *observer* (funcall *observer* :prepare space context address charged)))
(defmethod clamsara::%finish-allocation-metadata :before
    ((space clamsara::claimore-nursery-space) context reference)
  (when *observer* (funcall *observer* :finish space context reference nil)))

(defun fixture (abi starts &optional (extent 256) (granule 32) incoming-factory copying-outside-p (handle-capacity 64) plan-factory (descriptor-capacity 32) metadata-factory model-factory reverse-placements-p root-client-factory)
  (let* ((base 4096) (q 16) (space-count (if copying-outside-p 3 2))
         (roots (if root-client-factory (funcall root-client-factory)
                    (make-simulator-root-client :provider-capacity 4)))
         (provider (make-simulator-root-provider 4))
         (token (register-root-provider roots :application 4 provider))
         (coordinator (make-simulator-coordinator roots :stop-capacity 2048))
         (address-space (make-simulator-address-space :base base :byte-extent (* space-count extent)
                            :alignment q :page-size 256 :coordinator coordinator))
         (model (if model-factory (funcall model-factory) (ecase abi
                  (:host (make-host-object-model :capacity 64 :slot-capacity 8
                           :handle-capacity handle-capacity :max-object-bytes 128))
                  (:word (clamsara.word-model:make-word-object-model
                           :handle-capacity handle-capacity :max-object-bytes 128)))))
         (clients (make-simulator-clients :model model :roots roots :coordinator coordinator
                    :address-space address-space :atomics (make-host-atomics)
                    :diagnostics (make-simulator-diagnostics)))
         (facts (make-nursery-relations :extent extent :granule-size granule :packing-quantum q))
         (spaces (loop for i below space-count collect
                   (let* ((position (if reverse-placements-p (- space-count 1 i) i))
                          (domain (make-metadata-domain :base (+ base (* position extent))
                                    :limit (+ base (* (1+ position) extent)) :granularity q))
                          (map (ecase starts
                                 (:packed (make-object-start-marks :domain domain))
                                 (:scalar (make-scalar-object-start-marks :domain domain)))))
                     (cond ((zerop i)
                         (make-claimore-nursery-space :name :nursery :object-start-map map
                           :marks (make-epoch-marks :domain domain) :extent extent
                           :packing-quantum q :descriptor-capacity descriptor-capacity :relations facts
                           :metadata-owners (when metadata-factory (funcall metadata-factory extent q))))
                         (copying-outside-p
                          (make-semispace-space :name (if (= i 1) :outside-from :outside-to)
                            :object-start-map map :forwarding (make-side-forwarding :domain domain)
                            :extent extent :packing-quantum q :role (if (= i 1) :allocation :reserve)))
                         (t (make-marksweep-space :name :outside :object-start-map map
                           :marks (make-epoch-marks :domain domain) :extent extent
                           :packing-quantum q :descriptor-capacity 32))))))
         (incoming (progn
                     (when copying-outside-p
                       (clamsara::%set-copying-pair (second spaces) (third spaces))
                       (clamsara::%set-copying-pair (third spaces) (second spaces)))
                     (when incoming-factory (funcall incoming-factory (first spaces)))))
         (registry (test-finalizer-registry incoming roots))
         (plan (if plan-factory
                   (funcall plan-factory (first spaces) incoming spaces roots coordinator registry q)
                   (clamsara::%make-space-plan 'clamsara::sequential-runtime-plan :marksweep
                 :spaces spaces :root-client roots :coordinator coordinator
                 :diagnostics (make-simulator-diagnostics) :registry registry
                 :trace-capacity (if copying-outside-p 64 32) :conditional-capacity 32 :finalizer-capacity 8
                 :packing-quantum q :movement-participants (when incoming (list incoming))
                 :allocation-routes
                 (list (list :nursery (first spaces) :all) (list :outside (second spaces) :all))))))
    (make-object-kind-description model :small :size-rule 16 :alignment-rule q :strong-layout '(:next))
    ;; 40 payload bytes charge 48 bytes: the final packing granule belongs to
    ;; the allocation even though it contains padding, not a reference field.
    (make-object-kind-description model :wide :size-rule 40 :alignment-rule q :strong-layout '(:next))
    (make-object-kind-description model :conditional :size-rule 32 :alignment-rule q
      :weak-descriptions (vector (make-weak-location-description model :weak :object :cleared))
      :ephemeron-descriptions
      (vector (make-ephemeron-description model
        (if (eq abi :host)
            (clamsara::make-host-ephemeron-location-description :identity :pair :key-offset 8 :value-offset 16)
            :pair) t :cleared-key :cleared-value)))
    (let* ((configuration (construct-plan plan clients))
           (ca (bind-mutator configuration :a :nursery)) (cb (bind-mutator configuration :b :outside)))
      (make-rig :configuration configuration :plan plan :space (first spaces) :outside (second spaces)
                :facts facts :ca ca :cb cb :model (configuration-object-model configuration)
                :incoming incoming
                :roots roots :provider provider :token token))))
(defun allocate (rig &optional (kind :small) outside)
  (multiple-value-bind (object status reason)
      (allocate-object (if outside (rig-cb rig) (rig-ca rig)) kind
        (ecase kind (:small 16) (:wide 40) (:conditional 32)) 16
        (object-kind-descriptor (rig-model rig) kind))
    (declare (ignore reason)) (check (eq :allocated status) "Allocation failed") object))
(defun plane (rig i) (aref (clamsara::%nr-planes (rig-facts rig)) i))
(defun row (rig object) (clamsara::%nr-node (rig-facts rig) (reference-address (rig-model rig) object)))
(defun field (rig object role function)
  (ecase role
    (:strong (map-reference-locations (rig-model rig) object
               (lambda (id loc) (declare (ignore id)) (funcall function loc))))
    (:weak (map-weak-descriptors (rig-model rig) object
             (lambda (id loc cleared) (declare (ignore id cleared)) (funcall function loc))))
    (:key (map-ephemeron-descriptors (rig-model rig) object
            (lambda (id key val cp ck cv) (declare (ignore id val cp ck cv)) (funcall function key))))
    (:value (map-ephemeron-descriptors (rig-model rig) object
              (lambda (id key val cp ck cv) (declare (ignore id key cp ck cv)) (funcall function val))))))
(defun write-field (rig object role value)
  (field rig object role
    (lambda (loc) (check (eq :stored (nth-value 1
      (barrier-store (configuration-barrier (rig-configuration rig)) (rig-ca rig) loc value)))
      "Field store failed"))))
(defun root (rig i value)
  (check (eq :stored (nth-value 1 (root-provider-store (rig-roots rig) (rig-ca rig)
    (rig-token rig) (clamsara::simulator-root-location (rig-provider rig) i) value))) "Root store failed"))
(defun collect-rig (rig)
  (let ((result (collect (rig-configuration rig) :all :explicit (make-cycle-result-record (rig-plan rig)))))
    (unless (eq :complete (cycle-result-status result))
      (error "Precise collection failed: ~S/~S" (cycle-result-status result) (cycle-result-reason result)))))
(defun close-rig (rig)
  (dotimes (i 4) (root rig i nil)) (collect-rig rig)
  (check (eq :unbound (unbind-mutator (rig-configuration rig) (rig-ca rig))) "Unbind A failed")
  (check (eq :unbound (unbind-mutator (rig-configuration rig) (rig-cb rig))) "Unbind B failed")
  (check (eq :complete (shutdown-configuration (rig-configuration rig))) "Shutdown failed"))
(defun edge-p (rig source target)
  (= 1 (sbit (plane rig 0) (+ (* (clamsara::%nr-nodes (rig-facts rig)) (row rig source)) (row rig target)))))
(defun query (rig roots)
  (multiple-value-bind (retained passes converged visited reason)
      (clamsara::%query-nursery-relations (rig-facts rig) roots 16)
    (declare (ignore passes converged visited)) (check (null reason) "Facts query failed") retained))

(defun bulk-history (abi starts)
  (let* ((rig (fixture abi starts)) (a (allocate rig)) (b (allocate rig))
         (target (allocate rig :wide)) (locations (make-array 2))
         (values (vector target target)))
    (unwind-protect
      (field rig a :strong
        (lambda (al)
          (field rig b :strong
            (lambda (bl)
              (setf (aref locations 0) al (aref locations 1) bl)
              (dolist (listp '(nil t))
                (let ((locs (if listp (coerce locations 'list) locations))
                      (vals (if listp (coerce values 'list) values)))
                  (check (eq :stored (nth-value 1
                    (barrier-bulk-store (configuration-barrier (rig-configuration rig))
                                        (rig-ca rig) locs vals))) "Aggregate store failed")))
              (check (and (eql target (load-reference (rig-model rig) al))
                          (eql target (load-reference (rig-model rig) bl))
                          (edge-p rig a target)) "Bulk did not publish values/facts")
              ;; No location may be written when a later candidate is invalid.
              (setf (aref values 0) nil
                    (aref values 1) (if (eq abi :word)
                                       (clamsara.word-model:word-reference 4320)
                                       (clamsara::%host-base-reference-at-address (rig-model rig) 4320)))
              (let ((before (copy-seq (plane rig 0))) (dirty (copy-seq (plane rig 1))))
                (check (handler-case (progn
                         (barrier-bulk-store (configuration-barrier (rig-configuration rig))
                                             (rig-ca rig) locations values) nil)
                         (runtime-rejection (c) (eq :invalid-reference-value (runtime-rejection-reason c))))
                       "Malformed bulk candidate admitted")
                (check (and (eql target (load-reference (rig-model rig) al))
                            (eql target (load-reference (rig-model rig) bl))
                            (equalp before (plane rig 0)) (equalp dirty (plane rig 1)))
                       "Rejected bulk changed an earlier payload/fact"))))))
      (fill locations nil) (close-rig rig))))

(defun real-history (abi starts)
  (let* ((rig (fixture abi starts)) (a (allocate rig)) (b (allocate rig))
         (c (allocate rig)) (span (allocate rig :wide))
         (outside (allocate rig :small t)) (conditional (allocate rig :conditional t))
         (indices (clamsara::%nr-indices (rig-facts rig)))
         (pins (make-array 8 :element-type 'bit :initial-element 0)))
    (unwind-protect
      (progn
        (check (= (row rig a) (row rig b)) "Fixture did not share a granule")
        (check (= 2 (aref indices 16)) "Occupancy lost shared starts")
        (check (= (clamsara::%nr-find indices 1) (clamsara::%nr-find indices 2))
               "Packing charge did not join spanning granules")
        (check (zerop (count 1 (plane rig 2))) "Initialized rows remain unknown")
        (write-field rig a :strong span)
        (check (edge-p rig a span) "Real store did not record graph edge")
        (setf (sbit pins (row rig a)) 1)
        (let ((retained (query rig pins)))
          (check (and (= 1 (sbit retained 0)) (= 1 (sbit retained 1)) (= 1 (sbit retained 2)))
                 "Query lost rooted source/target/span"))
        (let ((before (copy-seq (plane rig 5))))
          (check (eq :scratch-alias (nth-value 4
                   (clamsara::%query-nursery-relations (rig-facts rig) (plane rig 4) 16)))
                 "Owned input/scratch alias admitted")
          (check (eq :invalid-query (nth-value 4
                   (clamsara::%query-nursery-relations (rig-facts rig) pins -1)))
                 "Bad query bound admitted")
          (check (equalp before (plane rig 5)) "Refused query changed its prior result"))
        (write-field rig a :strong nil)
        (check (and (= 1 (sbit (plane rig 1) 0)) (edge-p rig a span)) "Deletion erased conservative edge")
        ;; Failed CAS may conservatively add an edge, but must preserve payload.
        (field rig a :strong
          (lambda (loc)
            (multiple-value-bind (old matched status)
                (barrier-compare-exchange (configuration-barrier (rig-configuration rig))
                                         (rig-ca rig) loc b c)
              (check (and (null old) (not matched) (eq :complete status)) "Failed CAS changed payload"))))
        (check (edge-p rig a c) "CAS reservation did not retain its conservative edge")
        (write-field rig conditional :weak span) (write-field rig conditional :key span)
        (write-field rig conditional :value span)
        (check (zerop (count 1 (plane rig 4))) "Conditional source became strong incoming pin")
        (write-field rig outside :strong c)
        (check (= 1 (sbit (plane rig 4) (row rig c))) "Outside strong source did not pin target")
        ;; A malformed unpublished reference must reject before changing facts.
        (let ((before (copy-seq (plane rig 0))))
          (field rig a :strong
            (lambda (loc)
              (check (handler-case (progn
                (barrier-store (configuration-barrier (rig-configuration rig))
                               (rig-ca rig) loc (if (eq abi :word)
                                                  (clamsara.word-model:word-reference 4320)
                                                  (clamsara::%host-base-reference-at-address (rig-model rig) 4320))) nil)
                       (runtime-rejection (condition)
                         (eq :invalid-reference-value (runtime-rejection-reason condition))))
                     "Unpublished final reference was admitted")))
          (check (equalp before (plane rig 0)) "Refused store changed relation facts"))
        (check (equal '(nil :unsupported-mode)
                      (multiple-value-list (begin-collector-checkpoint (rig-plan rig) :settled #(:a :b))))
               "Unbound physical facts checkpoint was admitted")
        ;; Real precise collection retires A but leaves B in their shared row.
        (root rig 0 b) (root rig 1 span) (root rig 2 outside) (root rig 3 conditional)
        (collect-rig rig)
        (check (= 1 (aref indices 16)) "Death batch lost live shared-row occupancy")
        (check (= 1 (sbit (plane rig 0) 1)) "Shared live row lost conservative edge")
        (root rig 0 nil) (collect-rig rig)
        (check (and (zerop (aref indices 16)) (zerop (count 1 (plane rig 0) :end 8)))
               "Empty source row was not cleared"))
      (close-rig rig))))

(defun publication-history (abi starts &optional fail)
  (let* ((rig (fixture abi starts)) (target (allocate rig :wide))
         (prepared nil) (finished nil)
         (*observer*
           (lambda (phase space context value charged)
             (declare (ignore charged))
             (check (eq space (rig-space rig)) "Observer saw foreign space")
             (let ((indices (clamsara::%nr-indices (rig-facts rig))))
               (case phase
                 (:prepare
                  (check (null (reference-from-start (rig-model rig) space value)) "Start published before initialization")
                  (check (plusp (count 1 (plane rig 2))) "Preparing allocation omitted unknown row")
                  (check (plusp (aref indices (+ 24 (clamsara::%nr-node (rig-facts rig) value)))) "Pending count absent")
                  (setf prepared t))
                 (:finish
                  (check (reference-value-valid-p (rig-model rig) value) "Initialized start not authoritative")
                  (check (clamsara::%allocator-last-valid-p (clamsara::%context-allocator context)) "Raw claim ended before scan")
                  (if fail (throw 'initial-scan-exit :escaped)
                      (field rig value :strong (lambda (loc) (store-reference-raw (rig-model rig) loc target))))
                  (setf finished value)))))))
    (if fail
        (progn
          (push rig *retained-rigs*)
          (check (eq :escaped (catch 'initial-scan-exit (allocate rig))) "Original initialization exit changed")
          (check (and prepared (not finished) (plusp (count 1 (plane rig 2)))
                      (eq :fatal (clamsara::%plan-state (rig-plan rig)))
                      (clamsara::%allocator-last-valid-p (clamsara::%context-allocator (rig-ca rig))))
                 "Interrupted initial scan lost its conservative facts/owner"))
        (unwind-protect
          (progn (allocate rig)
                 (check (and prepared finished (edge-p rig finished target)
                             (zerop (count 1 (plane rig 2)))) "Initial strong scan did not refine unknown row"))
          (let ((*observer* nil)) (close-rig rig))))))

(defun partial-granule-history (abi starts granule)
  (let* ((rig (fixture abi starts 80 granule)) (n (clamsara::%nr-nodes (rig-facts rig)))
         (wide (allocate rig :wide)) (b (allocate rig)) (c (allocate rig))
         (pins (make-array n :element-type 'bit :initial-element 0)))
    (declare (ignore b))
    (unwind-protect
      (progn
        (check (= n (ceiling 80 granule)) "Short final granule missing")
        (write-field rig c :strong wide) (setf (sbit pins (row rig c)) 1)
        (check (= n (count 1 (query rig pins))) "Partial/non-Q granule span lost a rooted allocation")
        (collect-rig rig)
        (check (loop for i from (* 2 n) below (* 3 n)
                     always (zerop (aref (clamsara::%nr-indices (rig-facts rig)) i)))
               "Partial granule death retained occupancy"))
      (close-rig rig))))

(defun run-relation-tests ()
  (dolist (abi '(:host :word))
    (dolist (starts '(:packed :scalar))
      (real-history abi starts) (bulk-history abi starts)
      (publication-history abi starts) (publication-history abi starts t)
      (partial-granule-history abi starts 32) (partial-granule-history abi starts 24)))
  (format t "Nursery facts: 24 real allocation/store/death/publication histories passed.~%") t)

(defun run-relation-allocation-rounds ()
  #-sbcl (error "Exact allocation probe requires instrumented SBCL")
  #+sbcl
  (dolist (abi '(:host :word))
    (let* ((rig (fixture abi :packed)) (a (allocate rig)) (b (allocate rig :wide))
           (model (rig-model rig)) (barrier (configuration-barrier (rig-configuration rig)))
           (context (rig-ca rig)) (pins (make-array 8 :element-type 'bit :initial-element 0))
           ;; Fixed callbacks built before the measurement; actual production
           ;; allocation/initial scan and scalar store/query/retirement execute.
           (store (lambda (id loc) (declare (ignore id)) (barrier-store barrier context loc b)))
           (cas (lambda (id loc) (declare (ignore id)) (barrier-compare-exchange barrier context loc nil b)))
           (result (make-cycle-result-record (rig-plan rig)))
           (allocate-and-retire
             (lambda ()
               (dotimes (i 256)
                 (allocate rig)
                 (collect (rig-configuration rig) :all :explicit result))))
           (stores (lambda () (dotimes (i 256) (map-reference-locations model a store))))
           (cases (lambda () (dotimes (i 256) (map-reference-locations model a cas))))
           (queries (lambda () (dotimes (i 256) (query rig pins)))))
      (root rig 0 a) (root rig 1 b) (setf (sbit pins (row rig a)) 1)
      (unwind-protect
        (loop for name in '(:allocation-and-retirement :store :failed-cas :query)
              for function in (list allocate-and-retire stores cases queries) do
                (funcall function)
                (let ((bytes (sb-aprof:aprof-run function :stream nil)))
                  (format t "NURSERY-FACTS ~S ~S bytes=~D / 256~%" abi name bytes)
                  (check (eql bytes 0) "Nursery facts allocated in measured scope")))
        (close-rig rig)))) t)
