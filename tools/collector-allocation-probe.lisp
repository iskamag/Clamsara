;;;; SBCL diagnostic: exact allocations in instrumented Clamsara code.
;;;; sbcl --no-sysinit --no-userinit --script tools/collector-allocation-probe.lisp
;;;; Native/uninstrumented callees and profiler setup are outside this evidence.
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))

(let ((root (uiop:pathname-parent-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,root) :inherit-configuration))
  ;; Instrumented FASLs must never replace the ordinary test/build cache.
  (asdf:initialize-output-translations
   `(:output-translations
     (t (,(merge-pathnames ".asdf-cache/allocation-probe/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/quality/generational/test :force :all)
  (asdf:load-system :clamsara/metadata/ordinal/test :force t)
  (asdf:load-system :clamsara/metadata/storage/test :force t)
  (asdf:load-system :clamsara/word-model/test :force t)
  (asdf:load-system :clamsara/runtime/conditionals/test :force t)
  (asdf:load-system :clamsara/quality/root-read/test :force t)
  (asdf:load-system :clamsara/quality/barrier-final/test :force t)
  (asdf:load-system :clamsara/runtime/location-identity/test :force t)
  (asdf:load-system :clamsara/runtime/location-handle-lifecycle/test :force t)
  (asdf:load-system :clamsara/runtime/staging-ownership/test :force t)
  (asdf:load-system :clamsara/runtime/staging-destinations/test :force t)
  (asdf:load-system :clamsara/runtime/staging-buffer/test :force t)
  (asdf:load-system :clamsara/runtime/space-selection/test :force t)
  (asdf:load-system :clamsara/runtime/unknown-exits/test :force t)
  (asdf:load-system :clamsara/runtime/root-identity/test :force t)
  (asdf:load-system :clamsara/runtime/reference-identity/test :force t)
  (asdf:load-system :clamsara/runtime/reference-interpretation/test :force t)
  (asdf:load-system :clamsara/runtime/owner-visitors/test :force t))

(asdf:load-system :clamsara/claimore/peel/test :force :all)
(asdf:load-system :clamsara/claimore/relations/test :force t)
(asdf:load-system :clamsara/claimore/incoming/test :force t)
(asdf:load-system :clamsara/claimore/incoming-indexed/test :force t)
(asdf:load-system :clamsara/claimore/rebuild/test :force t)
(asdf:load-system :clamsara/claimore/mgc/test :force t)
(asdf:load-system :clamsara/claimore/ovc/test :force t)

(defvar *allocation-probe-positive-control* nil)
(defun allocation-probe-positive-control ()
  (setf *allocation-probe-positive-control* (make-array 4 :initial-element nil)))

(let ((bytes (sb-aprof:aprof-run #'allocation-probe-positive-control :stream nil)))
  (unless (and (integerp bytes) (plusp bytes))
    (error "Allocation profiler failed its positive control: ~S" bytes))
  (format t "~&ALLOCATION-PROBE positive-control=~D bytes~%" bytes))

(clamsara.runtime.owner-visitors.test:run-owner-visitor-allocation-rounds)

(dolist (kind '(:marksweep :immix :semispace))
  (let* ((clamsara.quality.generational::*generation-mature-kind* kind)
         (clamsara.quality.generational::*generation-nursery-kind* :semispace)
         (world (clamsara.quality.generational::make-generation-world :stop-capacity 10000))
         (record (clamsara:make-cycle-result-record
                  (clamsara.quality.support:world-plan world)))
         (location (clamsara.quality.support::%root-location world 0)))
    (unwind-protect
         (flet ((one-round ()
                  (multiple-value-bind (leaf status reason)
                      (clamsara:allocate-object
                       (clamsara.quality.support:world-context world)
                       :generation-leaf 32 16
                       (clamsara.quality.generational::generation-leaf-kind world))
                    (unless (eq status :allocated) (error "~S/~S" status reason))
                    (clamsara:root-provider-store
                     (clamsara.quality.support:world-roots world)
                     (clamsara.quality.support:world-context world)
                     (clamsara.quality.support:world-root-token world) location leaf)
                    (clamsara:collect (clamsara.quality.support:world-configuration world)
                                      :minor :explicit record)
                    (unless (eq :complete (clamsara:cycle-result-status record))
                      (error "Minor failed"))
                    (clamsara:root-provider-store
                     (clamsara.quality.support:world-roots world)
                     (clamsara.quality.support:world-context world)
                     (clamsara.quality.support:world-root-token world) location nil)
                    (clamsara:collect (clamsara.quality.support:world-configuration world)
                                      :all :explicit record)
                    (unless (eq :complete (clamsara:cycle-result-status record))
                      (error "Major failed")))))
           (dotimes (i 2048) (one-round))
           (sb-ext:gc :full t)
           (sb-kernel:run-pending-finalizers)
           (sb-sys:without-gcing
             (dotimes (i 2048) (one-round))
             (let ((bytes (sb-aprof:aprof-run
                           (lambda () (dotimes (i 256) (one-round))) :stream nil)))
               (unless (eql bytes 0)
                 (error "~S collector allocated ~S instrumented bytes" kind bytes))
               (format t "~&ALLOCATION-PROBE ~S bytes=~D rounds=256~%" kind bytes))))
      (clamsara.quality.support:close-quality-world world))))

(let* ((source (clamsara.metadata.ordinal.test::initialized-ordinals 7 16))
       (destination (clamsara.metadata.ordinal.test::initialized-ordinals 7 16))
       (range (clamsara::%full-range source)))
  (flet ((one-round ()
           (clamsara:metadata-set-bit source 8)
           (clamsara:metadata-transfer source 8 destination 9)
           (clamsara:metadata-fold source range #'+ 0)
           (clamsara:metadata-map-present source range #'values)
           (clamsara:metadata-project source destination #'logior)
           (clamsara:marks-retire source)
           (clamsara:marks-retire destination)))
    (dotimes (i 2048) (one-round))
    (sb-ext:gc :full t)
    (sb-kernel:run-pending-finalizers)
    (sb-sys:without-gcing
      (dotimes (i 2048) (one-round))
      (let ((bytes (sb-aprof:aprof-run
                    (lambda () (dotimes (i 256) (one-round))) :stream nil)))
        (unless (eql bytes 0)
          (error "Ordinal metadata allocated ~S instrumented bytes" bytes))
        (format t "~&ALLOCATION-PROBE :ORDINAL-METADATA bytes=~D rounds=256~%" bytes)))))

(dolist (class '(clamsara::epoch-marks clamsara:side-marks clamsara:scalar-side-marks))
  (let* ((source (clamsara.metadata.storage.test::initialize-store 'clamsara::epoch-marks))
         (destination (clamsara.metadata.storage.test::initialize-store class))
         (range (clamsara::%full-range source)))
    (flet ((one-round ()
             (unless (and (= 0 (clamsara:metadata-set-bit source 4096))
                          (= 1 (clamsara:metadata-set-bit source 4096))
                          (= 1 (clamsara:metadata-clear-bit source 4096)))
               (error "Epoch bit update exposed a physical stamp"))
             (clamsara:metadata-set source 4096 1)
             (multiple-value-bind (observed success) (clamsara:metadata-cas source 4096 1 0)
               (unless (and (= observed 1) success) (error "Epoch CAS did not compare logical bits")))
             (clamsara:metadata-cas source 4096 0 1)
             (clamsara:metadata-transfer source 4096 destination 4112)
             (unless (= 1 (clamsara:metadata-fold source range #'+ 0))
               (error "Epoch fold exposed a physical stamp"))
             (clamsara:metadata-map-present source range #'values)
             (clamsara:metadata-project source destination #'logior)
             (clamsara:marks-retire source)
             (clamsara:marks-retire destination)
             (multiple-value-bind (observed success) (clamsara:metadata-cas source 4096 1 1)
               (unless (and (= observed 0) (not success)) (error "Retired stamp remained logically live")))))
      (dotimes (i 2048) (one-round))
      (sb-ext:gc :full t)
      (sb-kernel:run-pending-finalizers)
      (sb-sys:without-gcing
        (dotimes (i 2048) (one-round))
        (let ((bytes (sb-aprof:aprof-run
                      (lambda () (dotimes (i 256) (one-round))) :stream nil)))
          (unless (eql bytes 0) (error "Epoch metadata/~S allocated ~S instrumented bytes" class bytes))
          (format t "~&ALLOCATION-PROBE :EPOCH-METADATA destination=~S bytes=~D rounds=256~%"
                  class bytes))))))

(dolist (algorithm '(:semispace :marksweep))
  (clamsara.runtime.word-model.test:run-word-model-allocation-rounds algorithm))

(dolist (owner '(:host :word))
  (clamsara.runtime.conditionals.test::run-conditional-allocation-rounds owner))

(clamsara.quality.barrier-history::run-root-read-allocation-rounds)

(clamsara.quality.barrier-history::run-barrier-final-allocation-rounds)

(clamsara.runtime.reference-identity.test::run-trace-staging-allocation-rounds nil)
(clamsara.runtime.reference-identity.test::run-trace-staging-allocation-rounds t)

(clamsara.runtime.location-identity.test:run-location-query-allocation-rounds nil)
(clamsara.runtime.location-identity.test:run-location-query-allocation-rounds
 #'clamsara.runtime.location-identity.test::word-offer)

(clamsara.runtime.location-handle-lifecycle.test:run-location-handle-allocation-rounds
 #'clamsara.runtime.location-handle-lifecycle.test::host-offer)
(clamsara.runtime.location-handle-lifecycle.test:run-location-handle-allocation-rounds
 #'clamsara.runtime.location-handle-lifecycle.test::word-offer)

(clamsara.runtime.space-selection.test:run-space-selection-allocation-rounds)

(clamsara.claimore.matrix.test:run-peel-allocation-rounds)
(clamsara.claimore.relations.test:run-relation-allocation-rounds)
(clamsara.claimore.incoming.test:run-incoming-allocation-rounds)
(clamsara.claimore.rebuild.test:run-rebuild-allocation-rounds)

(clamsara.claimore.mgc.test:run-mgc-allocation-rounds)
(clamsara.claimore.incoming-indexed.test:run-indexed-incoming-allocation-rounds)
(clamsara.claimore.ovc.test:run-ovc-allocation-rounds)

(clamsara.runtime.root-identity.test:run-root-identity-allocation-rounds nil)
(clamsara.runtime.reference-interpretation.test:run-reference-interpretation-allocation-rounds)
(clamsara.runtime.root-identity.test:run-root-identity-allocation-rounds t)

(clamsara.runtime.staging-buffer.test:run-staging-buffer-allocation-rounds
 'clamsara.runtime.staging-destinations.test::host-offer)
(clamsara.runtime.staging-buffer.test:run-staging-buffer-allocation-rounds
 'clamsara.runtime.staging-destinations.test::word-offer)

(dolist (owner '(:host :word))
  (dolist (scope '((:semispace :copy) (:marksweep :mark)
                   (:marksweep :strong-store) (:immix :candidate-map)))
    (clamsara.runtime.unknown-exits.test:run-unknown-exit-allocation-rounds
     owner (first scope) (second scope))))

(clamsara.runtime.staging-ownership.test:run-staging-allocation-rounds
 #'clamsara.runtime.staging-ownership.test::host-offer)
(clamsara.runtime.staging-ownership.test:run-staging-allocation-rounds
 #'clamsara.runtime.staging-ownership.test::word-offer)

(clamsara.runtime.staging-ownership.test:run-staging-allocation-rounds
 #'clamsara.runtime.staging-ownership.test::host-offer :installed-lease)
(clamsara.runtime.staging-ownership.test:run-staging-allocation-rounds
 #'clamsara.runtime.staging-ownership.test::word-offer :installed-lease)

(dolist (factory (list #'clamsara.runtime.staging-destinations.test::host-offer
                      #'clamsara.runtime.staging-destinations.test::word-offer))
  (dolist (scope '(:cancel :installed))
    (clamsara.runtime.staging-destinations.test:run-staging-destination-allocation-rounds factory scope)))
