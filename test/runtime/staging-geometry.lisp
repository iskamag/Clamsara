;;;; Private backing follows representable source extents, not an offer ceiling.
(defpackage #:clamsara.runtime.staging-geometry.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:local-nicknames (#:a #:clamsara.runtime.staging-admission.test)
                    (#:b #:clamsara.runtime.staged-borrow.test)
                    (#:d #:clamsara.runtime.staging-destinations.test))
  (:export #:run-staging-geometry-tests))
(in-package #:clamsara.runtime.staging-geometry.test)

(defun offer (abi external maximum)
  (ecase abi
    (:host (make-host-object-model :capacity 256 :kind-capacity 4 :slot-capacity 4
              :variant-capacity 0 :location-capacity 8 :handle-capacity 8
              :stage-capacity 8 :max-object-bytes maximum
              :external-staging-only-p external))
    (:word (clamsara.word-model:make-word-object-model
              :kind-capacity 4 :location-capacity 8 :handle-capacity 8
              :stage-capacity 8 :max-object-bytes maximum
              :external-staging-only-p external))))

(defun geometry-history (abi starts algorithm external maximum)
  (let* ((extent 512) (size (min extent maximum))
         (*construction-observation* (make-construction-observation)))
    (with-quality-world (world :algorithm algorithm :object-starts starts :extent extent
      :model-factory (lambda () (offer abi external maximum))
      :configure-model (lambda (model)
                         (make-object-kind-description model :full-source
                           :size-rule size :alignment-rule 16 :strong-layout '(0))))
      (let* ((model (world-model world))
             (manifest (clamsara::%simulator-resource-manifest
                        (clamsara::%resource-state-release-capability
                         (gethash :configuration-auxiliary
                           (clamsara::%context-resources
                            (observed-construction *construction-observation*))))))
             (pool (a::stages model))
             (source (b::source world :full-source size))
             (buffer (and external (make-object-staging-buffer model (* 9 size) 16)))
             (copies (make-array 8 :initial-element nil)))
        ;; The descriptor bound and offered admission ceiling are unchanged.
        (check-equal (list 8 8 maximum)
                     (multiple-value-list (object-staging-capacity model)) "Offered stage admission")
        (map nil (lambda (stage)
                   (let ((bytes (a::fallback-bytes model stage))
                         (words (a::fallback-words model stage)))
                     (check (and (= (length bytes) (if external 0 size))
                                 (= (length words) (if external 0 (ceiling size 8))))
                            "Private stage exceeds representable source: ~S/~S/~S/~S ceiling=~D bytes=~D words=~D"
                            abi starts algorithm external maximum (length bytes) (length words))
                     (check (and (= 1 (count bytes manifest :test #'eq))
                                 (= 1 (count words manifest :test #'eq)))
                            "Actual bounded backing is absent or charged twice"))) pool)
        (dotimes (i size) (d::set-byte model source i (mod i 256)))
        (map-reference-locations model source
          (lambda (id loc) (declare (ignore id)) (store-reference-raw model loc :saved)))
        (b::call-stopped world
          (lambda ()
            ;; Fill the original descriptor pool with real maximum-fit sources.
            (dotimes (i 8)
              (setf (aref copies i)
                    (b::copied model source
                      (if external (object-staging-address model buffer (* i size))
                          (+ 16384 (* i size))) size)))
            (check-equal (list 8 0 maximum)
                         (multiple-value-list (object-staging-capacity model)) "Full stage pool")
            (check-equal '(nil 0 :failed :capacity-exhausted)
              (multiple-value-list (copy-object-to-staging model source
                                    (if external (object-staging-address model buffer (* 8 size))
                                        32768) size)) "Ninth stage")
            (dotimes (i 8)
              (let ((stage (aref copies i)))
                (dotimes (offset size)
                  (check (= (mod offset 256) (read-staged-object-byte model stage offset))
                         "Maximum-fit source lost a payload byte"))
                (map-staged-reference-locations model stage
                  (lambda (id loc)
                    (declare (ignore id))
                    (check (eq :saved (load-reference model loc)) "Copied word plane changed")
                    (store-reference-raw model loc :installed)))))
            (install-staged-object model (aref copies 0) source)
            (map-reference-locations model source
              (lambda (id loc) (declare (ignore id))
                (check (eq :installed (load-reference model loc)) "Install lost the copied word plane")))
            (dotimes (i 8) (b::released model (aref copies i)))))
        (check-equal (list 8 8 maximum)
                     (multiple-value-list (object-staging-capacity model)) "Reused stage pool")
        (format t "~&STAGING-GEOMETRY ~S/~S/~S/~S ceiling=~D source=~D private-payload=~D B~%"
                abi starts algorithm external maximum size
                (loop for stage across pool sum
                  (+ (length (a::fallback-bytes model stage))
                     (* 8 (length (a::fallback-words model stage))))))))))

(defun run-staging-geometry-tests ()
  (dolist (abi '(:host :word))
    (dolist (starts '(:packed :scalar))
      (dolist (algorithm '(:marksweep :semispace))
        (dolist (external '(nil t))
          (dolist (maximum (list 128 (* 8 1024 1024)))
            (geometry-history abi starts algorithm external maximum))))))
  (format t "~&STAGING-GEOMETRY PASS32 real pool/copy/install histories~%")
  t)
