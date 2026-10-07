;;;; Actual retired/reused addresses interpreted through their saved extent.
(defpackage #:clamsara.runtime.reference-interpretation.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-reference-interpretation-tests #:run-reference-interpretation-allocation-rounds))
(in-package #:clamsara.runtime.reference-interpretation.test)

(defvar *forbidden-live-start-map* nil)
(defvar *profile-decoding-p* nil)
(defmethod metadata-ref :around ((metadata clamsara::metadata-storage) key)
  (when (eq metadata *forbidden-live-start-map*)
    (error "Retained format query consulted the live object-start map"))
  (call-next-method))

(defun host-offer ()
  (make-host-object-model :capacity 64 :kind-capacity 16 :slot-capacity 16
    :variant-capacity 256 :handle-capacity 128 :stage-capacity 16 :max-object-bytes 256))
(defun word-offer ()
  (clamsara.word-model:make-word-object-model :kind-capacity 16 :handle-capacity 128
    :stage-capacity 16 :max-object-bytes 256))

(defun check-saved-normalization (model reference start size expected-form)
  (multiple-value-bind (same form valid)
      (normalize-reference-at-start model reference start size)
    (check (and (eq valid t) (eql same start) (eql form expected-form))
           "Saved reference extent did not preserve encoding/form ~S/~S" form valid)))

(defun run-saved-extent-history (factory starts)
  (let* ((kind nil)
         (world (make-quality-world :algorithm :marksweep :object-starts starts :extent 512
                  :model-factory factory
                  :configure-model
                  (lambda (model)
                    (setf kind (make-object-kind-description model :saved-wide
                                 :size-rule 64 :alignment-rule 16
                                 :strong-layout '(:a :b :c :d :e :f :tail :h))))))
         (model (world-model world))
         (host-p (typep model 'clamsara::host-object-model))
         (old (allocate-object (world-context world) :saved-wide 64 16 kind))
         (base (reference-address model old))
         (size (object-size model old))
         (interior-form (if host-p (+ #x10000000 48) (logior 2 (ash 48 4))))
         (tag-form (if host-p (+ #x20000000 1) 1))
         (interior (rebuild-reference model old interior-form))
         (tagged (rebuild-reference model old tag-form))
         (stage nil))
    (set-world-root world 0 old)
    (map-reference-locations model old
      (lambda (id location)
        (when (eq id :tail)
          (barrier-store (configuration-barrier (world-configuration world))
                         (world-context world) location :saved-tail))))
    ;; The real transport is copied under real source/root exclusion. It holds
    ;; an exact returned stage owner; no made-up descriptor stands for payload.
    (multiple-value-bind (token reason)
        (request-safepoint (world-coordinator world) :all :saved-reference)
      (check (and token (null reason)) "Saved-reference stop failed")
      (multiple-value-bind (same coverage why)
          (await-safepoint (world-coordinator world) token)
        (check (and (eql same token) coverage (null why)) "Saved-reference coverage failed")
        (multiple-value-bind (copy used status reason) (copy-object-to-staging model old 0 size)
          (check (and copy (= used size) (eq status :complete) (null reason)) "Saved payload copy failed")
          (setf stage copy)))
      (check (eq :released (release-safepoint (world-coordinator world) token)) "Saved-reference stop held"))
    (set-world-root world 0 nil)
    (check (eq :complete (cycle-result-status (collect-world world))) "Old source retirement failed")
    (check (handler-case (progn (normalize-reference model interior) nil) (error () t))
           "Live normalization resolved a retired source")
    (let* ((replacement (allocate-node world 141))
           (*forbidden-live-start-map* (space-object-start-map (world-space world))))
      (check (= base (reference-address model replacement)) "Fixture did not reuse original address")
      (dolist (pair (list (cons old 0) (cons interior interior-form) (cons tagged tag-form)))
        (multiple-value-bind (address valid) (reference-encoding-address model (car pair))
          (check (and (eq valid t) (= address (if (= (cdr pair) interior-form) (+ base 48) base)))
                 "Immutable address decoding changed after reuse"))
        (check-saved-normalization model (car pair) old size (cdr pair)))
      (check (equal '(nil nil nil) (multiple-value-list
                    (normalize-reference-at-start model interior old 32)))
             "Successor extent was laundered into historical source")
      (check (equal '(nil nil nil) (multiple-value-list
                    (normalize-reference-at-start model old interior size)))
             "Interior encoding was accepted as a canonical source")
      (dolist (invalid (list #() 0 -1 (1+ most-positive-fixnum)))
        (check (equal '(nil nil nil) (multiple-value-list
                      (normalize-reference-at-start model invalid old size)))
               "Malformed/non-reference value normalized as historical object"))
      (dolist (invalid-size (list 0 -1 most-positive-fixnum (1+ most-positive-fixnum)))
        (check (equal '(nil nil nil) (multiple-value-list
                      (normalize-reference-at-start model old old invalid-size)))
               "Invalid/unadmitted retained extent accepted"))
      (when host-p
        (let ((fresh (clamsara.runtime.reference-identity.test::%fresh-base model old)))
          (check-saved-normalization model interior fresh size interior-form))
        (let ((foreign (clamsara::%make-host-reference :model (host-offer)
                           :address base :descriptor 0 :kind :base)))
          (check (equal '(nil nil) (multiple-value-list (reference-encoding-address model foreign)))
                 "Foreign hosted encoding accepted by retained decoder")))
      (let ((tail nil))
        (map-staged-reference-locations model stage
          (lambda (id location) (when (eq id :tail) (setf tail (load-reference model location)))))
        (check (eq :saved-tail tail) "Retained payload changed when current source was reused"))
      (when *profile-decoding-p*
        ;; Provisioning, source copying, reclamation/reuse and this closure are
        ;; cold. Queries use a real historical source while its live map is
        ;; forbidden, with an actual rejected successor extent as control.
        (let ((queries
                (lambda ()
                  (dotimes (i 256)
                    (multiple-value-bind (address valid) (reference-encoding-address model interior)
                      (unless (and (eq valid t) (= address (+ base 48)))
                        (error "Saved address query failed")))
                    (multiple-value-bind (same form valid)
                        (normalize-reference-at-start model interior old size)
                      (unless (and (eq valid t) (eql same old) (eql form interior-form))
                        (error "Saved extent query failed")))
                    (multiple-value-bind (same form valid)
                        (normalize-reference-at-start model interior old 32)
                      (unless (and (null same) (null form) (null valid))
                        (error "Successor extent accepted")))))))
          (funcall queries)
          (let ((bytes (sb-aprof:aprof-run queries :stream nil)))
            (check (eql bytes 0) "Retained reference decoding allocated ~S bytes" bytes)
            (format t "~&REFERENCE-INTERPRETATION-ALLOCATION ~A/~A bytes=~D rounds=256~%"
                    (if host-p :host :word) starts bytes)))))
    ;; Current lookup now means the replacement's extent, which cannot contain
    ;; the historical +48 interior pointer. The saved decoder is deliberately
    ;; checked against this actual changed interpretation, not a synthetic map.
    (check (handler-case (progn (normalize-reference model interior) nil) (error () t))
           "Live successor incorrectly accepted old interior extent")
    (check (equal '(:released :complete nil) (multiple-value-list (release-staged-object model stage)))
           "Saved stage owner did not retire exactly once")
    (dolist (immediate '(nil :saved-tail 42 #\x))
      (check (equal '(nil t) (multiple-value-list (reference-encoding-address model immediate)))
             "Immediate did not retain its distinct syntax result"))
    (check (equal '(nil nil) (multiple-value-list (reference-encoding-address model #())))
           "Malformed value disguised as an immediate")
    (close-quality-world world)))

(defun run-reference-interpretation-tests ()
  (check (equal '(nil nil) (multiple-value-list (reference-encoding-address :unbound 1)))
         "Unknown client invented immutable reference decoding")
  (check (equal '(nil nil nil) (multiple-value-list (normalize-reference-at-start :unbound 1 1 8)))
         "Unknown client invented retained interpretation")
  (dolist (factory (list #'host-offer #'word-offer))
    (dolist (starts '(:packed :scalar)) (run-saved-extent-history factory starts)))
  (format t "~&REFERENCE-INTERPRETATION 4 actual retired/reused Host/Word profiles PASS~%")
  t)

(defun run-reference-interpretation-allocation-rounds ()
  (let ((*profile-decoding-p* t)) (run-reference-interpretation-tests)))
