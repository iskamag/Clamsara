;;;; Load after quality/support, word-model, and construction/model-binding.
;;;; Retain issued capabilities themselves after ACK. Weak receipts cover only
;;;; the two actual payload planes; no raw plane aliases, scrubbing or pressure.
(defpackage #:clamsara.construction.model-binding-cap-expiry.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-model-binding-cap-expiry-baseline #:run-model-binding-cap-expiry-tests))
(in-package #:clamsara.construction.model-binding-cap-expiry.test)

(defstruct retained-issued-cap cap configuration model entry history)
(defvar *kept* nil)

(defun retain-issued (history)
  (let ((holder (make-retained-issued-cap
                 :cap (clamsara.construction.model-binding.test::history-receipt history)
                 :configuration (clamsara.construction.model-binding.test::history-configuration history)
                 :model (clamsara.construction.model-binding.test::history-model history)
                 :entry (clamsara.construction.model-binding.test::history-entry history)
                 :history history)))
    (check (and (retained-issued-cap-cap holder) (retained-issued-cap-model holder)
                (retained-issued-cap-configuration holder) (retained-issued-cap-entry holder))
           "Public history did not issue a real model-binding capability")
    (push holder *kept*)
    holder))
(defun call-in-producer (function)
  ;; Isolate temporary weak-pointer values/manifest searches from the caller's
  ;; reachability observation. JOIN is not a native thread-retirement claim.
  (sb-thread:join-thread (sb-thread:make-thread function)))
(defun assert-issued-aliases (holder)
  (let ((history (retained-issued-cap-history holder)))
    (check (and (eq (retained-issued-cap-cap holder)
                    (clamsara.construction.model-binding.test::history-receipt history))
                (eq (retained-issued-cap-model holder)
                    (clamsara.construction.model-binding.test::history-model history))
                (eq (retained-issued-cap-configuration holder)
                    (clamsara.construction.model-binding.test::history-configuration history))
                (eq (retained-issued-cap-entry holder)
                    (clamsara.construction.model-binding.test::history-entry history)))
           "Test dropped or replaced an issued owner alias")))
(defun assert-acknowledged (holder)
  (assert-issued-aliases holder)
  (let* ((history (retained-issued-cap-history holder))
         (construction (clamsara.construction.model-binding.test::history-construction history))
         (model (retained-issued-cap-model holder)))
    (check (and (clamsara::%transaction-entry-released-p (retained-issued-cap-entry holder))
                (eq :released (clamsara::%context-state construction))
                (eq :failed (clamsara::%configuration-state (retained-issued-cap-configuration holder)))
                (null (clamsara.construction.model-binding.test::payload-bytes model))
                (null (clamsara.construction.model-binding.test::payload-words model)))
           "Actual private release did not acknowledge physical disposal")))

(defun run-model-binding-cap-expiry-baseline (&optional (expected :expired))
  "Same witness on old and fixed source. Default requires retained caps to expire."
  (let ((results nil))
    (dolist (word-p '(nil t))
      (let* ((history (clamsara.construction.model-binding.test::produce-history word-p :post-return))
             (holder (retain-issued history)))
        (clamsara.construction.model-binding.test::assert-original-exit history)
        (assert-acknowledged holder)
        ;; No capability alias is removed. The completed producer did not
        ;; return a raw payload array, only the actual history and weak receipts.
        (sb-ext:gc :full t)
        (let ((actual (cond
                        ((clamsara.construction.model-binding.test::dead-planes-p history) :expired)
                        ((clamsara.construction.model-binding.test::live-planes-p history) :retained)
                        (t :partial))))
          (push actual results)
          (format t "~&ISSUED-BINDING-CAP ~A issued-cap/config/model retained; physical release ACK; payload planes ~S~%"
                  (if word-p :word :host) actual))
        (assert-issued-aliases holder)))
    ;; Produce both owner observations before exposing the old-source failure.
    (check (every (lambda (actual) (eq expected actual)) results)
           "Retained issued caps pin actual retired payload planes: ~S (expected ~S)"
           (reverse results) expected)
    t))

(defun assert-manifest-retains (holder)
  (let* ((history (retained-issued-cap-history holder))
         (construction (clamsara.construction.model-binding.test::history-construction history))
         (resource (clamsara::%resource-state-release-capability
                    (gethash :configuration-auxiliary (clamsara::%context-resources construction))))
         (manifest (clamsara::%simulator-resource-manifest resource)))
    (clamsara.construction.model-binding.test::assert-held history)
    (check (and manifest (not (clamsara::%simulator-resource-released-p resource)))
           "Unknown full release exit lost the independent configuration manifest")
    (loop for pointer across (clamsara.construction.model-binding.test::history-weak history) do
      (multiple-value-bind (plane live-p) (sb-ext:weak-pointer-value pointer)
        (check (and live-p (find plane manifest :test #'eq))
               "Independent manifest omitted an actual original payload plane")))
    ;; This assertion is deliberately independent of a cap's post-detach
    ;; inventory. The manifest, live actual planes and older entries own proof.
    (assert-issued-aliases holder)))
(defun run-unknown-issued-cap-history (word-p qualifier exit-mode)
  (let* ((history (clamsara.construction.model-binding.test::produce-history
                   word-p qualifier :error exit-mode))
         (holder (retain-issued history)))
    (clamsara.construction.model-binding.test::assert-original-exit history (eq exit-mode :throw))
    (call-in-producer
     (lambda ()
       (sb-ext:gc :full t)
       (assert-manifest-retains holder)
       (check (and (null (clamsara.construction.model-binding.test::payload-bytes
                         (retained-issued-cap-model holder)))
                   (null (clamsara.construction.model-binding.test::payload-words
                         (retained-issued-cap-model holder))))
              "Unknown qualifier did not follow actual physical detach")))
    (call-in-producer
     (lambda ()
       ;; Same exact entry and issued capability, with no test alias removal or
       ;; fabricated lifecycle flags. Scoped fault methods already unwound.
       (clamsara::%prepublication-unwind (retained-issued-cap-configuration holder) :issued-cap-retry)
       (assert-acknowledged holder)))
    (sb-ext:gc :full t)
    (check (clamsara.construction.model-binding.test::dead-planes-p history)
           "Retained issued cap pins original planes after same-entry retry ACK")
    (assert-issued-aliases holder)))
(defun run-model-binding-cap-expiry-tests ()
  (run-model-binding-cap-expiry-baseline)
  (dolist (word-p '(nil t))
    (dolist (qualifier '(:release-after :release-around))
      (dolist (exit-mode '(:error :throw))
        (run-unknown-issued-cap-history word-p qualifier exit-mode))))
  (format t "~&ISSUED-BINDING-CAP 10 actual Host/Word retained-cap/manifest/whole-GF retry histories PASS~%")
  t)
