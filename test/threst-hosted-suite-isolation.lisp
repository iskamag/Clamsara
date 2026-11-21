;;;; Ordinary hosted fixture lifetime; no native scheduler claim.
(defpackage #:clamsara.threst-hosted-suite-isolation
  (:use #:cl #:threst)
  (:export #:run))
(in-package #:clamsara.threst-hosted-suite-isolation)

(defvar *checks* 0)
(defun check (truth)
  (incf *checks*)
  (unless truth (error "Adapter test-runner lifetime check ~D failed" *checks*)))

(defun run ()
  (let ((*checks* 0)
        (threst::*scheduler-registry*
          (make-array (length threst::*scheduler-registry*) :initial-element nil))
        (threst::*model-next-incarnation* 0)
        (threst::*model-next-scheduler-id* 0))
    (multiple-value-bind (scheduler host) (make-model-scheduler)
      (make-model-entity scheduler :root-value 41)
      (let* ((handle (request-stop scheduler '(:all)))
             (registry threst::*scheduler-registry*)
             (entries (copy-seq registry))
             (incarnation threst::*model-next-incarnation*)
             (identity threst::*model-next-scheduler-id*))
        (check (eq :complete (model-reach-safepoints scheduler host)))
        (check (eql handle (await-stop handle)))
        (loop repeat 2 do
          (clamsara.threst-hosted-tests:run)
          ;; The caller's real stop stays valid. Test isolation must additionally
          ;; avoid retaining fixtures or consuming the caller's identifier space.
          (check (eq :complete (stop-status handle)))
          (check (eq :ok (with-root-snapshot handle
                          (lambda (coverage)
                            (check (= 1 (coverage-count coverage)))
                            (check (stop-root-snapshot-valid-p handle coverage))
                            :ok))))
          (unless (= identity threst::*model-next-scheduler-id*)
            (format t "~&FIXTURE-LEAK rows=~D incarnations=~D identities=~D~%"
                    (- (count-if #'identity registry) (count-if #'identity entries))
                    (- threst::*model-next-incarnation* incarnation)
                    (- threst::*model-next-scheduler-id* identity)))
          (check (eq registry threst::*scheduler-registry*))
          (check (every #'eq entries registry))
          (check (= incarnation threst::*model-next-incarnation*))
          (check (= identity threst::*model-next-scheduler-id*)))
        (check (eq :released (release-stop handle)))
        (multiple-value-bind (next unused) (make-model-scheduler)
          (declare (ignore unused))
          (check (eq :open (scheduler-status next)))
          (check (= (1+ identity) threst::*model-next-scheduler-id*)))))
    (format t "~&Clamsara/Threst test-runner lifetime: ~D checks passed.~%" *checks*)
    t))
