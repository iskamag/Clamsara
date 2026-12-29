;;;; Ordinary hosted fixture lifetime; no native scheduler claim.
(defpackage #:clamsara.threst-hosted-suite-isolation
  (:use #:cl #:threst #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.threst-hosted-suite-isolation)

(defun run ()
  (let ((*checks* 0))
    (with-isolated-model-state
      (multiple-value-bind (scheduler host) (make-model-scheduler)
        (make-model-entity scheduler :root-value 41)
        (let ((handle (request-stop scheduler '(:all))))
          (multiple-value-bind (registry entries incarnation identity)
              (model-state-snapshot)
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
              (multiple-value-bind (cur-registry cur-entries cur-incarnation cur-identity)
                  (model-state-snapshot)
                (unless (= identity cur-identity)
                  (format t "~&FIXTURE-LEAK rows=~D incarnations=~D identities=~D~%"
                          (- (count-if #'identity cur-entries) (count-if #'identity entries))
                          (- cur-incarnation incarnation)
                          (- cur-identity identity)))
                (check (eq registry cur-registry))
                (check (every #'eq entries cur-entries))
                (check (= incarnation cur-incarnation))
                (check (= identity cur-identity))))
            (check (eq :released (release-stop handle)))
            (multiple-value-bind (next unused) (make-model-scheduler)
              (declare (ignore unused))
              (check (eq :open (scheduler-status next)))
              (check (= (1+ identity) (nth-value 3 (model-state-snapshot)))))))))
    (report "Clamsara/Threst test-runner lifetime")))
