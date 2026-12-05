(defpackage #:capabara
  (:use #:cl)
  (:export
   #:capability-of #:owner-of #:coverage-of #:phase-of #:charge-of #:custody-of
   #:admitted-p #:capability-level
   #:+capability-level-0+ #:+capability-level-1+ #:+capability-level-2+
   #:+phase-open+ #:+phase-sealed+ #:+phase-in-use+ #:+phase-retired+ #:+phase-failed+
   #:protocol-report #:make-protocol-report
   #:protocol-report-object #:protocol-report-capability #:protocol-report-owner
   #:protocol-report-coverage #:protocol-report-phase #:protocol-report-charge
   #:protocol-report-custody))
