(require :asdf)
(asdf:load-system :clamsara/threst-hosted)
(asdf:load-system :clamsara/word-memory)

(defpackage #:clamsara.threst-hosted-bench
  (:use #:cl #:clamsara #:clamsara.word-memory #:clamsara.threst-hosted))
(in-package #:clamsara.threst-hosted-bench)

;;; This includes dispatch, stop settlement, the actual root loan and release.
;;; It measures the explicit serialized model, not native scheduler execution.
(defun bench (kind count rounds)
  (let* ((domain (make-hosted-domain))
         (scheduler (hosted-scheduler domain))
         (region (* 32 (max 1 count)))
         (memory (make-headered-memory domain (* 2 region)))
         (allocator (ecase kind
                      (:cheney (make-bump-allocator memory 0 region))
                      (:sweep (make-pool-allocator memory 0 region 32))))
         (head 65535))
    (dotimes (index count)
      (setf head (allocate-node allocator (vector head) (vector (- -1 index)))))
    (let* ((family (ecase kind
                     (:cheney (make-cheney allocator
                                          (make-bump-allocator memory region (* 2 region))))
                     (:sweep (make-mark-sweep allocator))))
           (entity (threst:make-model-entity scheduler :root-value head))
           (carrier (aref (threst:scheduler-carriers scheduler) 0))
           (token (aref (threst:root-record-locations (threst:entity-roots entity)) 0)))
      (unless (eq :started (threst:start-entity entity)) (error "Model entity did not start"))
      (dotimes (index 100)
        (threst:dispatch-carrier scheduler carrier)
        (collect-hosted family))
      #+sbcl (sb-ext:gc :full t)
      (let ((start (get-internal-real-time))
            (before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
        (dotimes (index rounds)
          (threst:dispatch-carrier scheduler carrier)
          (collect-hosted family))
        (let ((elapsed (/ (- (get-internal-real-time) start)
                          (float internal-time-units-per-second 1d0)))
              (bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
          (format t "~&THREST-HOSTED ~A n=~D rounds=~D ms/cycle=~,4F host-bytes/cycle=~,2F~%"
                  kind count rounds (* 1000 (/ elapsed rounds)) (/ bytes rounds))))
      (unless (and (eq :idle (hosted-state domain))
                   (eq :released (threst:stop-status (hosted-stop-handle domain)))
                   (= count (allocated-count (if (eq kind :cheney)
                                                (cheney-source family) allocator))))
        (error "Benchmark did not retain its live chain"))
      (let ((reference (threst:model-root-value token)))
        (loop for expected from (- count) below 0
              do (unless (= expected (payload-word memory reference 0))
                   (error "Benchmark chain payload changed"))
                 (setf reference (reference-field memory reference 0)))
        (unless (= reference 65535) (error "Benchmark chain tail changed"))))))

(dolist (kind '(:cheney :sweep))
  (dolist (count '(0 128 512)) (bench kind count 1000)))
