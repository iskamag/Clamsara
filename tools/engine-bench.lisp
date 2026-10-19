(require :asdf)
(asdf:load-system :clamsara/word-memory)

(defpackage #:clamsara.engine-bench
  (:use #:cl #:clamsara #:clamsara.word-memory))
(in-package #:clamsara.engine-bench)

(defun collect-once (collector roots)
  (acquire-protection (collector-domain collector) collector)
  (collect collector roots)
  (release-protection (collector-domain collector) collector))

(defun bench (family n rounds)
  (let* ((domain (make-local-domain)) (region-bytes (* n 64))
         (memory (make-headered-memory domain (* region-bytes 2)))
         (allocator (ecase family
                      (:cheney (make-bump-allocator memory 0 region-bytes))
                      (:sweep (make-pool-allocator memory 0 region-bytes 64))))
         (head nil))
    (dotimes (i n) (setf head (allocate-node allocator (vector head) (vector (- -1 i)))))
    (let* ((roots (make-vector-roots domain (vector head)))
           (collector (ecase family
                        (:cheney (make-cheney allocator (make-bump-allocator memory region-bytes (* region-bytes 2))))
                        (:sweep (make-mark-sweep allocator)))))
      (dotimes (i 20) (collect-once collector roots))
      #+sbcl (sb-ext:gc :full t)
      (let ((start (get-internal-real-time))
            (before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
        (dotimes (i rounds) (collect-once collector roots))
        (let ((elapsed (/ (- (get-internal-real-time) start)
                          (float internal-time-units-per-second 1d0)))
              (bytes (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
          (format t "~&~A n=~D rounds=~D ms/collection=~,4F host-bytes/collection=~,2F~%"
                  family n rounds (* 1000 (/ elapsed rounds)) (/ bytes rounds)))))))

(dolist (family '(:cheney :sweep))
  (dolist (n '(128 1024 8192)) (bench family n 200)))
