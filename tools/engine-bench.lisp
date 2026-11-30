;;; SBCL hosted diagnostic: warmed collection costs for the base engines,
;;; full-copying majors, and generational minors. Setup and validation are
;;; outside timing; a heap-backed pending stack is not machine-stack allocation.
;;; CLAMSARA_BENCH selects one section per fresh process (default BASE); ALL
;;; mixes them, which makes the coarse host-byte counter noisy.
(require :asdf)
(asdf:load-system :clamsara/word-memory)

(defpackage #:clamsara.engine-bench
  (:use #:cl #:clamsara #:clamsara.word-memory))
(in-package #:clamsara.engine-bench)

(defun collect-once (collector roots)
  (acquire-protection (collector-domain collector) collector)
  (collect collector roots)
  (release-protection (collector-domain collector) collector))

(defun collect-major-once (collector roots)
  (acquire-protection (collector-domain collector) collector)
  (collect-major collector roots)
  (release-protection (collector-domain collector) collector))

;;; Direct Cheney and nonmoving mark/sweep over a chain.
(defun bench-base (family n rounds)
  (let* ((domain (make-local-domain)) (region-bytes (* n 64))
         (memory (make-headered-memory domain (* region-bytes 2)))
         (allocator (ecase family
                      (:cheney (make-bump-allocator memory 0 region-bytes))
                      (:sweep (make-pool-allocator memory 0 region-bytes 64))))
         (head nil))
    (dotimes (i n) (setf head (allocate-node allocator (vector head) (vector (- -1 i)))))
    (let* ((roots (make-vector-roots domain (vector head)))
           (collector (ecase family
                        (:cheney (make-cheney allocator
                                              (make-bump-allocator memory region-bytes
                                                                   (* region-bytes 2))))
                        (:sweep (make-mark-sweep allocator)))))
      (dotimes (i 20) (collect-once collector roots))
      (sb-ext:gc :full t)
      (let ((start (get-internal-real-time))
            (before (sb-ext:get-bytes-consed)))
        (dotimes (i rounds) (collect-once collector roots))
        (let ((bytes (- (sb-ext:get-bytes-consed) before)))
          (format t "~&~A n=~D rounds=~D ms/collection=~,4F host-bytes/collection=~,2F~%"
                  family n rounds
                  (* 1000 (/ (- (get-internal-real-time) start)
                             (float internal-time-units-per-second 1d0) rounds))
                  (/ bytes rounds)))))))

;;; Full-copying major under each marking-work provider. BOUNDED is an
;;; explicitly too-small stack and must fall back to inventory rescans.
(defun bench-major (mode shape count)
  (let* ((domain (make-local-domain)) (size (* count 64))
         (model (make-remembered-headered-memory domain (* size 4)))
         (eden (make-bounded-bump-allocator model 0 size 64))
         (a (make-bounded-bump-allocator model size (* 2 size) 64))
         (b (make-bounded-bump-allocator model (* 2 size) (* 3 size) 64))
         (mature (make-pool-allocator model (* 3 size) (* 4 size) 64))
         (cards (make-object-cards mature))
         (root-values (make-array (if (eq shape :chain) 1 (/ count 2)) :initial-element nil)))
    (bind-object-cards model cards)
    (ecase shape
      (:chain
       (dotimes (i count)
         (setf (aref root-values 0)
               (allocate-node eden (vector (aref root-values 0)) (vector (- -1 i))))))
      (:wide
       (dotimes (i (/ count 2))
         (let* ((child (allocate-node eden #(nil) (vector (- -1 i))))
                (parent (allocate-node eden (vector child) (vector (- -1 i)))))
           (setf (reference-field model child 0) parent
                 (aref root-values i) parent)))))
    (let* ((pending (ecase mode
                      (:bounded nil)
                      (:stack (make-pending-stack (+ (allocation-capacity eden)
                                                     (allocation-capacity a)
                                                     (allocation-capacity mature))))
                      (:gray (make-generation-pending eden a b mature))))
           (marking-work (if (eq mode :bounded) (make-pending-stack 64) nil))
           (family (make-full-copying-generation eden a b mature cards
                                                 :pending pending :marking-work marking-work))
           (roots (make-vector-roots domain root-values)))
      (dotimes (i 10) (collect-major-once family roots))
      (sb-ext:gc :full t)
      (dotimes (i 10) (collect-major-once family roots))
      (let ((start (get-internal-real-time))
            (before (sb-ext:get-bytes-consed)))
        (dotimes (i 100) (collect-major-once family roots))
        (let ((bytes (- (sb-ext:get-bytes-consed) before)))
          (format t "~&~S ~S n=~D ms=~,4F bytes/collection=~,2F~%"
                  mode shape count
                  (* 1000d0 (/ (- (get-internal-real-time) start)
                               internal-time-units-per-second 100))
                  (/ bytes 100))))
      (assert (= (allocated-count mature) count))
      (ecase shape
        (:chain
         (let ((reference (aref (root-values roots) 0)))
           (loop for i from count downto 1 do
             (assert (= (payload-word model reference 0) (- i)))
             (setf reference (reference-field model reference 0)))
           (assert (null reference))))
        (:wide
         (dotimes (i (/ count 2))
           (let* ((parent (aref (root-values roots) i))
                  (child (reference-field model parent 0)))
             (assert (= (payload-word model parent 0) (- -1 i)))
             (assert (= (payload-word model child 0) (- -1 i)))
             (assert (= (reference-field model child 0) parent)))))))))

;;; Region-age nursery minor, no performed majors.
(defun bench-generation (cells dirty-p rounds)
  (let* ((domain (make-local-domain))
         (model (make-remembered-headered-memory domain (+ 4096 (* cells 64))))
         (eden (make-bounded-bump-allocator model 0 256 64))
         (survivor (make-bounded-bump-allocator model 256 512 64))
         (spare (make-bounded-bump-allocator model 512 768 64))
         (mature (make-pool-allocator model 4096 (+ 4096 (* cells 64)) 64))
         (cards (make-object-cards mature)) (old nil))
    (bind-object-cards model cards)
    ;; Leave one promotion cell free. In the dirty workload, the previous
    ;; survivor dies when OLD is overwritten before each new minor.
    (dotimes (i (1- cells)) (setf old (allocate-node mature #(nil))))
    (let ((collector (make-copying-generation eden survivor spare mature cards))
          (roots (make-vector-roots domain (vector old))))
      (dotimes (i 30)
        (when dirty-p (setf (reference-field model old 0) (allocate-node eden #())))
        (collect-once collector roots))
      (sb-ext:gc :full t)
      (let ((scans (memory-scan-count model)) (copies (memory-copy-count model))
            (start (get-internal-real-time)) (before (sb-ext:get-bytes-consed)))
        (dotimes (i rounds)
          (when dirty-p (setf (reference-field model old 0) (allocate-node eden #())))
          (collect-once collector roots))
        (let ((bytes (- (sb-ext:get-bytes-consed) before)))
          (format t "~&cells=~D dirty=~S rounds=~D us/minor=~,3F host-bytes/minor=~,2F scans/minor=~D copies/minor=~D~%"
                  cells dirty-p rounds
                  (* 1000000 (/ (- (get-internal-real-time) start)
                                (float internal-time-units-per-second 1d0) rounds))
                  (/ bytes rounds)
                  (/ (- (memory-scan-count model) scans) rounds)
                  (/ (- (memory-copy-count model) copies) rounds)))))))

;;; Sticky minor: survivors stay in place, dead young cells are recycled.
(defun bench-sticky (cells dirty-p rounds)
  (let* ((domain (make-local-domain))
         (model (make-remembered-headered-memory domain (* cells 64)))
         (allocator (make-pool-allocator model 0 (* cells 64) 64
                                         :class 'sticky-pool-allocator))
         (cards (make-object-cards allocator)) (head nil))
    (bind-object-cards model cards)
    (let ((family (make-sticky-mark-sweep allocator cards)))
      (dotimes (i (1- cells)) (setf head (allocate-node allocator (vector head nil))))
      (let ((roots (make-vector-roots domain (vector head))))
        (dotimes (i 30)
          (when dirty-p
            (allocate-node allocator #())
            (setf (reference-field model head 1) -1))
          (collect-once family roots))
        (sb-ext:gc :full t)
        (let ((scans (memory-scan-count model)) (copies (memory-copy-count model))
              (start (get-internal-real-time)) (before (sb-ext:get-bytes-consed)))
          (dotimes (i rounds)
            (when dirty-p
              (allocate-node allocator #())
              (setf (reference-field model head 1) -1))
            (collect-once family roots))
          (let ((bytes (- (sb-ext:get-bytes-consed) before)))
            (format t "~&cells=~D dirty+birth=~S rounds=~D us/minor=~,3F host-bytes/minor=~,2F scans/minor=~D copies/minor=~D current-allocations=~D~%"
                    cells dirty-p rounds
                    (* 1000000 (/ (- (get-internal-real-time) start)
                                  (float internal-time-units-per-second 1d0) rounds))
                    (/ bytes rounds)
                    (/ (- (memory-scan-count model) scans) rounds)
                    (/ (- (memory-copy-count model) copies) rounds)
                    (allocated-count allocator))))))))

(let ((section (string-upcase (or (uiop:getenv "CLAMSARA_BENCH") "base"))))
  (when (member section '("BASE" "ALL") :test #'string=)
    (dolist (family '(:cheney :sweep))
      (dolist (n '(128 1024 8192)) (bench-base family n 200))))
  (when (member section '("MAJOR" "ALL") :test #'string=)
    (dolist (shape '(:chain :wide))
      (dolist (mode '(:stack :gray :bounded)) (bench-major mode shape 4096))))
  (when (member section '("GENERATION" "ALL") :test #'string=)
    (dolist (dirty-p '(nil t))
      (dolist (cells '(128 8192 131072)) (bench-generation cells dirty-p 20000))))
  (when (member section '("STICKY" "ALL") :test #'string=)
    (dolist (dirty-p '(nil t))
      (dolist (cells '(128 8192 131072)) (bench-sticky cells dirty-p 20000))))
  (unless (member section '("BASE" "MAJOR" "GENERATION" "STICKY" "ALL") :test #'string=)
    (error "Unknown CLAMSARA_BENCH section: ~A" section)))
