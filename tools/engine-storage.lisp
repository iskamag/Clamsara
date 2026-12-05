;;; Run with this checkout and Closer MOP in CL_SOURCE_REGISTRY.
(require :asdf)
(asdf:load-system :clamsara/word-memory)
(asdf:load-system :clamsara/storage-audit)
(defpackage #:clamsara.storage-bench
  (:use #:cl #:clamsara #:clamsara.word-memory #:clamsara.storage-audit))
(in-package #:clamsara.storage-bench)

(defun report (mode region-bytes)
  (let* ((domain (make-local-domain))
         (memory (make-remembered-headered-memory domain (* region-bytes 4)))
         (eden (make-bounded-bump-allocator memory 0 region-bytes 64))
         (a (make-bounded-bump-allocator memory region-bytes (* 2 region-bytes) 64))
         (b (make-bounded-bump-allocator memory (* 2 region-bytes) (* 3 region-bytes) 64))
         (mature (make-pool-allocator memory (* 3 region-bytes) (* 4 region-bytes) 64))
         (cards (make-object-cards mature)))
    (bind-object-cards memory cards)
    (let* ((pending (ecase mode
                      (:bounded nil)
                      (:gray (make-generation-pending eden a b mature))
                      (:stack (make-pending-stack (+ (allocation-capacity eden)
                                                     (allocation-capacity a)
                                                     (allocation-capacity mature))))))
           ;; BOUNDED is the former sixty-four entry work stack; STACK passes
           ;; its large stack for both phases, and GRAY shares one exact set.
           (marking-work (if (eq mode :bounded) (make-pending-stack 64) nil))
           (family (construct-family
                    'copying-generation-family
                    (make-family-components
                     :eden eden :survivor a :spare b :mature mature :cards cards
                     :pending pending :marking-work marking-work
                     :host (make-host-capabilities :write-barrier t))))
           (roots (make-vector-roots domain (vector nil)))
           (total (retained-bytes family roots))
           (backing (* 4 region-bytes)) (auxiliary (- total backing)))
      (multiple-value-bind (budget passes)
          (check-budget (* 3 region-bytes) auxiliary :reserve region-bytes)
        (format t "~&~S region=~D retained=~D auxiliary=~D aux/backing=~,4F% aux/usable=~,4F% reserve=~D strict-overhead=~,4F% pass=~S~%"
                mode region-bytes total auxiliary (* 100d0 (/ auxiliary backing))
                (* 100d0 (/ auxiliary (* 3 region-bytes))) region-bytes (* 100d0 (/ (budget-overhead budget) (budget-heap budget))) passes)))))
(dolist (size '(1048576 16777216))
  (dolist (mode '(:stack :gray :bounded)) (report mode size)))

(defun report-pool (format sticky bytes)
  (let* ((domain (make-local-domain))
         (memory (ecase format
                   (:pair (make-remembered-pair-memory domain bytes))
                   (:headered (make-remembered-headered-memory domain bytes))))
         (pool (make-pool-allocator memory 0 bytes (if (eq format :pair) 16 64)
                                   :class (if sticky 'sticky-pool-allocator 'pool-allocator)))
         (cards (when sticky (make-object-cards pool))))
    (when cards (bind-object-cards memory cards))
    (let* ((family (if sticky
                       (construct-family
                        'sticky-mark-sweep-family
                        (make-family-components
                         :allocator pool :cards cards
                         :host (make-host-capabilities :write-barrier t)))
                       (construct-family
                        'mark-sweep-family
                        (make-family-components
                         :allocator pool
                         :host (make-host-capabilities)))))
           (roots (make-vector-roots domain (vector nil)))
           (auxiliary (- (retained-bytes family roots) bytes)))
      (format t "~&~S ~S heap=~D auxiliary=~D aux/usable=~,4F% retained-data-pass=~S~%"
              (if sticky :sticky :sweep) format bytes auxiliary (* 100d0 (/ auxiliary bytes))
              (nth-value 1 (check-budget bytes auxiliary))))))
(dolist (format '(:pair :headered))
  (dolist (sticky '(nil t)) (report-pool format sticky 1048576)))
