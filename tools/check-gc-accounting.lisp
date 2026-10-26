;;; Register the same dependencies as maclina-gc-profile.lisp, then --script.
(require :asdf)
(require :sb-posix)
(let ((saved (uiop:getenv "CLAMSARA_GC_LIBRARY")))
  (unwind-protect
       (progn
         (setf (uiop:getenv "CLAMSARA_GC_LIBRARY") "1")
         (load (asdf:system-relative-pathname :clamsara "tools/maclina-gc-profile.lisp")))
    (if saved (setf (uiop:getenv "CLAMSARA_GC_LIBRARY") saved)
        (sb-posix:unsetenv "CLAMSARA_GC_LIBRARY"))))
(asdf:load-system :clamsara/word-memory)
(in-package #:clamsara.maclina-gc-profile)
(defmethod adapter:copy-count ((memory clamsara.word-memory:headered-memory))
  (clamsara.word-memory:memory-copy-count memory))

(defun check-accounting (fragmented)
  (let* ((domain (gc:make-local-domain))
         (model (clamsara.word-memory:make-remembered-headered-memory domain 768))
         (young (gc:make-bounded-bump-allocator model 0 256 32
                  :requests (gc:make-quantized-requests 16 16 32)))
         (old (gc:make-immix-allocator model 256 768 :block-size 256 :line-size 64))
         (barrier (gc:make-immix-line-barrier old)))
    (gc:bind-write-barrier model barrier)
    (let* ((family (gc:make-genimmix young old barrier :defragment (not fragmented)))
           (live (clamsara.word-memory:allocate-node old #(nil nil) (if fragmented #(-1 -2) #())))
           (dead (clamsara.word-memory:allocate-node old #(nil nil)))
           (new (unless fragmented (clamsara.word-memory:allocate-node young #(nil nil))))
           (garbage (unless fragmented (clamsara.word-memory:allocate-node young #(nil nil))))
           (roots (gc:make-vector-roots domain (vector live new)))
           (*meter* (make-meter :reclamation (vector (make-reclamation) (make-reclamation))))
           (*reclamation* t))
      (declare (ignore dead garbage))
      (change-class family 'metered-family)
      (with-hooks
        (let ((*original-collection*
                (lambda (family &key major)
                  (gc:acquire-protection domain family)
                  (if major (gc:collect-major family roots) (gc:collect family roots))
                  (gc:release-protection domain family))))
          (unless fragmented (host:collect-hosted family))
          (host:collect-hosted family :major t)))
      (let ((first (aref (meter-reclamation *meter*) 0)) (second (aref (meter-reclamation *meter*) 1)))
        (if fragmented
            ;; A dead 32-byte object frees only 16 usable bytes because the
            ;; live 48-byte object retains a whole 64-byte line.
            (assert (and (= (reclamation-old-dead first) 32)
                         (= (reclamation-reusable-gain first) 16)
                         (zerop (reclamation-evacuated first))))
            (progn
              (assert (and (= (reclamation-young-dead first) 32)
                           (= (reclamation-promoted first) 32)
                           (zerop (reclamation-old-dead first))
                           (= (reclamation-reusable-gain first) 32)))
              ;; Moving two live objects (64 bytes) is not reclamation.
              (assert (and (= (reclamation-old-dead second) 32)
                           (= (reclamation-evacuated second) 64)
                           (zerop (reclamation-promoted second))
                           (= (reclamation-reusable-gain second) 32)))))))))
(check-accounting nil)
(check-accounting t)
(format t "~&GC accounting: dead extents, promotion, evacuation, and line slack PASS.~%")
