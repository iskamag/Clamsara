(defpackage #:clamsara.closed-suite
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.regions #:clamsara.g1
        #:clamsara.iso #:clamsara.claimore #:clamsara.raw-word-model)
  (:export #:make-g1-case #:refill-g1-case #:run-g1-pause
           #:make-iso-case #:refill-iso-case #:run-iso-pause
           #:make-claimore-case #:refill-claimore-case
           #:run-claimore-mgc-pause #:run-claimore-ovc-pause
           #:verify-chain-closed))
(in-package #:clamsara.closed-suite)

(defun verify-chain-closed (model head expected-len tag-base)
  (let ((cur head) (seen 0))
    (loop while (/= cur +raw-nil+) do
      (unless (= (raw-payload-word model cur 0) (+ tag-base (- expected-len 1 seen)))
        (error "Corrupted surviving payload in closed suite"))
      (setf cur (raw-ref-slot model cur 0))
      (incf seen))
    (unless (= seen expected-len)
      (error "Unexpected surviving chain length in closed suite"))
    seen))

;;; ---------------------------------------------------------------------------
;;; G1 Configured Case
;;; ---------------------------------------------------------------------------
(defun make-g1-case ()
  (let* ((domain (make-scoped-protection-domain))
         (rsize 32768) (rcount 16) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-g1-barrier rspace))
         (g1 (progn (bind-write-barrier model barrier)
                    (construct-family
                     'g1-family
                     (make-family-components
                      :space rspace :barrier barrier
                      :max-eden-regions 4 :tenuring-threshold 2 :ihop-percent 95
                      :host (make-host-capabilities :write-barrier t)))))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values g1 roots)))

(defun refill-g1-case (g1 roots live dead)
  (declare (type fixnum live dead))
  (let* ((domain (collector-domain g1))
         (model (collector-model g1))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (acquire-protection domain g1)
    (collect-major g1 roots)
    (release-protection domain g1)
    (let ((head +raw-nil+))
      (dotimes (i live)
        (let* ((a (or (%g1-reserve g1 32 nil) (error "G1 closed OOM")))
               (o (format-raw-object model a 1 2 32)))
          (setf (mem-u64 mem (+ a 16)) (+ #x1000 i))
          (mutator-store-reference model (+ a 8) head)
          (setf head o)))
      (setf (aref rvec 0) head))
    (let ((dhead +raw-nil+))
      (dotimes (i dead)
        (let* ((a (or (%g1-reserve g1 32 nil) (error "G1 closed OOM")))
               (o (format-raw-object model a 1 2 32)))
          (setf (mem-u64 mem (+ a 16)) (+ #x2000 i))
          (mutator-store-reference model (+ a 8) dhead)
          (setf dhead o))))
    (collector-live-count g1)))

(defun run-g1-pause (g1 roots)
  (let ((domain (collector-domain g1)))
    (acquire-protection domain g1)
    (collect g1 roots)
    (release-protection domain g1)
    (collector-live-count g1)))

;;; ---------------------------------------------------------------------------
;;; Iso+G1 Configured Case (Actor-Local Scoped Pause)
;;; ---------------------------------------------------------------------------
(defun make-iso-case ()
  (let* ((domain (make-scoped-protection-domain))
         (rsize 32768) (rcount 16) (total (* rsize rcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (rspace (make-region-space model 0 total :region-size rsize :grain 16 :card-size 256))
         (barrier (make-iso-g1-barrier rspace))
         (iso (progn (bind-write-barrier model barrier)
                    (construct-family
                     'iso-g1-family
                     (make-family-components
                      :space rspace :barrier barrier
                      :max-eden-regions 4 :tenuring-threshold 2
                      :host (make-host-capabilities
                             :write-barrier t :atomic-side-metadata t :scoped-stop t)))))
         (actor (iso-register-actor iso (make-iso-actor :a1 :max-local-regions 4)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values iso actor roots)))

(defun refill-iso-case (iso actor roots live dead)
  (declare (type fixnum live dead))
  (let* ((model (collector-model iso))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (%iso-collect-local iso actor roots t t)
    (let ((head +raw-nil+))
      (dotimes (i live)
        (let* ((a (or (%iso-reserve iso actor 32 nil) (error "Iso closed OOM")))
               (o (format-raw-object model a 1 2 32)))
          (setf (mem-u64 mem (+ a 16)) (+ #x1000 i))
          (mutator-store-reference model (+ a 8) head)
          (setf head o)))
      (setf (aref rvec 0) head))
    (let ((dhead +raw-nil+))
      (dotimes (i dead)
        (let* ((a (or (%iso-reserve iso actor 32 nil) (error "Iso closed OOM")))
               (o (format-raw-object model a 1 2 32)))
          (setf (mem-u64 mem (+ a 16)) (+ #x2000 i))
          (mutator-store-reference model (+ a 8) dhead)
          (setf dhead o))))
    (collector-live-count iso)))

(defun run-iso-pause (iso actor roots)
  (%iso-collect-local iso actor roots t nil)
  (collector-live-count iso))

;;; ---------------------------------------------------------------------------
;;; Claimore v2 Configured Case (MGC Peel & OVC Compaction)
;;; ---------------------------------------------------------------------------
(defun make-claimore-case ()
  (let* ((domain (make-scoped-protection-domain))
         (bsize 32768) (bcount 16) (total (* bsize bcount))
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (cspace (make-claimore-space model 0 total :block-size bsize :grain 16 :blocks-per-mb 8))
         (barrier (make-claimore-barrier cspace))
         (clm (progn (bind-write-barrier model barrier)
                    (construct-family
                     'claimore-family
                     (make-family-components
                      :space cspace :barrier barrier
                      :host (make-host-capabilities
                             :write-barrier t :atomic-side-metadata t :off-heap-table t :scoped-stop t)))))
         (nursery (claimore-register-nursery clm (make-claimore-nursery :t1 :max-nursery-blocks 6)))
         (rvec (make-array 2 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    (values clm nursery roots)))

(defun refill-claimore-case (clm nursery roots live dead)
  (declare (type fixnum live dead))
  (let* ((model (collector-model clm))
         (mem (model-memory-space model))
         (rvec (root-values roots)))
    (fill rvec +raw-nil+)
    (%claimore-collect-nursery clm nursery roots :ovc t)
    (let ((head +raw-nil+))
      (dotimes (i live)
        (let* ((a (or (%claimore-reserve clm nursery 32 t) (error "Claimore closed OOM")))
               (o (format-raw-object model a 1 2 32)))
          (setf (mem-u64 mem (+ a 16)) (+ #x1000 i))
          (mutator-store-reference model (+ a 8) head)
          (setf head o)))
      (setf (aref rvec 0) head))
    (let ((dhead +raw-nil+))
      (dotimes (i dead)
        (let* ((a (or (%claimore-reserve clm nursery 32 t) (error "Claimore closed OOM")))
               (o (format-raw-object model a 1 2 32)))
          (setf (mem-u64 mem (+ a 16)) (+ #x2000 i))
          (mutator-store-reference model (+ a 8) dhead)
          (setf dhead o))))
    (collector-live-count clm)))

(defun run-claimore-mgc-pause (clm nursery roots)
  (%claimore-collect-nursery clm nursery roots :mgc t)
  (collector-live-count clm))

(defun run-claimore-ovc-pause (clm nursery roots)
  (%claimore-collect-nursery clm nursery roots :ovc t)
  (collector-live-count clm))
