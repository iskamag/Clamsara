(defpackage #:clamsara.lxr-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.strata-protocol #:clamsara.concurrency #:clamsara.lxr
        #:clamsara.families #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.lxr-tests)

(defun alloc-lxr (plan model nrefs payload)
  (let ((bytes (* 16 (ceiling (+ 8 (* 8 nrefs) 8) 16))))
    (multiple-value-bind (addr ok) (lxr-reserve plan bytes)
      (assert ok () "LXR reservation failed")
      (let ((ref (format-raw-object model addr nrefs 1 bytes)))
        (setf (raw-payload-word model ref 0) payload)
        ref))))

(defun test-lxr-coalescing-rc-saturation-and-cycle-backup-trace ()
  (let* ((domain (make-scoped-protection-domain))
         (total 131072)
         (mem (make-flat-memory-space total :base 0))
         (model (make-raw-word-model domain mem 0 total))
         (plan (build-collector-plan :lxr model domain :base 0 :total-bytes total
                                     :block-size 4096 :line-size 256 :grain 16))
         (pol (plan-policy plan))
         (rvec (make-array 4 :initial-element +raw-nil+))
         (roots (make-vector-roots domain rvec)))
    ;; 1. Acyclic tree + chain: coalescing RC reclaims dead objects immediately on lxr-collect-rc!
    (let* ((root-obj (alloc-lxr plan model 2 10))
           (child-keep (alloc-lxr plan model 1 20))
           (child-drop (alloc-lxr plan model 1 30))
           (leaf-drop (alloc-lxr plan model 1 40)))
      (setf (raw-ref-slot model root-obj 0) child-keep
            (raw-ref-slot model root-obj 1) child-drop
            (raw-ref-slot model child-drop 0) leaf-drop
            (aref rvec 0) root-obj)
      ;; Run RC pause to establish initial RCs
      (with-protection (domain plan) (lxr-collect-rc plan roots))
      (check (= 4 (collector-live-count plan)))
      ;; Drop child-drop subtree via mutator write (coalescing buffer records dec!)
      (setf (raw-ref-slot model root-obj 1) +raw-nil+)
      (with-protection (domain plan) (lxr-collect-rc plan roots))
      (check (plusp (lxr-rc-reclaimed pol)))
      (check (= 2 (collector-live-count plan)))
      (check (= 10 (raw-payload-word model (aref rvec 0) 0)))
      (check (= 20 (raw-payload-word model (raw-ref-slot model (aref rvec 0) 0) 0))))
    ;; 2. Sticky RC saturation (rc = 3) survives overwrites until backup trace!
    (let* ((holder (alloc-lxr plan model 4 50))
           (shared (alloc-lxr plan model 1 60)))
      (setf (aref rvec 1) holder)
      (dotimes (i 4) (setf (raw-ref-slot model holder i) shared))
      (with-protection (domain plan) (lxr-collect-rc plan roots))
      ;; Overwrite all 4 slots -> sticky rc=3 prevents premature RC free
      (dotimes (i 4) (setf (raw-ref-slot model holder i) +raw-nil+))
      (with-protection (domain plan) (lxr-collect-rc plan roots))
      ;; Backup trace reclaims the unreachable saturated object cleanly!
      (collector-collect-major plan roots)
      (check (= 3 (collector-live-count plan))))
    ;; 3. Unreachable cycles (a <-> b <-> c) are NOT freed by RC alone,
    ;;    and ARE 100% reclaimed by SATB backup trace!
    (let ((before-live (collector-live-count plan)))
      (dotimes (k 40)
        (let ((a (alloc-lxr plan model 1 (+ 1000 k)))
              (b (alloc-lxr plan model 1 (+ 2000 k)))
              (c (alloc-lxr plan model 1 (+ 3000 k))))
          (setf (raw-ref-slot model a 0) b
                (raw-ref-slot model b 0) c
                (raw-ref-slot model c 0) a)))
      (with-protection (domain plan) (lxr-collect-rc plan roots))
      (check (> (collector-live-count plan) before-live))
      (collector-collect-major plan roots)
      (check (plusp (lxr-backup-reclaimed pol)))
      (check (= (collector-live-count plan) before-live))
      (check (= 10 (raw-payload-word model (aref rvec 0) 0)))
      (check (= 50 (raw-payload-word model (aref rvec 1) 0))))))

(defun run ()
  (let ((*checks* 0))
    (test-lxr-coalescing-rc-saturation-and-cycle-backup-trace)
    (report "Clamsara v21 LXR (Coalescing Deferred RC + SATB Cycle Backup Trace)")))
