(defpackage #:clamsara.c4-tests
  (:use #:cl #:clamsara #:clamsara.memory-protocol #:clamsara.memory-sim
        #:clamsara.concurrency #:clamsara.regions #:clamsara.c4 #:clamsara.families
        #:clamsara.raw-word-model #:clamsara.test-harness)
  (:export #:run))
(in-package #:clamsara.c4-tests)

(defun alloc-c4 (plan model nrefs payload)
  (multiple-value-bind (addr ok) (c4-reserve plan 32)
    (assert ok () "C4 reservation failed")
    (format-raw-object model addr nrefs 1 32)
    (let ((ref (c4-alloc-colored-ref plan addr)))
      (setf (raw-payload-word model ref 0) payload)
      ref)))

(defun test-c4-colored-lvb-concurrent-relocate-and-iu ()
  (dolist (use-vm '(nil t))
    (let* ((domain (make-scoped-protection-domain))
           (total (* 16384 12))
           (base (if use-vm #x100000 0))
           (mem (if use-vm
                    (let ((vm (make-simulated-memory-space :page-size 4096)))
                      (reserve-va-range vm base total)
                      (commit-pages vm base total :protection :rw)
                      vm)
                    (make-flat-memory-space total :base 0)))
           (model (make-colored-raw-word-model domain mem base (+ base total)))
           (conds (make-conditional-registry :nil-word +raw-nil+ :model model))
           (plan (build-collector-plan :c4 model domain
                                       :base base :total-bytes total
                                       :region-size 16384 :conditionals conds))
           (lvb (plan-barriers plan))
           (rvec (make-array 4 :initial-element +raw-nil+))
           (roots (make-vector-roots domain rvec)))
      ;; Build live cyclic graph + scattered dead garbage so regions qualify for relocation
      (let* ((a (alloc-c4 plan model 2 100))
             (b (alloc-c4 plan model 2 200))
             (c (alloc-c4 plan model 1 300))
             (w-live (register-weak-cell conds b))
             (w-dead (register-weak-cell conds (alloc-c4 plan model 1 999))))
        (setf (raw-ref-slot model a 0) b
              (raw-ref-slot model b 0) c
              (raw-ref-slot model c 0) a
              (aref rvec 0) a)
        (dotimes (i 200) (alloc-c4 plan model 1 (+ 5000 i)))
        ;; Cycle 1: incremental mark + mutator LVB read during mark (exercises IU!) + relocate + LVB heal!
        (let ((color0 (c4-good-color plan)))
          (with-protection (domain plan)
            (c4-start-mark plan roots))
          (check (/= color0 (c4-good-color plan)))
          ;; Mutator reads a->b while marking -> LVB heals & marks b!
          (let ((b-seen (raw-ref-slot model (aref rvec 0) 0)))
            (check (= 200 (raw-payload-word model b-seen 0)))
            (check (= (c4-good-color plan) (reference-color model b-seen))))
          (loop while (plusp (c4-mark-step plan :budget 16)))
          (with-protection (domain plan)
            (c4-finish-mark plan roots))
          ;; Relocate step while mutator reads & heals pointers concurrently!
          (loop while (plusp (c4-relocate-step plan :budget 8))
                do (let* ((ra (aref rvec 0))
                          (rb (raw-ref-slot model ra 0))
                          (rc (raw-ref-slot model rb 0)))
                     (check (= 100 (raw-payload-word model ra 0)))
                     (check (= 200 (raw-payload-word model rb 0)))
                     (check (= 300 (raw-payload-word model rc 0)))))
          (with-protection (domain plan)
            (c4-finish-relocate plan roots))
          (check (plusp (c4-lvb-heals lvb)))
          ;; Weak cell to dead object cleared; weak cell to live b healed and preserved!
          (check (= +raw-nil+ (weak-cell-value conds w-dead)))
          (let ((wb (weak-cell-value conds w-live)))
            (check (raw-pointer-p wb))
            (check (= 200 (raw-payload-word model wb 0))))
          ;; Run 2 more full cycles to verify Marked0 <-> Marked1 <-> Remapped rotation!
          (dotimes (k 2)
            (dotimes (i 120) (alloc-c4 plan model 1 (+ 8000 i)))
            (with-protection (domain plan)
              (c4-collect-cycle plan roots))
            (let* ((ra (aref rvec 0))
                   (rb (raw-ref-slot model ra 0))
                   (rc (raw-ref-slot model rb 0)))
              (check (= (c4-good-color plan) (reference-color model ra)))
              (check (= 100 (raw-payload-word model ra 0)))
              (check (= 200 (raw-payload-word model rb 0)))
              (check (= 300 (raw-payload-word model rc 0)))
              (check (= (reference-address model ra)
                        (reference-address model (raw-ref-slot model rc 0)))))))))))

(defun run ()
  (let ((*checks* 0))
    (test-c4-colored-lvb-concurrent-relocate-and-iu)
    (report "Clamsara v21 C4 (Colored LVB, Off-Heap Forwarding, Concurrent Relocate)")))
