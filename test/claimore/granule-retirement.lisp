;;;; Independent packing geometry and fail-closed backend authority checks.
(defpackage #:clamsara.claimore.granule-retirement.test
  (:use #:cl #:clamsara)
  (:local-nicknames (#:r #:clamsara.claimore.relations.test))
  (:export #:run-granule-retirement-tests))
(in-package #:clamsara.claimore.granule-retirement.test)

(defun geometry-case (extent granule quantum bits)
  (let* ((facts (make-nursery-relations :extent extent :granule-size granule :packing-quantum quantum))
         (n (ceiling extent granule))
         (mask (make-array (+ n 7) :element-type 'bit :initial-element 1))
         (expected (make-array extent :element-type 'bit :initial-element 0))
         (actual (make-array extent :element-type 'bit :initial-element 0)))
    (dotimes (i n) (setf (sbit mask i) (ldb (byte 1 i) bits)))
    ;; Independent byte oracle: every dead granule selects its whole packing
    ;; quantum. This checks geometry; successful authority separately proves
    ;; every current allocation touching selected quanta has a dead whole span.
    (dotimes (address extent)
      (when (zerop (sbit mask (floor address granule)))
        (let ((first (* quantum (floor address quantum))))
          (loop for byte from first below (+ first quantum) do
            (setf (sbit expected byte) 1)))))
    (let ((cursor 0))
      (loop
            (multiple-value-bind (start end next) (clamsara::%next-nursery-dead-range facts mask cursor)
              (unless start (return))
              (assert (and (< cursor next) (zerop (mod start quantum))
                           (zerop (mod end quantum)) (<= 0 start end extent)))
              (loop for byte from start below end do
                (assert (zerop (sbit actual byte)))
                (setf (sbit actual byte) 1))
              (setf cursor next)))
      (assert (equalp actual expected)))
    (loop for i from n below (length mask) do (assert (= 1 (sbit mask i))))))

(defvar *malformed-authority* nil)
(defmethod clamsara::%nursery-granule-retirement-authority :around ((plan t) space cycle)
  (if *malformed-authority* (values-list *malformed-authority*) (call-next-method)))

(defun allocated-boundary-case (abi starts spanning-p)
  (let* ((rig (r::fixture abi starts 128 24))
         (root (r::allocate rig))
         (span (when spanning-p (r::allocate rig :wide)))
         (facts (r::rig-facts rig)) (n (clamsara::%nr-nodes facts))
         (pins (make-array n :element-type 'bit :initial-element 0)))
    (setf (sbit pins 0) 1)
    ;; Use actual allocation/span facts and the actual public relation query;
    ;; no authority or destructive collector permission is synthesized here.
    (multiple-value-bind (retained passes converged visited reason)
        (clamsara::%query-nursery-relations facts pins 16)
      (declare (ignore passes converged visited)) (assert (null reason))
      (multiple-value-bind (start end next)
          (clamsara::%next-nursery-dead-range facts retained 0)
        (declare (ignore next))
        (assert (and (= start (if spanning-p 64 16)) (= end 128)))
        (assert (zerop (count-object-starts (clamsara::%space-object-start-map (r::rig-space rig))
                                           (+ 4096 start) (+ 4096 end))))))
    (assert (and (reference-value-valid-p (r::rig-model rig) root)
                 (or (null span) (reference-value-valid-p (r::rig-model rig) span))))
    (r::close-rig rig)))

(defun authority-refusal-case (abi starts)
  (let* ((rig (r::fixture abi starts)) (object (r::allocate rig))
         (model (r::rig-model rig)) (space (r::rig-space rig))
         (cycle (clamsara::%plan-cycle (r::rig-plan rig)))
         (generation (clamsara::metadata-generation (clamsara::%space-object-start-map space))))
    ;; A real constructed image's dormant/unqueried cycle grants no authority.
    ;; No successful authority is synthesized by this test.
    (assert (equal (multiple-value-list (clamsara::retire-nursery-granules model space cycle))
                   '(:retained :preflight-failed)))
    (assert (equal (multiple-value-list (clamsara::prepare-nursery-granule-retirement model space cycle))
                   '(:retained :unsupported-granule-retirement)))
    (dolist (tuple '((nil) (nil nil nil) (nil nil nil nil :excess)
                    (nil nil nil t) (nil nil :foreign nil)))
      (let ((*malformed-authority* tuple))
        ;; Destructive entry refuses this dormant cycle before any callback;
        ;; only the read-only preparation reaches malformed authority methods.
        (assert (equal (multiple-value-list (clamsara::retire-nursery-granules model space cycle))
                       '(:retained :preflight-failed)))
        (assert (handler-case
                    (progn (clamsara::prepare-nursery-granule-retirement model space cycle) nil)
                  (runtime-rejection (condition)
                    (eq :fatal-invariant (runtime-rejection-reason condition)))))))
    (assert (and (reference-value-valid-p model object) (= 16 (object-size model object))
                 (= generation (clamsara::metadata-generation (clamsara::%space-object-start-map space)))))
    (r::close-rig rig)))

(defun run-granule-retirement-tests ()
  (let ((cases 0))
    (dolist (geometry '((64 1 16) (64 8 16) (64 16 16) (64 17 16) (128 24 16) (128 31 16)
                        (128 32 16) (128 65 16)))
      (destructuring-bind (extent granule quantum) geometry
        (dotimes (bits (if (= granule 1) 1024 (ash 1 (ceiling extent granule))))
          (geometry-case extent granule quantum bits) (incf cases))))
    (dolist (abi '(:host :word))
      (dolist (starts '(:packed :scalar))
        (authority-refusal-case abi starts)
        (allocated-boundary-case abi starts nil)
        (allocated-boundary-case abi starts t)))
    (format t "~&GRANULE-RETIREMENT ~D independent geometry cases; four real authority profiles; eight allocated G24/Q16 boundary queries PASS~%" cases)
    t))
