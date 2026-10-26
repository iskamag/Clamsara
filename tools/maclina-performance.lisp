;;; Register Clamsara and the patched Maclina dependencies, then run with SBCL.
;;; Execution only: original TEST* functions, warmed, no audit observers.
;;; Host-backed Maclina is an explicitly separate comparison, not guest storage.
(require :asdf)
(asdf:load-system :clamsara/maclina/tests)
(defpackage #:clamsara.maclina-performance
  (:use #:cl)
  (:local-nicknames (#:adapter #:clamsara.maclina)
                    (#:guest #:clamsara.maclina-guest)
                    (#:language #:clamsara.lisp-client)
                    (#:vm #:maclina.vm-cross)))
(in-package #:clamsara.maclina-performance)

(defclass measured-family (clamsara.maclina-guest::guest-family)
  ((ticks :initform 0 :accessor collection-ticks)))
(defvar *inside-collection* nil)
(defmacro measure-collection (&body body)
  `(if *inside-collection* (progn ,@body)
       (let ((*inside-collection* t) (start (get-internal-real-time)))
         (unwind-protect (progn ,@body)
           (incf (collection-ticks family) (- (get-internal-real-time) start))))))
(defmethod clamsara:collect-body :around ((family measured-family) roots)
  (measure-collection (call-next-method)))
(defmethod clamsara:collect-major-body :around ((family measured-family) roots)
  (measure-collection (call-next-method)))

(defun milliseconds (ticks) (* 1000d0 (/ ticks internal-time-units-per-second)))
(defun sample (thunk count &optional client)
  (let* ((family (when client (adapter:runtime-family client)))
         (before (when family (list (collection-ticks family)
                                    (adapter:minor-count family) (adapter:major-count family)
                                    (adapter:allocation-count client))))
         (bytes (sb-ext:get-bytes-consed)) (host-gc sb-ext:*gc-run-time*)
         (start (get-internal-real-time)))
    (dotimes (i count) (funcall thunk))
    (let ((elapsed (- (get-internal-real-time) start)))
      (list :ms (/ (milliseconds elapsed) count)
            :host-mib (/ (- (sb-ext:get-bytes-consed) bytes) count 1048576d0)
            :host-gc-ms (/ (milliseconds (- sb-ext:*gc-run-time* host-gc)) count)
            :collector-ms (if family (/ (milliseconds (- (collection-ticks family) (first before))) count) 0)
            :minors (if family (- (adapter:minor-count family) (second before)) 0)
            :majors (if family (- (adapter:major-count family) (third before)) 0)
            :allocations (if family (- (adapter:allocation-count client) (fourth before)) 0)))))

(defun report (program mode thunk count &optional client)
  (funcall thunk)
  (sb-ext:gc :full t)
  (let* ((samples (loop repeat 3 collect (sample thunk count client)))
         (ordered (sort (copy-list samples) #'< :key (lambda (x) (getf x :ms)))))
    (format *terminal-io* "~&PERF ~A ~A median ~S samples-ms ~S~%"
            program mode (second ordered) (mapcar (lambda (x) (getf x :ms)) samples)))
  (finish-output *terminal-io*))

(format t "~&~A ~A; three warmed samples, execution excludes loading/compilation.~%"
        (lisp-implementation-type) (lisp-implementation-version))
(dolist (program '(("div2" "TESTDIV2") ("destru" "TESTDESTRU") ("deriv" "TESTDERIV")))
  (destructuring-bind (name entry-name) program
    (let* ((*package* (make-package (gensym "PERF-") :use '(:cl)))
           (entry (intern entry-name))
           (path (asdf:system-relative-pathname :clamsara (format nil "bench/gabriel/reference/~A.cl" name)))
           (*standard-output* (make-broadcast-stream)) (*trace-output* (make-broadcast-stream)))
      (unwind-protect
           (progn
             (load path)
             (report name :native-sbcl (fdefinition entry) 100)
             (let* ((client (change-class (clamsara.lisp-client-tests:make-host-client)
                                         'clamsara.lisp-client-tests::host-client))
                    (execution (clamsara.lisp-client-tests::execution client)))
               (language:load-source client path)
               (report name :host-backed-maclina
                       (lambda () (vm:call-with-execution execution
                                    (lambda () (language:invoke client entry nil)))) 1))
             (dolist (mature-bytes '(131072 524288))
               (let* ((client (guest:make-guest-runtime :mature-bytes mature-bytes))
                      (execution (adapter::runtime-execution client)))
                 (adapter:load-program client path)
                 (change-class (adapter:runtime-family client) 'measured-family)
                 (report name (list :clamsara :nursery 32768 :mature mature-bytes)
                         (lambda ()
                           (vm:call-with-execution execution
                             (lambda ()
                               (vm:call-function client
                                 (clostrum:fdefinition client (language:environment client) entry) nil))))
                         1 client))))
        (delete-package *package*)))))
