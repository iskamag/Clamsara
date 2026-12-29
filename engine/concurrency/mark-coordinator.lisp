(in-package #:clamsara.concurrency)

;;; ---------------------------------------------------------------------------
;;; Shared Concurrent Mark Coordinator (5 Slots — Zero Special-Var Smuggling!)
;;; Reused cleanly by G1, Iso+G1, Iso+DLG-r, C4, and LXR backup trace.
;;; Workers hold their thread-local WORK-PACKET in a lexical variable and pass
;;; a downward closure to MARK-COORD-DRAIN-STEP.
;;; ---------------------------------------------------------------------------

(defclass concurrent-mark-coordinator ()
  ((pool        :type work-packet-pool :initarg :pool :reader mark-coord-pool)
   (termination :type termination-coordinator :initarg :termination :reader mark-coord-termination)
   (satb        :type (or null satb-buffer) :initarg :satb :initform nil :reader mark-coord-satb)
   (active-word :type (simple-array (unsigned-byte 64) (1))
                :initform (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)
                :reader %mc-active-word)))

(defun make-concurrent-mark-coordinator (&key (packet-count 32) (packet-capacity 256)
                                              (satb-capacity 256) satb)
  (let* ((pool (make-work-packet-pool :packet-count packet-count
                                      :packet-capacity packet-capacity))
         (term (make-termination-coordinator pool))
         (sb (or satb (when satb-capacity (make-satb-buffer satb-capacity)))))
    (when sb (register-satb-buffer term sb))
    (make-instance 'concurrent-mark-coordinator
                   :pool pool :termination term :satb sb)))

(defun mark-coord-active-p (coord)
  (memory-fence-primitive :acquire)
  (plusp (aref (%mc-active-word coord) 0)))

(defun mark-coord-start (coord)
  (reset-pending (mark-coord-pool coord))
  (setf (aref (%mc-active-word coord) 0) 1)
  (memory-fence-primitive :release)
  t)

(defun mark-coord-stop (coord)
  (setf (aref (%mc-active-word coord) 0) 0)
  (memory-fence-primitive :release)
  nil)

(defun mark-coord-push (coord word)
  "Thread-safe packed push of marked object WORD into COORD's work-packet pool (handles overflow)."
  (declare (type (unsigned-byte 64) word))
  (pool-push-word-shared (mark-coord-pool coord) word))

(defun mark-coord-drain-satb (coord fn)
  "Drain all registered SATB buffers invoking downward lexical closure FN(word) (0.0 B consing!)."
  (let* ((term (mark-coord-termination coord))
         (bufs (%term-satb-buffers term))
         (st (%term-satb-state term))
         (n (progn (memory-fence-primitive :acquire) (the fixnum (aref st 1))))
         (total 0))
    (declare (type simple-vector bufs)
             (type (simple-array (unsigned-byte 64) (2)) st)
             (type fixnum n total))
    (dotimes (i n total)
      (let ((buf (svref bufs i)))
        (when buf
          (incf total (flush-satb-buffer (the satb-buffer buf) fn)))))))

(defun mark-coord-drain-step (coord visit-word-fn &key (budget 64))
  "Pop up to BUDGET work words using a thread-local packet (ZERO special variables!)
and invoke downward lexical closure VISIT-WORD-FN(word push-fn) where PUSH-FN(child-word)
pushes directly into this worker's local packet. Returns number of words processed."
  (declare (type fixnum budget))
  (let* ((pool (mark-coord-pool coord))
         (term (mark-coord-termination coord))
         (done 0)
         (out-pkt nil)
         (in-pkt nil))
    (declare (type fixnum done)
             (type (or null work-packet) out-pkt in-pkt))
    (worker-enter term)
    (unwind-protect
         (flet ((push-local (word)
                  (declare (type (unsigned-byte 64) word))
                  (multiple-value-bind (next-pkt ok)
                      (pool-push-word-with-packet pool out-pkt word)
                    (declare (type (or null work-packet) next-pkt))
                    (setf out-pkt next-pkt)
                    ok)))
           (declare (dynamic-extent #'push-local))
           (loop while (< done budget) do
             (multiple-value-bind (word next-in ok)
                 (pool-pop-word-with-packet pool in-pkt)
               (declare (type (or null work-packet) next-in))
               (setf in-pkt next-in)
               (unless ok
                 ;; Flush shared staging packet first if any roots were pushed via MARK-COORD-PUSH
                 (pool-flush-local-packet pool)
                 (multiple-value-bind (ws ns oks) (pool-pop-word-with-packet pool in-pkt)
                   (declare (type (or null work-packet) ns))
                   (setf in-pkt ns)
                   (if oks
                       (setf word ws ok t)
                       (when (and out-pkt (plusp (work-packet-count out-pkt)))
                         (setf in-pkt out-pkt out-pkt nil)
                         (multiple-value-bind (w2 n2 ok2) (pool-pop-word-with-packet pool in-pkt)
                           (declare (type (or null work-packet) n2))
                           (setf in-pkt n2)
                           (when ok2 (setf word w2 ok t))))))
                 (unless ok (return)))
               (funcall visit-word-fn word #'push-local)
               (incf done)))
           done)
      (when in-pkt (pool-flush-packet pool in-pkt))
      (when out-pkt (pool-flush-packet pool out-pkt))
      (worker-leave term))))

(defun mark-coord-terminated-p (coord)
  (work-terminated-p (mark-coord-termination coord)))
