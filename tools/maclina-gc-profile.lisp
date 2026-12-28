;;; SBCL/Linux diagnostic. Register Clamsara and patched Maclina, then --script.
;;; Original Gabriel execution; compilation and warm-up are outside measurement.
(require :asdf)
(require :sb-sprof)
(asdf:load-system :clamsara/maclina)
(asdf:load-system :clamsara/word-memory)
(defpackage #:clamsara.maclina-gc-profile
  (:use #:cl)
  (:local-nicknames (#:gc #:clamsara) (#:adapter #:clamsara.maclina)
                    (#:guest #:clamsara.maclina-guest) (#:host #:clamsara.threst-hosted)
                    (#:language #:clamsara.lisp-client) (#:vm #:maclina.vm-cross)))
(in-package #:clamsara.maclina-gc-profile)

(defparameter +phases+ #(:roots :remembered :trace :plan :promotion :reclaim :evacuation-plan :reset))
;; Extent/capacity accounting runs separately from all timing passes.
(defstruct reclamation
  (young-before 0) (old-before 0) (old-after 0) (promoted 0) (promoted-objects 0)
  (evacuated 0) (young-dead 0) (old-dead 0) (dead-objects 0) (reusable-gain 0))
(defstruct meter
  (reclamation nil)
  (count 0) (mature-stores 0) (remembered-scans 0) (root-locations 0) (pause (make-array 20000 :initial-element 0))
  (core (make-array 20000 :initial-element 0)) (major (make-array 20000 :element-type 'bit :initial-element 0))
  (host-bytes (make-array 20000 :initial-element 0)) (host-gc (make-array 20000 :initial-element 0))
  (copies (make-array 20000 :initial-element 0)) (objects (make-array 20000 :initial-element 0))
  (phase-ns (make-array 8 :initial-element 0)) (phase-calls (make-array 8 :initial-element 0)))
(defvar *meter* nil)
(defvar *pause* nil)
(defvar *inside-core* nil)
(defvar *phases* nil)
(defvar *work-counts* nil)
(defvar *reclamation* nil)
(defvar *family* nil)
(defvar *in-dirty* nil)
(defvar *phase-children* 0)
(defvar *original-collection*)

(declaim (inline now))
(defun now ()
  (multiple-value-bind (seconds nanoseconds) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (unless seconds (error "CLOCK_MONOTONIC failed"))
    (+ (* seconds 1000000000) nanoseconds)))

(defclass metered-family (guest::guest-family) ())
(defmacro time-core (&body body)
  `(if (or (null *pause*) *inside-core* *reclamation*) (progn ,@body)
       (let ((*inside-core* t) (start (now)))
         (unwind-protect (progn ,@body)
           (incf (aref (meter-core *meter*) *pause*) (- (now) start))))))
(defmethod gc:collect-body :around ((family metered-family) roots)
  (time-core (call-next-method)))
(defmethod gc:collect-major-body :around ((family metered-family) roots)
  (when *pause* (setf (sbit (meter-major *meter*) *pause*) 1))
  (time-core (call-next-method)))

(defun inventory-bytes (allocator)
  (let ((model (gc:allocator-model allocator)) (cursor (gc:allocator-base allocator))
        (bytes 0) (objects 0))
    (loop
      (multiple-value-bind (reference next present) (gc:next-allocated allocator cursor)
        (unless present (return))
        (setf cursor next)
        (incf bytes (gc:object-span model reference))
        (incf objects)))
    (assert (= objects (gc:allocated-count allocator)))
    bytes))

(defun mature-available (allocator)
  ;; Diagnostic access to stock Immix geometry: free lines plus the still
  ;; usable leased bump suffix. Aggregate capacity is not a contiguous-fit proof.
  (let* ((cands (slot-value allocator 'gc::candidates-stratum))
         (lines (gc:immix-lines-stratum allocator))
         (nlines (clamsara.strata-protocol:stratum-cell-count lines)))
    (assert (zerop (clamsara.strata:host-bit-stratum-count-ones
                    cands 0 (clamsara.strata-protocol:stratum-cell-count cands))))
    (+ (* (- nlines (clamsara.strata:host-bit-stratum-count-ones lines 0 nlines))
          (gc:immix-line-size allocator))
       (- (slot-value allocator 'gc::end) (slot-value allocator 'gc::cursor)))))

(defun measure-reclamation (family major)
  (let* ((*family* family) (record (aref (meter-reclamation *meter*) *pause*))
         (young (gc:genimmix-nursery family)) (old (gc:genimmix-mature family))
         (young-bytes (inventory-bytes young)) (old-bytes (inventory-bytes old))
         (young-count (gc:allocated-count young)) (old-count (gc:allocated-count old))
         (old-available (mature-available old)))
    (setf (reclamation-young-before record) young-bytes (reclamation-old-before record) old-bytes)
    (multiple-value-prog1 (funcall *original-collection* family :major major)
      (assert (and (zerop (gc:allocated-count young))
                   (= (gc:bump-cursor young) (gc:allocator-base young))))
      (let* ((old-after (inventory-bytes old)) (promoted (reclamation-promoted record))
             (young-dead (- young-bytes promoted)) (old-dead (- (+ old-bytes promoted) old-after)))
        (assert (and (<= 0 young-dead young-bytes) (<= 0 old-dead old-bytes)
                     (<= (reclamation-promoted-objects record) young-count)))
        (when (zerop (sbit (meter-major *meter*) *pause*))
          (assert (and (zerop old-dead) (zerop (reclamation-evacuated record)))))
        (setf (reclamation-old-after record) old-after
              (reclamation-young-dead record) young-dead (reclamation-old-dead record) old-dead
              (reclamation-dead-objects record) (- (+ young-count old-count) (gc:allocated-count old))
              (reclamation-reusable-gain record) (+ young-bytes (- (mature-available old) old-available)))
        (assert (not (minusp (reclamation-dead-objects record))))))))

(defun measured-collection (family major)
  ;; Named, non-tail frame also identifies GC-active CPU samples. Do not mask
  ;; SIGPROF around pauses: a pending signal would bias samples toward entry.
  (if (null *meter*) (funcall *original-collection* family :major major)
      (let* ((*pause* (meter-count *meter*))
             (memory (gc:collector-model family))
             (copies (adapter:copy-count memory))
             (objects (gc:allocated-count (gc:genimmix-nursery family)))
             (host-bytes (sb-ext:get-bytes-consed)) (host-gc sb-ext:*gc-run-time*))
        (when (= *pause* (length (meter-pause *meter*))) (error "Pause record capacity exhausted"))
        (multiple-value-prog1
            (if *reclamation* (measure-reclamation family major)
                (let ((start (now)))
                  (multiple-value-prog1 (funcall *original-collection* family :major major)
                    (setf (aref (meter-pause *meter*) *pause*) (- (now) start)))))
          (setf (aref (meter-copies *meter*) *pause*) (- (adapter:copy-count memory) copies)
                (aref (meter-objects *meter*) *pause*) objects
                (aref (meter-host-bytes *meter*) *pause*) (- (sb-ext:get-bytes-consed) host-bytes)
                (aref (meter-host-gc *meter*) *pause*) (- sb-ext:*gc-run-time* host-gc))
          (incf (meter-count *meter*))))))

(defmacro time-phase (index &body body)
  (let ((elapsed (gensym)) (children (gensym)) (start (gensym)))
    `(if (and *pause* *phases*)
         (let ((,start (now)))
           (multiple-value-prog1
               (let ((*phase-children* 0))
                 (unwind-protect (progn ,@body)
                   (let* ((,elapsed (- (now) ,start)) (,children *phase-children*))
                     (incf (aref (meter-phase-ns *meter*) ,index) (- ,elapsed ,children))
                     (incf (aref (meter-phase-calls *meter*) ,index))
                     (setf ,start ,elapsed))))
             (incf *phase-children* ,start)))
         (progn ,@body))))

(defmacro with-hooks (&body body)
  ;; Interposition is confined to this diagnostic process; restore every
  ;; function on exit. No collector algorithm or guest representation changes.
  `(let ((*original-collection* (fdefinition 'host:collect-hosted)) (saved nil))
     (flet ((hook (name maker)
              (let ((old (fdefinition name)))
                (push (cons name old) saved)
                (setf (fdefinition name) (funcall maker old)))))
       (unwind-protect
            (progn
              (hook 'host:collect-hosted
                    (lambda (old) (declare (ignore old))
                      (lambda (family &key major) (measured-collection family major))))
              (when *reclamation*
                (hook 'gc:copy-object
                      (lambda (old)
                        (lambda (model source destination)
                          (if (and *pause* (eq model (gc:collector-model *family*)))
                              (let ((address (gc:reference-address model source))
                                    (bytes (gc:object-span model source))
                                    (young (gc:genimmix-nursery *family*))
                                    (record (aref (meter-reclamation *meter*) *pause*)))
                                (multiple-value-prog1 (funcall old model source destination)
                                  (if (<= (gc:allocator-base young) address (1- (gc:allocator-limit young)))
                                      (progn (incf (reclamation-promoted record) bytes)
                                             (incf (reclamation-promoted-objects record)))
                                      (incf (reclamation-evacuated record) bytes))))
                              (funcall old model source destination))))))
              (when *work-counts*
                (hook 'gc:remember-store
                      (lambda (old)
                        (lambda (barrier address)
                          (let ((allocator (gc:barrier-allocator barrier)))
                            (when (<= (gc:allocator-base allocator) address (1- (gc:allocator-limit allocator)))
                              (incf (meter-mature-stores *meter*))))
                          (funcall old barrier address))))
                (hook 'gc:map-dirty-objects
                      (lambda (old) (lambda (barrier visitor)
                                      (let ((*in-dirty* t)) (funcall old barrier visitor)))))
                (hook 'gc:scan-object
                      (lambda (old) (lambda (visitor object)
                                      (when *in-dirty* (incf (meter-remembered-scans *meter*)))
                                      (funcall old visitor object))))
                (hook 'vm:visit-root
                      (lambda (old) (lambda (visitor source location)
                                      (when (typep visitor 'adapter::root-bridge)
                                        (incf (meter-root-locations *meter*)))
                                      (funcall old visitor source location)))))
              (when *phases*
                (macrolet ((install (name index lambda-list arguments)
                             `(hook ',name (lambda (old)
                                             (lambda ,lambda-list (time-phase ,index (funcall old ,@arguments)))))))
                  (install gc:map-root-references 0 (roots visitor) (roots visitor))
                  (install gc:map-dirty-objects 1 (barrier visitor) (barrier visitor))
                  (install gc:finish-marking-work 2 (family) (family))
                  (install gc:immix-promotion-fits-p 3 (allocator source marks owner &optional retained)
                           (allocator source marks owner retained))
                  (install gc::promote-marked-nursery 4 (family) (family))
                  (install gc:reclaim-unmarked 5 (allocator marks owner) (allocator marks owner))
                  (install gc:select-evacuation-candidates 6 (allocator owner) (allocator owner))
                  (install gc:finish-collection 7 (family) (family))))
              ,@body)
         (dolist (entry saved) (setf (fdefinition (car entry)) (cdr entry)))))))

(defun ms (ns) (/ ns 1000000d0))
(defun percentile (sorted fraction)
  (if sorted (nth (max 0 (1- (ceiling (* (length sorted) fraction)))) sorted) 0))
(defun report-meter (name mode meter repetitions)
  (let ((total (loop for i below (meter-count meter) sum (aref (meter-pause meter) i)))
        (core (loop for i below (meter-count meter) sum (aref (meter-core meter) i))))
    (format t "~&GC ~A ~A total-ms/call=~,3F core-ms/call=~,3F stop-protocol-ms/call=~,3F~%"
            name mode (/ (ms total) repetitions) (/ (ms core) repetitions) (/ (ms (- total core)) repetitions))
    (format t "~&  host-MiB/call=~,4F host-GC-ms/call=~,4F~%"
            (/ (loop for i below (meter-count meter) sum (aref (meter-host-bytes meter) i)) repetitions 1048576d0)
            (* 1000d0 (/ (loop for i below (meter-count meter) sum (aref (meter-host-gc meter) i))
                         repetitions internal-time-units-per-second)))
    (dolist (kind '(0 1))
      (let* ((indices (loop for i below (meter-count meter) when (= kind (sbit (meter-major meter) i)) collect i))
             (times (sort (mapcar (lambda (i) (aref (meter-pause meter) i)) indices) #'<)))
        (format t "~&  ~A n=~D mean-ms=~,4F p50=~,4F p95=~,4F max=~,4F zero-copy=~D copies=~D nursery-objects=~D~%"
                (if (zerop kind) :minor :major) (length indices)
                (if indices (ms (/ (reduce #'+ times) (length indices))) 0)
                (ms (percentile times 0.5)) (ms (percentile times 0.95)) (ms (if times (car (last times)) 0))
                (count-if (lambda (i) (zerop (aref (meter-copies meter) i))) indices)
                (loop for i in indices sum (aref (meter-copies meter) i))
                (loop for i in indices sum (aref (meter-objects meter) i)))))
    (when (eq mode :phases)
      (assert (<= (reduce #'+ (meter-phase-ns meter)) core total))
      (dotimes (i (length +phases+))
        (format t "~&  ~A exclusive-ms/call=~,3F calls=~D~%" (aref +phases+ i)
                (/ (ms (aref (meter-phase-ns meter) i)) repetitions) (aref (meter-phase-calls meter) i)))
      (let ((majors (count 1 (meter-major meter) :end (meter-count meter))))
        (when (plusp majors)
          (format t "~&  :mature-reclaim-ms/major=~,4F major-samples=~D~%"
                  (ms (/ (aref (meter-phase-ns meter) 5) majors)) majors)))
      (format t "~&  :other-core exclusive-ms/call=~,3F~%"
              (/ (ms (- core (reduce #'+ (meter-phase-ns meter)))) repetitions)))))

(defun report-reclamation (name meter)
  (dolist (kind '(0 1))
    (let* ((records (loop for i below (meter-count meter)
                          when (= kind (sbit (meter-major meter) i))
                            collect (aref (meter-reclamation meter) i)))
           (dead (sort (mapcar (lambda (r) (+ (reclamation-young-dead r) (reclamation-old-dead r))) records) #'<)))
      (when records
        (flet ((mean (reader) (/ (reduce #'+ records :key reader) (length records)))
               (kib (bytes) (/ bytes 1024d0)))
          (format t "~&GC-RECLAIM ~A ~A n=~D dead-KiB-mean=~,3F p50=~,3F p95=~,3F min=~,3F max=~,3F~%"
                  name (if (zerop kind) :minor :major) (length records)
                  (kib (/ (reduce #'+ dead) (length records)))
                  (kib (percentile dead 0.5)) (kib (percentile dead 0.95)) (kib (first dead)) (kib (car (last dead))))
          (format t "  young-before-KiB=~,3F young-dead-KiB=~,3F old-before-KiB=~,3F old-dead-KiB=~,3F old-after-KiB=~,3F~%"
                  (kib (mean #'reclamation-young-before)) (kib (mean #'reclamation-young-dead))
                  (kib (mean #'reclamation-old-before)) (kib (mean #'reclamation-old-dead)) (kib (mean #'reclamation-old-after)))
          (format t "  promoted-KiB=~,3F evacuated-KiB=~,3F net-reusable-KiB=~,3F dead-objects=~,1F nursery-survival-percent=~,3F~%"
                  (kib (mean #'reclamation-promoted)) (kib (mean #'reclamation-evacuated))
                  (kib (mean #'reclamation-reusable-gain)) (float (mean #'reclamation-dead-objects))
                  (let ((young (reduce #'+ records :key #'reclamation-young-before)))
                    (if (zerop young) 0d0 (* 100d0 (/ (reduce #'+ records :key #'reclamation-promoted) young))))))))))

(defun gc-sample-report ()
  ;; SB-SPROF exposes experimental traces; decoding their frame names uses SBCL
  ;; internals only in this diagnostic, never in the client or collector.
  (sb-sprof:report :type nil) ; decode the profiler's raw buffers first
  (let ((total 0) (selected 0) (self (make-hash-table :test #'equal))
        (inclusive (make-hash-table :test #'equal)))
    (sb-sprof:map-traces
     (lambda (thread trace)
       (declare (ignore thread)) (incf total)
       (let ((names nil))
         (sb-sprof::map-trace-pc-locs
          (lambda (info pc)
            (declare (ignore pc))
            (push (if (typep info 'sb-di:debug-fun) (sb-di:debug-fun-name info) info) names)) trace)
         ;; MAP-TRACE-PC-LOCS visits outermost to innermost; NAMES is leaf first.
         (let ((boundary (position 'measured-collection names :test #'equal)))
           (when boundary
             (incf selected)
             (incf (gethash (first names) self 0))
             (dolist (name (remove-duplicates (subseq names 0 (1+ boundary)) :test #'equal))
               (incf (gethash name inclusive 0)))))))
     sb-sprof::*samples*)
    (assert (plusp selected))
    (format t "~&GC-CPU selected=~D all-samples=~D~%" selected total)
    (dolist (table (list self inclusive))
      (format t "~&~A percentages of GC-selected samples~%" (if (eq table self) :self :inclusive))
      (loop for (name . count) in
              (subseq (sort (loop for name being the hash-keys of table using (hash-value count)
                                 collect (cons name count)) #'> :key #'cdr)
                      0 (min 18 (hash-table-count table)))
            do (format t "  ~6,2F% ~D ~S~%" (if (plusp selected) (* 100d0 (/ count selected)) 0) count name)))))

(defun run-program (name entry-name nursery mature repetitions profilep)
  (let* ((*package* (make-package (gensym "GC-PROBE-") :use '(:cl)))
         (client (guest:make-guest-runtime :nursery-bytes nursery :mature-bytes mature))
         (entry (intern entry-name)) (sink (make-broadcast-stream))
         (path (asdf:system-relative-pathname :clamsara (format nil "bench/gabriel/reference/~A.cl" name))))
    (unwind-protect
         (progn
           (adapter:load-program client path)
           (change-class (adapter:runtime-family client) 'metered-family)
           (flet ((run ()
                    (let ((*standard-output* sink) (*trace-output* sink))
                      (vm:call-with-execution (adapter::runtime-execution client)
                        (lambda () (vm:call-function client
                                     (clostrum:fdefinition client (language:environment client) entry) nil))))))
             (run) (run)
             (format t "~&CONFIG ~A nursery=~D mature=~D repetitions=~D~%" name nursery mature repetitions)
             (dolist (mode (cond ((equal (uiop:getenv "CLAMSARA_GC_RECLAMATION") "1") '(:reclamation))
                                 ((equal (uiop:getenv "CLAMSARA_GC_COUNTS") "1") '(:work))
                                 (t '(:pause :phases))))
               (let ((*meter* (make-meter)) (*phases* (eq mode :phases)) (*work-counts* (eq mode :work))
                     (*reclamation* (eq mode :reclamation)))
                 (when *reclamation*
                   (setf (meter-reclamation *meter*)
                         (map 'vector (lambda (x) (declare (ignore x)) (make-reclamation)) (meter-pause *meter*))))
                 (adapter:release-results client)
                 (adapter:collect-runtime client)
                 (sb-ext:gc :full t)
                 (with-hooks (dotimes (i repetitions) (run)))
                 (cond (*reclamation* (report-reclamation name *meter*))
                       (*work-counts*
                        (format t "~&GC-WORK ~A repetitions=~D mature-stores=~D remembered-object-scans=~D root-location-visits=~D collections=~D~%"
                                name repetitions (meter-mature-stores *meter*) (meter-remembered-scans *meter*)
                                (meter-root-locations *meter*) (meter-count *meter*)))
                       (t (report-meter name mode *meter* repetitions)))))
             (when profilep
               (let ((*meter* (make-meter)) (*phases* nil))
                 (adapter:release-results client)
                 (adapter:collect-runtime client)
                 (sb-ext:gc :full t)
                 (with-hooks
                   (sb-sprof:with-profiling (:mode :cpu :sample-interval 0.001 :max-samples 40000 :reset t)
                     (dotimes (i repetitions) (run))))
                 (gc-sample-report)))))
      (delete-package *package*))))

;;; Exact extent accounting. This runs without the trace/timing passes so
;;; promotion, evacuation, and line slack are asserted instead of sampled.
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
           (live (clamsara.word-memory:allocate-node old #(nil nil)
                                                      (if fragmented #(-1 -2) #())))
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
      (let ((first (aref (meter-reclamation *meter*) 0))
            (second (aref (meter-reclamation *meter*) 1)))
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

(defun main ()
  (let* ((repetitions (parse-integer (or (uiop:getenv "CLAMSARA_GC_REPETITIONS") "8")))
         (nursery (parse-integer (or (uiop:getenv "CLAMSARA_GC_NURSERY") "32768")))
         (mature (parse-integer (or (uiop:getenv "CLAMSARA_GC_MATURE") "524288")))
         (only (uiop:getenv "CLAMSARA_GC_PROGRAM"))
         (profilep (and (not (equal (uiop:getenv "CLAMSARA_GC_PROFILE") "0"))
                        (not (equal (uiop:getenv "CLAMSARA_GC_RECLAMATION") "1")))))
    (assert (<= 1 repetitions 30))
    (format t "~&~A ~A; monotonic nanosecond clock; separately timed/profiled/accounted passes.~%"
            (lisp-implementation-type) (lisp-implementation-version))
    (dolist (program '(("div2" "TESTDIV2") ("destru" "TESTDESTRU") ("deriv" "TESTDERIV")))
      (when (or (null only) (string= only (first program)))
        (run-program (first program) (second program) nursery mature repetitions profilep)))))

(if (uiop:getenv "CLAMSARA_GC_ACCOUNTING")
    (progn
      (check-accounting nil)
      (check-accounting t)
      (format t "~&GC accounting: dead extents, promotion, evacuation, and line slack PASS.~%"))
    (main))
