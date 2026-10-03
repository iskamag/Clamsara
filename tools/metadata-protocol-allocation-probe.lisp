;;;; Hosted warmed logical-provider and actual packed/scalar/header field paths.
;;;; Cold admission is reflective; this is not native supervisor closure.
(require :asdf)
(declaim (optimize (sb-c::instrument-consing 3)))
(let ((root (uiop:pathname-parent-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry `(:source-registry (:directory ,root) :inherit-configuration))
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames ".asdf-cache/metadata-protocol-aprof/" root) :implementation))
     :ignore-inherited-configuration))
  (asdf:load-system :clamsara/host/fields/test :force :all)
  (asdf:load-system :clamsara/metadata/protocol/test :force :all))

(defvar *metadata-probe-control* nil)
(defun metadata-probe-positive-control ()
  (setf *metadata-probe-control* (make-array 4 :initial-element nil)))
(let ((bytes (sb-aprof:aprof-run #'metadata-probe-positive-control :stream nil)))
  (assert (plusp bytes))
  (format t "~&METADATA-ALLOCATION positive-control=~D bytes~%" bytes))
(clamsara.metadata.protocol.test:run-metadata-protocol-allocation)

(defun stored-metadata-round (marks range source-key destination-key)
  (clamsara:metadata-reset-range marks range)
  (clamsara:metadata-set-bit marks source-key)
  (clamsara:metadata-cas marks source-key 0 0)
  (clamsara:metadata-transfer marks source-key marks destination-key)
  (clamsara:metadata-fold marks range #'+ 0)
  (clamsara:metadata-map-present marks range #'values)
  (clamsara:metadata-clear-bit marks source-key)
  (clamsara:metadata-reset-range marks range))
(dolist (storage '(:packed :inline))
  (clamsara.quality.support:with-quality-world (world :algorithm :marksweep :mark-storage storage)
    (let ((marks (clamsara:space-marks (clamsara.quality.support:world-space world))))
      (multiple-value-bind (base limit granularity) (clamsara:metadata-bounds marks)
        (let ((range (cons base limit)) (destination-key (+ base granularity)))
          (assert (< destination-key limit))
          (dotimes (i 64) (stored-metadata-round marks range base destination-key))
          (let ((bytes (sb-aprof:aprof-run
                        (lambda () (dotimes (i 256) (stored-metadata-round marks range base destination-key)))
                        :stream nil)))
            (assert (zerop bytes))
            (format t "~&METADATA-STORED-ALLOCATION storage=~S rounds=256 bytes=~D~%" storage bytes)))))))
(let* ((marks (clamsara:make-scalar-side-marks
               :domain (clamsara:make-metadata-domain :base 4096 :limit 4160 :granularity 16)))
       (range '(4096 . 4160)))
  (clamsara:initialize-component
   marks (make-instance 'clamsara.metadata.protocol.test::provider-context :provider marks
                        :backing (make-array 4 :initial-element 0)))
  (clamsara:validate-component marks nil)
  (dotimes (i 64) (stored-metadata-round marks range 4096 4112))
  (let ((bytes (sb-aprof:aprof-run
                (lambda () (dotimes (i 256) (stored-metadata-round marks range 4096 4112))) :stream nil)))
    (assert (zerop bytes))
    (format t "~&METADATA-STORED-ALLOCATION storage=:SCALAR rounds=256 bytes=~D~%" bytes)))
(format t "~&METADATA-ALLOCATION-PASS~%")
