;;;; Actual specialized acquisition and public nursery construction boundaries.
(defpackage #:clamsara.construction.typed-storage.test
  (:use #:cl #:clamsara #:clamsara.quality.support)
  (:export #:run-typed-storage-tests))
(in-package #:clamsara.construction.typed-storage.test)
(declaim (optimize (safety 3)))
(defvar *measurements* nil)

(defun rejected-p (reason function)
  (handler-case (progn (funcall function) nil)
    (clamsara::construction-rejected (c)
      (eq reason (clamsara::construction-rejection-reason c)))))

(defun acquire-history (clients element-type bits)
  (let* ((entries 4096)
         (description (clamsara::%make-resource-description
                        :identity (gensym "TYPED-")
                        :representation (list 'simple-array element-type '(*))
                        :logical-entry-bound entries :minimum-physical-bytes 0
                        :auxiliary-bytes 0 :allocation-context :construction-only
                        :exhaustion-action :reject-before-publication))
         (values (multiple-value-list
                  (clamsara::%acquire-construction-resource clients nil description nil)))
         (handle (first values)) (physical (second values)) (cap (fifth values))
         (signed-p (and (consp element-type) (eq (car element-type) 'signed-byte)))
         (low (if signed-p (- (ash 1 (1- bits))) 0))
         (high (1- (ash 1 (if signed-p (1- bits) bits)))))
    (unwind-protect
         (progn
           (check (and (= 5 (length values)) (= entries (third values))
                       (equal (array-element-type handle) element-type)
                       (typep handle (list 'simple-array element-type '(*)))
                       (= physical (clamsara::%host-object-storage handle)))
                  "Provider did not return actual exact specialized backing: ~S" element-type)
           (check (<= (ceiling (* entries bits) 8) physical
                      (+ 64 (ceiling (* entries bits) 8)))
                  "Typed backing has boxed-word cost: ~S ~D" element-type physical)
           (setf (aref handle 0) low (aref handle (1- entries)) high)
           ;; Bounds and range failures must leave adjacent entries intact.
           (dolist (bad (list (1- low) (1+ high)))
             (check (handler-case (progn (setf (aref handle 1) bad) nil)
                      (type-error () t)) "Out-of-width value was stored")
             (check (zerop (aref handle 1)) "Rejected store changed backing"))
           (dolist (bad (list -1 entries))
             (check (handler-case (progn (setf (aref handle bad) 0) nil)
                      (error () t)) "Out-of-bounds store succeeded"))
           (check (and (= low (aref handle 0)) (= high (aref handle (1- entries))))
                  "Boundary failure damaged another entry")
           (push (list element-type entries physical) *measurements*))
      (clamsara::%release-acquired-construction-resource clients cap))
    (check (clamsara::%simulator-resource-released-p cap) "Actual backing receipt not released")))

(defun frozen-representation-history ()
  (let* ((component (make-instance 'component))
         (representation (list 'simple-array (list 'unsigned-byte 32) (list '*)))
         (resource (make-resource-contribution component :typed representation))
         (claim (make-barrier-reservation-claim component '(:resource :typed) representation 7))
         (snapshot (clamsara::%snapshot-resource resource component nil 0))
         (claim-snapshot (clamsara::%snapshot-claim claim nil)))
    (setf (second (second representation)) 8 (car (third representation)) 99)
    (check (and (equal '(simple-array (unsigned-byte 32) (*))
                       (clamsara::%resource-description-representation snapshot))
                (equal (clamsara::%resource-description-representation snapshot)
                       (clamsara::%claim-description-entry-representation claim-snapshot)))
           "Caller mutation changed snapshotted type/claim")
    (let ((circular (list 'simple-array)))
      (setf (cdr circular) circular)
      (check (rejected-p :circular-parameter-tree
                        (lambda () (clamsara::%snapshot-resource
                                    (make-resource-contribution component :cycle circular)
                                    component nil 0)))
             "Circular representation escaped snapshot validation"))))

(defun nursery-boundary-history ()
  (let* ((limit (* 2 1024 1024))
         (facts (make-nursery-relations :extent limit :granule-size 4096 :packing-quantum 16))
         (domain (make-metadata-domain :base 0 :limit limit :granularity 16)))
    (check (= 512 (clamsara::%nr-nodes facts)) "Max nursery geometry is wrong")
    (check (make-claimore-nursery-space :name :maximum :extent limit :packing-quantum 16
             :object-start-map (make-object-start-marks :domain domain)
             :marks (make-epoch-marks :domain domain) :descriptor-capacity 32 :relations facts)
           "Exact 2 MiB nursery was refused")
    (dolist (bytes (list (+ limit 16) (* 64 1024 1024)))
      (dolist (function
                (list (lambda () (make-nursery-relations :extent bytes :granule-size 4096
                                                       :packing-quantum 16))
                      (lambda () (make-claimore-nursery-space :extent bytes :packing-quantum 16))))
        (check (handler-case (progn (funcall function) nil)
                 (runtime-rejection (c) (eq :nursery-extent-too-large (runtime-rejection-reason c))))
               "Oversized nursery was admitted: ~D" bytes)))
    ;; The cap belongs to the nursery protocol; mature/common spaces stay large.
    (let* ((extent (* 64 1024 1024))
           (domain (make-metadata-domain :base 0 :limit extent :granularity 16)))
      (check (make-marksweep-space :name :mature-substrate :extent extent :packing-quantum 16
               :object-start-map (make-object-start-marks :domain domain)
               :marks (make-epoch-marks :domain domain) :descriptor-capacity 32)
             "Nursery cap leaked into common/mature geometry"))))

(defun full-capacity-plan (nursery incoming spaces roots coordinator registry quantum)
  (declare (ignore incoming))
  (clamsara::%make-space-plan 'clamsara::sequential-runtime-plan :marksweep
    :spaces spaces :root-client roots :coordinator coordinator :registry registry
    :diagnostics (make-simulator-diagnostics)
    :trace-capacity (loop for space in spaces
                         sum (ceiling (clamsara::%space-extent space) quantum))
    :conditional-capacity 32 :finalizer-capacity 8 :packing-quantum quantum
    :allocation-routes (list (list :nursery nursery :all) (list :outside (second spaces) :all))))

(defun geometry-width-histories ()
  ;; Independent expected byte widths include both ordinal boundary crossings
  ;; and high object counts in a single large granule. No huge matrix is acquired.
  (dolist (case '((4096 16 16 8 8) (8192 16 16 16 16)
                  (2097152 8192 16 16 8) (1048576 16 16 16 16)
                  (1048592 16 16 32 32) (2097152 2097152 1 32 8)
                  (80 24 16 8 8)))
    (destructuring-bind (extent granule quantum index-width representative-width) case
      (let* ((facts (make-nursery-relations :extent extent :granule-size granule
                                           :packing-quantum quantum))
             (resources (component-resources facts)))
        (check (and (equal (nth-value 1 (describe-resource-contribution (nth 7 resources)))
                           (list 'simple-array (list 'unsigned-byte index-width) '(*)))
                    (equal (nth-value 1 (describe-resource-contribution (nth 8 resources)))
                           (list 'simple-array (list 'unsigned-byte representative-width) '(*))))
               "Nursery width does not cover its real index/count range: ~S" case)))))

(defun constructed-nursery-history ()
  (let ((rig (clamsara.claimore.relations.test::fixture
               :word :packed (* 2 1024 1024) 4096 nil nil 64 #'full-capacity-plan)))
    (unwind-protect
         (let* ((facts (clamsara.claimore.relations.test::rig-facts rig))
                (indices (clamsara::%nr-indices facts))
                (representatives (clamsara::%nr-representatives facts))
                (object (clamsara.claimore.relations.test::allocate rig)))
           (check (and (typep indices '(simple-array (unsigned-byte 16) (*)))
                       (typep representatives '(simple-array (unsigned-byte 16) (*))))
                  "Public constructor retained boxed index banks")
           (check (< (+ (clamsara::%host-object-storage indices)
                        (clamsara::%host-object-storage representatives)) 5200)
                  "Public nursery banks exceeded actual UB16 storage")
           (clamsara.claimore.relations.test::root rig 0 object)
           (clamsara.claimore.relations.test::collect-rig rig)
           (check (reference-value-valid-p (clamsara.claimore.relations.test::rig-model rig) object)
                  "Typed backing changed real collection behavior"))
      (clamsara.claimore.relations.test::close-rig rig))))

(defun run-typed-storage-tests ()
  (setf *measurements* nil)
  (frozen-representation-history)
  (nursery-boundary-history)
  (geometry-width-histories)
  (multiple-value-bind (plan clients address)
      (clamsara.construction.host-acquisition.test::host-fixture :normal)
    (declare (ignore plan address))
    (acquire-history clients 'bit 1)
    (dolist (width '(8 16 32 64))
      (acquire-history clients (list 'unsigned-byte width) width)
      (acquire-history clients (list 'signed-byte width) width)))
  (constructed-nursery-history)
  (format t "Typed storage: ~S; nursery <= 2 MiB boundaries and real collection passed.~%"
          (reverse *measurements*))
  t)
