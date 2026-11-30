(in-package #:clamsara.engine-tests)

;;; Exhaustive finite membership is an independent oracle for cold inclusion.
(defun request-inclusion-oracle ()
  (let ((languages
          (loop for q in '(8 16 32) append
            (loop for low in '(1 2) append
              (loop for width in '(0 2)
                    collect (make-quantized-requests q (* q low) (* q (+ low width))))))))
    (dolist (source languages)
      (dolist (destination languages)
        (loop for bound from 0 to 160 do
          (check (eql (eq t (requests-cover-p destination source bound))
                      (loop for bytes from 1 to bound
                            always (or (not (valid-request-p source bytes))
                                       (valid-request-p destination bytes))))))))))

(defclass narrowed-requests (quantized-requests) ())
(defmethod valid-request-p ((language narrowed-requests) bytes)
  (and (call-next-method) (>= bytes 32)))
(defmethod requests-aligned-p ((language narrowed-requests) quantum)
  ;; This authored subtype supplies its true alignment proof, but no inclusion
  ;; proof. It must not inherit the stock range class's positive inclusion.
  (zerop (mod (request-quantum language) quantum)))

(defclass sixteen-byte-requests (request-language) ())
(defmethod valid-request-p ((language sixteen-byte-requests) bytes)
  (eql bytes 16))
(defmethod requests-aligned-p ((language sixteen-byte-requests) quantum)
  (and (= (request-maximum language) 16) (zerop (mod 16 quantum))))
(defmethod requests-cover-p ((destination sixteen-byte-requests)
                            (source sixteen-byte-requests) span-bound)
  (declare (ignore span-bound))
  (and (= (request-maximum source) 16) (= (request-maximum destination) 16)))

(defun request-provider-boundaries ()
  (dolist (shape '((8 0 64) (8 -8 64) (0 8 64) (3 3 63) (8 12 64)
                   (8 16 15) (8 8 63) (8 8 :unknown)))
    (let* ((domain (make-local-domain)) (model (make-headered-memory domain 256))
           (valid (make-quantized-requests 8 8 64))
           ;; Direct construction of a malformed language: hosts with enforced
           ;; slot types refuse the instance itself, which is also a refusal.
           (language (handler-case
                         (make-instance 'quantized-requests :quantum (first shape)
                                        :minimum (second shape) :maximum (third shape))
                       (error () nil))))
      (when language
        (check (null (requests-aligned-p language 8)))
        (check (null (requests-cover-p valid language 64)))
        (check (null (requests-cover-p language valid 64)))
        (rejects (make-bump-allocator model 0 64 :requests language)))
      (check (null (domain-owner domain)))
      (check (typep (make-bump-allocator model 0 64) 'bump-allocator))))
  (let* ((domain (make-local-domain)) (model (make-headered-memory domain 2048))
         (narrow (make-instance 'narrowed-requests :quantum 8 :minimum 8 :maximum 64))
         (a (make-bounded-bump-allocator model 0 256 64 :requests narrow))
         (b (make-bounded-bump-allocator model 512 768 64)))
    (check (null (requests-cover-p (allocator-requests b) narrow 256)))
    (check (null (requests-cover-p narrow (allocator-requests b) 256)))
    (rejects (make-cheney a b))
    (check (null (domain-owner domain)))
    (check (null (slot-value a 'clamsara::first-user)))
    (rejects (make-bump-allocator model 1024 1280
               :requests (make-instance 'request-language :maximum 64)))
    ;; A failed request proof publishes no extent claim.
    (check (typep (make-bump-allocator model 1024 1280) 'bump-allocator))
    (rejects (make-bump-allocator model 1280 1536
               :requests (make-quantized-requests 4 4 64)))
    (check (typep (make-bump-allocator model 1280 1536
                   :requests (make-quantized-requests 16 16 64)) 'bump-allocator))
    (rejects (make-pool-allocator model 1536 1792 32
               :requests (make-quantized-requests 8 8 64)))
    (check (typep (make-pool-allocator model 1536 1792 32) 'pool-allocator)))
  ;; Alignment is about actual members, including a singleton whose nominal
  ;; step is smaller than the physical quantum. It must not be over-refused.
  (let* ((domain (make-local-domain)) (model (make-pair-memory domain 512))
         (source (make-bump-allocator model 0 128
                   :requests (make-quantized-requests 8 16 16)))
         (destination (make-bump-allocator model 256 384
                        :requests (make-quantized-requests 8 16 16)))
         (object (allocate-pair source nil -7)) (family (make-cheney source destination))
         (roots (make-vector-roots domain (vector object))))
    (dotimes (cycle 3)
      (run-protected family roots)
      (check (= (reference-field model (aref (root-values roots) 0) 1) -7))))
  ;; A separately authored language can prove its own supported composition.
  (let* ((domain (make-local-domain)) (model (make-headered-memory domain 1024))
         (source (make-bounded-bump-allocator model 0 256 16
                   :requests (make-instance 'sixteen-byte-requests :maximum 16)))
         (destination (make-bounded-bump-allocator model 512 768 16
                        :requests (make-instance 'sixteen-byte-requests :maximum 16)))
         (object (allocate-node source #())) (family (make-cheney source destination))
         (roots (make-vector-roots domain (vector object))))
    (dotimes (cycle 3)
      (run-protected family roots)
      (check (= (reference-address model (aref (root-values roots) 0))
                (if (evenp cycle) 512 0))))))

(defun cheney-request-routes ()
  (dolist (limits '((64 24) (24 64)))
    (let* ((domain (make-local-domain)) (model (make-headered-memory domain 1024))
           (a (make-bounded-bump-allocator model 0 256 (first limits)))
           (b (make-bounded-bump-allocator model 512 768 (second limits)))
           (object (allocate-node a #())))
      ;; Either direction may become the copying route after semispace swap.
      (rejects (make-cheney a b))
      (check (null (domain-owner domain)))
      (check (zerop (memory-copy-count model)))
      (check (= (object-span model object) 16))
      (check (= (allocated-count a) 1))
      (check (null (slot-value a 'clamsara::first-user)))
      (check (null (slot-value b 'clamsara::first-user)))))
  ;; Source extent clips the actual span language; equal global maxima are
  ;; unnecessary when both physical regions can contain only16-byte objects.
  (let* ((domain (make-local-domain)) (model (make-headered-memory domain 256))
         (a (make-bounded-bump-allocator model 0 16 64
              :requests (make-quantized-requests 8 16 64)))
         (b (make-bounded-bump-allocator model 128 144 32
              :requests (make-quantized-requests 8 16 32)))
         (object (allocate-node a #())) (family (make-cheney a b))
         (roots (make-vector-roots domain (vector object))))
    (dotimes (cycle 3)
      (run-protected family roots)
      (check (= (object-span model (aref (root-values roots) 0)) 16)))))

(defun allocator-role-admission ()
  (let* ((domain (make-local-domain)) (model (make-headered-memory domain 1024))
         (language (make-quantized-requests 8 8 256))
         (a (make-instance 'bump-allocator :model model :base 0 :limit 256 :cursor 0 :requests language))
         (b (make-instance 'bump-allocator :model model :base 512 :limit 768 :cursor 512 :requests language)))
    (rejects (make-cheney a b))
    (check (null (slot-value a 'clamsara::first-user)))
    (admit-allocator a)
    (rejects (make-cheney a b))
    (check (null (slot-value a 'clamsara::first-user)))
    (admit-allocator b)
    (check (typep (make-cheney a b) 'cheney)))
  (let* ((domain (make-local-domain)) (model (make-headered-memory domain 1024))
         (a (make-bump-allocator model 0 256))
         (invalid (make-instance 'bump-allocator :model model :base 2048 :limit 2304 :cursor 2048
                                 :requests (allocator-requests a))))
    (rejects (make-cheney a invalid))
    (check (null (slot-value a 'clamsara::first-user)))
    (check (null (domain-owner domain)))
    (check (zerop (memory-copy-count model))))
  (let* ((domain (make-local-domain)) (model (make-headered-memory domain 256))
         (pool (make-instance 'pool-allocator :model model :base 0 :limit 64 :stride 32
                              :capacity 2 :free-head 0 :requests (make-quantized-requests 8 8 32)))
         (marks (make-bit-marks pool)))
    (rejects (make-mark-sweep pool :marks marks))
    (check (null (slot-value pool 'clamsara::first-user)))
    (check (null (slot-value marks 'clamsara::domain)))
    ;; The refused raw instance published no claim; the stock factory can use
    ;; that physical extent and format the real free chain normally.
    (check (typep (make-mark-sweep (make-pool-allocator model 0 64 32)) 'mark-sweep))))

(defun generation-request-routes ()
  (dolist (full '(nil t))
    (dolist (bad-role '(:survivor :spare :mature))
      (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain 4096))
             (eden (make-bounded-bump-allocator model 0 256 64))
             (a (make-bounded-bump-allocator model 256 512 64
                  :requests (make-quantized-requests 8 (if (eq bad-role :survivor) 32 8) 64)))
             (b (make-bounded-bump-allocator model 512 768 64
                  :requests (make-quantized-requests 8 (if (eq bad-role :spare) 32 8) 64)))
             (mature (make-pool-allocator model 1024 2048 64
                       :requests (make-quantized-requests 8 (if (eq bad-role :mature) 32 8) 64)))
             (object (allocate-node eden #(nil))) (cards (make-object-cards mature)))
        (bind-object-cards model cards)
        (rejects (if full (make-full-copying-generation eden a b mature cards)
                     (make-copying-generation eden a b mature cards)))
        (check (= (object-span model object) 24))
        (check (zerop (memory-copy-count model)))
        (check (null (domain-owner domain)))
        (check (null (slot-value cards 'clamsara::collector)))
        (dolist (allocator (list eden a b mature))
          (check (null (slot-value allocator 'clamsara::first-user))))))))

(defclass request-count-buffer (bounded-bump-allocator) ())
(defmethod allocation-capacity ((allocator request-count-buffer))
  (floor (- (allocator-limit allocator) (allocator-base allocator))
         (request-minimum (allocator-requests allocator))))

(defun generation-rotating-work-bound (full)
  (let* ((domain (make-local-domain)) (model (make-remembered-headered-memory domain 4096))
         (eden (make-bounded-bump-allocator model 0 256 64 :class 'request-count-buffer
                  :requests (make-quantized-requests 8 32 64)))
         (a (make-bounded-bump-allocator model 256 512 64 :class 'request-count-buffer
               :requests (make-quantized-requests 8 32 64)))
         (b (make-bounded-bump-allocator model 512 768 64 :class 'request-count-buffer
               :requests (make-quantized-requests 8 16 64)))
         (mature (make-pool-allocator model 1024 3072 64))
         (cards (make-object-cards mature)))
    (bind-object-cards model cards)
    (let* ((family (if full (make-full-copying-generation eden a b mature cards)
                       (make-copying-generation eden a b mature cards)))
           (roots (make-vector-roots domain #())))
      (check (= (pending-capacity (generation-pending family)) 32))
      ;; Empty first minor makes the larger-count physical B the current S.
      (run-protected family roots)
      (check (eq (generation-survivor family) b))
      (let ((values (make-array (if full 40 16))) (index 0))
        (dotimes (n 16)
          (setf (aref values index) (allocate-node b #())) (incf index))
        (when full
          (dotimes (n 8)
            (setf (aref values index) (allocate-node eden #(nil) (vector (- -1 n)))) (incf index))
          (dotimes (n 32)
            (let ((object (allocate-node mature #())))
              (when (< n 16) (setf (aref values index) object) (incf index)))))
        (let ((live (make-vector-roots domain values)) (copies (memory-copy-count model)))
          (if full (run-major-protected family live) (run-protected family live))
          (check (= (- (memory-copy-count model) copies) (if full 24 16)))
          (check (= (allocated-count mature) (if full 32 16)))
          (check (= (allocated-count (generation-survivor family)) (if full 8 0)))
          (check (null (domain-owner domain)))
          (check (eq (collector-phase family) :complete))
          (check (= (length (remove-duplicates (root-values live))) (length values)))
          (when full
            (dotimes (n 8)
              (check (= (payload-word model (aref (root-values live) (+ 16 n)) 0) (- -1 n))))))))))

(defun run-requests ()
  (let ((*checks* 0))
    (request-inclusion-oracle)
    (request-provider-boundaries)
    (cheney-request-routes)
    (allocator-role-admission)
    (generation-request-routes)
    (generation-rotating-work-bound nil)
    (generation-rotating-work-bound t)
    (format t "~&Clamsara request languages: ~D checks passed.~%" *checks*)
    t))
