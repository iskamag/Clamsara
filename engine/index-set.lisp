(in-package #:clamsara)

;;; Shared sparse sets of bounded nonnegative indices. One summary bit names
;;; each nonempty child word. All words fit fixnums, including update masks.
(defconstant +index-word-bits+ (min 32 (integer-length most-positive-fixnum)))
;; The word width follows the host fixnum range; its upgraded array element
;; type is implementation-dependent, but the backing is always rank-one/simple.
(defclass index-set-level ()
  ((words :type (simple-array * (*)) :initarg :words)
   (parent :type (or null index-set-level) :initform nil)
   (child :type (or null index-set-level) :initarg :child)))
(defclass index-set ()
  ((capacity :type (and fixnum (integer 0 *)) :initarg :capacity)
   (leaf :type index-set-level :initarg :leaf)
   (root :type index-set-level :initarg :root)))

(defun make-index-set (capacity)
  (unless (and (typep capacity 'fixnum) (<= 0 capacity))
    (error "Invalid index set capacity"))
  (let* ((leaf (make-instance 'index-set-level :child nil
                              :words (make-array (max 1 (ceiling capacity +index-word-bits+))
                                                 :element-type `(unsigned-byte ,+index-word-bits+)
                                                 :initial-element 0)))
         (root leaf))
    (loop while (> (length (slot-value root 'words)) 1)
          do (let ((parent (make-instance 'index-set-level :child root
                                         :words (make-array (ceiling (length (slot-value root 'words))
                                                                    +index-word-bits+)
                                                            :element-type `(unsigned-byte ,+index-word-bits+)
                                                            :initial-element 0))))
               (setf (slot-value root 'parent) parent root parent)))
    (make-instance 'index-set :capacity capacity :leaf leaf :root root)))

(defun store-index-word (level words word-index old new)
  "Publish one word; parents track only empty/nonempty transitions."
  (declare (type index-set-level level) (type (simple-array * (*)) words) (type fixnum word-index old new))
  (unless (= old new)
    (setf (aref words word-index) new)
    (when (not (eq (zerop old) (zerop new)))
      (let ((parent (slot-value level 'parent)))
        (when parent (index-level-write parent word-index (if (zerop new) 0 1)))))))

(defun index-level-write (level index value)
  (declare (type index-set-level level) (type fixnum index) (type bit value))
  (multiple-value-bind (word-index bit-index) (floor index +index-word-bits+)
    (let* ((words (slot-value level 'words)) (old (aref words word-index))
           (mask (ash 1 bit-index)))
      (declare (type (simple-array * (*)) words) (type fixnum old mask))
      (store-index-word level words word-index old
                        (if (= value 1) (logior old mask) (logand old (lognot mask)))))))

(defun index-present-p (set index)
  (declare (type fixnum index))
  (multiple-value-bind (word bit) (floor index +index-word-bits+)
    (let ((words (slot-value (slot-value set 'leaf) 'words)))
      (declare (type (simple-array * (*)) words))
      (logbitp bit (the fixnum (aref words word))))))
(defun index-set-empty-p (set)
  (let ((words (slot-value (slot-value set 'root) 'words)))
    (declare (type (simple-array * (*)) words))
    (zerop (the fixnum (aref words 0)))))
(defun write-index (set index value) (index-level-write (slot-value set 'leaf) index value))

(defun first-index-word (set)
  "Return a nonempty leaf, its backing, word index and word; NIL if empty."
  (let ((level (slot-value set 'root)) (word-index 0))
    (declare (type index-set-level level) (type fixnum word-index))
    (loop
      (let* ((words (slot-value level 'words)) (word (aref words word-index)))
        (declare (type (simple-array * (*)) words) (type fixnum word))
        (when (zerop word) (return (values nil nil 0 0)))
        (let ((child (slot-value level 'child)))
          (unless child (return (values level words word-index word)))
          (setf level child
                word-index (+ (* word-index +index-word-bits+)
                              (1- (integer-length (logand word (- word)))))))))))

(defun pop-first-index (set)
  (multiple-value-bind (leaf words word-index word) (first-index-word set)
    (declare (type fixnum word-index word))
    (if leaf
        (let ((index (+ (* word-index +index-word-bits+)
                        (1- (integer-length (logand word (- word)))))))
          ;; The selected word is already known: remove its low bit without
          ;; re-indexing the leaf or re-reading it through WRITE-INDEX.
          (store-index-word leaf words word-index word (logand word (1- word)))
          (values index t))
        (values nil nil))))

(defun clear-index-set (set)
  ;; Keep sparse behavior, but retire a whole nonempty leaf word per walk.
  ;; No capacity-wide fill and no per-bit pop/summary update on dense words.
  (loop
    (multiple-value-bind (leaf words word-index word) (first-index-word set)
      (unless leaf (return))
      (store-index-word leaf words word-index word 0))))
