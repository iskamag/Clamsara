(in-package #:clamsara)

;;; Shared sparse sets of bounded nonnegative indices. One summary bit names
;;; each nonempty child word. 64-bit targets keep (unsigned-byte 32) words
;;; strictly inside fixnum range with exact specialized array storage.
(defconstant +index-word-bits+ 32)
(defconstant +index-word-shift+ 5)
(defconstant +index-word-mask+ 31)
(defclass index-set-level ()
  ((words :type (simple-array (unsigned-byte 32) (*)) :initarg :words)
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
                              :words (make-array (max 1 (ash (+ capacity +index-word-mask+)
                                                             (- +index-word-shift+)))
                                                 :element-type '(unsigned-byte 32)
                                                 :initial-element 0)))
         (root leaf))
    (loop while (> (length (slot-value root 'words)) 1)
          do (let* ((n (length (slot-value root 'words)))
                    (parent (make-instance 'index-set-level :child root
                                           :words (make-array (ash (+ n +index-word-mask+)
                                                                   (- +index-word-shift+))
                                                              :element-type '(unsigned-byte 32)
                                                              :initial-element 0))))
               (setf (slot-value root 'parent) parent root parent)))
    (make-instance 'index-set :capacity capacity :leaf leaf :root root)))

(defun store-index-word (level words word-index old new)
  "Publish one word; parents track only empty/nonempty transitions."
  (declare (type index-set-level level)
           (type (simple-array (unsigned-byte 32) (*)) words)
           (type fixnum word-index)
           (type (unsigned-byte 32) old new))
  (unless (= old new)
    (setf (aref words word-index) new)
    (when (not (eq (zerop old) (zerop new)))
      (let ((parent (slot-value level 'parent)))
        (when parent (index-level-write parent word-index (if (zerop new) 0 1)))))))

(defun index-level-write (level index value)
  (declare (type index-set-level level) (type fixnum index) (type bit value))
  (let* ((word-index (ash index (- +index-word-shift+)))
         (bit-index (logand index +index-word-mask+))
         (words (slot-value level 'words))
         (old (aref words word-index))
         (mask (the (unsigned-byte 32) (ash 1 bit-index))))
    (declare (type (simple-array (unsigned-byte 32) (*)) words)
             (type fixnum word-index bit-index)
             (type (unsigned-byte 32) old mask))
    (store-index-word level words word-index old
                      (if (= value 1) (logior old mask) (logandc2 old mask)))))

(defun index-present-p (set index)
  (declare (type fixnum index))
  (let ((words (slot-value (slot-value set 'leaf) 'words)))
    (declare (type (simple-array (unsigned-byte 32) (*)) words))
    (logbitp (logand index +index-word-mask+)
             (aref words (ash index (- +index-word-shift+))))))
(defun index-set-empty-p (set)
  (let ((words (slot-value (slot-value set 'root) 'words)))
    (declare (type (simple-array (unsigned-byte 32) (*)) words))
    (zerop (aref words 0))))
(defun write-index (set index value) (index-level-write (slot-value set 'leaf) index value))

(defun first-index-word (set)
  "Return a nonempty leaf, its backing, word index and word; NIL if empty."
  (let ((level (slot-value set 'root)) (word-index 0))
    (declare (type index-set-level level) (type fixnum word-index))
    (loop
      (let* ((words (slot-value level 'words)) (word (aref words word-index)))
        (declare (type (simple-array (unsigned-byte 32) (*)) words)
                 (type (unsigned-byte 32) word))
        (when (zerop word) (return (values nil nil 0 0)))
        (let ((child (slot-value level 'child)))
          (unless child (return (values level words word-index word)))
          (setf level child
                word-index (+ (ash word-index +index-word-shift+)
                              (1- (integer-length (logand word (- word)))))))))))

(defun pop-first-index (set)
  (multiple-value-bind (leaf words word-index word) (first-index-word set)
    (declare (type fixnum word-index) (type (unsigned-byte 32) word))
    (if leaf
        (let ((index (+ (ash word-index +index-word-shift+)
                        (1- (integer-length (logand word (- word)))))))
          (declare (type fixnum index))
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
