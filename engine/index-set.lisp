(in-package #:clamsara)

;;; Shared sparse sets of bounded nonnegative indices. One summary bit names
;;; each nonempty child word. All words fit fixnums, including update masks.
(defconstant +index-word-bits+ (min 32 (integer-length most-positive-fixnum)))
(defclass index-set-level ()
  ((words :initarg :words) (parent :initform nil) (child :initarg :child)))
(defclass index-set ()
  ((capacity :initarg :capacity) (leaf :initarg :leaf) (root :initarg :root)))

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

(defun index-level-write (level index value)
  (multiple-value-bind (word-index bit-index) (floor index +index-word-bits+)
    (let* ((words (slot-value level 'words)) (old (aref words word-index))
           (mask (ash 1 bit-index))
           (new (if (= value 1) (logior old mask) (logand old (lognot mask)))))
      (setf (aref words word-index) new)
      (when (and (slot-value level 'parent) (not (eq (zerop old) (zerop new))))
        (index-level-write (slot-value level 'parent) word-index (if (zerop new) 0 1))))))

(defun index-present-p (set index)
  (multiple-value-bind (word bit) (floor index +index-word-bits+)
    (logbitp bit (aref (slot-value (slot-value set 'leaf) 'words) word))))
(defun index-set-empty-p (set)
  (zerop (aref (slot-value (slot-value set 'root) 'words) 0)))
(defun write-index (set index value) (index-level-write (slot-value set 'leaf) index value))

(defun pop-first-index (set)
  (let ((level (slot-value set 'root)) (word-index 0))
    (when (index-set-empty-p set) (return-from pop-first-index (values nil nil)))
    (loop
      (let* ((word (aref (slot-value level 'words) word-index))
             (bit (1- (integer-length (logand word (- word)))))
             (index (+ (* word-index +index-word-bits+) bit)))
        (if (slot-value level 'child)
            (setf level (slot-value level 'child) word-index index)
            (progn (write-index set index 0) (return (values index t))))))))

(defun clear-index-set (set)
  (loop (unless (nth-value 1 (pop-first-index set)) (return))))
