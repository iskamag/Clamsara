;;;; Independent Word owner methods for pure formats and exact stage receipts.
(in-package #:clamsara.word-model)

(defmethod canonical-reference-encoding
    ((model bound-word-object-model) address)
  (require-bound-model model)
  (when (typep address '(integer 0 #.(ash most-positive-fixnum -4)))
    (loop for route across (routes model) do
      (when (and (<= (route-base route) address)
                 (< address (route-limit route))
                 (zerop (mod (- address (route-base route))
                             (route-granularity route))))
        (return-from canonical-reference-encoding
          (values (word-reference address) t)))))
  (values nil nil))

(defun %word-owned-stage-p (model stage)
  (and (owned-stage-code model stage)
       (member (staged-object-state stage) '(:active :installed))
       (typep (staged-object-generation stage) '(integer 1 #.most-positive-fixnum))))
(defmethod object-staging-receipt ((model bound-word-object-model) stage)
  (require-bound-model model)
  (if (%word-owned-stage-p model stage)
      (values (1+ (staged-object-index stage))
              (staged-object-generation stage) t)
      (values nil nil nil)))
(defmethod object-staging-from-receipt
    ((model bound-word-object-model) ordinal generation)
  (require-bound-model model)
  (let ((pool (stages model)))
    (when (and (typep ordinal '(integer 1 #.most-positive-fixnum)) (<= ordinal (length pool))
               (typep generation '(integer 1 #.most-positive-fixnum)))
      (let ((stage (aref pool (1- ordinal))))
        (when (and (%word-owned-stage-p model stage)
                   (= generation (staged-object-generation stage)))
          (return-from object-staging-from-receipt (values stage t))))))
  (values nil nil))
