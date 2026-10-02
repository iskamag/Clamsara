;;;; Run from an isolated checkout without the user's Quicklisp startup.
;;;; sbcl --no-sysinit --no-userinit --script tools/test-worktree.lisp SYSTEM...
(require :asdf)
(let* ((root (uiop:pathname-directory-pathname
              (uiop:pathname-parent-directory-pathname *load-truename*)))
       (dependencies (uiop:getenv "CLAMSARA_TEST_DEPENDENCIES"))
       (registry `(:source-registry (:directory ,root)
                    ,@(when dependencies
                        (loop for path in (uiop:split-string dependencies
                                                            :separator '(#\:))
                              unless (zerop (length path)) collect `(:tree ,path)))
                    :inherit-configuration)))
  ;; The construction contract launches another --script process. It must
  ;; resolve this checkout too, rather than the native local-project index.
  (setf (uiop:getenv "CL_SOURCE_REGISTRY")
        (with-standard-io-syntax (prin1-to-string registry)))
  (asdf:initialize-source-registry registry)
  (asdf:initialize-output-translations
   `(:output-translations
     (t (,(merge-pathnames ".asdf-cache/" root) :implementation))
     :ignore-inherited-configuration))
  (let ((systems (or (uiop:command-line-arguments) '("clamsara"))))
    (dolist (system systems)
      (format t "~&TEST-SYSTEM ~A FROM ~A~%" system root)
      (asdf:test-system system))))
