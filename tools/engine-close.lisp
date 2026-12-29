;;; Requires the real Snowgrave system and its dependencies in ASDF's registry.
;;; Includes every engine/model definition. Only package declarations are read
;;; as reader setup; no admission helpers or runtime source are excluded.
(require :asdf)
(asdf:load-system :clamsara/word-memory)
(asdf:load-system :snowgrave)
(defpackage #:clamsara.close-driver (:use #:cl))
(in-package #:clamsara.close-driver)

(defun source-files (component)
  (if (typep component 'asdf:cl-source-file)
      (list (asdf:component-pathname component))
      (when (typep component 'asdf:parent-component)
        (mapcan #'source-files (asdf:component-children component)))))
(defun read-forms (files)
  (let ((*package* *package*) (*read-eval* nil) (forms nil))
    (dolist (file files)
      (with-open-file (input file)
        (loop for form = (read input nil input) until (eq form input) do
          (case (first form)
            (defpackage (unless (find-package (second form)) (eval form)))
            (in-package (setf *package* (find-package (second form))))
            (otherwise (push form forms))))))
    (nreverse forms)))

(let* ((files (append (list (asdf:system-relative-pathname :clamsara "memory/package.lisp")
                            (asdf:system-relative-pathname :clamsara "memory/protocol.lisp"))
                      (source-files (asdf:find-system :clamsara/strata-protocol))
                      (source-files (asdf:find-system :clamsara/strata))
                      (source-files (asdf:find-system :clamsara))
                      (source-files (asdf:find-system :clamsara/word-memory))))
       (driver (read-forms (list (asdf:system-relative-pathname :clamsara "test/stream-roots.lisp")
                                 (asdf:system-relative-pathname :clamsara "test/closed-entry.lisp"))))
       (forms (append (read-forms files) driver))
       (entry (find-symbol "ENTRY" "CLAMSARA.CLOSED-TEST")))
  ;; Install only the test driver; engine/model native definitions are loaded.
  (mapc #'eval driver)
  (let* ((expected (funcall entry))
         (unit (snowgrave:close-source-unit
                (list :forms forms) :unit-name :clamsara-current
                :entries (list entry)
                :universe '(null)
                :external-operations '(clamsara.memory-protocol:cas-u64-vector
                                       clamsara.memory-protocol:memory-fence-primitive)
                :external-domains (list (list entry nil))))
         (closed (snowgrave:unit-function unit entry))
         (metadata (snowgrave:unit-metadata unit))
         (key (getf (first (getf metadata :entries)) :code-key)))
    (assert (= expected (funcall closed)))
    ;; Poison all original engine/model generic bindings before replaying,
    ;; restoring every host definition via UNWIND-PROTECT so the image stays clean.
    (let* ((generics (remove-duplicates
                      (loop for form in forms
                            when (eq (first form) 'defgeneric) collect (second form))
                      :test #'equal))
           (originals (mapcar (lambda (name) (cons name (fdefinition name))) generics)))
      (unwind-protect
           (progn
             (dolist (name generics)
               (let ((gf-name name))
                 (setf (fdefinition gf-name)
                       (lambda (&rest args)
                         (declare (ignore args))
                         (error "Original generic ~S reached" gf-name)))))
             (assert (= expected (funcall closed))))
        (dolist (pair originals)
          (setf (fdefinition (car pair)) (cdr pair)))))
    (with-open-file (out "/tmp/clamsara-current-closed.lisp" :direction :output :if-exists :supersede)
      (snowgrave:write-unit-source unit out))
    (with-open-file (out "/tmp/clamsara-current-replay.lisp" :direction :output :if-exists :supersede)
      (let ((*print-readably* t))
        (write `(load ,(namestring (asdf:system-relative-pathname :clamsara "memory/package.lisp"))) :stream out) (terpri out)
        (write `(load ,(namestring (asdf:system-relative-pathname :clamsara "memory/host-atomics.lisp"))) :stream out) (terpri out)
        (write '(load "/tmp/clamsara-current-closed.lisp") :stream out) (terpri out)
        (write `(assert (= ,expected (funcall (find-symbol ,(second key) ,(first key))))) :stream out)
        (terpri out)
        (write '(format t "Fresh closed engine replay passed.~%") :stream out)))
    (format t "~&Complete engine cohort: ~D definitions; native/closed/poisoned result ~D.~%"
            (length forms) expected)))
