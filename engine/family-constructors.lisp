(in-package #:clamsara)

;;; High-level construction through declared collector families. Low-level
;;; MAKE-* constructors stay protocol-level and accept whatever the caller
;;; can actually provide; these wrappers pass named roles to construct-family.

(defun family-role-components (&rest role-values)
  (let ((components (make-family-components)))
    (loop for (role value) on role-values by #'cddr
          when value do (setf (component components role) value))
    components))

(defun call-with-family (name components host)
  (when host
    (setf (component components :host) host))
  (construct-family name components))

(defun make-family-host-capabilities (&rest capabilities)
  "Explicit host capabilities for family admission."
  (apply #'make-host-capabilities capabilities))

(defun make-family-cheney (source destination &key class host)
  (call-with-family
   'cheney-family
   (family-role-components :source source :destination destination :class class)
   host))

(defun make-family-mark-sweep (allocator &key marks pending host)
  (call-with-family
   'mark-sweep-family
   (family-role-components :allocator allocator :marks marks :pending pending)
   host))

(defun make-family-copying-generation (eden survivor spare mature cards
                                       &key pending host)
  (call-with-family
   'copying-generation-family
   (family-role-components :eden eden :survivor survivor :spare spare
                           :mature mature :cards cards :pending pending)
   host))

(defun make-family-full-copying-generation (eden survivor spare mature cards
                                            &key pending marking-work mature-marks host)
  (call-with-family
   'copying-generation-family
   (family-role-components :eden eden :survivor survivor :spare spare
                           :mature mature :cards cards :pending pending
                           :marking-work marking-work :mature-marks mature-marks)
   host))

(defun make-family-sticky-mark-sweep (allocator cards
                                      &key marks pending host)
  (call-with-family
   'sticky-mark-sweep-family
   (family-role-components :allocator allocator :cards cards
                           :marks marks :pending pending)
   host))

(defun make-family-genimmix (nursery mature barrier
                             &key work mature-marks nursery-marks (defragment t) host)
  (call-with-family
   'genimmix-family
   (family-role-components :nursery nursery :mature mature :barrier barrier
                           :work work :mature-marks mature-marks
                           :nursery-marks nursery-marks :defragment defragment)
   host))
