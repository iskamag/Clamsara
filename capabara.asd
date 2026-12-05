(asdf:defsystem #:capabara
  :description "Small shared capability and protocol vocabulary for runtime libraries"
  :version "20.0.0"
  :license "MIT"
  :components ((:file "capabara/package")
               (:file "capabara/protocol")))

(asdf:defsystem #:capabara/tests
  :description "Capabara protocol vocabulary controls"
  :depends-on (#:capabara)
  :components ((:file "capabara/tests"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:capabara.tests '#:run)))
