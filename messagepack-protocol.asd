(defsystem "messagepack-protocol"
  :version "0.2.2"
  :description "CLOS MessagePack encode/decode for cl-stack; same Lisp mapping as json-protocol; implements serdes-protocol :messagepack / :msgpack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "binary-protocol" "0.3.0") (:version "encoding-protocol" "0.26.1") "serdes-protocol")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "codec")
               (:file "protocol")
               (:file "serdes"))
  :in-order-to ((test-op (test-op "messagepack-protocol/tests"))))

(defsystem "messagepack-protocol/tests"
  :depends-on ("messagepack-protocol" "serdes-protocol"
               (:version "encoding-protocol" "0.12.0")
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") (:version "binary-protocol" "0.3.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "codec-test")
               (:file "hardening-test")
               (:file "serdes-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
