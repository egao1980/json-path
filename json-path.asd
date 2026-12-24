(defsystem "json-path"
  :version "0.1.0"
  :description "RFC 9535 JSONPath queries over the json-protocol value mapping"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "json-protocol" "0.13.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "path"))
  :in-order-to ((test-op (test-op "json-path/tests"))))

(defsystem "json-path/tests"
  :depends-on ("json-path"
               (:version "json-protocol" "0.13.0")
               (:version "json-backend-jzon" "0.11.1")
               (:version "rove" "0.15.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:static-file "cts/cts.json")
               (:file "cts-test")
               (:file "api-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
