(defsystem "json-path"
  :version "0.1.0"
  :description "RFC 9535 JSONPath queries over the json-protocol value mapping"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "json-protocol" "0.13.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "path")))
