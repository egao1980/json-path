(defpackage #:json-path
  (:use #:cl)
  (:nicknames #:stack-json-path)
  (:documentation
   "RFC 9535 JSONPath over the json-protocol value mapping: a query reads any
value JSON-PROTOCOL:JSON-KIND classifies (hash-tables and alists as objects,
vectors and lists as arrays, :NULL, T, NIL). Results are nodelists: values,
or their normalized paths.")
  (:export #:json-path-error
           #:json-path-error-message
           #:json-path-syntax-error
           #:json-path-syntax-error-query
           #:json-path-syntax-error-position
           #:json-path
           #:json-path-p
           #:json-path-query
           #:compile-path
           #:query
           #:query-paths
           #:query-nodes))

(in-package #:json-path)
