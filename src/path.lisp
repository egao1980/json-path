(in-package #:json-path)

(defstruct (json-path (:constructor %make-json-path (query segments))
                      (:copier nil)
                      (:predicate json-path-p))
  "A compiled RFC 9535 query. JSON-PATH-QUERY is the source string."
  (query "" :type string :read-only t)
  (segments '() :type list :read-only t))

(defmethod print-object ((path json-path) stream)
  (print-unreadable-object (path stream :type t)
    (prin1 (json-path-query path) stream)))

(defun compile-path (string)
  "Parse the JSONPath query STRING into a JSON-PATH. Signals
JSON-PATH-SYNTAX-ERROR when it is not well-formed or not valid."
  (check-type string string)
  (%make-json-path string (parse-query string)))

(defun nodelist (path value)
  (let ((path (etypecase path
                (json-path path)
                (string (compile-path path))))
        (*scanners* nil))
    (run-segments (json-path-segments path) (list (make-node value '())) value)))

(defun query (path value)
  "The values of the nodelist PATH selects in VALUE, a fresh list."
  (mapcar #'node-value (nodelist path value)))

(defun query-paths (path value)
  "The normalized paths of the nodelist PATH selects in VALUE."
  (mapcar (lambda (node) (render-path (node-steps node))) (nodelist path value)))

(defun query-nodes (path value)
  "The nodelist PATH selects in VALUE as (normalized-path . value) conses."
  (mapcar (lambda (node) (cons (render-path (node-steps node)) (node-value node)))
          (nodelist path value)))

;;; RFC 9535 parser and evaluator: see docs/BRIEF.md.
