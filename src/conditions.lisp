(in-package #:json-path)

;;; Conditions (docs/BRIEF.md, "Conditions"). No restarts: a bad query has
;;; no sensible local recovery.

(define-condition json-path-error (error)
  ((message :initarg :message :initform "JSONPath error" :reader json-path-error-message))
  (:report (lambda (condition stream)
             (write-string (json-path-error-message condition) stream)))
  (:documentation "Root of the json-path conditions. MESSAGE is a string."))

(define-condition json-path-syntax-error (json-path-error)
  ((query :initarg :query :initform nil :reader json-path-syntax-error-query)
   (position :initarg :position :initform nil :reader json-path-syntax-error-position))
  (:report (lambda (condition stream)
             (format stream "~A in JSONPath query ~S~@[ at position ~D~]"
                     (json-path-error-message condition)
                     (json-path-syntax-error-query condition)
                     (json-path-syntax-error-position condition))))
  (:documentation "A query that is not well-formed or not valid (RFC 9535 §2.1,
well-typedness §2.4.3). QUERY is the query string, POSITION the 0-based index
of the error or NIL."))
