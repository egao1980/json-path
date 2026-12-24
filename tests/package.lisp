(defpackage #:json-path/tests
  (:use #:cl #:rove)
  (:import-from #:json-path
                #:json-path-error
                #:json-path-error-message
                #:json-path-syntax-error
                #:json-path-syntax-error-query
                #:json-path-syntax-error-position
                #:json-path-p
                #:json-path-query
                #:compile-path
                #:query
                #:query-paths
                #:query-nodes))

(in-package #:json-path/tests)

(defun json= (a b)
  "JSON equality over the json-protocol mapping: numbers by =, strings by
STRING=, arrays element-wise, objects by member set (order ignored)."
  (let ((ka (json-protocol:json-kind a))
        (kb (json-protocol:json-kind b)))
    (and ka
         (eq ka kb)
         (ecase ka
           ((:null :true :false) t)
           (:number (= a b))
           (:string (string= a b))
           (:array (let ((la (coerce a 'list))
                         (lb (coerce b 'list)))
                     (and (= (length la) (length lb))
                          (every #'json= la lb))))
           (:object (let ((ma (json-protocol:json-members a :sort-keys t))
                          (mb (json-protocol:json-members b :sort-keys t)))
                      (and (= (length ma) (length mb))
                           (every (lambda (x y)
                                    (and (string= (car x) (car y))
                                         (json= (cdr x) (cdr y))))
                                  ma mb))))))))

(defun json-list= (as bs)
  "Two lists of JSON values, same length, JSON= pairwise in order."
  (and (= (length as) (length bs))
       (every #'json= as bs)))
