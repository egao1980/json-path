(in-package #:json-path/tests)

;;;; The API and mapping rules of docs/BRIEF.md beyond the compliance suite:
;;;; Lisp-side values (alists, lists, keyword keys, NIL, :NULL), the compiled
;;;; query object, the three result shapes and the conditions.

(defun table (&rest kvs)
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr do (setf (gethash k h) v))
    h))

(deftest compiled-and-string-queries-agree
  (let ((path (compile-path "$.a[1]"))
        (doc (table "a" (vector 10 20 30))))
    (ok (json-path-p path))
    (ok (not (json-path-p "$.a[1]")))
    (ok (string= "$.a[1]" (json-path-query path)))
    (ok (equal '(20) (query path doc)))
    (ok (equal '(20) (query "$.a[1]" doc)))
    (ok (equal '("$['a'][1]") (query-paths path doc)))
    (ok (equal '(("$['a'][1]" . 20)) (query-nodes path doc)))))

(deftest empty-nodelist-is-nil
  (ok (null (query "$.missing" (table "a" 1))))
  (ok (null (query-paths "$.missing" (table "a" 1))))
  (ok (null (query-nodes "$.missing" (table "a" 1)))))

(deftest results-are-the-document-objects
  (let* ((inner (vector 1 2))
         (doc (table "a" inner)))
    (ok (eq inner (first (query "$.a" doc))))
    (ok (eq doc (first (query "$" doc))))))

(deftest alists-are-objects-in-their-order
  (let ((doc '(("b" . 1) ("a" . 2) ("c" . 3))))
    (ok (equal '(1 2 3) (query "$.*" doc)))
    (ok (equal '("$['b']" "$['a']" "$['c']") (query-paths "$.*" doc)))
    (ok (equal '(2) (query "$.a" doc)))))

(deftest hash-tables-iterate-by-code-point
  (let ((doc (table "b" 1 "a" 2 "c" 3)))
    (ok (equal '(2 1 3) (query "$.*" doc)))
    (ok (equal '("$['a']" "$['b']" "$['c']") (query-paths "$.*" doc)))))

(deftest keyword-keys-are-member-names
  (let ((doc '((:foo-bar . 1) (:baz . 2))))
    (ok (equal '(1) (query "$['foo-bar']" doc)))
    (ok (equal '("$['baz']") (query-paths "$.baz" doc)))))

(deftest lists-and-vectors-are-arrays
  (ok (equal '(20) (query "$[1]" '(10 20 30))))
  (ok (equal '(30) (query "$[-1]" (vector 10 20 30))))
  (ok (equal '("$[2]") (query-paths "$[-1]" '(10 20 30))))
  (ok (equal '(10 30) (query "$[::2]" '(10 20 30)))))

(deftest nil-is-false-and-null-is-null
  ;; NIL is false, never an empty array or object.
  (ok (null (query "$[0]" nil)))
  (ok (null (query "$.*" nil)))
  (ok (equal '(nil) (query "$[?@ == false]" (vector nil 1 :null t))))
  (ok (equal '(:null) (query "$[?@ == null]" (vector nil 1 :null t))))
  (ok (equal '(t) (query "$[?@ == true]" (vector nil 1 :null t))))
  (ok (equal '("$[1]") (query-paths "$[?@ == null]" (list nil :null)))))

(deftest numbers-compare-by-value
  (ok (equal '(1.0d0) (query "$[?@ == 1]" (vector 1.0d0 2))))
  (ok (equal '(1/2) (query "$[?@ < 1]" (vector 1/2 2))))
  (ok (equal '(2) (query "$[?@ > 1.5]" (list 1 2)))))

(deftest functions-in-filters
  (let ((doc (vector (table "s" "abc") (table "s" "x") (table "s" (vector 1 2 3)))))
    (ok (= 2 (length (query "$[?length(@.s) == 3]" doc))))
    (ok (equal '("$[0]") (query-paths "$[?match(@.s, 'a.c')]" doc)))
    (ok (equal '("$[0]") (query-paths "$[?search(@.s, 'b')]" doc)))
    (ok (equal '("$[2]") (query-paths "$[?count(@.s[*]) == 3]" doc)))
    (ok (equal '("$[1]") (query-paths "$[?value(@.s) == 'x']" doc)))))

(deftest normalized-paths-escape-names
  (ok (equal '("$['a\\'b']") (query-paths "$.*" '(("a'b" . 1)))))
  (ok (equal '("$['a\\\\b']") (query-paths "$.*" '(("a\\b" . 1)))))
  (ok (equal (list (format nil "$['\\n\\u001f']"))
             (query-paths "$.*" (list (cons (coerce (list #\Newline (code-char 31)) 'string)
                                            1))))))

(deftest syntax-errors-carry-query-and-position
  (ok (subtypep 'json-path-syntax-error 'json-path-error))
  (ok (subtypep 'json-path-error 'error))
  (ok (signals (compile-path "$[") 'json-path-syntax-error))
  (ok (signals (query "$.a[" (table "a" 1)) 'json-path-syntax-error))
  ;; Not well-typed: length() yields a value, not a logical result.
  (ok (signals (compile-path "$[?length(@)]") 'json-path-syntax-error))
  (handler-case (progn (compile-path "$.a[") (ok nil "no error"))
    (json-path-syntax-error (e)
      (ok (string= "$.a[" (json-path-syntax-error-query e)))
      (let ((position (json-path-syntax-error-position e)))
        (ok (or (null position) (<= 0 position 4))))
      (ok (stringp (json-path-error-message e)))
      (ok (plusp (length (princ-to-string e)))))))

(deftest path-must-be-a-string-or-compiled
  (ok (signals (query 42 (vector 1)) 'type-error))
  (ok (signals (query-paths :root (vector 1)) 'type-error)))
