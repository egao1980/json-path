(in-package #:json-path)

;;; Evaluator over the json-protocol value mapping (exported API only).
;;; A node is the document's own value plus its location: the reversed list
;;; of steps (member-name strings, non-negative indices) from the root, sharing
;;; its tail with the parent's.

(defstruct (node (:constructor make-node (value steps)) (:copier nil))
  value
  (steps '() :type list))

(defvar *nothing* (make-symbol "NOTHING")
  "RFC 9535 Nothing: the result of a ValueType expression without a value.")

(defvar *scanners* nil
  "Per-call EQUAL table (anchored . pattern) -> scanner or :INVALID.")

(defun map-children (function value)
  "Call FUNCTION with each child value of VALUE and its step, in order."
  (case (json-protocol:json-kind value)
    (:object
     (json-protocol:do-json-members (name child value)
       (funcall function child name)))
    (:array
     (if (listp value)
         (loop for child in value for i from 0 do (funcall function child i))
         (loop for i from 0 below (length value)
               do (funcall function (aref value i) i))))))

(defun array-vector (value)
  (if (listp value) (coerce value 'simple-vector) value))

(defun slice-indices (len start end step)
  "Indices selected by the slice START:END:STEP on LEN elements (§2.3.4.2.2)."
  (let ((step (or step 1)))
    (flet ((norm (i) (if (minusp i) (+ len i) i)))
      (cond ((zerop step) '())
            ((plusp step)
             (let ((lower (min (max (norm (or start 0)) 0) len))
                   (upper (min (max (norm (or end len)) 0) len)))
               (loop for i from lower below upper by step collect i)))
            (t
             (let ((upper (min (max (norm (or start (1- len))) -1) (1- len)))
                   (lower (min (max (norm (or end (- (1+ len)))) -1) (1- len))))
               (loop for i from upper above lower by (- step) collect i)))))))

(defun select (selector node root emit)
  "Apply SELECTOR to NODE, calling EMIT on each selected node in order."
  (let ((value (node-value node))
        (steps (node-steps node)))
    (flet ((child (v step) (funcall emit (make-node v (cons step steps)))))
      (ecase (first selector)
        (:name
         (when (eq (json-protocol:json-kind value) :object)
           (let ((wanted (second selector)))
             (json-protocol:do-json-members (name child value)
               (when (string= name wanted)
                 (child child name)
                 (return))))))
        (:wildcard (map-children #'child value))
        (:index
         (when (eq (json-protocol:json-kind value) :array)
           (let* ((vector (array-vector value))
                  (len (length vector))
                  (i (second selector))
                  (i (if (minusp i) (+ len i) i)))
             (when (< -1 i len)
               (child (aref vector i) i)))))
        (:slice
         (when (eq (json-protocol:json-kind value) :array)
           (let ((vector (array-vector value)))
             (destructuring-bind (start end step) (rest selector)
               (dolist (i (slice-indices (length vector) start end step))
                 (child (aref vector i) i))))))
        (:filter
         (let ((test (second selector)))
           (map-children (lambda (v step)
                           (when (truth test v root)
                             (child v step)))
                         value)))))))

(defun descend (node selectors root emit)
  "Descendant segment: NODE, then its children in order, depth first (§2.5.2.2)."
  (dolist (selector selectors)
    (select selector node root emit))
  (let ((steps (node-steps node)))
    (map-children (lambda (child step)
                    (descend (make-node child (cons step steps)) selectors root emit))
                  (node-value node))))

(defun run-segments (segments nodes root)
  "Apply SEGMENTS in turn to the nodelist NODES."
  (dolist (segment segments nodes)
    (let ((out '()))
      (flet ((emit (node) (push node out)))
        (destructuring-bind (kind &rest selectors) segment
          (dolist (node nodes)
            (ecase kind
              (:child (dolist (selector selectors)
                        (select selector node root #'emit)))
              (:descendant (descend node selectors root #'emit))))))
      (setf nodes (nreverse out)))))

(defun run-query (query current root)
  "The nodelist of a filter QUERY, from CURRENT (@) or ROOT ($)."
  (destructuring-bind (scope singular-p &rest segments) (rest query)
    (declare (ignore singular-p))
    (run-segments segments
                  (list (make-node (if (eq scope :root) root current) '()))
                  root)))

;;; Comparison (§2.3.5.2.2)

(defun json-equal (a b)
  (if (or (eq a *nothing*) (eq b *nothing*))
      (eq a b)
      (let ((kind (json-protocol:json-kind a)))
        (and kind
             (eq kind (json-protocol:json-kind b))
             (ecase kind
               ((:null :true :false) t)
               (:number (= a b))
               (:string (string= a b))
               (:array (and (= (length a) (length b))
                            (every #'json-equal a b)))
               (:object
                (let ((ma (json-protocol:json-members a))
                      (mb (json-protocol:json-members b)))
                  (and (= (length ma) (length mb))
                       (loop for (name . v) in ma
                             always (let ((other (assoc name mb :test #'string=)))
                                      (and other (json-equal v (cdr other)))))))))))))

(defun json-less (a b)
  (and (not (eq a *nothing*))
       (not (eq b *nothing*))
       (let ((kind (json-protocol:json-kind a)))
         (and (eq kind (json-protocol:json-kind b))
              (case kind
                (:number (< a b))
                (:string (and (json-protocol:code-point< a b) t)))))))

(defun compare (op a b)
  (ecase op
    (:== (json-equal a b))
    (:!= (not (json-equal a b)))
    (:< (json-less a b))
    (:> (json-less b a))
    (:<= (or (json-less a b) (json-equal a b)))
    (:>= (or (json-less b a) (json-equal a b)))))

;;; Expressions

(defun truth (expr current root)
  "Evaluate the LogicalType EXPR with @ = CURRENT."
  (ecase (first expr)
    (:or (some (lambda (e) (truth e current root)) (rest expr)))
    (:and (every (lambda (e) (truth e current root)) (rest expr)))
    (:not (not (truth (second expr) current root)))
    (:exists (and (run-query (second expr) current root) t))
    (:compare
     (destructuring-bind (op left right) (rest expr)
       (compare op (value-of left current root) (value-of right current root))))
    (:call (call-function expr current root))))

(defun value-of (expr current root)
  "Evaluate the ValueType EXPR: a value or *NOTHING*."
  (ecase (first expr)
    (:literal (second expr))
    (:query (let ((nodes (run-query expr current root)))
              (if (and nodes (null (rest nodes)))
                  (node-value (first nodes))
                  *nothing*)))
    (:call (call-function expr current root))))

(defun dynamic-scanner (pattern anchored)
  (let* ((table (or *scanners* (setf *scanners* (make-hash-table :test #'equal))))
         (key (cons anchored pattern)))
    (multiple-value-bind (scanner found) (gethash key table)
      (if found
          scanner
          (setf (gethash key table)
                (or (regexp-scanner pattern anchored) :invalid))))))

(defun call-function (expr current root)
  (destructuring-bind (name args scanner) (rest expr)
    (cond
      ((string= name "length")
       (let ((v (value-of (first args) current root)))
         (if (eq v *nothing*)
             *nothing*
             (case (json-protocol:json-kind v)
               ((:string :array) (length v))
               (:object (length (json-protocol:json-members v)))
               (t *nothing*)))))
      ((string= name "count")
       (length (run-query (first args) current root)))
      ((string= name "value")
       (let ((nodes (run-query (first args) current root)))
         (if (and nodes (null (rest nodes)))
             (node-value (first nodes))
             *nothing*)))
      (t                                ; match / search
       (let ((subject (value-of (first args) current root))
             (anchored (string= name "match")))
         (and (stringp subject)
              (let ((scanner
                      (or scanner
                          (let ((pattern (value-of (second args) current root)))
                            (if (stringp pattern)
                                (dynamic-scanner pattern anchored)
                                :invalid)))))
                (and (not (eq scanner :invalid))
                     (cl-ppcre:scan scanner subject)
                     t))))))))

;;; Normalized paths (§2.7)

(defun render-path (steps)
  "The normalized path of the reversed step list STEPS."
  (with-output-to-string (out)
    (write-char #\$ out)
    (dolist (step (reverse steps))
      (if (integerp step)
          (format out "[~D]" step)
          (progn
            (write-string "['" out)
            (loop for ch across step
                  for code = (char-code ch)
                  do (cond ((char= ch #\') (write-string "\\'" out))
                           ((char= ch #\\) (write-string "\\\\" out))
                           ((= code 8) (write-string "\\b" out))
                           ((= code 9) (write-string "\\t" out))
                           ((= code 10) (write-string "\\n" out))
                           ((= code 12) (write-string "\\f" out))
                           ((= code 13) (write-string "\\r" out))
                           ((< code #x20) (format out "\\u~(~4,'0X~)" code))
                           (t (write-char ch out))))
            (write-string "']" out))))))
