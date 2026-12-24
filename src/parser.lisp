(in-package #:json-path)

;;; RFC 9535 parser: hand-written recursive descent over *QUERY* with the index
;;; *POS*. Every failure is a JSON-PATH-SYNTAX-ERROR through FAIL.
;;;
;;; AST (immutable tagged lists):
;;;   segment   (:child selector...) | (:descendant selector...)
;;;   selector  (:name string) | (:wildcard) | (:index i) | (:slice start end step)
;;;             | (:filter logical)
;;;   logical   (:or l...) | (:and l...) | (:not l) | (:exists query)
;;;             | (:compare op left right) | (:call name args scanner) of LogicalType
;;;   value     (:literal v) | query (singular) | (:call ...) of ValueType
;;;   query     (:query scope singular-p segment...), scope :root or :current

(defvar *query* "" "The query string being parsed.")
(defvar *pos* 0 "Index of the next character of *QUERY*.")

(defconstant +max-safe-integer+ (1- (expt 2 53)) "I-JSON integer bound.")

(defparameter +functions+
  '(("length" :value :value)
    ("count" :value :nodes)
    ("match" :logical :value :value)
    ("search" :logical :value :value)
    ("value" :value :nodes))
  "The standard function extensions: name, result type, parameter types.")

(defun fail (message &optional (position *pos*))
  (error 'json-path-syntax-error :message message :query *query* :position position))

(defun peek (&optional (offset 0))
  (let ((i (+ *pos* offset)))
    (and (< i (length *query*)) (char *query* i))))

(defun eat (ch)
  (when (eql (peek) ch) (incf *pos*) t))

(defun expect (ch)
  (unless (eat ch)
    (fail (if (peek)
              (format nil "expected ~S, found ~S" ch (peek))
              (format nil "expected ~S at end of query" ch)))))

(defun blank-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return)))

(defun skip-ws ()
  "Skip S; true when any blank was skipped."
  (let ((start *pos*))
    (loop while (blank-p (peek)) do (incf *pos*))
    (/= start *pos*)))

(defun looking-at (string)
  (let ((end (+ *pos* (length string))))
    (and (<= end (length *query*))
         (string= string *query* :start2 *pos* :end2 end))))

(defun digit-p (ch) (and ch (char<= #\0 ch #\9)))
(defun lower-p (ch) (and ch (char<= #\a ch #\z)))

(defun name-first-p (ch)
  (and ch
       (let ((code (char-code ch)))
         (or (char<= #\a ch #\z) (char<= #\A ch #\Z) (char= ch #\_)
             (and (>= code #x80) (not (<= #xD800 code #xDFFF)))))))

;;; Lexical pieces

(defun parse-digits ()
  "Read DIGIT* and return the value and the count of digits."
  (let ((value 0) (count 0))
    (loop while (digit-p (peek))
          do (setf value (+ (* value 10) (- (char-code (peek)) 48)))
             (incf count) (incf *pos*))
    (values value count)))

(defun parse-int ()
  "int = \"0\" / ([\"-\"] DIGIT1 *DIGIT), in the I-JSON range."
  (let ((start *pos*)
        (negative (eat #\-)))
    (cond ((eql (peek) #\0)
           (incf *pos*)
           (when negative (fail "-0 is not an integer here" start))
           (when (digit-p (peek)) (fail "leading zero in integer" start))
           0)
          ((digit-p (peek))
           (let ((n (parse-digits)))
             (when negative (setf n (- n)))
             (unless (<= (- +max-safe-integer+) n +max-safe-integer+)
               (fail "integer outside the I-JSON range" start))
             n))
          (t (fail "integer expected")))))

(defun int-start-p (ch) (or (digit-p ch) (eql ch #\-)))

(defun parse-hex4 ()
  (let ((value 0))
    (dotimes (i 4 value)
      (let ((d (and (peek) (digit-char-p (peek) 16))))
        (unless d (fail "hexadecimal digit expected"))
        (setf value (+ (* value 16) d))
        (incf *pos*)))))

(defun parse-string-literal ()
  "A string literal at *POS* (on its quote); returns the string."
  (let ((quote (peek))
        (start *pos*))
    (incf *pos*)
    (with-output-to-string (out)
      (loop
        (let ((ch (peek)))
          (cond ((null ch) (fail "unterminated string literal" start))
                ((char= ch quote) (incf *pos*) (return))
                ((char= ch #\\)
                 (incf *pos*)
                 (let ((e (peek)))
                   (incf *pos*)
                   (case e
                     (#\b (write-char (code-char 8) out))
                     (#\f (write-char (code-char 12) out))
                     (#\n (write-char (code-char 10) out))
                     (#\r (write-char (code-char 13) out))
                     (#\t (write-char (code-char 9) out))
                     (#\/ (write-char #\/ out))
                     (#\\ (write-char #\\ out))
                     (#\u
                      (let ((code (parse-hex4)))
                        (cond ((<= #xD800 code #xDBFF)
                               (unless (and (eql (peek) #\\) (eql (peek 1) #\u))
                                 (fail "high surrogate without a low surrogate"))
                               (incf *pos* 2)
                               (let ((low (parse-hex4)))
                                 (unless (<= #xDC00 low #xDFFF)
                                   (fail "high surrogate without a low surrogate"))
                                 (write-char (code-char (+ #x10000
                                                           (ash (- code #xD800) 10)
                                                           (- low #xDC00)))
                                             out)))
                              ((<= #xDC00 code #xDFFF)
                               (fail "lone low surrogate"))
                              (t (write-char (code-char code) out)))))
                     (t
                      (if (and e (char= e quote))
                          (write-char e out)
                          (fail "invalid escape in string literal" (- *pos* 2)))))))
                ((or (< (char-code ch) #x20) (<= #xD800 (char-code ch) #xDFFF))
                 (fail "invalid character in string literal"))
                (t (write-char ch out) (incf *pos*))))))))

(defun parse-shorthand-name ()
  (unless (name-first-p (peek)) (fail "member name expected"))
  (let ((start *pos*))
    (loop while (or (name-first-p (peek)) (digit-p (peek))) do (incf *pos*))
    (subseq *query* start *pos*)))

(defun decimal-double (negative mantissa exponent start)
  "MANTISSA * 10^EXPONENT as a double-float; out of range is a syntax error."
  (if (zerop mantissa)
      (if negative -0d0 0d0)
      (let ((magnitude (+ (length (format nil "~D" mantissa)) exponent)))
        (cond ((> magnitude 310) (fail "number literal out of range" start))
              ((< magnitude -330) (if negative -0d0 0d0))
              (t
               (let ((r (* mantissa (expt 10 exponent))))
                 (cond ((> r most-positive-double-float)
                        (fail "number literal out of range" start))
                       ((< r least-positive-double-float)
                        (if negative -0d0 0d0))
                       (t (let ((d (float r 1d0)))
                            (if negative (- d) d))))))))))

(defun parse-number-literal ()
  "number = (int / \"-0\") [frac] [exp]"
  (let ((start *pos*)
        (negative (eat #\-))
        (mantissa 0)
        (fraction-digits 0)
        (exponent 0)
        (float-p nil))
    (cond ((eql (peek) #\0) (incf *pos*))
          ((digit-p (peek)) (setf mantissa (parse-digits)))
          (t (fail "number expected" start)))
    (when (eql (peek) #\.)
      (incf *pos*)
      (unless (digit-p (peek)) (fail "digit expected after the decimal point"))
      (multiple-value-bind (value count) (parse-digits)
        (setf mantissa (+ (* mantissa (expt 10 count)) value)
              fraction-digits count
              float-p t)))
    (when (member (peek) '(#\e #\E))
      (incf *pos*)
      (let ((sign (cond ((eat #\-) -1) ((eat #\+) 1) (t 1))))
        (unless (digit-p (peek)) (fail "digit expected in exponent"))
        (setf exponent (* sign (parse-digits))
              float-p t)))
    (if float-p
        (decimal-double negative mantissa (- exponent fraction-digits) start)
        (if negative (- mantissa) mantissa))))

;;; Segments and selectors

(defun parse-segments ()
  "segments = *(S segment). Second value: true when the segments also match
singular-query-segments (one name or index selector, no blanks in brackets)."
  (let ((segments '())
        (singular t))
    (loop
      (let ((saved *pos*))
        (skip-ws)
        (if (member (peek) '(#\. #\[))
            (multiple-value-bind (segment tight) (parse-segment)
              (unless (and tight
                           (eq (first segment) :child)
                           (null (cddr segment))
                           (member (first (second segment)) '(:name :index)))
                (setf singular nil))
              (push segment segments))
            (progn (setf *pos* saved) (return)))))
    (values (nreverse segments) singular)))

(defun parse-segment ()
  "One segment. Second value: true unless a bracketed selection had blanks."
  (cond ((eat #\[)
         (multiple-value-bind (selectors spaced) (parse-bracketed-selection)
           (values (cons :child selectors) (not spaced))))
        ((looking-at "..")
         (incf *pos* 2)
         (cond ((eat #\[) (cons :descendant (parse-bracketed-selection)))
               ((eat #\*) (list :descendant (list :wildcard)))
               (t (list :descendant (list :name (parse-shorthand-name))))))
        (t
         (expect #\.)
         (values (if (eat #\*)
                     (list :child (list :wildcard))
                     (list :child (list :name (parse-shorthand-name))))
                 t))))

(defun parse-bracketed-selection ()
  "After \"[\": S selector *(S \",\" S selector) S \"]\". Second value: true
when any blank was skipped."
  (let* ((spaced (skip-ws))
         (selectors (list (parse-selector))))
    (loop
      (when (skip-ws) (setf spaced t))
      (cond ((eat #\,) (skip-ws) (push (parse-selector) selectors))
            ((eat #\]) (return (values (nreverse selectors) spaced)))
            (t (fail (if (peek) "expected \",\" or \"]\"" "unterminated bracketed selection")))))))

(defun parse-selector ()
  (let ((ch (peek)))
    (cond ((member ch '(#\' #\")) (list :name (parse-string-literal)))
          ((eql ch #\*) (incf *pos*) (list :wildcard))
          ((eql ch #\?) (incf *pos*) (skip-ws)
           (let ((start *pos*))
             (list :filter (as-logical (parse-logical-or) start))))
          ((or (eql ch #\:) (int-start-p ch)) (parse-index-or-slice))
          ((null ch) (fail "selector expected at end of query"))
          (t (fail "selector expected")))))

(defun parse-index-or-slice ()
  "index-selector / slice-selector = [start S] \":\" S [end S] [\":\" [S step]]"
  (let ((start (when (int-start-p (peek)) (parse-int))))
    (let ((saved *pos*))
      (skip-ws)
      (unless (eat #\:)
        (setf *pos* saved)
        (return-from parse-index-or-slice (list :index start))))
    (skip-ws)
    (let ((end (when (int-start-p (peek)) (prog1 (parse-int) (skip-ws))))
          (step nil))
      (when (eat #\:)
        (let ((saved *pos*))
          (skip-ws)
          (if (int-start-p (peek))
              (setf step (parse-int))
              (setf *pos* saved))))
      (list :slice start end step))))

;;; Queries inside filters

(defun parse-filter-query ()
  (let ((scope (if (eat #\@) :current (progn (expect #\$) :root))))
    (multiple-value-bind (segments singular) (parse-segments)
      (list* :query scope singular segments))))

;;; Filter expressions and well-typedness (RFC 9535 §2.3.5, §2.4.3)

(defun logical-form-p (form)
  (member (first form) '(:or :and :not :exists :compare)))

(defun call-result-type (form)
  (second (assoc (second form) +functions+ :test #'string=)))

(defun as-logical (form position)
  "FORM as a test expression / logical operand."
  (ecase (first form)
    ((:or :and :not :exists :compare) form)
    (:query (list :exists form))
    (:call (if (eq (call-result-type form) :logical)
               form
               (fail "function result must be compared" position)))
    (:literal (fail "literal must be compared" position))))

(defun as-comparable (form position)
  "FORM as one side of a comparison."
  (ecase (first form)
    (:literal form)
    (:query (if (third form)
                form
                (fail "non-singular query cannot be compared" position)))
    (:call (if (eq (call-result-type form) :value)
               form
               (fail "function result cannot be compared" position)))
    ((:or :and :not :exists :compare)
     (fail "logical expression cannot be compared" position))))

(defun as-argument (form type position)
  "FORM as a function argument of declared TYPE (:value, :logical, :nodes)."
  (ecase type
    (:value (if (logical-form-p form)
                (fail "value argument expected" position)
                (as-comparable form position)))
    (:logical (as-logical form position))
    (:nodes (if (eq (first form) :query)
                form
                (fail "query argument expected" position)))))

(defun parse-logical-or ()
  "logical-or-expr; a single operand comes back as it is (unconverted)."
  (let ((start *pos*)
        (first (parse-logical-and))
        (rest '()))
    (loop
      (let ((saved *pos*))
        (skip-ws)
        (unless (looking-at "||")
          (setf *pos* saved)
          (return))
        (incf *pos* 2)
        (skip-ws)
        (let ((operand-start *pos*))
          (push (as-logical (parse-logical-and) operand-start) rest))))
    (if rest
        (list* :or (as-logical first start) (nreverse rest))
        first)))

(defun parse-logical-and ()
  (let ((start *pos*)
        (first (parse-basic))
        (rest '()))
    (loop
      (let ((saved *pos*))
        (skip-ws)
        (unless (looking-at "&&")
          (setf *pos* saved)
          (return))
        (incf *pos* 2)
        (skip-ws)
        (let ((operand-start *pos*))
          (push (as-logical (parse-basic) operand-start) rest))))
    (if rest
        (list* :and (as-logical first start) (nreverse rest))
        first)))

(defun parse-paren ()
  "\"(\" S logical-expr S \")\""
  (expect #\()
  (skip-ws)
  (let* ((start *pos*)
         (form (as-logical (parse-logical-or) start)))
    (skip-ws)
    (expect #\))
    form))

(defun comparison-operator ()
  "Read a comparison operator after S, or restore *POS* and return NIL."
  (let ((saved *pos*))
    (skip-ws)
    (dolist (op '(("==" . :==) ("!=" . :!=) ("<=" . :<=) (">=" . :>=)
                  ("<" . :<) (">" . :>))
                (progn (setf *pos* saved) nil))
      (when (looking-at (car op))
        (incf *pos* (length (car op)))
        (return (cdr op))))))

(defun parse-basic ()
  "basic-expr. Returns the operand itself when no comparison follows."
  (let ((start *pos*))
    (cond ((eat #\!)
           (skip-ws)
           (let ((operand-start *pos*))
             (if (eql (peek) #\()
                 (list :not (parse-paren))
                 (let ((operand (parse-operand)))
                   (when (eq (first operand) :literal)
                     (fail "literal cannot be negated" operand-start))
                   (list :not (as-logical operand operand-start))))))
          ((eql (peek) #\() (parse-paren))
          (t
           (let* ((left (parse-operand))
                  (op (comparison-operator)))
             (if op
                 (progn
                   (skip-ws)
                   (let* ((right-start *pos*)
                          (right (parse-operand)))
                     (list :compare op
                           (as-comparable left start)
                           (as-comparable right right-start))))
                 left))))))

(defun parse-operand ()
  "A literal, a filter query or a function call."
  (let ((ch (peek))
        (start *pos*))
    (cond ((member ch '(#\' #\")) (list :literal (parse-string-literal)))
          ((int-start-p ch) (list :literal (parse-number-literal)))
          ((member ch '(#\@ #\$)) (parse-filter-query))
          ((lower-p ch)
           (loop while (let ((c (peek))) (or (lower-p c) (digit-p c) (eql c #\_)))
                 do (incf *pos*))
           (let ((word (subseq *query* start *pos*)))
             (cond ((eql (peek) #\() (parse-call word start))
                   ((string= word "true") (list :literal t))
                   ((string= word "false") (list :literal nil))
                   ((string= word "null") (list :literal :null))
                   (t (fail "unknown literal" start)))))
          ((null ch) (fail "expression expected at end of query"))
          (t (fail "expression expected")))))

(defun parse-call (name start)
  "function-expr after its NAME, on the \"(\"."
  (let ((entry (assoc name +functions+ :test #'string=)))
    (unless entry (fail (format nil "unknown function ~A" name) start))
    (expect #\()
    (skip-ws)
    (let ((args '())
          (types (cddr entry)))
      (unless (eat #\))
        (loop
          (let ((arg-start *pos*))
            (when (null types)
              (fail (format nil "too many arguments to ~A" name) arg-start))
            (push (as-argument (parse-logical-or) (pop types) arg-start) args))
          (skip-ws)
          (cond ((eat #\,) (skip-ws))
                ((eat #\)) (return))
                (t (fail "expected \",\" or \")\"")))))
      (when types
        (fail (format nil "too few arguments to ~A" name) start))
      (setf args (nreverse args))
      (list :call name args (literal-scanner name args)))))

(defun literal-scanner (name args)
  "For match / search with a literal pattern: the scanner, :INVALID, or NIL."
  (when (member name '("match" "search") :test #'string=)
    (let ((pattern (second args)))
      (when (eq (first pattern) :literal)
        (if (stringp (second pattern))
            (or (regexp-scanner (second pattern) (string= name "match")) :invalid)
            :invalid)))))

(defun parse-query (string)
  "Parse the JSONPath query STRING into its list of segments."
  (let ((*query* string)
        (*pos* 0))
    (expect #\$)
    (let ((segments (parse-segments)))
      (when (< *pos* (length *query*))
        (fail "unexpected character"))
      segments)))
