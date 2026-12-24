(in-package #:json-path/tests)

;;;; JSONPath Compliance Test Suite (tests/cts/cts.json, BSD-2; see
;;;; tests/cts/LICENSE): jsonpath-standard/jsonpath-compliance-test-suite at
;;;; 9c3681e0822c4ac3c806c5c9b07c3737bc7d82be, 753 cases. Documents decode
;;;; with json-backend-jzon: objects are hash-tables, so member order is the
;;;; code-point order; the suite gives `results` wherever order is open.

(defvar *cts* nil "Decoded cts.json, loaded once.")

(defun cts-cases ()
  "The suite's test objects, as a list."
  (unless *cts*
    (let ((octets (with-open-file (in (asdf:system-relative-pathname
                                       "json-path" "tests/cts/cts.json")
                                      :element-type '(unsigned-byte 8))
                    (let ((v (make-array (file-length in)
                                         :element-type '(unsigned-byte 8))))
                      (read-sequence v in)
                      v))))
      (setf *cts* (let ((json-protocol:*json-backend*
                          (json-backend-jzon:make-jzon-backend)))
                    (json-protocol:decode-octets octets)))))
  (coerce (gethash "tests" *cts*) 'list))

(defun field (case name)
  (multiple-value-bind (value present) (gethash name case)
    (values value present)))

(defun cts-case-passes-p (case)
  "True when CASE passes; an unexpected error counts as a failure."
  (let ((selector (field case "selector")))
    (handler-case
        (if (field case "invalid_selector")
            (handler-case (progn (compile-path selector) nil)
              (json-path-syntax-error () t))
            (let* ((document (field case "document"))
                   (nodes (query-nodes selector document))
                   (values (mapcar #'cdr nodes))
                   (paths (mapcar #'car nodes)))
              (multiple-value-bind (result one) (field case "result")
                (if one
                    (and (json-list= (coerce result 'list) values)
                         (equal (coerce (field case "result_paths") 'list) paths))
                    (loop for r across (field case "results")
                          for p across (field case "results_paths")
                            thereis (and (json-list= (coerce r 'list) values)
                                         (equal (coerce p 'list) paths)))))))
      (error () nil))))

(defun check-cts (cases label)
  "One OK for CASES: all pass. The message names up to 25 failures."
  (let* ((failed (remove-if #'cts-case-passes-p cases))
         (total (length cases))
         (names (mapcar (lambda (c) (field c "name")) failed)))
    (format t "~&cts ~A: ~D of ~D agree~%" label (- total (length failed)) total)
    (ok (null failed)
        (format nil "cts ~A: ~D of ~D fail~@[: ~{~A~^; ~}~]~:[~; ...~]"
                label (length failed) total
                (subseq names 0 (min 25 (length names)))
                (> (length names) 25)))))

(deftest cts-suite-loads
  (ok (= 753 (length (cts-cases)))))

(deftest cts-invalid-selectors
  (check-cts (remove-if-not (lambda (c) (field c "invalid_selector")) (cts-cases))
             "invalid selectors"))

(deftest cts-deterministic-results
  (check-cts (remove-if-not (lambda (c) (nth-value 1 (field c "result"))) (cts-cases))
             "result + result_paths"))

(deftest cts-alternative-results
  (check-cts (remove-if-not (lambda (c) (nth-value 1 (field c "results"))) (cts-cases))
             "results + results_paths"))
