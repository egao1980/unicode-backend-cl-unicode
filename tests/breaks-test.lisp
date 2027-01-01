(in-package #:unicode-backend-cl-unicode/tests)

;;; Text boundaries (#49): UAX #29, GraphemeBreakTest.txt and WordBreakTest.txt
;;; 18.0.0 (tests/fixtures/README.md).

(defun %units (text kind)
  "The (start end) units of TEXT by this backend."
  (let ((units '()))
    (map-breaks (lambda (start end) (push (list start end) units))
                text :kind kind :backend (make-instance 'cl-unicode-backend))
    (nreverse units)))

(defun %code-point-string (code-point)
  "CODE-POINT as a string of this Lisp, or NIL when it has no such character."
  (if (< code-point char-code-limit)
      (let ((char (code-char code-point)))
        (and char (string char)))
      (let ((offset (- code-point #x10000)))
        (coerce (list (code-char (+ #xD800 (ash offset -10)))
                      (code-char (+ #xDC00 (logand offset #x3FF))))
                'string))))

(defun %break-test-case (line)
  "LINE, \"÷ 0061 × 0308 ÷\" of a break test file, as the list of its units: each a
list of code points."
  (let ((units '()))
    (dolist (field (remove "" (uiop:split-string line :separator '(#\Space #\Tab))
                           :test #'string=)
                   (nreverse (mapcar #'reverse units)))
      (case (char field 0)
        (#\÷ (push '() units))
        (#\×)
        (t (push (parse-integer field :radix 16) (first units)))))))

(defun %break-test-cases (name)
  "Lists (line units) of the break test file NAME."
  (with-open-file (in (asdf:system-relative-pathname
                       "unicode-backend-cl-unicode/tests"
                       (format nil "tests/fixtures/~a" name))
                      :external-format :utf-8)
    (loop for line = (read-line in nil)
          for number from 1
          for data = (and line (string-trim '(#\Space #\Tab #\Return)
                                            (subseq line 0 (position #\# line))))
          while line
          unless (string= data "")
            ;; the ÷ at the end opens a unit with nothing in it
            collect (list number (remove '() (%break-test-case data))))))

(defun %expected-units (pieces)
  "The (start end) units of the concatenation of the strings PIECES."
  (loop with start = 0
        for piece in pieces
        collect (list start (incf start (length piece)))))

(deftest-parametrize break-test-files
    ((kind name cases) :ids ("grapheme" "word")
     (:grapheme "GraphemeBreakTest-18.0.0.txt" 853)
     (:word "WordBreakTest-18.0.0.txt" 1944))
  (let ((run 0) (failed '()))
    (loop for (line units) in (%break-test-cases name)
          for pieces = (loop for unit in units
                             collect (apply #'concatenate 'string
                                            (mapcar #'%code-point-string unit)))
          do (incf run)
             (unless (equal (%expected-units pieces)
                            (%units (apply #'concatenate 'string pieces) kind))
               (push line failed)))
    (ok (eql cases run) (format nil "~d lines" run))
    (ok (null failed) (format nil "failing lines: ~s" (reverse failed)))))

(deftest-parametrize break-kinds-without-data
    ((kind) :ids ("line" "sentence")
     (:line)
     (:sentence))
  (ok (signals (%units "One. Two." kind) 'unicode-unsupported)))

(deftest-parametrize breaks-of-long-runs
    ((kind unit units) :ids ("marks" "flags" "word-marks" "word-flags" "word-quotes")
     (:grapheme '(#x300) 1)
     (:grapheme '(#x1F1E9 #x1F1EA) 10000)
     (:word '(#x300) 1)
     (:word '(#x1F1E9 #x1F1EA) 10000)
     (:word '(#x61 #x27) 2))
  ;; 20000 characters of one kind: linear, not quadratic
  (let ((text (apply #'concatenate 'string
                     (loop repeat (/ 20000 (length unit))
                           append (mapcar #'%code-point-string unit)))))
    (ok (eql units (length (%units text kind))))))

(deftest break-iterator-outside-the-text
  ;; as ICU's BreakIterator answers
  (let* ((*unicode-backend* (make-instance 'cl-unicode-backend))
         (it (make-break-iterator :word)))
    (break-set-text it "ab cd")
    (ok (eql 0 (break-following it -1)))
    (ok (null (break-following it 5)))
    (ok (eql 5 (break-current it)))
    (ok (null (break-next it)))
    (ok (eql 5 (break-preceding it 9)))
    (ok (null (break-preceding it 0)))
    (ok (eql 0 (break-current it)))
    (ok (null (break-previous it)))
    (ok (not (break-is-boundary-p it 1)))
    (ok (not (break-is-boundary-p it 6)))
    (break-set-text it "")
    (ok (eql 0 (break-first it)))
    (ok (eql 0 (break-last it)))
    (ok (null (break-next it)))))
