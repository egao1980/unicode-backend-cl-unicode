(in-package #:unicode-backend-cl-unicode)

(defun %kw (string)
  "\"Lu\" → :lu, \"Basic Latin\" → :basic-latin, \"Single_Quote\" → :single-quote;
NIL → NIL. Multi-word values are hyphenated, as in unicode-backend-sbcl."
  (when string
    (intern (substitute-if #\- (lambda (c) (member c '(#\Space #\_)))
                           (string-upcase string))
            :keyword)))

;;; Property values → keywords without parsing names per call (#21).
;;; Tables are built at load time and never written after.

(defun %keyword-table (names)
  "EQ table: cl-unicode property symbol of each of NAMES → protocol keyword."
  (let ((table (make-hash-table :test 'eq)))
    (dolist (name names table)
      (multiple-value-bind (symbol known) (cl-unicode:property-symbol name)
        (when known
          (setf (gethash symbol table) (%kw (cl-unicode:property-name symbol))))))))

(defparameter *general-category-keywords* (%keyword-table (cl-unicode:general-categories)))
(defparameter *bidi-class-keywords* (%keyword-table (cl-unicode:bidi-classes)))
(defparameter *script-keywords* (%keyword-table (cl-unicode:scripts)))
(defparameter *block-keywords* (%keyword-table (cl-unicode:code-blocks)))
(defparameter *word-break-keywords*
  (%keyword-table '("CR" "LF" "Newline" "Extend" "ZWJ" "Regional_Indicator" "Format"
                    "Katakana" "Hebrew_Letter" "ALetter" "Single_Quote" "Double_Quote"
                    "MidNumLet" "MidLetter" "MidNum" "Numeric" "ExtendNumLet"
                    "WSegSpace" "Other")))

(defun %keyword-of (table &optional name symbol)
  "Keyword for cl-unicode's (NAME SYMBOL) values: TABLE hit, else parse NAME."
  (or (and symbol (gethash symbol table))
      (%kw name)))

(defun %general-category (code)
  "General_Category of CODE as a keyword (:lu, :ll, …)."
  (multiple-value-call #'%keyword-of *general-category-keywords*
                       (cl-unicode:general-category code)))

(defparameter *east-asian-width-keywords*
  (%keyword-table '("A" "F" "H" "N" "Na" "W")))

(defun %wb-keyword (code)
  "Word_Break of CODE as a keyword, or NIL when unset."
  (multiple-value-call #'%keyword-of *word-break-keywords*
                       (cl-unicode:word-break code)))

(defun %eaw-keyword (code)
  "East_Asian_Width of CODE as a keyword."
  (multiple-value-call #'%keyword-of *east-asian-width-keywords*
                       (cl-unicode:east-asian-width code)))

(defparameter *joining-type-keywords* (%keyword-table '("U" "C" "D" "L" "R" "T")))

(defun %cps-from-string (string)
  (map 'list #'char-code (string string)))

(defun %string-from-cps (cps)
  (map 'string #'code-char cps))

(defun %normalize-cps (cps form)
  "Code point list CPS in FORM (:nfc :nfd :nfkc :nfkd).
Empty in, empty out: cl-unicode's composition turns NIL into (NIL)."
  (if (null cps)
      nil
      (ecase form
        (:nfc (cl-unicode:normalization-form-c cps))
        (:nfd (cl-unicode:normalization-form-d cps))
        (:nfkc (cl-unicode:normalization-form-k-c cps))
        (:nfkd (cl-unicode:normalization-form-k-d cps)))))

(defun %optionp (options key)
  (or (find key options :test #'eq)
      (getf options key)))
