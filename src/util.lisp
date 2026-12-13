(in-package #:unicode-backend-cl-unicode)

(defun %kw (string)
  "\"Lu\" → :lu ; NIL → NIL."
  (when string
    (intern (string-upcase string) :keyword)))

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
