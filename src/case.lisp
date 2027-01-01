(in-package #:unicode-backend-cl-unicode)

(defun %mapping-cps (result)
  "Normalize cl-unicode mapping return (integer | list | nil) → list of code points."
  (cond ((null result) nil)
        ((integerp result) (list result))
        ((listp result) result)
        (t nil)))

(defun %map-string (string mapper)
  (with-output-to-string (out)
    (loop for c across (string string)
          for cps = (or (%mapping-cps (funcall mapper c)) (list (char-code c)))
          do (dolist (cp cps)
               (write-char (code-char cp) out)))))

(defmethod backend-casefold ((backend cl-unicode-backend) string &key)
  (declare (ignore backend))
  (%map-string string (lambda (c) (cl-unicode:case-fold-mapping c :want-code-point-p t))))

(defun %gc (code)
  (%general-category code))

(defun %cased-p (code)
  "Unicode Cased: Lu, Ll, Lt, Other_Lowercase or Other_Uppercase."
  (or (member (%gc code) '(:lu :ll :lt))
      (funcall (load-time-value (cl-unicode:property-test "Other_Lowercase" :errorp t)) code)
      (funcall (load-time-value (cl-unicode:property-test "Other_Uppercase" :errorp t)) code)))

(defun %case-ignorable-p (code)
  "Unicode Case_Ignorable: Mn Me Cf Lm Sk, or Word_Break MidLetter / MidNumLet / Single_Quote."
  (or (member (%gc code) '(:mn :me :cf :lm :sk))
      (member (%wb-keyword code) '(:midletter :midnumlet :single-quote))))

(defun %title-start-p (code)
  "ICU's titlecase start: letter, number, symbol or private use; Lm only when cased."
  (let ((gc (%gc code)))
    (or (member gc '(:lu :ll :lt :lo :nd :nl :no :sm :sc :sk :so :co))
        (and (eq gc :lm) (%cased-p code)))))

(defun %cased-neighbour-p (string i step)
  "From I, step by STEP (-1 or 1) over Case_Ignorable chars: is the first other char Cased?
Stops at that char, so each Final_Sigma check is linear in the gap it skips (#20)."
  (let ((n (length string)))
    (do ((j (+ i step) (+ j step)))
        ((not (< -1 j n)) nil)
      (let ((code (char-code (char string j))))
        (unless (%case-ignorable-p code)
          (return (%cased-p code)))))))

(defun %final-sigma-p (string i)
  "Final_Sigma context (Unicode 3.13) for the char at I."
  (and (%cased-neighbour-p string i -1)
       (not (%cased-neighbour-p string i 1))))

(defun %full-mapping (code mapper)
  (or (%mapping-cps (funcall mapper code :want-special-p t)) (list code)))

(defun %write-cps (cps out)
  (dolist (cp cps)
    (write-char (code-char cp) out)))

(defun %write-lower (string i out)
  "Full lowercase of the char at I, Final_Sigma included."
  (let ((code (char-code (char string i))))
    (%write-cps (if (and (= code #x3a3) (%final-sigma-p string i))
                    (list #x3c2)
                    (%full-mapping code #'cl-unicode:lowercase-mapping))
                out)))

(defmethod backend-downcase ((backend cl-unicode-backend) string &key)
  "ICU root toLower: full SpecialCasing mappings and Final_Sigma."
  (declare (ignore backend))
  (let ((string (string string)))
    (with-output-to-string (out)
      (dotimes (i (length string))
        (%write-lower string i out)))))

(defmethod backend-upcase ((backend cl-unicode-backend) string &key)
  "ICU root toUpper: full SpecialCasing mappings (ß → SS)."
  (declare (ignore backend))
  (with-output-to-string (out)
    (loop for c across (string string)
          do (%write-cps (%full-mapping (char-code c) #'cl-unicode:uppercase-mapping) out))))

(defun %titlecase-word (string start end out)
  "ICU root toTitle on one word [START, END): copy up to the first title-start char,
titlecase it, lowercase the rest (full mappings, Final_Sigma)."
  (let ((title (loop for i from start below end
                     when (%title-start-p (char-code (char string i))) return i)))
    (if (null title)
        (write-string string out :start start :end end)
        (progn
          (write-string string out :start start :end title)
          (%write-cps (%full-mapping (char-code (char string title))
                                     #'cl-unicode:titlecase-mapping)
                      out)
          (loop for i from (1+ title) below end
                do (%write-lower string i out))))))

(defmethod backend-titlecase ((backend cl-unicode-backend) string &key)
  (declare (ignore backend))
  (let ((string (string string)))
    (with-output-to-string (out)
      (loop for (start end) on (%word-boundaries string)
            while end
            do (%titlecase-word string start end out)))))

(defmethod backend-simple-casefold ((backend cl-unicode-backend) code-point)
  "Simple case folding (CaseFolding.txt C and S entries): a code point with
only an F entry maps to itself."
  (declare (ignore backend))
  (or (first (%mapping-cps (cl-unicode:case-fold-mapping code-point
                                                         :want-code-point-p t
                                                         :simple t)))
      code-point))

(defmethod backend-simple-downcase ((backend cl-unicode-backend) code-point)
  (declare (ignore backend))
  (or (let ((r (cl-unicode:lowercase-mapping code-point :want-code-point-p t)))
        (if (listp r) (first r) r))
      code-point))

(defmethod backend-simple-upcase ((backend cl-unicode-backend) code-point)
  (declare (ignore backend))
  (or (let ((r (cl-unicode:uppercase-mapping code-point :want-code-point-p t)))
        (if (listp r) (first r) r))
      code-point))

(defmethod backend-simple-titlecase ((backend cl-unicode-backend) code-point)
  (declare (ignore backend))
  (or (let ((r (cl-unicode:titlecase-mapping code-point :want-code-point-p t)))
        (if (listp r) (first r) r))
      code-point))
