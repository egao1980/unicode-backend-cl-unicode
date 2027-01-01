(defpackage #:unicode-backend-cl-unicode/tests
  (:use #:cl #:rove #:unicode-protocol #:unicode-backend-cl-unicode)
  (:export #:run-conformance))

(in-package #:unicode-backend-cl-unicode/tests)

(defun %s (&rest cps)
  (map 'string #'code-char cps))

(deftest backend-installed
  ;; 0.5.0: loading registers the backend; the registry picks it when no
  ;; better tier is loaded (cl-stack#932).
  (let ((backend (default-unicode-backend)))
    (ok (typep backend 'cl-unicode-backend))
    (ok (eq :pure-lisp (backend-tier backend)) "tier 3: pure Lisp")
    (ok (null *unicode-backend*) "loading does not set *unicode-backend*")
    (dolist (cap '(:properties :normalize :casefold :idna :script :char-name :breaks))
      (ok (member cap (backend-capabilities backend))
          (format nil "capability ~s" cap)))
    (ok (equal '(:grapheme :word) (backend-break-kinds backend)))
    (ok (not (member :uset (backend-capabilities backend))))))

(deftest general-category-ascii
  (ok (eq (general-category #\A) :lu))
  (ok (eq (general-category #\a) :ll))
  (ok (eq (general-category #\1) :nd))
  (ok (eq (general-category #\Space) :zs)))

(deftest binary-predicates
  (ok (alphabetic-p #\A))
  (ok (not (alphabetic-p #\1)))
  (ok (uppercase-p #\A))
  (ok (lowercase-p #\a))
  (ok (digit-p #\7))
  (ok (whitespace-p #\Space))
  (ok (letter-p #\Z))
  (ok (letter-or-digit-p #\9)))

(deftest numeric-and-names
  (ok (= (numeric-value #\5) 5))
  (ok (search "LATIN CAPITAL LETTER A" (unicode-name #\A)))
  (ok (= (lookup-name "LATIN CAPITAL LETTER A") #x0041)))

(deftest script-keywords
  (ok (eq (script #\A) :latin)))

(deftest joining-type-counts
  ;; The totals of DerivedJoiningType.txt 18.0.0 (unicode-protocol#9); a sweep of the file
  ;; itself agreed on every scalar value.
  (let ((counts '()))
    (loop for code-point below #x110000
          unless (<= #xD800 code-point #xDFFF)
            do (incf (getf counts (joining-type code-point) 0)))
    (loop for (value count) in '((:c 7) (:d 615) (:r 153) (:l 27) (:t 2255))
          do (ok (eql count (getf counts value)) (format nil "~(~A~)" value)))
    (ok (eql (- #x110000 #x800 7 615 153 27 2255) (getf counts :u)) "u, the default")))

;;; #37: multi-word values are hyphenated, as unicode-backend-sbcl spells them
(deftest-parametrize hyphenated-property-keywords
    ((reader code-point expected)
     (#'script #x1400 :canadian-aboriginal)
     (#'unicode-block #x41 :basic-latin)
     (#'unicode-block #x1400 :unified-canadian-aboriginal-syllabics)
     ((lambda (cp) (int-property cp :block)) #x100 :latin-extended-a)
     ((lambda (cp) (int-property cp :word-break)) #x27 :single-quote)
     ((lambda (cp) (int-property cp :word-break)) #x5D0 :hebrew-letter)
     ((lambda (cp) (int-property cp :word-break)) #x1F1E6 :regional-indicator)
     (#'general-category #x41 :lu)
     ((lambda (cp) (int-property cp :bidi-class)) #x5D0 :r))
  (ok (eq (funcall reader code-point) expected)
      (format nil "U+~4,'0X ~s" code-point expected)))

(deftest nfc-nfd
  (let* ((decomp (%s #x65 #x301))
         (comp (string (code-char #x00E9))))
    (ok (string= (normalize decomp :form :nfc) comp))
    (ok (string= (normalize comp :form :nfd) decomp))
    (ok (normalized-p comp :form :nfc))))

(deftest nfkc-ligature
  (ok (string= (normalize (string (code-char #xFB01)) :form :nfkc) "fi")))

(deftest casefold-and-string-case
  (ok (string= (casefold "ß") "ss"))
  (ok (string= (casefold "Straße") "strasse"))
  (ok (string= (downcase "AbC") "abc"))
  (ok (string= (upcase "AbC") "ABC")))

(defun %simple-case-fixture ()
  (with-open-file (in (asdf:system-relative-pathname
                       "unicode-backend-cl-unicode/tests"
                       "tests/fixtures/simple-case-ucd.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax
        (let ((*read-eval* nil))
          (read in)))))

(defun %scalar-p (cp)
  (not (<= #xD800 cp #xDFFF)))

(deftest simple-case-review-rows
  (ok (= (simple-downcase #x130) #x69))
  (ok (= (simple-upcase #x1F80) #x1F88))
  (ok (= (simple-casefold #x1E9E) #xDF))
  (ok (= (simple-casefold #xDF) #xDF) "only a full fold: simple is itself")
  (ok (= (simple-casefold #xFB00) #xFB00) "only a full fold: simple is itself"))

(deftest simple-case-ucd-parity
  ;; UCD 18.0.0 simple mappings (fixtures/simple-case-ucd.sexp,
  ;; generator gen-simple-case.lisp): every scalar value, all four readers.
  (let ((table (make-hash-table)))
    (dolist (row (%simple-case-fixture))
      (setf (gethash (first row) table) (rest row)))
    (loop for (name function index)
            in (list (list "simple-upcase" #'simple-upcase 0)
                     (list "simple-downcase" #'simple-downcase 1)
                     (list "simple-titlecase" #'simple-titlecase 2)
                     (list "simple-casefold" #'simple-casefold 3))
          do (let ((misses (loop for cp from 0 below #x110000
                                 for row = (gethash cp table)
                                 when (and (%scalar-p cp)
                                           (/= (funcall function cp)
                                               (if row (nth index row) cp)))
                                   collect cp)))
               (ok (null misses)
                   (format nil "~a vs UCD 18: ~d mismatches, first ~{U+~4,'0X~^ ~}"
                           name (length misses)
                           (subseq misses 0 (min 10 (length misses)))))))))

(deftest idna-roundtrip
  (ok (string= (idna-name-to-ascii "bücher.de") "xn--bcher-kva.de"))
  (ok (string= (idna-name-to-unicode "xn--bcher-kva.de") "bücher.de"))
  (ok (string= (idna-name-to-ascii "example.com") "example.com"))
  (ok (string= (idna-label-to-ascii "bücher") "xn--bcher-kva")))

(deftest idna-mapping-table-not-mutated
  ;; mapped code points (fullwidth, upper case) used to NCONC the shared
  ;; cl-unicode mapping lists: the second call looped or read garbage
  (let ((full (%s #xFF21 #xFF22 #xFF21 #xFF22 #x2E #xFF43 #xFF4F #xFF4D)))
    (dotimes (i 3)
      (ok (string= (idna-name-to-ascii full) "abab.com"))
      (ok (string= (idna-name-to-ascii "XN--BCHER-KVA.DE") "xn--bcher-kva.de")))))

;;; Edge inputs (#9): empty, one char, non-simple strings, every form.

(defun %edge-input (kind)
  (ecase kind
    (:empty "")
    (:ascii-char "a")
    (:composed-char (%s #xE9))
    (:decomposed-pair (%s #x65 #x301))
    (:compat-char (%s #xFB01))
    (:base-string (coerce "abc" 'base-string))
    (:displaced (make-array 3 :element-type 'character
                              :displaced-to "xabcx"
                              :displaced-index-offset 1))
    (:fill-pointer (make-array 5 :element-type 'character
                                 :initial-contents "abcde"
                                 :fill-pointer 2))
    (:empty-adjustable (make-array 0 :element-type 'character
                                     :fill-pointer 0 :adjustable t))))

(deftest-parametrize normalize-edge-inputs
    ((form kind expected)
     (:nfc :empty "")
     (:nfc :ascii-char "a")
     (:nfc :composed-char (%s #xE9))
     (:nfc :decomposed-pair (%s #xE9))
     (:nfc :compat-char (%s #xFB01))
     (:nfc :base-string "abc")
     (:nfc :displaced "abc")
     (:nfc :fill-pointer "ab")
     (:nfc :empty-adjustable "")
     (:nfd :empty "")
     (:nfd :ascii-char "a")
     (:nfd :composed-char (%s #x65 #x301))
     (:nfd :decomposed-pair (%s #x65 #x301))
     (:nfd :compat-char (%s #xFB01))
     (:nfd :base-string "abc")
     (:nfd :displaced "abc")
     (:nfd :fill-pointer "ab")
     (:nfd :empty-adjustable "")
     (:nfkc :empty "")
     (:nfkc :ascii-char "a")
     (:nfkc :composed-char (%s #xE9))
     (:nfkc :decomposed-pair (%s #xE9))
     (:nfkc :compat-char "fi")
     (:nfkc :base-string "abc")
     (:nfkc :displaced "abc")
     (:nfkc :fill-pointer "ab")
     (:nfkc :empty-adjustable "")
     (:nfkd :empty "")
     (:nfkd :ascii-char "a")
     (:nfkd :composed-char (%s #x65 #x301))
     (:nfkd :decomposed-pair (%s #x65 #x301))
     (:nfkd :compat-char "fi")
     (:nfkd :base-string "abc")
     (:nfkd :displaced "abc")
     (:nfkd :fill-pointer "ab")
     (:nfkd :empty-adjustable ""))
  (let ((input (%edge-input kind)))
    (ok (string= (normalize input :form form) expected)
        (format nil "~s ~s" form kind))
    (ok (eq (normalized-p expected :form form) t))
    (ok (eq (quick-check expected :form form) :yes))))

(deftest-parametrize case-mapping-edge-inputs
    ((kind casefolded upcased)
     (:empty "" "")
     (:ascii-char "a" "A")
     (:composed-char (%s #xE9) (%s #xC9))
     (:base-string "abc" "ABC")
     (:displaced "abc" "ABC")
     (:fill-pointer "ab" "AB")
     (:empty-adjustable "" ""))
  (let ((input (%edge-input kind)))
    (ok (string= (casefold input) casefolded))
    (ok (string= (downcase input) casefolded))
    (ok (string= (upcase input) upcased))
    (ok (stringp (titlecase input)))))

(deftest-parametrize idna-empty-labels
    ((name ascii)
     ("" "")
     ("a..b" "a..b")
     ("a." "a.")
     ("bücher..de" "xn--bcher-kva..de"))
  (ok (string= (idna-name-to-ascii name) ascii))
  (ok (string= (idna-name-to-unicode ascii) (normalize name :form :nfc)))
  (ok (string= (idna-map "") "")))

;;; Titlecase (#11): word starts only, as ICU u_strToTitle / sb-unicode:titlecase.

(deftest-parametrize titlecase-word-starts
    ((input expected)
     ("abc def" "Abc Def")
     ("HELLO WORLD" "Hello World")
     ("don't stop" "Don't Stop")
     ("x-ray vision" "X-Ray Vision")
     ("3.14 pi" "3.14 Pi")
     ("(parens) [brackets]" "(Parens) [Brackets]")
     ("ß straße" "Ss Straße")
     ("ΟΔΟΣ ΑΣ" "Οδος Ας")
     ("" ""))
  (ok (string= (titlecase input) expected) input))

(defun %titlecase-icu-rows ()
  (with-open-file (in (asdf:system-relative-pathname
                       "unicode-backend-cl-unicode/tests"
                       "tests/fixtures/titlecase-icu.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax (read in))))

(deftest titlecase-icu-parity
  ;; Frozen ICU4C u_strToTitle output (tests/fixtures/gen-titlecase-icu.lisp).
  (let* ((rows (%titlecase-icu-rows))
         (misses (loop for (input expected) in rows
                       for got = (titlecase input)
                       unless (string= got expected)
                         collect (list input expected got))))
    (format t "~&titlecase vs ICU: ~d of ~d agree~%"
            (- (length rows) (length misses)) (length rows))
    (ok (> (length rows) 50))
    (ok (null misses) (format nil "ICU mismatches: ~s" misses))))

;;; Upcase / downcase (#12): full SpecialCasing mappings and Final_Sigma, as ICU root.

(deftest-parametrize upcase-downcase-full-mappings
    ((input upcased downcased)
     ("Straße" "STRASSE" "straße")
     ("ﬁsh" "FISH" "ﬁsh")
     ("İ" "İ" "i̇")
     ("ŉ" "ʼN" "ŉ")
     ("ΟΔΟΣ" "ΟΔΟΣ" "οδος")
     ("ΟΔΟΣ ΑΣ" "ΟΔΟΣ ΑΣ" "οδος ας")
     ("Σ" "Σ" "σ")
     ("ΑΣ'" "ΑΣ'" "ας'")
     ("ΑΣ'Β" "ΑΣ'Β" "ασ'β")
     ("ᾳ" "ΑΙ" "ᾳ")
     ("" "" ""))
  (ok (string= (upcase input) upcased) (format nil "upcase ~a" input))
  (ok (string= (downcase input) downcased) (format nil "downcase ~a" input)))

(defun %case-icu-rows ()
  (with-open-file (in (asdf:system-relative-pathname
                       "unicode-backend-cl-unicode/tests"
                       "tests/fixtures/case-icu.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax (read in))))

(deftest upcase-downcase-icu-parity
  ;; Frozen ICU4C u_strToUpper / u_strToLower output (tests/fixtures/gen-case-icu.lisp).
  (let* ((rows (%case-icu-rows))
         (misses (loop for (input up down) in rows
                       for got-up = (upcase input)
                       for got-down = (downcase input)
                       unless (and (string= got-up up) (string= got-down down))
                         collect (list input up got-up down got-down))))
    (format t "~&upcase/downcase vs ICU: ~d of ~d agree~%"
            (- (length rows) (length misses)) (length rows))
    (ok (> (length rows) 150))
    (ok (null misses) (format nil "ICU mismatches: ~s" misses))))

;;; Final_Sigma is linear (#20); property look-ups are cached (#21).

(defun %bytes-consed ()
  "Bytes consed so far, or NIL where the Lisp has no public counter."
  #+sbcl (sb-ext:get-bytes-consed)
  #-sbcl nil)

(defun %consed (thunk)
  "Bytes THUNK conses, or NIL where the Lisp has no counter."
  (let ((before (%bytes-consed)))
    (funcall thunk)
    (let ((after (%bytes-consed)))
      (and before after (- after before)))))

(defun %repeat (unit n)
  (let ((s (make-string n)))
    (dotimes (i n s)
      (setf (char s i) (char unit (mod i (length unit)))))))

(deftest final-sigma-long-greek
  ;; Each Σ only looks at its nearest non-Case_Ignorable neighbours.
  (let* ((n 4000)
         (input (%repeat "ΟΔΥΣΣΕΥΣ" n))
         (lower (%repeat "οδυσσευσ" n))
         (final (concatenate 'string (subseq lower 0 (1- n)) "ς"))
         (title (concatenate 'string "Ο" (subseq final 1))))
    (ok (string= (downcase input) final))
    (ok (string= (titlecase input) title))
    (let ((small (%consed (lambda () (downcase (subseq input 0 (/ n 4))))))
          (large (%consed (lambda () (downcase input)))))
      (when (and small large)
        ;; Linear: about 4x for 4x the input; quadratic would be about 16x.
        (ok (< large (* 8 (max small (* 250 n))))
            (format nil "consing ~d B for ~d chars, ~d B for ~d" small (/ n 4) large n))
        (ok (< large (* 1000 n)) (format nil "~d B for ~d chars" large n))))))

(deftest-parametrize property-keywords-match-cl-unicode
    ((reader cl-unicode-reader)
     (#'general-category #'cl-unicode:general-category)
     (#'script #'cl-unicode:script)
     ;; cl-unicode has no Word_Break for an unassigned code point; the value is Other
     ((lambda (cp) (int-property cp :word-break))
      (lambda (cp) (or (cl-unicode:word-break cp) "Other")))
     ((lambda (cp) (int-property cp :grapheme-cluster-break)) #'cl-unicode:grapheme-cluster-break)
     ((lambda (cp) (int-property cp :indic-conjunct-break)) #'cl-unicode:indic-conjunct-break)
     ((lambda (cp) (int-property cp :bidi-class)) #'cl-unicode:bidi-class)
     ((lambda (cp) (int-property cp :block)) #'cl-unicode:code-block))
  (let ((misses (loop for cp from 0 below #x110000 by 13
                      unless (<= #xD800 cp #xDFFF)
                        unless (eq (funcall reader cp)
                                   (let ((name (funcall cl-unicode-reader cp)))
                                     (and name (intern (substitute-if #\- (lambda (c) (member c '(#\Space #\_)))
                                                                      (string-upcase name))
                                                       :keyword))))
                          collect cp)))
    (ok (null misses) (format nil "mismatches at ~s" (subseq misses 0 (min 10 (length misses)))))))

(deftest-parametrize binary-properties-match-cl-unicode
    ((property name)
     (:alphabetic "Alphabetic")
     (:white-space "White_Space")
     (:lowercase "Lowercase")
     (:uppercase "Uppercase")
     (:hex-digit "Hex_Digit")
     (:xid-continue "XID_Continue")
     (:ideographic "Ideographic")
     (:extended-pictographic "Extended_Pictographic")
     (:id-start "ID_Start")
     (:dash "Dash"))
  (let ((misses (loop for cp from 0 below #x110000 by 13
                      unless (<= #xD800 cp #xDFFF)
                        unless (eq (binary-property-p cp property)
                                   (and (cl-unicode:has-property cp name) t))
                          collect cp)))
    (ok (null misses) (format nil "~s mismatches at ~s" property (subseq misses 0 (min 10 (length misses)))))))

(deftest property-look-ups-do-not-cons
  (let ((bytes (%consed (lambda ()
                          (dotimes (i 10000)
                            (alphabetic-p (+ #x400 (mod i 512)))
                            (general-category (+ #x400 (mod i 512))))))))
    (when bytes
      ;; Parsing the property name per call costs ~300 B.
      (ok (< bytes (* 20 10000)) (format nil "~d B for 10000 look-ups" bytes)))))

;;; cl-unicode 0.2.0 (Unicode 18.0.0): emoji data, UTS #46 rev 33 STD3 rules.

(deftest emoji-properties
  (ok (member :emoji (backend-capabilities (default-unicode-backend))))
  (ok (extended-pictographic-p (code-char #x1F600)))
  (ok (extended-pictographic-p (code-char #xA9)))
  (ok (not (extended-pictographic-p #\A)))
  (ok (emoji-p (code-char #x1F600)))
  (ok (emoji-p #\#))
  (ok (not (emoji-p #\A)))
  (ok (emoji-presentation-p (code-char #x231A)))
  (ok (not (emoji-presentation-p #\#))))

(deftest-parametrize predicates-return-booleans
    ((predicate code expected)
     (#'extended-pictographic-p #x1F600 t)
     (#'emoji-p #x23 t)
     (#'emoji-presentation-p #x231A t)
     (#'alphabetic-p #x41 t)
     (#'whitespace-p #x20 t)
     (#'emoji-p #x41 nil))
  (ok (eq (funcall predicate (code-char code)) expected)
      (format nil "~a U+~4,'0X" predicate code)))

;;; UTS #18 Annex C blank = \p{gc=Space_Separator} + U+0009 (#26).
;;; ICU 79.1 (cl-stack-icu 79.1.2) u_hasBinaryProperty UCHAR_POSIX_BLANK, all of 0..10FFFF:
;;;   (loop for cp to #x10FFFF when (plusp (cl-stack-icu:u-has-binary-property cp p)) collect cp)
(defparameter *posix-blank-icu*
  '(#x0009 #x0020 #x00A0 #x1680 #x2000 #x2001 #x2002 #x2003 #x2004 #x2005 #x2006
    #x2007 #x2008 #x2009 #x200A #x202F #x205F #x3000))

(deftest-parametrize posix-blank
    ((code expected)
     (#x20 t)
     (#x09 t)
     (#xA0 t)
     (#x3000 t)
     (#x0A nil)
     (#x41 nil)
     (#x2028 nil)
     (#x200B nil)
     (#x180E nil))
  (ok (eq (blank-p (code-char code)) expected) (format nil "U+~4,'0X" code)))

(deftest posix-blank-icu-parity
  (let ((misses (loop for cp from 0 below #x110000
                      unless (<= #xD800 cp #xDFFF)
                        unless (eq (blank-p cp)
                                   (and (member cp *posix-blank-icu*) t))
                          collect cp)))
    (ok (null misses) (format nil "~d mismatches, first ~s" (length misses)
                              (subseq misses 0 (min 10 (length misses)))))))

;;; XID_Start / XID_Continue / ID_* / Default_Ignorable_Code_Point vs ICU over the
;;; whole code space (#30). Frozen in tests/fixtures/property-icu.sexp
;;; (generator: tests/fixtures/gen-property-icu.lisp).
(defun %property-icu-rows ()
  (with-open-file (in (asdf:system-relative-pathname
                       "unicode-backend-cl-unicode/tests"
                       "tests/fixtures/property-icu.sexp"))
    (with-standard-io-syntax (read in))))

(deftest property-icu-parity
  (let ((rows (%property-icu-rows)))
    (ok (>= (length rows) 5))
    (loop for (property . ranges) in rows
          for expected = (make-array #x110000 :element-type 'bit :initial-element 0)
          do (loop for (from . to) in ranges
                   do (fill expected 1 :start from :end (1+ to)))
             (let ((misses (loop for cp from 0 below #x110000
                                 unless (<= #xD800 cp #xDFFF)
                                   unless (eq (binary-property-p cp property)
                                              (= 1 (sbit expected cp)))
                                     collect cp)))
               (format t "~&~(~a~) vs ICU: ~d of ~d scalar values agree~%"
                       property (- (- #x110000 #x800) (length misses)) (- #x110000 #x800))
               (ok (null misses)
                   (format nil "~(~a~): ~d mismatches, first ~{U+~4,'0X~^ ~}"
                           property (length misses)
                           (subseq misses 0 (min 10 (length misses)))))))))

(deftest unicode-18-data
  (ok (eq (script (code-char #x10D40)) :garay))
  (ok (search "SHAKING FACE" (unicode-name (code-char #x1FAE8))))
  (ok (string= (downcase (%s #x1C89)) (%s #x1C8A))))

(deftest-parametrize titlecase-zwj-sequences
    ((input expected)
     ;; WB3c: ZWJ × Extended_Pictographic keeps the sequence in one word
     ((%s #x1F469 #x200D #x1F680 #x20 #x6F #x6B) (%s #x1F469 #x200D #x1F680 #x20 #x4F #x6B))
     ((%s #x61 #x200D #x2764 #x62) (%s #x41 #x200D #x2764 #x42)))
  (ok (string= (titlecase input) expected) input))

(deftest-parametrize idna-std3-rules
    ((name ascii-std3 ascii-no-std3)
     ("a_b.com" nil "a_b.com")
     ((%s #x61 #xFF3F #x62 #x2E #x63 #x6F #x6D) nil "a_b.com")
     ((%s #x2474 #x2E #x63 #x6F #x6D) nil "(1).com")
     ("A-B.com" "a-b.com" "a-b.com")
     ("bücher.de" "xn--bcher-kva.de" "xn--bcher-kva.de"))
  (if ascii-std3
      (ok (string= (idna-name-to-ascii name :options '(:std3)) ascii-std3) name)
      (ok (signals (idna-name-to-ascii name :options '(:std3)) 'unicode-idna-error) name))
  (ok (string= (idna-name-to-ascii name) ascii-no-std3)
      (format nil "~a default" name)))

;;; #34: Punycode and UTS #46 checks missing from the cl-idna 0.1.0 port.

(deftest-parametrize idna-bad-a-labels
    ((name)
     ("xn--0")
     ("xn--a-.com")
     ("xn--.com")
     ("xn--zzzzzzzzzzzzzzzzzzzzzzzzzz"))
  (ok (signals (idna-name-to-unicode name) 'unicode-idna-error) name)
  (ok (signals (idna-name-to-ascii name) 'unicode-idna-error) name))

(deftest idna-a-label-decode
  (ok (string= (idna-name-to-unicode "xn--mnchen-3ya.de") "münchen.de"))
  (ok (string= (idna-name-to-ascii "München.de") "xn--mnchen-3ya.de")))

(deftest idna-bidi-and-joiners
  ;; B1-B6 (RFC 5893) and CONTEXTJ (RFC 5892 A.1, A.2) are opt-in
  (let ((mixed (%s #x5D0 #x61 #x2E #x63 #x6F #x6D))
        (zwj (%s #x61 #x200D #x62)))
    (ok (signals (idna-name-to-ascii mixed :options '(:check-bidi)) 'unicode-idna-error))
    (ok (stringp (idna-name-to-ascii mixed)))
    (ok (signals (idna-name-to-ascii zwj :options '(:check-contextj)) 'unicode-idna-error))
    (ok (stringp (idna-name-to-ascii zwj)))
    ;; ZWNJ after a virama is allowed
    (ok (stringp (idna-name-to-ascii (%s #x936 #x94D #x200C #x930 #x2E #x63 #x6F #x6D)
                                     :options '(:check-contextj))))))

(deftest idna-verify-dns-length
  (let ((long (make-string 64 :initial-element #\a)))
    (ok (string= (idna-name-to-ascii long) long))
    (ok (signals (idna-name-to-ascii long :options '(:verify-dns-length))
                 'unicode-idna-error))
    (ok (signals (idna-name-to-ascii "a..b" :options '(:verify-dns-length))
                 'unicode-idna-error))
    (ok (signals (idna-name-to-unicode "a..b" :options '(:verify-dns-length))
                 'unicode-idna-error))))

(deftest idna-error-restarts
  ;; CONTINUE returns the UTS #46 result despite the errors; USE-VALUE a chosen one
  (ok (string= (handler-bind ((unicode-idna-error #'continue))
                 (idna-name-to-ascii "a_b.com" :options '(:std3)))
               "a_b.com"))
  (ok (string= (handler-bind ((unicode-idna-error (lambda (c) (use-value "x" c))))
                 (idna-name-to-unicode "xn--0"))
               "x"))
  (let ((c (handler-case (idna-name-to-ascii "a_b.com" :options '(:std3))
             (unicode-idna-error (c) c))))
    (ok (search "U1" (unicode-error-message c)))))

(deftest-parametrize idna-map-signals-disallowed
    ((input std3 kept)
     ;; as 0.2.x and the ICU backends: disallowed code points signal
     ((%s #x41 #xFFFF) nil (%s #x61 #xFFFF))
     ((%s #x61 #x2488 #x63) nil (%s #x61 #x2488 #x63))
     ;; :std3: ASCII other than a-z 0-9 - . in the result signals
     ("a/b" t "a/b")
     ("b@c.org" t "b@c.org")
     ("ex ample" t "ex ample")
     ("$" t "$")
     ((%s #x2474) t "(1)")
     ((%s #x61 #xFF3F #x62) t "a_b"))
  (ok (signals (idna-map input :std3 std3) 'unicode-idna-error) input)
  ;; CONTINUE keeps the code point: UTS #46 rev 33 step 1
  (ok (string= (handler-bind ((unicode-idna-error #'continue))
                 (idna-map input :std3 std3))
               kept)
      input))

(deftest-parametrize idna-map-valid
    ((input options expected)
     ("a/b" () "a/b")
     ("b@c.org" () "b@c.org")
     ((%s #x2474) () "(1)")
     ("A-B.Com" '(:std3 t) "a-b.com")
     ((%s #x62 #xFC #x3002 #x64 #x65) '(:std3 t) (%s #x62 #xFC #x2E #x64 #x65))
     ((%s #x1E9E) '(:transitional t) "ss")
     ((%s #xDF) () (%s #xDF)))
  (ok (string= (apply #'idna-map input options) expected) input))

;;; #16: UTS #46 conformance, IdnaTestV2.txt 18.0.0 (tests/fixtures/), every
;;; line, toUnicode / toAsciiN / toAsciiT, every check on. The protocol has
;;; no status-code reader, so a line agrees when the error / no-error status
;;; and the output (through CONTINUE on error) both match.

(defun %idna-test-file ()
  (asdf:system-relative-pathname "unicode-backend-cl-unicode/tests"
                                 "tests/fixtures/IdnaTestV2-18.0.0.txt"))

(defun %unescape (string)
  "Expand the \\uXXXX and \\x{X…} escapes of IdnaTestV2.txt. NIL when the
Lisp has no character for one (CCL: surrogate code points)."
  (flet ((escaped (start end)
           (or (code-char (parse-integer string :start start :end end :radix 16))
               (return-from %unescape nil))))
    (with-output-to-string (out)
      (loop with i = 0
            with n = (length string)
            while (< i n)
            do (let ((c (char string i))
                     (next (and (< (1+ i) n) (char string (1+ i)))))
                 (cond ((and (char= c #\\) (eql next #\u))
                        (write-char (escaped (+ i 2) (+ i 6)) out)
                        (incf i 6))
                       ((and (char= c #\\) (eql next #\x))
                        (let ((close (position #\} string :start i)))
                          (write-char (escaped (+ i 3) close) out)
                          (setf i (1+ close))))
                       (t (write-char c out) (incf i))))))))

(defun %fields (line)
  (loop for start = 0 then (1+ pos)
        for pos = (position #\; line :start start)
        collect (string-trim '(#\Space #\Tab) (subseq line start pos))
        while pos))

(defun %value (field default)
  (cond ((string= field "") default)
        ((string= field "\"\"") "")
        (t (%unescape field))))

(defun %error-p (field default)
  "True when the status FIELD lists codes; DEFAULT when it is blank."
  (if (string= field "") default (not (string= field "[]"))))

(defun %idna-cases ()
  "Lists (line source to-unicode error-p to-ascii-n error-p to-ascii-t error-p)."
  (with-open-file (in (%idna-test-file) :external-format :utf-8)
    (loop for line = (read-line in nil)
          for number from 1
          while line
          unless (or (string= (string-trim '(#\Space #\Tab) line) "")
                     (char= (char line 0) #\#))
            collect (destructuring-bind (c1 c2 c3 c4 c5 c6 c7)
                        (%fields (subseq line 0 (position #\# line)))
                      (let* ((source (%value c1 ""))
                             (u (%value c2 source))
                             (u-error (%error-p c3 nil))
                             (n (%value c4 u))
                             (n-error (%error-p c5 u-error))
                             (tr (%value c6 n))
                             (t-error (%error-p c7 n-error)))
                        (list number source u u-error n n-error tr t-error))))))

(defun %run-idna (function source options)
  "Values: the output (CONTINUE's on error, NIL without that restart) and error-p."
  (let ((error-p nil))
    (values (handler-case
                (handler-bind ((unicode-idna-error
                                 (lambda (c)
                                   (setf error-p t)
                                   (when (find-restart 'continue c)
                                     (continue c)))))
                  (funcall function source :options options))
              (unicode-idna-error () nil))
            error-p)))

(defun %idna-conformance (name function options output error-p-of)
  "Values: agreeing lines, lines run, lines skipped (a string the Lisp cannot
hold, as the file allows). Prints the counts and the first failures."
  (let ((total 0) (agree 0) (status 0) (skipped 0) (failures '()))
    (dolist (case (%idna-cases))
      (if (or (null (second case)) (null (funcall output case)))
          (incf skipped)
          (multiple-value-bind (out error-p)
              (%run-idna function (second case) options)
            (incf total)
            (when (eq error-p (funcall error-p-of case))
              (incf status))
            (if (and (eq error-p (funcall error-p-of case))
                     (equal out (funcall output case)))
                (incf agree)
                (push (list (first case) out error-p) failures)))))
    (format t "~&~A: ~D of ~D lines agree (error status agrees on ~D, ~D skipped)~%"
            name agree total status skipped)
    (loop for f in (reverse failures) repeat 5
          do (format t "  line ~{~S~^ ~}~%" f))
    (values agree total skipped)))

(deftest idna-test-v2-to-unicode
  (multiple-value-bind (agree total skipped)
      (%idna-conformance "toUnicode" #'idna-name-to-unicode
                         '(:std3 :check-bidi :check-contextj :verify-dns-length)
                         #'third #'fourth)
    (ok (= 6396 (+ total skipped)))
    (ok (or (zerop skipped) (null (code-char #xD800))) "skips only without surrogates")
    (ok (= total agree))))

(deftest idna-test-v2-to-ascii-n
  (multiple-value-bind (agree total skipped)
      (%idna-conformance "toAsciiN" #'idna-name-to-ascii
                         '(:std3 :check-bidi :check-contextj :verify-dns-length)
                         #'fifth #'sixth)
    (ok (= 6396 (+ total skipped)))
    (ok (or (zerop skipped) (null (code-char #xD800))) "skips only without surrogates")
    (ok (= total agree))))

(deftest idna-test-v2-to-ascii-t
  (multiple-value-bind (agree total skipped)
      (%idna-conformance "toAsciiT" #'idna-name-to-ascii
                         '(:std3 :check-bidi :check-contextj :verify-dns-length :transitional)
                         #'seventh #'eighth)
    (ok (= 6396 (+ total skipped)))
    (ok (or (zerop skipped) (null (code-char #xD800))) "skips only without surrogates")
    (ok (= total agree))))
