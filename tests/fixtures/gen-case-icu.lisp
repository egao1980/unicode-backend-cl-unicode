;;; Generator for case-icu.sexp: ICU4C u_strToUpper / u_strToLower (root locale)
;;; through unicode-backend-icu. Not part of any system.
;;;
;;; In an image with unicode-backend-icu loaded:
;;;   (load "tests/fixtures/gen-case-icu.lisp")
;;;   (gen-case-icu:write-fixture #p".../tests/fixtures/case-icu.sexp" "ICU4C 79")

(defpackage #:gen-case-icu
  (:use #:cl)
  (:export #:*inputs* #:write-fixture))

(in-package #:gen-case-icu)

(defun s (&rest parts)
  "Concatenate strings and code points."
  (with-output-to-string (out)
    (dolist (p parts)
      (if (integerp p) (write-char (code-char p) out) (write-string p out)))))

(defun special-casing-chars ()
  "Every code point with an unconditional SpecialCasing entry (Unicode 16), one per row."
  (append
   (list #xdf #x130 #x149 #x1f0 #x390 #x3b0 #x587 #x1e96 #x1e97 #x1e98 #x1e99 #x1e9a
         #x1f50 #x1f52 #x1f54 #x1f56 #x1fb2 #x1fb3 #x1fb4 #x1fb6 #x1fb7 #x1fbc
         #x1fc2 #x1fc3 #x1fc4 #x1fc6 #x1fc7 #x1fcc #x1fd2 #x1fd3 #x1fd6 #x1fd7
         #x1fe2 #x1fe3 #x1fe4 #x1fe6 #x1fe7 #x1ff2 #x1ff3 #x1ff4 #x1ff6 #x1ff7 #x1ffc)
   (loop for c from #xfb00 to #xfb06 collect c)
   (loop for c from #xfb13 to #xfb17 collect c)
   (loop for c from #x1f80 to #x1faf collect c)))

(defparameter *inputs*
  (append
   (list
    ;; basics
    "" "a" "A" "abc def" "Hello World" "MiXeD 123 !?" (s "tab" 9 "x")
    ;; Latin full mappings
    (s "stra" #xdf "e") (s #xdf #xdf) (s #x1e9e) (s #xfb01 "sh " #xfb02 "ow") (s #xfb03 "x")
    (s #x130 "stanbul") (s "D" #x130 "YARBAKIR") (s "I" #x131 "i" #x130)
    (s #x149 "x") (s #x1f0 "x") (s #x1c4 #x1c5 #x1c6) (s #x1c7 #x1c8 #x1c9) (s #x1f1 #x1f2 #x1f3)
    (s "J" #x30c) (s #x212a #x212b #x2126)
    ;; Greek, Final_Sigma
    "ΟΔΟΣ" "ΟΔΟΣ ΑΣ" "Σ" "ΣΑΣ" "ΣΑΣ." "ΑΣ.Β" "ΑΣ'" "Α'Σ" "ΑΣ'Β" "ΑΣ1" "1Σ"
    "ΆΣ ΣΑ" "ὈΔΥΣΣΕΎΣ" "σίσυφος" "ΣΊΣΥΦΟΣ" (s "Α" #x301 "Σ") (s "ΑΣ" #x301)
    (s "Α" #xad "Σ") (s "ΑΣ" #xad "Β") (s "ΑΣ" #x200d) "ΑΣΣ" "Σ Σ" "aΣ" "Σa" "aΣb"
    (s "Α" #x3a3 "-" #x3a3) (s #x3c2) (s #x390 #x3b0) (s #x1fb3 #x1fbc #x1ff3)
    (s #x1f80 " " #x1f88) "ΐΰ" (s "α" #x345) (s "Α" #x345 "Σ")
    ;; Cyrillic, Armenian, Georgian, Cherokee, Deseret
    "привет мир" "ПРИВЕТ МИР" (s #x587 "x") (s #x10d0 #x10d1) (s #x1c90 #x1c91)
    (s #x13a0 #xab70) (s #x10400 #x10428)
    ;; combining marks, dotted i contexts (Lithuanian / Turkish tailoring not in root)
    (s "e" #x301 "clair") (s "I" #x307) (s "i" #x307) (s "J" #x301) (s #xcc #xcd #x128)
    ;; caseless scripts, symbols, emoji
    "日本語 text" "שלום abc" (s #x1f600 "abc") (s #x24b6 #x24d0) (s #x2160 #x2170)
    "email@EXAMPLE.com")
   (mapcar #'s (special-casing-chars))))

(defun write-fixture (path icu-note)
  "Write ((input upcase downcase) …) for *INPUTS* using the current unicode backend.
ICU-NOTE names the ICU build."
  (let ((rows (loop for in in *inputs*
                    collect (list in (unicode-protocol:upcase in)
                                  (unicode-protocol:downcase in)))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (with-standard-io-syntax
        (format out ";;; ICU u_strToUpper / u_strToLower (root) via unicode-backend-icu, ~a.~%"
                icu-note)
        (format out ";;; Generator: gen-case-icu.lisp. Rows: (input upcase downcase).~%")
        (format out "(~%")
        (dolist (r rows)
          (format out " ~s~%" r))
        (format out ")~%")))
    (length rows)))
