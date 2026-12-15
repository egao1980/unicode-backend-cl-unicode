;;; Generator for titlecase-icu.sexp: ICU4C u_strToTitle (root, default word break)
;;; through unicode-backend-icu. Not part of any system.
;;;
;;; In an image with unicode-backend-icu loaded:
;;;   (load "tests/fixtures/gen-titlecase-icu.lisp")
;;;   (gen-titlecase-icu:write-fixture #p".../tests/fixtures/titlecase-icu.sexp" "ICU4C 78.3")

(defpackage #:gen-titlecase-icu
  (:use #:cl)
  (:export #:*inputs* #:write-fixture))

(in-package #:gen-titlecase-icu)

(defun s (&rest parts)
  "Concatenate strings and code points."
  (with-output-to-string (out)
    (dolist (p parts)
      (if (integerp p) (write-char (code-char p) out) (write-string p out)))))

(defparameter *inputs*
  (list
   ;; basics
   "abc def" "hello world" "HELLO WORLD" "hELLO wORLD" "" "a" " leading space"
   "multiple   spaces" (s "tab" 9 "separated") (s "line one" 10 "line two") (s "a" 13 10 "b")
   ;; apostrophes, mid-word punctuation (WB6/7, WB11/12)
   "don't stop" "O'NEIL" "l'amour" "rock'n'roll" (s "it" #x2019 "s fine")
   "e.g. this" "U.S.A. today" "a.b.c" "a:b" (s "mid" #xb7 "dle")
   "3.14 pi" "1,000.5 units" "1st place" "21st-century" "x-ray vision"
   "foo_bar baz" "_leading underscore" "foo.bar" "can't-won't" "123abc def" "abc123 DEF456"
   ;; punctuation and symbols
   "'quoted' words" "\"double\" quoted" "(parens) [brackets]" "#hashtag @user"
   "email@example.com" "http://example.com/path" "$100 dollars" (s #xa9 "copyright")
   (s #x2014 "dash") (s #x2c6 "abc") (s #xe000 "abc") (s #x2b0 "ello")
   ;; full mappings and special letters
   (s #xdf " stra" #xdf "e") (s #xfb01 "sh " #xfb02 "ow") (s #x1c6 "emal " #x1c5 " " #x1c4)
   (s #x130 "stanbul") (s #x149 "x") (s #x1f0 "x") "ijsland"
   ;; Greek, final sigma
   "ΟΔΟΣ ΑΣ" "σίσυφος" "ΣΑΣ." "ὈΔΥΣΣΕΎΣ" "ΆΣ ΣΑ" "Σ"
   ;; Cyrillic, Armenian
   "привет мир" "ПРИВЕТ МИР" (s #x587 "x")
   ;; combining marks
   (s "e" #x301 "clair") (s #x301 "abc") (s "a" #x301 #x301 "BC") (s "x" #x200d "YZ")
   ;; Hebrew, digits in other scripts
   "שלום abc" (s "a" #x5f4 "b") (s #x663 "abc")
   ;; CJK, Kana, Thai
   "日本語 text" "カタカナ abc" "ひらがなabc" "สวัสดี abc"
   ;; regional indicators, emoji
   (s #x1f1ef #x1f1f5 "abc") (s #x1f600 "hello") (s "a" #x200d #x1f600 "b")))

(defun write-fixture (path icu-note)
  "Write ((input expected) …) for *INPUTS* using the current unicode backend.
ICU-NOTE names the ICU build, e.g. \"ICU4C 78.1 (Homebrew)\"."
  (let ((rows (loop for in in *inputs*
                    collect (list in (unicode-protocol:titlecase in)))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (with-standard-io-syntax
          (format out ";;; ICU u_strToTitle (root) via unicode-backend-icu, ~a.~%" icu-note)
        (format out ";;; Generator: gen-titlecase-icu.lisp.~%")
        (format out "(~%")
        (dolist (r rows)
          (format out " ~s~%" r))
        (format out ")~%")))
    (length rows)))
