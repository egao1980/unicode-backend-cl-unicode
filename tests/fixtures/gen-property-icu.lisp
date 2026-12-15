;;; Generator for property-icu.sexp: ICU4C u_hasBinaryProperty over 0..10FFFF
;;; through cl-stack-icu. Not part of any system.
;;;
;;; In an image with cl-stack-icu loaded:
;;;   (load "tests/fixtures/gen-property-icu.lisp")
;;;   (gen-property-icu:write-fixture #p".../tests/fixtures/property-icu.sexp")

(defpackage #:gen-property-icu
  (:use #:cl)
  (:export #:*properties* #:write-fixture))

(in-package #:gen-property-icu)

(defparameter *properties*
  ;; protocol keyword, ICU UProperty (uchar.h)
  '((:xid-start 33)
    (:xid-continue 32)
    (:id-start 16)
    (:id-continue 15)
    (:default-ignorable-code-point 5))
  "Binary properties frozen in the fixture.")

(defun ranges (which)
  "Code point ranges ((from . to) ...) where ICU says WHICH holds."
  (let (ranges start)
    (loop for cp from 0 to #x110000
          for hit = (and (< cp #x110000)
                         (plusp (cl-stack-icu:u-has-binary-property cp which)))
          do (cond ((and hit (null start)) (setf start cp))
                   ((and (not hit) start)
                    (push (cons start (1- cp)) ranges)
                    (setf start nil))))
    (nreverse ranges)))

(defun write-fixture (path)
  "Write ((keyword (from . to) ...) ...) for *PROPERTIES*."
  (with-open-file (out path :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*print-base* 16) (*print-radix* t))
        (format out ";;; ICU u_hasBinaryProperty over 0..10FFFF, ICU4C ~a (cl-stack-icu).~%~
                     ;;; Generator: gen-property-icu.lisp. Rows: (property (from . to) ...).~%(~%"
                (cl-stack-icu:icu-version-string))
        (loop for (property which) in *properties*
              do (format out " (~s~{ ~s~})~%" property (ranges which)))
        (format out ")~%"))))
  path)
