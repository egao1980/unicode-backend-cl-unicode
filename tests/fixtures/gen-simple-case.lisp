;;; Generator for simple-case-ucd.sexp: simple case mappings and case folding
;;; from the UCD files of the Unicode version SBCL 2.6.11 carries (18.0.0):
;;; https://www.unicode.org/Public/18.0.0/ucd/UnicodeData.txt
;;; https://www.unicode.org/Public/18.0.0/ucd/CaseFolding.txt
;;; Not part of any system.
;;;
;;;   (load "tests/fixtures/gen-simple-case.lisp")
;;;   (gen-simple-case:write-fixture #p".../UnicodeData.txt" #p".../CaseFolding.txt"
;;;                                  #p".../tests/fixtures/simple-case-ucd.sexp")

(defpackage #:gen-simple-case
  (:use #:cl)
  (:export #:write-fixture))

(in-package #:gen-simple-case)

(defun split (line char)
  (loop for start = 0 then (1+ end)
        for end = (position char line :start start)
        collect (string-trim " " (subseq line start end))
        while end))

(defun hex (string)
  (and (plusp (length string)) (parse-integer string :radix 16)))

(defun hex-list (string)
  (mapcar #'hex (remove "" (split string #\Space) :test #'string=)))

(defun read-lines (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          for body = (subseq line 0 (or (position #\# line) (length line)))
          when (find #\; body) collect body)))

(defun write-fixture (unicode-data case-folding path)
  "Rows (cp upper lower title fold-simple (fold-full ...)) for every code point
with a mapping other than itself. Ranges in UnicodeData (First/Last) carry no
case mappings, so single lines are enough."
  (let ((rows (make-hash-table)))
    (flet ((row (cp)
             (or (gethash cp rows)
                 (setf (gethash cp rows) (list cp cp cp cp cp (list cp))))))
      (dolist (line (read-lines unicode-data))
        (let* ((f (split line #\;))
               (cp (hex (first f)))
               (upper (hex (nth 12 f)))
               (lower (hex (nth 13 f)))
               (title (or (hex (nth 14 f)) upper)))
          (when (or upper lower title)
            (let ((r (row cp)))
              (when upper (setf (second r) upper))
              (when lower (setf (third r) lower))
              (when title (setf (fourth r) title))))))
      (dolist (line (read-lines case-folding))
        (destructuring-bind (code status mapping &rest ignore) (split line #\;)
          (declare (ignore ignore))
          (let ((r (row (hex code))))
            (cond ((member status '("C" "S") :test #'string=)
                   (setf (fifth r) (hex mapping))
                   (when (string= status "C")
                     (setf (sixth r) (hex-list mapping))))
                  ((string= status "F")
                   (setf (sixth r) (hex-list mapping))))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-base* 16) (*print-radix* t))
          (format out ";;; Simple case mappings (UnicodeData.txt 18.0.0) and case folding~%~
             ;;; (CaseFolding.txt 18.0.0: C+S simple, C+F full). Generator:~%~
             ;;; gen-simple-case.lisp. Rows: (cp upper lower title fold-simple (fold-full ...)).~%(~%")
          (dolist (cp (sort (loop for k being the hash-keys of rows collect k) #'<))
            (format out " ~s~%" (gethash cp rows)))
          (format out ")~%")))))
  path)
