(in-package #:unicode-backend-cl-unicode)

;;; UAX #29 word boundaries over cl-unicode's Word_Break and
;;; Extended_Pictographic (cl-unicode >= 0.2.0). Used by titlecase.

(defun %wb (code)
  "Word_Break of CODE as a keyword (:aletter, :extend, …); :other when unset."
  (or (%kw (cl-unicode:word-break code)) :other))

(defun %wb-ignorable-p (wb)
  (member wb '(:extend :format :zwj)))

(defun %ahletter-p (wb)
  (member wb '(:aletter :hebrew_letter)))

(defun %midnumletq-p (wb)
  (member wb '(:midnumlet :single_quote)))

(defun %word-break-props (string)
  (map 'simple-vector (lambda (c) (%wb (char-code c))) string))

(defun %ext-pict-flags (string)
  "Extended_Pictographic of each char of STRING (for WB3c)."
  (let ((test (load-time-value
               (cl-unicode:property-test "Extended_Pictographic" :errorp t))))
    (map 'simple-vector
         (lambda (c) (and (funcall test (char-code c)) t))
         string)))

(defun %wb-before (props i)
  "Index of the last non-ignorable char before I (WB4), or NIL."
  (loop for j downfrom (1- i) to 0
        unless (%wb-ignorable-p (svref props j)) return j))

(defun %wb-after (props i)
  "Index of the first non-ignorable char after I (WB4), or NIL."
  (loop for j from (1+ i) below (length props)
        unless (%wb-ignorable-p (svref props j)) return j))

(defun %wb-prop (props index)
  (and index (svref props index)))

(defun %ri-odd-run-p (props index)
  "True when an odd number of Regional_Indicator chars (WB4 skipped) ends at INDEX."
  (loop for j = index then (%wb-before props j)
        while (and j (eq (svref props j) :regional_indicator))
        count t into n
        finally (return (oddp n))))

(defun %word-boundary-p (props i &optional pict)
  "UAX #29 WB3–WB999: is there a word boundary between chars I-1 and I?"
  (let ((a (svref props (1- i)))
        (b (svref props i)))
    (cond
      ((and (eq a :cr) (eq b :lf)) nil)                                    ; WB3
      ((or (member a '(:newline :cr :lf)) (member b '(:newline :cr :lf))) t) ; WB3a/b
      ((and pict (eq a :zwj) (svref pict i)) nil)                         ; WB3c
      ((and (eq a :wsegspace) (eq b :wsegspace)) nil)                      ; WB3d
      ((%wb-ignorable-p b) nil)                                            ; WB4
      (t
       (let* ((ia (if (%wb-ignorable-p a)
                      (let ((j (%wb-before props i)))
                        (if (and j (not (member (svref props j) '(:newline :cr :lf))))
                            j
                            (1- i)))
                      (1- i)))
              (a (svref props ia))
              (a2 (%wb-prop props (%wb-before props ia)))
              (b2 (%wb-prop props (%wb-after props i))))
         (not
          (or (and (%ahletter-p a) (%ahletter-p b))                               ; WB5
              (and (%ahletter-p a) (or (eq b :midletter) (%midnumletq-p b))
                   (%ahletter-p b2))                                              ; WB6
              (and (%ahletter-p a2) (or (eq a :midletter) (%midnumletq-p a))
                   (%ahletter-p b))                                               ; WB7
              (and (eq a :hebrew_letter) (eq b :single_quote))                    ; WB7a
              (and (eq a :hebrew_letter) (eq b :double_quote)
                   (eq b2 :hebrew_letter))                                        ; WB7b
              (and (eq a2 :hebrew_letter) (eq a :double_quote)
                   (eq b :hebrew_letter))                                         ; WB7c
              (and (eq a :numeric) (eq b :numeric))                               ; WB8
              (and (%ahletter-p a) (eq b :numeric))                               ; WB9
              (and (eq a :numeric) (%ahletter-p b))                               ; WB10
              (and (eq a2 :numeric) (or (eq a :midnum) (%midnumletq-p a))
                   (eq b :numeric))                                               ; WB11
              (and (eq a :numeric) (or (eq b :midnum) (%midnumletq-p b))
                   (eq b2 :numeric))                                              ; WB12
              (and (eq a :katakana) (eq b :katakana))                             ; WB13
              (and (or (%ahletter-p a) (member a '(:numeric :katakana :extendnumlet)))
                   (eq b :extendnumlet))                                          ; WB13a
              (and (eq a :extendnumlet)
                   (or (%ahletter-p b) (member b '(:numeric :katakana))))         ; WB13b
              (and (eq b :regional_indicator)
                   (%ri-odd-run-p props ia)))))))))                               ; WB15/16

(defun %word-boundaries (string)
  "Word boundary offsets of STRING, from 0 to its length (UAX #29)."
  (let* ((props (%word-break-props string))
         (pict (%ext-pict-flags string))
         (n (length props)))
    (if (zerop n)
        (list 0)
        (append (list 0)
                (loop for i from 1 below n
                      when (%word-boundary-p props i pict) collect i)
                (list n)))))
