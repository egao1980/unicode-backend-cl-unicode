(in-package #:unicode-backend-cl-unicode)

;;; UAX #29 word boundaries over cl-unicode's Word_Break and
;;; Extended_Pictographic (cl-unicode >= 0.2.0). Used by titlecase.

(defparameter *ascii-word-breaks*
  (coerce (loop for code below 128 collect (%wb-keyword code)) 'simple-vector)
  "Word_Break of the ASCII characters: most of most texts, and a tenth of the
time of a table look-up on a Lisp that interprets.")

(defun %wb (code)
  (if (< code 128)
      (svref *ascii-word-breaks* code)
      (%wb-keyword code)))

(defun %wb-ignorable-p (wb)
  (member wb '(:extend :format :zwj)))

(defun %ahletter-p (wb)
  (member wb '(:aletter :hebrew-letter)))

(defun %midnumletq-p (wb)
  (member wb '(:midnumlet :single-quote)))

(defun %wb-newline-p (wb)
  (member wb '(:newline :cr :lf)))

(defun %wb-after (string index)
  "Word_Break of the first non-ignorable character of STRING from INDEX (WB4), or NIL."
  (loop while (< index (length string))
        do (multiple-value-bind (code next) (%code-point-at string index)
             (let ((class (%wb code)))
               (unless (%wb-ignorable-p class)
                 (return class))
               (setf index next)))))

(defun %word-break-p (a2 a b after flag-open)
  "WB5–WB999: is there a boundary between characters of the classes A and B? A2 is
the class before A, all with ignorable characters skipped (WB4). AFTER is a
function of no arguments: the class after B. FLAG-OPEN: an unpaired
Regional_Indicator ends at A."
  (case b
    ((:aletter :hebrew-letter)
     (not (or (%ahletter-p a)                                    ; WB5
              (and (or (eq a :midletter) (%midnumletq-p a))      ; WB7
                   (%ahletter-p a2))
              (and (eq a :double-quote)                          ; WB7c
                   (eq a2 :hebrew-letter)
                   (eq b :hebrew-letter))
              (member a '(:numeric :extendnumlet)))))            ; WB10, WB13b
    (:numeric
     (not (or (member a '(:numeric :extendnumlet))               ; WB8, WB13b
              (%ahletter-p a)                                    ; WB9
              (and (or (eq a :midnum) (%midnumletq-p a))         ; WB11
                   (eq a2 :numeric)))))
    (:katakana
     (not (member a '(:katakana :extendnumlet))))                ; WB13, WB13b
    (:extendnumlet
     (not (or (%ahletter-p a)                                    ; WB13a
              (member a '(:numeric :katakana :extendnumlet)))))
    (:regional-indicator
     (not flag-open))                                            ; WB15, WB16
    ((:midletter :midnum :midnumlet :single-quote :double-quote)
     (not (or (and (eq a :hebrew-letter) (eq b :single-quote))   ; WB7a
              (and (%ahletter-p a)                               ; WB6
                   (or (eq b :midletter) (%midnumletq-p b))
                   (%ahletter-p (funcall after)))
              (and (eq a :hebrew-letter) (eq b :double-quote)    ; WB7b
                   (eq (funcall after) :hebrew-letter))
              (and (eq a :numeric)                               ; WB12
                   (or (eq b :midnum) (%midnumletq-p b))
                   (eq (funcall after) :numeric)))))
    (t t)))                                                      ; WB999

(defun %word-boundaries (string)
  "Word boundaries of STRING, from 0 to its length, as a list."
  (let ((end (length string))
        (boundaries '())
        (index 0)
        (previous nil)                  ; the class just before INDEX
        (a2 nil) (a nil)                ; the last two, ignorable ones skipped
        (flag-open nil))
    (loop while (< index end)
          do (multiple-value-bind (code next) (%code-point-at string index)
               (let* ((b (%wb code))
                      (ignorable (%wb-ignorable-p b))
                      (start (or (null previous) (%wb-newline-p previous))))
                 (when (cond (start
                              (not (and (eq previous :cr) (eq b :lf))))       ; WB1, WB3, WB3a
                             ((%wb-newline-p b) t)                            ; WB3b
                             (ignorable nil)                                  ; WB4
                             ((and (eq previous :zwj)
                                   (cl-unicode:extended-pictographic-p code)) nil)      ; WB3c
                             ((eq b :wsegspace) (not (eq previous b)))        ; WB3d
                             (t (%word-break-p a2 a b
                                               (lambda () (%wb-after string next))
                                               flag-open)))
                   (push index boundaries))
                 (unless (and ignorable (not start))
                   (setf flag-open (and (eq b :regional-indicator) (not flag-open))
                         a2 a
                         a b))
                 (setf previous b
                       index next))))
    (nreverse (cons end boundaries))))
