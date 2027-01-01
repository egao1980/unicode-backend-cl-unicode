(in-package #:unicode-backend-cl-unicode)

;;; UAX #29 extended grapheme clusters (Unicode 18.0.0), in one pass over the text.

(defun %grapheme-class (code)
  "Grapheme_Cluster_Break of CODE as a keyword, with what GB9c and GB11 ask for
split off: :consonant, :linking-letter (a Linker that is no mark) and
:pictographic from :other; :linker and :mark (no part of an Indic conjunct) from
:extend."
  (if (<= #x20 code #x7E)
      :other
      (let ((class (%gcb-keyword code)))
        (case class
          (:other (case (%incb-keyword code)
                    (:consonant :consonant)
                    (:linker :linking-letter)
                    (t (if (cl-unicode:extended-pictographic-p code) :pictographic :other))))
          (:extend (case (%incb-keyword code)
                     (:linker :linker)
                     (:extend :extend)
                     (t :mark)))
          (t class)))))

(defun %grapheme-break-p (previous class flag-open emoji linked)
  "GB3–GB999: is there a boundary between characters of the classes PREVIOUS and
CLASS? The rest is what came before: an unpaired Regional_Indicator at the end
(FLAG-OPEN), the state of %NEXT-EMOJI, and a Linker with its marks (LINKED)."
  (case class
    (:lf (not (eq previous :cr)))                              ; GB3, GB5
    ((:cr :control) t)                                         ; GB5
    (t
     (case previous
       ((:cr :lf :control) t)                                  ; GB4
       (:prepend nil)                                          ; GB9b
       (t
        (case class
          ((:extend :linker :mark :zwj :spacingmark) nil)      ; GB9, GB9a
          (:regional-indicator (not flag-open))                ; GB12, GB13
          (:consonant (not linked))                            ; GB9c
          (:pictographic (not (eq emoji :joined)))             ; GB11
          ((:l :lv :lvt) (not (eq previous :l)))               ; GB6
          (:v (not (member previous '(:l :lv :v))))            ; GB6, GB7
          (:t (not (member previous '(:lv :v :lvt :t))))       ; GB7, GB8
          (t t)))))))                                          ; GB999

(defun %next-emoji (emoji class)
  "GB11, \\p{ExtPict} Extend* ZWJ: :open after the first two, :joined after all."
  (case class
    (:pictographic :open)
    ((:extend :linker :mark) (and (eq emoji :open) :open))
    (:zwj (and (eq emoji :open) :joined))))

(defun %next-linked (linked class)
  "GB9c, Linker Extend* before a consonant. Since Unicode 18 no consonant has to
come before the linker."
  (case class
    ((:linker :linking-letter) t)
    ((:extend :zwj) linked)))

(defun %grapheme-boundaries (string)
  "Grapheme cluster boundaries of STRING, from 0 to its length, as a list."
  (let ((end (length string))
        (boundaries '())
        (index 0)
        (previous nil) (flag-open nil) (emoji nil) (linked nil))
    (loop while (< index end)
          do (multiple-value-bind (code next) (%code-point-at string index)
               (let ((class (%grapheme-class code)))
                 (when (or (null previous)
                           (%grapheme-break-p previous class flag-open emoji linked))
                   (push index boundaries))
                 (setf flag-open (and (eq class :regional-indicator) (not flag-open))
                       emoji (%next-emoji emoji class)
                       linked (%next-linked linked class)
                       previous class
                       index next))))
    (nreverse (cons end boundaries))))
