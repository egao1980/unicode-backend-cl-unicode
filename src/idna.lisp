(in-package #:unicode-backend-cl-unicode)

;;; UTS #46 by cl-idna 0.2.0, which passes every line of IdnaTestV2.txt
;;; 18.0.0. This file maps the protocol's option keywords onto it and its
;;; IDNA-ERROR onto UNICODE-IDNA-ERROR.
;;;
;;; Options: :transitional, :no-std3, :no-check-hyphens, :no-check-bidi,
;;; :no-check-joiners, :verify-dns-length (A4_1 / A4_2, and X4_2 for an
;;; empty label; off by default, so "a..b" passes as before).

(defun %idna-arguments (options)
  "Pass explicit booleans to cl-idna. Its validation defaults differ from ICU."
  (flet ((enabled (option) (not (null (member option options)))))
    (list :transitional-processing-p (enabled :transitional)
          :use-std3-ascii-rules-p (enabled :std3)
          :check-hyphens-p (not (enabled :no-check-hyphens))
          :check-bidi-p (enabled :check-bidi)
          :check-joiners-p (enabled :check-contextj))))

(defun %verify-dns-length-p (options)
  (and (member :verify-dns-length options) t))

(defun %call-idna (function name options &rest arguments)
  "Call cl-idna FUNCTION on NAME; its IDNA-ERROR becomes UNICODE-IDNA-ERROR.
Restarts: CONTINUE returns the UTS #46 result despite the errors, USE-VALUE
returns the value given."
  (handler-bind ((cl-idna:idna-error
                   (lambda (condition)
                     (let ((codes (cl-idna:idna-error-codes condition)))
                       ;; X4_2 (empty label) belongs to VerifyDnsLength
                       (unless (or (%verify-dns-length-p options)
                                   (remove :x4_2 codes))
                         (continue condition))
                       (restart-case
                           (error 'unicode-idna-error
                                  :message (princ-to-string condition))
                         (continue ()
                           :report "Return the UTS #46 result despite the errors."
                           (continue condition))
                         (use-value (value)
                           :report "Return a value of your choice."
                           :interactive (lambda ()
                                          (format *query-io* "~&Value: ")
                                          (list (eval (read *query-io*))))
                           (use-value value condition)))))))
    (apply function name (append arguments (%idna-arguments options)))))

(defun %idna-allowed-p (code-point)
  "Has CODE-POINT a UTS #46 status other than disallowed?"
  (member (car (cl-unicode:idna-mapping code-point))
          (load-time-value
           (mapcar #'cl-unicode:property-symbol '("valid" "mapped" "deviation" "ignored")))))

(defun %std3-char-p (char)
  "UseSTD3ASCIIRules on a mapped name: ASCII must be a-z, 0-9, hyphen or full stop."
  (or (char<= #\a char #\z)
      (char<= #\0 char #\9)
      (char= char #\-)
      (char= char #\.)
      (>= (char-code char) 128)))

(defun %idna-map-error (string code-point format-control)
  "Signal UNICODE-IDNA-ERROR about CODE-POINT of STRING. Restart CONTINUE keeps it."
  (restart-case
      (error 'unicode-idna-error
             :code-point code-point
             :message (format nil "~? in ~s" format-control (list code-point) string))
    (continue ()
      :report "Keep the code point (UTS #46 revision 33 step 1)."
      nil)))

(defmethod backend-idna-map ((backend cl-unicode-backend) string &key std3 transitional)
  "UTS #46 step 1, as the ICU backends answer: a disallowed code point signals
UNICODE-IDNA-ERROR, and with STD3 so does ASCII other than a-z, 0-9, hyphen
and full stop in the result. Restart CONTINUE keeps the code point and goes on."
  (declare (ignore backend))
  (loop for char across string
        unless (%idna-allowed-p (char-code char))
          do (%idna-map-error string (char-code char) "disallowed code point U+~4,'0X"))
  (let ((mapped (cl-idna:idna-map string :transitional-processing-p transitional)))
    (when std3
      (loop for char across mapped
            unless (%std3-char-p char)
              do (%idna-map-error mapped (char-code char)
                                  "U+~4,'0X not allowed by STD3 rules")))
    mapped))

(defmethod backend-idna-name-to-ascii ((backend cl-unicode-backend) name &key options)
  (declare (ignore backend))
  (%call-idna #'cl-idna:to-ascii name options
              :verify-dns-length-p (%verify-dns-length-p options)))

(defmethod backend-idna-name-to-unicode ((backend cl-unicode-backend) name &key options)
  (declare (ignore backend))
  (%call-idna #'cl-idna:to-unicode name options))

(defmethod backend-idna-label-to-ascii ((backend cl-unicode-backend) label &key options)
  (backend-idna-name-to-ascii backend label :options options))

(defmethod backend-idna-label-to-unicode ((backend cl-unicode-backend) label &key options)
  (backend-idna-name-to-unicode backend label :options options))
