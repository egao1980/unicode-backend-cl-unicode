(in-package #:unicode-backend-cl-unicode)

;;; UTS #46 by cl-idna 0.2.0, which passes every line of IdnaTestV2.txt
;;; 18.0.0. This file maps the protocol's option keywords onto it and its
;;; IDNA-ERROR onto UNICODE-IDNA-ERROR.
;;;
;;; Options: :transitional, :no-std3, :no-check-hyphens, :no-check-bidi,
;;; :no-check-joiners, :verify-dns-length (A4_1 / A4_2, and X4_2 for an
;;; empty label; off by default, so "a..b" passes as before).

(defun %idna-arguments (options)
  "cl-idna keyword arguments for the protocol OPTIONS list."
  (list :transitional-processing-p (and (member :transitional options) t)
        :use-std3-ascii-rules-p (not (member :no-std3 options))
        :check-hyphens-p (not (member :no-check-hyphens options))
        :check-bidi-p (not (member :no-check-bidi options))
        :check-joiners-p (not (member :no-check-joiners options))))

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

(defmethod backend-idna-map ((backend cl-unicode-backend) string &key std3 transitional)
  "UTS #46 step 1. Since revision 33 STD3 is a validity check, so STD3 is
ignored here; disallowed code points are kept for validation to report."
  (declare (ignore backend std3))
  (cl-idna:idna-map string :transitional-processing-p transitional))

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
