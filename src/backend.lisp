(in-package #:unicode-backend-cl-unicode)

(defclass cl-unicode-backend (unicode-backend) ()
  (:documentation "unicode-protocol backend over cl-unicode."))

(defvar *cl-unicode-backend* nil)

(defmethod backend-capabilities ((backend cl-unicode-backend))
  '(:properties :normalize :casefold :idna :script :char-name :emoji :joining-type
    :breaks))

(defmethod backend-break-kinds ((backend cl-unicode-backend))
  '(:grapheme :word))

(defmethod backend-tier ((backend cl-unicode-backend))
  "Tier 3: pure Lisp, the last resort."
  :pure-lisp)

(defun use-cl-unicode-backend (&optional (backend (or *cl-unicode-backend*
                                                      (setf *cl-unicode-backend*
                                                            (make-instance 'cl-unicode-backend)))))
  "Set the cl-unicode backend as *UNICODE-BACKEND* explicitly, whatever else
is registered. Loading the system only registers it. Returns BACKEND."
  (use-unicode-backend backend)
  backend)

;;; Install on load
(register-unicode-backend (or *cl-unicode-backend*
                              (setf *cl-unicode-backend*
                                    (make-instance 'cl-unicode-backend))))
