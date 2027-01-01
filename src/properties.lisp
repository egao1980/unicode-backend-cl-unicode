(in-package #:unicode-backend-cl-unicode)

(defun %property-alias (property)
  "Map protocol keyword → cl-unicode property name string."
  (case property
    (:alphabetic "Alphabetic")
    (:white-space "White_Space")
    (:lowercase "Lowercase")
    (:uppercase "Uppercase")
    (:hex-digit "Hex_Digit")
    (:id-start "ID_Start")
    (:id-continue "ID_Continue")
    (:xid-start "XID_Start")
    (:xid-continue "XID_Continue")
    (:ideographic "Ideographic")
    (:bidi-mirrored "Bidi_Mirrored")
    (:emoji "Emoji")
    (:emoji-presentation "Emoji_Presentation")
    (:extended-pictographic "Extended_Pictographic")
    (otherwise
     ;; :foo-bar → "Foo_Bar"
     (with-output-to-string (out)
       (let ((s (symbol-name property))
             (cap t))
         (loop for ch across s
               do (cond ((char= ch #\-)
                         (write-char #\_ out)
                         (setf cap t))
                        (cap
                         (write-char (char-upcase ch) out)
                         (setf cap nil))
                        (t (write-char (char-downcase ch) out)))))))))

(defun %posix-blank-p (code-point)
  "UTS #18 Annex C blank: \\p{gc=Space_Separator} plus U+0009 (ICU UCHAR_POSIX_BLANK).
POSIX blank is not a UCD property, so cl-unicode has no table for it (#26)."
  (or (= code-point 9)
      (eq (%general-category code-point) :zs)))

(defparameter *property-tests*
  (let ((table (make-hash-table :test 'eq)))
    (dolist (property '(:alphabetic :white-space :lowercase :uppercase :hex-digit
                        :id-start :id-continue :xid-start :xid-continue :ideographic
                        :bidi-mirrored :emoji :emoji-presentation :extended-pictographic))
      (let ((test (cl-unicode:property-test (%property-alias property))))
        (when test
          (setf (gethash property table) test))))
    (setf (gethash :posix-blank table) #'%posix-blank-p)
    table)
  "Protocol keyword → property test, resolved once at load (#21).
Built at load time and never written after.")

(defmethod backend-binary-property-p ((backend cl-unicode-backend) code-point property)
  (declare (ignore backend))
  (let ((test (gethash property *property-tests*)))
    (if test
        (and (funcall test code-point) t)
        (let ((name (%property-alias property)))
          (handler-case
              (and
               (or (cl-unicode:has-property code-point name)
                   (cl-unicode:has-binary-property code-point name)
                   ;; try without underscores e.g. Whitespace
                   (cl-unicode:has-property code-point (remove #\_ name)))
               t)
            (cl-unicode:unicode-error (e)
              (error 'unicode-unsupported
                     :code-point code-point
                     :capability :properties
                     :message (format nil "unicode-backend-cl-unicode has no binary property ~s: ~A"
                                      property e))))))))

(defmethod backend-int-property ((backend cl-unicode-backend) code-point property)
  (declare (ignore backend))
  (case property
    (:general-category (%general-category code-point))
    (:bidi-class (multiple-value-call #'%keyword-of *bidi-class-keywords*
                                      (cl-unicode:bidi-class code-point)))
    (:canonical-combining-class (cl-unicode:combining-class code-point))
    (:block (multiple-value-call #'%keyword-of *block-keywords*
                                 (cl-unicode:code-block code-point)))
    (:script (multiple-value-call #'%keyword-of *script-keywords*
                                  (cl-unicode:script code-point)))
    (:east-asian-width (%eaw-keyword code-point))
    (:joining-type (multiple-value-call #'%keyword-of *joining-type-keywords*
                                        (cl-unicode:joining-type code-point)))
    (:word-break (%wb-keyword code-point))
    (:grapheme-cluster-break (%gcb-keyword code-point))
    (:indic-conjunct-break (%incb-keyword code-point))
    (otherwise
     (error 'unicode-unsupported
            :code-point code-point
            :capability :properties
            :message (format nil "unicode-backend-cl-unicode has no int property ~s"
                             property)))))

(defmethod backend-script-extensions ((backend cl-unicode-backend) code-point)
  (list (backend-int-property backend code-point :script)))

(defmethod backend-char-name ((backend cl-unicode-backend) code-point &key (choice :unicode))
  (declare (ignore backend))
  (ecase choice
    (:unicode (cl-unicode:unicode-name code-point))
    (:alias nil)
    (:extended (or (cl-unicode:unicode-name code-point)
                   (cl-unicode:unicode1-name code-point)))))

(defmethod backend-lookup-name ((backend cl-unicode-backend) name)
  (declare (ignore backend))
  (cl-unicode:character-named name :want-code-point-p t))

(defmethod backend-numeric-value ((backend cl-unicode-backend) code-point)
  (declare (ignore backend))
  (cl-unicode:numeric-value code-point))

(defmethod backend-digit-value ((backend cl-unicode-backend) code-point &key (radix 10))
  (declare (ignore backend))
  (let ((v (cl-unicode:numeric-value code-point)))
    (when (and (integerp v) (< v radix))
      v)))

(defmethod backend-mirror-char ((backend cl-unicode-backend) code-point)
  (declare (ignore backend))
  (or (cl-unicode:bidi-mirroring-glyph code-point :want-code-point-p t)
      code-point))

(defmethod backend-age ((backend cl-unicode-backend) code-point)
  (declare (ignore backend))
  (cl-unicode:age code-point))

(defmethod backend-property-value-name ((backend cl-unicode-backend) property value &key short)
  (declare (ignore backend property short))
  (if (keywordp value)
      (string-downcase (symbol-name value))
      (princ-to-string value)))
