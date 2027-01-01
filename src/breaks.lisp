(in-package #:unicode-backend-cl-unicode)

;;; Break iterator: the boundaries of the whole text are found when it is set,
;;; the iterator is a position among them. What it answers outside the text is
;;; what ICU's BreakIterator answers.

(defstruct (break-state (:constructor %make-break-state (boundaries))
                        (:conc-name %break-) (:copier nil) (:predicate nil))
  (boundaries #(0) :type simple-vector)
  (position 0 :type fixnum))

(defun %boundaries (kind text)
  (coerce (ecase kind
            (:grapheme (%grapheme-boundaries text))
            (:word (%word-boundaries text)))
          'simple-vector))

(defun %break-at (iterator position)
  "Move ITERATOR to the boundary number POSITION and answer it."
  (let ((state (break-raw iterator)))
    (svref (%break-boundaries state) (setf (%break-position state) position))))

(defun %break-last-position (iterator)
  (1- (length (%break-boundaries (break-raw iterator)))))

(defun %first-boundary-after (iterator offset)
  "The number of the first boundary after OFFSET, by bisection; the count of
boundaries when there is none."
  (let* ((boundaries (%break-boundaries (break-raw iterator)))
         (low 0)
         (high (length boundaries)))
    (loop while (< low high)
          do (let ((middle (ash (+ low high) -1)))
               (if (> (svref boundaries middle) offset)
                   (setf high middle)
                   (setf low (1+ middle)))))
    low))

(defmethod backend-make-break-iterator ((backend cl-unicode-backend) kind &key locale)
  (declare (ignore backend locale))
  (make-instance 'break-iterator :kind kind :raw (%make-break-state (vector 0))))

(defmethod backend-break-set-text ((backend cl-unicode-backend) iterator text)
  (declare (ignore backend))
  (setf (break-raw iterator)
        (%make-break-state (%boundaries (break-kind iterator) (string text))))
  iterator)

(defmethod backend-break-first ((backend cl-unicode-backend) iterator)
  (declare (ignore backend))
  (%break-at iterator 0))

(defmethod backend-break-last ((backend cl-unicode-backend) iterator)
  (declare (ignore backend))
  (%break-at iterator (%break-last-position iterator)))

(defmethod backend-break-current ((backend cl-unicode-backend) iterator)
  (declare (ignore backend))
  (%break-at iterator (%break-position (break-raw iterator))))

(defmethod backend-break-next ((backend cl-unicode-backend) iterator)
  (declare (ignore backend))
  (let ((position (%break-position (break-raw iterator))))
    (when (< position (%break-last-position iterator))
      (%break-at iterator (1+ position)))))

(defmethod backend-break-previous ((backend cl-unicode-backend) iterator)
  (declare (ignore backend))
  (let ((position (%break-position (break-raw iterator))))
    (when (plusp position)
      (%break-at iterator (1- position)))))

(defmethod backend-break-following ((backend cl-unicode-backend) iterator offset)
  (let ((position (%first-boundary-after iterator offset)))
    (cond ((<= position (%break-last-position iterator))
           (%break-at iterator position))
          (t (backend-break-last backend iterator)
             nil))))

(defmethod backend-break-preceding ((backend cl-unicode-backend) iterator offset)
  (let ((position (1- (%first-boundary-after iterator (1- offset)))))
    (cond ((minusp position)
           (backend-break-first backend iterator)
           nil)
          (t (%break-at iterator position)))))

(defmethod backend-break-is-boundary-p ((backend cl-unicode-backend) iterator offset)
  (eql offset (or (backend-break-following backend iterator (1- offset))
                  (backend-break-current backend iterator))))
