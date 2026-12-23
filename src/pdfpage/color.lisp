(in-package #:lisptex.pdfpage)

(defconstant +max-color-stacks+ 32768)

(sb-ext:defglobal *default-color* (ascii "0 g 0 G"))

(defun define-color-stack (w octets &key (mode :origin) page-start-p)
  "Allocate a color stack and return its number, or NIL when all 32768 are in use."
  (declare (type octets octets) (type literal-mode mode))
  (let ((stacks (page-writer-color-stacks w)))
    (when (< (length stacks) +max-color-stacks+)
      (vector-push-extend (make-color-stack mode (and page-start-p t)
                                            (make-color-level octets octets)
                                            (make-color-level octets octets))
                          stacks))))

(defun color-stack-count (w)
  (length (page-writer-color-stacks w)))

(defun active-level (w stack)
  (if (eq (page-writer-kind w) :page)
      (color-stack-page stack)
      (color-stack-form stack)))

;; LuaTeX leaves its output selector on the string pool after reading back an empty color.
(defun put-current-color (w stack level x y)
  (let ((color (color-level-current level)))
    (when (zerop (length color))
      (setf (page-writer-capturing-output-p w) t))
    (put-color-string w stack color x y)))

(defun put-color-string (w stack octets x y)
  (let ((string (take-string w octets)))
    (when (plusp (length string))
      (put-prepared-literal w string (color-stack-mode stack) x y))))

(defun put-color (w number action octets x y)
  "Perform a \\pdfextension colorstack ACTION. OCTETS matters for :set and :push only."
  (declare (type position-sp x y) (type octets octets))
  (if (>= number (color-stack-count w))
      (warn-user w "pdf backend" "color stack ~d is not initialized" number)
      (let* ((stack (aref (page-writer-color-stacks w) number))
             (level (active-level w stack)))
        (ecase action
          ((:set :push)
           (let ((string (take-string w octets)))
             (when (eq action :push)
               (push (color-level-current level) (color-level-saved level)))
             (setf (color-level-current level) string)
             (put-color-string w stack string x y)))
          (:pop
           (cond ((color-level-saved level)
                  (setf (color-level-current level) (pop (color-level-saved level)))
                  (put-current-color w stack level x y))
                 (t
                  (warn-user w "pdf backend" "pop empty color ~(~a~) stack ~d"
                             (page-writer-kind w) number)
                  (put-color-string w stack (empty-octets) x y))))
          (:current
           (put-current-color w stack level x y)))))
  nil)

(defun start-page-colors (w x y)
  (loop for stack across (page-writer-color-stacks w)
        for level = (color-stack-page stack)
        when (and (color-stack-page-start-p stack)
                  (not (equalp *default-color* (color-level-current level))))
          do (put-current-color w stack level x y)))
