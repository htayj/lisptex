(in-package :lisptex.nodes.tests)

(defclass log-printer (printer)
  ((octets :initform (make-string-output-stream) :reader log-octets)
   (offset :initform 0 :accessor log-offset)
   (new-line-char :initarg :new-line-char :initform -1 :reader log-new-line-char)
   (line-length :initform 79 :reader log-line-length))
  (:documentation "print_char, tprint and print_ln of LuaTeX's log file, octet by octet."))

(defparameter *fonts*
  '((0 "nullfont" "nullfont" 0 0)
    (1 "cmr10" "ten" 655360 655360)
    (2 "cmr10" "twelve" 786432 655360)
    (3 "anonymous" nil 327680 327680))
  "The fonts *FONT-SETUP* loads.")

(defparameter *font-setup* "\\font\\ten=cmr10 \\font\\twelve=cmr10 at 12pt
\\directlua{assert(font.define{name='anonymous',size=327680,designsize=327680,characters={}}==3)}
")

(defmethod describe-font ((printer log-printer) font)
  (values-list (rest (assoc font *fonts*))))

(defun log-break (printer)
  (write-char #\Newline (log-octets printer))
  (setf (log-offset printer) 0))

(defun needs-wrapping-p (printer octet)
  (let ((room (- (log-line-length printer) (log-offset printer))))
    (cond ((>= octet #xf0) (<= room 4))
          ((>= octet #xe0) (<= room 3))
          ((>= octet #xc0) (<= room 2)))))

(defun log-char (printer octet)
  (let ((out (log-octets printer)))
    (cond ((= octet (log-new-line-char printer)) (log-break printer))
          (t
           (when (needs-wrapping-p printer octet) (log-break printer))
           (cond ((or (>= octet 32) (member octet '(9 10 13)))
                  (write-char (code-char octet) out))
                 (t
                  (when (>= (+ (log-offset printer) 2) (log-line-length printer))
                    (log-break printer))
                  (format out "^^~c" (code-char (+ octet 64)))
                  (incf (log-offset printer) 2)))
           (when (= (incf (log-offset printer)) (log-line-length printer))
             (log-break printer))))))

(defun utf-8-octets (code)
  "TeX's own encoder, which accepts surrogates."
  (flet ((continuation (position) (+ #x80 (ldb (byte 6 position) code))))
    (cond ((< code #x80) (list code))
          ((< code #x800) (list (+ #xc0 (ash code -6)) (continuation 0)))
          ((< code #x10000) (list (+ #xe0 (ash code -12)) (continuation 6) (continuation 0)))
          ((>= code #x110000) (list (- code #x110000)))
          (t (list (+ #xf0 (ash code -18)) (continuation 12) (continuation 6)
                   (continuation 0))))))

(defmethod put-code ((printer log-printer) code)
  (if (= code (log-new-line-char printer))
      (log-break printer)
      (dolist (octet (utf-8-octets code)) (log-char printer octet))))

(defmethod put-text ((printer log-printer) string)
  (loop for char across string
        for octet = (char-code char)
        do (cond ((= octet (log-new-line-char printer)) (log-break printer))
                 (t
                  (when (needs-wrapping-p printer octet) (log-break printer))
                  (write-char char (log-octets printer))
                  (let ((full (= (log-offset printer) (log-line-length printer))))
                    (incf (log-offset printer))
                    (when full (log-break printer)))))))

(defmethod put-line-break ((printer log-printer))
  (log-break printer))

(defmethod put-tokens ((printer log-printer) tokens)
  (when tokens (put-string printer tokens)))

(defun logged-box (head &rest initargs)
  (let ((printer (apply #'make-instance 'log-printer initargs)))
    (show-box printer head)
    (get-output-stream-string (log-octets printer))))
