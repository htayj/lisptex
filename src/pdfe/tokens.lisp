(in-package :lisptex.pdfe)

;;; The tokens of lpdfscannerlib.c. Characters are C chars: octets above 127 are negative, which
;;; makes them end tokens or the whole scan in most places.

(defconstant +most-operands+ 1000)

(defstruct (token (:constructor make-token (type &optional (value 0d0) string)))
  (type nil :type keyword)
  (value 0d0 :type double-float)
  (string nil :type (or null lua:octets)))

(defstruct (scanner (:constructor make-scanner (data &optional source sources)))
  "DATA is the text being scanned, that of the stream SOURCE if that is not NIL. SOURCES are the
streams after it."
  (data nil :type lua:octets)
  (position 0 :type (and fixnum unsigned-byte))
  (source nil :type (or null pdf:pp-stream))
  (sources '() :type list)
  (inline-image nil :type (member nil :data :end))
  (operands (make-array (+ +most-operands+ 2) :initial-element nil) :type simple-vector)
  (next 0 :type fixnum))

(defun next-source (scanner)
  (when (scanner-source scanner) (stop-reading (scanner-source scanner)))
  (setf (scanner-source scanner) (pop (scanner-sources scanner))
        (scanner-data scanner) (coerce (whole-stream (scanner-source scanner) t) 'lua:octets)
        (scanner-position scanner) 0))

(defun char-at (scanner)
  (let ((at (scanner-position scanner)) (data (scanner-data scanner)))
    (if (< at (length data))
        (let ((octet (aref data at))) (if (> octet 127) (- octet 256) octet))
        -1)))

(defun get-char (scanner)
  (let ((c (char-at scanner)))
    (when (< (scanner-position scanner) (length (scanner-data scanner)))
      (incf (scanner-position scanner)))
    (cond ((and (minusp c) (scanner-sources scanner)) (next-source scanner) (get-char scanner))
          (t c))))

(defun look-char (scanner)
  "The next character, which stays; but the first of the next stream is taken."
  (let ((c (char-at scanner)))
    (cond ((and (minusp c) (scanner-sources scanner)) (next-source scanner) (get-char scanner))
          (t c))))

(defun check-not-at-end (scanner what)
  "LuaTeX never returns when a string, name or image is not finished."
  (when (and (null (scanner-sources scanner))
             (>= (scanner-position scanner) (length (scanner-data scanner))))
    (raise "unfinished ~a in stream" what)))

(defun is (c characters) (and (>= c 0) (find (code-char c) characters) t))
(defun digit-p (c) (<= 48 c 57))

(defparameter *delimiters* (coerce '(#\Space #\Newline #\Return #\Tab #\/ #\[ #\( #\<) 'string))

(defun new-text () (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
(defun add-char (c text) (vector-push-extend (logand c 255) text))
(defun text-octets (text) (coerce text 'lua:octets))

(defun text-token (type text)
  (make-token type (float (length text) 1d0) (text-octets text)))

(defun parse-octal (scanner c)
  (let ((value (- c 48)))
    (loop repeat 2
          while (is (look-char scanner) "01234567")
          do (setf value (+ (* 8 value) (- (get-char scanner) 48))))
    value))

(defun parse-escape (scanner)
  (let ((c (get-char scanner)))
    (cond ((or (= c 10) (= c 13)) 0)
          ((is c "nrtbf") (ecase (code-char c) (#\n 10) (#\r 13) (#\t 9) (#\b 8) (#\f 12)))
          ((is c "01234567") (parse-octal scanner c))
          (t c))))

(defun parse-string (scanner)
  (let ((text (new-text)) (level 1))
    (loop
      (check-not-at-end scanner "string")
      (let ((c (get-char scanner)))
        (cond ((is c "(") (incf level))
              ((is c ")") (when (zerop (decf level)) (return (text-token :string text))))
              ((is c "\\") (setf c (parse-escape scanner))))
        (when (>= c 0) (add-char c text))))))

(defun parse-number (scanner c)
  (let ((value 0d0) (type :integer) (places nil) (negative-p (is c "-")))
    (declare (type double-float value))
    (flet ((point () (setf type :real places 1))
           (point-p (c) (is c ".")))
      (when negative-p (setf c (get-char scanner)))
      (if (point-p c) (point) (setf value (float (- c 48) 1d0)))
      (loop for next = (look-char scanner)
            while (or (digit-p next) (point-p next))
            do (setf next (get-char scanner))
               (cond ((point-p next) (point))
                     (places (incf value (/ (- next 48) (float (expt 10 places) 1d0)))
                             (incf places))
                     (t (setf value (+ (* value 10) (- next 48))))))
      (make-token type (if negative-p (- value) value)))))

(defun parse-name (scanner)
  (let ((text (new-text)) (c (get-char scanner)))
    (loop
      (add-char c text)
      (setf c (look-char scanner))
      (when (is c *delimiters*) (return))
      (check-not-at-end scanner "name")
      (setf c (get-char scanner)))
    (text-token :name (subseq text 0 (position 0 text)))))

(defun parse-hexadecimal (scanner c)
  (let ((text (new-text)) (high nil))
    (loop until (is c ">")
          do (let ((digit (and (>= c 0) (digit-char-p (code-char c) 16))))
               (cond ((null digit))
                     (high (add-char (+ (* 16 high) digit) text) (setf high nil))
                     (t (setf high digit))))
             (check-not-at-end scanner "string")
             (setf c (get-char scanner)))
    (text-token :string text)))

(defun parse-inline-image (scanner c)
  "The data of an image, which end before a line that starts with EI and a space."
  (let ((text (new-text)))
    (labels ((take () (add-char (get-char scanner) text))
             (last-p (code)
               (let ((end (fill-pointer text)))
                 (and (plusp end) (= code (aref text (1- end)))))))
      (when (is c " ") (setf c (get-char scanner)))
      (add-char c text)
      (loop
        (let ((line-start-p (or (last-p 10) (last-p 13))) (next (look-char scanner)))
          (check-not-at-end scanner "image")
          (take)
          (when (and (is next "E") line-start-p)
            (let ((i-p (is (look-char scanner) "I")))
              (check-not-at-end scanner "image")
              (take)
              (when i-p
                (cond ((member (look-char scanner) '(0 32 10 13 9 11))
                       (decf (fill-pointer text) 2)
                       (when (last-p 10) (decf (fill-pointer text)))
                       (when (last-p 13) (decf (fill-pointer text)))
                       (return (text-token :string text)))
                      (t (check-not-at-end scanner "image") (take)))))))))))

(defun parse-operator (scanner c)
  (let ((text (new-text)))
    (loop do (add-char c text)
             (setf c (look-char scanner))
          until (or (minusp c) (is c *delimiters*))
          do (setf c (get-char scanner)))
    (let* ((octets (text-octets (subseq text 0 (position 0 text))))
           (name (map 'string #'code-char octets)))
      (cond ((string= name "false") (make-token :boolean 0d0))
            ((string= name "true") (make-token :boolean 1d0))
            (t (when (string= name "ID") (setf (scanner-inline-image scanner) :data))
               (make-token :operator 0d0 octets))))))

(defun parse-token (scanner)
  "The next token, or NIL at the end or at a character that does not belong there."
  (loop
    (let ((c (get-char scanner)))
      (case (scanner-inline-image scanner)
        (:data (setf (scanner-inline-image scanner) :end)
         (return (parse-inline-image scanner c)))
        (:end (setf (scanner-inline-image scanner) nil)
         (return (make-token :operator 0d0 (map 'lua:octets #'char-code "EI")))))
      (cond ((minusp c) (return nil))
            ((is c "%") (loop for next = (get-char scanner)
                              until (or (= next 10) (= next 13) (= next -1))))
            ((or (= c 32) (= c 13) (= c 10) (= c 9)))
            (t
             (return
               (case (code-char c)
                 (#\( (parse-string scanner))
                 (#\) nil)
                 (#\[ (make-token :start-array))
                 (#\] (make-token :stop-array))
                 (#\/ (parse-name scanner))
                 (#\< (let ((next (get-char scanner)))
                        (if (is next "<")
                            (make-token :start-dict)
                            (parse-hexadecimal scanner next))))
                 (#\> (if (is (get-char scanner) ">") (make-token :stop-dict) nil))
                 (t (if (is c "0123456789-.")
                        (parse-number scanner c)
                        (parse-operator scanner c))))))))))
