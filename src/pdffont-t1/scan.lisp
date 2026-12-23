(in-package :lisptex.pdffont-t1)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype index () '(integer 0 #.(ash most-positive-fixnum -2)))

(defparameter +notdef+ ".notdef")

(defun octets-text (octets start end)
  "Latin-1 text of OCTETS from START, stopping at END or at a NUL as C string functions do."
  (declare (type octets octets) (type index start end))
  (let* ((stop (or (position 0 octets :start start :end end) end))
         (text (make-string (- stop start))))
    (loop for i from start below stop
          for j of-type index from 0
          do (setf (schar text j) (code-char (aref octets i))))
    text))

(defun text-octets (text)
  (map 'octets #'char-code text))

(declaim (inline ch))
(defun ch (text i)
  (declare (type string text) (type index i))
  (if (< i (length text)) (char text i) #\Nul))

(defun skip-one-space (text i)
  (if (char= (ch text i) #\Space) (1+ i) i))

(defun blank-p (char)
  (or (char= char #\Space) (<= 9 (char-code char) 13)))

(defun digit-p (char)
  (char<= #\0 char #\9))

(defun skip-blanks (text i)
  (loop while (blank-p (ch text i)) do (incf i))
  i)

(defun prefix-at-p (prefix text i)
  (let ((end (+ i (length prefix))))
    (and (<= end (length text)) (string= prefix text :start2 i :end2 end))))

(defun suffix-ci-p (suffix text)
  (let ((start (- (length text) (length suffix))))
    (and (>= start 0) (string-equal suffix text :start2 start))))

(defun rational-single (value)
  (cond ((> (abs value) most-positive-single-float)
         (if (plusp value) most-positive-single-float most-negative-single-float))
        ((< (abs value) least-positive-normalized-single-float) 0f0)
        (t (coerce value 'single-float))))

(defun scan-float (text i)
  "glibc's %f: the value and the index after it, or NIL. An exponent letter
without digits makes the whole number fail to match."
  (setf i (skip-blanks text i))
  (let ((sign 1) (mantissa 0) (scale 0) (exponent 0) (digits nil))
    (case (ch text i)
      (#\- (setf sign -1) (incf i))
      (#\+ (incf i)))
    (flet ((digits ()
             (loop for c = (ch text i)
                   while (digit-p c)
                   do (setf mantissa (+ (* 10 mantissa) (digit-char-p c)) digits t)
                      (incf i)
                   count t)))
      (digits)
      (when (char= (ch text i) #\.)
        (incf i)
        (setf scale (digits))))
    (unless digits (return-from scan-float nil))
    (when (char-equal (ch text i) #\e)
      (incf i)
      (let ((negative (char= (ch text i) #\-)))
        (when (find (ch text i) "+-") (incf i))
        (unless (digit-p (ch text i)) (return-from scan-float nil))
        (loop while (digit-p (ch text i))
              do (setf exponent (min 100 (+ (* 10 exponent) (digit-char-p (ch text i)))))
                 (incf i))
        (when negative (setf exponent (- exponent)))))
    (values (rational-single (* sign mantissa (expt 10 (- exponent scale)))) i)))

(defun scan-integer (text i)
  "C's %i, with octal and hexadecimal prefixes: the value and the index after it, or NIL."
  (setf i (skip-blanks text i))
  (let ((sign 1) (radix 10))
    (case (ch text i)
      (#\- (setf sign -1) (incf i))
      (#\+ (incf i)))
    (when (char= (ch text i) #\0)
      (cond ((and (char-equal (ch text (1+ i)) #\x) (digit-char-p (ch text (+ i 2)) 16))
             (setf radix 16)
             (incf i 2))
            (t (setf radix 8))))
    (loop with start = i
          for digit = (digit-char-p (ch text i) radix)
          while digit
          for value = digit then (+ (* radix value) digit)
          do (incf i)
          finally (return (and (> i start) (values (* sign value) i))))))

(defun scan-word (text i)
  (let* ((start (skip-blanks text i))
         (limit (min (length text) (+ start 255)))
         (end (or (position-if #'blank-p text :start (min start limit) :end limit) limit)))
    (and (> end start) (values (subseq text start end) end))))

(defun scan-pattern (text i pattern)
  "Match PATTERN, a list of literals, :INT and :WORD, as sscanf would and return the
values converted before the first mismatch."
  (loop with values = '()
        for item in pattern
        for first = t then nil
        do (multiple-value-bind (value end)
               (case item
                 (:int (scan-integer text i))
                 (:word (scan-word text i))
                 (t (let ((at (if first i (skip-blanks text i))))
                      (and (prefix-at-p item text at) (values item (+ at (length item)))))))
             (unless value (loop-finish))
             (setf i end)
             (when (keywordp item) (push value values)))
        finally (return (nreverse values))))

(defun append-text-char (code buffer)
  "LuaTeX's append_char_to_buf on the adjustable string BUFFER; returns the character as stored."
  (let ((char (case code (9 #\Space) ((13 255) #\Newline) (t (code-char code))))
        (length (fill-pointer buffer)))
    (when (or (char/= char #\Space)
              (and (plusp length) (char/= (char buffer (1- length)) #\Space)))
      (vector-push-extend char buffer))
    char))

(defun make-text-buffer ()
  (make-array 128 :element-type 'character :adjustable t :fill-pointer 0))

(defun c-string (text)
  (coerce (subseq text 0 (position #\Nul text)) 'simple-string))

(defun make-name-set () (make-hash-table :test #'equal))

(defun sorted-keys (table predicate)
  (sort (loop for key being the hash-keys of table collect key) predicate))
