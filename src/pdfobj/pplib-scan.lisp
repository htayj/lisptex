(in-package #:lisptex.pdfobj)

;;; The scanner of ppload.c

(defstruct (cursor (:constructor make-cursor (bytes &optional (position 0) (end (length bytes)))))
  (bytes nil :type octet-vector)
  (position 0 :type (and fixnum unsigned-byte))
  (end 0 :type (and fixnum unsigned-byte)))

(declaim (inline here next digit-octet-p blank-octet-p))
(defun here (cursor)
  "The octet at the cursor, -1 at the end."
  (declare (type cursor cursor))
  (if (< (cursor-position cursor) (cursor-end cursor))
      (aref (cursor-bytes cursor) (cursor-position cursor))
      -1))

(defun next (cursor)
  (when (< (cursor-position cursor) (cursor-end cursor)) (incf (cursor-position cursor)))
  (here cursor))

(defun digit-octet-p (c) (<= 48 c 57))
(defun blank-octet-p (c) (or (= c 32) (= c 10) (= c 13) (= c 9) (= c 0)))

(defun name-octet-p (c)
  "Not whether PDF allows the octet in a name, but whether pplib does."
  (and (> c 32) (not (find c #.(map 'vector #'char-code "%()/<>[]{}")))))

(defun hex-octet (c) (if (minusp c) nil (hex-digit-value c)))

(defun char-octet-p (char c) (= c (char-code char)))

(defmacro octet-case (c &body clauses)
  "CASE with characters, or strings of them, for octets."
  `(case ,c
     ,@(loop for (keys . body) in clauses
             collect (cons (etypecase keys
                             (character (list (char-code keys)))
                             (string (map 'list #'char-code keys))
                             (cons keys)
                             (symbol keys))
                           body))))

(defun skip-blanks (cursor)
  "ppscan_find: go to the next token and return its first octet."
  (loop for c of-type fixnum = (here cursor) then (next cursor)
        do (cond ((blank-octet-p c))
                 ((char-octet-p #\% c)
                  (loop for inside of-type fixnum = (next cursor)
                        do (when (minusp inside) (return-from skip-blanks inside))
                        until (or (= inside 10) (= inside 13))))
                 (t (return c)))))

(defun scan-keyword (cursor keyword)
  (declare (type simple-string keyword))
  (let ((start (cursor-position cursor)) (bytes (cursor-bytes cursor)))
    (when (and (<= (+ start (length keyword)) (cursor-end cursor))
               (loop for char across keyword for i from start
                     always (char-octet-p char (aref bytes i))))
      (incf (cursor-position cursor) (length keyword))
      t)))

(defun wrap-unsigned (n) (ldb (byte 64 0) n))
(defun wrap-signed (n)
  (let ((n (ldb (byte 64 0) n))) (if (logbitp 63 n) (- n (ash 1 64)) n)))

(defun scan-digits (cursor)
  "The value of the digits at the cursor, 0 if there are none."
  (loop with value = 0
        for c = (here cursor) then (next cursor)
        while (digit-octet-p c)
        do (setf value (wrap-unsigned (+ (* 10 value) (- c 48))))
        finally (return value)))

(defun scan-unsigned (cursor) (and (digit-octet-p (here cursor)) (scan-digits cursor)))

(defparameter *negative-powers*
  (coerce (loop for n from 0 to 308
                collect (let ((*read-default-float-format* 'double-float))
                          (read-from-string (format nil "1.0d-~d" n))))
          '(simple-array double-float (*))))

(defun scan-fraction (cursor whole)
  "WHOLE and the digits after the point at which the cursor is."
  (declare (type double-float whole))
  (let ((digits 0))
    (loop for c = (next cursor)
          while (digit-octet-p c)
          do (setf whole (+ (* whole 10d0) (- c 48)))
             (incf digits))
    (sb-int:with-float-traps-masked (:underflow :inexact :overflow :invalid)
      (* whole (aref *negative-powers* (min digits 308))))))

(defun scan-number (cursor negative-p)
  (let ((whole (wrap-signed (scan-digits cursor))))
    (if (char-octet-p #\. (here cursor))
        (let ((value (scan-fraction cursor (coerce whole 'double-float))))
          (if negative-p (- value) value))
        (if negative-p (wrap-signed (- whole)) whole))))

(defun decode-name (data)
  (if (find #\# data)
      (with-output-to-string (out)
        (loop with i = 0 and end = (length data)
              while (< i end)
              do (let* ((escape (and (char= (char data i) #\#) (< (+ i 2) end)))
                        (high (and escape (hex-octet (char-code (char data (+ i 1))))))
                        (low (and high (hex-octet (char-code (char data (+ i 2)))))))
                   (cond (low (write-char (code-char (+ (* 16 high) low)) out) (incf i 3))
                         (t (write-char (char data i) out) (incf i))))))
      data))

(defun scan-name (cursor &optional exec-p)
  "The name at the cursor. Of an executable one the first octet has been checked."
  (let ((start (cursor-position cursor)))
    (when exec-p (next cursor))
    (loop while (name-octet-p (here cursor)) do (next cursor))
    (let ((data (octets-to-latin1 (cursor-bytes cursor) start (cursor-position cursor))))
      (make-pp-name data (coerce (decode-name data) 'simple-string) exec-p))))

(defun decode-plain-string (data &key encrypted-p)
  "pplib drops the octet after an octal escape of less than three digits, but not in encrypted
strings."
  (declare (type octet-vector data))
  (if (not (find 92 data))
      data
      (let ((out (make-byte-buffer (length data))) (i 0) (end (length data)))
        (declare (type fixnum i end))
        (flet ((octal () (and (< i end) (<= 48 (aref data i) 55) (- (aref data i) 48))))
          (loop while (< i end)
                for c = (aref data i)
                do (incf i)
                   (cond ((/= c 92) (buf-write-byte out c))
                         ((= i end))
                         ((octal)
                          (let ((value 0) (digits 0))
                            (loop while (and (< digits 3) (octal))
                                  do (setf value (+ (* 8 value) (octal)))
                                     (incf digits)
                                     (incf i))
                            (unless (or encrypted-p (= digits 3)) (incf i))
                            (buf-write-byte out (logand value 255))))
                         (t (let ((c (aref data i)))
                              (incf i)
                              (unless (or (= c 10) (= c 13))
                                (buf-write-byte out (octet-case c
                                                      (#\n 10) (#\r 13) (#\t 9) (#\b 8) (#\f 12)
                                                      (t c)))))))))
        (buf-to-octets out))))

(defun scan-plain-data (cursor)
  "What is between the parentheses of a string."
  (let ((start (cursor-position cursor)) (depth 0))
    (declare (type fixnum depth))
    (loop for c of-type fixnum = (here cursor)
          do (cond ((minusp c)
                    (return (subseq (cursor-bytes cursor) start (cursor-position cursor))))
                   ((char-octet-p #\\ c) (next cursor))
                   ((char-octet-p #\( c) (incf depth))
                   ((char-octet-p #\) c)
                    (when (zerop depth)
                      (next cursor)
                      (return (subseq (cursor-bytes cursor) start
                                      (1- (cursor-position cursor)))))
                    (decf depth)))
             (next cursor))))

(defun decode-hex (data)
  (let ((out (make-byte-buffer (ceiling (length data) 2))) (high nil))
    (loop for c across data
          for value = (hex-octet c)
          when value
            do (cond (high (buf-write-byte out (+ (* 16 high) value)) (setf high nil))
                     (t (setf high value))))
    (when high (buf-write-byte out (* 16 high)))
    (buf-to-octets out)))

(defun encode-hex (octets)
  (string-to-octets (octets-to-hex octets)))

(defun scan-hex-data (cursor)
  (let ((start (cursor-position cursor)))
    (loop for c = (here cursor)
          while (and (>= c 0) (or (hex-octet c) (blank-octet-p c)))
          do (next cursor))
    (prog1 (subseq (cursor-bytes cursor) start (cursor-position cursor))
      (when (char-octet-p #\> (here cursor)) (next cursor)))))

(defun scan-base85 (cursor)
  (let ((start (cursor-position cursor)))
    (loop for c = (here cursor)
          while (or (<= 33 c 117) (= c 121) (= c 122))
          do (next cursor))
    (let ((data (subseq (cursor-bytes cursor) start (cursor-position cursor))))
      (when (and (char-octet-p #\~ (here cursor)) (char-octet-p #\> (next cursor)))
        (next cursor))
      (make-pp-string data (values (decode-base85 data)) :base85))))

(defparameter *string-escapes*
  '((8 . #\b) (9 . #\t) (10 . #\n) (12 . #\f) (13 . #\r) (40 . #\() (41 . #\)) (92 . #\\)))

(defun encode-plain (octets)
  "The way pplib writes the plain text of an encrypted string."
  (let ((out (make-byte-buffer (length octets))))
    (loop for c across octets
          for escape = (cdr (assoc c *string-escapes*))
          do (cond (escape (buf-write-byte out 92) (buf-write-byte out (char-code escape)))
                   ((<= 32 c 127) (buf-write-byte out c))
                   (t (buf-write-ascii out (format nil "\\~3,'0o" c)))))
    (buf-to-octets out)))

(defun scan-string (cursor crypt)
  (let* ((data (scan-plain-data cursor))
         (decoded (decode-plain-string data :encrypted-p (and crypt t))))
    (if crypt
        (let ((text (decrypt-string crypt decoded)))
          (make-pp-string (if (or (find 92 data) (find 40 data)
                                  (some (lambda (c) (or (< c 32) (> c 127))) data))
                              (encode-plain text)
                              text)
                          text :plain))
        (make-pp-string data decoded :plain))))

(defun scan-hex-string (cursor crypt)
  (let* ((data (scan-hex-data cursor)) (decoded (decode-hex data)))
    (if crypt
        (let ((text (decrypt-string crypt decoded)))
          (make-pp-string (encode-hex text) text :base16))
        (make-pp-string data decoded :base16))))

;;; Objects collect on a stack, which matters for R: it takes the two integers before it.

(defun make-object-stack () (make-array 32 :adjustable t :fill-pointer 0))

(defun push-object (object stack) (vector-push-extend object stack) object)

(defun array-from-stack (stack mark)
  (make-pp-array (coerce (subseq stack mark) 'simple-vector)))

(defun dict-from-stack (stack mark)
  (let ((pairs (loop for (key value) on (coerce (subseq stack mark) 'list) by #'cddr
                     repeat (floor (- (length stack) mark) 2)
                     when (pp-name-p key) collect (cons key value))))
    (make-pp-dict (map 'simple-vector #'car pairs) (map 'simple-vector #'cdr pairs))))

(defun scan-compound (cursor stack closing scan make)
  "The items up to CLOSING, or NIL and an unchanged stack if there is something else. The item
standing for the compound object on the stack is not an integer, so R cannot reach over it."
  (let ((mark (length stack)))
    (push-object nil stack)
    (loop until (char-octet-p closing (skip-blanks cursor))
          do (unless (funcall scan)
               (setf (fill-pointer stack) mark)
               (return-from scan-compound nil)))
    (next cursor)
    (let ((object (funcall make stack (1+ mark))))
      (setf (fill-pointer stack) mark)
      (push-object object stack))))

(defun scan-dict (cursor stack scan)
  (let ((dict (scan-compound cursor stack #\> scan #'dict-from-stack)))
    (when (and dict (char-octet-p #\> (here cursor))) (next cursor))
    dict))

(defun scan-literal (cursor word)
  "Of a word that does not match, the octets that do are gone."
  (loop for char across word
        for c = (here cursor) then (next cursor)
        always (char-octet-p char c)
        finally (next cursor)))

(defun scan-reference (cursor stack find-ref)
  (let ((size (length stack)))
    (when (and (>= size 2) (integerp (aref stack (- size 1))) (integerp (aref stack (- size 2))))
      (next cursor)
      (let* ((version (wrap-unsigned (vector-pop stack)))
             (number (wrap-unsigned (vector-pop stack))))
        (push-object (or (and find-ref (funcall find-ref number)) (make-pp-ref number version))
                     stack)))))

(defun scan-object (cursor stack &key find-ref crypt)
  "ppscan_obj: push the object at the cursor and return it, or return NIL. FIND-REF gives the
reference with a number, CRYPT is what strings are decrypted with."
  (let ((c (here cursor)))
    (flet ((inner () (scan-object cursor stack :find-ref find-ref :crypt crypt))
           (after (scan &rest arguments)
             (next cursor)
             (push-object (apply scan cursor arguments) stack)))
      (octet-case c
        ("0123456789" (push-object (scan-number cursor nil) stack))
        (#\. (push-object (scan-fraction cursor 0d0) stack))
        (#\+ (after #'scan-number nil))
        (#\- (after #'scan-number t))
        (#\/ (after #'scan-name))
        (#\( (after #'scan-string crypt))
        (#\[ (next cursor) (scan-compound cursor stack #\] #'inner #'array-from-stack))
        (#\< (cond ((char-octet-p #\< (next cursor)) (next cursor)
                    (scan-dict cursor stack #'inner))
                   (t (push-object (scan-hex-string cursor crypt) stack))))
        (#\R (scan-reference cursor stack find-ref))
        (#\t (and (scan-literal cursor "true") (push-object :true stack)))
        (#\f (and (scan-literal cursor "false") (push-object :false stack)))
        (#\n (and (scan-literal cursor "null") (push-object :null stack)))
        (t nil)))))
