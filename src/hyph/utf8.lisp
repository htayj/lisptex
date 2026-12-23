(in-package #:lisptex.hyph)

(defconstant +max-tex-languages+ 16384)
(defconstant +max-word-len+ 65536)
(defconstant +max-pattern-bytes+ 254)

(deftype codepoint () '(integer 0 #x10FFFF))
(deftype codepoint-vector () '(simple-array fixnum (*)))
(deftype level-vector () '(simple-array (unsigned-byte 8) (*)))

(define-condition hyph-error (simple-error) ())

(defun signal-hyph-error (control &rest arguments)
  (error 'hyph-error :format-control control :format-arguments arguments))

(declaim (inline ascii-space-char-p utf8-codepoint-bytes))

(defun ascii-space-char-p (ch)
  (declare (type character ch)
           (optimize (speed 3) (safety 1)))
  (let ((code (char-code ch)))
    (declare (type fixnum code))
    (or (= code 32)
        (and (>= code 9) (<= code 13)))))

(defun utf8-codepoint-bytes (cp)
  (declare (type fixnum cp)
           (optimize (speed 3) (safety 1)))
  (cond ((<= cp #x7F) 1)
        ((<= cp #x7FF) 2)
        ((<= cp #xFFFF) 3)
        (t 4)))

(declaim (ftype (function (string &optional fixnum (or null fixnum)) fixnum)
                utf8-byte-length))
(defun utf8-byte-length (str &optional (start 0) end)
  (declare (type string str)
           (type fixnum start)
           (optimize (speed 3) (safety 1)))
  (let ((s (if (simple-string-p str) str (coerce str 'simple-string)))
        (limit (or end (length str)))
        (total 0))
    (declare (type simple-string s)
             (type fixnum limit total))
    (loop for i of-type fixnum from start below limit do
      (incf total (utf8-codepoint-bytes (char-code (schar s i)))))
    total))

(declaim (ftype (function (integer) (integer 1 255)) normalize-hyphen-min))
(defun normalize-hyphen-min (n)
  (declare (type integer n))
  (if (or (<= n 0) (>= n 255))
      255
      (the (integer 1 254) n)))

(declaim (ftype (function (string) list) string-to-codepoints))
(defun string-to-codepoints (str)
  (declare (type string str))
  (loop for i of-type fixnum from 0 below (length str)
        collect (char-code (char str i))))

(defun codepoints-to-string (codepoints)
  (etypecase codepoints
    (list
     (let* ((len (length codepoints))
            (out (make-string len)))
       (declare (type fixnum len))
       (loop for cp in codepoints
             for i of-type fixnum from 0 do
               (check-type cp codepoint)
               (setf (schar out i) (code-char cp)))
       out))
    (vector
     (let* ((len (length codepoints))
            (out (make-string len)))
       (declare (type fixnum len))
       (loop for i of-type fixnum from 0 below len
             for cp = (aref codepoints i) do
               (check-type cp codepoint)
               (setf (schar out i) (code-char cp)))
       out))))

(declaim (ftype (function (sequence) codepoint-vector) sequence-to-codepoint-vector))
(defun sequence-to-codepoint-vector (seq)
  (etypecase seq
    (list
     (let* ((len (length seq))
            (vec (make-array len :element-type 'fixnum)))
       (declare (type fixnum len))
       (loop for cp in seq
             for i of-type fixnum from 0 do
               (check-type cp codepoint)
               (setf (aref vec i) cp))
       vec))
    (codepoint-vector
     seq)
    (vector
     (let* ((len (length seq))
            (vec (make-array len :element-type 'fixnum)))
       (declare (type fixnum len))
       (loop for i of-type fixnum from 0 below len
             for cp = (aref seq i) do
               (check-type cp codepoint)
               (setf (aref vec i) cp))
       vec))))
