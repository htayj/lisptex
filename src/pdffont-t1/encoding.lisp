(in-package :lisptex.pdffont-t1)

(defconstant +encoding-line-limit+ 4096)

(defstruct encoding
  (name "" :type string)
  (glyph-names #() :type simple-vector)
  (used-codes (make-hash-table) :type hash-table))

(defun make-glyph-names ()
  (make-array 256 :initial-element +notdef+))

(defun encoding-lines (octets)
  "The lines of an encoding file that LuaTeX looks at, each ending in a newline."
  (declare (type octets octets))
  (let ((lines '()) (buffer (make-text-buffer)))
    (flet ((finish ()
             (let ((line (string-right-trim '(#\Newline) buffer)))
               (when (and (> (length line) 1) (char= (char line (1- (length line))) #\Space))
                 (setf line (subseq line 0 (1- (length line)))))
               (unless (or (string= line "") (char= (char line 0) #\%))
                 (push (concatenate 'string line '(#\Newline)) lines)))
             (setf (fill-pointer buffer) 0)))
      (loop for code across octets
            do (when (char= (append-text-char code buffer) #\Newline) (finish))
               (when (>= (length buffer) +encoding-line-limit+)
                 (fail "type 1" "buffer overflow: an encoding line is longer than ~d characters"
                       +encoding-line-limit+)))
      (finish))
    (nreverse lines)))

(defun trimmed-line (line)
  (string-right-trim '(#\Newline) line))

(defun scan-glyph-names (text i add)
  "Call ADD on each /name from I on; returns the index of the first other character."
  (loop while (char= (ch text i) #\/)
        do (let ((end (or (position-if (lambda (c) (find c '(#\Space #\Newline #\] #\/ #\Nul)))
                                       text :start (1+ i))
                          (length text))))
             (funcall add (subseq text (1+ i) end))
             (setf i (skip-one-space text end))))
  i)

(defun glyph-name-adder (names)
  (let ((count 0))
    (lambda (name)
      (when (>= count 256)
        (fail "type 1" "encoding vector contains more than 256 names"))
      (setf (svref names count) (if (string= name +notdef+) +notdef+ name))
      (incf count))))

(defun parse-encoding (octets &optional (name ""))
  "Read an .enc file as load_enc_file does."
  (let* ((names (make-glyph-names))
         (add (glyph-name-adder names))
         (lines (encoding-lines octets))
         (line ""))
    (flet ((next-line ()
             (setf line (or (pop lines) (fail "type 1" "unexpected end of file")))))
      (next-line)
      (let ((i (position #\[ line)))
        (unless (and i (char= (char line 0) #\/))
          (fail "type 1" "invalid encoding vector (a name or '[' missing): '~a'"
                (trimmed-line line)))
        (setf i (skip-one-space line (1+ i)))
        (loop
          (setf i (scan-glyph-names line i add))
          (unless (find (ch line i) '(#\Newline #\%))
            (when (prefix-at-p "] def" line i) (return))
            (fail "type 1" "invalid encoding vector: a name or '] def' expected: `~a'"
                  (trimmed-line line)))
          (next-line)
          (setf i 0))))
    (make-encoding :name name :glyph-names names)))

(defun mark-encoding-codes (encoding codes)
  (dolist (code codes encoding)
    (setf (gethash code (encoding-used-codes encoding)) t)))

(defun encoding-dict (encoding)
  "The /Encoding object listing the used codes, as write_enc lays it out."
  (pdf:pdf-dict
   "Type" (pdf:pdf-name "Encoding")
   "Differences"
   (pdf:make-pdf-array
    (loop for previous = -2 then code
          for code in (sorted-keys (encoding-used-codes encoding) #'<)
          unless (= code (1+ previous)) collect (pdf:pdf-int code)
          collect (pdf:pdf-name (svref (encoding-glyph-names encoding) code))))))
