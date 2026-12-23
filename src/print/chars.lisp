(in-package #:lisptex.print)

(defun as-octets (text)
  (etypecase text
    (octets text)
    (string (string-to-octets text))
    (vector (to-octets text))))

(declaim (inline printable-p needs-wrapping-p))
(defun printable-p (p byte)
  (declare (type octet byte))
  (or (>= byte #x20) (= byte #x0A) (= byte #x0D) (= byte #x09)
      (not (printer-escape-controls p))))

(defun needs-wrapping-p (byte offset max)
  "True when BYTE starts a UTF-8 sequence that would reach column MAX."
  (declare (type octet byte) (type count32 offset max))
  (and (>= byte #xC0)
       (>= (+ offset (cond ((>= byte #xF0) 4) ((>= byte #xE0) 3) (t 2))) max)))

(defun raw-octets (stream octets)
  (when stream (write-sequence octets stream))
  (values))

(defmacro define-line-writer (name stream-reader offset-accessor)
  "NAME sends one byte to a stream whose lines break at MAX-PRINT-LINE."
  `(progn
     (declaim (inline ,name))
     (defun ,name (p byte)
       (declare (type printer p) (type octet byte))
       (let ((stream (,stream-reader p))
             (max (printer-max-print-line p)))
         (when stream
           (flet ((break-line ()
                    (write-byte 10 stream)
                    (setf (,offset-accessor p) 0)))
             (when (needs-wrapping-p byte (,offset-accessor p) max)
               (break-line))
             (cond ((printable-p p byte) (write-byte byte stream))
                   (t
                    (when (>= (+ (,offset-accessor p) 2) max)
                      (break-line))
                    (write-byte 94 stream)
                    (write-byte 94 stream)
                    (write-byte (+ byte 64) stream)
                    (incf (,offset-accessor p) 2)))
             (when (= (incf (,offset-accessor p)) max)
               (break-line))))))))

(define-line-writer term-byte printer-term-out printer-term-offset)
(define-line-writer log-byte printer-log printer-file-offset)

(defun term-newline (p)
  (when (printer-term-out p)
    (write-byte 10 (printer-term-out p)))
  (setf (printer-term-offset p) 0))

(defun log-newline (p)
  (when (printer-log p)
    (write-byte 10 (printer-log p)))
  (setf (printer-file-offset p) 0))

(defun write-file-stream (p)
  (svref (printer-write-files p) (printer-selector p)))

(declaim (ftype function print-char))

(defun print-ln (p)
  "End the current line of output."
  (declare (type printer p))
  (let ((selector (printer-selector p)))
    (cond ((= selector +term-only+) (term-newline p))
          ((= selector +log-only+) (log-newline p))
          ((= selector +term-and-log+) (term-newline p) (log-newline p))
          ((= selector +new-string+)
           (when (plusp (printer-new-string-line p))
             (print-char p (printer-new-string-line p))))
          ((<= selector +last-file-selector+)
           (write-byte 10 (write-file-stream p)))))
  (values))

(defun emit-byte (p byte new-line-char)
  (declare (type printer p) (type octet byte) (optimize speed))
  (let ((selector (printer-selector p)))
    (when (and (eql byte new-line-char) (< selector +pseudo+))
      (print-ln p)
      (return-from emit-byte (values)))
    (cond ((= selector +term-and-log+) (term-byte p byte) (log-byte p byte))
          ((= selector +term-only+) (term-byte p byte))
          ((= selector +log-only+) (log-byte p byte))
          ((= selector +pseudo+)
           (when (< (printer-tally p) (printer-trick-count p))
             (setf (aref (printer-trick-buffer p) (mod (printer-tally p) (printer-error-line p)))
                   byte)))
          ((= selector +new-string+)
           (vector-push-extend byte (printer-string-buffer p)))
          ((<= selector +last-file-selector+)
           (write-byte byte (the stream (write-file-stream p)))))
    (incf (printer-tally p))
    (values)))

(declaim (ftype function normal-warning))

(defun print-char (p byte)
  "LuaTeX's print_char: send one byte to the selected destination."
  (if (typep byte 'octet)
      (emit-byte p byte (current-new-line-char p))
      (normal-warning p "print" (format nil "weird character ~D" byte))))

(defun print-code (p code)
  "LuaTeX's print for a character code. Codes from #x110000 stand for raw bytes."
  (declare (type printer p) (type integer code))
  (let ((new-line-char (current-new-line-char p)))
    (flet ((put (byte) (emit-byte p byte new-line-char)))
      (cond ((minusp code) (normal-warning p "print" "bad string offset"))
            ((and (= code new-line-char) (< (printer-selector p) +pseudo+)) (print-ln p))
            ((<= code #x7F) (put code))
            ((<= code #x7FF)
             (put (+ #xC0 (ash code -6)))
             (put (+ #x80 (logand code #x3F))))
            ((<= code #xFFFF)
             (put (+ #xE0 (ash code -12)))
             (put (+ #x80 (logand (ash code -6) #x3F)))
             (put (+ #x80 (logand code #x3F))))
            ((< code #x110000)
             (put (+ #xF0 (ash code -18)))
             (put (+ #x80 (logand (ash code -12) #x3F)))
             (put (+ #x80 (logand (ash code -6) #x3F)))
             (put (+ #x80 (logand code #x3F))))
            ((< code #x110100) (put (- code #x110000)))
            (t (normal-warning p "print"
                               (format nil "bad raw byte to print (c=~D), skipped"
                                       (- code #x110000))))))
    (values)))

(defun lprint (p text)
  "Print TEXT byte by byte, decoding the F4 90 sequences that stand for raw bytes."
  (declare (type printer p))
  (let* ((octets (as-octets text))
         (length (length octets))
         (new-line-char (current-new-line-char p))
         (i 0))
    (declare (type octets octets) (type fixnum i length))
    (loop while (< i length)
          do (cond ((and (< i (- length 4)) (= #xF4 (aref octets i)) (= #x90 (aref octets (1+ i))))
                    (emit-byte p (ldb (byte 8 0)
                                      (+ (* 64 (- (aref octets (+ i 2)) 128))
                                         (- (aref octets (+ i 3)) 128)))
                               new-line-char)
                    (incf i 4))
                   (t
                    (emit-byte p (aref octets i) new-line-char)
                    (incf i))))
    (values)))

(defun print-octets (p text)
  "LuaTeX's print for a string from the pool."
  (if (= (printer-selector p) +new-string+)
      (append-string p (as-octets text))
      (lprint p text)))

(defun append-string (p octets)
  (loop with buffer = (printer-string-buffer p)
        for byte across (the octets octets)
        do (vector-push-extend byte buffer))
  (values))

(defun print-nlp (p)
  "Move to the beginning of a line."
  (let ((selector (printer-selector p)))
    (cond ((plusp (printer-new-string-line p))
           (print-char p (printer-new-string-line p)))
          ((or (< selector +no-print+)
               (and (plusp (printer-term-offset p)) (oddp selector))
               (and (plusp (printer-file-offset p)) (>= selector +log-only+)))
           (print-ln p)))
    (values)))

(defun print-nl (p text)
  (print-nlp p)
  (print-octets p text))

(defun c-string (octets)
  "OCTETS up to the first NUL, where C stops reading."
  (let ((end (position 0 (the octets octets))))
    (if end (subseq octets 0 end) octets)))

;; tprint is not print applied to a C string. LuaTeX tests the log offset
;; before incrementing it, so a transcript line filled by tprint is one byte
;; longer than one filled by print_char, and control characters reach the
;; transcript unescaped. TALLY counts only the bytes sent to the terminal since
;; the last break, which moves the split point of show_context in batch mode.
(defun tprint (p text)
  "LuaTeX's tprint: print a C string."
  (declare (type printer p))
  (let ((octets (c-string (as-octets text)))
        (selector (printer-selector p))
        (new-line-char (current-new-line-char p)))
    (declare (type octets octets))
    (cond ((= selector +no-print+))
          ((= selector +pseudo+)
           (loop for byte across octets
                 while (< (printer-tally p) (printer-trick-count p))
                 do (setf (aref (printer-trick-buffer p)
                                (mod (printer-tally p) (printer-error-line p)))
                          byte)
                    (incf (printer-tally p))))
          ((= selector +new-string+) (append-string p octets))
          ((<= selector +last-file-selector+)
           (loop with stream = (write-file-stream p)
                 for byte across octets
                 for signed = (if (< byte 128) byte (- byte 256))
                 do (write-byte (if (eql signed new-line-char) 10 byte) stream)))
          (t
           (when (and (/= selector +term-only+) (printer-log p))
             (tprint-log p octets new-line-char))
           (when (/= selector +log-only+)
             (tprint-term p octets new-line-char))))
    (values)))

(defun tprint-log (p octets new-line-char)
  (declare (type printer p) (type octets octets))
  (loop with log = (printer-log p)
        with max = (printer-max-print-line p)
        for byte across octets
        do (when (or (eql byte new-line-char)
                     (needs-wrapping-p byte (printer-file-offset p) max))
             (log-newline p))
           (unless (eql byte new-line-char)
             (write-byte byte log)
             (incf (printer-file-offset p))
             (when (= (printer-file-offset p) (1+ max))
               (log-newline p)))))

(defun tprint-term (p octets new-line-char)
  (declare (type printer p) (type octets octets))
  (loop with term = (or (printer-term-out p) (make-broadcast-stream))
        with max = (printer-max-print-line p)
        with pending of-type fixnum = 0
        for byte across octets
        do (flet ((break-line ()
                    (term-newline p)
                    (setf pending 0)))
             (when (or (eql byte new-line-char)
                       (needs-wrapping-p byte (printer-term-offset p) max))
               (break-line))
             (unless (eql byte new-line-char)
               (cond ((printable-p p byte)
                      (write-byte byte term)
                      (incf pending))
                     (t
                      (write-byte 94 term)
                      (write-byte 94 term)
                      (write-byte (+ byte 64) term)
                      (incf pending 3)
                      (incf (printer-term-offset p) 2)))
               (when (= (incf (printer-term-offset p)) max)
                 (break-line))))
        finally (incf (printer-tally p) pending)))

(defun tprint-nl (p text)
  (print-nlp p)
  (tprint p text))

(defun print-escape-char (p)
  (let ((code (escape-char (printer-host p))))
    (when (< -1 code #x110000)
      (print-code p code))))

(defun print-esc (p text)
  (print-escape-char p)
  (print-octets p text))

(defun tprint-esc (p text)
  (print-escape-char p)
  (tprint p text))

(defun begin-diagnostic (p)
  "Send output to the transcript only, unless \\tracingonline is positive."
  (push (printer-selector p) (printer-diagnostic-selectors p))
  (when (and (<= (current-tracing-online p) 0) (= (printer-selector p) +term-and-log+))
    (decf (printer-selector p))
    (when (= (printer-history p) +spotless+)
      (setf (printer-history p) +warning-issued+)))
  (values))

(defun end-diagnostic (p blank-line-p)
  (tprint-nl p "")
  (when blank-line-p (print-ln p))
  (setf (printer-selector p) (pop (printer-diagnostic-selectors p)))
  (values))

(defmacro with-diagnostic ((printer &key blank-line) &body body)
  (let ((p (gensym "PRINTER")))
    `(let ((,p ,printer))
       (begin-diagnostic ,p)
       (multiple-value-prog1 (progn ,@body)
         (end-diagnostic ,p ,blank-line)))))
