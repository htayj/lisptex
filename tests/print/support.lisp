(in-package #:lisptex.print.tests)

(defun environment-integer (name default)
  (let ((value (uiop:getenvp name)))
    (if value (parse-integer value) default)))

(defparameter *trials* (environment-integer "LISPTEX_TRIALS" 400))

(defun holds (generator test &optional (trials *trials*))
  "Check TEST on generated values. check-it caps integers at *SIZE*, so that is raised."
  (let ((check-it:*num-trials* trials)
        (check-it:*size* #x200000)
        (check-it:*list-size* 60)
        (check-it:*check-it-output* *standard-output*))
    (check-it generator test)))

(defclass sink (sb-gray:fundamental-binary-output-stream)
  ((bytes :initform (make-array 256 :element-type 'octet :adjustable t :fill-pointer 0)
          :reader sink-bytes)))

(defmethod sb-gray:stream-write-byte ((sink sink) byte)
  (vector-push-extend byte (sink-bytes sink))
  byte)

(defmethod sb-gray:stream-write-sequence ((sink sink) sequence &optional (start 0) end)
  (loop for i from start below (or end (length sequence))
        do (vector-push-extend (elt sequence i) (sink-bytes sink)))
  sequence)

(defmethod stream-element-type ((sink sink)) 'octet)

(defun sink-octets (sink)
  (coerce (sink-bytes sink) 'octets))

(defun sink-text (sink)
  "The bytes written, one character per byte, as the harness reads files."
  (map 'string #'code-char (sink-bytes sink)))

(defun utf8 (sink)
  (octets-to-string (sink-octets sink)))

(defclass octet-source (sb-gray:fundamental-binary-input-stream)
  ((octets :initarg :octets :reader source-octets)
   (position :initform 0 :accessor source-position)))

(defmethod sb-gray:stream-read-sequence ((source octet-source) sequence &optional (start 0) end)
  (loop with octets = (source-octets source)
        for i from start below (or end (length sequence))
        while (< (source-position source) (length octets))
        do (setf (elt sequence i) (aref octets (source-position source)))
           (incf (source-position source))
        finally (return i)))

(defmethod stream-element-type ((source octet-source)) 'octet)

(defun typed-lines (lines)
  (make-instance 'octet-source :octets (string-to-octets (format nil "~{~A~%~}" lines))))

(defclass test-host (print-host lisptex.tokens:standalone-env)
  ((new-line-char :initarg :new-line-char :initform -1 :accessor new-line-char)
   (tracing-online :initarg :tracing-online :initform 0 :accessor tracing-online)
   (tracing-lost-chars :initarg :tracing-lost-chars :initform 0 :accessor tracing-lost-chars)
   (context-lines :initarg :context-lines :initform 0 :reader error-context-lines)
   (show-stream :initform 0 :accessor show-stream)
   (escape :initarg :escape :initform 92 :accessor escape-char)
   (help :initform nil :accessor error-help)
   (levels :initarg :levels :initform '() :accessor context-levels)
   (file-line :initarg :file-line :initform nil :reader host-file-line)
   (files :initform '() :accessor host-files)
   (unwritable :initarg :unwritable :initform '() :reader host-unwritable)
   (callbacks :initarg :callbacks :initform '() :reader host-callbacks)
   (events :initform '() :accessor host-events)))

(defmethod end-line-char ((host test-host)) 13)
(defmethod file-line ((host test-host)) (values-list (host-file-line host)))
(defmethod job-date ((host test-host)) (values 2001 9 9 106))

(defmethod open-output ((host test-host) name stream-number)
  (declare (ignore stream-number))
  (unless (member name (host-unwritable host) :test #'string=)
    (let ((sink (make-instance 'sink)))
      (push (cons name sink) (host-files host))
      sink)))

(defmethod close-output ((host test-host) stream) (declare (ignore stream)) nil)

(defmethod callback-defined-p ((host test-host) name)
  (and (assoc name (host-callbacks host)) t))
(defmethod run-callback ((host test-host) name &rest arguments)
  (push (cons name arguments) (host-events host))
  (apply (cdr (assoc name (host-callbacks host))) arguments))

(defmethod terminal-eof ((host test-host))
  (let ((level (first (context-levels host))))
    (when (line-context-p level)
      (setf (line-context-limit level) -1))))
(defmethod delete-tokens ((host test-host) count) (push (list :delete count) (host-events host)))
(defmethod insert-line ((host test-host) octets)
  (push (list :insert (octets-to-string octets)) (host-events host)))
(defmethod edit-file ((host test-host) name line) (push (list :edit name line) (host-events host)))

(defun file-named (host name)
  (cdr (assoc name (host-files host) :test #'string=)))

(defun printer-for (host &rest keys)
  "A printer on HOST with a terminal sink and, unless :LOG is NIL, an open transcript sink."
  (let ((log (getf keys :log t)))
    (apply #'make-printer
           (append (uiop:remove-plist-key :log keys)
                   (list :host host :term-out (make-instance 'sink) :history +spotless+)
                   (when log
                     (list :log (make-instance 'sink) :job-name "main" :log-name "main.log"
                           :selector +term-and-log+))))))

(defun terminal-sink (printer) (lisptex.print::printer-term-out printer))
(defun log-sink (printer) (lisptex.print::printer-log printer))

(defun line-level (before after &key (line 1) (name 22) file-name)
  "The input level of a file whose current line is split into BEFORE and AFTER."
  (let ((read (string-to-octets before))
        (unread (string-to-octets after)))
    (make-line-context :name name :file-name file-name :line line
                       :buffer (concatenate 'octets read unread #(13))
                       :start 0 :loc (length read) :limit (+ (length read) (length unread)))))

(defun tokens-of (host string)
  "STRING tokenized with letters, others, spaces and \\words."
  (loop with i = 0
        while (< i (length string))
        collect (let ((char (char string i)))
                  (if (char= char #\\)
                      (let* ((end (or (position-if-not #'alpha-char-p string :start (1+ i))
                                      (length string)))
                             (name (string-to-octets (subseq string (1+ i) end))))
                        (setf i (if (and (< end (length string)) (char= #\Space (char string end)))
                                    (1+ end)
                                    end))
                        (lisptex.tokens:cs-token
                         (lisptex.tokens:cs-intern host name 0 (length name) t)))
                      (progn
                        (incf i)
                        (lisptex.tokens:make-token
                         (cond ((char= char #\Space) lisptex.tokens:+cat-spacer+)
                               ((find char "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")
                                lisptex.tokens:+cat-letter+)
                               (t lisptex.tokens:+cat-other+))
                         (char-code char)))))
          into tokens
        finally (return (lisptex.tokens:make-token-list tokens))))
