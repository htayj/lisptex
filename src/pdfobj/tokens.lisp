(in-package #:lisptex.pdfobj)

;;; Objects written token by token, as pdfgen.c does it: a space comes before a token if there was
;;; a token before it. Unlike a PDF-DICT this keeps repeated keys and text copied from elsewhere.

(defstruct (tokens (:constructor make-tokens (writer buffer)))
  (writer nil :type pdf-writer :read-only t)
  (buffer nil :type byte-buffer :read-only t)
  (space-p nil :type boolean))

(defmacro with-token ((buffer tokens) &body body)
  (let ((object (gensym)))
    `(let* ((,object ,tokens) (,buffer (tokens-buffer ,object)))
       (when (tokens-space-p ,object) (buf-write-byte ,buffer 32))
       ,@body
       (setf (tokens-space-p ,object) t)
       ,object)))

(defun write-raw (buffer data)
  (etypecase data
    (string (buf-write-ascii buffer data))
    (octet-vector (buf-write-bytes buffer data))))

(defun add-raw-token (tokens data) (with-token (buffer tokens) (write-raw buffer data)))
(defun open-dictionary (tokens) (add-raw-token tokens "<<"))
(defun close-dictionary (tokens) (add-raw-token tokens ">>"))
(defun open-array (tokens) (add-raw-token tokens "["))
(defun close-array (tokens) (add-raw-token tokens "]"))

(defun add-name-token (tokens name)
  "NAME is written as it is, with any # sequences it has."
  (with-token (buffer tokens)
    (buf-write-byte buffer 47)
    (buf-write-ascii buffer name)))

(defun add-integer-token (tokens n) (with-token (buffer tokens) (buf-write-int buffer n)))

(defun add-real-token (tokens value)
  "pdf_add_real, which always rounds to nine digits."
  (with-token (buffer tokens) (write-pdf-real-bytes buffer value 9)))

(defun add-reference-token (tokens number)
  (with-token (buffer tokens)
    (buf-write-int buffer number)
    (buf-write-ascii buffer " 0 R")))

(defun add-attributes (tokens text)
  "What the user wants in a dictionary, on lines of its own. It does not count as a token."
  (when (plusp (length text))
    (let ((buffer (tokens-buffer tokens)))
      (buf-write-byte buffer 10)
      (write-raw buffer text)
      (buf-write-byte buffer 10))))

(defun add-entry-tokens (tokens &rest entries)
  "ENTRIES are repetitions of a key, one of :NAME, :INTEGER and :REFERENCE, and a value."
  (loop for (key kind value) on entries by #'cdddr
        do (add-name-token tokens key)
           (ecase kind
             (:name (add-name-token tokens value))
             (:integer (add-integer-token tokens value))
             (:reference (add-reference-token tokens value)))))

(defun finish-tokens-stream (tokens data &key deflate)
  "End the dictionary being written and add DATA. With DEFLATE, DATA is compressed at the level of
the writer, and the filter and length are added to the dictionary; the length takes the room
pdf_dict_add_streaminfo leaves for it."
  (declare (type octet-vector data))
  (let ((buffer (tokens-buffer tokens))
        (level (pdf-writer-compress-level (tokens-writer tokens))))
    (cond (deflate
           (when (plusp level)
             (setf data (zlib-compress data :level (stream-compression-level
                                                    (pdf-writer-sink (tokens-writer tokens))
                                                    level)))
             (add-entry-tokens tokens "Filter" :name "FlateDecode"))
           (add-name-token tokens "Length")
           (buf-write-ascii buffer (format nil " ~14a" (format nil "~d >>" (length data)))))
          (t (close-dictionary tokens)))
    (buf-write-ascii buffer (load-time-value (format nil "~%stream~%")))
    (buf-write-bytes buffer data)
    (buf-write-ascii buffer (load-time-value (format nil "~%endstream")))))

(defun write-tokens-object (writer number level function)
  "Write the object NUMBER with the tokens FUNCTION adds to its argument. The object may go into an
object stream if the compression level for objects is LEVEL or more, never if LEVEL is NIL.
FUNCTION may allocate objects, but not write them."
  (pdf-begin-obj writer number level)
  (funcall function (make-tokens writer (current-buffer writer)))
  (pdf-end-obj writer)
  number)
