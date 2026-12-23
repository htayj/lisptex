(in-package #:lisptex.tokens)

(defgeneric source-read-line (source)
  (:documentation "Next raw line as (values octets length), without its terminator and untrimmed, or NIL at end of input. The octets may be reused by the next call."))
(defgeneric source-last-line-p (source)
  (:documentation "True when no further line will be returned; only pseudo files know this in advance."))
(defgeneric source-close (source))

(defmethod source-last-line-p (source) (declare (ignore source)) nil)
(defmethod source-close (source) (declare (ignore source)) nil)

(defstruct (line-reader (:constructor %make-line-reader))
  (refill (constantly 0) :type function)
  (close nil :type (or null function))
  (chunk (make-array 4096 :element-type 'octet) :type octets)
  (pos 0 :type index)
  (end 0 :type index)
  (eof nil :type boolean)
  (line (make-array 256 :element-type 'octet) :type octets))

(defun make-line-reader (refill &key (chunk-size 4096) close)
  "REFILL is called with an octet buffer and returns how many octets it stored at its start; zero means end of input."
  (%make-line-reader :refill refill :close close
                     :chunk (make-array (max 1 chunk-size) :element-type 'octet)))

(defun reader-fill (reader)
  (declare (type line-reader reader))
  (if (line-reader-eof reader)
      nil
      (let ((n (funcall (line-reader-refill reader) (line-reader-chunk reader))))
        (setf (line-reader-pos reader) 0
              (line-reader-end reader) n)
        (if (plusp n) t (progn (setf (line-reader-eof reader) t) nil)))))

(defmethod source-read-line ((reader line-reader))
  (declare (optimize speed))
  (let ((line (line-reader-line reader))
        (length 0)
        (terminator nil))
    (declare (type octets line) (type index length))
    (loop
      (when (and (>= (line-reader-pos reader) (line-reader-end reader))
                 (not (reader-fill reader)))
        (return))
      (let ((b (aref (line-reader-chunk reader) (line-reader-pos reader))))
        (incf (line-reader-pos reader))
        (when (or (= b 10) (= b 13))
          (setf terminator b)
          (return))
        (when (= length (length line))
          (setf line (replace (make-array (* 2 length) :element-type 'octet) line)
                (line-reader-line reader) line))
        (setf (aref line length) b)
        (incf length)))
    (cond ((and (null terminator) (zerop length)) nil)
          (t
           (when (and (eql terminator 13)
                      (or (< (line-reader-pos reader) (line-reader-end reader))
                          (reader-fill reader))
                      (= 10 (aref (line-reader-chunk reader) (line-reader-pos reader))))
             (incf (line-reader-pos reader)))
           (values line length)))))

(defmethod source-close ((reader line-reader))
  (let ((close (line-reader-close reader)))
    (when close
      (setf (line-reader-close reader) nil)
      (funcall close))))

(defun make-chunked-source (chunks)
  "A line source fed by a list of octet vectors, one per refill."
  (let ((chunks (remove 0 chunks :key #'length)))
    (make-line-reader (lambda (buffer)
                        (if chunks
                            (let ((chunk (pop chunks)))
                              (replace buffer chunk)
                              (length chunk))
                            0))
                      :chunk-size (reduce #'max chunks :key #'length :initial-value 1))))

(defun make-octets-source (octets &key (chunk-size 4096))
  (let ((position 0) (total (length octets)))
    (make-line-reader (lambda (buffer)
                        (let ((n (min (length buffer) (- total position))))
                          (replace buffer octets :start2 position :end2 (+ position n))
                          (incf position n)
                          n))
                      :chunk-size chunk-size)))

(defun make-string-source (string)
  (make-octets-source (string-to-octets string)))

(defun make-stream-source (stream &key (chunk-size 4096) close)
  (make-line-reader (lambda (buffer) (read-sequence buffer stream))
                    :chunk-size chunk-size
                    :close (and close (lambda () (close stream)))))

(defun make-file-source (pathname)
  (make-stream-source (open pathname :element-type 'octet) :close t))

(defstruct (pseudo-file (:constructor %make-pseudo-file))
  (lines '() :type list))

(defun make-pseudo-file (lines)
  "A line source over a list of octet vectors, as built by \\scantokens."
  (%make-pseudo-file :lines (mapcar #'to-octets lines)))

(defmethod source-read-line ((source pseudo-file))
  (and (pseudo-file-lines source)
       (let ((line (pop (pseudo-file-lines source))))
         (values line (length line)))))

(defmethod source-last-line-p ((source pseudo-file))
  (null (pseudo-file-lines source)))
