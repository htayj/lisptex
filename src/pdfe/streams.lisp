(in-package :lisptex.pdfe)

;;; Reading streams. A stream of the document is read by one reader at a time; its READING slot has
;;; the octets left, and an attempt to start reading it again gives nothing.

(defparameter *nothing* (make-array 0 :element-type '(unsigned-byte 8)))

(defun stop-reading (source) (setf (pdf:pp-stream-reading source) nil))

(defun whole-stream (source decode-p)
  "ppstream_all: the data, empty if a filter fails, where LuaTeX returns memory it has not
written to. The stream is then being read."
  (cond ((pdf:pp-stream-reading source) *nothing*)
        (t (setf (pdf:pp-stream-reading source) *nothing*)
           (multiple-value-bind (data failed) (pdf:pp-stream-octets source decode-p)
             (if failed *nothing* data)))))

(defun next-chunk (source)
  "The next buffer of what is left of SOURCE."
  (let* ((rest (pdf:pp-stream-reading source))
         (size (min (length rest) pdf:+filter-buffer+)))
    (setf (pdf:pp-stream-reading source) (subseq rest size))
    (subseq rest 0 size)))

(defun first-chunk (source decode-p)
  (cond ((pdf:pp-stream-reading source) *nothing*)
        (t (setf (pdf:pp-stream-reading source)
                 (multiple-value-bind (data failed) (pdf:pp-stream-octets source decode-p)
                   (if failed (pdf:full-buffers data) data)))
           (next-chunk source))))

(defun push-data (state data)
  (lua:lua-push-bytes state data)
  (push-int state (length data))
  2)

(defun close-stream (stream)
  (unless (eq (stream-reader-state stream) :closed)
    (stop-reading (stream-reader-source stream))
    (setf (stream-reader-state stream) :closed
          (stream-reader-decode-p stream) nil)))

(defun read-whole-stream (library state)
  (let ((stream (check-object library state 1 :stream)))
    (cond ((null stream) 0)
          (t (close-stream stream)
             (let ((data (with-pplib-log (library)
                           (whole-stream (stream-reader-source stream)
                                         (and (lua:lua-boolean-p state 2)
                                              (lua:lua-to-boolean state 2))))))
               (stop-reading (stream-reader-source stream))
               (push-data state data))))))

(defpdfe "readwholestream" (read-whole-stream library state))
(defmetamethod :stream "__call" (read-whole-stream library state))

(defpdfe "openstream"
  (let ((stream (check-object library state 1 :stream)))
    (cond ((null stream) 0)
          (t (when (eq (stream-reader-state stream) :closed)
               (when (> (lua:lua-get-top state) 1)
                 (setf (stream-reader-decode-p stream) (lua:lua-boolean-p state 2)))
               (setf (stream-reader-state stream) :opened))
             (lua:lua-push-boolean state t)
             1))))

(defpdfe "closestream"
  (let ((stream (check-object library state 1 :stream)))
    (when stream (close-stream stream))
    0))

(defpdfe "readfromstream"
  (let ((stream (check-object library state 1 :stream)))
    (if (null stream)
        0
        (let ((source (stream-reader-source stream)))
          (ecase (stream-reader-state stream)
            (:closed 0)
            (:opened (setf (stream-reader-state stream) :reading)
             (push-data state (with-pplib-log (library)
                                (first-chunk source (stream-reader-decode-p stream)))))
            (:reading (push-data state (if (pdf:pp-stream-reading source)
                                           (next-chunk source)
                                           *nothing*))))))))
