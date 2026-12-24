(in-package :lisptex.main)

;;; The recorder of web2c's openclose.c: a file that names what a run read and wrote.

(defstruct (recorder (:constructor make-recorder (program directory)))
  (program "" :type string)
  (directory nil :type (or null pathname))
  (path nil :type (or null pathname))
  (stream nil :type (or null stream)))

(defun recorder-file (recorder name)
  (merge-pathnames (sb-ext:parse-native-namestring (concatenate 'string name ".fls"))
                   (or (recorder-directory recorder) *default-pathname-defaults*)))

(defun start-recorder (recorder)
  (let ((path (recorder-file recorder (format nil "~A~D" (recorder-program recorder)
                                              (sb-posix:getpid)))))
    (setf (recorder-path recorder) path
          (recorder-stream recorder) (open path :direction :output :if-exists :supersede
                                                :element-type '(unsigned-byte 8)))
    (write-record recorder "PWD" (sb-posix:getcwd))))

(defun write-record (recorder kind name)
  (let ((stream (recorder-stream recorder)))
    (flet ((put (text)
             (write-sequence (if (stringp text)
                                 (sb-ext:string-to-octets text :external-format :utf-8)
                                 text)
                             stream)))
      (put kind)
      (put " ")
      (put name)
      (write-byte 10 stream)
      (finish-output stream))))

(defun record (recorder kind name)
  "Add NAME, a string or octets, under KIND: INPUT or OUTPUT. The first record creates the file."
  (unless (recorder-stream recorder)
    (start-recorder recorder))
  (write-record recorder kind name))

(defun finish-recorder (recorder jobname)
  "Close the file and call it after JOBNAME, or leave the name it has if there was no job."
  (when (recorder-stream recorder)
    (close (recorder-stream recorder))
    (when jobname
      (sb-posix:rename (sb-ext:native-namestring (recorder-path recorder))
                       (sb-ext:native-namestring (recorder-file recorder jobname))))
    (setf (recorder-stream recorder) nil)))
