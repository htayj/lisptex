(in-package :lisptex.synctex)

(cffi:define-foreign-library libz
  (:darwin (:or "libz.1.dylib" "libz.dylib"))
  (:unix (:or "libz.so.1" "libz.so"))
  (t (:default "libz")))

(cffi:use-foreign-library libz)

(cffi:defcfun ("gzopen" %gzopen) :pointer
  (path :pointer)
  (mode :string))

(cffi:defcfun ("gzwrite" %gzwrite) :int
  (file :pointer)
  (buf :pointer)
  (len :uint))

(cffi:defcfun ("gzread" %gzread) :int
  (file :pointer)
  (buf :pointer)
  (len :uint))

(cffi:defcfun ("gzclose" %gzclose) :int
  (file :pointer))

(defconstant +writer-buffer-size+ 16384)

(deftype octet () '(unsigned-byte 8))
(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))

(defstruct (sync-writer (:constructor %make-sync-writer))
  (gzip-p nil :type boolean)
  (gz-handle nil)
  (stream nil)
  (buffer (make-array +writer-buffer-size+ :element-type 'octet) :type octet-vector)
  (fill 0 :type fixnum)
  (error-p nil :type boolean))

(defun path-c-octets (path)
  (sb-ext:string-to-octets path :external-format :utf-8 :null-terminate t))

(defun open-sync-writer (path gzip-p)
  (if gzip-p
      (let* ((c-path (path-c-octets path))
             (handle (sb-sys:with-pinned-objects (c-path)
                       (%gzopen (sb-sys:vector-sap c-path) "wb"))))
        (unless (cffi:null-pointer-p handle)
          (%make-sync-writer :gzip-p t :gz-handle handle)))
      (let ((stream (handler-case
                        (open (sb-ext:parse-native-namestring path)
                              :direction :output
                              :if-exists :supersede
                              :element-type 'octet)
                      (file-error () nil))))
        (when stream
          (%make-sync-writer :gzip-p nil :stream stream)))))

(defun flush-sync-writer (writer)
  (declare (type sync-writer writer))
  (let ((count (sync-writer-fill writer)))
    (declare (type fixnum count))
    (when (plusp count)
      (setf (sync-writer-fill writer) 0)
      (cond ((sync-writer-error-p writer)
             (return-from flush-sync-writer nil))
            ((sync-writer-gzip-p writer)
             (let* ((buf (sync-writer-buffer writer))
                    (written (sb-sys:with-pinned-objects (buf)
                               (%gzwrite (sync-writer-gz-handle writer)
                                         (sb-sys:vector-sap buf)
                                         count))))
               (when (/= written count)
                 (setf (sync-writer-error-p writer) t)
                 (return-from flush-sync-writer nil))))
            (t
             (handler-case
                 (write-sequence (sync-writer-buffer writer) (sync-writer-stream writer)
                                 :start 0 :end count)
               (stream-error ()
                 (setf (sync-writer-error-p writer) t)
                 (return-from flush-sync-writer nil)))))))
  t)

(defun close-sync-writer (writer)
  (declare (type sync-writer writer))
  (let ((ok (flush-sync-writer writer)))
    (if (sync-writer-gzip-p writer)
        (let ((handle (shiftf (sync-writer-gz-handle writer) nil)))
          (when handle
            (unless (zerop (%gzclose handle))
              (setf ok nil))))
        (let ((stream (shiftf (sync-writer-stream writer) nil)))
          (when stream
            (handler-case (close stream)
              (stream-error () (setf ok nil))))))
    ok))

(declaim (inline writer-put-byte))
(defun writer-put-byte (writer byte)
  (declare (type sync-writer writer) (type octet byte))
  (let ((fill (sync-writer-fill writer)))
    (declare (type fixnum fill))
    (when (= fill +writer-buffer-size+)
      (unless (flush-sync-writer writer)
        (return-from writer-put-byte nil))
      (setf fill 0))
    (setf (aref (sync-writer-buffer writer) fill) byte
          (sync-writer-fill writer) (1+ fill))
    t))

(defun writer-put-octets (writer octets)
  (declare (type sync-writer writer) (type octet-vector octets))
  (let ((len (length octets))
        (pos 0))
    (declare (type fixnum len pos))
    (loop while (< pos len)
          do (let* ((fill (sync-writer-fill writer))
                    (space (- +writer-buffer-size+ fill)))
               (declare (type fixnum fill space))
               (when (zerop space)
                 (unless (flush-sync-writer writer)
                   (return-from writer-put-octets -1))
                 (setf fill 0 space +writer-buffer-size+))
               (let ((chunk (min space (- len pos))))
                 (replace (sync-writer-buffer writer) octets
                          :start1 fill :end1 (+ fill chunk)
                          :start2 pos :end2 (+ pos chunk))
                 (setf (sync-writer-fill writer) (+ fill chunk))
                 (incf pos chunk))))
    len))

(defun writer-put-ascii (writer string)
  (declare (type sync-writer writer) (type string string))
  (let ((len (length string)))
    (declare (type fixnum len))
    (dotimes (i len len)
      (unless (writer-put-byte writer (char-code (char string i)))
        (return -1)))))

(defun writer-put-utf8 (writer string)
  (declare (type sync-writer writer) (type string string))
  (let ((octets (sb-ext:string-to-octets string :external-format :utf-8)))
    (writer-put-octets writer octets)))

(defun writer-put-int (writer value)
  (declare (type sync-writer writer) (type integer value))
  (let ((digits (make-array 24 :element-type 'octet))
        (count 0)
        (written 0)
        (n value))
    (declare (dynamic-extent digits) (type fixnum count written))
    (when (< n 0)
      (unless (writer-put-byte writer 45)
        (return-from writer-put-int -1))
      (setf n (- n)
            written 1))
    (cond ((zerop n)
           (unless (writer-put-byte writer 48)
             (return-from writer-put-int -1))
           (incf written))
          (t
           (loop while (plusp n)
                 do (multiple-value-bind (q r) (truncate n 10)
                      (setf (aref digits count) (+ 48 r)
                            count (1+ count)
                            n q)))
           (loop for i from (1- count) downto 0
                 do (unless (writer-put-byte writer (aref digits i))
                      (return-from writer-put-int -1))
                    (incf written))))
    written))

(defun read-gzip-octets (path)
  (let* ((c-path (path-c-octets (if (pathnamep path) (sb-ext:native-namestring path) path)))
         (handle (sb-sys:with-pinned-objects (c-path)
                   (%gzopen (sb-sys:vector-sap c-path) "rb"))))
    (when (cffi:null-pointer-p handle)
      (error "cannot open gzip file ~A" path))
    (unwind-protect
         (let ((chunk (make-array 16384 :element-type 'octet))
               (out (make-array 0 :element-type 'octet :adjustable t :fill-pointer 0)))
           (loop for n = (sb-sys:with-pinned-objects (chunk)
                           (%gzread handle (sb-sys:vector-sap chunk) 16384))
                 while (> n 0)
                 do (let ((old (length out)))
                      (adjust-array out (+ old n) :fill-pointer (+ old n))
                      (replace out chunk :start1 old :end2 n))
                 finally (when (< n 0)
                           (error "gzread error on ~A" path)))
           (coerce out 'octet-vector))
      (%gzclose handle))))

(defun unlink-file (path)
  (handler-case (progn (sb-posix:unlink path) 0)
    (sb-posix:syscall-error (condition) (sb-posix:syscall-errno condition))))

(defun rename-file-posix (from to)
  (handler-case (progn (sb-posix:rename from to) t)
    (sb-posix:syscall-error () nil)))
