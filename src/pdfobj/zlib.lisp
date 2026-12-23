(in-package #:lisptex.pdfobj)

(cffi:define-foreign-library libz
  (:darwin (:or "libz.1.dylib" "libz.dylib"))
  (:unix (:or "libz.so.1" "libz.so"))
  (t (:default "libz")))

(cffi:use-foreign-library libz)

(defconstant +z-ok+ 0)
(defconstant +z-stream-end+ 1)
(defconstant +z-need-dict+ 2)
(defconstant +z-errno+ -1)
(defconstant +z-stream-error+ -2)
(defconstant +z-data-error+ -3)
(defconstant +z-mem-error+ -4)
(defconstant +z-buf-error+ -5)
(defconstant +z-version-error+ -6)

(defconstant +z-no-flush+ 0)
(defconstant +z-finish+ 4)

(cffi:defcstruct z-stream
  (next-in :pointer)
  (avail-in :uint)
  (total-in :ulong)
  (next-out :pointer)
  (avail-out :uint)
  (total-out :ulong)
  (msg :pointer)
  (state :pointer)
  (zalloc :pointer)
  (zfree :pointer)
  (opaque :pointer)
  (data-type :int)
  (adler :ulong)
  (reserved :ulong))

(cffi:defcfun ("zlibVersion" %zlib-version) :string)

(cffi:defcfun ("compressBound" %compress-bound) :ulong
  (source-len :ulong))

(cffi:defcfun ("compress2" %compress2) :int
  (dest :pointer)
  (dest-len :pointer)
  (source :pointer)
  (source-len :ulong)
  (level :int))

(cffi:defcfun ("inflateInit_" %inflate-init) :int
  (strm :pointer)
  (version :string)
  (stream-size :int))

(cffi:defcfun ("inflate" %inflate) :int
  (strm :pointer)
  (flush :int))

(cffi:defcfun ("inflateEnd" %inflate-end) :int
  (strm :pointer))

(defun zlib-version ()
  (%zlib-version))

(defun zlib-error-string (code)
  (case code
    (#.+z-stream-error+ "stream error")
    (#.+z-data-error+ "data error")
    (#.+z-mem-error+ "memory error")
    (#.+z-buf-error+ "buffer error")
    (#.+z-version-error+ "version mismatch")
    (#.+z-need-dict+ "preset dictionary required")
    (otherwise (format nil "zlib status ~D" code))))

(defun zlib-compress (octets &key (level 6))
  (declare (type octet-vector octets)
           (type (integer 0 9) level))
  (let* ((src-len (length octets))
         (bound (%compress-bound src-len))
         (alloc-src (max 1 src-len))
         (alloc-dst (max 16 bound)))
    (declare (type fixnum src-len alloc-src alloc-dst))
    (cffi:with-foreign-objects ((src-buf :uint8 alloc-src)
                                (dst-buf :uint8 alloc-dst)
                                (dst-len-ptr :ulong))
      (dotimes (i src-len)
        (setf (cffi:mem-aref src-buf :uint8 i) (aref octets i)))
      (setf (cffi:mem-ref dst-len-ptr :ulong) alloc-dst)
      (let ((rc (%compress2 dst-buf dst-len-ptr src-buf src-len level)))
        (unless (= rc +z-ok+)
          (error 'pdf-zlib-error
                 :code rc
                 :message (format nil "compress2 failed: ~A" (zlib-error-string rc))))
        (let* ((out-len (the fixnum (cffi:mem-ref dst-len-ptr :ulong)))
               (out (make-array out-len :element-type 'octet)))
          (declare (type fixnum out-len)
                   (type octet-vector out))
          (dotimes (i out-len)
            (setf (aref out i) (cffi:mem-aref dst-buf :uint8 i)))
          out)))))

(defun zlib-decompress (octets &key (initial-size 4096))
  (declare (type octet-vector octets)
           (type fixnum initial-size))
  (let* ((src-len (length octets))
         (chunk-size (max 256 initial-size))
         (out-buf (make-byte-buffer (max chunk-size (* 2 src-len)))))
    (declare (type fixnum src-len chunk-size))
    (when (zerop src-len)
      (error 'pdf-zlib-error :code +z-data-error+ :message "empty zlib stream"))
    (cffi:with-foreign-objects ((strm '(:struct z-stream))
                                (src-buf :uint8 src-len)
                                (chunk-buf :uint8 chunk-size))
      (dotimes (i (cffi:foreign-type-size '(:struct z-stream)))
        (setf (cffi:mem-aref strm :uint8 i) 0))
      (dotimes (i src-len)
        (setf (cffi:mem-aref src-buf :uint8 i) (aref octets i)))
      (cffi:with-foreign-slots ((next-in avail-in) strm (:struct z-stream))
        (setf next-in src-buf
              avail-in src-len))
      (let ((init-rc (%inflate-init strm (%zlib-version) (cffi:foreign-type-size '(:struct z-stream)))))
        (unless (= init-rc +z-ok+)
          (error 'pdf-zlib-error
                 :code init-rc
                 :message (format nil "inflateInit_ failed: ~A" (zlib-error-string init-rc)))))
      (unwind-protect
           (loop
             (cffi:with-foreign-slots ((next-out avail-out) strm (:struct z-stream))
               (setf next-out chunk-buf
                     avail-out chunk-size))
             (let ((rc (%inflate strm +z-no-flush+)))
               (let* ((left (cffi:foreign-slot-value strm '(:struct z-stream) 'avail-out))
                      (produced (the fixnum (- chunk-size left))))
                 (declare (type fixnum left produced))
                 (when (> produced 0)
                   (buf-ensure out-buf produced)
                   (let ((dst (byte-buffer-data out-buf))
                         (pos (byte-buffer-length out-buf)))
                     (declare (type octet-vector dst)
                              (type fixnum pos))
                     (dotimes (i produced)
                       (setf (aref dst (+ pos i)) (cffi:mem-aref chunk-buf :uint8 i)))
                     (setf (byte-buffer-length out-buf) (the fixnum (+ pos produced))))))
               (cond
                 ((= rc +z-stream-end+)
                  (return (buf-to-octets out-buf)))
                 ((= rc +z-ok+)
                  (when (and (zerop (cffi:foreign-slot-value strm '(:struct z-stream) 'avail-in))
                             (= (cffi:foreign-slot-value strm '(:struct z-stream) 'avail-out) chunk-size))
                    (error 'pdf-zlib-error
                           :code +z-buf-error+
                           :message "truncated zlib stream")))
                 (t
                  (error 'pdf-zlib-error
                         :code rc
                         :message (format nil "inflate failed: ~A" (zlib-error-string rc)))))))
        (%inflate-end strm)))))
