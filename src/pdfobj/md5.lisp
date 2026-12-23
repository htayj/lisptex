(in-package #:lisptex.pdfobj)

(deftype u32 () '(unsigned-byte 32))

(defparameter +md5-shifts+
  (make-array 64
              :element-type '(unsigned-byte 8)
              :initial-contents
              '(7 12 17 22  7 12 17 22  7 12 17 22  7 12 17 22
                5  9 14 20  5  9 14 20  5  9 14 20  5  9 14 20
                4 11 16 23  4 11 16 23  4 11 16 23  4 11 16 23
                6 10 15 21  6 10 15 21  6 10 15 21  6 10 15 21)))

(defparameter +md5-k+
  (make-array 64
              :element-type 'u32
              :initial-contents
              '(#xd76aa478 #xe8c7b756 #x242070db #xc1bdceee
                #xf57c0faf #x4787c62a #xa8304613 #xfd469501
                #x698098d8 #x8b44f7af #xffff5bb1 #x895cd7be
                #x6b901122 #xfd987193 #xa679438e #x49b40821
                #xf61e2562 #xc040b340 #x265e5a51 #xe9b6c7aa
                #xd62f105d #x02441453 #xd8a1e681 #xe7d3fbc8
                #x21e1cde6 #xc33707d6 #xf4d50d87 #x455a14ed
                #xa9e3e905 #xfcefa3f8 #x676f02d9 #x8d2a4c8a
                #xfffa3942 #x8771f681 #x6d9d6122 #xfde5380c
                #xa4beea44 #x4bdecfa9 #xf6bb4b60 #xbebfbc70
                #x289b7ec6 #xeaa127fa #xd4ef3085 #x04881d05
                #xd9d4d039 #xe6db99e5 #x1fa27cf8 #xc4ac5665
                #xf4292244 #x432aff97 #xab9423a7 #xfc93a039
                #x655b59c3 #x8f0ccc92 #xffeff47d #x85845dd1
                #x6fa87e4f #xfe2ce6e0 #xa3014314 #x4e0811a1
                #xf7537e82 #xbd3af235 #x2ad7d2bb #xeb86d391)))

(declaim (inline u32+ u32-rotl))

(defun u32+ (a b)
  (declare (type u32 a b))
  (logand #xFFFFFFFF (+ a b)))

(defun u32-rotl (x s)
  (declare (type u32 x)
           (type (unsigned-byte 8) s))
  (logand #xFFFFFFFF (logior (ash x s) (ash x (- s 32)))))

(defun md5-octets (octets)
  (declare (type octet-vector octets))
  (let* ((orig-len (length octets))
         (bit-len (* orig-len 8))
         (rem (mod (+ orig-len 1) 64))
         (pad-zeros (if (<= rem 56) (- 56 rem) (+ (- 64 rem) 56)))
         (total-len (+ orig-len 1 pad-zeros 8))
         (padded (make-array total-len :element-type 'octet :initial-element 0))
         (a0 #x67452301)
         (b0 #xefcdab89)
         (c0 #x98badcfe)
         (d0 #x10325476)
         (m (make-array 16 :element-type 'u32 :initial-element 0)))
    (declare (type fixnum orig-len rem pad-zeros total-len)
             (type octet-vector padded)
             (type u32 a0 b0 c0 d0)
             (type (simple-array u32 (16)) m))
    (replace padded octets :end1 orig-len :end2 orig-len)
    (setf (aref padded orig-len) #x80)
    (dotimes (i 8)
      (setf (aref padded (+ (- total-len 8) i))
            (logand #xFF (ash bit-len (* -8 i)))))
    (loop for offset of-type fixnum from 0 below total-len by 64
          do (dotimes (j 16)
               (let ((idx (+ offset (* 4 j))))
                 (setf (aref m j)
                       (logior (aref padded idx)
                               (ash (aref padded (+ idx 1)) 8)
                               (ash (aref padded (+ idx 2)) 16)
                               (ash (aref padded (+ idx 3)) 24)))))
             (let ((a a0) (b b0) (c c0) (d d0))
               (declare (type u32 a b c d))
               (dotimes (i 64)
                 (let ((f 0) (g 0))
                   (declare (type u32 f) (type fixnum g))
                   (cond
                     ((< i 16)
                      (setf f (logior (logand b c) (logand (logand #xFFFFFFFF (lognot b)) d))
                            g i))
                     ((< i 32)
                      (setf f (logior (logand d b) (logand (logand #xFFFFFFFF (lognot d)) c))
                            g (mod (+ (* 5 i) 1) 16)))
                     ((< i 48)
                      (setf f (logxor b c d)
                            g (mod (+ (* 3 i) 5) 16)))
                     (t
                      (setf f (logxor c (logior b (logand #xFFFFFFFF (lognot d))))
                            g (mod (* 7 i) 16))))
                   (let ((temp d))
                     (setf d c
                           c b
                           b (u32+ b (u32-rotl (u32+ (u32+ a f) (u32+ (aref +md5-k+ i) (aref m g)))
                                               (aref +md5-shifts+ i)))
                           a temp))))
               (setf a0 (u32+ a0 a)
                     b0 (u32+ b0 b)
                     c0 (u32+ c0 c)
                     d0 (u32+ d0 d))))
    (let ((digest (make-array 16 :element-type 'octet)))
      (declare (type (simple-array octet (16)) digest))
      (loop for word in (list a0 b0 c0 d0)
            for base from 0 by 4
            do (dotimes (k 4)
                 (setf (aref digest (+ base k))
                       (logand #xFF (ash word (* -8 k))))))
      digest)))

(defun md5-string (string)
  (declare (type string string))
  (md5-octets (string-to-octets string)))

(defparameter +hex-upper+ "0123456789ABCDEF")
(defparameter +hex-lower+ "0123456789abcdef")

(defun octets-to-hex (octets &key (uppercase t))
  (declare (type octet-vector octets))
  (let* ((len (length octets))
         (table (if uppercase +hex-upper+ +hex-lower+))
         (out (make-string (* 2 len))))
    (declare (type fixnum len)
             (type simple-string table out))
    (dotimes (i len)
      (let ((b (aref octets i)))
        (setf (char out (* 2 i)) (char table (ash b -4))
              (char out (1+ (* 2 i))) (char table (logand b #x0F)))))
    out))
