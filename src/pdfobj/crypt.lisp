(in-package #:lisptex.pdfobj)

;;; The ciphers and hashes of the standard security handler

(defun rc4 (key data)
  (declare (type octet-vector key data))
  (let ((state (make-array 256 :element-type 'octet)) (out (copy-seq data)) (i 0) (j 0))
    (declare (type octet i j))
    (dotimes (n 256) (setf (aref state n) n))
    (dotimes (n 256)
      (setf j (logand 255 (+ j (aref state n) (aref key (mod n (length key))))))
      (rotatef (aref state n) (aref state j)))
    (setf j 0)
    (dotimes (n (length data) out)
      (setf i (logand 255 (1+ i))
            j (logand 255 (+ j (aref state i))))
      (rotatef (aref state i) (aref state j))
      (setf (aref out n)
            (logxor (aref data n)
                    (aref state (logand 255 (+ (aref state i) (aref state j)))))))))

(declaim (inline times-x))
(defun times-x (n)
  (declare (type octet n))
  (logand 255 (logxor (ash n 1) (if (logbitp 7 n) #x1b 0))))

(defun field-product (a b)
  (declare (type octet a b))
  (let ((product 0))
    (declare (type octet product))
    (dotimes (i 8 product)
      (when (logbitp i b) (setf product (logxor product a)))
      (setf a (times-x a)))))

(defun make-aes-box ()
  (let ((box (make-array 256 :element-type 'octet)))
    (dotimes (n 256 box)
      (let ((inverse (or (loop for m from 1 below 256 when (= 1 (field-product n m)) return m) 0)))
        (setf (aref box n)
              (logxor #x63 (loop with sum = 0
                                 for turn from 0 to 4
                                 do (setf sum (logxor sum (logior
                                                           (logand 255 (ash inverse turn))
                                                           (ash inverse (- turn 8)))))
                                 finally (return sum))))))))

(defparameter *aes-box* (make-aes-box))
(defparameter *aes-inverse-box*
  (let ((box (make-array 256 :element-type 'octet)))
    (dotimes (n 256 box) (setf (aref box (aref *aes-box* n)) n))))
(declaim (type octet-vector *aes-box* *aes-inverse-box*))

(defun product-table (factor)
  (let ((table (make-array 256 :element-type 'octet)))
    (dotimes (n 256 table) (setf (aref table n) (field-product n factor)))))

(defun expand-aes-key (key)
  "The round keys one after the other."
  (declare (type octet-vector key))
  (let* ((size (length key)) (total (* 16 (+ (floor size 4) 7)))
         (keys (make-array total :element-type 'octet)) (constant 1))
    (declare (type octet constant) (type fixnum size total))
    (replace keys key)
    (loop for at from size below total by 4
          do (let ((word (subseq keys (- at 4) at)))
               (cond ((zerop (mod at size))
                      (setf word (map 'octet-vector (lambda (i) (aref *aes-box* (aref word i)))
                                      '(1 2 3 0))
                            (aref word 0) (logxor constant (aref word 0))
                            constant (times-x constant)))
                     ((and (> size 24) (= 16 (mod at size)))
                      (setf word (map 'octet-vector (lambda (c) (aref *aes-box* c)) word))))
               (dotimes (i 4)
                 (setf (aref keys (+ at i))
                       (logxor (aref keys (- (+ at i) size)) (aref word i))))))
    keys))

(defmacro define-mixer (name &rest factors)
  "A function that multiplies the columns of a block with the circulant matrix of FACTORS."
  (let ((tables (loop for nil in factors collect (gensym))))
    `(let ,(loop for table in tables for factor in factors
                 collect `(,table (product-table ,factor)))
       (declare (type octet-vector ,@tables))
       (defun ,name (block)
         (declare (type octet-vector block))
         (loop for at of-type fixnum below 16 by 4
               do (let ((a (aref block at)) (b (aref block (+ at 1)))
                        (c (aref block (+ at 2))) (d (aref block (+ at 3))))
                    (setf ,@(loop for row below 4
                                  append `((aref block (+ at ,row))
                                           (logxor
                                            ,@(loop for name in '(a b c d) for column from 0
                                                    collect `(aref ,(nth (mod (- column row) 4)
                                                                         tables)
                                                                   ,name))))))))))))

(define-mixer mix-columns 2 3 1 1)
(define-mixer unmix-columns 14 11 13 9)

(defun add-round-key (block keys round)
  (declare (type octet-vector block keys) (type fixnum round))
  (dotimes (i 16)
    (setf (aref block i) (logxor (aref block i) (aref keys (+ (* 16 round) i))))))

(defun substitute-and-shift (block box direction)
  (declare (type octet-vector block box) (type (member 1 -1) direction))
  (let ((old (copy-seq block)))
    (dotimes (column 4 block)
      (dotimes (row 4)
        (setf (aref block (+ row (* 4 column)))
              (aref box (aref old (+ row (* 4 (mod (+ column (* direction row)) 4))))))))))

(defun encrypt-block (block keys)
  (let ((rounds (1- (floor (length keys) 16))))
    (add-round-key block keys 0)
    (loop for round from 1 to rounds
          do (substitute-and-shift block *aes-box* 1)
             (when (< round rounds) (mix-columns block))
             (add-round-key block keys round))
    block))

(defun decrypt-block (block keys)
  (let ((rounds (1- (floor (length keys) 16))))
    (loop for round from rounds above 0
          do (add-round-key block keys round)
             (when (< round rounds) (unmix-columns block))
             (substitute-and-shift block *aes-inverse-box* -1))
    (add-round-key block keys 0)
    block))

(defun xor-into (block other)
  (map-into block #'logxor block other))

(defun aes-cbc-encrypt (key vector data)
  "DATA has a multiple of 16 octets."
  (let ((keys (expand-aes-key key)) (out (copy-seq data)) (previous vector))
    (loop for at from 0 below (length data) by 16
          do (setf previous (encrypt-block (xor-into (subseq data at (+ at 16)) previous) keys))
             (replace out previous :start1 at))
    out))

(defun aes-cbc-decrypt (key vector data)
  "The whole blocks of DATA, with their padding."
  (let* ((keys (expand-aes-key key)) (end (* 16 (floor (length data) 16)))
         (out (make-array end :element-type 'octet)) (previous vector))
    (loop for at from 0 below end by 16
          do (let ((block (subseq data at (+ at 16))))
               (replace out (xor-into (decrypt-block (copy-seq block) keys) previous) :start1 at)
               (setf previous block)))
    out))

(defun padding-size (data)
  "The number of octets to take off DATA, and whether the padding is wrong."
  (let* ((end (length data)) (pad (if (plusp end) (aref data (1- end)) 0))
         (count (loop for i from (1- end) downto (max 0 (- end (min pad 16)))
                      while (= (aref data i) pad) count t)))
    (cond ((> pad 16) (values 0 t))
          (t (values count (< count pad))))))

(defun decrypt-aes-text (key data)
  "DATA starts with the initialization vector. The second value is true if it is damaged."
  (if (< (length data) 32)
      (values (make-array 0 :element-type 'octet) t)
      (let ((out (aes-cbc-decrypt key (subseq data 0 16) (subseq data 16))))
        (multiple-value-bind (padding wrong-p) (padding-size out)
          (values (subseq out 0 (- (length out) padding))
                  (or wrong-p (plusp (mod (length data) 16))))))))

;;; SHA-2

(defun primes (count)
  (loop with found = '()
        for n from 2
        until (= (length found) count)
        do (when (notany (lambda (prime) (zerop (mod n prime))) found)
             (setf found (append found (list n))))
        finally (return found)))

(defun root-bits (n degree bits)
  "The first BITS bits of the fraction of the root of N."
  (let* ((target (ash n (* degree bits)))
         (root (loop with low = 0 and high = (ash (1+ n) bits)
                     while (< (1+ low) high)
                     do (let ((middle (floor (+ low high) 2)))
                          (if (<= (expt middle degree) target)
                              (setf low middle)
                              (setf high middle)))
                     finally (return low))))
    (ldb (byte bits 0) root)))

(defstruct (sha-family (:constructor make-sha-family (bits rounds turns)))
  "TURNS are the rotations of the four functions; a negative number is a shift."
  (bits 0) (rounds 0) (turns '())
  (constants (map 'vector (lambda (prime) (root-bits prime 3 bits)) (primes rounds))))

(defparameter *sha-32*
  (make-sha-family 32 64 '((2 13 22) (6 11 25) (7 18 -3) (17 19 -10))))
(defparameter *sha-64*
  (make-sha-family 64 80 '((28 34 39) (14 18 41) (1 8 -7) (19 61 -6))))

(defun sha-start (family primes)
  (loop for prime in primes collect (root-bits prime 2 (sha-family-bits family))))

(defun run-sha (family state data)
  (let* ((bits (sha-family-bits family)) (word (floor bits 8)) (size (* 16 word))
         (length (length data))
         (total (* size (ceiling (+ length 1 (* 2 word)) size)))
         (text (make-array total :element-type 'octet :initial-element 0))
         (w (make-array (sha-family-rounds family))))
    (replace text data)
    (setf (aref text length) #x80)
    (loop for i from (1- total) repeat 8 for shift from 0 by 8
          do (setf (aref text (- total 1 (floor shift 8))) (ldb (byte 8 shift) (* 8 length)))
             (progn i))
    (flet ((turned (n kind)
             (loop with sum = 0
                   for turn in (nth kind (sha-family-turns family))
                   do (setf sum (logxor sum (if (minusp turn)
                                                (ash n turn)
                                                (logior (ash n (- turn))
                                                        (ldb (byte bits 0)
                                                             (ash n (- bits turn)))))))
                   finally (return sum)))
           (sum (&rest terms) (ldb (byte bits 0) (reduce #'+ terms))))
      (loop for start from 0 below total by size
            do (dotimes (i 16)
                 (setf (aref w i) (loop with n = 0
                                        for j below word
                                        do (setf n (+ (* 256 n)
                                                      (aref text (+ start (* i word) j))))
                                        finally (return n))))
               (loop for i from 16 below (length w)
                     do (setf (aref w i) (sum (turned (aref w (- i 2)) 3) (aref w (- i 7))
                                              (turned (aref w (- i 15)) 2) (aref w (- i 16)))))
               (destructuring-bind (a b c d e f g h) state
                 (dotimes (i (length w))
                   (let ((one (sum h (turned e 1)
                                   (logxor (logand e f) (logandc1 e g))
                                   (aref (sha-family-constants family) i) (aref w i)))
                         (two (sum (turned a 0)
                                   (logxor (logand a b) (logand a c) (logand b c)))))
                     (setf h g g f f e e (sum d one) d c c b b a a (sum one two))))
                 (setf state (mapcar #'sum state (list a b c d e f g h))))))
    (let ((out (make-array (* 8 word) :element-type 'octet)))
      (loop for n in state for i from 0
            do (dotimes (j word)
                 (setf (aref out (+ (* i word) j))
                       (ldb (byte 8 (* 8 (- word 1 j))) n))))
      out)))

(defparameter *sha-256-start* (sha-start *sha-32* (primes 8)))
(defparameter *sha-512-start* (sha-start *sha-64* (primes 8)))
(defparameter *sha-384-start* (sha-start *sha-64* (nthcdr 8 (primes 16))))

(defun sha-256 (data) (run-sha *sha-32* *sha-256-start* data))
(defun sha-512 (data) (run-sha *sha-64* *sha-512-start* data))
(defun sha-384 (data) (subseq (run-sha *sha-64* *sha-384-start* data) 0 48))
