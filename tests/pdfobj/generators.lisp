(in-package #:lisptex.pdfobj.tests)

(defun list->octets (bytes)
  (let ((vec (make-array (length bytes) :element-type '(unsigned-byte 8))))
    (loop for b in bytes
          for i from 0
          do (setf (aref vec i) b))
    vec))

(def-generator pdf-byte-list (&optional (min-len 0) (max-len 32))
  (generator (list (integer 0 255) :min-length min-len :max-length max-len)))

(def-generator pdf-name-byte ()
  (generator
   (or (integer 65 90)
       (integer 97 122)
       (integer 48 57)
       (integer 1 47)
       (integer 58 64)
       (integer 91 96)
       (integer 123 255))))

(def-generator pdf-name-gen ()
  (generator
   (map (lambda (bytes)
          (let ((s (make-string (length bytes))))
            (loop for b in bytes
                  for i from 0
                  do (setf (char s i) (code-char b)))
            (pdf-name s)))
        (list (pdf-name-byte) :min-length 0 :max-length 16))))

(def-generator pdf-string-gen ()
  (generator
   (map (lambda (hex-flag bytes)
          (pdf-string (list->octets bytes) :hex-p (= hex-flag 1)))
        (integer 0 1)
        (pdf-byte-list 0 40))))

(def-generator pdf-real-quantized-gen (&optional (digits 4))
  (let ((scale (expt 10 digits)))
    (generator
     (map (lambda (sign int-part frac-part)
            (let* ((f (if (zerop (mod frac-part scale)) 1 frac-part))
                   (val (* (if (zerop sign) 1 -1)
                           (+ (float int-part 1.0d0)
                              (/ (float f 1.0d0) (float scale 1.0d0))))))
              (pdf-real val)))
          (integer 0 1)
          (integer 0 100000)
          (integer 1 (1- scale))))))

(def-generator pdf-ref-gen (&optional (max-obj 20))
  (generator
   (map (lambda (n) (pdf-ref n 0))
        (integer 1 max-obj))))

(def-generator pdf-atom-gen (&optional (max-obj 20) (digits 4))
  (generator
   (or (map (lambda (x) (declare (ignore x)) +pdf-null+) (integer 0 0))
       (map (lambda (b) (pdf-bool (= b 1))) (integer 0 1))
       (map (lambda (n) (pdf-int n)) (integer -1000000 1000000))
       (pdf-real-quantized-gen digits)
       (pdf-name-gen)
       (pdf-string-gen)
       (pdf-ref-gen max-obj))))

(def-generator pdf-tree-gen (max-obj digits)
  (generator
   (or (pdf-atom-gen max-obj digits)
       (map (lambda (elems) (make-pdf-array elems))
            (list (pdf-tree-gen max-obj digits) :min-length 0 :max-length 6))
       (map (lambda (pairs)
              (make-pdf-dict
               (loop for (k v) in pairs
                     collect (cons (pdf-name-value k) v))))
            (list (tuple (pdf-name-gen) (pdf-tree-gen max-obj digits))
                  :min-length 0 :max-length 6)))))

(def-generator pdf-stream-gen (max-obj digits)
  (generator
   (map (lambda (pairs payload)
          (let ((dict (make-pdf-dict
                       (loop for (k v) in pairs
                             for key = (pdf-name-value k)
                             unless (or (string= key "Length")
                                        (string= key "Filter")
                                        (string= key "DecodeParms"))
                             collect (cons key v)))))
            (pdf-stream dict (list->octets payload))))
        (list (tuple (pdf-name-gen) (pdf-tree-gen max-obj digits))
              :min-length 0 :max-length 4)
        (pdf-byte-list 0 128))))

(def-generator pdf-top-object-gen (max-obj digits)
  (generator
   (or (map (lambda (x) (declare (ignore x)) +pdf-null+) (integer 0 0))
       (map (lambda (b) (pdf-bool (= b 1))) (integer 0 1))
       (map (lambda (n) (pdf-int n)) (integer -1000000 1000000))
       (pdf-real-quantized-gen digits)
       (pdf-name-gen)
       (pdf-string-gen)
       (map (lambda (elems) (make-pdf-array elems))
            (list (pdf-tree-gen max-obj digits) :min-length 0 :max-length 6))
       (map (lambda (pairs)
              (make-pdf-dict
               (loop for (k v) in pairs
                     collect (cons (pdf-name-value k) v))))
            (list (tuple (pdf-name-gen) (pdf-tree-gen max-obj digits))
                  :min-length 0 :max-length 6)))))

(def-generator pdf-indirect-spec-gen (max-obj digits)
  (generator
   (or (map (lambda (obj) (list :object obj))
            (pdf-top-object-gen max-obj digits))
       (map (lambda (stm) (list :stream stm))
            (pdf-stream-gen max-obj digits))
       (map (lambda (x) (declare (ignore x)) (list :unused))
            (integer 0 0)))))

(def-generator pdf-graph-spec-gen ()
  (generator
   (chain ((n (integer 1 12)))
     (generator
      (tuple (integer 0 9)
             (integer 0 3)
             (integer 2 6)
             (list (pdf-indirect-spec-gen n 4) :length n))))))
