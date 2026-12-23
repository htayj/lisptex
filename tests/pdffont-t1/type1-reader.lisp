(in-package :lisptex.pdffont-t1.tests)

(defstruct parsed
  clear subrs glyphs)

(defun decrypt (octets key skip)
  (let ((plain '()))
    (loop for cipher across octets
          do (push (logxor cipher (ash key -8)) plain)
             (setf key (mod (+ (* (+ cipher key) 52845) 22719) 65536)))
    (coerce (nthcdr skip (nreverse plain)) 'octets)))

(defun encrypt (octets key)
  (map 'octets (lambda (plain)
                 (let ((cipher (logxor plain (ash key -8))))
                   (setf key (mod (+ (* (+ cipher key) 52845) 22719) 65536))
                   cipher))
       octets))

(defun pfb-segments (octets)
  (loop with i = 0
        for kind = (aref octets (1+ i))
        until (= kind 3)
        collect (let* ((length (loop for k below 4
                                     sum (ash (aref octets (+ i 2 k)) (* 8 k))))
                       (start (+ i 6)))
                  (setf i (+ start length))
                  (cons kind (subseq octets start i)))))

(defun hex-octets (text)
  (let ((digits (remove-if-not (lambda (c) (digit-char-p c 16)) text)))
    (coerce (loop for i from 0 below (1- (length digits)) by 2
                  collect (parse-integer digits :start i :end (+ i 2) :radix 16))
            'octets)))

(defun split-type1 (octets)
  "The clear text and the encrypted octets of a PFA or PFB file."
  (if (= (aref octets 0) 128)
      (let ((segments (pfb-segments octets)))
        (values (latin1-text (cdr (first segments))) (cdr (second segments))))
      (let* ((text (latin1-text octets))
             (end (+ (search "currentfile eexec" text) 18)))
        (values (subseq text 0 end) (hex-octets (subseq text end))))))

(defun parse-private (octets)
  "Subrs as (number . plain) and glyphs as (name . plain), in file order. A length followed
by RD or -| introduces binary data; everything else is skipped token by token."
  (let ((len-iv 4) (subrs '()) (glyphs '()) (previous '()) (i 0) (n (length octets)))
    (flet ((space-p (byte) (member byte '(9 10 13 32))))
      (loop
        (loop while (and (< i n) (space-p (aref octets i))) do (incf i))
        (when (>= i n) (return))
        (let* ((end (or (position-if #'space-p octets :start i) n))
               (token (latin1-text (subseq octets i end))))
          (setf i end)
          (cond ((and (member token '("RD" "-|") :test #'string=)
                      previous (every #'digit-char-p (first previous)))
                 (let* ((length (parse-integer (first previous)))
                        (data (decrypt (subseq octets (1+ i) (+ 1 i length)) 4330 len-iv))
                        (key (second previous)))
                   (incf i (1+ length))
                   (if (char= (char key 0) #\/)
                       (push (cons (subseq key 1) data) glyphs)
                       (push (cons (parse-integer key) data) subrs))))
                ((equal (first previous) "/lenIV") (setf len-iv (parse-integer token))))
          (push token previous)
          (when (string= token "closefile") (return)))))
    (values (nreverse subrs) (nreverse glyphs))))

(defun parse-parts (clear encrypted)
  (multiple-value-bind (subrs glyphs) (parse-private (decrypt encrypted 55665 4))
    (make-parsed :clear clear :subrs subrs :glyphs glyphs)))

(defun parse-source (octets)
  (multiple-value-call #'parse-parts (split-type1 octets)))

(defun parse-program (program)
  (let ((octets (font-program-octets program)) (end (font-program-length1 program)))
    (parse-parts (latin1-text (subseq octets 0 end))
                 (subseq octets end (+ end (font-program-length2 program))))))

(defun clear-encoding (clear)
  "The (code . name) pairs written as `dup code /name put' lines."
  (with-input-from-string (s clear)
    (loop for line = (read-line s nil)
          while line
          when (and (eql 0 (search "dup " line)) (search " put" line))
            collect (let ((slash (position #\/ line)))
                      (cons (parse-integer line :start 4 :end (1- slash))
                            (subseq line (1+ slash) (search " put" line)))))))
