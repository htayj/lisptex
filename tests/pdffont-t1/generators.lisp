(in-package :lisptex.pdffont-t1.tests)

(defparameter *glyph-names*
  #("A" "B" "a" "b" "one" "acute" "grave" "dotlessi" "A.sc" "f_f" "Zcaron" "a1"))

(defparameter *accent-codes* #(65 66 97 98 49 194 193 245 68))

(defun op-generator ()
  (c:generator (c:tuple (integer 0 7) (integer -1500 1500) (integer 0 1500))))

(defun font-spec-generator ()
  "A font spec: option bits, subr bodies, glyph bodies and glyph choices."
  (c:generator
   (c:tuple (integer 0 1048575)
            (list (list (op-generator) :max-length 5) :max-length 8)
            (list (c:tuple (integer 0 99) (list (op-generator) :max-length 6))
                  :min-length 1 :max-length 12)
            (list (integer 0 99) :max-length 6))))

(defstruct model
  "What a spec says a font contains, before any encoding or encryption."
  (options 0) len-iv subrs glyphs chosen)

(defstruct body
  octets (calls '()) (parts '()) (returns t))

(defun number-octets (n)
  (cond ((<= -107 n 107) (list (+ n 139)))
        ((<= 108 n 1131) (multiple-value-bind (high low) (floor (- n 108) 256)
                           (list (+ 247 high) low)))
        ((<= -1131 n -108) (multiple-value-bind (high low) (floor (- (- n) 108) 256)
                             (list (+ 251 high) low)))
        (t (cons 255 (loop for shift in '(24 16 8 0) collect (ldb (byte 8 shift) n))))))

(defun code (&rest items)
  "Charstring octets for ITEMS: integers are operands, lists are literal command bytes."
  (loop for item in items append (if (listp item) item (number-octets item))))

(defun op-code (op subrs calls)
  "Octets for OP and the number of the subr it calls, if any. SUBRS counts callable subrs."
  (destructuring-bind (kind a b) op
    (let ((target (and (plusp subrs) (+ 4 (mod b subrs)))))
      (case kind
        (0 (values (code a b '(5)) calls))
        ((1 2) (if target
                   (values (code target '(10)) (cons target calls))
                   (values (code '(9)) calls)))
        (3 (if target
               (values (code target 1 3 '(12 16) '(12 17) '(10)) (cons target calls))
               (values (code '(12 0)) calls)))
        (4 (values (code a b '(1)) calls))
        (5 (values (code (* a 1000) (1+ b) '(12 12) '(22)) calls))
        (6 (values (code a b a b a b '(8)) calls))
        (t (values (code '(9)) calls))))))

(defun synthetic-p (model)
  "Does the font repeat its /Subrs array, as synthetic fonts do? LuaTeX then keeps everything."
  (and (model-subrs model) (= 7 (ldb (byte 3 15) (model-options model)))))

(defun make-op-body (ops subrs prologue epilogue)
  (let ((octets prologue) (calls '()))
    (dolist (op ops)
      (multiple-value-bind (code new-calls) (op-code op subrs calls)
        (setf octets (append octets code) calls new-calls)))
    (make-body :octets (coerce (append octets epilogue) 'octets) :calls calls)))

(defun option-p (model bit)
  (logbitp bit (model-options model)))

(defun decode-spec (spec)
  (destructuring-bind (options subrs glyphs chosen) spec
    (let* ((names (subseq *glyph-names* 0 (length glyphs)))
           (fixed (loop repeat 4 collect (make-body :octets (coerce '(11) 'octets))))
           (bodies
             (loop for ops in subrs
                   for index from 0
                   for returns = (not (and ops (logbitp 0 options) (zerop (mod index 3))))
                   for body = (make-op-body ops index '() (and returns '(11)))
                   do (setf (body-returns body) returns)
                   collect body))
           (outlines
             (loop for (kind ops) in glyphs
                   for name across names
                   collect
                   (cons name
                         (if (zerop (mod kind 4))
                             (let ((base (aref *accent-codes* (mod kind 9)))
                                   (accent (aref *accent-codes* (mod (floor kind 4) 9))))
                               (make-body
                                :octets (coerce (code 10 500 '(13) 0 20 30 base accent '(12 6))
                                                'octets)
                                :parts (list (standard-glyph-name base)
                                             (standard-glyph-name accent))))
                             (make-op-body ops (length subrs) (code 10 500 '(13)) '(14))))))
           (notdef (cons ".notdef" (make-op-body '() 0 (code 0 250 '(13)) '(14)))))
      (make-model :options options
                  :len-iv (if (logbitp 1 options) 4 (mod (ash options -12) 7))
                  :subrs (and subrs (append fixed bodies))
                  :glyphs (if (logbitp 2 options)
                              (cons notdef outlines)
                              (append outlines (list notdef)))
                  :chosen (remove-duplicates
                           (loop for choice in chosen
                                 collect (aref names (mod choice (length names))))
                           :test #'string=)))))

(defun model-codes (model)
  "The font's own encoding as (code . name) pairs."
  (if (option-p model 3)
      (loop for code below 256
            for name = (standard-glyph-name code)
            when (assoc name (remove ".notdef" (model-glyphs model) :key #'car :test #'string=)
                        :test #'string=)
              collect (cons code name))
      (loop for (name) in (model-glyphs model)
            for code from 40 by 3
            unless (string= name ".notdef") collect (cons code name))))

(defun encoding-lines (model)
  (let ((codes (model-codes model)))
    (cond ((option-p model 3) '("/Encoding StandardEncoding def"))
          ((option-p model 4)
           (append '("/Encoding [")
                   (loop for start below 256 by 8
                         collect (format nil "~{/~a~^ ~}"
                                         (loop for code from start below (+ start 8)
                                               collect (or (cdr (assoc code codes)) ".notdef"))))
                   '("] readonly def")))
          (t
           (append '("/Encoding 256 array" "0 1 255 {1 index exch /.notdef put} for")
                   (loop for (code . name) in codes
                         collect (format nil "dup ~d /~a put" code name))
                   '("readonly def"))))))

(defun subr-count (model)
  "The declared size of the /Subrs array, which may exceed the number of subrs."
  (+ (length (model-subrs model)) (if (option-p model 11) 2 0)))

(defun render-type1 (model &optional (font-name "Test-Font"))
  "MODEL as a PFA or PFB file."
  (let* ((bar (option-p model 5))
         (open (if bar "-|" "RD"))
         (close (cond ((option-p model 6) "noaccess put") (bar "|") (t "NP")))
         (eol (if (option-p model 7) (code-char 13) (code-char 10)))
         (pfa (option-p model 8))
         (clear (make-string-output-stream))
         (private (make-string-output-stream)))
    (labels ((line (stream control &rest arguments)
               (format stream "~?~a" control arguments eol))
             (data (body)
               (latin1-text (encrypt (concatenate 'octets (make-list (model-len-iv model)
                                                                     :initial-element 0)
                                                  (body-octets body))
                                     4330)))
             (entry (key body close)
               (let ((data (data body)))
                 (line private "~a ~d ~a ~a ~a" key (length data) open data close))))
      (line clear "%!PS-AdobeFont-1.0: Test 001.000")
      (line clear "11 dict begin")
      (line clear "/FontInfo 9 dict dup begin")
      (line clear "/ItalicAngle ~a def" (if (option-p model 9) "-14.04" "0"))
      (line clear "end readonly def")
      (line clear "/FontName /~a def" font-name)
      (dolist (text (encoding-lines model)) (line clear "~a" text))
      (line clear "/FontType 1 def")
      (line clear "/UniqueID 5000793 def")
      (line clear (if (option-p model 10)
                      "/FontBBox{-40 -250 1009 750}readonly def"
                      "/FontBBox [ -40 -250 1009.9 750 ] readonly def"))
      (line clear "currentdict end")
      (format clear "currentfile eexec~a" eol)
      (format private "~a" (map 'string #'code-char '(200 1 2 3)))
      (line private "dup /Private 15 dict dup begin")
      (line private "/RD {string currentfile exch readstring pop} executeonly def")
      (line private "/UniqueID 5000793 def")
      (line private "/StdVW [69 ]def")
      (line private "/lenIV ~d def" (model-len-iv model))
      (cond ((model-subrs model)
             (loop repeat (if (synthetic-p model) 2 1)
                   for first = t then nil
                   do (unless first
                        (loop for i below 7 do (line private "/Filler~d ~d def" i i)))
                      (line private "/Subrs ~d array" (subr-count model))
                      (loop for body in (model-subrs model)
                            for number from 0
                            do (entry (format nil "dup ~d" number) body close))
                      (line private "ND")))
            ((option-p model 11)
             (line private "/Subrs 0 array")
             (line private "ND")))
      (cond ((option-p model 12)
             (line private "2 index")
             (line private "dup/CharStrings")
             (line private "~d dict dup begin" (length (model-glyphs model))))
            (t (line private "2 index /CharStrings ~d dict dup begin"
                     (length (model-glyphs model)))))
      (loop for (name . body) in (model-glyphs model)
            do (entry (format nil "/~a" name) body (if bar "|-" "ND")))
      (line private "end")
      (line private "end")
      (line private "readonly put")
      (line private "dup/FontName get exch definefont pop")
      (line private "mark currentfile closefile")
      (let ((clear (latin1 (get-output-stream-string clear)))
            (cipher (encrypt (latin1 (get-output-stream-string private)) 55665))
            (trailer (latin1 (format nil "~v@{~a~:*~}~*~%cleartomark~%" 512 "0"))))
        (flet ((segment (kind octets)
                 (concatenate 'octets (list 128 kind)
                              (loop for shift in '(0 8 16 24)
                                    collect (ldb (byte 8 shift) (length octets)))
                              octets)))
          (if pfa
              (concatenate 'octets clear
                           (latin1 (with-output-to-string (s)
                                     (loop for byte across cipher
                                           for column from 1
                                           do (format s "~(~2,'0x~)" byte)
                                              (when (zerop (mod column 32)) (terpri s)))
                                     (terpri s)))
                           trailer)
              (concatenate 'octets (segment 1 clear) (segment 2 cipher) (segment 1 trailer)
                           '(128 3))))))))

(defun reachable-glyphs (model names)
  (when (synthetic-p model)
    (return-from reachable-glyphs (mapcar #'car (model-glyphs model))))
  (let ((seen '()))
    (labels ((visit (name)
               (let ((entry (assoc name (model-glyphs model) :test #'string=)))
                 (when (and entry (not (member name seen :test #'string=)))
                   (push name seen)
                   (mapc #'visit (body-parts (cdr entry)))))))
      (mapc #'visit (cons ".notdef" names)))
    seen))

(defun reachable-subrs (model glyphs)
  (let ((seen '()))
    (labels ((visit (number)
               (unless (member number seen)
                 (push number seen)
                 (mapc #'visit (body-calls (nth number (model-subrs model)))))))
      (loop for (name . body) in (model-glyphs model)
            when (member name glyphs :test #'string=)
              do (mapc #'visit (body-calls body))))
    seen))
