(in-package :lisptex.arith.tests)

;;; Routines with no TeX-level arithmetic of their own, observed through the
;;; engine feature that calls them.

(defun call-with-luatex-run (body function &key files)
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t)))))
    (unwind-protect
         (progn
           (loop for (name . octets) in files
                 do (with-open-file (stream (merge-pathnames name directory)
                                            :direction :output
                                            :element-type '(unsigned-byte 8))
                      (write-sequence octets stream)))
           (with-open-file (stream (merge-pathnames "in.tex" directory) :direction :output)
             (format stream "~A~A\\end~%" *preamble* body))
           (uiop:run-program '("luatex" "--ini" "--interaction=batchmode" "in.tex")
                             :directory directory :ignore-error-status t)
           (funcall function directory))
      (uiop:delete-directory-tree directory :validate t))))

(defun output-lines (directory &optional (name "out.txt"))
  (uiop:read-file-lines (merge-pathnames name directory) :external-format :latin-1))

(defun check-lines (label expected actual)
  (let ((wrong (loop for want in expected
                     for index from 0
                     for got = (pop actual)
                     unless (equal want got)
                       collect (list index want got))))
    (true (null wrong) "~a: ~d of ~d lines disagree, first ~s"
          label (length wrong) (length expected) (subseq wrong 0 (min 5 (length wrong))))))

(defmacro define-oracle-test (name &body body)
  `(define-test ,name
     (if (not (luatex-available-p))
         (skip "luatex is not on PATH")
         (let ((*random-state* (sb-ext:seed-random-state 20261224)))
           ,@body))))

(defmacro collecting-cases ((emit) &body body)
  (let ((tex (gensym "TEX"))
        (lines (gensym "LINES")))
    `(let ((,tex (make-string-output-stream))
           (,lines '()))
       (flet ((,emit (source &rest expected)
                (write-line source ,tex)
                (dolist (line expected)
                  (push line ,lines))))
         ,@body)
       (values (get-output-stream-string ,tex) (nreverse ,lines)))))

(defun random-sequence-cases ()
  (collecting-cases (emit)
    (dolist (seed (append (list 0 1 -1 2 +infinity+ (- +infinity+) 268435455 268435456)
                          (loop repeat 60 collect (signed +infinity+))))
      (let ((generator (make-random-generator seed)))
        (emit (format nil "\\setrandomseed ~D \\W{\\the\\randomseed}" seed)
              (format nil "~D" (random-generator-seed generator)))
        (dotimes (i 150)
          (if (zerop (random 3))
              (emit "\\W{\\normaldeviate}"
                    (format nil "~D" (normal-deviate generator)))
              (let ((x (signed (pick 2 1000 70000 +infinity+))))
                (emit (format nil "\\W{\\uniformdeviate ~D}" x)
                      (format nil "~D" (uniform-deviate generator x))))))
        (when (zerop (random 4))
          (let ((other (signed +infinity+))
                (x (signed +infinity+)))
            (initialize-randoms generator other)
            (let ((uniform (uniform-deviate generator x))
                  (normal (normal-deviate generator)))
              (emit (format nil "\\directlua{tex.init_rand(~D)}~
                                 \\W{\\directlua{tex.sprint(tostring(tex.uniform_rand(~D)) .. ' ' .. ~
                                 tex.normal_rand())}}\\W{\\the\\randomseed}"
                            other x)
                    (format nil "~D ~D" uniform normal)
                    (format nil "~D" (random-generator-seed generator))))))))))

(define-oracle-test random-sequences-agree-with-luatex
  (multiple-value-bind (body expected) (random-sequence-cases)
    (call-with-luatex-run body (lambda (directory)
                                 (check-lines "random" expected (output-lines directory))))))

(defun font-metric-case (index)
  (let* ((size (pick 655360 655361 (+ 1 (random 100000000))))
         (limit (min (* 3 size) 200000000)))
    (flet ((dimension-value () (1+ (random limit))))
      (let ((ascender (dimension-value))
            (capital (dimension-value))
            (descender (dimension-value))
            (period (dimension-value))
            (quad (dimension-value))
            (x-height (dimension-value)))
        (let ((ascent (divide-scaled ascender size 3))
              (cap-height (divide-scaled capital size 3))
              (descent (- (divide-scaled descender size 3))))
          (values
           (format nil "p~D={~D,~D,~D,~D,~D,~D,~D}"
                   index size ascender capital descender period quad x-height)
           (format nil "/FontName /Probe~D /Flags 34 /FontBBox [ 0 ~D ~D ~D ] /Ascent ~D ~
                        /CapHeight ~D /Descent ~D /ItalicAngle 0 /StemV ~D /XHeight ~D"
                   index descent (divide-scaled quad size 3) (max ascent cap-height) ascent
                   cap-height descent (divide-scaled (truncate period 3) size 3)
                   (divide-scaled x-height size 3))))))))

(define-oracle-test divide-scaled-agrees-with-font-descriptors
  (let ((specs '())
        (expected '())
        (count 200))
    (dotimes (index count)
      (multiple-value-bind (spec line) (font-metric-case index)
        (push spec specs)
        (push line expected)))
    (let ((body (format nil "\\outputmode=1 \\pdfvariable compresslevel=0 ~
                             \\pdfvariable objcompresslevel=0
\\directlua{local specs={~{~A~^,~}}
callback.register('define_font', function(name)
  local s = specs[name]
  local function char(w, h, d, i) return { width = w, height = h, depth = d, index = i } end
  return { name = name, psname = 'Probe' .. name:sub(2), size = s[1], designsize = s[1],
    characters = { [104] = char(s[2], s[2], 0, 104), [72] = char(s[3], s[3], 0, 72),
      [121] = char(1, 0, s[4], 121), [46] = char(s[5], 1, 0, 46) },
    parameters = { quad = s[6], x_height = s[7] },
    type = 'real', format = 'unknown', embedding = 'no' }
end)}
~{\\pdfextension mapline {=p~D Probe~:*~D}\\font\\f=p~:*~D \\shipout\\hbox{\\f hHy.}~%~}"
                        (reverse specs)
                        (loop for index below count collect index))))
      (call-with-luatex-run
       body
       (lambda (directory)
         (let ((found (make-hash-table :test #'equal)))
           (dolist (line (output-lines directory "in.pdf"))
             (let ((start (search "/FontName /Probe" line))
                   (end (search " >>" line)))
               (when (and start end)
                 (let ((descriptor (subseq line start end)))
                   (setf (gethash (subseq descriptor 0 (search " /Flags" descriptor)) found)
                         descriptor)))))
           (check-lines "descriptor" (reverse expected)
                        (loop for want in (reverse expected)
                              collect (gethash (subseq want 0 (search " /Flags" want))
                                               found)))))))))

(defun crc32 (octets)
  (let ((crc #xFFFFFFFF))
    (loop for octet across octets
          do (setf crc (logxor crc octet))
             (dotimes (i 8)
               (setf crc (if (oddp crc) (logxor (ash crc -1) #xEDB88320) (ash crc -1)))))
    (logxor crc #xFFFFFFFF)))

(defun big-endian (value)
  (loop for shift in '(-24 -16 -8 0)
        collect (ldb (byte 8 0) (ash value shift))))

(defun png-chunk (type data)
  (let ((body (coerce (append (map 'list #'char-code type) data) 'vector)))
    (append (big-endian (length data)) (coerce body 'list) (big-endian (crc32 body)))))

(defun zlib-stored (data)
  (let ((a 1) (b 0) (length (length data)))
    (dolist (octet data)
      (setf a (mod (+ a octet) 65521)
            b (mod (+ b a) 65521)))
    (append (list #x78 1 1 (ldb (byte 8 0) length) (ldb (byte 8 8) length)
                  (ldb (byte 8 0) (lognot length)) (ldb (byte 8 8) (lognot length)))
            data
            (big-endian (+ (ash b 16) a)))))

(defun png (width height x-per-metre y-per-metre)
  (coerce (append '(137 80 78 71 13 10 26 10)
                  (png-chunk "IHDR" (append (big-endian width) (big-endian height)
                                            '(8 0 0 0 0)))
                  (png-chunk "pHYs" (append (big-endian x-per-metre) (big-endian y-per-metre)
                                            '(1)))
                  (png-chunk "IDAT" (zlib-stored
                                     (loop repeat (* height (1+ width)) collect 0)))
                  (png-chunk "IEND" '()))
          '(vector (unsigned-byte 8))))

(define-oracle-test ext-xn-over-d-agrees-with-image-scaling
  (let ((files '())
        (bodies '())
        (expected '()))
    (dotimes (index 150)
      (let* ((name (format nil "i~D.png" index))
             (x (1+ (random (pick 8 300))))
             (y (1+ (random (pick 8 100))))
             (per-metre (lambda () (round (pick 72 96 150 300 600 1200 (+ 10 (random 2000)))
                                          0.0254d0)))
             (wanted (lambda () (pick (1+ (random 1000)) (1+ (random 30000000))))))
        (push (cons name (png x y (funcall per-metre) (funcall per-metre))) files)
        (let ((width (funcall wanted))
              (height (funcall wanted)))
          (push (format nil "\\directlua{local m = img.scan{filename='~A'}
local function show(t) local n = img.node(t) ~
texio.write_nl(17, n.width .. ' ' .. n.height .. ' ' .. n.depth) end
texio.write_nl(17, m.xsize .. ' ' .. m.ysize .. ' ' .. m.xres .. ' ' .. m.yres)
show{filename='~0@*~A'} show{filename='~0@*~A', width=~D} show{filename='~0@*~A', height=~2@*~D}}"
                        name width height)
                bodies)
          (push (list x y width height) expected))))
    (call-with-luatex-run
     (format nil "\\directlua{io.output('img.txt')
local nl = texio.write_nl
function texio.write_nl(t, s) if t == 17 then io.write(s, string.char(10)) else nl(t, s) end end}
~{~A~%~}\\directlua{io.close()}" (reverse bodies))
     (lambda (directory)
       (let ((lines (output-lines directory "img.txt")))
         (check-lines
          "image"
          (loop for (x y width height) in (reverse expected)
                for header = (first lines)
                append (destructuring-bind (xsize ysize xres yres)
                           (mapcar #'parse-integer (uiop:split-string (or header "0 0 1 1")))
                         (assert (and (= x xsize) (= y ysize)))
                         (let ((w (ext-xn-over-d 473628672 x (* 100 xres)))
                               (h (ext-xn-over-d 473628672 y (* 100 yres))))
                           (list header
                                 (format nil "~D ~D 0" w h)
                                 (format nil "~D ~D 0" width (ext-xn-over-d width h w))
                                 (format nil "~D ~D 0" (ext-xn-over-d height w h) height))))
                do (setf lines (nthcdr 4 lines)))
          (output-lines directory "img.txt"))))
     :files files)))

(defun expanded-width (width expansion)
  (round-xn-over-d width (+ 1000 expansion) 1000))

(defun expected-expansion (width hsize stretch shrink factor)
  "The glyph expansion factor of a line of four equal characters set to HSIZE."
  (let* ((excess (- hsize (* 4 width)))
         (limit (if (plusp excess) stretch shrink))
         (delta (if (plusp excess)
                    (- (expanded-width width stretch) width)
                    (- width (expanded-width width (- shrink)))))
         (total (* 4 (if (plusp delta) (round-xn-over-d delta factor 1000) 0))))
    (if (or (zerop excess) (not (plusp total)))
        0
        (let ((ratio (max -1000 (min 1000 (divide-scaled-n (coerce excess 'double-float)
                                                           (coerce total 'double-float)
                                                           1000d0)))))
          (* 1000 (max (- shrink)
                       (min stretch (ext-xn-over-d (* ratio factor) limit 1000000))))))))

(define-oracle-test font-expansion-agrees-with-luatex
  (let* ((fonts (loop for index below 60
                      collect (list index (+ 327680 (random 2000000))
                                    (pick 1000 (1+ (random 100)) (1+ (random 1000)))
                                    (pick 500 (1+ (random 50)) (1+ (random 500)))
                                    (pick 1000 (1+ (random 1000))))))
         (widths (call-with-luatex-run
                  (format nil "~:{\\font\\f=cmr10 at ~*~Dsp \\setbox0=\\hbox{\\f m}\\W{\\number\\wd0}~*~*~*~%~}"
                          fonts)
                  (lambda (directory) (mapcar #'parse-integer (output-lines directory))))))
    (multiple-value-bind (body expected)
        (collecting-cases (emit)
          (loop for (index size stretch shrink factor) in fonts
                for width in widths
                for name = (format nil "\\f~{~C~}"
                                   (map 'list (lambda (digit) (code-char (+ 97 (digit-char-p digit))))
                                        (format nil "~D" index)))
                do (emit (format nil "\\font~A=cmr10 at ~Dsp \\expandglyphsinfont~:*~:*~A ~
                                      ~*~D ~D 1 \\efcode~A`m=~D"
                                 name size stretch shrink name factor))
                   (dotimes (i 25)
                     (let* ((reach (max 2 (truncate (* 4 width (max stretch shrink)) 500000)))
                            (hsize (+ (* 4 width) (- (random (* 2 reach)) reach))))
                       (emit (format nil "\\hsize=~Dsp \\setbox0=\\vbox{\\noindent~A mmmm\\par~
                                          \\global\\setbox1=\\lastbox}\\G"
                                     hsize name)
                             (let ((factor (expected-expansion width hsize stretch shrink factor)))
                               (format nil "~D ~:*~D ~:*~D ~:*~D " factor)))))))
      (call-with-luatex-run
       (format nil "\\adjustspacing=2 \\parfillskip=0pt \\parindent=0pt \\tolerance=10000
\\def\\G{\\W{\\directlua{local s = '' for n in node.traverse_id(node.id('glyph'), ~
tex.box[1].head) do s = s .. n.expansion_factor .. ' ' end tex.sprint(s)}}}
~A" body)
       (lambda (directory) (check-lines "expansion" expected (output-lines directory)))))))

(define-oracle-test round-xn-over-d-agrees-with-protrusion
  (flet ((margin (quad code)
           (let ((width (round-xn-over-d quad code 1000)))
             (if (zerop width)
                 "0pt"
                 (format nil "~Apt" (format-scaled (- width)))))))
    (multiple-value-bind (body expected)
        (collecting-cases (emit)
          (dotimes (i 1500)
            (let ((quad (signed (pick 2000 2000000 +max-dimen+)))
                  (left (signed 1000))
                  (right (signed 1000)))
              (emit (format nil "\\fontdimen6\\f=~Dsp \\lpcode\\f`.=~D \\rpcode\\f`.=~D ~
                                 \\setbox0=\\vbox{\\noindent\\f .aa.\\par~
                                 \\global\\setbox1=\\lastbox}~
                                 \\W{\\leftmarginkern1|\\rightmarginkern1}"
                            quad left right)
                    (format nil "~A|~A" (margin quad left) (margin quad right))))))
      (call-with-luatex-run
       (format nil "\\font\\f=cmr10 \\protrudechars=2 \\hsize=300pt \\parindent=0pt~%~A" body)
       (lambda (directory) (check-lines "protrusion" expected (output-lines directory)))))))

(define-oracle-test vet-glue-agrees-with-shipped-positions
  (let ((bodies '())
        (expected '()))
    (dotimes (index 300)
      (let* ((shrinking (zerop (random 2)))
             (amounts (loop repeat (1+ (random 5))
                            collect (pick (1+ (random 5)) (1+ (random 70000))
                                          (1+ (random 10000000)))))
             (total (reduce #'+ amounts))
             (excess (pick (random 70000) (random 100000000)
                           (- +max-dimen+ (random 1000))
                           (+ 999999000 (random 2000))))
             (ratio (make-glue-ratio excess total)))
        (push (format nil "\\setbox3=\\hbox to ~Dsp{~@[\\kern ~Dsp~]~
                           \\latelua{P()}~{~A\\latelua{P()}~}}\\shipout\\box3"
                      (if shrinking 0 excess)
                      (and shrinking excess)
                      (loop for amount in amounts
                            collect (format nil "\\directlua{tex.setglue(0,0,~
                                             ~:[~D,0,2,0~;0,~D,0,2~])}\\hskip\\skip0"
                                            shrinking amount)))
              bodies)
        (push (loop for amount in (cons 0 amounts)
                    sum amount into reached
                    collect (let ((set (vet-glue ratio reached)))
                              (if shrinking (- set) set)))
              expected)))
    (call-with-luatex-run
     (format nil "\\directlua{out = io.open('pos.txt', 'w')
function P() out:write((pdf.getpos()), string.char(10)) end}
~{~A~%~}\\directlua{out:close()}" (reverse bodies))
     (lambda (directory)
       (let ((positions (mapcar #'parse-integer (output-lines directory "pos.txt"))))
         (check-lines "positions"
                      (apply #'append (reverse expected))
                      (loop for offsets in (reverse expected)
                            for count = (length offsets)
                            for group = (subseq positions 0 (min count (length positions)))
                            do (setf positions (nthcdr count positions))
                            append (mapcar (lambda (position) (- position (first group)))
                                           group))))))))

(defun glue-amount (limit)
  (pick 0 (signed 10) (signed 70000) (signed limit)))

(define-oracle-test glue-printing-agrees-with-luatex
  (multiple-value-bind (body expected)
      (collecting-cases (emit)
        (dotimes (i 1500)
          (let ((width (signed +max-dimen+))
                (stretch (glue-amount +max-dimen+))
                (shrink (glue-amount +max-dimen+))
                (stretch-order (random 5))
                (shrink-order (random 5)))
            (emit (format nil "\\directlua{tex.setglue(0,~D,~D,~D,~D,~D)}\\W{\\the\\skip0}"
                          width stretch shrink stretch-order shrink-order)
                  (with-output-to-string (out)
                    (print-glue width :normal out "pt")
                    (loop for (label amount order)
                            in (list (list " plus " stretch stretch-order)
                                     (list " minus " shrink shrink-order))
                          unless (zerop amount)
                            do (write-string label out)
                               (print-glue amount (elt '(:normal :fi :fil :fill :filll) order)
                                           out "pt")))))))
    (call-with-luatex-run
     body
     (lambda (directory) (check-lines "\\the\\skip" expected (output-lines directory))))))

(define-oracle-test glue-set-display-agrees-with-luatex
  (let ((bodies
          (loop repeat 600
                collect (let ((amount (* (pick 1 1 -1)
                                         (pick (1+ (random 5)) (1+ (random 70000))
                                               (1+ (random 100000000)))))
                              (order (random 5))
                              (difference (pick (random 3) (random 70000) (random 1000000000))))
                          (if (zerop (random 2))
                              (format nil "\\directlua{tex.setglue(0,0,~D,0,~D,0)}~
                                           \\setbox0=\\hbox to ~Dsp{\\hskip\\skip0}"
                                      amount order difference)
                              (format nil "\\directlua{tex.setglue(0,0,0,~D,0,~D)}~
                                           \\setbox0=\\hbox to 0sp{\\kern ~Dsp\\hskip\\skip0}"
                                      amount order difference))))))
    (call-with-luatex-run
     (format nil "\\showboxbreadth=10 \\showboxdepth=10
\\def\\S{\\W{\\directlua{local b = tex.box[0] ~
tex.sprint(string.format(\"\\csstring\\%.17g \\csstring\\%d \\csstring\\%d\", ~
b.glue_set, b.glue_order, b.glue_sign))}}\\showbox0 \\noindent\\par}
~{~A\\S~%~}" bodies)
     (lambda (directory)
       (let ((shown (loop with lines = (output-lines directory "in.log")
                          for (line next) on lines
                          when (and (uiop:string-prefix-p "> \\box0=" line) next)
                            collect (let* ((start (search "glue set " next))
                                           (end (and start (search ", direction" next))))
                                      (if start (subseq next (+ start 9) end) ""))))
             (measured (output-lines directory)))
         (true (= (length bodies) (length shown) (length measured))
               "~d boxes, ~d shown, ~d measured"
               (length bodies) (length shown) (length measured))
         (check-lines
          "glue set"
          (loop for line in measured
                collect (destructuring-bind (ratio order sign) (uiop:split-string line)
                          (let ((ratio (coerce (let ((*read-default-float-format* 'double-float))
                                                 (read-from-string ratio))
                                               'single-float))
                                (order (elt '(:normal :fi :fil :fill :filll)
                                            (parse-integer order))))
                            (if (or (string= sign "0") (zerop ratio))
                                ""
                                (format nil "~:[~;- ~]~A" (string= sign "2")
                                        (format-glue-set ratio order))))))
          shown))))))
