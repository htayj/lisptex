(in-package :lisptex.pdfbackend.tests)

;;; Fonts with one-byte codes that are not Type 1: TrueType and OpenType files named in map lines, and
;;; bitmaps from PK files. Both sides find the files in the directory of the run.

(defun without-default-map (&rest commands)
  "COMMANDS after one that drops the default map, so that a font without a line needs a PK file."
  (cons '(:map "" :file) commands))

(defun octets-of-text (text) (map '(simple-array (unsigned-byte 8) (*)) #'char-code text))

(defun encoding-file (names)
  "An encoding with NAMES, pairs of a code and a glyph name."
  (octets-of-text (format nil "/Test [~%~{/~a~%~}] def~%"
                          (loop for code below 256
                                collect (or (second (assoc code names)) ".notdef")))))

(defun truetype-files ()
  "The TrueType files there are for the tests, by name."
  (loop for name in '("mpchessfont.ttf" "DejaVuSans.ttf" "Rajdhani-Regular.ttf" "amiri-regular.ttf")
        for path = (or (find-tex-file name)
                       (let ((directory (uiop:getenvp "LISPTEX_TEST_FONTS")))
                         (and directory
                              (uiop:native-namestring
                               (probe-file (concatenate 'string directory "/" name))))))
        when path collect path))

(defun table-of (octets tag)
  "The offset of the table TAG in a TrueType file."
  (flet ((u (at n) (loop with v = 0 for i from at below (+ at n)
                         do (setf v (+ (* 256 v) (aref octets i))) finally (return v))))
    (loop for i below (u 4 2)
          for at = (+ 12 (* 16 i))
          when (string= tag (map 'string #'code-char (subseq octets at (+ at 4))))
            return (u (+ at 8) 4))))

(defun with-word (octets position value)
  (let ((copy (copy-seq octets)))
    (setf (aref copy position) (ash value -8) (aref copy (1+ position)) (logand value 255))
    copy))

(defun with-old-os2 (octets)
  "LuaTeX stops at versions of the OS/2 table above 3."
  (with-word octets (table-of octets "OS/2") 3))

(defparameter *glyph-names*
  '((72 "H") (101 "e") (108 "l") (111 "o") (97 "a") (98 "index5") (99 "uni0041") (100 "uni00E9")
    (103 "macron") (104 "Delta") (105 "eacute") (106 "index0x10") (107 "index010")
    (109 "Eacute")))

(defun map-text (font file &key encoding (mark "<") (name "Name") (options ""))
  (format nil "=~a ~a ~@[<~a ~]~a ~a~a" font name encoding options mark file))

(defun same-with-files-p (files settings commands &rest pages)
  (let ((*run-files* files)) (apply #'same-p settings commands pages)))

(defun truetype-case (octets names text &key (settings '()) (more '()) (mark "<"))
  (same-with-files-p
   (list (list "font.ttf" octets) (list "test.enc" (encoding-file names)))
   (append settings '(:compress-level 0 :minor-version 5))
   (append (list (list :map (map-text "cmr10" "font.ttf" :encoding "test.enc" :mark mark) :line))
           more)
   (pdf-page (append (text text) (text "x" 2)))))

(p:define-test reencoded-truetype-fonts
  (dolist (path (truetype-files))
    (let ((octets (with-old-os2 (st::read-octets path))))
      (truetype-case octets *glyph-names* "Hello")
      (truetype-case octets *glyph-names* "abcdghijkm")
      (truetype-case octets '((72 "nothing") (101 "index99999") (108 "uniFFFE") (111 "o")) "Hello")
      (truetype-case octets *glyph-names* "Ho"
                     :settings '(:gen-tounicode 1 :object-compress-level 2)
                     :more '((:unicode "H" "0048") (:unicode "o" "006F"))))))

(p:define-test truetype-version-of-os2
  (let ((octets (st::read-octets (first (truetype-files)))))
    (truetype-case (with-word octets (table-of octets "OS/2") 4) *glyph-names* "Hello")))

(p:define-test truetype-without-names
  "A post table of format 3, and one of a format that does not exist."
  (let* ((octets (with-old-os2 (st::read-octets (first (truetype-files)))))
         (post (table-of octets "post")))
    (truetype-case (with-word octets post 3) '((72 "index4") (101 "e") (108 "uni0041")) "Hel")
    (truetype-case (with-word octets post 7) '((72 "index4") (101 "e")) "He")))

(p:define-test whole-truetype-fonts
  (let ((octets (st::read-octets (first (truetype-files)))))
    (dolist (line (list (map-text "cmr10" "font.ttf" :mark "<<")
                        (map-text "cmr10" "font.ttf" :mark "")
                        (map-text "cmr10" "font.ttf")
                        (map-text "cmr10" "font.ttf" :mark "<<" :name "4")))
      (same-with-files-p (list (list "font.ttf" octets)) '(:compress-level 0 :gen-tounicode 1)
                         (list (list :map line :line) '(:unicode "H" "0048"))
                         (pdf-page (append (text "Hello") (text "at size" 3)))))))

(p:define-test one-byte-opentype-fonts
  (let ((path (find-tex-file "lmroman10-regular.otf")))
    (dolist (line (list (map-text "cmr10" "font.otf")
                        (map-text "cmr10" "font.otf" :mark "<<")
                        (map-text "cmr10" "font.otf" :encoding "test.enc")))
      (same-with-files-p (list (list "font.otf" (st::read-octets path))
                               (list "test.enc" (encoding-file *glyph-names*)))
                         '(:gen-tounicode 1)
                         (list (list :map line :line)
                               (list :map (map-text "cmti10" "cmti10.pfb" :encoding "test.enc")
                                     :line)
                               '(:unicode "H" "0048"))
                         (pdf-page (append (text "Hello") (text "Ho" 2)))))))

;;; PK files. A character is (code x-offset y-offset packing form row ...), the rows being lists of
;;; bits, PACKING the dyn_f of its runs or 14 for a bitmap, and FORM :SHORT, :EXTENDED or :LONG.

(defun number-octets (n count)
  (loop for shift from (* 8 (1- count)) downto 0 by 8 collect (ldb (byte 8 shift) n)))

(defun nybbles-of-run (n dynamic)
  (let ((small (+ dynamic (* 16 (- 13 dynamic)))))
    (cond ((<= n dynamic) (list n))
          ((<= n small)
           (multiple-value-bind (high low) (floor (- n dynamic 1) 16)
             (list (+ high dynamic 1) low)))
          (t (let* ((k (+ (- n small) 15)) (digits (ceiling (integer-length k) 4)))
               (append (make-list (1- digits) :initial-element 0)
                       (loop for i from (1- digits) downto 0 collect (ldb (byte 4 (* 4 i)) k))))))))

(defun runs-of-rows (rows)
  "The runs, and (:repeat n) in front of the first one that starts in a row that comes again."
  (let ((runs '()) (color nil) (count 0) (repeat nil))
    (loop while rows
          do (let* ((row (pop rows))
                    (same (loop while (and rows (equal row (first rows))
                                           (find 1 row) (find 0 row))
                                do (pop rows) count t)))
               (when (plusp same) (setf repeat same))
               (loop for bit in row
                     do (cond ((eql bit color) (incf count))
                              (t (when color (push count runs))
                                 (when (and repeat color)
                                   (push (list :repeat repeat) runs)
                                   (setf repeat nil))
                                 (setf color bit count 1))))))
    (push count runs)
    (values (nreverse runs) (null repeat))))

(defun packed-rows (rows dynamic)
  "The octets and whether the first run is black, or NIL if a repetition found no place."
  (multiple-value-bind (runs whole) (runs-of-rows rows)
    (when whole
      (let ((nybbles (loop for run in runs
                           append (cond ((integerp run) (nybbles-of-run run dynamic))
                                        ((= (second run) 1) (list 15))
                                        (t (cons 14 (nybbles-of-run (second run) dynamic)))))))
        (values (loop for (a b) on nybbles by #'cddr collect (+ (* 16 a) (or b 0)))
                (= 1 (first (first rows))))))))

(defun bitmap-rows (rows)
  (loop with bits = (apply #'append rows)
        while bits
        collect (loop for shift from 7 downto 0 sum (ash (if bits (pop bits) 0) shift))))

(defun pk-packet (char)
  (destructuring-bind (code x-offset y-offset packing form &rest rows) char
    (multiple-value-bind (data black)
        (cond ((or (= packing 14) (null rows)) (bitmap-rows rows))
              (t (packed-rows rows packing)))
      (unless data (setf data (bitmap-rows rows) packing 14 black nil))
      (let ((width (length (first rows))) (height (length rows))
            (flag (+ (* 16 packing) (if black 8 0))))
        (flet ((fields (count)
                 (append (number-octets width count) (number-octets height count)
                         (number-octets x-offset count) (number-octets y-offset count))))
          (ecase form
            (:short (let ((length (+ 8 (length data))))
                      (append (list (+ flag (ash length -8)) (logand length 255) code 0 0 0 width)
                              (fields 1) data)))
            (:extended (let ((length (+ 13 (length data))))
                         (append (list (+ flag 4 (ash length -16)))
                                 (number-octets (logand length 65535) 2) (list code 0 0 0)
                                 (number-octets width 2) (fields 2) data)))
            (:long (append (list (+ flag 7)) (number-octets (+ 28 (length data)) 4)
                           (number-octets code 4) (number-octets 0 4) (number-octets width 4)
                           (number-octets 0 4) (fields 4) data))))))))

(defun pk-file (chars)
  (coerce (append '(247 89 4 116 101 115 116) (number-octets 10485760 4) (number-octets 0 4)
                  (number-octets 545864 4) (number-octets 545864 4)
                  '(240 3 97 98 99 244 0 0 0 1 246)
                  (loop for char in chars append (pk-packet char))
                  '(245 246 246 246))
          '(simple-array (unsigned-byte 8) (*))))

(defun random-rows (width height)
  (let ((rows '()) (density (pick 2 5 40)))
    (loop repeat height
          do (push (if (and rows (chance 0.4))
                       (first rows)
                       (let ((bit (random 2)))
                         (loop repeat width
                               do (when (zerop (random density)) (setf bit (- 1 bit)))
                               collect bit)))
                   rows))
    rows))

(defun random-pk-char (code)
  (let* ((form (pick :short :short :extended :long)) (packing (pick 0 3 7 10 13 14))
         (width (between 1 (if (eq form :short) 40 200))) (height (between 1 40)))
    (when (chance 0.05) (setf width 0 height 0))
    (when (> (* width height) 6000) (setf form :long))
    (when (and (eq form :short) (> (* width height) 800)) (setf form :extended))
    (list* code (between -20 100) (between -20 100) packing form (random-rows width height))))

(defun random-pk-run ()
  (list (append (list :compress-level (pick 0 9) :decimal-digits (between 3 5)
                      :pk-resolution (pick 72 300 600 1270) :pk-fixed-dpi (pick 0 0 1)
                      :gen-tounicode (pick 0 1))
                (when (chance 0.3) '(:minor-version 5 :object-compress-level 2)))
        (loop for code in '(97 98 99 104 105) unless (chance 0.1) collect (random-pk-char code))
        (coerce (loop repeat (between 1 8) collect (pick #\a #\b #\c #\h #\i)) 'string)
        (pick 1 1 3)))

(defun pk-run-agrees-p (run)
  "The file has the name of the resolution that kpathsea asks for, or one that is close."
  (destructuring-bind (settings chars text font) run
    (let* ((*run-files*
             (list (list (format nil "cmr10.~dpk"
                                 (let ((base (getf settings :pk-resolution)))
                                   (if (= font 3) (backend::fix-resolution
                                                   (round (* base 12/10)) base)
                                       base)))
                         (pk-file chars))))
           (difference (run-difference
                        (list settings (without-default-map '(:unicode "a" "0061"))
                              (pdf-page (text text font))))))
      (or (null difference)
          (progn (setf *difference* (list :run run :difference difference)) nil)))))

(defun simpler-pk-run (run)
  (destructuring-bind (settings chars text font) run
    (append (loop for char in chars collect (list settings (remove char chars) text font))
            (when (> (length text) 1)
              (loop for i below (length text)
                    collect (list settings chars (concatenate 'string (subseq text 0 i)
                                                              (subseq text (1+ i)))
                                  font)))
            (loop for char in chars
                  when (nthcdr 6 char)
                    collect (list settings (substitute (butlast char) char chars :test #'eq) text
                                  font)))))

(p:define-test random-bitmap-fonts
  (loop with lisptex.nodes.tests::*shrink-seconds* = 30
        repeat (st::trials "LISPTEX_PDFBACKEND_PK_RUNS" "40")
        do (agrees (lambda (runs) (every #'pk-run-agrees-p runs))
                   (make-instance 'batch-generator :make #'random-pk-run
                                                   :simplify #'simpler-pk-run :size 1))))

(defun pk-file-of-tree (font)
  "The bitmaps at 600 dpi that TeX Live has."
  (st::read-octets (uiop:run-program (list "kpsewhich" "-format=pk" "-dpi=600" font)
                                     :output '(:string :stripped t))))

(p:define-test bitmaps-of-computer-modern
  (let ((files (list (list "cmr10.600pk" (pk-file-of-tree "cmr10"))
                     (list "cmr10.720pk" (pk-file-of-tree "cmr10"))
                     (list "cmti10.600pk" (pk-file-of-tree "cmti10")))))
    (dolist (settings '((:pk-resolution 600 :compress-level 0)
                        (:pk-resolution 600 :pk-fixed-dpi 1 :gen-tounicode 1)))
      (same-with-files-p files settings (without-default-map)
                         (pdf-page (append (text "Hello") (text "larger" 3) (text "italic" 2)))))))

(p:define-test missing-or-damaged-bitmaps
  "At a resolution for which TeX Live has no bitmaps."
  (let ((file (pk-file (list (list* 97 0 0 14 :short '((1 0 1) (0 1 0)))))))
    (flet ((same-with-file (name octets)
             (same-with-files-p (list (list name octets)) '(:pk-resolution 1000)
                                (without-default-map) (pdf-page (text "ab")))))
      (same-with-file "cmr10.1000pk" file)
      (same-with-file "cmr10.500pk" file)
      (same-with-file "cmr10.1003pk" file)
      (same-with-file "cmr10.1004pk" file)
      (same-with-file "cmr10.1000pk" (subseq file 0 40))
      (same-with-file "cmr10.1000pk" (subseq file 1)))))
