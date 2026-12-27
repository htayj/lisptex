(in-package :lisptex.pdfbackend.tests)

;;; Documents made on purpose, compared like the random ones and then looked at with qpdf and
;;; poppler, which do not depend on LuaTeX being right.

(defun pdf-page (items &rest parameters)
  (list (append parameters (list :page-right-offset 4736287 :tracing-output 0 :tracing-online 0))
        (make-list 10 :initial-element 0)
        (list :box :h 0 0 0 items)))

(defun text (string &optional (font 1))
  (loop for char across string
        collect (if (char= char #\Space) '(:kern 218453 0) (list :glyph font (char-code char)
                                                                 0 0 0))))

(defun same-p (settings commands &rest pages)
  (p:is equal nil (run-difference (list* settings commands pages))))

(defun run-tool (directory command)
  "The exit code and output of the shell COMMAND."
  (multiple-value-bind (output error code)
      (uiop:run-program (list "bash" "-c" (concatenate 'string "ulimit -v 2000000; timeout 60 "
                                                       command))
                        :directory directory :output :string :error-output :output
                        :external-format :latin-1
                        :ignore-error-status t)
    (declare (ignore error))
    (values code output)))

(defun images (directory name resolution)
  (run-tool directory (format nil "pdftoppm -r ~d ~a.pdf ~a-~d" resolution name name resolution))
  (loop for path in (sort (mapcar #'namestring
                                  (directory (merge-pathnames
                                              (format nil "~a-~d*.ppm" name resolution)
                                              directory)))
                          #'string<)
        collect (st::read-octets path)))

(defun check-with-tools (run)
  "qpdf accepts our file and finds the same structure as in LuaTeX's, and poppler
draws the same pixels for both."
  (with-scratch (directory)
    (multiple-value-bind (theirs terminal job) (reference-document run directory)
      (declare (ignore terminal))
      (let ((ours (our-document run job)))
        (p:true (stringp ours) "~a" ours)
        (p:true theirs)
        (when (and theirs (stringp ours))
          (write-octet-text ours (merge-pathnames "ours.pdf" directory))
          (multiple-value-bind (code output) (run-tool directory "qpdf --check ours.pdf")
            (p:is = 0 code "~a" output))
          (flet ((structure (name)
                   (nth-value 1 (run-tool directory
                                          (format nil "qpdf --qdf --static-id ~a.pdf -" name)))))
            (p:is string= (structure "oracle") (structure "ours")))
          (loop for resolution in '(72 150)
                for a = (images directory "ours" resolution)
                for b = (images directory "oracle" resolution)
                do (p:true (and a (every #'equalp a b) (= (length a) (length b))))))))))

(defun sample-document (settings)
  (list settings
        '((:object "<< /Kind /Sample >>")
          (:form (:box :h 0 0 0 ((:glyph 1 70 0 0 0) (:rule 300000 200000 0 -1 0 0 0)))
           :attributes "/Name /Sample")
          (:outline "One" (1 1 "alpha" "" 0 "") 1 nil)
          (:outline "Two" (0 0 2 "" 0 "/Fit") 0 nil)
          (:tokens :info "/Title (Sample)"))
        (pdf-page (append (text "Hello") (list (marker "destination" "r" "r" "r" 1 "alpha" 0 0 0)
                                               (marker "start" "r" "r" "r" "" 1 1 "alpha" "" 0 "")
                                               (marker "color" 0 1 "1 0 0 rg 1 0 0 RG"))
                          (text "World" 3)
                          (list (marker "color" 0 2 "") (marker "end")
                                (marker "form" 0 900000 600000 0) (marker "object" 0)
                                '(:rule 1000000 400000 100000 -1 0 0 0))))
        (pdf-page (append (text "Times") (text "Roman" 5)
                          (list (marker "save") (marker "matrix" "0 1 -1 0"))
                          (text "turned" 2)
                          (list (marker "restore"))))))

(p:define-test sample-documents-satisfy-other-readers
  (loop for settings in '((:compress-level 0 :minor-version 4)
                          (:compress-level 9 :minor-version 7 :object-compress-level 2))
        do (check-with-tools (sample-document settings))))

(p:define-test many-pages-and-objects
  (apply #'same-p '(:minor-version 5 :object-compress-level 3) '()
         (loop for n below 123
               collect (pdf-page (list '(:glyph 1 65 0 0 0)
                                       (marker "destination" "r" "r" "r" 1 (format nil "d~d" n)
                                               0 0 0))))))

(p:define-test links-over-several-lines
  (flet ((lines (direction width)
           (list :box :v direction 0 0
                 (list (list :box :h direction 0 0
                             (list* (marker "start" width "r" "r" "" 1 0 1 "" 0 "") (text "one")))
                       (list :box :h direction 0 0 (text "two words"))
                       (list :box :h direction 0 0
                             (append (text "three") (list (marker "end")) (text "end")))))))
    (loop for direction from 0 to 3
          do (loop for linking in '(0 1)
                   do (same-p (list :linking linking) '()
                              (pdf-page (list (lines direction "r") (lines direction 655360))))))))

(p:define-test links-around-expanded-glyphs
  (same-p '(:linking 1) '()
          (pdf-page (list (marker "start" 1188283 "r" "r" "" 1 0 1 "" 0 "")
                          '(:glyph 2 72 0 0 -20000) '(:glyph 2 77 0 0 30000) (marker "end")))))

(p:define-test threads-over-several-boxes
  (flet ((column (&rest items) (list :box :v 0 0 0 items)))
    (same-p '() '()
            (pdf-page (list (column (marker "thread" "r" "r" "r" 1 "story" "")
                                    (list :box :h 0 0 0 (text "a")))
                            (column (marker "thread" "r" "r" "r" 1 "story" "/I << /Title (T) >>")
                                    (list :box :h 0 0 0 (text "b")))
                            (column (marker "thread" 65536 65536 0 0 7 ""))))
            (pdf-page (list (marker "thread" "r" "r" "r" 1 "story" "") (marker "endthread"))))))

(p:define-test errors-stop-both-sides
  (loop for marks in (list (list (marker "end")) (list (marker "save"))
                           (list (marker "literal" 5 "0 g"))
                           (list (marker "startthread" "r" "r" "r" 1 "story" ""))
                           (list (list :box :h 0 0 0 (list (marker "endthread")))))
        do (same-p '() '() (pdf-page marks))))

(p:define-test to-unicode-for-simple-fonts
  (same-p '(:gen-tounicode 1)
          '((:unicode "H" "0048") (:unicode "e" "0065") (:unicode "l" "006C")
            (:unicode "f" "0066") (:unicode "fi" "0066 0069") (:unicode "g" "0067"))
          (pdf-page (append (text "Hello") (text "efgl" 5)
                            '((:glyph 1 12 0 0 0) (:glyph 1 14 0 0 0))))))

;;; Images

(defun image-document (settings path)
  (list settings (list (list :image path nil 2000000 nil))
        (pdf-page (append (text "x") (list (marker "image" 0)) (text "y")))
        (pdf-page (list (marker "image" 0)))))

(p:define-test images-and-embedded-pages
  (with-scratch (directory)
    (let ((png (namestring (merge-pathnames "image.png" directory)))
          (page (namestring (merge-pathnames "page.pdf" directory))))
      (st::write-octets (sample-png) png)
      (multiple-value-bind (document terminal)
          (with-scratch (inner) (reference-document (sample-document '(:minor-version 4)) inner))
        (p:true document "~a" terminal)
        (when document (write-octet-text document page)))
      (loop for level in '(0 9)
            for settings = (list :compress-level level :minor-version 7)
            do (loop for path in (list png page)
                     do (same-p settings (list (list :image path nil 2000000 nil))
                                (pdf-page (list (marker "image" 0))))
                        (check-with-tools (image-document settings path)))))))

(p:define-test shared-segments-of-unused-images
  (flet ((image (width)
           (list :image (list :jbig2 :chained-globals nil :has-globals t
                              :pages (list (list width 8 2835 2835 nil)))
                 nil nil nil)))
    (loop for settings in '((:minor-version 4) (:minor-version 5 :object-compress-level 2)
                            (:minor-version 4 :compress-level 9))
          do (same-p settings (list (image 8)) (pdf-page '()))
             (same-p settings (list (image 8) (image 9) (image 10))
                     (pdf-page (list (marker "image" 1)))))))

(p:define-test progressive-photographs-need-a-new-version
  (loop for version in '(2 3)
        do (same-p (list :minor-version version)
                   '((:image (:jpeg :width 8 :height 8 :sof-marker #xC2) nil nil nil))
                   (pdf-page (list (marker "image" 0))))))

(p:define-test file-names-of-included-pages
  (with-scratch (directory)
    (let ((page (namestring (merge-pathnames "a (page).pdf" directory))))
      (st::write-octets (image-octets '(:pdf :pages ((:media (0 0 200 100))))) page)
      (loop for prefix in '(0 1)
            do (loop for (added suppressed) in '((0 0) (1 0) (2 0) (1 2) (1 8))
                     do (same-p (list :image-add-filename added :ptex-prefix prefix
                                      :suppress-optional-info suppressed)
                                (list (list :image page nil nil nil))
                                (pdf-page (list (marker "image" 0)))))))))

(p:define-test image-files-are-noted-when-they-are-written
  (flet ((image (color-type &rest options)
           (list* :image (cons :png (it::make-deterministic-png-spec
                                     :width 3 :height 2 :color-type color-type :gama 45455))
                  nil nil nil options)))
    (let ((run (list '(:minor-version 4)
                     (list (image 2) (image 0 :immediate t) (image 6))
                     (pdf-page (list (marker "image" 0) (marker "image" 0)))
                     (pdf-page (list (marker "image" 0) (marker "image" 1))))))
      (p:is equal nil (run-difference run))
      (p:is equal '("<./image1.png" "<./image0.png")
            (loop for note in (image-notes (nth-value 1 (with-scratch (directory)
                                                          (write-image-files (second run) directory)
                                                          (our-document run (scratch-job directory)))))
                  collect (subseq note 0 (+ 4 (search ".png" note))))))))

(p:define-test trailer-id-set-from-lua
  (loop for settings in '((:lua-trailer-id "[ <00> <01> ]")
                          (:lua-trailer-id "word" :trailer-id "[ <02> <03> ]")
                          (:lua-trailer-id "[ <04> <05> ]" :minor-version 5 :object-compress-level 2)
                          (:trailer-id "[ <06> <07> ]"))
        do (same-p settings '() (pdf-page (text "a")))))

(p:define-test registered-objects-are-not-written-as-annotations
  (loop for settings in '(() (:minor-version 5 :object-compress-level 2))
        do (same-p settings '((:object "<< /Type /Annot /Subtype /Text /Rect [ 0 0 9 9 ] >>" :immediate t)
                              (:object "<< /Type /Annot /Subtype /Text /Rect [ 9 9 19 19 ] >>"))
                   (pdf-page (append (list (marker "register" 0)
                                           (marker "annotation" "r" "r" "r" "/Subtype /Text")
                                           (marker "register" 1) (marker "object" 1))
                                     (text "x")))
                   (pdf-page (list (marker "register" 0))))))

(p:define-test immediate-images-before-the-header
  (flet ((image (color-type immediate)
           (list :image (cons :png (it::make-deterministic-png-spec
                                    :width 3 :height 2 :color-type color-type :bit-depth 16
                                    :gama 45455))
                 nil nil nil :immediate immediate))
         (same-with (settings &rest commands)
           (same-p (append settings '(:minor-version 7)) commands
                   (pdf-page (list (marker "image" 0))))))
    (loop for color-type in '(0 2)
          do (loop for settings in '(() (:image-hicolor 1)
                                     (:image-apply-gamma 1 :gamma 1000 :image-gamma 2200))
                   do (same-with settings (image color-type t))
                      (same-with settings '(:object "x") (image color-type t)))
             (same-with '() (image color-type nil) (image color-type t)))
    (loop for color-type in '(4 6)
          do (same-with '(:image-hicolor 1) (image color-type t))
             (same-with '() '(:object "x" :immediate t) (image color-type t)))))

(defun sample-png ()
  "An RGB image of 5 by 4 pixels."
  (let ((rows (coerce (loop for row below 4
                            append (cons 0 (loop for i below 15 collect (mod (* 37 (+ row i)) 256))))
                      '(vector (unsigned-byte 8)))))
    (flet ((word (n) (loop for shift from 24 downto 0 by 8 collect (ldb (byte 8 shift) n))))
      (flet ((chunk (type data)
               (let ((body (append (map 'list #'char-code type) (coerce data 'list))))
                 (append (word (length data)) body
                         (word (backend::crc32 (coerce body '(vector (unsigned-byte 8)))))))))
        (coerce (append '(137 80 78 71 13 10 26 10)
                        (chunk "IHDR" (append (word 5) (word 4) '(8 2 0 0 0)))
                        (chunk "IDAT" (pdf:zlib-compress
                                       (coerce rows '(simple-array (unsigned-byte 8) (*)))))
                        (chunk "IEND" '()))
                '(simple-array (unsigned-byte 8) (*)))))))

;;; Wide fonts. The metrics are made up: only the numbers given to both sides matter.

(defun wide-font (number format file name indices &key (embedding "subset") (units 1000)
                                                       (writing-mode :horizontal)
                                                       (identity :horizontal))
  "An entry of *EXTRA-FONTS* showing the glyphs INDICES for the characters from 65 on."
  (let ((font (fonts::make-font :name name :size 655360 :design-size 655360
                               :bc 65 :ec (+ 64 (length indices)))))
    (loop for index in indices for code from 65
          do (setf (gethash code (fonts:font-chars font))
                   (fonts::make-metric :width (* 1000 (+ 300 index)) :height 450000
                                      :depth 100000)))
    (let ((details (backend:tfm-font-details font)))
      (setf (backend::font-details-encoding-bytes details) 2
            (backend::font-details-format details) format
            (backend::font-details-file-name details) file
            (backend::font-details-full-name details) name
            (backend::font-details-ps-name details) name
            (backend::font-details-embedding details) (intern (string-upcase embedding) :keyword)
            (backend::font-details-units-per-em details) units
            (backend::font-details-writing-mode details) writing-mode
            (backend::font-details-identity details) identity
            (backend::font-details-to-unicode-p details) t
            (backend::font-details-char-index details) (lambda (code) (nth (- code 65) indices))
            (backend::font-details-char-to-unicode details)
            (lambda (code) (format nil "~4,'0X" code)))
      (list number font details
            (format nil "{name='~a', fullname='~a', psname='~a', filename='~a', type='real', ~
                         format='~(~a~)', embedding='~a', encodingbytes=2, tounicode=1, ~
                         units_per_em=~d, writingmode='~(~a~)', identity='~(~a~)', ~
                         size=655360, designsize=655360, parameters={}, ~
                         characters={~{[~d]={index=~d,width=~d,height=450000,depth=100000,~
                         tounicode='~4,'0X'},~}}}"
                    name name name file format embedding units writing-mode identity
                    (loop for index in indices for code from 65
                          append (list code index (* 1000 (+ 300 index)) code)))))))

(p:define-test wide-fonts
  (loop for (format file name indices . options)
          in '((:opentype "lmroman10-regular.otf" "LMRoman10-Regular" (1 5 6 7 20 33))
               (:opentype "lmroman10-regular.otf" "LMRoman10-Regular" (1 5 6 7 20 33)
                :embedding "full")
               (:opentype "lmroman10-regular.otf" "LMRoman10-Regular" (1 5 6 7 20 33)
                :writing-mode :horizontal :identity :vertical)
               (:opentype "lmroman10-regular.otf" "LMRoman10-Regular" (1 5 6 7 20 33)
                :writing-mode :vertical :identity :horizontal)
               (:opentype "lmroman10-regular.otf" "LMRoman10-Regular" (1 5 6 7 20 33)
                :writing-mode :vertical :identity :vertical)
               (:truetype "mpchessfont.ttf" "MPChess" (1 3 5 7 8)))
        for path = (find-tex-file file)
        do (if (null path)
               (p:skip "not installed" (p:true path))
               (let ((*extra-fonts*
                       (list (apply #'wide-font 7 format path name indices options))))
                 (loop for level in '(0 9)
                       do (same-p (list :compress-level level :minor-version 7) '()
                                  (pdf-page (append (text "BACE" 7) (text "Hello")))))))))

(p:define-test wide-font-opening-an-object-stream
  (let ((path (find-tex-file "lmroman10-regular.otf")))
    (if (null path)
        (p:skip "not installed" (p:true path))
        (let ((*extra-fonts*
                (list (wide-font 7 :opentype path "LMRoman10-Regular" '(1 5 6 7 20 33)))))
          (loop for count from 90 to 101
                do (same-p '(:minor-version 5 :object-compress-level 2) '()
                           (pdf-page (append (text "BACE" 7)
                                             (loop for n below count
                                                   collect (marker "destination" "r" "r" "r" 1
                                                                   (format nil "d~d" n)
                                                                   0 0 0))))))))))

(p:define-test unusual-page-boxes
  (loop with source = '(:pdf :pages ((:media (0 0 200 100) :crop (5 5 150 90) :bleed (6 6 140 80)
                                      :trim (7 7 130 70) :art (8 8 120 60))))
        for box in '(-1 0 1 2 5 6 99)
        do (same-p (list :page-box box) (list (list :image source nil nil nil))
                   (pdf-page (list (marker "image" 0))))))

(p:define-test resolution-changed-before-an-image-is-used
  (let ((png (cons :png (it::make-deterministic-png-spec :width 30 :height 20 :color-type 2)))
        (dense '(:jpeg :width 30 :height 20 :jfif (1 150 300))))
    (loop for source in (list png dense)
          do (loop for saved in '(nil (nil nil nil) (1000000 nil nil) (nil 700000 90000)
                                  (nil nil 50000) (900000 800000 700000))
                   do (loop for (width height depth) in '((nil nil nil) (2000000 nil nil)
                                                          (nil nil 30000))
                            do (same-p '(:image-resolution 72)
                                       (list (list :image source width height depth :saved saved
                                                                                    :resolution 300))
                                       (pdf-page (list (marker "image" 0)))))))
    (same-p '() (list (list :image png nil nil nil :resolution -5))
            (pdf-page (list (marker "image" 0))))))

(p:define-test glyph-unicodes-with-invalid-text
  (loop for (glyph unicode) in '(("a" "zz") ("" "0041") (".notdef" "0041") ("a" "") ("a" " ")
                                 ("a" " 0041 ") ("a" "00 41") ("a" "004a") ("a" "D800")
                                 ("a" "10FFFF") ("a" "1F600") ("a" "1 F600"))
        do (same-p '(:gen-tounicode 1)
                   (list (list :unicode "b" "0062") (list :unicode glyph unicode))
                   (pdf-page (text "ab")))))

(p:define-test resolutions-of-photographs
  (loop for exif in (append
                     '(nil)
                     (loop for unit in '(1 2 3 4)
                           append (loop for (x a y b) in '((300 1 300 1) (72 1 72 1) (0 1 300 1)
                                                           (300 0 300 1) (5 2 7 3) (20000 1 9 1)
                                                           (4000000000 1 72 1))
                                        collect (list :big-endian t :orientation 1 :mode :standard
                                                      :xnum x :xden a :ynum y :yden b :unit unit)))
                     '((:big-endian t :orientation 8 :mode :orientation-only)
                       (:big-endian nil :orientation 3 :mode :ms :xnum 11811 :ynum 11811 :unit 1)))
        do (loop for jfif in '(nil (1 300 300) (2 100 100) (1 72 144) (0 1 1))
                 do (same-p '() (list (list :image (list :jpeg :width 16 :height 12 :jfif jfif
                                                                                    :exif exif)
                                            nil nil nil))
                            (pdf-page (list (marker "image" 0)))))))

(defclass content-host (pdf-run-host) ())

(defvar *new-content* "")

(defmethod backend:process-image-content ((host content-host) octets)
  (concatenate '(simple-array (unsigned-byte 8) (*)) (map 'vector #'char-code *new-content*)
               (subseq octets 0 (or (position 0 octets) (length octets)))))

(p:define-test contents-of-included-pages-changed-by-the-callback
  (let ((*host-class* 'content-host))
    (dolist (*new-content* (list "" "1 0 0 rg " (make-string 3000 :initial-element #\Space)))
      (let ((*extra-lua* (format nil "callback.register('process_pdf_image_content', ~
                                      function(s) return '~a' .. s end)~%"
                                 *new-content*)))
        (loop for settings in '((:compress-level 0) (:compress-level 9)
                                (:compress-level 9 :recompress 1))
              do (loop for array in '(nil t)
                       do (loop for level in '(0 6)
                                do (same-p settings
                                           (list (list :image
                                                       (list :pdf :compress-level level
                                                                  :pages (list (list :media '(0 0 90 80)
                                                                                     :array-contents
                                                                                     array)))
                                                       nil nil nil))
                                           (pdf-page (list (marker "image" 0)))))))))))

(p:define-test forms-stretched-out-of-range
  "A form without a size, placed with and without one, and one that is stretched too far."
  (dolist (size '((0 0 0) (900000 0 0) (0 600000 0) (900000 600000 100)))
    (same-p '(:compress-level 0) '((:form (:box :h 0 0 0 ())))
            (pdf-page (list (apply #'marker "form" 0 size)))))
  (same-p '(:compress-level 0) '((:form (:box :h 1 1 0 ())))
          (pdf-page (list (marker "form" 0 900000 600000 0)))))
