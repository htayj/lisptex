(in-package :lisptex.pdfbackend)

;;; writet3.c and pkin.c: Type 3 fonts, from the bitmaps of a PK file or drawn by a callback.

(defstruct (pk-reader (:constructor make-pk-reader (octets)))
  "The state of pkin.c. CONTINUE is what gives the next run length."
  (octets nil :type octets)
  (position 0 :type fixnum)
  (flag 0 :type fixnum)
  (input 0 :type fixnum)
  (weight 0 :type fixnum)
  (dynamic 0 :type fixnum)
  (repeat 0 :type fixnum)
  (remainder 0 :type fixnum)
  (huge-p nil :type boolean))

(defstruct pk-char
  "ROWS are lists of 16-bit words."
  (code 0) (width 0) (height 0) (x-offset 0) (y-offset 0) (rows '()))

(defun pk-octet (pk)
  (let ((position (pk-reader-position pk)) (octets (pk-reader-octets pk)))
    (when (>= position (length octets)) (fail "type 3" "unexpected EOF in pk file"))
    (setf (pk-reader-position pk) (1+ position))
    (aref octets position)))

(defun pk-number (pk count &optional signed)
  (let ((n 0))
    (loop repeat count do (setf n (+ (* 256 n) (pk-octet pk))))
    (if (and signed (logbitp (1- (* 8 count)) n)) (- n (ash 1 (* 8 count))) n)))

(defun pk-nybble (pk)
  (cond ((zerop (pk-reader-weight pk))
         (setf (pk-reader-weight pk) 16
               (pk-reader-input pk) (pk-octet pk))
         (ash (pk-reader-input pk) -4))
        (t (setf (pk-reader-weight pk) 0)
           (logand (pk-reader-input pk) 15))))

(defun pk-bit (pk)
  (setf (pk-reader-weight pk) (ash (pk-reader-weight pk) -1))
  (when (zerop (pk-reader-weight pk))
    (setf (pk-reader-input pk) (pk-octet pk)
          (pk-reader-weight pk) 128))
  (logtest (pk-reader-input pk) (pk-reader-weight pk)))

(defun pk-rest-of-run (pk)
  "Runs of more than 4000 come in pieces, with an empty run of the other color between them."
  (let ((left (pk-reader-remainder pk)))
    (cond ((minusp left) (setf (pk-reader-remainder pk) (- left)) 0)
          ((> left 4000) (setf (pk-reader-remainder pk) (- 4000 left)) 4000)
          ((plusp left) (setf (pk-reader-remainder pk) 0 (pk-reader-huge-p pk) nil) left)
          (t (fail "type 3" "pk issue that shouldn't happen")))))

(defun pk-run (pk) (if (pk-reader-huge-p pk) (pk-rest-of-run pk) (pk-packed-number pk)))

(defun pk-packed-number (pk)
  (let ((i (pk-nybble pk)) (dynamic (pk-reader-dynamic pk)))
    (cond ((zerop i)
           (let* ((zeros 1)
                  (j (loop for n = (pk-nybble pk) while (zerop n) do (incf zeros)
                           finally (return n))))
             (loop repeat zeros do (setf j (+ (* 16 j) (pk-nybble pk))))
             (let ((run (+ (- j 15) (* 16 (- 13 dynamic)) dynamic)))
               (cond ((> zeros 3)
                      (setf (pk-reader-remainder pk) run (pk-reader-huge-p pk) t)
                      (pk-rest-of-run pk))
                     (t run)))))
          ((<= i dynamic) i)
          ((< i 14) (+ (* 16 (- i dynamic 1)) (pk-nybble pk) dynamic 1))
          (t (setf (pk-reader-repeat pk) (if (= i 14) (pk-packed-number pk) 1))
             (pk-run pk)))))

(defun row-words (row)
  (loop for i from 0 below (length row) by 16
        collect (loop for j from i below (+ i 16)
                      sum (if (and (< j (length row)) (= 1 (sbit row j))) (ash 32768 (- i j)) 0))))

(defun unpack-bitmap (pk width height)
  (setf (pk-reader-weight pk) 0)
  (loop repeat height
        collect (let ((row (make-array width :element-type 'bit :initial-element 0)))
                  (dotimes (i width (row-words row)) (when (pk-bit pk) (setf (sbit row i) 1))))))

(defun unpack-runs (pk width height black)
  (let ((row (make-array width :element-type 'bit :initial-element 0)) (rows '()) (column 0)
        (left height))
    (setf (pk-reader-weight pk) 0 (pk-reader-repeat pk) 0 (pk-reader-huge-p pk) nil)
    (loop while (plusp left)
          do (let ((count (pk-run pk)))
               (loop while (and (plusp count) (plusp left))
                     do (let ((part (min count (- width column))))
                          (when black (fill row 1 :start column :end (+ column part)))
                          (incf column part)
                          (decf count part)
                          (when (= column width)
                            (let ((words (row-words row)))
                              (loop repeat (min left (1+ (pk-reader-repeat pk)))
                                    do (push words rows)))
                            (decf left (1+ (pk-reader-repeat pk)))
                            (setf (pk-reader-repeat pk) 0 column 0)
                            (fill row 0))))
               (when (plusp count) (decf left)))
             (setf black (not black)))
    (unless (and (zerop left) (zerop column))
      (fail "type 3" "error while unpacking, more bits than required"))
    (nreverse rows)))

(defun read-pk-preamble (pk)
  (unless (= (pk-octet pk) 247) (fail "type 3" "bad pk file, expected pre"))
  (unless (= (pk-octet pk) 89) (fail "type 3" "bad version of pk file"))
  (loop repeat (pk-octet pk) do (pk-octet pk))
  (pk-number pk 16))

(defun read-pk-char (pk)
  "readchar: the next character, or NIL at the end."
  (loop
    (let ((flag (pk-octet pk)))
      (case flag
        (245 (return nil))
        ((240 241 242 243) (loop repeat (pk-number pk (- flag 239) (= flag 243)) do (pk-octet pk)))
        (244 (pk-number pk 4))
        (246)
        (t (when (> flag 239) (fail "type 3" "unexpected pk command '~d'" flag))
           (return (read-pk-packet pk flag)))))))

(defun read-pk-packet (pk flag)
  (let ((size (logand flag 7)) (char (make-pk-char)) (length 0))
    (flet ((next (count &optional signed) (pk-number pk count signed)))
      (macrolet ((read-metrics (tfm-width escape count signed)
                   `(progn (next ,tfm-width)
                           (next ,escape)
                           (setf (pk-char-width char) (next ,count ,signed)
                                 (pk-char-height char) (next ,count ,signed)
                                 (pk-char-x-offset char) (next ,count t)
                                 (pk-char-y-offset char) (next ,count t)))))
        (cond ((< size 4)
               (setf length (- (+ (* 256 size) (next 1)) 3)
                     (pk-char-code char) (next 1))
               (read-metrics 3 1 1 nil))
              ((< size 7)
               (setf length (- (+ (* 65536 (logand flag 3)) (next 2)) 4)
                     (pk-char-code char) (next 1))
               (read-metrics 3 2 2 t))
              (t
               (setf length (- (next 4 t) 9)
                     (pk-char-code char) (next 4 t))
               (read-metrics 4 8 4 t)))))
    (when (<= length 0) (fail "type 3" "pk packet length '~d' too small" length))
    (let ((width (max 0 (pk-char-width char))) (height (max 0 (pk-char-height char))))
      (setf (pk-reader-dynamic pk) (ash flag -4)
            (pk-char-rows char) (cond ((= (ash flag -4) 14) (unpack-bitmap pk width height))
                                      ((zerop width) '())
                                      (t (unpack-runs pk width height (logtest flag 8))))))
    char))

;;; Resolutions

(defun magstep (n base)
  (let* ((steps (abs n)) (factor (* (if (oddp steps) 1.095445115d0 1d0))))
    (setf steps (floor steps 2))
    (loop while (> steps 4) do (setf factor (* factor 2.0736d0)) (decf steps 4))
    (loop repeat steps do (setf factor (* factor 1.2d0)))
    (values (truncate (+ 0.5d0 (if (minusp n) (/ base factor) (* base factor)))))))

(defun fix-resolution (dpi base)
  "kpathsea_magstep_fix: the resolution of a magstep that DPI is only rounded from, or DPI."
  (loop with sign = (if (< dpi base) -1 1)
        for m from 0 below 40
        for exact = (magstep (* m sign) base)
        do (cond ((<= (abs (- exact dpi)) 1) (return exact))
                 ((plusp (* sign (- exact dpi))) (return dpi)))
        finally (return dpi)))

(defun wanted-resolution (backend details)
  (values (round-half-away
           (coerce (* (float (pk-resolution backend) 1f0)
                      (/ (float (font-details-size details) 1f0)
                         (float (font-details-design-size details) 1f0)))
                   'double-float))))

(defconstant +one-hundred-bp+ 6578176)

(defun pk-digits (backend more) (+ more (if (> (digits backend) 4) 4 3)))

(defun pk-font-scale (backend details)
  "In units of 1/100000."
  (t1:divide-scaled (t1:divide-scaled 72 (pk-resolution backend) (pk-digits backend 5))
                    (t1:divide-scaled (font-details-size details) +one-hundred-bp+
                                      (pk-digits backend 2))
                    0))

(defun pk-width (backend details code)
  "In units of 1/100."
  (t1:divide-scaled (t1:divide-scaled (funcall (font-details-char-width details) code)
                                      (font-details-size details) (pk-digits backend 4))
                    (pk-font-scale backend details)
                    0))

;;; The font

(defstruct (type3 (:constructor make-type3 (use first last)))
  "WIDTHS and PROCEDURES, object numbers, are by character code; BOX is NIL without characters."
  (use nil :type font-use)
  (first 0 :type fixnum)
  (last 0 :type fixnum)
  (widths (make-hash-table) :type hash-table)
  (procedures (make-hash-table) :type hash-table)
  (box nil :type list))

(defun extend-box (box llx lly urx ury)
  (if box
      (destructuring-bind (a b c d) box (list (min a llx) (min b lly) (max c urx) (max d ury)))
      (list llx lly urx ury)))

(defun bitmap-octets (char)
  (let ((octets (make-array 0 :element-type 'octet :adjustable t :fill-pointer t))
        (odd (oddp (ceiling (pk-char-width char) 8))))
    (dolist (row (pk-char-rows char) octets)
      (loop for (word . more) on row
            do (vector-push-extend (ash word -8) octets)
               (when (or more (not odd)) (vector-push-extend (logand word 255) octets))))))

(defun bitmap-procedure (char width box dpi new-dpi)
  (concatenate 'octets
               (string-octets (format nil "~a 0 ~{~d~^ ~} d1~%" (decimal-token width 2) box))
               (when (pk-char-rows char)
                 (let ((columns (pk-char-width char)) (rows (pk-char-height char)))
                   (concatenate
                    'octets
                    (string-octets
                     (format nil "q~%~d 0 0 ~d ~d ~d cm~%BI~%/W ~d~%/H ~d~%~
                                  /IM true~%/BPC 1~%/D [1 0]~%ID "
                             (truncate (* dpi columns) new-dpi) (truncate (* dpi rows) new-dpi)
                             (first box) (second box) columns rows))
                    (bitmap-octets char)
                    (string-octets (format nil "~%EI~%Q~%")))))))

(defun write-pk-char (backend font char dpi new-dpi)
  (with-backend (document) backend
    (let* ((code (pk-char-code char))
           (width (pk-width backend (font-use-details (type3-use font)) code)))
      (when (or (< (pk-char-width char) 1) (< (pk-char-height char) 1))
        (setf char (make-pk-char :code code :width (round-half-away (/ (float width 1d0) 100))
                                 :height 1)))
      (let* ((llx (- (pk-char-x-offset char)))
             (lly (1+ (- (pk-char-y-offset char) (pk-char-height char))))
             (box (list llx lly (+ llx (pk-char-width char) 1) (+ lly (pk-char-height char))))
             (number (create-object document :other)))
        (setf (type3-box font) (apply #'extend-box (type3-box font) box)
              (gethash code (type3-widths font)) width
              (gethash code (type3-procedures font)) number)
        (with-stream-object (document number (bitmap-procedure char width box dpi new-dpi)))))))

(defun call-with-pk-file (backend details function)
  "Call FUNCTION with the octets of the file and the two resolutions, unless the font is left out."
  (let* ((host (backend-host backend)) (name (font-details-name details))
         (wanted (wanted-resolution backend details))
         (dpi (if (finds-pk-fonts-p host) wanted (fix-resolution wanted (pk-resolution backend))))
         (new-dpi (if (pk-fixed-dpi-p backend) (pk-resolution backend) 0))
         (*current-file* name))
    (multiple-value-bind (octets path outcome) (read-pk-font host name dpi new-dpi)
      (cond (octets
             (when (zerop dpi) (fail "type 3" "invalid dpi value 0"))
             (with-noted-file (host :font path)
               (setf *current-file* name)
               (funcall function (as-octets octets) dpi (if (zerop new-dpi) dpi new-dpi))))
            ((eq outcome :skip)
             (report-warning host "type 3" (format nil "font ~a at ~d not found" name dpi)))
            (t (fail "type 3" "font ~a at ~d not found" name dpi))))))

(defun write-pk-chars (backend font octets dpi new-dpi)
  (let ((pk (make-pk-reader octets)) (used (font-use-used (type3-use font))))
    (read-pk-preamble pk)
    (loop for char = (read-pk-char pk)
          while char
          when (gethash (pk-char-code char) used)
            do (write-pk-char backend font char dpi new-dpi))))

(defun take-procedures (font procedures)
  (loop for code from (type3-first font) to (type3-last font)
        when (gethash code (font-use-used (type3-use font)))
          do (multiple-value-bind (number width)
                 (funcall procedures 2 (font-use-number (type3-use font)) code)
               (when (and number (plusp number))
                 (setf (gethash code (type3-procedures font)) number
                       (gethash code (type3-widths font)) (float (or width 0) 1d0))))))

(defun shortest-token (number)
  "NUMBER as %g prints it."
  (let ((exact (rational number)))
    (if (zerop exact)
        "0"
        (let* ((size (abs exact))
               (exponent (loop with e = (floor (log (float size 1d0) 10))
                               while (>= size (expt 10 (1+ e))) do (incf e)
                               while (< size (expt 10 e)) do (decf e)
                               finally (return e)))
               (digits (round (* size (expt 10 (- 5 exponent))))))
          (when (= digits 1000000) (setf digits 100000) (incf exponent))
          (flet ((point (digits before)
                   "DIGITS, a string, with a decimal point after BEFORE of them."
                   (let ((fraction (string-right-trim "0" (subseq digits before))))
                     (format nil "~a~@[.~a~]" (subseq digits 0 before)
                             (and (plusp (length fraction)) fraction)))))
            (let ((text (format nil "~d" digits)))
              (format nil "~:[~;-~]~a" (minusp exact)
                      (cond ((<= 0 exponent 5) (point text (1+ exponent)))
                            ((<= -4 exponent -1)
                             (point (format nil "~v,,,'0a~a" (- exponent) "" text) 1))
                            (t (format nil "~ae~:[+~;-~]~2,'0d" (point text 1) (minusp exponent)
                                       (abs exponent)))))))))))

(defun write-raw-to-unicode (backend details)
  "write_raw_tounicode, from what the characters say themselves: a stream number or NIL."
  (with-backend (document glyph-unicodes) backend
    (let ((unicodes (loop for code from 0 to 255
                          for unicode = (funcall (font-details-char-to-unicode details) code)
                          when unicode collect (cons code unicode))))
      (when (and unicodes (plusp (hash-table-count glyph-unicodes)))
        (let ((number (create-object document :other)))
          (with-stream-object (document number
                                        (as-octets
                                         (sfnt:generate-simple-tounicode-cmap
                                          unicodes
                                          :name (or (font-details-full-name details)
                                                    "no-name")))))
          number)))))

(defun write-type3-resources (backend font procedures)
  "The resources, and the font matrix, which the callback gives along with them."
  (with-backend (document) backend
    (let ((scale 0.001d0) (resources nil))
      (add-name document "Resources")
      (with-dictionary (document)
        (add-name document "ProcSet")
        (with-array (document)
          (dolist (set (if procedures '("PDF" "ImageB" "ImageC" "ImageI" "Text") '("PDF" "ImageB")))
            (add-name document set)))
        (when procedures
          (multiple-value-setq (scale resources)
            (funcall procedures 3 (font-use-number (type3-use font))))
          (when resources
            (out document " ")
            (out document (as-octets resources)))))
      (add-name document "FontMatrix")
      (let ((factor (if procedures
                        (shortest-token (or scale 0))
                        (decimal-token (pk-font-scale backend (font-use-details (type3-use font)))
                                       5))))
        (add-raw document "[")
        (out document (format nil "~a 0 0 ~:*~a 0 0" factor))
        (add-raw document "]")))))

(defun write-type3-encoding (document number font)
  (with-object (document number)
    (with-dictionary (document)
      (add-entry document "Type" :name "Encoding")
      (add-name document "Differences")
      (with-array (document)
        (loop with undefined = :start
              for code from (type3-first font) to (type3-last font)
              for known = (gethash code (type3-procedures font))
              do (when (or (eq undefined :start) (if known undefined (not undefined)))
                   (add-integer document code)
                   (unless known (add-name document t1:+notdef+)))
                 (when known (add-name document (format nil "a~d" code)))
                 (setf undefined (not known)))))))

(defun write-type3-dictionaries (backend font procedures)
  (with-backend (document) backend
    (let* ((use (type3-use font)) (details (font-use-details use))
           (to-unicode (and (flag-p backend :gen-tounicode)
                            (write-raw-to-unicode backend details)))
           widths encoding characters)
      (with-object (document (font-use-object use))
        (with-dictionary (document)
          (add-entries document "Type" :name "Font" "Subtype" :name "Type3"
                                "Name" :name (format nil "F~d" (font-use-number use)))
          (when (font-use-attributes use)
            (out document (format nil "~%~a~%" (font-use-attributes use))))
          (add-name document "FontBBox")
          (with-array (document)
            (dolist (n (or (type3-box font) '(0 0 0 0))) (add-integer document n)))
          (write-type3-resources backend font procedures)
          (setf widths (create-object document :other)
                encoding (create-object document :other)
                characters (create-object document :other))
          (add-entries document "FirstChar" :integer (type3-first font)
                                "LastChar" :integer (type3-last font)
                                "Widths" :reference widths "Encoding" :reference encoding
                                "CharProcs" :reference characters)
          (when to-unicode (add-entry document "ToUnicode" :reference to-unicode))))
      (with-object (document widths)
        (add-raw document "[")
        (loop for code from (type3-first font) to (type3-last font)
              for width = (gethash code (type3-widths font) 0)
              do (out document (if procedures
                                   (format nil " ~a" (shortest-token width))
                                   (format nil "~a " (decimal-token width 2)))))
        (add-raw document "]"))
      (write-type3-encoding document encoding font)
      (with-object (document characters)
        (with-dictionary (document)
          (loop for code from (type3-first font) to (type3-last font)
                for number = (gethash code (type3-procedures font))
                when number do (add-entry document (format nil "a~d" code) :reference number)))))))

(defun check-last-code (backend details stage)
  (when (> (font-details-last-code details) 255)
    (report-warning (backend-host backend) "font"
                    (format nil "discarding characters above 255 in type 3 font '~a' in ~a"
                            (font-details-name details) stage))))

(defun write-type3-font (backend use procedures)
  "writet3. PROCEDURES is a function as of CHARACTER-PROCEDURES, or NIL for a PK font."
  (let* ((details (font-use-details use)) (codes (remove 255 (used-chars use) :test #'<))
         (font (make-type3 use (or (first codes) 256) (or (first (last codes)) 256))))
    (check-last-code backend details "write")
    (cond (procedures
           (take-procedures font procedures)
           (write-type3-dictionaries backend font procedures)
           (note-file-end (backend-host backend) :font))
          (t (call-with-pk-file backend details
                                (lambda (octets dpi new-dpi)
                                  (write-pk-chars backend font octets dpi new-dpi)
                                  (setf *current-file* nil)
                                  (write-type3-dictionaries backend font nil)))))))

(defun drawn-by-user-p (use)
  (let ((name (font-details-ps-name (font-use-details use))))
    (and name (not (wide-p use)) (search "none" name) t)))

(defun announce-characters (backend)
  "do_pdf_preroll_font for all fonts. Returns true if there was one to announce."
  (with-backend (document) backend
    (let ((procedures (character-procedures (backend-host backend))) (found nil))
      (do-objects (number entry document :font)
        (let ((use (gethash (entry-key entry) (font-uses backend))))
          (when (and (drawn-by-user-p use) (plusp (hash-table-count (font-use-used use))))
            (setf found t)
            (when procedures
              (check-last-code backend (font-use-details use) "preroll")
              (dolist (code (remove 255 (used-chars use) :test #'<))
                (funcall procedures 1 (font-use-number use) code))))))
      found)))
