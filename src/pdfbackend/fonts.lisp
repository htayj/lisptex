(in-package :lisptex.pdfbackend)

;;; pdffont.c and writefont.c. Fonts of one name at several sizes share an object.

(defstruct (font-use (:constructor make-font-use (number details)))
  "A font in use. BASE is the font whose object this one shares, or NIL."
  (number 0 :type fixnum)
  (details nil :type font-details)
  (map-entry nil :type (or null t1:map-entry))
  (object 0 :type fixnum)
  (base nil :type (or null font-use))
  (page-font nil :type (or null page:page-font))
  (used (make-hash-table) :type hash-table)
  (attributes nil :type (or null string)))

(defun wide-p (use) (= (font-details-encoding-bytes (font-use-details use)) 2))

(defun shareable-p (a b)
  (let ((x (font-use-details a)) (y (font-use-details b)))
    (flet ((same (reader)
             (let ((value (funcall reader x)))
               (and value (equal value (funcall reader y))))))
      (if (or (font-details-registry x) (font-details-registry y) (wide-p a) (wide-p b))
          (and (same #'font-details-file-name) (same #'font-details-full-name))
          (and (font-use-map-entry a) (font-use-map-entry b) (same #'font-details-name))))))

(defun find-shared-font (backend use)
  (with-backend (document) backend
    (do-objects (number entry document :font)
      (let ((other (gethash (entry-key entry) (font-uses backend))))
        (when (shareable-p use other) (return other))))))

(defun page-font-for (use base)
  (let ((details (font-use-details use)))
    (page:make-page-font
     :number (font-use-number use) :base (and base (font-use-page-font base))
     :size (font-details-size details)
     :char-width (font-details-char-width details) :char-index (font-details-char-index details)
     :format (font-details-format details) :wide-p (wide-p use)
     :units-per-em (font-details-units-per-em details)
     :slant (font-details-slant details) :extend (font-details-extend details)
     :squeeze (font-details-squeeze details) :line-width (font-details-line-width details)
     :render-mode (font-details-render-mode details)
     :writing-mode (font-details-writing-mode details))))

(defun take-map-entry (backend use)
  "Look the font up in the map, which may also slant and extend it."
  (let* ((details (font-use-details use))
         (entry (with-font-warnings (backend)
                  (t1:find-map-entry (pdf-backend-map-table backend)
                                     (font-details-name details)))))
    (when entry
      (setf (font-use-map-entry use) entry)
      (when (or (t1:map-entry-slant-set-p entry) (t1:map-entry-extend-set-p entry))
        (setf details (copy-font-details details)
              (font-use-details use) details)
        (when (t1:map-entry-slant-set-p entry)
          (setf (font-details-slant details) (t1:map-entry-slant entry)))
        (when (t1:map-entry-extend-set-p entry)
          (setf (font-details-extend details) (t1:map-entry-extend entry)))))))

(defun font-use-of (backend font)
  "pdf_init_font: the use of the font numbered FONT, set up at the first call, which is also when the
host learns that the font is used."
  (let ((uses (font-uses backend)))
    (or (gethash font uses)
        (let ((use (make-font-use font (font-details-of (backend-host backend) font))))
          (take-map-entry backend use)
          (let ((base (find-shared-font backend use)))
            (if base
                (setf (font-use-base use) base)
                (setf (font-use-object use)
                      (create-object (pdf-backend-document backend) :font font)))
            (setf (font-use-page-font use) (page-font-for use base)))
          (setf (font-use-attributes use) (gethash font (font-attributes backend))
                (gethash font uses) use)
          (font-used (backend-host backend) font)
          use))))

(defun base-font (use) (or (font-use-base use) use))

(defun mark-char (use code) (setf (gethash code (font-use-used use)) t))

(defun used-chars (use)
  (sort (loop for code being the hash-keys of (font-use-used use) collect code) #'<))

(defun font-object-number (backend font)
  "\\pdffeedback fontobjnum"
  (font-use-object (base-font (font-use-of backend font))))

(defun font-resource-number (backend font)
  "\\pdffeedback fontname: the number after F in the name of the resource."
  (font-use-number (base-font (font-use-of backend font))))

(defun include-characters (backend font codes)
  (let ((use (font-use-of backend font)))
    (map nil (lambda (code) (mark-char use code)) codes)))

(defun set-font-attributes (backend font tokens)
  "\\pdfextension fontattr, which does not bring the font into use."
  (let* ((text (text-of backend tokens)) (use (gethash font (font-uses backend)))
         (attributes (and (plusp (length text)) text)))
    (setf (gethash font (font-attributes backend)) attributes)
    (when use (setf (font-use-attributes use) attributes))))

(defun add-map-item (backend item type)
  "\\pdfextension mapfile (TYPE :FILE) and mapline (TYPE :LINE)"
  (with-font-warnings (backend)
    (t1:process-map-item (pdf-backend-map-table backend) item type)))

(defun define-glyph-unicode (backend glyph unicode)
  "\\pdfextension glyphtounicode with GLYPH and UNICODE as strings."
  (let ((digits (remove #\Space unicode)))
    (setf (gethash glyph (glyph-unicodes backend))
          (if (find #\Space (string-trim " " unicode))
              digits
              (parse-integer digits :radix 16)))))

;;; Fonts with a simple encoding

(defstruct (simple-font (:constructor make-simple-font (use codes)))
  "The font dictionary to write for USE, which shows CODES."
  (use nil :type font-use)
  (codes nil :type list)
  (widths 0 :type fixnum)
  (encoding nil :type (or null simple-encoding))
  (descriptor nil :type (or null simple-descriptor)))

(defstruct (simple-encoding (:constructor make-simple-encoding (encoding number)))
  (encoding nil :type t1:encoding)
  (number 0 :type fixnum))

(defstruct (simple-descriptor (:constructor make-simple-descriptor (descriptor)))
  "The descriptor shared by the fonts made from one font file."
  (descriptor nil :type t1:descriptor)
  (number 0 :type fixnum))

(defun char-width-token (details code)
  (let ((width (funcall (font-details-char-width details) code)))
    (decimal-token (round-half-away (* (/ (float width 1d0) (font-details-size details)) 1d4)) 1)))

(defun round-half-away (n)
  (declare (type double-float n))
  (if (minusp n) (- (values (floor (+ (- n) 0.5d0)))) (values (floor (+ n 0.5d0)))))

(defun write-widths (document details codes)
  (with-new-object (document)
    (add-raw document "[")
    (loop for (code next) on codes
          do (out document (char-width-token details code))
             (when next
               (loop repeat (- next code 1) do (out document " 0"))
               (out document " ")))
    (add-raw document "]")))

(defun encoding-named (backend name)
  (with-backend (document encodings) backend
    (or (gethash name (encodings backend))
        (let ((host (backend-host backend)))
          (multiple-value-bind (octets path) (read-data-file host :encoding name)
            (cond ((null octets) (fail "type 1" "cannot find encoding file '~a' for reading" name))
                  (t (note-file host :encoding (or path name))
                     (setf (gethash name (encodings backend))
                           (make-simple-encoding (t1:parse-encoding (as-octets octets) name)
                                                 (create-object document :other))))))))))

(defun metric-of (reader details code) (funcall (funcall reader details) code))

(defun new-descriptor (use)
  (let* ((details (font-use-details use))
         (descriptor (t1:make-descriptor (font-use-map-entry use)
                                         :full-name (font-details-full-name details))))
    (flet ((metric (reader char) (metric-of reader details (char-code char))))
      (t1:preset-metrics descriptor (font-details-size details)
                         :h-height (metric #'font-details-char-height #\h)
                         :cap-h-height (metric #'font-details-char-height #\H)
                         :y-depth (metric #'font-details-char-depth #\y)
                         :period-width (metric #'font-details-char-width #\.)
                         :x-height (font-details-x-height details)
                         :quad (font-details-quad details)))
    (make-simple-descriptor descriptor)))

(defun descriptor-for (backend use)
  (let ((file (t1:map-entry-file (font-use-map-entry use))) (table (descriptors backend)))
    (or (gethash file table) (setf (gethash file table) (new-descriptor use)))))

(defun write-font-program (backend descriptor)
  "Embed the font file of DESCRIPTOR if there is one, and return the number of the stream."
  (with-backend (document subset-tags) backend
    (let* ((entry (t1:descriptor-map-entry descriptor)) (host (backend-host backend)))
      (when (and (t1:map-entry-file entry) (t1:map-entry-included-p entry))
        (multiple-value-bind (octets path) (read-data-file host :type1 (t1:map-entry-file entry))
          (unless octets
            (fail "type 1" "cannot open file for reading '~a'" (t1:map-entry-file entry)))
          (note-file host (if (t1:map-entry-subsetted-p entry) :font-subset :font)
                     (or path (t1:map-entry-file entry)))
          (let ((program (t1:embed-type1 descriptor (as-octets octets) :tags subset-tags))
                (number (create-object document :other)))
            (with-stream-object (document number (as-octets (t1:font-program-octets program)))
              (add-entries document "Length1" :integer (t1:font-program-length1 program)
                                    "Length2" :integer (t1:font-program-length2 program)
                                    "Length3" :integer (t1:font-program-length3 program)))
            number))))))

(defun descriptor-text (backend descriptor file-number)
  "The descriptor dictionary. LuaTeX puts no space before the parenthesis of /CharSet."
  (let* ((octets (pdf:write-pdf-object-to-octets
                  (t1:descriptor-dict descriptor
                                      :font-file (and file-number (pdf:pdf-ref file-number 0))
                                      :omit-charset (flag-p backend :omit-charset)
                                      :major-version (document-major-version
                                                      (pdf-backend-document backend)))))
         (text (octets-string octets))
         (at (search "/CharSet (" text)))
    (if at
        (concatenate 'string (subseq text 0 (+ at 8)) (subseq text (+ at 9)))
        text)))

(defun write-descriptor (backend simple)
  (with-backend (document) backend
    (let* ((descriptor (simple-descriptor-descriptor simple))
           (number (descriptor-number backend (t1:descriptor-font-name descriptor)))
           (file-number (write-font-program backend descriptor)))
      (setf (simple-descriptor-number simple) number)
      (with-object (document number)
        (out document (descriptor-text backend descriptor file-number))))))

(defun descriptor-number (backend font-name)
  (let ((given (next-descriptor-number (backend-host backend) font-name)))
    (if (and given (plusp given)) given (create-object (pdf-backend-document backend) :other))))

(defun prepare-simple-font (backend use)
  "create_fontdictionary: write the widths and note which glyphs the font file must keep."
  (with-backend (document simple-fonts) backend
    (let* ((entry (font-use-map-entry use))
           (codes (remove-if (lambda (code) (> code 255)) (used-chars use)))
           (font (make-simple-font use codes)))
      (unless (eq (t1:map-entry-format entry) :type1)
        (fail "fonts" "the font file '~a' of '~a' is of a kind that is only supported with ~
                       two-byte encodings"
              (t1:map-entry-file entry) (font-details-name (font-use-details use))))
      (when (t1:map-entry-reencoded-p entry)
        (let ((encoding (encoding-named backend (t1:map-entry-encoding entry))))
          (setf (simple-font-encoding font) encoding)
          (t1:mark-encoding-codes (simple-encoding-encoding encoding) codes)))
      (setf (simple-font-widths font) (write-widths document (font-use-details use) codes))
      (if (t1:map-entry-builtin-p entry)
          (let ((descriptor (new-descriptor use)))
            (setf (simple-font-descriptor font) descriptor)
            (write-descriptor backend descriptor)
            (unless (t1:map-entry-standard-p entry)
              (report-warning (backend-host backend) "map file"
                              (format nil "font '~a' is not a standard font; I suppose it is ~
                                           available to your PDF viewer then"
                                      (t1:map-entry-ps-name entry)))))
          (let ((descriptor (descriptor-for backend use)))
            (setf (simple-font-descriptor font) descriptor)
            (if (simple-font-encoding font)
                (t1:mark-encoded-glyphs (simple-descriptor-descriptor descriptor)
                                        (simple-encoding-encoding (simple-font-encoding font))
                                        codes)
                (t1:mark-builtin-codes (simple-descriptor-descriptor descriptor) codes))))
      (push font simple-fonts))))

(defun write-to-unicode (backend font)
  "The number of the ToUnicode stream, or NIL if there is no table to make it from."
  (with-backend (document glyph-unicodes) backend
    (unless (zerop (hash-table-count glyph-unicodes))
      (let* ((encoding (simple-font-encoding font))
             (names (if encoding
                        (t1:encoding-glyph-names (simple-encoding-encoding encoding))
                        (t1:descriptor-builtin-names
                         (simple-descriptor-descriptor (simple-font-descriptor font)))))
             (name (if encoding
                       (t1:encoding-name (simple-encoding-encoding encoding))
                       (t1:map-entry-tfm-name (font-use-map-entry (simple-font-use font)))))
             (number (create-object document :other)))
        (unless names (fail "font" "builtin glyph names is empty"))
        (with-stream-object (document number
                                      (as-octets
                                       (sfnt:generate-simple-tounicode-cmap
                                        (loop for glyph across names
                                              for code from 0
                                              for unicode = (sfnt:parse-glyph-unicode
                                                             glyph glyph-unicodes)
                                              when unicode collect (cons code unicode))
                                        :name name))))
        number))))

(defun write-simple-font (backend font)
  (with-backend (document) backend
    (let* ((use (simple-font-use font))
           (codes (simple-font-codes font))
           (descriptor (simple-font-descriptor font))
           (encoding (simple-font-encoding font))
           (to-unicode (and (flag-p backend :gen-tounicode) (write-to-unicode backend font))))
      (with-object (document (font-use-object use))
        (with-dictionary (document)
          (add-entries document "Type" :name "Font" "Subtype" :name "Type1"
                                "BaseFont" :name (t1:descriptor-base-font
                                                  (simple-descriptor-descriptor descriptor))
                                "FontDescriptor" :reference (simple-descriptor-number descriptor)
                                "FirstChar" :integer (first codes)
                                "LastChar" :integer (first (last codes))
                                "Widths" :reference (simple-font-widths font))
          (when encoding
            (add-entry document "Encoding" :reference (simple-encoding-number encoding)))
          (when to-unicode (add-entry document "ToUnicode" :reference to-unicode))
          (add-data document (or (font-use-attributes use) "")))))))

(defun sorted-values (table)
  (mapcar #'cdr (sort (loop for key being the hash-keys of table using (hash-value value)
                            collect (cons key value))
                      #'string< :key #'car)))

(defun write-simple-fonts (backend)
  "write_fontstuff"
  (with-backend (document simple-fonts) backend
    (with-font-warnings (backend)
      (dolist (descriptor (sorted-values (descriptors backend)))
        (write-descriptor backend descriptor)))
    (dolist (encoding (sorted-values (encodings backend)))
      (with-object (document (simple-encoding-number encoding))
        (out document (pdf:write-pdf-object-to-octets
                       (t1:encoding-dict (simple-encoding-encoding encoding))))))
    (dolist (font (sort (copy-list simple-fonts) #'string<
                        :key (lambda (font)
                               (font-details-name (font-use-details (simple-font-use font))))))
      (write-simple-font backend font))))

;;; All fonts

(defun merge-font-uses (backend)
  "Fonts that share an object need the characters and attributes of each other. As in LuaTeX,
characters that the font with the object lacks are lost."
  (dolist (use (sorted-uses backend))
    (let ((base (font-use-base use)))
      (when base
        (loop with metrics = (host-metrics (backend-host backend))
              for code being the hash-keys of (font-use-used use)
              when (pack:char-known-p metrics (font-use-number base) code)
                do (mark-char base code))
        (let ((own (font-use-attributes use)) (shared (font-use-attributes base)))
          (cond ((null shared) (setf (font-use-attributes base) own))
                ((and own (string/= own shared))
                 (warn-user backend "fontattr of font ~d and ~d are conflicting, ~d is used"
                            (font-use-number base) (font-use-number use)
                            (font-use-number base)))))))))

(defun sorted-uses (backend)
  (sort (loop for use being the hash-values of (font-uses backend) collect use) #'<
        :key #'font-use-number))

(defun write-font (backend use)
  "do_pdf_font"
  (let ((entry (font-use-map-entry use)) (name (font-details-ps-name (font-use-details use))))
    (cond ((zerop (hash-table-count (font-use-used use))))
          ((wide-p use) (write-wide-font backend use))
          ((and name (search "none" name))
           (fail "type 3" "user type 3 fonts are not supported ('~a')" name))
          ((or (null entry) (not (or (t1:map-entry-ps-name entry) (t1:map-entry-file entry))))
           (fail "type 3" "font '~a' needs a PK font, which is not supported"
                 (font-details-name (font-use-details use))))
          (t (prepare-simple-font backend use)))))

(defun write-fonts (backend)
  (with-backend (document) backend
    (merge-font-uses backend)
    (do-objects (number entry document :font)
      (write-font backend (gethash (entry-key entry) (font-uses backend))))
    (write-simple-fonts backend)))
