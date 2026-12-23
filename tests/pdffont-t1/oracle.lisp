(in-package :lisptex.pdffont-t1.tests)

(defstruct (document (:constructor make-document (fonts items &optional files)))
  "FONTS are (tfm-name . codes), ITEMS are (text type) map items, FILES are (name . octets)
visible in the working directory."
  fonts items files)

(defstruct (outcome (:type list))
  descriptors encodings warnings)

(defun document-octets (document name)
  (or (cdr (assoc name (document-files document) :test #'string=))
      (file-octets name)))

(defun dict-text (dict)
  (let ((copy (pdf:make-pdf-dict)))
    (dolist (key (pdf:pdf-dict-keys dict) (pdf:write-pdf-object-to-string copy))
      (unless (string= (if (pdf:pdf-name-p key) (pdf:pdf-name-value key) key) "FontFile")
        (pdf:pdf-dict-set copy key (pdf:pdf-dict-get dict key))))))

(defun sorted-records (records)
  (sort (copy-list records) #'string< :key #'first))

;;; Reference side

(defun document-source (document)
  (with-output-to-string (s)
    (format s "\\catcode123=1 \\catcode125=2 \\directlua{dofile('setup.lua')}\\outputmode=1 ~
               \\hbadness=10000 \\setbox0=\\vbox{}~%")
    (loop for (tfm-name . codes) in (document-fonts document)
          do (format s "\\font\\f=~a \\setbox0=\\vbox{\\unvbox0 " tfm-name)
             (dolist (code codes) (format s "\\hbox{\\f\\char~d}" code))
             (format s "}~%"))
    (format s "\\shipout\\box0 \\end~%")))

(defun document-setup (document)
  (with-output-to-string (s)
    (format s "tex.enableprimitives('',tex.extraprimitives())~%")
    (loop for (text type) in (document-items document)
          do (format s "pdf.~a([==[~a]==])~%" (if (eq type :file) "mapfile" "mapline") text))))

(defun log-warnings (log)
  (loop for line in (uiop:split-string log :separator '(#\Newline))
        for at = (or (search "(map file): " line) (search "(type 1): " line))
        when (and (eql 0 (search "warning  (" line)) at
                  (not (search "is not a standard font" line)))
          collect (subseq line at)))

(defun reference-records (path)
  (let ((doc (pdf:parse-pdf-file path)) (descriptors '()) (encodings '()))
    (flet ((get-value (dict key) (pdf:parsed-pdf-resolve doc (pdf:pdf-dict-get dict key))))
      (dolist (number (pdf:parsed-pdf-object-numbers doc))
        (let* ((object (pdf:parsed-pdf-get-object doc number))
               (type (and (pdf:pdf-dict-p object) (pdf:pdf-dict-get object "Type")))
               (type (and (pdf:pdf-name-p type) (pdf:pdf-name-value type))))
          (cond ((equal type "FontDescriptor")
                 (let ((file (and (pdf:pdf-dict-get object "FontFile")
                                  (get-value object "FontFile"))))
                   (push (cons (dict-text object)
                               (and file
                                    (cons (coerce (pdf:pdf-stream-data file) 'octets)
                                          (loop for key in '("Length1" "Length2" "Length3")
                                                collect (pdf:pdf-int-value
                                                         (get-value (pdf:pdf-stream-dict file)
                                                                    key))))))
                         descriptors)))
                ((and (equal type "Font") (pdf:pdf-ref-p (pdf:pdf-dict-get object "Encoding")))
                 (push (list (pdf:pdf-name-value (pdf:pdf-dict-get object "BaseFont"))
                             (dict-text (get-value object "Encoding")))
                       encodings))))))
    (values (sorted-records descriptors) (sorted-records encodings))))

(defun reference-outcome (document)
  "What LuaTeX embeds for DOCUMENT, or :ERROR if it stops with a fatal error."
  (with-scratch (directory)
    (flet ((file (name) (merge-pathnames name directory)))
      (loop for (name . octets) in (document-files document)
            do (write-octets octets (file name)))
      (write-text (document-setup document) (file "setup.lua"))
      (write-text (document-source document) (file "main.tex"))
      (uiop:run-program (list "env" "max_print_line=100000"
                              (namestring (program-path "luatex"))
                              "--ini" "--interaction=batchmode" "main.tex")
                        :directory directory :output nil :ignore-error-status t)
      (let ((log (latin1-text (read-octets (file "main.log")))))
        (cond ((search "! error:" log) :error)
              ((search (format nil "~%! ") log)
               (error "the reference document is broken:~%~a" log))
              (t (multiple-value-bind (descriptors encodings)
                     (reference-records (file "main.pdf"))
                   (make-outcome :descriptors descriptors :encodings encodings
                                 :warnings (log-warnings log)))))))))

;;; Our side, following create_fontdictionary

(defun preset-from-tfm (descriptor octets)
  (let ((font (fonts:load-tfm octets)))
    (flet ((metric (char reader)
             (let ((metric (fonts:find-char font (char-code char))))
               (if metric (funcall reader metric) 0))))
      (preset-metrics descriptor (fonts:font-size font)
                      :h-height (metric #\h #'fonts:metric-height)
                      :cap-h-height (metric #\H #'fonts:metric-height)
                      :y-depth (metric #\y #'fonts:metric-depth)
                      :period-width (metric #\. #'fonts:metric-width)
                      :x-height (fonts:font-param font 5)
                      :quad (fonts:font-param font 6)))))

(defun document-table (document)
  (let ((table (make-map-table :reader (lambda (name) (document-octets document name)))))
    (loop for (text type) in (document-items document)
          do (process-map-item table text type))
    table))

(defun embed-for-document (document descriptor tags)
  (let* ((file (map-entry-file (descriptor-map-entry descriptor)))
         (program (and file
                       (embed-type1 descriptor (document-octets document file) :tags tags))))
    (cons (pdf:write-pdf-object-to-string (descriptor-dict descriptor))
          (and program
               (list (font-program-octets program)
                     (font-program-length1 program)
                     (font-program-length2 program)
                     (font-program-length3 program))))))

(defun subject-records (document)
  "Descriptor records and encoding records of DOCUMENT. Fonts naming the same encoding file
share one encoding object."
  (let ((table (document-table document))
        (tags (make-tag-registry))
        (shared (make-hash-table :test #'equal))
        (descriptors '())
        (encodings '()))
    (loop for (tfm-name . codes) in (document-fonts document)
          for entry = (find-map-entry table tfm-name)
          for descriptor = (make-descriptor entry)
          for encoding-file = (map-entry-encoding entry)
          for encoding = (and encoding-file
                              (or (gethash encoding-file shared)
                                  (setf (gethash encoding-file shared)
                                        (parse-encoding
                                         (document-octets document encoding-file)))))
          do (preset-from-tfm descriptor (file-octets (concatenate 'string tfm-name ".tfm")))
             (push descriptor descriptors)
             (when encoding
               (mark-encoding-codes encoding codes)
               (push (cons descriptor encoding) encodings))
             (cond ((map-entry-builtin-p entry))
                   (encoding (mark-encoded-glyphs descriptor encoding codes))
                   (t (mark-builtin-codes descriptor codes))))
    (let ((records (loop for descriptor in (nreverse descriptors)
                         collect (embed-for-document document descriptor tags))))
      (list records
            (loop for (descriptor . encoding) in encodings
                  collect (list (descriptor-base-font descriptor)
                                (pdf:write-pdf-object-to-string (encoding-dict encoding))))))))

(defun subject-outcome (document)
  (handler-case
      (multiple-value-bind (records warnings)
          (collecting-warnings (subject-records document))
        (make-outcome :descriptors (sorted-records (first records))
                      :encodings (sorted-records (second records))
                      :warnings warnings))
    (pdffont-error () :error)))

(defun describe-difference (reference subject)
  (cond ((or (eq reference :error) (eq subject :error))
         (format nil "fatal error on one side only: reference ~a, subject ~a"
                 (eq reference :error) (eq subject :error)))
        ((not (equal (outcome-warnings reference) (outcome-warnings subject)))
         (format nil "warnings~%  ~s~%  ~s" (outcome-warnings reference)
                 (outcome-warnings subject)))
        ((not (equal (outcome-encodings reference) (outcome-encodings subject)))
         (format nil "encodings~%  ~s~%  ~s" (outcome-encodings reference)
                 (outcome-encodings subject)))
        (t
         (loop for a in (outcome-descriptors reference)
               for b in (outcome-descriptors subject)
               unless (equalp a b)
                 return (if (string= (first a) (first b))
                            (format nil "~a~%  lengths ~s ~s, first differing octet ~s" (first a)
                                    (cddr a) (cddr b) (mismatch (second a) (second b)))
                            (format nil "descriptors~%  ~a~%  ~a" (first a) (first b)))
               finally (return "different numbers of descriptors")))))

(defun without-warning-order (outcome)
  (if (eq outcome :error)
      outcome
      (make-outcome :descriptors (outcome-descriptors outcome)
                    :encodings (outcome-encodings outcome)
                    :warnings (sort (copy-list (outcome-warnings outcome)) #'string<))))

(defun same-outcome-p (document &key (warning-order t))
  "The reference embeds fonts in font file order, so a document whose fonts are listed
otherwise needs WARNING-ORDER to be false."
  (let ((reference (reference-outcome document)) (subject (subject-outcome document)))
    (unless warning-order
      (setf reference (without-warning-order reference)
            subject (without-warning-order subject)))
    (or (equalp reference subject)
        (progn (format *error-output* "~&~a~%" (describe-difference reference subject))
               nil))))

;;; Every Type 1 font in the reference font map

(defun random-subset (items size)
  (let ((state (make-random-state t)) (items (coerce items 'vector)))
    (sort (remove-duplicates (loop repeat size
                                   collect (aref items (random (length items) state))))
          #'<)))

(defun existing-codes (tfm-file)
  (loop with font = (fonts:load-tfm (file-octets tfm-file))
        for code below 256
        when (fonts:char-exists-p font code) collect code))

(defun mapped-fonts ()
  "One (tfm-name . codes) per installed font file named in pdftex.map, with random codes."
  (let ((entries (loop for line in (t1::map-file-lines (file-octets "pdftex.map"))
                       for entry = (parse-quietly line)
                       when (and entry (map-entry-file entry)
                                 (eq (map-entry-format entry) :type1))
                         collect entry))
        (seen (make-hash-table :test #'equal)))
    (flet ((tfm (entry) (concatenate 'string (map-entry-tfm-name entry) ".tfm"))
           (vf (entry) (concatenate 'string (map-entry-tfm-name entry) ".vf")))
      (find-files (append (mapcar #'tfm entries)
                          (mapcar #'vf entries)
                          (mapcar #'map-entry-file entries)
                          (remove nil (mapcar #'map-entry-encoding entries))))
      (loop for entry in entries
            for file = (map-entry-file entry)
            for encoding = (map-entry-encoding entry)
            for codes = (and (not (gethash file seen))
                             (find-file file)
                             (find-file (tfm entry))
                             (not (find-file (vf entry)))
                             (or (null encoding) (find-file encoding))
                             (existing-codes (tfm entry)))
            when codes
              do (setf (gethash file seen) t)
              and collect (cons (map-entry-tfm-name entry)
                                (random-subset codes (1+ (random 40))))))))

(defun compare-mapped-fonts (fonts)
  "Compare FONTS in one document, halving it around fatal errors. Returns the number of
fonts embedded identically."
  (let ((document (make-document fonts '())))
    (cond ((and (rest fonts) (eq (reference-outcome document) :error))
           (let ((half (floor (length fonts) 2)))
             (+ (compare-mapped-fonts (subseq fonts 0 half))
                (compare-mapped-fonts (subseq fonts half)))))
          ((same-outcome-p document :warning-order nil) (length fonts))
          (t (format *error-output* "~&differs: ~s~%" fonts)
             0))))

(p:define-test installed-fonts-embed-byte-for-byte
  (let ((fonts (mapped-fonts)))
    (p:true (> (length fonts) 300))
    (format *error-output* "~&comparing ~d installed fonts~%" (length fonts))
    (p:is = (length fonts)
          (loop while fonts
                sum (compare-mapped-fonts (loop repeat 60 while fonts collect (pop fonts)))))))

(p:define-test computer-modern-subsets-and-whole-fonts
  (for-all (codes (c:generator (list (integer 0 127) :min-length 1 :max-length 30)) :trials 25)
    (let ((codes (sort (remove-duplicates codes) #'<)))
      (same-outcome-p (make-document
                       (loop for name in '("cmr10" "cmmi10" "cmsy10" "cmtt10")
                             collect (cons name codes))
                       '(("=cmtt10 CMTT10 <<cmtt10.pfb" :line)
                         ("=cmsy10 CMSY10 4 <cmsy10.pfb" :line)))
                      :warning-order nil))))

;;; Generated fonts and map lines

(defparameter *tfm-names*
  #("cmr10" "cmr9" "cmr8" "cmr7" "cmr6" "cmr5" "cmbx10" "cmtt10" "cmti10" "cmsl10"))

(defun encoding-file (model)
  "An .enc file giving the glyphs of MODEL, and one it lacks, the codes from 40 on."
  (let ((names (append (mapcar #'car (model-glyphs model)) '("Missing"))))
    (latin1 (format nil "/Test [~%~{/~a~%~}] def~%"
                    (loop for code below 128
                          collect (or (and (>= code 40) (nth (- code 40) names)) ".notdef"))))))

(defun generated-document (specs)
  (let ((fonts '()) (items '()) (files '()))
    (loop for spec in specs
          for tfm-name across *tfm-names*
          for index from 0
          for model = (decode-spec spec)
          for file = (format nil "gen~d.~:[pfb~;pfa~]" index (option-p model 8))
          for encoding = (and (option-p model 13) (format nil "gen~d.enc" index))
          do (push (cons file (render-type1 model (format nil "Test-Font~d" index))) files)
             (when encoding (push (cons encoding (encoding-file model)) files))
             (push (list (format nil "~a Gen~d ~@[<~a ~]~:[<~;<<~]~a" tfm-name index
                                 encoding (option-p model 14) file)
                         :line)
                   items)
             (push (cons tfm-name
                         (sort (remove-duplicates
                                (loop for choice in (or (fourth spec) '(0))
                                      collect (+ 40 (mod choice 60))))
                               #'<))
                   fonts))
    (make-document (nreverse fonts) (nreverse items) files)))

(p:define-test generated-fonts-embed-byte-for-byte
  (for-all (specs (c:generator (list (font-spec-generator) :min-length 1 :max-length 10))
                  :trials 80)
    (same-outcome-p (generated-document specs) :warning-order nil)))

(defparameter *map-tokens*
  #("CMR" "Times-Italic" "34" "8" "\" .5 SlantFont \"" "\"1.2ExtendFont -0.1 SlantFont\""
    "\" TeXBase1Encoding ReEncodeFont \"" "<cmr10.pfb" "<<cmr10.pfb" "<[cmtt10.pfb" "<" "<<"
    "<[" "cmr10.pfb" "<8r.enc" "8r.enc" "<[8r.enc" "\"3 SlantFont\"" "\"-6 ExtendFont\""
    "\"0.5 Foo\"" "\"1 SlantFont" "Pid" "<cmmi10.pfb" "12ab"))

(defun map-item-generator ()
  (c:generator
   (c:tuple (integer 0 5) (integer 0 9)
            (list (c:tuple (integer 0 23) (integer 0 3)) :max-length 6))))

(defun map-item-text (item)
  "Tokens are separated by blanks, some of which are left out where that keeps them apart."
  (destructuring-bind (operation spacing tokens) item
    (format nil "~a~:[~; ~]cmr10 ~:{~a~:[ ~;~]~}"
            (nth operation '("" "+" "=" "-" "=" "+"))
            (< spacing 3)
            (loop for (token space) in tokens
                  for text = (aref *map-tokens* token)
                  collect (list text
                                (and (zerop space)
                                     (not (alphanumericp (char text (1- (length text)))))))))))

(p:define-test generated-map-items-agree
  (for-all (items (c:generator (list (map-item-generator) :min-length 1 :max-length 4))
                  :trials 150)
    (same-outcome-p
     (make-document '(("cmr10" 65 66 110))
                    (append (loop for item in items collect (list (map-item-text item) :line))
                            '(("+cmr10 Fallback <cmsy10.pfb" :line)))))))
;;; Wide (CID-keyed) Type 1 fonts

(defparameter *wide-setup* "
tex.enableprimitives('',tex.extraprimitives())
pdf.settypeonewidemode(1)
local characters = {}
for i, glyph in ipairs(glyphs) do
  characters[1000+i] = {index=glyph, width=327680, height=400000, depth=0}
end
font.current(font.define{
  name='wide', fullname='CMR10', psname='CMR10', type='real', format='type1',
  filename=kpse.find_file('cmr10.pfb', 'type1 fonts'), encodingbytes=2, embedding='subset',
  size=655360, designsize=655360, characters=characters,
  cidinfo={registry='Adobe', ordering='Identity', supplement=0, version=1},
  parameters={slant=0, space=1, space_stretch=1, space_shrink=1, x_height=282168,
              quad=655361, extra_space=0}})
")

(defun wide-reference (glyphs)
  (with-scratch (directory)
    (flet ((file (name) (merge-pathnames name directory)))
      (write-text (format nil "glyphs = {~{~d~^,~}}~a" glyphs *wide-setup*) (file "setup.lua"))
      (write-text (format nil "\\catcode123=1 \\catcode125=2 \\directlua{dofile('setup.lua')}~
                               \\outputmode=1 \\shipout\\vbox{~{\\hbox{\\char~d}~}}\\end~%"
                          (loop for nil in glyphs for code from 1001 collect code))
                  (file "main.tex"))
      (uiop:run-program (list (namestring (program-path "luatex"))
                              "--ini" "--interaction=batchmode" "main.tex")
                        :directory directory :output nil :ignore-error-status t)
      (first (reference-records (file "main.pdf"))))))

(p:define-test wide-fonts-embed-byte-for-byte
  (for-all (glyphs (c:generator (list (integer 0 127) :min-length 1 :max-length 20)) :trials 25)
    (let* ((glyphs (remove-duplicates glyphs))
           (entry (make-map-entry :tfm-name "wide" :ps-name "CMR10" :flags 4 :file "cmr10.pfb"
                                  :included-p t :subsetted-p t :cid-keyed-p t))
           (descriptor (mark-cids (make-descriptor entry)
                                  (loop for glyph in glyphs collect (cons glyph 5000)))))
      (preset-metrics descriptor 655360 :x-height 282168 :quad 655361)
      (equalp (wide-reference glyphs)
              (quietly (lambda ()
                         (embed-for-document (make-document '() '()) descriptor
                                             (make-tag-registry))))))))
