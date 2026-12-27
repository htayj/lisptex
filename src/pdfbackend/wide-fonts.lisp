(in-package :lisptex.pdfbackend)

;;; Fonts with two-byte codes, which are the glyph indices of a TrueType or OpenType file.

(defun hundredth-width (width size)
  "divide_scaled_n(width, size, 10000)"
  (round-half-away (* (/ (float width 1d0) (float size 1d0)) 1d4)))

(defun used-glyphs (use)
  "Lists (index width code) by index; the first code of a glyph counts."
  (let ((details (font-use-details use)) (seen (make-hash-table)) (glyphs '()))
    (dolist (code (used-chars use) (sort glyphs #'< :key #'first))
      (let ((index (funcall (font-details-char-index details) code)))
        (unless (gethash index seen)
          (setf (gethash index seen) t)
          (push (list index
                      (hundredth-width (funcall (font-details-char-width details) code)
                                       (font-details-size details))
                      code)
                glyphs))))))

(defun wide-width-token (details width)
  (let ((units (font-details-units-per-em details)))
    (if (and (eq (font-details-format details) :opentype) (/= units 1000))
        (let ((tenths (round (* (/ (* width units) 10000d0) 10))))
          (format nil "~:[~;-~]~d.~d" (minusp tenths) (truncate (abs tenths) 10)
                  (rem (abs tenths) 10)))
        (decimal-token width 1))))

(defun write-wide-widths (document details glyphs)
  (with-new-object (document)
    (with-array (document)
      (loop with rest = glyphs
            while rest
            do (add-integer document (first (first rest)))
               (with-array (document)
                 (loop for (index width) = (pop rest)
                       do (add-raw document (wide-width-token details width))
                       while (eql (first (first rest)) (1+ index))))))))

(defun wide-font-metrics (details)
  (flet ((metric (reader char) (metric-of reader details (char-code char))))
    (sfnt:preset-font-metrics :font-size (font-details-size details)
                              :char-h-height (metric #'font-details-char-height #\h)
                              :char-cap-h-height (metric #'font-details-char-height #\H)
                              :char-y-depth (metric #'font-details-char-depth #\y)
                              :char-dot-width (metric #'font-details-char-width #\.)
                              :x-height (font-details-x-height details)
                              :quad (font-details-quad details))))

(defun has-ttf-outlines-p (backend details)
  (let ((header (file-header-octets (backend-host backend) (font-details-file-name details) 4)))
    (and header
         (not (and (= (length header) 4)
                   (equalp header #(79 84 84 79)))))))

(defun effective-wide-format (backend details)
  (let ((format (font-details-format details)))
    (if (and (eq format :opentype) (has-ttf-outlines-p backend details))
        :truetype
        format)))

(defun wide-font-program (backend tex-font details octets indices name tag metrics)
  "The embedded font, its CIDSet or NIL, and its format. METRICS is updated from the file."
  (let ((subset (and tag t))
        (sub-font (max 0 (1- (font-details-sub-font details))))
        (stream-provider (font-details-stream-provider details))
        (provider (glyph-stream-provider (backend-host backend)))
        (host (backend-host backend)))
    (flet ((compact ()
             (multiple-value-bind (program cids found)
                 (handler-case
                     (sfnt:subset-cff-from-sfnt octets indices name (or tag "")
                                                :subset-p subset
                                                :ttc-index sub-font
                                                :tex-font tex-font
                                                :stream-provider stream-provider
                                                :glyph-stream-provider provider
                                                :warn (lambda (kind text)
                                                        (report-warning host kind text)))
                   (sfnt:cff-error (condition) (fail "cff" "~a" condition))
                   (sfnt:sfnt-missing-table (condition) (fail "ttf font" "~a" condition))
                   (sfnt:sfnt-error (condition) (fail "type 0" "~a" condition)))
               (sfnt:apply-sfnt-metrics metrics found)
               (values program cids :opentype))))
      (if (eq (effective-wide-format backend details) :opentype)
          (compact)
          (multiple-value-bind (program cids stem)
              (handler-case
                  (sfnt:subset-truetype-cid octets indices
                                            :subset-p subset
                                            :ttc-index sub-font
                                            :tex-font tex-font
                                            :stream-provider stream-provider
                                            :glyph-stream-provider provider)
                (sfnt:sfnt-missing-table (condition) (fail "ttf" "~a" condition))
                (sfnt:sfnt-error (condition) (fail "type 2" "~a" condition)))
            (cond ((eq program :cff-in-ttc) (compact))
                  (t (when stem (sfnt:apply-sfnt-metrics metrics nil :stem-v stem))
                     (values program cids :truetype))))))))

(defun call-with-wide-font (backend details function)
  "Call FUNCTION with the octets of the font file."
  (let ((host (backend-host backend)) (name (font-details-file-name details)))
    (multiple-value-bind (octets path)
        (read-data-file host (if (eq (font-details-format details) :truetype) :truetype :opentype)
                        name)
      (unless octets
        (fail (if (eq (font-details-format details) :truetype) "type 2" "type 0")
              "cannot find file '~a'" name))
      (with-noted-file (host (if (eq (font-details-embedding details) :full) :font :font-subset)
                             (or path name))
        (funcall function (as-octets octets))))))

(defun wide-unicodes (backend use)
  "write_cid_tounicode: what each glyph index maps to. The fonts that share the object of USE are
asked in the order of their numbers, each for the characters used in it, and the first answer for
an index stays: the font's own tounicode, else that of USE, else the code if neither font has
tounicode strings."
  (let ((found (make-hash-table)) (base (font-use-details use)))
    (dolist (other (sorted-uses backend))
      (when (or (eq other use) (eq (font-use-base other) use))
        (let ((details (font-use-details other)))
          (dolist (code (used-chars other))
            (let ((index (funcall (font-details-char-index details) code)))
              (unless (gethash index found)
                (let ((own (font-details-to-unicode-p details))
                      (parent (and (not (eq other use)) (font-details-to-unicode-p base))))
                  (setf (gethash index found)
                        (or (and own (funcall (font-details-char-to-unicode details) code))
                            (and parent (funcall (font-details-char-to-unicode base) code))
                            (and (not own) (not parent) code))))))))))
    found))

(defun wide-to-unicode (backend use glyphs name tag)
  "The number of the ToUnicode stream."
  (with-backend (document) backend
    (let ((number (create-object document :other)) (unicodes (wide-unicodes backend use)))
      (with-stream-object
          (document number
                    (as-octets
                     (sfnt:generate-cid-tounicode-cmap
                      (loop for (index) in glyphs
                            for unicode = (gethash index unicodes)
                            when unicode collect (cons index unicode))
                      :font-name name :subset-tag tag))))
      number)))

(defstruct (wide-names (:constructor make-wide-names (name tag)))
  (name "" :type string)
  (tag nil :type (or null string)))

(defun base-name (names) (format nil "~@[~a+~]~a" (wide-names-tag names) (wide-names-name names)))

(defun write-wide-descriptor (backend tex-font details glyphs names)
  "The number of the descriptor and the format of the font file."
  (with-backend (document) backend
    (let ((number (descriptor-number backend (wide-names-name names)))
          (metrics (wide-font-metrics details))
          (format (font-details-format details))
          (cid-set nil) (file nil))
      (unless (eq (font-details-embedding details) :none)
        (multiple-value-bind (program cids found)
            (call-with-wide-font
             backend details
             (lambda (octets)
               (wide-font-program backend tex-font details octets (mapcar #'first glyphs)
                                  (wide-names-name names) (wide-names-tag names) metrics)))
          (setf format found)
          (when (and cids (wide-names-tag names) (not (flag-p backend :omit-cidset))
                     (= (document-major-version document) 1))
            (setf cid-set (create-object document :other))
            (with-stream-object (document cid-set (as-octets cids))))
          (setf file (create-object document :other))
          (with-stream-object (document file (as-octets program))
            (when (eq format :opentype)
              (add-entry document "Subtype" :name "CIDFontType0C")))))
      (with-object (document number)
        (write-value document
                     (sfnt:build-font-descriptor-dict
                      (wide-names-name names) metrics
                      :subset-tag (wide-names-tag names) :flags 4
                      :fontfile-key (if (eq format :opentype) "FontFile3" "FontFile2")
                      :fontfile-objnum file :cidset-objnum cid-set)))
      (values number format))))

(defun write-wide-dictionaries (backend use names descriptor widths to-unicode format)
  (with-backend (document) backend
    (let ((details (font-use-details use)) (descendant nil))
      (with-object (document (font-use-object use))
        (with-dictionary (document)
          (add-entries document "Type" :name "Font" "Subtype" :name "Type0"
                                "Encoding" :name (if (eq (font-details-writing-mode details)
                                                         :vertical)
                                                     "Identity-V"
                                                     "Identity-H")
                                "BaseFont" :name (base-name names))
          (setf descendant (create-object document :other))
          (add-name document "DescendantFonts")
          (with-array (document) (add-reference document descendant))
          (add-entry document "ToUnicode" :reference to-unicode)))
      (with-object (document descendant)
        (with-dictionary (document)
          (add-entry document "Type" :name "Font")
          (if (eq format :opentype)
              (add-entry document "Subtype" :name "CIDFontType0")
              (add-entries document "Subtype" :name "CIDFontType2"
                                    "CIDToGIDMap" :name "Identity"))
          (add-entries document "BaseFont" :name (base-name names)
                                "FontDescriptor" :reference descriptor "W" :reference widths)
          (add-name document "CIDSystemInfo")
          (with-dictionary (document)
            (add-entries document "Registry" :string (or (font-details-registry details) "Adobe")
                                  "Ordering" :string (or (font-details-ordering details)
                                                         "Identity")
                                  "Supplement" :integer (font-details-supplement details))))))))

(defun write-wide-font (backend use)
  "create_cid_fontdictionary"
  (with-backend (document subset-tags) backend
    (let* ((details (font-use-details use))
           (glyphs (used-glyphs use))
           (name (or (font-details-ps-name details) (font-details-full-name details)
                     (font-details-name details))))
      (unless (member (font-details-format details) '(:opentype :truetype))
        (fail "font" "file format '~(~a~)' for '~a' is incompatible with wide characters"
              (font-details-format details) (font-details-name details)))
      (let ((names (make-wide-names
                    name
                    (unless (member (font-details-embedding details) '(:none :full))
                      (multiple-value-bind (tag round)
                          (sfnt:make-cid-subset-tag
                           (loop for (index width) in glyphs collect (cons index width))
                           name :used-tags subset-tags)
                        (when (> round 2)
                          (report-warning (backend-host backend) "subsets"
                                          (format nil "subset-tag collision, resolved in round ~d"
                                                  round)))
                        tag))))
            (widths (write-wide-widths document details glyphs)))
        (multiple-value-bind (descriptor format)
            (write-wide-descriptor backend (font-use-number use) details glyphs names)
          (write-wide-dictionaries
           backend use names descriptor widths
           (wide-to-unicode backend use glyphs name (wide-names-tag names)) format))))))
