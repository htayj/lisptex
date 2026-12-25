(in-package #:lisptex.pdfpage)

(defstruct page-content
  "A finished content stream with its fonts (resource fonts in order of first use) and the
names of the forms and images it paints."
  (kind :page :type (member :page :form))
  (octets (empty-octets) :type octets)
  (fonts '() :type list)
  (xobjects '() :type list)
  (resource-suffix (empty-octets) :type octets))

(defun make-page-writer (&key (decimal-digits 3) (resource-suffix (empty-octets))
                           (on-warning (constantly nil)) (on-capture (constantly nil))
                           (while-capturing #'funcall) (take-captured (constantly nil)))
  "A writer for one PDF file. DECIMAL-DIGITS is \\pdfvariable decimaldigits, clamped to 3..5.
ON-WARNING receives LuaTeX's warning tag (NIL for a plain message) and text. A host that sends its
printing elsewhere while LuaTeX's goes to the string pool gives three functions: ON-CAPTURE is
called when that begins for good, WHILE-CAPTURING calls its argument with printing diverted, and
TAKE-CAPTURED returns what was printed there since it was last called, or NIL."
  (let ((w (%make-page-writer :decimal-digits (min 5 (max 3 decimal-digits))
                              :resource-suffix resource-suffix
                              :on-warning on-warning :on-capture on-capture
                              :while-capturing while-capturing :take-captured take-captured)))
    (define-color-stack w *default-color* :mode :direct :page-start-p t)
    w))

(defun begin-page (w &key (kind :page) (x 0) (y 0))
  "Start a page or form. (X, Y) is the origin of the shipped box, where page colors go."
  (declare (type (member :page :form) kind) (type position-sp x y))
  (when (page-writer-kind w)
    (fail "a ~(~a~) is already open" (page-writer-kind w)))
  (setf (page-writer-kind w) kind
        (page-writer-fill w) 0
        (page-writer-fonts w) '()
        (page-writer-xobjects w) '()
        (page-writer-positions w) '()
        (page-writer-mode w) :page
        (page-writer-writing-mode w) :horizontal
        (page-writer-hex-p w) nil
        (page-writer-raster-per-sp w) (/ (ten-power (page-writer-decimal-digits w)) +sp-per-bp+)
        (page-writer-pdf-h w) 0
        (page-writer-pdf-v w) 0
        (page-writer-current-tm-a w) 0
        (page-writer-font w) nil
        (page-writer-resource w) nil
        (page-writer-current-resource w) nil
        (page-writer-size w) 0
        (page-writer-current-size w) 0
        (page-writer-need-font-p w) nil
        (page-writer-need-matrix-p w) nil
        (page-writer-line-width-set-p w) nil
        (page-writer-render-mode-set-p w) nil)
  (when (eq kind :page)
    (start-page-colors w x y))
  w)

(defun end-page (w)
  "Close the open page or form and return its PAGE-CONTENT."
  (let ((kind (or (page-writer-kind w) (fail "no page is open"))))
    (enter-page-mode w)
    (setf (page-writer-kind w) nil)
    (when (page-writer-positions w)
      (fail "~d unmatched 'save' after ~(~a~) shipout" (length (page-writer-positions w)) kind))
    (make-page-content :kind kind
                       :octets (subseq (page-writer-data w) 0 (page-writer-fill w))
                       :fonts (reverse (page-writer-fonts w))
                       :xobjects (reverse (page-writer-xobjects w))
                       :resource-suffix (page-writer-resource-suffix w))))

(defun font-resource-name (font suffix)
  (format nil "F~d~a" (page-font-number font) (map 'string #'code-char suffix)))

(defun page-content-font-resources (content object-number)
  "The /Font resource dictionary of CONTENT. OBJECT-NUMBER maps a font to its object number."
  (lisptex.pdfobj:make-pdf-dict
   (loop for font in (page-content-fonts content)
         collect (cons (font-resource-name font (page-content-resource-suffix content))
                       (lisptex.pdfobj:pdf-ref (funcall object-number font) 0)))))

(defun write-command (w command)
  (etypecase command
    (glyph (place-glyph w (glyph-font command) (glyph-code command)
                        (glyph-x command) (glyph-y command) (glyph-expansion command)))
    (rule (place-rule w (rule-x command) (rule-y command) (rule-width command)
                      (rule-height command)
                      :kind (rule-kind command) :line-width (rule-line-width command)))
    (literal (put-literal w (literal-bytes command) (literal-placement command)
                          (literal-x command) (literal-y command) :lua-p (literal-lua-p command)))
    (save-state (put-save w (save-state-x command) (save-state-y command)))
    (restore-state (put-restore w (restore-state-x command) (restore-state-y command)))
    (matrix-change (put-matrix w (matrix-change-bytes command)
                               (matrix-change-x command) (matrix-change-y command)))
    (color-change (put-color w (color-change-stack command) (color-change-action command)
                             (color-change-bytes command)
                             (color-change-x command) (color-change-y command)))
    (xobject (place-xobject w (xobject-name command) (xobject-matrix command)
                            (xobject-digits command) (xobject-x command) (xobject-y command))))
  nil)

(defun write-page (w commands &key (kind :page) (x 0) (y 0))
  "Write COMMANDS as one page or form and return its PAGE-CONTENT."
  (begin-page w :kind kind :x x :y y)
  (dolist (command commands)
    (write-command w command))
  (end-page w))
