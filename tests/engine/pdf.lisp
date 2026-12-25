(in-package :lisptex.engine.tests)

;;; The M9 families write PDF files: \outputmode is 1, so besides the transcript the octets of
;;; main.pdf are compared, without the /ID that depends on the directory of a run. Fragments are
;;; in pdf-fragments.txt. A program has the fonts \f0 to \f9 (Type 1 of Computer Modern, the
;;; virtual fonts of the PSNFSS metrics over Type 1 with an encoding file, and an OpenType and a
;;; TrueType font with two-byte encoding), the color stacks \stacka and \stackb, the object
;;; \lastone, the forms \forma to \formc and the images \imga to \imgc.

(loop for name being the hash-keys of (read-fragments "tests/engine/pdf-fragments.txt")
        using (hash-value lines)
      do (setf (gethash name *fragments*) lines))

(defparameter *pdf-files*
  '(("rgb.png" . "harness/corpus/latex/rgb.png")
    ("alpha.png" . "harness/corpus/latex/alpha.png")
    ("photo.jpg" . "harness/corpus/latex/photo.jpg")
    ("pages.pdf" . "harness/corpus/latex/pages.pdf")
    ("bits.jb2" . "tests/engine/pdf-files/bits.jb2")
    ("chess.enc" . "tests/engine/pdf-files/chess.enc")))

(sb-posix:setenv "MKTEXPK" "0" 1)

(defun pdf-inputs ()
  (loop for (name . file) in *pdf-files*
        collect (cons name (asdf:system-relative-pathname "lisptex-engine" file))))

(defparameter *pdf-setup*
  '("\\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 "
    "\\showboxdepth=100 \\showboxbreadth=100 \\tracingonline=1 "
    "\\def\\f#1{\\csname f#1\\endcsname}"
    "\\def\\deffont#1{\\expandafter\\font\\csname #1\\endcsname}"
    "\\deffont{f0}=cmr10 \\deffont{f1}=cmr7 \\deffont{f2}=cmti10 \\deffont{f3}=cmbx10 "
    "\\deffont{f4}=cmtt10 \\deffont{f5}=ptmr7t \\deffont{f6}=ptmb7t \\deffont{f7}=ptmri8r "
    "\\directlua{function def(cs, t) local id = font.define(t) tex.definefont(cs, id) return id end"
    " function wide(cs, file, format, name, glyphs) local t = font.read_tfm('cmr10', 655360)"
    " t.name = name t.psname = name t.filename = file t.format = format t.encodingbytes = 2"
    " t.embedding = 'subset' t.type = 'real'"
    " for c, ch in pairs(t.characters) do ch.index = math.fmod(c, glyphs) + 1 ch.tounicode = nil end"
    " return def(cs, t) end"
    " wide('f8', 'lmroman10-regular.otf', 'opentype', 'LMRoman10-Regular', 200)"
    " wide('f9', 'mpchessfont.ttf', 'truetype', 'MPChess', 12)"
    " function show(...) local t = table.pack(...) for i = 1, t.n do t[i] = tostring(t[i]) end"
    " texio.write_nl(table.concat(t, ' ')) end"
    " function vmini(name, size, cmds) local t = font.read_tfm('cmr10', size) t.name = name"
    " t.type = 'virtual' t.fonts = { { name = 'cmr10', size = size }, { name = 'cmti10', size = size } }"
    " for c, ch in pairs(t.characters) do ch.commands = cmds(c) end return t end}"
    "\\f0 \\baselineskip=12pt \\hsize=200pt \\parindent=15pt \\tolerance=10000 "
    "\\vsize=100pt \\maxdepth=2pt \\topskip=10pt \\pagewidth=300pt \\pageheight=200pt "
    "\\def\\line#1{\\hbox to\\hsize{#1\\hfil}}\\def\\break{\\penalty-10000 }"
    "\\def\\rlap#1{\\hbox to 0pt{#1\\hss}}"
    "\\def\\rotatedbox#1{\\hbox{\\pdfextension save\\pdfextension setmatrix{0 1 -1 0}"
    "\\rlap{#1}\\pdfextension restore}}"
    "\\def\\scaledbox#1{\\hbox{\\pdfextension save\\pdfextension setmatrix{1.5 0 0 0.8}"
    "\\rlap{#1}\\pdfextension restore}}"
    "\\edef\\stacka{\\pdffeedback colorstackinit page direct{0 g 0 G}}"
    "\\edef\\stackb{\\pdffeedback colorstackinit{0 g}}"
    "\\immediate\\pdfextension obj{<< /First /Object >>}\\edef\\lastone{\\pdffeedback lastobj}"
    "\\setbox1\\hbox{\\f0 first form}\\saveboxresource 1 "
    "\\edef\\forma{\\the\\lastsavedboxresourceindex}\\let\\formb\\forma \\let\\formc\\forma"))

(defparameter *pdf-image-setup*
  '("\\saveimageresource{rgb.png}\\edef\\imga{\\the\\lastsavedimageresourceindex}"
    "\\let\\imgb\\imga \\let\\imgc\\imga"))

(defparameter *pdf-report*
  '("\\message{[\\pdffeedback lastobj,\\pdffeedback lastannot,\\pdffeedback lastlink,"
    "\\the\\lastsavedboxresourceindex,\\the\\lastsavedimageresourceindex,\\the\\outputmode]}"
    "\\line{\\f0 last line}"
    "\\directlua{texio.write_nl('objects ' .. pdf.getmaxobjnum())}"))

(defun pdf-program (setup body)
  (program (append *reserve-node-memory* *pdf-setup* setup body *pdf-report*)))

(defun pdf-items (sections atoms)
  (loop for atom in atoms
        collect (fragment (pick sections (+ (first atom) (second atom))) atom)))

(defun render-pdf-text (atoms)
  (pdf-program '() (pdf-items #("pdf-text") atoms)))

(defun render-pdf-rules (atoms)
  (pdf-program '() (pdf-items #("pdf-rules" "pdf-rules" "pdf-text") atoms)))

(defun render-pdf-links (atoms)
  (pdf-program '() (pdf-items #("pdf-links" "pdf-links" "pdf-links" "pdf-text") atoms)))

(defun render-pdf-objects (atoms)
  (pdf-program '() (pdf-items #("pdf-objects" "pdf-objects" "pdf-objects" "pdf-text") atoms)))

(defun render-pdf-forms (atoms)
  (pdf-program '() (pdf-items #("pdf-forms" "pdf-forms" "pdf-forms" "pdf-rules" "pdf-text")
                              atoms)))

(defun render-pdf-images (atoms)
  (pdf-program *pdf-image-setup*
               (pdf-items #("pdf-images" "pdf-images" "pdf-images" "pdf-forms" "pdf-text")
                          atoms)))

(defun render-pdf-document (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (pdf-program (fragments "pdf-document" params)
                 (pdf-items #("pdf-document" "pdf-document" "pdf-text" "pdf-links") body))))

(defun render-pdf-compression (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (pdf-program (append (fragments "pdf-compression" params) *pdf-image-setup*)
                 (pdf-items #("pdf-text" "pdf-objects" "pdf-forms" "pdf-images" "pdf-links"
                              "pdf-compression" "pdf-rules")
                            body))))

(defun render-pdf-errors (atoms)
  (pdf-program *pdf-image-setup*
               (pdf-items #("pdf-errors" "pdf-errors" "pdf-errors" "pdf-text" "pdf-links")
                          atoms)))

(defun render-pdf-virtual (atoms)
  (pdf-program '() (pdf-items #("pdf-virtual" "pdf-virtual" "pdf-virtual" "pdf-text") atoms)))

(defmacro define-pdf-family (name render)
  `(define-test ,name
     :parent parity
     (cond ((and *only-families*
                 (not (member ,(string name) *only-families* :test #'string=)))
            (skip "not among LISPTEX_ENGINE_FAMILIES"))
           ((engines-available-p)
            (let ((*inputs* (pdf-inputs)))
              (is = 0 (tally-diverged
                       (check-family ',name (generator (font-atoms))
                                     (lambda (parts) (,render (apply #'append parts))))))))
           (t (skip "luatex or build/lisptex is not available")))))

(define-pdf-family pdf-text render-pdf-text)
(define-pdf-family pdf-rules render-pdf-rules)
(define-pdf-family pdf-links render-pdf-links)
(define-pdf-family pdf-objects render-pdf-objects)
(define-pdf-family pdf-forms render-pdf-forms)
(define-pdf-family pdf-images render-pdf-images)
(define-pdf-family pdf-document render-pdf-document)
(define-pdf-family pdf-compression render-pdf-compression)
(define-pdf-family pdf-errors render-pdf-errors)
(define-pdf-family pdf-virtual render-pdf-virtual)
