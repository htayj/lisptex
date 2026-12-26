(in-package :lisptex.engine.tests)

;;; The M5 math families typeset formulas inside \setbox and show the boxes, so no page is made.
;;; A program is a list of atoms as in builder.lisp. The numbers of the atoms are read off one by
;;; one to grow a formula: each number picks a construction, which may ask for subformulas, down
;;; to a fixed depth, so a shrunk list of atoms is a shrunk formula. The settings, the contexts
;;; of displays, the errors and the macros are fragments of math-fragments.txt.

(defun read-math-fragments ()
  (let ((sections (make-hash-table :test #'equal))
        (current nil))
    (with-open-file (in (asdf:system-relative-pathname "lisptex-engine"
                                                       "tests/engine/math-fragments.txt")
                        :external-format :latin-1)
      (loop for line = (read-line in nil)
            while line
            do (if (and (> (length line) 3) (string= "== " line :end2 3))
                   (setf current (subseq line 3)
                         (gethash current sections) '())
                   (push line (gethash current sections)))))
    (loop for name being the hash-keys of sections using (hash-value lines)
          do (setf (gethash name sections) (coerce (reverse lines) 'vector)))
    sections))

(defparameter *math-fragments* (read-math-fragments))

(defun math-section (name)
  (or (gethash name *math-fragments*) (error "no fragments ~A" name)))

(defun math-fragment (name atom &optional (rotate 0))
  (destructuring-bind (i a b) atom
    (let ((numbers (list i a b)))
      (fill-fragment (pick (math-section name) (nth (mod rotate 3) numbers))
                     (nth (mod (+ rotate 1) 3) numbers)
                     (nth (mod (+ rotate 2) 3) numbers)))))

(defun math-fragments (name atoms &optional (rotate 0))
  (loop for atom in atoms collect (math-fragment name atom rotate)))

(defun math-definitions (name)
  (coerce (math-section name) 'list))

(defun math-program (lines)
  (builder-program (append (math-definitions "setup") lines)))

;;; Formulas

(defun number-source (atoms)
  "A function that hands out the numbers of ATOMS one by one, then zeros."
  (let ((numbers (loop for atom in atoms append (copy-list atom))))
    (lambda () (if numbers (pop numbers) 0))))

(defparameter *math-symbols*
  #("a" "b" "x" "y" "f" "1" "2" "+" "-" "=" "<" "(" ")" "," "\\alpha " "\\sum " "\\int "
    "\\times " "\\in " "A" "V" "j" "." "!" "\\infty " "T" "/" ";" ">" "[" "]" "|" "0" "o"))

(defparameter *math-delimiters*
  #("(" ")" "[" "]" "|" "." "/" "<" ">" "\\delimiter\"4266308 " "\\delimiter\"5267309 "
    "\\Udelimiter 4 3 \"28 " "\\delimiter\"26A30C " "\\delimiter\"222378 "))

(defparameter *math-classes*
  #("\\mathord" "\\mathop" "\\mathbin" "\\mathrel" "\\mathopen" "\\mathclose" "\\mathpunct"
    "\\mathinner" "\\underline" "\\overline"))

(defparameter *math-styles*
  #("\\displaystyle " "\\textstyle " "\\scriptstyle " "\\scriptscriptstyle "
    "\\crampeddisplaystyle " "\\crampedtextstyle " "\\crampedscriptstyle "
    "\\crampedscriptscriptstyle "))

(defparameter *math-spaces*
  #("\\mkern3mu " "\\mskip4mu plus 2mu " "\\kern2pt " "\\hskip1pt plus 1pt " "\\nonscript "
    "\\nonscript\\mskip5mu " "\\penalty50 " "\\mkern-2mu " "\\mskip\\thickmuskip " "\\/"
    "\\ " "\\discretionary{-}{}{}" "\\vrule height 4pt width 1pt " "\\relax "
    "\\mskip 2mu minus 1fil " "\\hfil "))

(defparameter *math-accents*
  #("\\mathaccent\"7016 " "\\mathaccent\"017E " "\\mathaccent\"705E " "\\mathaccent\"0365 "
    "\\Umathaccent 0 0 \"16 " "\\Umathaccent fixed 0 0 \"5E "
    "\\Umathaccent bottom 0 0 \"16 " "\\Umathaccent both 0 0 \"5E 0 0 \"16 "
    "\\Umathaccent overlay 0 0 \"2F " "\\Umathaccent top fixed 0 3 \"65 "
    "\\Umathaccent both fixed 0 0 \"7E fixed 0 0 \"5E "
    "\\Umathaccent 0 0 \"5E fraction 500 "))

(defparameter *math-radicals*
  #("\\radical\"270370 " "\\Uradical 2 \"70 " "\\radical\"270371 " "\\Uradical 3 \"70 "
    "\\Udelimiterover 3 \"7A " "\\Udelimiterunder 3 \"7A " "\\Uoverdelimiter 3 \"7A "
    "\\Uunderdelimiter 3 \"7A " "\\Uradical width 20pt 3 \"70 "
    "\\Udelimiterover width 30pt left 3 \"7A "))

(defparameter *math-fractions*
  #("\\over " "\\atop " "\\above 1pt " "\\overwithdelims() " "\\atopwithdelims[] "
    "\\abovewithdelims.. 2pt " "\\above 0pt " "\\Uskewed / " "\\Uskewedwithdelims / () "
    "\\above exact 1pt " "\\above norule 1pt " "\\Uskewed / exact " "\\Uskewed / noaxis "))

(defparameter *math-texts*
  #("\\hbox{ab}" "\\hbox{}" "\\vcenter{\\hbox{x}}" "\\vcenter to 20pt{\\hbox{x}\\hbox{y}}"
    "\\vbox{\\hbox{u}}" "\\raise2pt\\hbox{r}" "\\vcenter spread 3pt{\\hrule height 2pt}"
    "\\hbox to 12pt{q\\hss}" "\\copy1 " "\\lower1pt\\hbox{$z$}" "\\vtop{\\hbox{t}}"
    "\\char`\\x " "\\mathchar\"0141 " "\\Umathchar 1 1 \"42 " "\\Umathcharnum \"6100043 "
    "\\delimiter\"4162362 " "\\indent " "\\vadjust{\\kern1pt}" "\\mark{m}" "\\insert100{i}"))

(defun math-list (next depth)
  (with-output-to-string (out)
    (dotimes (k (1+ (mod (funcall next) 3)))
      (write-string (math-item next depth) out))))

(defun math-item (next depth)
  "One item of a formula. NEXT hands out numbers; beyond DEPTH 3 only symbols are made."
  (let ((k (funcall next)))
    (flet ((symbol () (pick *math-symbols* (funcall next)))
           (sub () (math-list next (1+ depth)))
           (field ()
             (let ((n (funcall next)))
               (if (evenp n)
                   (pick *math-symbols* n)
                   (format nil "{~A}" (math-list next (1+ depth))))))
           (delimiter () (pick *math-delimiters* (funcall next))))
      (if (>= depth 3)
          (symbol)
          (case (mod k 44)
            ((0 1 2 3 4 5 6 7 8 9) (pick *math-symbols* k))
            (10 (format nil "~A^~A" (symbol) (field)))
            (11 (format nil "~A_~A" (symbol) (field)))
            (12 (format nil "~A^~A_~A" (symbol) (field) (field)))
            (13 (format nil "~A_~A^~A" (symbol) (field) (field)))
            (14 (format nil "{~A}" (sub)))
            (15 (format nil "{~A}^~A" (sub) (field)))
            ((16 17) (format nil "{~A~A~A}" (sub) (pick *math-fractions* (funcall next)) (sub)))
            (18 (format nil "\\sqrt{~A}" (sub)))
            (19 (format nil "~A~A" (pick *math-radicals* (funcall next)) (field)))
            ((20 21) (format nil "\\left~A~A\\right~A" (delimiter) (sub) (delimiter)))
            (22 (format nil "\\left~A~A\\middle~A~A\\right~A"
                        (delimiter) (sub) (delimiter) (sub) (delimiter)))
            (23 (format nil "~A~A" (pick *math-accents* (funcall next)) (field)))
            (24 (format nil "~A~A^~A_~A"
                        (pick #("\\sum" "\\int" "\\mathop{ab}") (funcall next))
                        (pick #("" "\\limits" "\\nolimits" "\\displaylimits") (funcall next))
                        (field) (field)))
            (25 (format nil "\\mathop{~A}~A_~A" (sub)
                        (pick #("" "\\limits" "\\nolimits") (funcall next)) (field)))
            ((26 27) (format nil "~A~A" (pick *math-classes* (funcall next)) (field)))
            (28 (pick *math-styles* (funcall next)))
            (29 (format nil "\\mathchoice{~A}{~A}{~A}{~A}" (sub) (sub) (symbol) (symbol)))
            ((30 31) (pick *math-spaces* (funcall next)))
            ((32 33) (pick *math-texts* (funcall next)))
            (34 (format nil "{\\fam~D ~A}" (mod (funcall next) 5) (sub)))
            (35 (format nil "\\Uroot 3 \"70 ~A~A" (field) (field)))
            (36 (format nil "\\Ustack{~A\\over ~A}" (sub) (sub)))
            (37 (format nil "\\Uleft ~A~A~A\\Uright ~A~A"
                        (pick #("" "height 12pt " "height 8pt depth 4pt " "axis " "noaxis "
                                "exact " "class 3 " "height 10pt depth 2pt axis exact ")
                              (funcall next))
                        (delimiter) (sub)
                        (pick #("" "depth 5pt " "height 6pt depth 6pt exact " "class 1 ")
                              (funcall next))
                        (delimiter)))
            (38 (format nil "~A\\Usuperscript~A\\Usubscript~A" (symbol) (field) (field)))
            (39 (format nil "~A\\Unosuperscript~A\\Unosubscript~A" (symbol) (field) (field)))
            (40 (format nil "\\Uvextensible ~A~A"
                        (pick #("" "height 15pt depth 3pt " "height 9pt axis ") (funcall next))
                        (delimiter)))
            (41 (format nil "^~A" (field)))
            (42 (format nil "{~A}_~A^~A" (symbol) (field) (field)))
            (t (format nil "~A~A" (symbol) (symbol))))))))

(defun math-formula (atoms)
  (math-list (number-source atoms) 0))

(defun math-atoms (atoms)
  "The first two atoms, for settings and context, and the rest (at least one) for the formula."
  (values (first atoms)
          (or (second atoms) (first atoms))
          (or (cddr atoms) (list (first atoms)))))

;;; Families

(defun render-math-inline (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (declare (ignore second))
    (math-program
     (list (format nil "\\setbox2\\hbox~A{~A$~A$~A}"
                   (pick #("" "" " to 150pt" " spread 5pt") (second first))
                   (pick #("" "a" "\\mathsurround=2pt " "a ") (third first))
                   (math-formula rest)
                   (pick #("" "b" "\\hfil" " c") (first first)))
           "\\showbox2" *box-report*))))

(defun render-math-parameters (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (math-program
     (append (math-fragments "params" (list first second))
             (math-fragments "params" (subseq atoms 0 (min 3 (length atoms))) 1)
             (list (format nil "\\setbox2\\hbox{$~A$}" (math-formula rest))
                   "\\showbox2"
                   (math-fragment "param-reads" first 2)
                   (math-fragment "param-reads" second 2)
                   *box-report*)))))

(defun render-math-displays (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (math-program
     (append (list "\\setbox2\\vbox{%")
             (joined (math-fragments "display-params" (list first second)))
             (list (format nil "~A$$~A~A~A$$~A\\par"
                           (math-fragment "display-before" first 1)
                           (math-fragment "display-inside" second 1)
                           (math-formula rest)
                           (math-fragment "display-eqno" first 2)
                           (math-fragment "display-after" second 2))
                   "\\showlists}" "\\showbox2" *box-report*)))))

(defun render-math-alignments (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (math-program
     (append (list "\\catcode`\\&=4 \\setbox2\\vbox{%")
             (joined (math-fragments "display-params" (list first)))
             (list (format nil "~A$$~A~A~A$$~A\\par"
                           (math-fragment "display-before" first 1)
                           (math-fragment "display-inside" second 1)
                           (fill-fragment (math-fragment "display-align" second)
                                          (first (first rest)) (second (first rest)))
                           (math-fragment "display-align-end" first 2)
                           (math-fragment "display-after" second 2))
                   "\\showlists}" "\\showbox2" *box-report*)))))

(defun render-math-errors (atoms)
  (math-program
   (append (math-definitions "error-defs")
           (list "\\catcode`\\&=4 \\setbox2\\vbox{\\hsize=150pt %")
           (math-fragments "errors" atoms)
           (list "\\par\\showlists}" "\\showbox2" *box-report*))))

(defun render-math-macros (atoms)
  (math-program
   (append (math-definitions "macro-defs")
           (list "\\setbox2\\vbox{\\hsize=200pt %")
           (math-fragments "macros" atoms)
           (list "\\par}" "\\showbox2" *box-report*))))

(defun render-math-lists (atoms)
  (math-program
   (append (math-fragments "params" (list (first atoms)))
           (loop for atom in atoms
                 collect (format nil "\\setbox2\\hbox{$~A$}" (math-fragment "lists" atom)))
           (list "\\showbox2" *box-report*))))

(defun render-math-lua (atoms)
  (math-program
   (append *lua-setup*
           (loop for atom in atoms
                 collect (format nil "\\directlua{~A}" (math-fragment "lua" atom))
                 collect (math-fragment "lua-tex" atom 1))
           (list *box-report*))))

;;; Displays on the main vertical list reach the page builder, as in pages.lisp: the transcript
;;; shows its decisions and the DVI file the pages.

(defun page-display (atom k)
  (let ((numbers (list (third atom) (first atom) (second atom))))
    (format nil "~A$$~A~A~A$$~A\\par"
            (math-fragment "display-before" atom 1)
            (math-fragment "display-inside" numbers 1)
            (if (zerop (mod (+ k (first atom)) 4))
                (math-fragment "display-align" numbers)
                (math-formula (list atom numbers)))
            (if (zerop (mod (+ k (first atom)) 4))
                ""
                (math-fragment "display-eqno" atom 2))
            (math-fragment "display-after" numbers 2))))

(defun render-math-pages (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (append (math-definitions "setup")
                          (list "\\catcode`\\&=4 ")
                          (fragments "page-params" params))
                  (output-routine (first atoms) 3)
                  (append
                   (math-fragments "display-params" params 1)
                   (loop for atom in body
                        for k from 0
                        collect (page-display atom k)
                        append (case (mod (second atom) 3)
                                 (0 '())
                                 (1 (list (format nil "\\line{k~D}" k)))
                                 (t (list (fragment "page-items" atom 1))))))
                  :tracing (evenp (first (first atoms))))))

(define-page-family math-pages render-math-pages)

(defparameter *usage-setup*
  '("\\catcode`\\^=7 \\catcode`\\_=8 \\catcode`\\$=3 "
    "\\font\\tenrm=cmr10 \\font\\sevenrm=cmr7 \\font\\fiverm=cmr5 "
    "\\font\\teni=cmmi10 \\font\\seveni=cmmi7 \\font\\fivei=cmmi5 "
    "\\font\\tensy=cmsy10 \\font\\sevensy=cmsy7 \\font\\fivesy=cmsy5 \\font\\tenex=cmex10 "
    "\\tenrm "
    "\\textfont0=\\tenrm \\scriptfont0=\\sevenrm \\scriptscriptfont0=\\fiverm "
    "\\textfont1=\\teni \\scriptfont1=\\seveni \\scriptscriptfont1=\\fivei "
    "\\textfont2=\\tensy \\scriptfont2=\\sevensy \\scriptscriptfont2=\\fivesy "
    "\\textfont3=\\tenex \\scriptfont3=\\tenex \\scriptscriptfont3=\\tenex "
    "\\mathcode`\\+=\"202B \\mathcode`\\-=\"2200 \\mathcode`\\==\"303D "
    "\\mathcode`\\<=\"313C \\mathcode`\\>=\"313E "
    "\\mathcode`\\(=\"4028 \\mathcode`\\)=\"5029 \\mathcode`\\[=\"405B \\mathcode`\\]=\"505D "
    "\\mathcode`\\,=\"613B \\mathcode`\\;=\"603B \\mathcode`\\.=\"013A \\mathcode`\\/=\"013D "
    "\\mathcode`\\|=\"026A \\mathcode`\\!=\"5021 "
    "\\delcode`\\(=\"028300 \\delcode`\\)=\"029301 \\delcode`\\[=\"05B302 \\delcode`\\]=\"05D303 "
    "\\delcode`\\|=\"26A30C \\delcode`\\/=\"02F30E \\delcode`\\<=\"26830A \\delcode`\\>=\"26930B "
    "\\delimiterfactor=901 \\delimitershortfall=5pt \\nulldelimiterspace=1.2pt \\scriptspace=0.5pt "
    "\\relpenalty=500 \\binoppenalty=700 "
    "\\mathchardef\\alpha=\"010B \\mathchardef\\sum=\"1350 \\mathchardef\\int=\"1352 "
    "\\mathchardef\\times=\"2202 \\mathchardef\\in=\"3232 \\mathchardef\\infty=\"0231 "
    "\\def\\sqrt{\\radical\"270370 }"
    "\\directlua{function say_usage(k) texio.write_nl('U' .. k .. ': ' .. status.node_mem_usage) end live = {}}"))

(defun usage-step (atom k)
  (destructuring-bind (i a b) atom
    (let ((reg (mod a 4))
          (reg2 (mod b 4))
          (val (1+ (mod a 9))))
      (case (mod i 18)
        (0 (format nil "\\setbox~D\\hbox{a~D\\kern~Dpt}" reg val (1+ (mod b 5))))
        (1 (format nil "\\setbox~D\\vbox{\\hbox{u}\\kern~Dpt\\hbox{v}}" reg (mod b 5)))
        (2 (format nil "\\setbox~D\\vtop{\\hbox{t}\\hrule width ~Dpt height 2pt}" reg (1+ (mod b 4))))
        (3 (format nil "\\setbox~D\\hbox{}" reg))
        (4 (format nil "\\setbox~D\\copy~D " reg reg2))
        (5 (format nil "\\setbox~D\\box~D " reg reg2))
        (6 (format nil "{\\setbox~D\\hbox{g~D}\\directlua{say_usage('~Dg')}}" reg val k))
        (7 (format nil "{\\global\\setbox~D\\hbox{G~D}\\directlua{say_usage('~DG')}}" reg val k))
        (8 (format nil "\\localleftbox{L~D}" val))
        (9 "\\localleftbox{}")
        (10 (format nil "\\localrightbox{R~D}" val))
        (11 "\\localrightbox{}")
        (12 (format nil "\\attribute~D=~D " (1+ (mod b 3)) val))
        (13 (format nil "\\attribute~D=-\"7FFFFFFF " (1+ (mod b 3))))
        (14 (format nil "\\setbox~D\\hbox{$~A$}" reg (math-formula (list atom))))
        (15 (format nil "\\setbox~D\\hbox{$\\vcenter{\\hbox{vc~D}}+a_~D$}" reg val (mod b 3)))
        (16 (format nil "\\directlua{local n = node.new('~A') live[rawlen(live)+1] = n}"
                    (pick #("kern" "glyph" "penalty" "rule" "glue" "hlist" "vlist") b)))
        (t (format nil "\\directlua{local m = rawlen(live) if m > 0 then local n = live[m] live[m] = nil if ~D == 0 then node.set_attribute(n, 1, ~D) live[m] = n elseif ~D == 1 then local c = node.copy(n) live[m] = c node.flush_node(n) elseif ~D == 2 then tex.box[~D] = node.hpack(n) else node.flush_node(n) end end}"
                   (mod b 4) val (mod b 4) (mod b 4) reg))))))

(defun render-node-mem-usage (atoms)
  (program
   (append *usage-setup*
           (list "\\directlua{say_usage(0)}")
           (loop for atom in atoms
                 for k from 1
                 collect (usage-step atom k)
                 collect (format nil "\\directlua{say_usage(~D)}" k))
           (list "\\directlua{for i = 1, rawlen(live) do node.flush_node(live[i]) end live = {} for r = 0, 3 do tex.box[r] = nil end say_usage('end')}"))))

(define-family-test node-mem-usage (generator (builder-atoms)) #'render-node-mem-usage)
(define-family-test math-inline (generator (builder-atoms)) #'render-math-inline)
(define-family-test math-parameters (generator (builder-atoms)) #'render-math-parameters)
(define-family-test math-displays (generator (builder-atoms)) #'render-math-displays)
(define-family-test math-alignments (generator (builder-atoms)) #'render-math-alignments)
(define-family-test math-errors (generator (builder-atoms)) #'render-math-errors)
(define-family-test math-macros (generator (builder-atoms)) #'render-math-macros)
(define-family-test math-lists (generator (builder-atoms)) #'render-math-lists)
(define-family-test math-lua (generator (builder-atoms)) #'render-math-lua)
