(in-package :lisptex.engine.tests)

(defparameter *synctex-inputs*
  `(("inc_a.tex" . ,(format nil "\\hbox{from inc a \\kern 2pt \\vrule width 3pt height 4pt}~%~
                                 \\hbox{second line of inc a}~%"))
    ("inc_sub/inc_b.tex" . ,(format nil "\\vbox{\\hbox{sub b $a+b$}~%~
                                         \\hbox{sub b line two \\kern 3pt}}~%"))
    ("inc_empty.tex" . "")))

(defparameter *synctex-cli-modes*
  #((nil 1)
    (("--synctex=1") nil)
    (("--synctex=-1") nil)
    (("--synctex=2") nil)
    (("--synctex=8") nil)
    (("--synctex=9") nil)
    (("--synctex=-8") nil)
    (("--synctex=0") 1)))

(defparameter *synctex-setup*
  '("\\catcode`\\$=3 \\catcode`\\&=4 \\catcode`\\^=7 \\catcode`\\_=8 "
    "\\font\\tenrm=cmr10 \\font\\sevenrm=cmr7 \\font\\fiverm=cmr5 "
    "\\font\\teni=cmmi10 \\font\\seveni=cmmi7 \\font\\fivei=cmmi5 "
    "\\font\\tensy=cmsy10 \\font\\sevensy=cmsy7 \\font\\fivesy=cmsy5 "
    "\\font\\tenex=cmex10 \\tenrm "
    "\\textfont0=\\tenrm \\scriptfont0=\\sevenrm \\scriptscriptfont0=\\fiverm "
    "\\textfont1=\\teni \\scriptfont1=\\seveni \\scriptscriptfont1=\\fivei "
    "\\textfont2=\\tensy \\scriptfont2=\\sevensy \\scriptscriptfont2=\\fivesy "
    "\\textfont3=\\tenex \\scriptfont3=\\tenex \\scriptscriptfont3=\\tenex "
    "\\thinmuskip=3mu \\medmuskip=4mu plus 2mu minus 4mu \\thickmuskip=5mu plus 5mu "
    "\\mathcode`\\+=\"202B \\mathcode`\\==\"303D \\mathcode`\\(=\"4028 \\mathcode`\\)=\"5029 "
    "\\mathcode`\\,=\"613B \\mathcode`\\-=\"2200 "
    "\\hsize=180pt \\vsize=95pt \\baselineskip=11pt \\parindent=10pt \\tolerance=10000 "
    "\\pagewidth=260pt \\pageheight=180pt "
    "\\count0=1 \\dimen0=40pt \\skip0=4pt "
    "\\output={\\shipout\\vbox{\\unvbox255 \\ifvoid0\\else\\vskip 3pt\\hrule\\vskip 2pt\\unvbox0\\fi}\\advance\\count0 by 1 }"
    "\\def\\quad{\\hskip 10pt }"))

(defun synctex-box-item (a b)
  (case (mod a 7)
    (0 (format nil "\\hbox{box ~D \\kern ~Dpt text}" a (1+ (mod b 6))))
    (1 (format nil "\\hbox{\\hbox{}\\vbox{}\\hbox to ~Dpt{}\\vbox to ~Dpt{}}"
               (1+ (mod a 10)) (1+ (mod b 8))))
    (2 (format nil "\\hbox{\\raise ~Dpt\\hbox{up}\\lower ~Dpt\\vbox{\\hbox{dn}}}"
               (1+ (mod a 4)) (1+ (mod b 4))))
    (3 (format nil "\\hbox{r \\vrule width ~Dpt height ~Dpt depth ~Dpt \\kern ~Dpt~%\\kern ~Dpt}"
               (1+ (mod a 5)) (1+ (mod b 6)) (mod (+ a b) 3) (1+ (mod a 4)) (1+ (mod b 4))))
    (4 (format nil "\\hbox{ld \\leaders\\hrule height 1pt\\hskip ~Dpt \\cleaders\\hbox{x}\\hskip ~Dpt}"
               (+ 8 (mod a 15)) (+ 8 (mod b 15))))
    (5 (format nil "\\setbox2=\\hbox{cp ~D \\kern ~Dpt}\\hbox{\\copy2\\box2}" a (1+ (mod b 5))))
    (t (format nil "Paragraph line ~D~%continues on next line ~D with \\hskip ~Dpt plus 2pt glue.\\par"
               a b (1+ (mod b 8))))))

(defun synctex-math-item (a b)
  (case (mod a 5)
    (0 (format nil "\\hbox{math $a+b=c^~D_~D$ end}" (1+ (mod a 3)) (1+ (mod b 3))))
    (1 (format nil "\\hbox{\\mathsurround=~Dpt $x+y$}" (1+ (mod b 4))))
    (2 (format nil "\\hbox{\\mathsurroundskip=~Dpt plus 1pt $a-b$}" (1+ (mod b 4))))
    (3 (format nil "Before display $$a^~D + {b\\over c} = ~D$$ after display.\\par"
               (1+ (mod a 3)) (mod b 9)))
    (t (format nil "Display eq $$x+y=z\\eqno(~D)$$ done.\\par" (1+ (mod a 9))))))

(defun synctex-align-item (a b)
  (case (mod a 3)
    (0 (format nil "\\halign{#\\hfil&\\quad#\\hfil\\cr col~D&val~D\\cr\\noalign{\\vskip 1pt\\hrule\\vskip 1pt}next&\\hbox{cell}\\cr}"
               a b))
    (1 (format nil "\\tabskip=~Dpt \\halign{#\\hfil&#\\hfil\\cr one&\\cr\\omit span~D&two\\cr}"
               (1+ (mod b 4)) a))
    (t (format nil "\\hbox{\\valign{\\hbox{#}\\vfil\\cr v~D\\cr v~D\\cr}}" a b))))

(defun synctex-insert-item (a b)
  (format nil "Body ~D\\insert0{\\hbox{note ~D and ~D}\\vskip 1pt} after note.\\par"
          a (mod a 7) (mod b 7)))

(defun synctex-form-item (a b pdf-p)
  (if (not pdf-p)
      (synctex-box-item a b)
      (case (mod a 3)
        (0 (format nil "\\setbox4=\\hbox{form ~D \\kern ~Dpt \\vrule width 2pt}\\saveboxresource 4 \\hbox{\\useboxresource\\lastsavedboxresourceindex}"
                   a (1+ (mod b 4))))
        (1 (format nil "\\setbox4=\\hbox{imm ~D}\\immediate\\saveboxresource 4 \\hbox{\\useboxresource\\lastsavedboxresourceindex}"
                   a))
        (t (format nil "\\setbox4=\\hbox{in ~D}\\saveboxresource 4 \\edef\\fa{\\the\\lastsavedboxresourceindex}~%~
                        \\setbox5=\\hbox{out \\useboxresource\\fa}\\saveboxresource 5 \\hbox{\\useboxresource\\lastsavedboxresourceindex}"
                   a)))))

(defun synctex-input-item (a b)
  (declare (ignore b))
  (case (mod a 5)
    (0 "\\input inc_a")
    (1 "\\input inc_sub/inc_b")
    (2 "\\input inc_empty")
    (3 "\\scantokens{\\hbox{scanned \\kern 2pt}}")
    (t "\\directlua{tex.print('\\\\hbox{lua printed}')}")))

(defun synctex-lua-item (a b)
  (case (mod a 6)
    (0 (let ((m (mod b 5)))
         (format nil "\\directlua{tex.set_synctex_mode(~D) texio.write_nl('sm='..tex.get_synctex_mode())}~%~
                      \\hbox{mode ~D \\kern 2pt}\\directlua{tex.set_synctex_mode(0)}"
                 m m)))
    (1 (let ((tag (+ 2 (mod b 9)))
             (line (+ 50 (mod a 40))))
         (format nil "\\directlua{tex.set_synctex_mode(2) tex.set_synctex_tag(~D) tex.set_synctex_line(~D)}~%~
                      \\hbox{custom tag line}\\directlua{tex.set_synctex_tag(1) tex.set_synctex_line(0) tex.set_synctex_mode(0)}"
                 tag line)))
    (2 (let ((tag (+ 11 (mod b 7)))
             (line (+ 200 (mod a 50))))
         (format nil "\\directlua{tex.set_synctex_mode(2) tex.force_synctex_tag(~D) tex.force_synctex_line(~D)}~%~
                      \\hbox{forced \\kern 2pt}\\directlua{tex.force_synctex_tag(0) tex.force_synctex_line(0) tex.set_synctex_mode(0)}"
                 tag line)))
    (3 (format nil "\\directlua{tex.set_synctex_no_files(1)}\\input inc_a~%~
                    \\directlua{tex.set_synctex_no_files(0)}\\input inc_a"))
    (4 (let ((tag (+ 5 (mod a 10)))
             (line (+ 70 (mod b 30))))
         (format nil "\\directlua{local d=node.direct local r=node.new('rule') r.width=65536*4 r.height=65536*5 ~
                      d.set_synctex_fields(d.todirect(r), ~D, ~D) ~
                      local t,l=d.get_synctex_fields(d.todirect(r)) texio.write_nl('nf='..t..','..l) ~
                      local k1=node.new('kern',1) k1.kern=65536*2 d.set_synctex_fields(d.todirect(k1), ~D, ~D) ~
                      local k2=node.new('kern',1) k2.kern=65536*3 d.set_synctex_fields(d.todirect(k2), ~D, ~D) ~
                      r.next=k1 k1.next=k2 ~
                      local h=node.hpack(r) d.set_synctex_fields(d.todirect(h), ~D, ~D) tex.setbox(6, h)}\\box6"
                 tag line tag line tag (1+ line) tag line)))
    (t (format nil "{\\synctex=0 \\hbox{paused ~D}}\\hbox{resumed ~D}" a b))))

(defun synctex-item (atom pdf-p)
  (destructuring-bind (kind a b) atom
    (case (mod kind 7)
      (0 (synctex-box-item a b))
      (1 (synctex-math-item a b))
      (2 (synctex-align-item a b))
      (3 (synctex-insert-item a b))
      (4 (synctex-form-item a b pdf-p))
      (5 (synctex-input-item a b))
      (t (synctex-lua-item a b)))))

(defun render-synctex (value)
  (destructuring-bind (mode-idx pdf-bit mag-idx offset-idx atoms) value
    (let* ((pdf-p (not (zerop (mod pdf-bit 4))))
           (cli-entry (pick *synctex-cli-modes* mode-idx))
           (cli-args (first cli-entry))
           (tex-synctex (second cli-entry))
           (mag (if pdf-p 1000 (pick #(1000 1200 800) mag-idx)))
           (off (pick #(0 6 12) offset-idx))
           (header (append
                    (if pdf-p
                        '("\\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 ")
                        (list "\\outputmode=0 "
                              (format nil "\\mag=~D \\hoffset=~Dpt \\voffset=~Dpt " mag off off)))
                    (when tex-synctex
                      (list (format nil "\\synctex=~D " tex-synctex)))
                    *synctex-setup*))
           (body (append (loop for atom in atoms collect (synctex-item atom pdf-p))
                         '("\\hbox{final line}\\vfill\\eject"))))
      (list :source (program (append header body))
            :arguments cli-args))))

(defparameter *synctex-generator*
  (check-it:generator
   (check-it:tuple (integer 0 7)
                   (integer 0 3)
                   (integer 0 2)
                   (integer 0 2)
                   (list (check-it:tuple (integer 0 6) (integer 0 30) (integer 0 30))
                         :min-length 3 :max-length 8))))

(define-test synctex
  :parent parity
  (cond ((and *only-families*
              (not (member "SYNCTEX" *only-families* :test #'string=)))
         (skip "not among LISPTEX_ENGINE_FAMILIES"))
        ((engines-available-p)
         (let ((*inputs* *synctex-inputs*))
           (is = 0 (tally-diverged
                    (check-family 'synctex *synctex-generator* #'render-synctex)))))
        (t (skip "luatex or build/lisptex is not available"))))

(defun find-synctex-cli ()
  (or (harness::search-path-for "synctex")
      (let ((matches (directory "/nix/store/*-texlive-bin-*-synctex/bin/synctex")))
        (and matches (uiop:native-namestring (first matches))))))

(defun run-synctex-cli (bin run &rest args)
  (multiple-value-bind (out err code)
      (uiop:run-program (cons bin args)
                        :output :string :error-output :string
                        :ignore-error-status t :external-format :latin-1)
    (values code
            (harness::mask-literal-directory (concatenate 'string out err)
                                             (harness:run-directory run)))))

(define-test pinned-synctex-latex-and-cli
  (if (and (engines-available-p) (latex-format-ready-p "lualatex"))
      (let ((doc (format nil "\\documentclass{article}~%~
                               \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 ~%~
                               \\begin{document}~%~
                               \\section{Introduction}~%~
                               First paragraph with inline math $a^2 + b^2 = c^2$.\\footnote{A footnote.}~%~
                               ~%~
                               \\begin{tabular}{ll}~%~
                               Alpha & Beta \\\\~%~
                               Gamma & Delta~%~
                               \\end{tabular}~%~
                               ~%~
                               \\input{part.tex}~%~
                               \\newpage~%~
                               \\section{Second Page}~%~
                               Final line on page two.~%~
                               \\end{document}~%"))
             (part (format nil "Included paragraph from part file.~%~%Second included line.~%"))
             (fmt (harness:find-document-format "lualatex"))
             (synctex-bin (find-synctex-cli)))
        (dolist (flag '("--synctex=1" "--synctex=-1"))
          (harness:call-with-runs
           (lambda (runs)
             (let* ((ref (first runs))
                    (sub (second runs))
                    (cmp (harness::compare-runs ref sub :level 3 :accept :identical)))
               (unless (harness:clean-p cmp)
                 (harness:report-comparison cmp))
               (true (harness:clean-p cmp) "latex ~A" flag)
               (when synctex-bin
                 (let ((ref-pdf (uiop:native-namestring (harness:run-file-path ref "main.pdf")))
                       (sub-pdf (uiop:native-namestring (harness:run-file-path sub "main.pdf")))
                       (ref-tex (uiop:native-namestring (harness:run-file-path ref "main.tex")))
                       (sub-tex (uiop:native-namestring (harness:run-file-path sub "main.tex")))
                       (ref-part (uiop:native-namestring (harness:run-file-path ref "part.tex")))
                       (sub-part (uiop:native-namestring (harness:run-file-path sub "part.tex"))))
                   (dolist (line '(5 8 15))
                     (multiple-value-bind (rc rv)
                         (run-synctex-cli synctex-bin ref "view" "-i"
                                          (format nil "~D:1:~A" line ref-tex) "-o" ref-pdf)
                       (multiple-value-bind (sc sv)
                           (run-synctex-cli synctex-bin sub "view" "-i"
                                            (format nil "~D:1:~A" line sub-tex) "-o" sub-pdf)
                         (is = 0 rc "ref view exit line ~D" line)
                         (is = 0 sc "sub view exit line ~D" line)
                         (true (search "Page:" rv) "view found page line ~D" line)
                         (is equal rv sv "synctex view main.tex:~D (~A)" line flag))))
                   (multiple-value-bind (rc rv)
                       (run-synctex-cli synctex-bin ref "view" "-i"
                                        (format nil "1:1:~A" ref-part) "-o" ref-pdf)
                     (multiple-value-bind (sc sv)
                         (run-synctex-cli synctex-bin sub "view" "-i"
                                          (format nil "1:1:~A" sub-part) "-o" sub-pdf)
                       (is = 0 rc)
                       (is = 0 sc)
                       (true (search "Page:" rv))
                       (is equal rv sv "synctex view part.tex:1 (~A)" flag)))
                   (dolist (point '("1:150:150" "1:150:250" "2:150:150"))
                     (multiple-value-bind (rc re)
                         (run-synctex-cli synctex-bin ref "edit" "-o"
                                          (format nil "~A:~A" point ref-pdf))
                       (multiple-value-bind (sc se)
                           (run-synctex-cli synctex-bin sub "edit" "-o"
                                            (format nil "~A:~A" point sub-pdf))
                         (is = 0 rc "ref edit exit ~A" point)
                         (is = 0 sc "sub edit exit ~A" point)
                         (true (search "Input:" re) "edit found input ~A" point)
                         (is equal re se "synctex edit ~A (~A)" point flag))))))))
           (list (harness:reference-engine) (harness:subject-engine))
           doc :format fmt :inputs (list (cons "part.tex" part))
               :arguments (list flag) :passes 2 :cache nil)))
      (skip "luatex, build/lisptex, or lualatex.fmt is not available")))
