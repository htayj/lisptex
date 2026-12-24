(in-package :lisptex.engine.tests)

;;; The M7 families define fonts from metric files, from Lua tables and from other fonts, ask
;;; about them, set text in them and ship it, so the transcript shows the font table and the DVI
;;; file the characters, also those of virtual fonts. Fragments are in font-fragments.txt. The
;;; fonts of a program are \f0 to \f4, which most fragments redefine, and \g0 to \g9.

(loop for name being the hash-keys of (read-fragments "tests/engine/font-fragments.txt")
        using (hash-value lines)
      do (setf (gethash name *fragments*) lines))

(defparameter *font-setup*
  '("\\showboxdepth=100 \\showboxbreadth=100 \\tracingonline=1 "
    "\\def\\f#1{\\csname f#1\\endcsname}\\def\\g#1{\\csname g#1\\endcsname}"
    "\\def\\deffont#1{\\expandafter\\font\\csname #1\\endcsname}"
    "\\def\\defcopy#1{\\expandafter\\copyfont\\csname #1\\endcsname}"
    "\\def\\defls#1{\\expandafter\\letterspacefont\\csname #1\\endcsname}"
    "\\deffont{f0}=cmr10 \\deffont{f1}=cmr7 \\deffont{f2}=cmti10 \\deffont{f3}=cmr10 at 12pt "
    "\\deffont{f4}=cmbx10 scaled 900 "
    "\\deffont{g0}=cmr10 \\deffont{g1}=cmr7 \\deffont{g2}=cmti10 \\deffont{g3}=cmtt10 "
    "\\deffont{g4}=cmbx10 \\deffont{g5}=cmr10 at 14.4pt \\deffont{g6}=cmss10 "
    "\\deffont{g7}=ptmr7t \\deffont{g8}=aer10 \\deffont{g9}=cmsy10 "
    "\\font\\tenrm=cmr10 \\font\\tenit=cmti10 \\tenrm"
    "\\baselineskip=12pt \\hsize=200pt \\parindent=15pt \\tolerance=1000 \\vsize=300pt "
    "\\count10=1000 \\count11=1200 \\count12=800 \\count13=1500 \\count14=2000 "
    "\\count15=500 \\count16=1100 \\count17=1300 \\count18=900 \\count19=1000 "
    "\\def\\margins#1{\\setbox0\\vbox{\\unvcopy#1 \\unskip\\unpenalty\\setbox5\\lastbox"
    " \\ifhbox5 \\message{[\\leftmarginkern5,\\rightmarginkern5]}\\fi}}"
    "\\def\\setall#1#2#3{\\count255=33 \\setallx{#1}{#2}{#3}}"
    "\\def\\gobblethree#1#2#3{}"
    "\\def\\setallx#1#2#3{\\rpcode#1\\count255=#2 \\lpcode#1\\count255=#3 \\efcode#1\\count255=#2 "
    "\\advance\\count255 1 \\ifnum\\count255<123 \\expandafter\\setallx\\else"
    "\\expandafter\\gobblethree\\fi{#1}{#2}{#3}}"
    "\\directlua{function def(cs, t) local id = font.define(t) tex.definefont(cs, id) return id end"
    " function mini(name, size) local function ch(w, h, d) return"
    " { width = size*w, height = size*h, depth = size*d } end"
    " local t = { name = name, size = size, designsize = 655360, type = 'real',"
    " parameters = { slant = 0, space = size/3, space_stretch = size/6, space_shrink = size/9,"
    " x_height = size/2, quad = size, extra_space = size/9 },"
    " characters = { [97] = ch(0.5, 0.45, 0), [98] = ch(0.55, 0.7, 0), [99] = ch(0.45, 0.45, 0),"
    " [100] = ch(0.55, 0.7, 0), [101] = ch(0.45, 0.45, 0), [103] = ch(0.5, 0.45, 0.2),"
    " [45] = ch(0.33, 0.25, 0), [65] = ch(0.75, 0.68, 0), [86] = ch(0.75, 0.68, 0) } }"
    " t.characters[97].kerns = { [98] = -size/10, [97] = size/20 }"
    " t.characters[97].ligatures = { [99] = { char = 100, type = 0 } }"
    " t.characters[98].italic = size/20"
    " t.characters[65].kerns = { [86] = -size/8 } return t end"
    " function vmini(name, size, cmds) local t = font.read_tfm('cmr10', size) t.name = name"
    " t.type = 'virtual' t.fonts = { { name = 'cmr10', size = size }, { name = 'cmti10', size = size } }"
    " for c, ch in pairs(t.characters) do ch.commands = cmds(c) end return t end}"))

(defparameter *font-report*
  '("\\def\\sample{AVA fi ffl Wo. -- ``xy'' }"
    "\\setbox3\\vbox{\\hsize=150pt \\f0 \\sample \\f1 \\sample \\f2 \\sample \\f3 \\sample \\f4 \\sample\\par}"
    "\\showbox3"
    "\\message{[\\fontname\\f0][\\fontname\\f1][\\fontname\\f2][\\fontname\\f3][\\fontname\\f4][\\fontname\\font]}"
    "\\directlua{for i, f in font.each() do texio.write_nl(i .. ' ' .. tostring(f.name) .. ' '"
    " .. tostring(f.size) .. ' ' .. tostring(f.used)) end}"
    "\\shipout\\box3"))

(defun font-program (setup body)
  (program (append *reserve-node-memory* *font-setup* setup body *font-report*)))

(defun font-items (sections atoms)
  (loop for atom in atoms
        collect (fragment (pick sections (+ (first atom) (second atom))) atom)))

(defun render-font-queries (atoms)
  (font-program '() (font-items #("font-defs" "font-queries" "font-queries" "font-text") atoms)))

(defun render-lua-fonts (atoms)
  (font-program '() (font-items #("lua-font-defs" "lua-font-defs" "font-queries" "font-text"
                                  "lua-font-defs" "font-defs" "font-text")
                                atoms)))

(defun render-font-copies (atoms)
  (font-program '() (font-items #("copy-items" "copy-items" "font-text" "font-queries"
                                  "copy-items" "font-defs")
                                atoms)))

(defun render-virtual-fonts (atoms)
  (font-program '() (font-items #("virtual-items" "virtual-items" "font-text" "virtual-items"
                                  "copy-items")
                                atoms)))

(defparameter *expansion-setup*
  '("\\expandglyphsinfont\\f0 20 20 5 \\expandglyphsinfont\\f1 20 20 5 "
    "\\expandglyphsinfont\\f2 20 20 5 \\expandglyphsinfont\\f3 20 20 5 "
    "\\expandglyphsinfont\\f4 20 20 5 \\expandglyphsinfont\\tenrm 20 20 5 "
    "\\expandglyphsinfont\\tenit 20 20 5 \\hsize=150pt \\setall{\\f0}{500}{100}"))

(defun render-font-expansion (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (font-program (append *expansion-setup* (fragments "expansion-params" params))
                  (font-items #("expansion-text" "expansion-text" "expansion-params"
                                "expansion-text" "copy-items")
                              body))))

(defun render-font-errors (atoms)
  (font-program '() (font-items #("font-errors" "font-errors" "font-queries" "font-text"
                                  "font-errors" "lua-font-defs")
                                atoms)))

(def-generator font-atoms ()
  (generator (tuple (builder-atoms) (builder-atoms))))

(defmacro define-font-family (name render)
  `(define-family-test ,name (generator (font-atoms))
     (lambda (parts) (,render (apply #'append parts)))))

(define-font-family font-queries render-font-queries)
(define-font-family lua-fonts render-lua-fonts)
(define-font-family font-copies render-font-copies)
(define-font-family virtual-fonts render-virtual-fonts)
(define-font-family font-expansion render-font-expansion)
(define-font-family font-errors render-font-errors)
