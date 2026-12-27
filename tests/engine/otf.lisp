(in-package :lisptex.engine.tests)

;;; The M8 families: plain TeX documents that read luaotfload.sty and set text in OpenType and
;;; TrueType fonts. A program is what luatex.ini reads, luaotfload, five fonts \f0 to \f4 made
;;; from atoms, fragments of otf-fragments.txt and a report. Both engines run at level 2, in DVI
;;; mode, and the DVI files are compared octet by octet. The programs run from a format that each
;;; engine dumps itself from the lines of luatex.ini; OTF-COLD reads those lines under --ini.
;;;
;;; Fonts and caches. Every run has its own cache, the directory "cache" under the run directory
;;; (TEXMFCACHE and TEXMFVAR), so the engines never write to the same file and what a run
;;; writes there is compared like its other files. The reference makes the name database and
;;; the cache of a font when a program first names it (WARM); each run starts with a copy of the database
;;; and of the caches of the fonts its program names. The database holds the fonts of TeX Live
;;; and of LISPTEX_TEST_FONTS (OSFONTDIR), and not those of the host: the programs replace
;;; luaotfload's reader of fonts.conf, and luaotfload.conf turns the rescan for unknown names off.
;;; The family OTF-COLD starts without any of this, so there both engines write the database
;;; and the caches themselves.

(defparameter *otf-fragments*
  (read-fragments "tests/engine/builder-fragments.txt" "tests/engine/otf-fragments.txt"))

(defun otf-section (name)
  (or (gethash name *otf-fragments*) (error "no fragments ~A" name)))

(defvar *otf-pdf* nil
  "True while programs write PDF: main.pdf is then compared octet by octet.")

(defun without-bitmap-harf (line)
  "The bitmap colour font is in harf mode only with PDF output; see OTF-DEFINITION."
  (let* ((harf "notocoloremoji-subset.ttf:mode=harf")
         (at (and (not *otf-pdf*) (search harf line))))
    (if at
        (concatenate 'string (subseq line 0 at) "notocoloremoji-subset.ttf:mode=node"
                     (subseq line (+ at (length harf))))
        line)))

(defun otf-fragment (name atom &optional (rotate 0))
  (destructuring-bind (i a b) atom
    (let ((numbers (list i a b)))
      (without-bitmap-harf
       (fill-fragment (pick (otf-section name) (nth (mod rotate 3) numbers))
                      (nth (mod (+ rotate 1) 3) numbers)
                      (nth (mod (+ rotate 2) 3) numbers))))))

(defparameter *otf-format-source*
  '("\\input luatexconfig.tex"
    "\\input luatexiniconfig.tex"
    "\\input load-unicode-data.tex"
    "\\input etex.src")
  "What luatex.ini reads before \\dump.")

(defparameter *otf-preamble*
  '("\\outputmode=0"
    "\\input luaotfload.sty"
    "\\directlua{luaotfload.parsers.read_fonts_conf = function() return {} end}"
    "\\newbox\\otfbox \\newcount\\otflevel"
    "\\directlua{luatexbase.create_callback('pre_shipout_filter', 'list')}"
    "\\let\\otfshipout\\shipout"
    "\\protected\\def\\shipout{\\otflevel=\\currentgrouplevel \\afterassignment\\otftest\\setbox\\otfbox}"
    "\\def\\otftest{\\ifnum\\otflevel<\\currentgrouplevel \\expandafter\\aftergroup\\fi\\otfship}"
    "\\def\\otfship{\\directlua{local head = tex.getbox(\\the\\otfbox)"
    " local result = luatexbase.call_callback('pre_shipout_filter', head)"
    " if not (result == head) then tex.setbox(\\the\\otfbox, result or nil) end}\\otfshipout\\box\\otfbox}")
  "DVI output and luaotfload. In DVI mode luaotfload wants the callback pre_shipout_filter, which
only LaTeX has; the last lines give \\shipout what LaTeX's does.")

(defparameter *otf-pdf-preamble*
  '("\\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 "
    "\\pagewidth=300pt \\pageheight=400pt "
    "\\directlua{local made = 0 os.tmpdir = function() made = made + 1"
    " local name = 'luatex.tmp' .. made lfs.mkdir(name) return name end}"
    "\\input luaotfload.sty"
    "\\directlua{luaotfload.parsers.read_fonts_conf = function() return {} end}")
  "PDF output, streams not compressed, and luaotfload. os.tmpdir gives directories with random
names, which harf mode uses for the images of a bitmap font and which the log shows; here their
names are counted.")

(defvar *otf-ini* nil
  "True while programs read what luatex.ini reads themselves, under --ini. Otherwise they run from
the format OTFPLAIN, which each engine dumped from those lines itself.")

(defparameter *otf-fonts*
  '(("lmroman10-regular.otf" "Latin Modern Roman")
    ("lmroman10-bold.otf" "Latin Modern Roman/B")
    ("lmroman10-italic.otf" "Latin Modern Roman/I")
    ("lmroman10-bolditalic.otf" "Latin Modern Roman/BI")
    ("lmroman12-regular.otf" "Latin Modern Roman/S=12")
    ("lmroman7-regular.otf" "Latin Modern Roman/S=7")
    ("lmromancaps10-regular.otf" "Latin Modern Roman Caps")
    ("lmromanslant10-regular.otf" "Latin Modern Roman Slanted")
    ("lmsans10-regular.otf" "Latin Modern Sans")
    ("lmsans10-bold.otf" "Latin Modern Sans/B")
    ("lmmono10-regular.otf" "Latin Modern Mono")
    ("lmmonoprop10-regular.otf" "Latin Modern Mono Prop")
    ("texgyretermes-regular.otf" "TeX Gyre Termes")
    ("texgyretermes-bold.otf" "TeX Gyre Termes/B")
    ("texgyretermes-italic.otf" "TeX Gyre Termes/I")
    ("texgyretermes-bolditalic.otf" "TeX Gyre Termes/BI")
    ("texgyrepagella-regular.otf" "TeX Gyre Pagella")
    ("texgyrepagella-italic.otf" "TeX Gyre Pagella/I")
    ("texgyreheros-regular.otf" "TeX Gyre Heros")
    ("texgyreheroscn-bold.otf" "TeX Gyre Heros Cn/B")
    ("texgyrebonum-regular.otf" "TeX Gyre Bonum")
    ("texgyreschola-regular.otf" "TeX Gyre Schola")
    ("texgyreadventor-regular.otf" "TeX Gyre Adventor")
    ("texgyrecursor-regular.otf" "TeX Gyre Cursor")
    ("texgyrechorus-mediumitalic.otf" "TeX Gyre Chorus")
    ("Philokalia-Regular.otf" "Philokalia")
    ("mpchessfont.ttf" nil)
    ("amiri-regular.ttf" "Amiri")
    ("notonastaliq.ttf" "Noto Nastaliq Urdu")
    ("Rajdhani-Regular.ttf" "Rajdhani")
    ("notocoloremoji-subset.ttf" nil)
    ("TwitterColorEmoji-SVGinOT.ttf" nil)
    ("amiriquran-colored.ttf" nil)
    ("latinmodern-math.otf" "Latin Modern Math")
    ("texgyretermes-math.otf" "TeX Gyre Termes Math")
    ("texgyrepagella-math.otf" "TeX Gyre Pagella Math")
    ("texgyrebonum-math.otf" "TeX Gyre Bonum Math")
    ("texgyreschola-math.otf" "TeX Gyre Schola Math")
    ("texgyredejavu-math.otf" "TeX Gyre DejaVu Math"))
  "File and, where the name database has one, a request by name for the same font.")

(defparameter *latin-fonts* (subseq *otf-fonts* 0 26))
(defparameter *script-fonts*
  (append (subseq *otf-fonts* 27 30) (subseq *otf-fonts* 27 30)
          (list (nth 0 *otf-fonts*) (nth 12 *otf-fonts*) (nth 25 *otf-fonts*))))
(defparameter *odd-fonts* (append (subseq *otf-fonts* 26 33) (subseq *otf-fonts* 0 4)))
(defparameter *math-fonts* (subseq *otf-fonts* 33))

(defparameter *otf-features*
  ;; No +aalt: with it, base mode does not finish for the TeX Gyre fonts in LuaTeX either.
  #("+liga" "-liga" "+kern" "-kern" "+smcp" "+onum" "+lnum" "+pnum" "+tnum" "+ss01" "+ss02"
    "+zero" "+c2sc" "+tlig" "-tlig" "+dlig" "+hlig" "+frac" "+sups" "+case" "+cpsp" "+trep"
    "+itlc" "-itlc" "+anum" "+calt" "-calt" "+clig" "-clig" "+salt" "+swsh" "+ss03" "+cv01"
    "+sinf" "+subs" "+numr" "+dnom" "+ordn" "+titl" "+locl" "-locl" "+mark" "-mark"
    "+mkmk" "-mkmk" "+ccmp" "-ccmp" "+rlig" "-rlig" "+init" "+medi" "+fina" "+isol" "-curs"
    "script=latn" "script=grek" "script=cyrl" "script=arab" "script=deva" "script=dev2"
    "script=dflt" "script=auto" "language=dflt" "language=TRK" "language=ROM" "language=DEU"
    "language=NLD" "language=URD" "language=HIN" "language=PLK" "onum=true" "liga=false"
    "kern=yes" "smcp=no" "ss01=2" "salt=3" "tlig=true" "protrusion=default"
    "expansion=default" "itlc=yes" "liga" "+pnum;+onum" "+smcp;+c2sc" "-liga;-kern"
    "script=latn;language=TRK" "script=latn;language=ROM;+locl" "+liga;+liga" "+liga;-liga"))

(defun otf-size (a b)
  (case (mod (+ a b) 9)
    ((0 1) "")
    (2 (format nil " at ~Dpt" (+ 5 (mod a 12))))
    (3 (format nil " at ~D.~Dpt" (+ 6 (mod b 9)) (mod a 10)))
    (4 (format nil " scaled ~D" (+ 600 (* 50 (mod a 20)))))
    (5 " at 10pt")
    (6 (format nil " at ~Dsp" (+ 400000 (* 1009 a))))
    (7 (format nil " at ~Dbp" (+ 6 (mod b 8))))
    (t (format nil " scaled\\magstep~D" (mod a 4)))))

(defun otf-request (entry form)
  "How the font ENTRY is asked for: by file or, if it has one, by name."
  (destructuring-bind (file name) entry
    (if name
        (case (mod form 8)
          (0 (format nil "file:~A" file))
          (1 (format nil "[~A]" file))
          (2 (format nil "name:~A" name))
          (3 name)
          (4 (format nil "file:~A" (subseq file 0 (position #\. file :from-end t))))
          (5 (format nil "[~A]" (subseq file 0 (position #\. file :from-end t))))
          (6 name)
          (t (format nil "kpse:~A" file)))
        (if (evenp form) (format nil "file:~A" file) (format nil "[~A]" file)))))

(defun cyclic-in-base-mode-p (feature chosen)
  "Old-style with lining figures, or proportional with tabular ones: base mode turns the two
substitutions into ligatures that undo each other, and LuaTeX never leaves the loop."
  (flet ((chosen-p (name) (some (lambda (other) (search name other)) chosen)))
    (or (and (search "lnum" feature) (chosen-p "onum"))
        (and (search "onum" feature) (chosen-p "lnum"))
        (and (search "tnum" feature) (chosen-p "pnum"))
        (and (search "pnum" feature) (chosen-p "tnum")))))

(defun otf-feature-list (modes atom &optional extra)
  (destructuring-bind (i a b) atom
    (let ((count (mod (+ i b) 5))
          (mode (pick modes (+ i a)))
          (chosen '()))
      (dotimes (k count)
        (let ((feature (pick *otf-features* (+ (* 31 k a) (* 7 b) k i))))
          (unless (and (equal mode "base") (cyclic-in-base-mode-p feature chosen))
            (push feature chosen))))
      (append (and mode (list (format nil "mode=~A" mode)))
              extra
              (reverse chosen)))))

(defun otf-definition (index fonts modes atom &optional extra)
  "\\font for \\f INDEX: a font of FONTS in one of MODES with some features and a size."
  (destructuring-bind (i a b) atom
    (let* ((request (otf-request (pick fonts i) (+ a (floor i 7))))
           (features (otf-feature-list modes atom extra))
           ;; A bitmap colour font in harf mode makes images with the img library. In DVI mode
           ;; that is not allowed, and luahbtex ends some of those runs with a signal.
           (features (if (and (not *otf-pdf*)
                              (search "notocoloremoji" request :test #'char-equal))
                         (substitute "mode=node" "mode=harf" features :test #'string=)
                         features))
           (spec (format nil "~A~@[:~{~A~^;~}~]" request features)))
      (format nil "\\deffont{f~D}=~A~A " index
              (if (zerop (mod b 4)) (format nil "{~A}" spec) (format nil "\"~A\"" spec))
              (otf-size a b)))))

(defparameter *otf-setup*
  '("\\tracingonline=1 \\showboxbreadth=10000 \\showboxdepth=100 "
    "\\hsize=220pt \\vsize=300pt \\parindent=12pt \\tolerance=2000 \\baselineskip=13pt "
    "\\def\\f#1{\\csname f#1\\endcsname}"
    "\\def\\deffont#1{\\expandafter\\font\\csname #1\\endcsname}"
    "\\directlua{"
    " function sorted(t) local k = {} for n in pairs(t) do"
    " if type(n) == 'string' or type(n) == 'number' then k[\\string#k+1] = n end end"
    " table.sort(k, function(a, b) local ta, tb = type(a), type(b)"
    " if ta == tb then return a < b end return ta < tb end) return k end"
    " function show(v) local t = type(v) if t == 'number' then"
    " if math.type(v) == 'integer' then return tostring(v) end return string.format('\\csstring\\%.6g', v)"
    " elseif t == 'string' or t == 'boolean' or t == 'nil' then return tostring(v) end return t end"
    " function showtable(label, t, depth) depth = depth or 1"
    " if type(t) \\string~= 'table' then texio.write_nl(label..'='..show(t)) return end"
    " local parts = {} for _, k in ipairs(sorted(t)) do local v = t[k]"
    " if type(v) == 'table' and depth > 1 then showtable(label..'.'..tostring(k), v, depth - 1)"
    " else parts[\\string#parts+1] = tostring(k)..'='..show(v) end end"
    " texio.write_nl(label..': '..table.concat(parts, ' ')) end"
    " function fontinfo(id) local t = font.getfont(id)"
    " if not t then texio.write_nl('font '..tostring(id)..' is not a Lua font') return end"
    " texio.write_nl('font '..show(t.name)..' / '..show(t.fullname)..' / '..show(t.psname)"
    "..' / '..show(t.fontname)..' size '..show(t.size)..' design '..show(t.designsize)"
    "..' format '..show(t.format)..' type '..show(t.type)..' embedding '..show(t.embedding)"
    "..' bytes '..show(t.encodingbytes)..' units '..show(t.units_per_em))"
    " showtable(' parameters', t.parameters)"
    " showtable(' properties', t.properties)"
    " showtable(' features', t.specification and t.specification.features"
    " and t.specification.features.normal)"
    " local n, w, h, d, k, l = 0, 0, 0, 0, 0, 0"
    " for _, c in ipairs(sorted(t.characters or {})) do local ch = t.characters[c]"
    " n = n + 1 w = w + (ch.width or 0) h = h + (ch.height or 0) d = d + (ch.depth or 0)"
    " if ch.kerns then for _ in pairs(ch.kerns) do k = k + 1 end end"
    " if ch.ligatures then for _ in pairs(ch.ligatures) do l = l + 1 end end end"
    " texio.write_nl(' characters '..n..' widths '..show(w)..' heights '..show(h)"
    "..' depths '..show(d)..' kerns '..k..' ligatures '..l) end"
    " function glyphs(box) local parts = {}"
    " local function walk(h) for n in node.traverse(h) do"
    " if n.id == node.id('glyph') then parts[\\string#parts+1] = string.format("
    "'\\csstring\\%d:\\csstring\\%d:\\csstring\\%d:\\csstring\\%d:\\csstring\\%d', n.font, n.char, n.width, n.xoffset, n.yoffset)"
    " elseif n.id == node.id('hlist') or n.id == node.id('vlist') then walk(n.head)"
    " elseif n.id == node.id('disc') then walk(n.replace) end end end"
    " walk(tex.box[box] and tex.box[box].head) texio.write_nl('glyphs '..table.concat(parts, ' ')) end}"))

(defparameter *otf-report*
  '("\\def\\sample{AVA To fi ffl Wo. -- ``xy'' 1234 Office}"
    "\\setbox3\\vbox{\\hsize=180pt \\f0 \\sample\\ \\f1 \\sample\\ \\f2 \\sample\\ \\f3 \\sample\\ \\f4 \\sample\\par}"
    "\\showbox3"
    "\\message{[\\fontname\\f0][\\fontname\\f1][\\fontname\\f2][\\fontname\\f3][\\fontname\\f4][\\fontname\\font]}"
    "\\directlua{for i = 0, 4 do fontinfo(font.id('f'..i)) end}"
    "\\directlua{for i, f in font.each() do texio.write_nl(i .. ' ' .. tostring(f.name) .. ' '"
    " .. tostring(f.size) .. ' ' .. tostring(f.used)) end}"
    "\\shipout\\box3"))

(defun otf-source (engine lines)
  (format nil "%% engine: ~A~:[~; ini~]~%~{~A~%~}"
          engine *otf-ini*
          (append (and *otf-ini* *otf-format-source*)
                  (if *otf-pdf* *otf-pdf-preamble* *otf-preamble*)
                  *reserve-node-memory*
                  *otf-setup* lines '("\\bye"))))

(defun otf-engine (modes atoms)
  "harf needs LuaHBTeX; the other modes run in either engine."
  (cond ((member "harf" modes :test #'equal) "luahbtex")
        ((oddp (reduce #'+ (first atoms))) "luahbtex")
        (t "luatex")))

(defun otf-program (fonts modes sections atoms &key (setup '()) extra (engine (otf-engine modes atoms)))
  "The first five atoms define \\f0 to \\f4, the others pick fragments of SECTIONS."
  (let* ((padded (append atoms (loop repeat 5 collect (first atoms))))
         (definitions (loop for index below 5
                            for atom in padded
                            collect (otf-definition index fonts modes atom
                                                    (and extra (funcall extra atom)))))
         (body (nthcdr (min 5 (1- (length atoms))) atoms)))
    (otf-source engine
                (append definitions (list "\\f0 ") setup
                        (loop for atom in body
                              collect (otf-fragment (pick sections (third atom)) atom))
                        (list "\\par")
                        *otf-report*))))

;;; Running a program.

(defun source-header (source)
  (uiop:split-string (subseq source (length "%% engine: ") (position #\Newline source))
                     :separator " "))

(defun source-engine (source)
  (first (source-header source)))

(defun format-name (engine)
  "A format file belongs to the engine that dumped it, so LuaTeX and LuaHBTeX have one each."
  (format nil "otfplain-~A" engine))

(defun source-format (source)
  "How the program SOURCE is to be run: :INI, or the name of the format."
  (if (member "ini" (source-header source) :test #'string=)
      :ini
      (format-name (source-engine source))))

(defvar *otf-formats-ready* '())

(defun dump-otf-format (engine)
  "Both engines, running as ENGINE, dump the lines of luatex.ini; as DUMP-FORMAT of plain.lisp."
  (let ((harness:*read-limit* (* 64 1024 1024))
        (name (format-name engine))
        (source (format nil "~{~A~%~}\\dump~%" *otf-format-source*)))
    (multiple-value-bind (reference subject) (otf-engines engine)
      (loop for (runner . place) in (list (cons reference :reference) (cons subject :subject))
            for run = (harness:run-engine runner source
                                          :arguments (list (format nil "--jobname=~A" name))
                                          :timeout 120)
            for format = (cdr (assoc (format nil "~A.fmt" name) (harness:run-files run)
                                     :test #'string=))
            always (and format
                        (with-open-file (out (merge-pathnames (format nil "~A.fmt" name)
                                                              (format-directory place))
                                             :direction :output :if-exists :supersede
                                             :external-format :latin-1)
                          (write-string format out)
                          t))))))

(defun otf-format-ready-p (&optional (engines '("luatex" "luahbtex")))
  (loop for engine in engines
        always (or (member engine *otf-formats-ready* :test #'string=)
                   (and (dump-otf-format engine)
                        (push engine *otf-formats-ready*)))))

(defun otf-engines (name)
  (let ((subject (harness:subject-engine)))
    (values (harness:reference-engine name)
            (harness:make-engine :name "lisptex"
                                 :command (append (harness:engine-command subject)
                                                  (list (format nil "--engine=~A" name)))
                                 :dialect :lisptex))))

(defun otf-environment ()
  (list "TEXMFCACHE=cache" "TEXMFVAR=cache"
        (format nil "OSFONTDIR=~A" (or (uiop:getenvp "LISPTEX_TEST_FONTS") ""))))

(defparameter *otf-configuration* (format nil "[db]~%update-live = false~%"))

(defvar *warm-directory* nil "Where the session keeps the caches the reference wrote.")
(defvar *warm-files* (make-hash-table :test #'equal)
  "For :NAMES and for every font file warmed so far, its cache files as (NAME . PATHNAME).")

(defun warm-directory ()
  (or *warm-directory*
      (setf *warm-directory*
            (uiop:ensure-directory-pathname
             (sb-posix:mkdtemp (uiop:native-namestring
                                (merge-pathnames "lisptex-otf-warm-XXXXXX"
                                                 (uiop:temporary-directory))))))))

(defun cache-files-under (directory)
  "The files below DIRECTORY/cache/ as names relative to DIRECTORY."
  (let ((root (uiop:native-namestring directory)))
    (loop for path in (directory (merge-pathnames "cache/**/*.*" directory))
          unless (uiop:directory-pathname-p path)
            collect (subseq (uiop:native-namestring path) (length root)))))

(defun warm (key line)
  "Let the reference run LINE after the preamble, with the caches made so far, and keep the cache
files it adds under KEY. One run per font keeps the reference and this process small."
  (if (nth-value 1 (gethash key *warm-files*))
      (gethash key *warm-files*)
      (let ((harness:*read-limit* 65536)
            (before (loop for files being the hash-values of *warm-files* append files)))
        (harness:call-with-runs
         (lambda (runs)
           (let ((directory (uiop:ensure-directory-pathname
                             (uiop:parse-native-namestring
                              (harness:run-directory (first runs))))))
             (setf (gethash key *warm-files*)
                   (loop for name in (cache-files-under directory)
                         unless (or (search "lookup-cache" name)
                                    (assoc name before :test #'string=))
                           collect (let ((target (merge-pathnames (uiop:parse-unix-namestring name)
                                                                  (warm-directory))))
                                     (uiop:copy-file (merge-pathnames
                                                      (uiop:parse-unix-namestring name) directory)
                                                     (ensure-directories-exist target))
                                     (cons name target))))))
         (list (harness:reference-engine)) (otf-source "luatex" (list line))
         :level 1 :format (format-name "luatex")
         :environment (otf-environment) :timeout 300 :inputs before)
        (gethash key *warm-files*))))

(defun names-database ()
  (or (warm :names "\\font\\x={name:Latin Modern Roman} ")
      (error "the reference wrote no name database")))

(defun font-mentioned-p (entry source)
  (destructuring-bind (file name) entry
    (or (search (pathname-name file) source)
        (and name (search (subseq name 0 (or (position #\/ name) (length name))) source)))))

(defun otf-inputs (source cold)
  (cons (cons "luaotfload.conf" (if cold "" *otf-configuration*))
        (unless cold
          (append (names-database)
                  (loop for entry in *otf-fonts*
                        when (font-mentioned-p entry source)
                          append (warm (first entry)
                                       (format nil "\\font\\x={file:~A:mode=node} "
                                               (first entry))))))))

(defun otf-verdict (source &key cold)
  ;; The files of two runs with fonts embedded are large; without this the heap of a 300-program
  ;; run with PDF output was exhausted.
  (when *otf-pdf* (sb-ext:gc :full t))
  (multiple-value-bind (reference subject) (otf-engines (source-engine source))
    (let* ((comparison (harness:compare source :level 2 :timeout *program-timeout*
                                               :format (source-format source)
                                               :reference reference :subject subject
                                               :environment (otf-environment)
                                               :inputs (otf-inputs source cold)))
           (reference (harness:comparison-reference comparison))
           (subject (harness:comparison-subject comparison)))
      (values (cond ((eq :timeout (harness:run-status reference)) :timed-out)
                    ((and (eq :signaled (harness:run-status reference))
                          (or (eq :signaled (harness:run-status subject))
                              (and (eq :exited (harness:run-status subject))
                                   (not (eql 0 (harness:run-code subject))))))
                     :crashed)
                    ((and (harness:clean-p comparison) (same-opaque-files-p comparison)) :agreed)
                    (t :diverged))
              comparison))))

(defun otf-cold-verdict (source)
  (otf-verdict source :cold t))

(def-generator otf-atoms ()
  (generator (tuple (builder-atoms) (builder-atoms) (builder-atoms))))

(defparameter *otf-trace*
  (let ((directory (uiop:getenvp "LISPTEX_OTF_TRACE")))
    (and directory (uiop:ensure-directory-pathname directory)))
  "A directory that gets every program before it runs and a line per verdict, to see after a
killed run where it was.")

(defvar *otf-trace-count* 0)

(defun traced (family verdict)
  (if *otf-trace*
      (lambda (source)
        (let ((count (incf *otf-trace-count*))
              (start (get-internal-real-time)))
          (with-open-file (out (merge-pathnames (format nil "~(~A~)-last.tex" family) *otf-trace*)
                               :direction :output :if-exists :supersede)
            (write-string source out))
          (multiple-value-bind (outcome comparison) (funcall verdict source)
            (with-open-file (out (merge-pathnames (format nil "~(~A~).txt" family) *otf-trace*)
                                 :direction :output :if-exists :append :if-does-not-exist :create)
              (format out "~D ~(~A~) ~,1F s~%" count outcome
                      (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
            (values outcome comparison))))
      verdict))

(defun otf-shard ()
  "LISPTEX_OTF_SHARD, a number added to the seed: a long family runs as several shorter runs with
different programs."
  (let ((text (uiop:getenvp "LISPTEX_OTF_SHARD")))
    (if text (parse-integer text) 0)))

(defmacro define-otf-family (name render &optional (verdict '#'otf-verdict))
  `(define-test ,name
     :parent parity
     (cond ((and *only-families*
                 (not (member ,(string name) *only-families* :test #'string=)))
            (skip "not among LISPTEX_ENGINE_FAMILIES"))
           ((and (engines-available-p) (otf-format-ready-p))
            (let ((*seed* (+ *seed* (otf-shard))))
              (is = 0 (tally-diverged
                       (check-generated ',name (generator (otf-atoms))
                                        (lambda (parts) (,render (apply #'append parts)))
                                        (traced ',name ,verdict))))))
           (t (skip "luatex or build/lisptex is not available, or no format was dumped")))))

(defparameter *text-sections*
  #("otf-text" "otf-text" "otf-queries" "otf-text" "otf-lua" "otf-text" "otf-queries"))

(defun render-otf-base (atoms)
  (otf-program *latin-fonts* '("base") *text-sections* atoms))

(defun render-otf-node (atoms)
  (otf-program *latin-fonts* '("node" "node" "node" nil) *text-sections* atoms))

(defun render-otf-harf (atoms)
  (otf-program *latin-fonts* '("harf") *text-sections* atoms))

(defun render-otf-mixed (atoms)
  (otf-program *latin-fonts* '("node" "base" "harf" nil "node" "base") *text-sections* atoms
               :engine "luahbtex"))

(defun render-otf-scripts (atoms)
  (otf-program *script-fonts* '("node" "harf" "node" "harf" "base")
               #("otf-scripts" "otf-scripts" "otf-queries" "otf-scripts" "otf-lua" "otf-text")
               atoms :engine "luahbtex"))

(defun render-otf-fallback (atoms)
  (otf-program *odd-fonts* '("node" "harf" "node" "base")
               #("otf-fallback" "otf-fallback" "otf-queries" "otf-text" "otf-fallback" "otf-scripts")
               atoms :engine "luahbtex"
               :setup (coerce (otf-section "otf-fallback-setup") (quote list))))

(defun spacing-feature (atom)
  (destructuring-bind (i a b) atom
    (list (pick #("letterspace=@s" "letterspace=-@t" "letterspace=1@s.@t" "kernfactor=0.@s"
                  "color=@x" "color=0000FF" "color=@x80" "expansion=default" "protrusion=default"
                  "expansion=quality;protrusion=quality" "protrusion=punctuation"
                  "extend=1.@s" "slant=0.@t" "embolden=@t" "squeeze=0.9" "upper" "lower"
                  "letterspace=@s;-liga" "letterspace=@s;liga=true" "tlig;trep"
                  "expansion=default;protrusion=default;letterspace=@t")
                (+ i b))
          a b)))

(defun fill-feature (template a b)
  (let ((text (fill-fragment template a b))
        (colour (format nil "~6,'0X" (mod (* 65537 (+ a (* 1000 b))) #x1000000))))
    (let ((at (search "@x" text)))
      (if at
          (concatenate 'string (subseq text 0 at) colour (subseq text (+ at 2)))
          text))))

(defun render-otf-spacing (atoms)
  (otf-program *latin-fonts* '("node" "base" "node" "harf" nil)
               #("otf-spacing" "otf-text" "otf-spacing" "otf-queries" "otf-text")
               atoms :engine "luahbtex"
               :setup (list "\\adjustspacing=2 \\protrudechars=2 ")
               :extra (lambda (atom) (list (apply #'fill-feature (spacing-feature atom))))))

(defun render-otf-errors (atoms)
  (otf-program *latin-fonts* '("node" "base" "harf" nil)
               #("otf-errors" "otf-errors" "otf-text" "otf-errors" "otf-queries" "otf-lua")
               atoms :engine "luahbtex"))

(defun render-otf-cold (atoms)
  "Two of the same few fonts, so that a cold run stays short."
  (let ((*otf-ini* t))
    (otf-program (subseq *otf-fonts* 0 3) '("node" "base") #("otf-text" "otf-queries")
                 (subseq atoms 0 (min 7 (length atoms))) :engine "luatex")))

(define-otf-family otf-base render-otf-base)
(define-otf-family otf-node render-otf-node)
(define-otf-family otf-harf render-otf-harf)
(define-otf-family otf-mixed render-otf-mixed)
(define-otf-family otf-scripts render-otf-scripts)
(define-otf-family otf-fallback render-otf-fallback)
(define-otf-family otf-spacing render-otf-spacing)
(define-otf-family otf-errors render-otf-errors)
(define-otf-family otf-cold render-otf-cold #'otf-cold-verdict)

;;; The same programs with PDF output: font embedding and subsetting, CID fonts, ToUnicode, the
;;; colour stacks and page resources luaotfload writes. The bitmap colour font is in harf mode
;;; here too.

(defmacro define-otf-pdf-family (name render)
  (let ((pdf-render (intern (format nil "RENDER-~A" name))))
    `(progn
       (defun ,pdf-render (atoms)
         (let ((*otf-pdf* t)) (,render atoms)))
       (define-otf-family ,name ,pdf-render))))

(define-otf-pdf-family otf-pdf-base render-otf-base)
(define-otf-pdf-family otf-pdf-node render-otf-node)
(define-otf-pdf-family otf-pdf-harf render-otf-harf)
(define-otf-pdf-family otf-pdf-mixed render-otf-mixed)
(define-otf-pdf-family otf-pdf-scripts render-otf-scripts)
(define-otf-pdf-family otf-pdf-fallback render-otf-fallback)
(define-otf-pdf-family otf-pdf-spacing render-otf-spacing)

;;; OpenType math. The fonts of families 0 to 3 are one OpenType math font in three sizes, read
;;; by luaotfload, with Unicode math codes set by hand as unicode-math would. The formulas are
;;; those of math.lisp, grown from the numbers of the atoms, with the delimiters, accents and
;;; radicals of Unicode in place of the Computer Modern ones.

(defparameter *otf-math-delimiters*
  #("(" ")" "[" "]" "|" "." "/" "<" ">" "\\Udelimiter 4 0 \"7B " "\\Udelimiter 5 0 \"7D "
    "\\Udelimiter 4 0 \"230A " "\\Udelimiter 0 0 \"2016 " "\\Udelimiter 0 0 \"2191 "
    "\\Udelimiter 4 0 \"27E6 " "\\Udelimiter 5 0 \"230B " "\\Udelimiter 0 0 \"21D5 "))

(defparameter *otf-math-accents*
  #("\\Umathaccent 0 0 \"302 " "\\Umathaccent 0 0 \"303 " "\\Umathaccent 0 0 \"20D7 "
    "\\Umathaccent fixed 0 0 \"302 " "\\Umathaccent bottom 0 0 \"332 "
    "\\Umathaccent both 0 0 \"302 0 0 \"330 " "\\Umathaccent overlay 0 0 \"338 "
    "\\Umathaccent 0 0 \"305 " "\\Umathaccent 0 0 \"23DE " "\\Umathaccent bottom 0 0 \"23DF "
    "\\Umathaccent 0 0 \"302 fraction 500 " "\\Umathaccent top fixed 0 0 \"30C "
    "\\Umathaccent 0 0 \"307 " "\\Umathaccent both fixed 0 0 \"303 fixed 0 0 \"331 "))

(defparameter *otf-math-radicals*
  #("\\Uradical 0 \"221A " "\\Uradical width 20pt 0 \"221A " "\\Udelimiterover 0 \"23DE "
    "\\Udelimiterunder 0 \"23DF " "\\Uoverdelimiter 0 \"23DE " "\\Uunderdelimiter 0 \"23DF "
    "\\Udelimiterover width 30pt left 0 \"2192 " "\\Uhextensible width 25pt 0 \"2192 "
    "\\Uroot 0 \"221A {3}" "\\Uroot 0 \"221A {n+1}" "\\Uunderdelimiter 0 \"2190 "
    "\\Uoverdelimiter 0 \"23B4 " "\\Uhextensible middle width 40pt 0 \"21D2 "))

(defparameter *otf-math-texts*
  #("\\hbox{ab}" "\\hbox{}" "\\vcenter{\\hbox{x}}" "\\vcenter to 20pt{\\hbox{x}\\hbox{y}}"
    "\\vbox{\\hbox{u}}" "\\raise2pt\\hbox{r}" "\\vcenter spread 3pt{\\hrule height 2pt}"
    "\\hbox to 12pt{q\\hss}" "\\copy1 " "\\lower1pt\\hbox{$z$}" "\\vtop{\\hbox{t}}"
    "\\char`\\x " "\\Umathchar 0 0 \"1D6FD " "\\Umathchar 1 0 \"220F " "\\Umathchar 1 0 \"222C "
    "\\Udelimiter 4 0 \"28 " "\\hbox{\\f0 fi AV}" "\\Umathchar 3 0 \"2264 "
    "\\Umathchar 2 0 \"2297 " "\\Umathchar 0 0 \"2202 " "\\Umathchar 0 0 \"210F "
    "\\Umathchar 7 0 \"1D7CE " "\\Umathchar 0 0 \"2032 " "{\\fam4 ab}"))

(defmacro with-otf-math (&body body)
  `(let ((*math-delimiters* *otf-math-delimiters*)
         (*math-accents* *otf-math-accents*)
         (*math-radicals* *otf-math-radicals*)
         (*math-texts* *otf-math-texts*))
     ,@body))

(defun otf-math-fonts (atom)
  (destructuring-bind (i a b) atom
    (let ((file (first (pick *math-fonts* i)))
          (size (pick #(10 10 12 9 11 14.4 8) a))
          (text (pick *latin-fonts* b)))
      (list (format nil "\\font\\mt=\"[~A]:mode=base;script=math\" at ~Apt " file size)
            (format nil "\\font\\ms=\"[~A]:mode=base;script=math;ssty=1\" at ~,2Fpt " file (* 0.7 size))
            (format nil "\\font\\mss=\"[~A]:mode=base;script=math;ssty=2\" at ~,2Fpt " file (* 0.5 size))
            (format nil "\\deffont{f0}=\"[~A]:mode=~A\" at ~Apt "
                    (first text) (pick #("node" "base") i) size)))))

(defparameter *otf-math-setup*
  '("\\textfont0=\\mt \\scriptfont0=\\ms \\scriptscriptfont0=\\mss "
    "\\textfont1=\\mt \\scriptfont1=\\ms \\scriptscriptfont1=\\mss "
    "\\textfont2=\\mt \\scriptfont2=\\ms \\scriptscriptfont2=\\mss "
    "\\textfont3=\\mt \\scriptfont3=\\ms \\scriptscriptfont3=\\mss "
    "\\textfont4=\\f0 \\scriptfont4=\\f0 \\scriptscriptfont4=\\f0 "
    "\\directlua{for c = 0, 25 do tex.setmathcode(0x61 + c, {7, 0, c == 7 and 0x210E or 0x1D44E + c})"
    " tex.setmathcode(0x41 + c, {7, 0, 0x1D434 + c}) end"
    " for c = 0x30, 0x39 do tex.setmathcode(c, {7, 0, c}) end}"
    "\\Umathcode`\\+=\"2 \"0 \"2B \\Umathcode`\\-=\"2 \"0 \"2212 \\Umathcode`\\==\"3 \"0 \"3D "
    "\\Umathcode`\\<=\"3 \"0 \"3C \\Umathcode`\\>=\"3 \"0 \"3E \\Umathcode`\\(=\"4 \"0 \"28 "
    "\\Umathcode`\\)=\"5 \"0 \"29 \\Umathcode`\\[=\"4 \"0 \"5B \\Umathcode`\\]=\"5 \"0 \"5D "
    "\\Umathcode`\\,=\"6 \"0 \"2C \\Umathcode`\\;=\"6 \"0 \"3B \\Umathcode`\\.=\"0 \"0 \"2E "
    "\\Umathcode`\\/=\"0 \"0 \"2F \\Umathcode`\\|=\"0 \"0 \"7C \\Umathcode`\\!=\"5 \"0 \"21 "
    "\\Udelcode`\\(=\"0 \"28 \\Udelcode`\\)=\"0 \"29 \\Udelcode`\\[=\"0 \"5B \\Udelcode`\\]=\"0 \"5D "
    "\\Udelcode`\\|=\"0 \"7C \\Udelcode`\\/=\"0 \"2F \\Udelcode`\\<=\"0 \"27E8 \\Udelcode`\\>=\"0 \"27E9 "
    "\\Umathchardef\\alpha=\"0 \"0 \"1D6FC \\Umathchardef\\sum=\"1 \"0 \"2211 "
    "\\Umathchardef\\int=\"1 \"0 \"222B \\Umathchardef\\times=\"2 \"0 \"D7 "
    "\\Umathchardef\\in=\"3 \"0 \"2208 \\Umathchardef\\infty=\"0 \"0 \"221E "
    "\\def\\sqrt{\\Uradical \"0 \"221A }"
    "\\setbox1\\hbox{ab\\kern3pt\\hskip 2pt plus 1pt}"))

(defparameter *otf-math-constants*
  '("\\directlua{local t = font.getfont(font.id('mt')) or {} showtable('MathConstants', t.MathConstants or {})"
    " showtable('mathparameters', t.mathparameters or {})"
    " for _, c in ipairs{0x28, 0x221A, 0x2211, 0x222B, 0x302, 0x23DE, 0x7B, 0x1D453} do"
    " local ch = (t.characters or {})[c] or {} showtable('char '..c, ch)"
    " showtable(' vert '..c, ch.vert_variants or {}, 2) showtable(' horiz '..c, ch.horiz_variants or {}, 2)"
    " showtable(' mathkern '..c, ch.mathkern or {}, 3) end}"
    "\\message{[\\the\\Umathaxis\\textstyle,\\the\\Umathaxis\\scriptstyle,\\the\\Umathquad\\displaystyle,"
    "\\the\\Umathfractionrule\\textstyle,\\the\\Umathradicalrule\\displaystyle,"
    "\\the\\Umathoperatorsize\\displaystyle,\\the\\Umathsupshiftup\\crampedtextstyle,"
    "\\the\\Umathsubshiftdown\\scriptscriptstyle,\\the\\Umathlimitabovevgap\\displaystyle,"
    "\\the\\Umathstackvgap\\textstyle,\\the\\Umathradicalkern\\textstyle,"
    "\\the\\Umathradicaldegreeraise\\textstyle,\\the\\Umathspaceafterscript\\textstyle,"
    "\\the\\Umathconnectoroverlapmin\\textstyle,\\the\\Umathfractiondelsize\\displaystyle]}"
    "\\message{[\\the\\fontdimen22\\mt,\\the\\fontdimen6\\ms,\\fontname\\mt,\\fontname\\mss]}"))

(defun otf-math-program (atoms lines)
  (otf-source (if (evenp (first (first atoms))) "luatex" "luahbtex")
              (append (otf-math-fonts (first atoms)) *otf-math-setup* lines
                      (and (zerop (mod (second (first atoms)) 3)) *otf-math-constants*)
                      (list "\\showbox2" *box-report* "\\shipout\\box2"))))

(defun otf-math-formula (atoms)
  "A formula with a list of items for each of up to twelve atoms; the lists of math.lisp alone
are a symbol or two for most programs."
  (let ((atoms (subseq atoms 0 (min 12 (length atoms)))))
    (format nil "~{~A~}"
            (loop for tail on atoms
                  collect (math-formula (list (first tail) (or (second tail) (first tail))))))))

(defun render-otf-math-inline (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (declare (ignore second))
    (with-otf-math
      (otf-math-program
       atoms
       (list (format nil "\\setbox2\\hbox~A{~A$~A$~A}"
                     (pick #("" "" " to 150pt" " spread 5pt") (second first))
                     (pick #("" "a" "\\mathsurround=2pt " "\\f0 fi ") (third first))
                     (otf-math-formula rest)
                     (pick #("" "b" "\\hfil" " c") (first first))))))))

(defun render-otf-math-parameters (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (with-otf-math
      (otf-math-program
       atoms
       (append (math-fragments "params" (list first second))
               (math-fragments "params" (subseq atoms 0 (min 3 (length atoms))) 1)
               (list (format nil "\\setbox2\\hbox{$~A$}" (otf-math-formula rest))
                     (math-fragment "param-reads" first 2)
                     (math-fragment "param-reads" second 2)))))))

(defun render-otf-math-displays (atoms)
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (with-otf-math
      (otf-math-program
       atoms
       (append (list "\\setbox2\\vbox{%")
               (joined (math-fragments "display-params" (list first second)))
               (list (format nil "~A$$~A~A~A$$~A\\par"
                             (math-fragment "display-before" first 1)
                             (math-fragment "display-inside" second 1)
                             (otf-math-formula rest)
                             (math-fragment "display-eqno" first 2)
                             (math-fragment "display-after" second 2))
                     "\\showlists}"))))))

(defun render-otf-math-styles (atoms)
  "The same formula in the eight styles, so that every size of the font and its script variants
are used."
  (multiple-value-bind (first second rest) (math-atoms atoms)
    (declare (ignore first second))
    (with-otf-math
      (let ((formula (otf-math-formula rest)))
        (otf-math-program
         atoms
         (list (format nil "\\setbox2\\vbox{~{\\hbox{$~A~A$}~}}"
                       (loop for style across *math-styles* collect style collect formula))))))))

(define-otf-family otf-math-inline render-otf-math-inline)
(define-otf-family otf-math-parameters render-otf-math-parameters)
(define-otf-family otf-math-displays render-otf-math-displays)
(define-otf-family otf-math-styles render-otf-math-styles)
(define-otf-pdf-family otf-pdf-math render-otf-math-displays)

;;; Variable fonts: Inter (glyf+gvar), Roboto Flex (13 axes), Source Serif 4 (CFF2) and
;;; Source Han Sans VF (CFF2 TTC). Each engine gets a clean external TEXMFCACHE seeded with the
;;; pre-warmed names database and cleared between runs, so both parse every variable font cold
;;; without comparing Lua hash-order-dependent otl/*.lua cache files.

(defun varfont-cache-environment (cache-root)
  (let ((path (string-right-trim "/" (uiop:native-namestring cache-root))))
    (list (format nil "TEXMFCACHE=~A" path)
          (format nil "TEXMFVAR=~A" path)
          (format nil "OSFONTDIR=~A" (or (uiop:getenvp "LISPTEX_TEST_FONTS") "")))))

(defun populate-names-cache (cache-root)
  (dolist (entry (names-database))
    (let* ((name (car entry))
           (relative (if (uiop:string-prefix-p "cache/" name) (subseq name 6) name))
           (target (merge-pathnames (uiop:parse-unix-namestring relative) cache-root)))
      (uiop:copy-file (cdr entry) (ensure-directories-exist target)))))

(defun clear-font-cache (cache-root)
  (let ((fonts-dir (merge-pathnames "luatex-cache/generic/fonts/" cache-root)))
    (when (uiop:directory-exists-p fonts-dir)
      (uiop:delete-directory-tree fonts-dir :validate t))))

(defun varfont-verdict (source)
  (when *otf-pdf* (sb-ext:gc :full t))
  (let ((cache-root (uiop:ensure-directory-pathname
                     (sb-posix:mkdtemp (uiop:native-namestring
                                        (merge-pathnames "lisptex-vfcache-XXXXXX"
                                                         (uiop:temporary-directory)))))))
    (unwind-protect
         (multiple-value-bind (reference subject) (otf-engines (source-engine source))
           (populate-names-cache cache-root)
           (let ((env (varfont-cache-environment cache-root))
                 (inputs (list (cons "luaotfload.conf" *otf-configuration*)))
                 (timeout (max *program-timeout* 45))
                 (fmt (source-format source)))
             (let ((ref-run (harness:run-engine reference source :level 2 :timeout timeout
                                                :format fmt :environment env :inputs inputs)))
               (clear-font-cache cache-root)
               (let* ((sub-run (harness:run-engine subject source :level 2 :timeout timeout
                                                   :format fmt :environment env :inputs inputs))
                      (comparison (harness::compare-runs ref-run sub-run :level 2)))
                 (values (cond ((eq :timeout (harness:run-status ref-run)) :timed-out)
                               ((and (eq :signaled (harness:run-status ref-run))
                                     (or (eq :signaled (harness:run-status sub-run))
                                         (and (eq :exited (harness:run-status sub-run))
                                              (not (eql 0 (harness:run-code sub-run))))))
                                :crashed)
                               ((and (harness:clean-p comparison) (same-opaque-files-p comparison))
                                :agreed)
                               (t :diverged))
                         comparison)))))
      (when (uiop:directory-exists-p cache-root)
        (uiop:delete-directory-tree cache-root :validate t)))))

(defparameter *varfont-specs*
  #(("InterVariable.ttf" nil
     (("wght" "weight" 100 400 900) ("opsz" "opticalsize" 14 14 32))
     #("Thin" "ExtraLight" "Light" "Regular" "Medium" "SemiBold" "Bold" "ExtraBold" "Black"))
    ("InterVariable-Italic.ttf" nil
     (("wght" "weight" 100 400 900) ("opsz" "opticalsize" 14 14 32))
     #("Thin Italic" "ExtraLight Italic" "Light Italic" "Italic" "Medium Italic"
       "SemiBold Italic" "Bold Italic" "ExtraBold Italic" "Black Italic"))
    ("RobotoFlex[GRAD,XOPQ,XTRA,YOPQ,YTAS,YTDE,YTFI,YTLC,YTUC,opsz,slnt,wdth,wght].ttf" nil
     (("wght" "weight" 100 400 1000) ("wdth" "width" 25 100 151) ("slnt" "slant" -10 0 0)
      ("opsz" "opticalsize" 8 14 144) ("GRAD" nil -200 0 150) ("XOPQ" nil 27 96 175)
      ("YOPQ" nil 25 79 135) ("XTRA" nil 323 468 603) ("YTUC" nil 528 712 760)
      ("YTLC" nil 416 514 570) ("YTAS" nil 649 750 854) ("YTDE" nil -305 -203 -98)
      ("YTFI" nil 560 738 788))
     #("Thin" "ExtraLight" "Light" "Regular" "Medium" "SemiBold" "Bold" "ExtraBold" "Black"
       "ExtraBlack" "Thin Italic" "Light Italic" "Italic" "Medium Italic" "Bold Italic"
       "Black Italic" "ExtraBlack Italic"))
    ("SourceSerif4Variable-Roman.otf" nil
     (("wght" "weight" 200 400 900) ("opsz" "opticalsize" 8 20 60))
     #("Caption ExtraLight" "Caption Light" "Caption" "Caption Semibold" "Caption Bold"
       "Caption Black" "SmText Light" "SmText" "SmText Bold" "ExtraLight" "Light" "Regular"
       "Semibold" "Bold" "Black" "Subhead Light" "Subhead" "Subhead Semibold" "Subhead Bold"
       "Display ExtraLight" "Display Light" "Display" "Display Semibold" "Display Bold"
       "Display Black"))
    ("SourceSerif4Variable-Italic.otf" nil
     (("wght" "weight" 200 400 900) ("opsz" "opticalsize" 8 20 60))
     #("Caption Light Italic" "Caption Italic" "Caption Bold Italic" "SmText Italic"
       "Light Italic" "Italic" "Semibold Italic" "Bold Italic" "Black Italic"
       "Subhead Light Italic" "Subhead Italic" "Subhead Bold Italic" "Display Light Italic"
       "Display Italic" "Display Bold Italic" "Display Black Italic"))
    ("SourceHanSans-VF.otf.ttc" 5
     (("wght" "weight" 250 250 900))
     #("ExtraLight" "Light" "Normal" "Regular" "Medium" "Bold" "Heavy"))))

(defparameter *varfont-features*
  #("+kern" "-kern" "+liga" "-liga" "+smcp" "+onum" "+lnum" "+tnum" "+pnum" "+zero" "+frac"
    "+ss01" "+ss02" "+dlig" "+calt" "-calt" "+case" "+sups" "+subs" "+mark" "-mark"
    "letterspace=40" "letterspace=-15" "kernfactor=0.5" "+tlig" "-tlig"
    "embolden=1.5" "slant=0.1"))

(defparameter *varfont-sizes*
  #("" " at 8pt" " at 10pt" " at 12pt" " at 14.4pt" " at 18pt" " at 24pt" " at 36pt"
    " scaled 1200" " at 9.5pt"))

(defparameter *varfont-texts*
  #("\\f@t AVA To Va We Yo LT P. F, W. Tr Ay Te\\par"
    "\\f@t fi fl ffi ffl ff Office affluent 0123456789 1/2 3/4 12/25\\par"
    "\\f@t ^^e9 ^^e0 ^^f6 ^^f1 ^^e7 ^^e5 ^^df ^^f8 ^^^^0150 ^^^^011f ^^^^0142\\par"
    "\\f@t e^^^^0301 a^^^^0308^^^^0304 o^^^^0302^^^^0303 A^^^^030a i^^^^0303\\par"
    "\\f@t ^^^^0391^^^^0392^^^^0393 ^^^^03b1^^^^03b2^^^^03b3 ^^^^03bb^^^^03cc^^^^03b3^^^^03bf^^^^03c2 ^^^^0410^^^^0411^^^^0434^^^^0436\\par"
    "\\f@t ^^^^6f22^^^^5b57 ^^^^65e5^^^^672c^^^^8a9e ^^^^7b80^^^^4f53^^^^4e2d^^^^6587 ^^^^d55c^^^^ae00 ^^^^3042^^^^3044\\par"
    "{\\f0 AVA fi \\f1 AVA fi \\f2 AVA fi \\f3 AVA fi}\\par"
    "{\\f@t ef\\discretionary{f-}{i}{fi}cient A\\discretionary{-}{V}{V}A @w}\\par"
    "\\f@t @w ``quoted'' --- -- !` ?` (0123) [4567]\\par"
    "\\f@t \\f@r AVA Wo. ^^e9 ^^^^6f22^^^^5b57 12345 \\f@t To fi\\par"))

(defun varfont-axis-assignment (axis a b)
  (destructuring-bind (tag long-name min def max) axis
    (let* ((key (if (and long-name (zerop (mod (+ a b) 9))) long-name tag))
           (span (max 1 (- max min)))
           (val (case (mod a 10)
                  (0 (format nil "~D" min))
                  (1 (format nil "~D" def))
                  (2 (format nil "~D" max))
                  (3 (format nil "~D" (- min (+ 10 (mod b 250)))))
                  (4 (format nil "~D" (+ max (+ 10 (mod b 400)))))
                  (5 (format nil "~,2F" (+ min (* span (/ (1+ (mod b 99)) 100.0)))))
                  (t (format nil "~D" (+ min (mod (+ (* 17 a) (* 31 b)) (1+ span))))))))
      (format nil "~A=~A" key val))))

(defun varfont-axis-spec (axes a b)
  (let ((count (min (length axes) (1+ (mod (+ a b) (min 4 (length axes))))))
        (picked '())
        (parts '()))
    (dotimes (k count)
      (let* ((idx (mod (+ a (* 5 k) (* 3 b)) (length axes)))
             (axis (nth idx axes)))
        (unless (member idx picked)
          (push idx picked)
          (push (varfont-axis-assignment axis (+ a (* 7 k)) (+ b (* 11 k))) parts))))
    (when (zerop (mod (+ a (* 3 b)) 13))
      (push (format nil "ZZZZ=~D" (+ 100 (mod b 800))) parts))
    (format nil "axis={~{~A~^,~}}" (nreverse parts))))

(defun varfont-variation-features (spec a b)
  (let ((axes (third spec))
        (instances (fourth spec)))
    (case (mod (+ a (* 3 b)) 12)
      (0 nil)
      ((1 2 3) (list (format nil "instance=~A" (pick instances (+ a b)))))
      (4 (list "instance=NoSuchInstance"))
      (5 (list (format nil "instance=~A" (pick instances a))
               (varfont-axis-spec axes (+ a 1) (+ b 2))))
      (t (list (varfont-axis-spec axes a b))))))

(defun varfont-mode (ttc-faces a b)
  (if ttc-faces
      (pick #("harf" "harf" "harf" "harf" "harf" "harf" "harf" "harf" "harf" "harf" "node" "base")
            (+ a b))
      (pick #("node" "harf" "node" "harf" "base" nil) (+ a b))))

(defun varfont-colour (a b)
  (let ((rgb (format nil "~6,'0X" (mod (* 65537 (+ a (* 1000 b) 17)) #x1000000))))
    (case (mod (+ a (* 5 b)) 7)
      (0 (format nil "color=~A" rgb))
      (1 (format nil "color=~A~2,'0X" rgb (+ #x40 (mod b #xBF))))
      (t nil))))

(defun varfont-extra-features (mode a b)
  (let ((count (mod (+ a b) 4))
        (chosen '())
        (colour (varfont-colour a b)))
    (dotimes (k count)
      (let ((feature (pick *varfont-features* (+ (* 29 k a) (* 13 b) k))))
        (unless (and (equal mode "base") (cyclic-in-base-mode-p feature chosen))
          (push feature chosen))))
    (append (nreverse chosen) (and colour (list colour)))))

(defun varfont-definition (index spec atom)
  (destructuring-bind (i a b) atom
    (let* ((file (first spec))
           (ttc-faces (second spec))
           (subfont (when ttc-faces
                      (if (zerop (mod (+ i a) 17))
                          (format nil "(~D)" (+ ttc-faces (mod b 3)))
                          (format nil "(~D)" (mod (+ i b) ttc-faces)))))
           (mode (varfont-mode ttc-faces (+ i a) b))
           (features (append (and mode (list (format nil "mode=~A" mode)))
                             (varfont-variation-features spec (+ i a) b)
                             (varfont-extra-features mode a (+ i b))))
           (spec-text (format nil "[\\vfdir ~A]~@[~A~]~@[:~{~A~^;~}~]" file subfont features)))
      (format nil "\\deffont{f~D}=\"~A\"~A " index spec-text (pick *varfont-sizes* (+ a b))))))

(defparameter *varfont-setup*
  '("\\edef\\vfdir{\\directlua{tex.sprint(os.getenv('LISPTEX_VARIABLE_FONTS') or '')}/}"
    "\\directlua{"
    " local sample_cps = {65, 86, 102, 105, 48, 0xE9, 0xFB01, 0x6F22}"
    " function varfontinfo(id) local t = font.getfont(id)"
    " if not t then texio.write_nl('font '..tostring(id)..' is not a Lua font') return end"
    " texio.write_nl('vfont '..show(t.name)..' / '..show(t.fullname)..' / '..show(t.psname)"
    "..' size '..show(t.size)..' fmt '..show(t.format)..' emb '..show(t.embedding)"
    "..' sp '..show(t.streamprovider)..' upem '..show(t.units_per_em))"
    " showtable(' params', t.parameters)"
    " local parts = {}"
    " for _, c in ipairs(sample_cps) do local ch = t.characters and t.characters[c]"
    " if ch then parts[\\string#parts+1] = c..':'..show(ch.width)..':'..show(ch.height)..':'..show(ch.depth)..':'..show(ch.index) end end"
    " texio.write_nl(' sample '..table.concat(parts, ' ')) end}"))

(defun varfont-slot-specs (atoms)
  (let* ((first (first atoms))
         (primary (pick *varfont-specs* (first first)))
         (share-p (evenp (second first))))
    (loop for index below 4
          for atom in (append atoms (loop repeat 4 collect first))
          collect (if (and share-p (< index (+ 2 (mod (third first) 2))))
                      primary
                      (pick *varfont-specs* (+ (first atom) index))))))

(defun varfont-body-line (atom)
  (destructuring-bind (i a b) atom
    (let ((template (pick *varfont-texts* i))
          (slot (mod a 4))
          (other (mod (+ a 1 (mod b 3)) 4)))
      (fill-fragment
       (with-output-to-string (out)
         (loop with pos = 0
               while (< pos (length template))
               do (cond ((and (<= (+ pos 4) (length template))
                              (string= "\\f@t" template :start2 pos :end2 (+ pos 4)))
                         (format out "\\f~D" slot)
                         (incf pos 4))
                        ((and (<= (+ pos 4) (length template))
                              (string= "\\f@r" template :start2 pos :end2 (+ pos 4)))
                         (format out "\\f~D" other)
                         (incf pos 4))
                        (t (write-char (char template pos) out)
                           (incf pos)))))
       a b))))

(defun render-variable-fonts (atoms)
  (let* ((*otf-pdf* t)
         (padded (append atoms (loop repeat 6 collect (first atoms))))
         (specs (varfont-slot-specs padded))
         (definitions (loop for index below 4
                            for spec in specs
                            for atom in padded
                            collect (varfont-definition index spec atom)))
         (body-atoms (subseq padded 4 (min 10 (length padded))))
         (text-lines (loop for atom in body-atoms
                           collect (varfont-body-line atom))))
    (otf-source
     "luahbtex"
     (append *varfont-setup* definitions
             (list "\\setbox3\\vbox{\\hsize=200pt ")
             text-lines
             (list "{\\f0 AVA fi ^^e9 123 \\f1 AVA fi ^^e9 123 \\f2 AVA fi ^^e9 123 \\f3 AVA fi ^^e9 123}\\par"
                   "}"
                   "\\showbox3"
                   "\\message{[\\fontname\\f0][\\fontname\\f1][\\fontname\\f2][\\fontname\\f3]}"
                   "\\directlua{glyphs(3) for i = 0, 3 do varfontinfo(font.id('f'..i)) end}"
                   "\\shipout\\box3")))))

(define-test variable-fonts
  :parent parity
  (cond ((and *only-families*
              (not (member "VARIABLE-FONTS" *only-families* :test #'string=)))
         (skip "not among LISPTEX_ENGINE_FAMILIES"))
        ((not (uiop:getenvp "LISPTEX_VARIABLE_FONTS"))
         (skip "LISPTEX_VARIABLE_FONTS is not set"))
        ((and (engines-available-p) (otf-format-ready-p))
         (let ((*seed* (+ *seed* (otf-shard))))
           (is = 0 (tally-diverged
                    (check-generated 'variable-fonts (generator (otf-atoms))
                                     (lambda (parts) (render-variable-fonts (apply #'append parts)))
                                     (traced 'variable-fonts #'varfont-verdict))))))
        (t (skip "luahbtex or build/lisptex is not available, or no format was dumped"))))

;;; Programs that once diverged, kept in tests/engine/otf-programs/: the first line names the
;;; engine, with "pdf" after it for PDF output; the rest follows the setup of the families.

(define-test otf-pinned-programs
  (if (and (selected-p "OTF-PINNED-PROGRAMS") (engines-available-p) (otf-format-ready-p))
      (dolist (path (sort (directory (merge-pathnames
                                      "*.tex" (asdf:system-relative-pathname
                                               "lisptex-engine" "tests/engine/otf-programs/")))
                          #'string< :key #'namestring))
        (let* ((lines (uiop:read-file-lines path :external-format :latin-1))
               (*otf-pdf* (and (search " pdf" (first lines)) t))
               (source (otf-source (source-engine (format nil "~A~%" (first lines)))
                                   (rest lines)))
               (varfont-p (search "LISPTEX_VARIABLE_FONTS" source)))
          (if (and varfont-p (not (uiop:getenvp "LISPTEX_VARIABLE_FONTS")))
              (skip "LISPTEX_VARIABLE_FONTS is not set")
              (multiple-value-bind (verdict comparison)
                  (if varfont-p (varfont-verdict source) (otf-verdict source))
                (unless (eq verdict :agreed)
                  (format t "~&--- ~A~%" (pathname-name path))
                  (harness:report-comparison comparison))
                (is eq :agreed verdict (pathname-name path))))))
      (skip "luatex or build/lisptex is not available")))
