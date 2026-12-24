(in-package :lisptex.fontlib.tests)

;;; The Lua table vf: virtual fonts whose packets have lua commands, shipped by luatex and by
;;; lisptex-shipout. The DVI files must be equal octet by octet.
;;;
;;; A run is a list of pages. A page is (first second glyphs direction): the commands of the characters
;;; from A on in two virtual fonts, of which the second may use the first, and the glyphs to ship as
;;; (font code expansion). A command is Lua text, or a list (:LUA statement ...).

(defparameter *vf-prelude* "
local kept = {}
function hbox(glyphs, direction)
  local head, tail
  for _, g in ipairs(glyphs) do
    local n = node.new('glyph', 1)
    n.font, n.char, n.expansion_factor = g[1], g[2], g[3] or 0
    if tail then tail.next, n.prev = n, tail else head = n end
    tail = n
  end
  return node.hpack(head, 0, 'additional', direction or 'TLT')
end
function page(first, second, glyphs, direction)
  A, B = 0, 0
  INNER = node.direct.todirect(hbox { { 1, 88 }, { 2, 89 } })
  kept[#kept + 1] = INNER
  local function define(name, fonts, list)
    local characters = {}
    for i, commands in ipairs(list) do
      characters[64 + i] = { width = 300000 + 1000 * i, height = 400000, commands = commands }
    end
    return font.define { name = name, type = 'virtual', size = 655360, fonts = fonts,
                         characters = characters }
  end
  A = define('first', { { id = 1 }, { id = 2 } }, first)
  B = define('second', { { id = 1 }, { id = A } }, second)
  for _, g in ipairs(glyphs) do g[1] = ({ A, B, 1 })[g[1]] end
  ship(hbox(glyphs, direction))
end
")

(defun command-text (command)
  (if (consp command)
      (format nil "{'lua', function(f, c) ~{~a ~}end}" (rest command))
      command))

(defun page-text (page)
  (flet ((characters (list)
           (format nil "{~{{~{~a~^, ~}}~^, ~}}"
                   (loop for commands in list collect (mapcar #'command-text commands)))))
    (destructuring-bind (first second glyphs direction) page
      (format nil "page(~a, ~a, {~{{~{~d~^,~}}~^,~}}, '~a')" (characters first) (characters second)
              glyphs direction))))

(defvar *fatal-commands-p* nil "Whether commands may appear that end the run, after which there is no DVI file.")

(defun fix-word ()
  (cond ((chance 0.97) (between -400000 700000))
        (*fatal-commands-p* (pick 16777216 -16777217 2147483647))
        (t (pick 16777215 -16777216 0))))

(defun vf-statement (fonts)
  (case (random 20)
    ((0 1 2 3 4 5) (format nil "vf.char(~d)" (if (chance 0.05) (pick 300 0 65535) (between 65 90))))
    ((6 7) (format nil "vf.right(~d)" (fix-word)))
    ((8 9) (format nil "vf.down(~d)" (fix-word)))
    ((10 11) (format nil "vf.rule(~d, ~d)" (fix-word) (fix-word)))
    ((12 13) (format nil "vf.fontid(~a)" (one-of fonts)))
    ((14 15) "vf.push()")
    (16 (if (and *fatal-commands-p* (chance 0.3)) "vf.pop()" "vf.push() vf.right(9999) vf.pop()"))
    (17 (pick "vf.nop()" "vf.special('text')" "vf.special(nil)" "vf.special(12)"))
    (18 "vf.node(INNER)")
    (t (if (chance 0.2)
           (pick "error('boom')" "vf.char('x')" "vf.right()" "vf.rule(1)" "vf.down({})" "vf.fontid(1.5)"
                 "vf.image(123456)" "vf.pdf()" "vf.pdf('a', 'b', 'c')" "vf.pdf('zork', 'b')" "vf.pdf(1, 'b')"
                 "vf.pdf({})" "vf.char('65')" "do return vf.char(nil) end")
           "vf.push() vf.char(70) vf.pop()"))))

(defun vf-command (fonts)
  (case (random 12)
    ((0 1 2 3 4 5) (cons :lua (cons (format nil "vf.fontid(~a)" (one-of fonts))
                                    (loop repeat (between 0 6) collect (vf-statement fonts)))))
    (6 (cons :lua (loop repeat (between 0 3) collect (vf-statement fonts))))
    (7 (format nil "{'char', ~d}" (between 65 70)))
    (8 (format nil "{'right', ~d}" (between -300000 300000)))
    (9 (format nil "{'rule', ~d, ~d}" (between -30000 300000) (between -30000 300000)))
    (10 (pick "{'push'}, {'down', 70000}, {'char', 66}, {'pop'}" "{'font', 2}"))
    (t "{'lua', 'vf.fontid(1) vf.char(67)'}")))

(defun vf-page ()
  (flet ((characters (fonts)
           (loop repeat 6 collect (loop repeat (between 1 5) collect (vf-command fonts)))))
    (list (characters '("1" "2")) (characters '("1" "2" "A" "A"))
          (loop repeat (between 1 6)
                collect (list (between 1 3) (between 65 70)
                              (if (chance 0.6) 0 (pick 20000 -30000 1000000 -999000 2500000))))
          (pick "TLT" "TLT" "TRT" "LTL" "RTT"))))

(defun vf-run ()
  (let ((*fatal-commands-p* (chance 0.25))) (loop repeat 20 collect (vf-page))))

(defun simpler-run (run)
  (flet ((simpler-characters (characters)
           (loop for i from 0 below (length characters)
                 append (loop for commands in (append (lisptex.nodes.tests::shorter-lists (nth i characters))
                                                      (simpler-commands (nth i characters)))
                              collect (let ((copy (copy-list characters)))
                                        (setf (nth i copy) commands)
                                        copy)))))
    (append (remove nil (lisptex.nodes.tests::shorter-lists run))
            (lisptex.nodes.tests::simpler-elements
             run
             (lambda (page)
               (destructuring-bind (first second glyphs direction) page
                 (append (loop for shorter in (lisptex.nodes.tests::shorter-lists glyphs)
                               when shorter collect (list first second shorter direction))
                         (loop for simpler in (simpler-characters first)
                               collect (list simpler second glyphs direction))
                         (loop for simpler in (simpler-characters second)
                               collect (list first simpler glyphs direction)))))))))

(defun simpler-commands (commands)
  (lisptex.nodes.tests::simpler-elements
   commands
   (lambda (command)
     (when (consp command)
       (mapcar (lambda (statements) (cons :lua statements))
               (lisptex.nodes.tests::shorter-lists (rest command)))))))

;;; The reference

(defun lua-error-in (line)
  "The Lua error LINE begins with, perhaps after the number of a page."
  (loop for chunk in '("prog:" "[vf command]:")
        for start = (search chunk line)
        when (and start (or (zerop start) (digit-char-p (char line (1- start)))))
          return (string-right-trim "." (subseq line start))))

(defun report-lines (text)
  "The missing characters, Lua errors and fatal errors in what luatex printed."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for fatal = (fatal-line line)
        for missing = (search "(U+" line)
        when (cond (fatal (string-right-trim "." fatal))
                   ((eql 0 (search "! TeX capacity exceeded" line))
                    (format nil "fatal overflow: ~a"
                            (subseq line (1+ (position #\[ line)) (position #\] line))))
                   ((and missing (search "Missing character" line)) (subseq line missing))
                   ((eql 0 (search "warning  (glyph not found): " line)) (subseq line 9))
                   ((lua-error-in line)))
          collect it))

(defun reference-shipping (program)
  "The DVI file luatex writes for PROGRAM, NIL after a fatal error, and the reports."
  (lisptex.nodes.tests::with-scratch (directory)
    (flet ((path (name) (merge-pathnames name directory)))
      (lisptex.nodes.tests::write-octet-text
       (format nil "function ship(box) tex.box[0] = box tex.shipout(0) end~%~a~
                    callback.register('hpack_quality', function() end)~%~
                    assert(load(io.open('program.txt'):read('a'), '=prog'))()" *vf-prelude*)
       (path "prelude.lua"))
      (lisptex.nodes.tests::write-octet-text program (path "program.txt"))
      (lisptex.nodes.tests::write-octet-text
       "\\catcode`\\{=1 \\catcode`\\}=2 \\directlua{tex.enableprimitives('',tex.extraprimitives())}
\\outputmode=0 \\newlinechar=-1 \\tracinglostchars=2 \\font\\one=cmr10 \\font\\two=cmti10 \\relax
\\directlua{dofile('prelude.lua')}
\\end
" (path "case.tex"))
      (uiop:run-program
       '("bash" "-c" "ulimit -v 2000000; export SOURCE_DATE_EPOCH=1000000000 FORCE_SOURCE_DATE=1 TZ=UTC \\
           max_print_line=10000; exec timeout -s KILL 20 luatex --ini --interaction=nonstopmode \\
           case.tex > terminal.txt")
       :directory directory :ignore-error-status t)
      (let ((reports (report-lines (lisptex.nodes.tests::read-octet-text (path "terminal.txt")))))
        (values (if (find "fatal " reports :test (lambda (tag line) (eql 0 (search tag line))))
                    nil
                    (and (probe-file (path "case.dvi")) (file-octets (path "case.dvi"))))
                reports)))))

;;; Our side

(define-condition run-ended (error) ())

(defclass shipping-table (test-table)
  ((reports :initform '() :accessor reports)
   (ended :initform nil :accessor ended-p)))

(defun report (table control &rest arguments)
  (unless (ended-p table) (push (apply #'format nil control arguments) (reports table))))

(defmethod font-fatal-error ((table shipping-table) tag message)
  (report table "fatal ~a: ~a" tag message)
  (setf (ended-p table) t)
  (error 'run-ended))
(defmethod font-warning ((table shipping-table) tag message) (report table "(~a): ~a" tag message))
(defmethod dvi-output-p ((table shipping-table)) t)
(defmethod pack:note-lost-char ((table shipping-table) font char)
  (report table "(U+~4,'0X) in font ~a!" char
          (or (fonts:font-name (find-texfont table font)) "nullfont")))

(defclass shipping-host (shipout:simple-host)
  ((table :initarg :table :reader host-table)
   (used :initform '() :accessor used-fonts)))

(defmethod shipout:host-metrics ((host shipping-host)) (host-table host))
(defmethod shipout:font-definition ((host shipping-host) id)
  (let ((font (find-texfont (host-table host) id)))
    (values (fonts:font-name font) (fonts:font-checksum font) (fonts:font-size font)
            (fonts:font-design-size font))))
(defmethod shipout:font-used ((host shipping-host) id)
  (push id (used-fonts host)))
(defmethod shipout:char-packet ((host shipping-host) id code)
  (virtual-packet (host-table host) id code))
(defmethod shipout:run-packet-lua ((host shipping-host) function id code)
  (let ((table (host-table host)))
    (handler-case (call-packet-function table function id code)
      (lua:lua-condition (condition)
        (when (ended-p table) (error 'run-ended))
        (report table "~a" (lua:lua-condition-message condition))))))

(defun ship-program (program &key (host-class 'shipping-host))
  "The DVI file for PROGRAM or NIL, the reports and the host."
  (let* ((*bench* (make-bench :directory "/nowhere/"))
         (state (lua:make-lua-state)) (table (make-instance 'shipping-table))
         (library (nodelib:open-node-library state :first-number 1000 :hooks '(:warning identity)))
         (host (make-instance host-class :table table)) (shipper (shipout:make-shipper host)))
    (setf (font-table-node-library table) library)
    (unwind-protect
         (handler-case
             (progn
               (open-font-library table state)
               (open-vf-library table state (lambda () shipper))
               (nodelib:wire-packer library (pack:make-packer :fonts table :hbadness 10000
                                                              :hpack-quality (constantly nil)))
               (loop for name in '("cmr10" "cmti10") do (load-font table name -1000))
               (lua:lua-register-function
                state "ship"
                (lambda (state)
                  (shipout:ship-out shipper (nodelib:check-node library state 1))
                  0))
               (lua:lua-eval state *vf-prelude*)
               (lua:lua-eval state program :chunk-name "=prog")
               (shipout:finish-shipping shipper)
               (values (and (not (ended-p table)) (shipout:simple-host-output host))
                       (reverse (reports table)) host))
           (error (condition)
             (unless (ended-p table) (report table "stopped: ~a" condition))
             (values nil (reverse (reports table)) host)))
      (close-font-library table)
      (nodelib:close-node-library library)
      (lua:close-lua-state state))))

(defvar *files-compared* 0)

(defun shipping-difference (program)
  (multiple-value-bind (their-file their-reports) (reference-shipping program)
    (when their-file (incf *files-compared*))
    (multiple-value-bind (our-file our-reports) (ship-program program)
      (cond ((not (equal their-reports our-reports))
             (let ((at (mismatch their-reports our-reports :test #'equal)))
               (list :report at :luatex (nth at their-reports) :lisptex (nth at our-reports))))
            ((not (equalp their-file our-file))
             (list :dvi (mismatch their-file our-file) :luatex (length their-file)
                   :lisptex (length our-file)))))))

(defun run-text (run) (format nil "~{~a~%~}" (mapcar #'page-text run)))

(defun vf-run-difference (run)
  (let ((difference (shipping-difference (run-text run))))
    (when difference (list :case run :difference difference))))

(define-test vf-functions
  :parent lisptex-fontlib-suite
  (with-table (table state)
    (open-vf-library table state (constantly nil))
    (is equal '("char" "down" "fontid" "image" "node" "nop" "pdf" "pop" "push" "right" "rule" "special")
        (vf-library-function-names))
    (is string= "char down fontid image node nop pdf pop push right rule special"
        (lua:lua-eval state "local names = {} for name in pairs(package.loaded.vf) do
  names[#names + 1] = name end table.sort(names) return table.concat(names, ' ')" :strings :utf-8))))

(define-test random-lua-commands-ship-the-same-pages
  :parent lisptex-fontlib-suite
  (let ((*files-compared* 0)
        (runs (parse-integer (or (sb-posix:getenv "FONTLIB_VF_RUNS") "15"))))
    (true (lisptex.nodes.tests::agrees
           (lambda (runs)
             (lisptex.nodes.tests::every-case-right-p #'vf-run-difference runs :seconds 60))
           (make-instance 'lisptex.nodes.tests::batch-generator
                          :make #'vf-run :simplify #'simpler-run :size runs)
           :trials 1))
    (format t "~&~d DVI files of ~d runs compared~%" *files-compared* runs)
    (true (> *files-compared* (floor runs 3)))))

(defun one-page (commands &optional (glyphs "{{1, 65}, {3, 66}}"))
  (format nil "page({~a}, {{}, {{'char', 65}}}, ~a)" commands glyphs))

(defparameter *vf-programs*
  (append
   (loop for name in '("char" "down" "fontid" "image" "node" "nop" "pdf" "pop" "push" "right" "rule"
                       "special")
         collect (format nil "vf.~a(1, 2)" name)
         collect (format nil "pcall(vf.~a) ship(hbox { { 1, 65 } })" name))
   (mapcar #'one-page
           '("{{'lua', function() vf.pop() end}}"
             "{{'lua', function() for i = 1, 98 do vf.push() end vf.fontid(1) vf.char(65) end}}"
             "{{'lua', function() for i = 1, 99 do vf.push() end end}}"
             "{{'lua', function() vf.right(16777216) end}}"
             "{{'lua', function() vf.fontid(A) vf.char(65) end}}"
             "{{'lua', function() vf.pdf('1 0 0 rg') end}}"
             "{{'lua', function() vf.pdf('page', '1 0 0 rg') end}}"
             ;; What a lua command pushes is on the stack, but the next commands do not see it.
             "{{'lua', function() vf.right(100000) vf.push() vf.right(100000) end}, {'font', 1}, {'char', 66},
               {'pop'}, {'char', 67}, {'lua', function() vf.char(68) end}}"
             "{{'font', 2}, {'lua', function() vf.char(66) vf.fontid(1) end}, {'char', 67}}"
             "{{'lua', function() vf.char(66) end}}"))
   (list (one-page "{{'lua', 'zork'}}, {{'lua', 'zork()'}}, {{'lua', ''}}"
                   "{{1, 65}, {1, 66}, {1, 67}}"))))

(define-test lua-commands-of-virtual-characters
  :parent lisptex-fontlib-suite
  (dolist (program *vf-programs*)
    (is equal nil (shipping-difference program) "~a" program)))

(define-test the-host-learns-the-first-use-of-a-font
  :parent lisptex-fontlib-suite
  (let ((host (nth-value 2 (ship-program (format nil "~a ~:*~a"
                                                 (one-page "{{'font', 2}, {'char', 66}, {'char', 67}}"))))))
    (is equal '(1 2) (used-fonts host))))

;;; PDF files

(defvar *pdf-table*)
(defvar *pdf-shipper*)

(defmethod shipout:run-packet-lua ((host lisptex.pdfbackend.tests::pdf-run-host) function id code)
  (let ((*pdf-shipper* (lisptex.shipout.tests::host-shipper host)))
    (handler-case (call-packet-function *pdf-table* function id code)
      (lua:lua-condition (condition)
        (error 'shipout:shipout-error :kind "lua" :message (princ-to-string condition))))))

(defun lua-page-agrees-p (body)
  "Whether the PDF file of a page with characters that run BODY equals that of luatex."
  (let ((lua (format nil "{ name = 'virtual', type = 'virtual', size = 655360, parameters = {},
  fonts = { { id = 1 }, { id = 2 } }, characters = {
  [65] = { width = 700000, height = 400000, commands = {
    { 'char', 66 }, { 'lua', function(f, c) ~a end }, { 'char', 67 } } } } }" body)))
    (multiple-value-bind (table state) (fonts-from-lua 6 (format nil "assert(font.define(~a) == 7)" lua))
      (open-vf-library table state (lambda () *pdf-shipper*))
      (let ((*pdf-table* table)
            (lisptex.pdfbackend.tests::*extra-fonts*
              (list (list 7 (find-texfont table 7) (font-details table 7) lua))))
        (unwind-protect
             (lisptex.pdfbackend.tests::run-difference
              (list '(:compress-level 0) '()
                    (lisptex.pdfbackend.tests::pdf-page
                     (append (lisptex.pdfbackend.tests::text "AA" 7)
                             (lisptex.pdfbackend.tests::text "Hello")))))
          (lua:close-lua-state state))))))

(define-test lua-commands-in-pdf-files
  :parent lisptex-fontlib-suite
  (dolist (body (append
                 (loop for mode in '("origin" "page" "direct" "raw" "text")
                       collect (format nil "vf.char(68) vf.pdf('~a', '% x') vf.char(69)" mode))
                 '("vf.pdf('% x')" "vf.pdf(12)" "vf.special('pdf: % x')" "vf.special('pdf:page: % x')"
                   "vf.push() vf.down(100000) vf.fontid(2) vf.char(68) vf.rule(100000, 200000) vf.pop()
                    vf.right(50000) vf.char(69)")))
    (is equal nil (lua-page-agrees-p body) "~a" body)))

;;; Items of the engine's callbacks

(define-test results-of-define-font-that-are-no-fonts
  :parent lisptex-fontlib-suite
  (with-table (table state 'callback-table)
    (load-font table "cmr10" -1000)
    (flet ((ours (answer)
             (setf (table-answer table) answer)
             (load-font table "zork" -1000)))
      (lisptex.nodes.tests::with-scratch (directory)
        (loop for answer in '("return 1" "return '1'" "return ' 1 '" "return 1.0" "return '0x1'"
                              "return true" "return nil")
              do (lisptex.nodes.tests::write-octet-text
                  (format nil "\\catcode`\\{=1 \\catcode`\\}=2 ~
\\directlua{tex.enableprimitives('',tex.extraprimitives())}\\font\\one=cmr10 \\relax ~
\\directlua{callback.register('define_font', function() ~a end)}\\font\\two=zork ~
\\immediate\\write16{\\fontid\\two=number}\\end" answer)
                  (merge-pathnames "case.tex" directory))
                 (let* ((text (uiop:run-program
                               '("timeout" "20" "luatex" "--ini" "--interaction=nonstopmode" "case.tex")
                               :directory directory :output :string :ignore-error-status t))
                        (end (search "=number" text :from-end t))
                        (start (position-if-not #'digit-char-p text :end end :from-end t)))
                   (is = (parse-integer text :start (1+ start) :end end) (ours answer)
                       "~a" answer)))))))

(defclass glyph-callback-host (shipping-host) ())

(defmethod shipout:note-missing-glyph ((host glyph-callback-host) font char)
  (let* ((table (host-table host)) (state (font-table-state table)))
    (lua:lua-get-global state "not_found")
    (call-glyph-not-found table font char)))

(define-test errors-of-glyph-not-found-are-warnings-first
  :parent lisptex-fontlib-suite
  (let ((program "function not_found(f, c)
  if c == 300 then error('text') elseif c == 301 then error({}) elseif c == 302 then error()
  elseif c == 303 then error('bare', 0) elseif c == 304 then error(12) end
end
if callback then callback.register('glyph_not_found', not_found) end
ship(hbox { { 1, 300 }, { 1, 301 }, { 1, 302 }, { 1, 65 }, { 1, 303 }, { 1, 304 }, { 1, 305 } })"))
    (is equal nil
        (multiple-value-bind (file reports) (reference-shipping program)
          (is = 5 (length reports))
          (multiple-value-bind (ours our-reports)
              (ship-program program :host-class 'glyph-callback-host)
            (unless (and (equalp file ours) (equal reports our-reports))
              (list :luatex reports :lisptex our-reports)))))))
