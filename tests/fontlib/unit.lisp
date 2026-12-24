(in-package :lisptex.fontlib.tests)

;;; Fixed programs, each compared with luatex

(defparameter *pinned-programs*
  '("local names = {} for name in pairs(font) do names[#names + 1] = name end table.sort(names)
write(table.concat(names, ' '))"
    "for _, f in ipairs { 'read_tfm', 'read_vf', 'current', 'getfont', 'getcopy', 'getparameters', 'setfont',
  'addcharacters', 'setexpansion', 'define', 'id', 'frozen' } do
  for _, value in ipairs { 0, 1, 99, -1, 1.5, '1', 'x', '', true, {}, print } do
    if not (f == 'define' and type(value) == 'table') then
      call(f .. ' ' .. type(value), font[f], value)
      call(f .. ' 1 ' .. type(value), font[f], 1, value)
    end
  end
  call(f, font[f])
  call(f .. ' many', font[f], 1, 2, 3, 4, 5)
end"
    "local function f(t) local id = font.define(t) return id end
call('error', f, 'x') call('error', f, nil)
call('error', load(\"font.setfont(1, 2)\", '=chunk'))
call('error', load(\"local ok = font.read_tfm('nofont', 1)\", '=chunk'))"
    "for _, f in ipairs { 'read_tfm', 'read_vf', 'current', 'getfont', 'getcopy', 'getparameters', 'setfont',
  'addcharacters', 'setexpansion', 'define', 'id', 'frozen' } do
  for _, arguments in ipairs { '', 'print', \"'x'\", \"1, 'x'\" } do
    local text = ('return font.%s(%s)'):format(f, arguments)
    call(text, load(text, '=chunk'))
    call(text, load('local function f() ' .. text .. ' end\\n\\nlocal r = f()', '=chunk'))
  end
end"
    "for _, name in ipairs { 'one', 'two', 'four', 'relax', 'undefined name' } do
  call(name, font.id, name) end"
    "call('current', font.current) call('current', font.current, 2) call('current', font.current)
call('current', font.current, 1)"
    "for i, f in font.each() do write(i .. ' ' .. f.name) end write(font.max())"
    "local t = { name = 'a', characters = { [65] = { width = 10 } } } define(t)
write(tostring(font.getfont(F[1]) == t)) write(tostring(font.fonts[F[1]] == t))
write(tostring(font.getcopy(F[1]) == t))
call('fonts', function() font.fonts[F[1]] = t end)
t.characters[66] = {} write(tostring(font.getfont(F[1]).characters[66] ~= nil))"
    "for _, cache in ipairs { 'no', 'yes', 'renew', 1 } do
  local t = { name = 'a', cache = cache, characters = { [65] = { width = 10 } } } define(t)
  write(tostring(font.getfont(F[#F]) == t)) end"
    "define { name = 'a', characters = {} } call('getfont', font.getfont, F[1])
define { name = 'b' } call('getfont', font.getfont, F[2])"
    "define { characters = {} }" "define { fullname = 'full', characters = { [1] = {} } }
call('copy', font.getcopy, F[1])"
    "local i = font.nextid() local j = font.nextid(true) local k = font.nextid()
write(j - i) write(k - i) call('blank', font.getcopy, j)
call('define', font.define, j, { name = 'late', characters = { [3] = {} } }) call('late', font.getcopy, j)"
    "define { name = 'a', type = 'virtual', characters = { [65] = { commands = { { 'char', 65 } } } } }"
    "define { name = 'a', type = 'virtual', characters = { [65] = { commands = { { 'font', 1 } } } } }"
    "define { name = 'a', type = 'virtual', characters = { [65] = { commands = { { 'slot', 1, 2 } } } } }"
    "define { name = 'a', characters = { [65] = { commands = { { 'what' } } } } }"
    "define { name = 'a', characters = { [65] = { commands = { { 1 } } } } }"
    "define { name = 'a', characters = { [65] = { commands = { { 'push' }, 'push' } } } }"
    "define { name = 'a', characters = { [65] = { commands = { 'push' } } } } call('a', font.getcopy, F[1])"
    "define { name = 'a', characters = { [65] = { commands = { { 'special' } } } } }"
    "define { name = 'a', characters = { [65] = { commands = { { 'pdf' } } } } }"
    "define { name = 'a', characters = { [65] = { commands = { { 'pdf', {}, 'x' } } } } }"
    "define { name = 'a', characters = { [65] = { commands = { { 'pdf', 'mode', 2 } } } } }"
    "call('scale', font.define, { name = 'a', characters = { [65] = { commands = { { 'scale' } } } } })"
    "call('image', font.define, { name = 'a', characters = { [65] = { commands = { { 'image' } } } } })"
    "call('image', font.define, { name = 'a', characters = { [65] = { commands = { { 'image', print } } } } })"
    "define { name = 'a', fonts = { { size = 3 } }, characters = { [65] = {} } }"
    "define { name = 'a', characters = { [65] = {} } }
call('add', font.addcharacters, F[1], { fonts = { {} }, characters = { [66] = {} } })"
    "define { name = 'a', characters = { [65] = {} } }
call('add', font.addcharacters, F[1], { type = 'virtual', characters = { [66] = {} } })"
    "define { name = 'a', characters = { [65] = { width = 1 }, [70] = { width = 2 } } }
call('set', font.setfont, F[1], { name = 'a', characters = { [66] = { width = 3 } } })
call('one', font.getcopy, F[1])
call('add', font.addcharacters, F[1], { characters = { [65] = { width = 4 } } })
call('two', font.getcopy, F[1])
call('add', font.addcharacters, F[1], { characters = { [80] = { width = 5 }, [70] = { width = 6 } } })
call('three', font.getcopy, F[1])"
    "define { name = 'a', characters = { [69] = {} } }
call('hide', font.setfont, F[1], { name = 'a', characters = { [68] = {} } })
call('add', font.addcharacters, F[1], { characters = { [69] = { commands = { { 'pop' } } } } })
call('widen', font.setfont, F[1], { name = 'a', characters = { [65] = {}, [69] = {}, [70] = {} } })
call('font', font.getcopy, F[1])"
    "define { name = 'a', characters = { [69] = { width = 1, kerns = { [69] = 2 }, commands = { { 'push' } } } } }
call('hide', font.setfont, F[1], { name = 'a', characters = { [68] = {} } })
call('add', font.addcharacters, F[1], { characters = { [69] = { width = 3, commands = { { 'pop' } } } } })
call('widen', font.setfont, F[1], { name = 'a', characters = { [65] = {}, [70] = {} } })
call('font', font.getcopy, F[1]) run(F[1], { 69, 67 }, 0, 'additional')"
    "define { name = 'a', characters = { [69] = { commands = { { 'push' } } } } }
call('again', font.setfont, F[1], { name = 'a', characters = { [69] = {} } })
call('font', font.getcopy, F[1])
call('add', font.addcharacters, F[1], { characters = { [69] = {} } })
call('font', font.getcopy, F[1])"
    "run(1, {}, 0, 'additional')"
    "for i = 1, font.max() do call('font', font.getcopy, i) call('p', font.getparameters, i) end
call('null', font.getcopy, 0)"
    "local codes = {} for code = 32, 126 do codes[#codes + 1] = code end
for _, name in ipairs { 'one', 'two', 'four' } do
  run(font.id(name), codes, 0, 'additional')
  run(font.id(name), { 102, 102, 105, 65, 86, 65, 45, 45, 45 }, 3000000, 'exactly') end"
    "call('add', font.addcharacters, 1, { characters = { [65] = { width = 7, kerns = { [66] = 8 } } } })
call('font', font.getcopy, 1)"))

(define-test pinned-programs-agree
  :parent lisptex-fontlib-suite
  (with-bench
    (dolist (program *pinned-programs*) (true (agrees program) "~a" program))))

;;; What only the engine reaches

(defclass callback-table (test-table)
  ((answer :initform "" :accessor table-answer)))

(defmethod run-define-font-callback ((table callback-table) name size id)
  (declare (ignore name size))
  (let ((answer (table-answer table)) (state (font-table-state table)))
    (cond ((or (null answer) (keywordp answer)) answer)
          (t (lua:lua-load-string state (format nil "local id = ~d ~a" id answer))
             (lua:lua-pcall state 0 1)
             t))))

(defmacro with-table ((table state &optional (class ''test-table)) &body body)
  `(let* ((,state (lua:make-lua-state)) (,table (make-instance ,class))
          (*bench* (make-bench :directory "/nowhere/")))
     (unwind-protect (progn (open-font-library ,table ,state) ,@body)
       (close-font-library ,table)
       (lua:close-lua-state ,state))))

(define-test callback-results
  :parent lisptex-fontlib-suite
  (with-table (table state 'callback-table)
    (flet ((load-with (answer)
             (setf (table-answer table) answer)
             (load-font table "cmr10" -1000)))
      (is = 1 (load-with "return { name = 'x', characters = { [65] = { width = 5 } } }"))
      (is equal "x" (fonts:font-name (find-texfont table 1)))
      (is = -1 (fonts:font-direction (find-texfont table 1)))
      (is = 1 (load-with "return 1"))
      (is = 1 (max-font-id table))
      (is = 0 (load-with "return nil"))
      (is = 0 (load-with :disabled))
      (is = 0 (load-with nil))
      (is = 1 (max-font-id table))
      (is = 2 (load-with :none))
      (is equal "cmr10" (fonts:font-name (find-texfont table 2)))
      (is = 0 (lua:lua-get-top state)))))

(define-test loaded-fonts
  :parent lisptex-fontlib-suite
  (with-table (table state)
    (let* ((id (load-font table "ptmr8t" -1000)) (font (find-texfont table id)))
      (is = 1 id)
      (is = fonts:+virtual-font+ (fonts:texfont-type font))
      (is = fonts:+real-font+ (fonts:texfont-type (find-texfont table 2)))
      (is equal '((:font 2) (:char 65)) (virtual-packet table id 65))
      (is = 0 (load-font table "no-such-font" -1000))
      (is = 1 (look-up-font table "ptmr8t" 0))
      (is = 0 (look-up-font table "ptmr8t" 5)))))

(define-test copies
  :parent lisptex-fontlib-suite
  (with-table (table state)
    (let* ((id (load-font table "cmr10" -1000)) (font (find-texfont table id))
           (copy (copy-font table id)) (spaced (letter-space table id 100 :no-ligatures t))
           (narrow (letter-space table id -50))
           (width (pack:char-dimensions table id 65)))
      (is = 1 id) (is = 2 copy) (is = 3 spaced)
      (setf (fonts:metric-width (fonts:find-char (find-texfont table copy) 65)) 1)
      (is = width (values (pack:char-dimensions table id 65)))
      (is equal "cmr10+100ls" (fonts:font-name (find-texfont table spaced)))
      (is equal "cmr10-50ls" (fonts:font-name (find-texfont table narrow)))
      (is = (+ width (* 2 (round (fonts:font-param font 6) 20)))
          (values (pack:char-dimensions table spaced 65)))
      (true (fonts:find-ligature font 102 102))
      (true (fonts:find-ligature (find-texfont table narrow) 102 102))
      (false (fonts:find-ligature (find-texfont table spaced) 102 102))
      (is equalp '(:char 65) (third (virtual-packet table spaced 65))))))

(define-test expansion-limits
  :parent lisptex-fontlib-suite
  (let ((font (fonts:make-texfont)))
    (fonts:set-expand-limits font 40 20 5)
    (is equal '(0 5 40 40 -20 -10 0)
        (loop for e in (quote (2 3 41 38 -50 -9 0)) collect (fonts:fix-expand-value font e)))))

(define-test packet-functions
  :parent lisptex-fontlib-suite
  (with-table (table state)
    (lua:lua-eval state "id = font.define { name = 'v', characters = {
      [65] = { commands = { { 'lua', function(f, c) seen = f * 1000 + c end } } },
      [66] = { commands = { { 'lua', 'seen = -1' } } } } }")
    (flet ((run (char)
             (call-packet-function table (second (first (virtual-packet table 1 char))) 1 char)
             (first (multiple-value-list (lua:lua-eval state "return seen")))))
      (is = 1065 (run 65))
      (is = -1 (run 66)))))

;;; The other modules' own comparisons with luatex, with our fonts in place of their stand-ins

(defun fonts-from-lua (count source)
  "The table and the state after SOURCE has defined fonts there. The first COUNT numbers are taken."
  (let ((state (lua:make-lua-state)) (table (make-instance 'font-table)))
    (open-font-library table state)
    (loop repeat count do (allocate-font table))
    (lua:lua-eval state source)
    (values table state)))

(defun math-font-table ()
  "The fonts of the tests of lisptex-math: the TFM fonts and those made of tables."
  (let ((table (fonts-from-lua 10 (format nil "tex = { definefont = function() end }~%~a"
                                          (lisptex.math.tests::table-fonts-lua)))))
    (loop for (number nil nil skew) in lisptex.math.tests::*font-files*
          do (install-font table (fonts:complete-font
                                  (cdr (assoc number (lisptex.math.tests::tfm-fonts)))
                                  #'lisptex.fontlib::make-parts)
                           number)
             (setf (skew-char table number) skew))
    (loop for (number skew) in lisptex.math.tests::*table-fonts*
          do (setf (skew-char table number) skew))
    table))

(define-test formulas-with-lua-fonts-agree
  :parent lisptex-fontlib-suite
  (let ((lisptex.math.tests::*font-set* nil))
    (sb-int:encapsulate 'lisptex.math.tests::fresh-font-set 'fontlib
                        (lambda (function) (declare (ignore function)) (math-font-table)))
    (unwind-protect
         (true (lisptex.nodes.tests::agrees
                #'lisptex.math.tests::cases-agree-p
                (make-instance 'lisptex.nodes.tests::batch-generator
                               :make #'lisptex.math.tests::random-case
                               :simplify #'lisptex.math.tests::simpler-cases :size 250)
                :trials 2))
      (sb-int:unencapsulate 'lisptex.math.tests::fresh-font-set 'fontlib))))

(defun pdf-page-agrees-p (lua items options)
  "Whether the PDF file of a page with ITEMS, which use font 7, equals that of luatex. LUA is the
table that defines the font."
  (let* ((table (fonts-from-lua 6 (format nil "assert(font.define(~a) == 7)" lua)))
         (lisptex.pdfbackend.tests::*extra-fonts*
           (list (list 7 (find-texfont table 7) (font-details table 7) lua))))
    (null (lisptex.pdfbackend.tests::run-difference
           (list options '() (lisptex.pdfbackend.tests::pdf-page items))))))

(define-test wide-fonts-in-pdf-files-agree
  :parent lisptex-fontlib-suite
  (loop for (format file name indices)
          in '((:opentype "lmroman10-regular.otf" "LMRoman10-Regular" (1 5 6 7 20 33))
               (:truetype "mpchessfont.ttf" "MPChess" (1 3 5 7 8)))
        for path = (kpsewhich file)
        do (if (null path)
               (skip "not installed" (true path))
               (true (pdf-page-agrees-p
                      (fourth (lisptex.pdfbackend.tests::wide-font 7 format path name indices))
                      (append (lisptex.pdfbackend.tests::text "BACE" 7)
                              (lisptex.pdfbackend.tests::text "Hello"))
                      '(:compress-level 0 :minor-version 7))))))

(define-test virtual-fonts-in-pdf-files-agree
  :parent lisptex-fontlib-suite
  (true (pdf-page-agrees-p
         "{ name = 'virtual', type = 'virtual', size = 655360, parameters = {},
  fonts = { { id = 1 }, { id = 2 } }, characters = {
  [65] = { width = 700000, height = 400000, commands = {
    { 'push' }, { 'right', 100000 }, { 'char', 66 }, { 'pop' }, { 'down', -65536 }, { 'font', 2 },
    { 'char', 67 }, { 'rule', 30000, 200000 } } },
  [66] = { width = 500000, commands = {
    { 'pdf', 'page', 'q 1 0 0 rg' }, { 'slot', 1, 68 }, { 'pdf', 'page', 'Q' }, { 'nop' },
    { 'pdf', 'direct', '% literal' }, { 'special', 'pdf: % special' } } } } }"
         (append (lisptex.pdfbackend.tests::text "ABBA" 7)
                 (lisptex.pdfbackend.tests::text "Hello"))
         '(:compress-level 0))))

(define-test every-library-function-gets-the-wrapper
  :parent lisptex-fontlib-suite
  (with-table (table state)
    (let ((calls 0))
      (flet ((counted (function)
               (lambda (state) (incf calls) (funcall (the function function) state))))
        (open-font-library table state :wrapper #'counted)
        (open-vf-library table state (constantly nil) :wrapper #'counted))
      (lua:lua-eval state "font.define { name = 'a', characters = { [65] = { width = 1 } } }
local n = 0 for i, f in font.each() do n = n + 1 end assert(n == 1)
assert(font.fonts[1].name == 'a')
for name, f in pairs(font) do if type(f) == 'function' then pcall(f) end end
for name, f in pairs(vf) do pcall(f) end")
      (is = (+ 5 (1- (length (library-function-names))) (length (vf-library-function-names)))
          calls))))

(define-test text-of-names
  :parent lisptex-fontlib-suite
  (dolist (octets '((97 195 169) (97 255 98) ()))
    (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
      (is equalp octets (encode-text (decode-text octets)))))
  (is string= "a" (decode-text (coerce '(97 0 98) '(simple-array (unsigned-byte 8) (*))))))
