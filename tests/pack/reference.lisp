(in-package :lisptex.pack.tests)

;;; Running cases here and in LuaTeX. Both give one line of text per case, with the results of the
;;; operation and all its nodes, and what they wrote to the log.

(defclass report-printer (log-printer) ())

(defmethod put-fresh-line ((printer report-printer))
  (when (plusp (log-offset printer)) (put-line-break printer)))

(defparameter *font-sources*
  '((1 "cmr10" 655360 0 0 0) (2 "cmr10" 786432 30 20 5) (3 "cmex10" 655360 50 0 10)
    (4 "cmr10" 478413 0 45 1))
  "Number, file, size and expansion limits.")

(defparameter *font-names*
  '((0 "nullfont" "nullfont" 0 0) (1 "cmr10" "fa" 655360 655360) (2 "cmr10" "fb" 786432 655360)
    (3 "cmex10" "fc" 655360 655360) (4 "cmr10" "fd" 478413 655360)))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence octets s)
      octets)))

(defun font-codes (font)
  "The character codes set for FONT, as (char expansion left right)."
  (unless (= font 1)
    (loop for char below 128
          unless (zerop (mod char 5))
            collect (list char (mod (* char 137 font) 1400) (mod (* char 71 font) 300)
                          (- (mod (* char 53) 400) 100)))))

(defun tfm-path (name)
  (string-trim '(#\Newline)
               (uiop:run-program (list "kpsewhich" (format nil "~a.tfm" name)) :output :string)))

(defun load-fonts ()
  (let ((table (make-instance 'font-table)))
    (loop for (number name size stretch shrink step) in *font-sources*
          do (add-font table number
                       (fonts:load-tfm (read-octets (tfm-path name)) :name name :size size))
             (unless (zerop step) (set-font-expansion table number stretch shrink step))
             (loop for (char expansion left right) in (font-codes number)
                   do (set-char-expansion table number char expansion)
                      (set-char-protrusion table number char :left left)
                      (set-char-protrusion table number char :right right)))
    table))

(defvar *font-table* nil)

(defun font-setup ()
  (with-output-to-string (s)
    (loop for (number name size stretch shrink step) in *font-sources*
          for identifier = (second (rest (assoc number *font-names*)))
          do (format s "\\font\\~a=~a at ~dsp~%" identifier name size)
             (unless (zerop step)
               (format s "\\expandglyphsinfont\\~a ~d ~d ~d~%" identifier stretch shrink step))
             (loop for (char expansion left right) in (font-codes number)
                   do (format s "\\efcode\\~a ~d=~d \\lpcode\\~a ~d=~d \\rpcode\\~a ~d=~d~%"
                              identifier char expansion identifier char left
                              identifier char right)))))

(defparameter *dumped-fields*
  '((:hlist "width" "height" "depth" "shift" "direction" "glue_order" "glue_sign" "glue_set"
     "head")
    (:vlist "width" "height" "depth" "shift" "direction" "glue_order" "glue_sign" "glue_set"
     "head")
    (:unset "width" "height" "depth")
    (:rule "width" "height" "depth" "direction")
    (:glyph "font" "char" "expansion_factor")
    (:glue "width" "stretch" "shrink" "stretch_order" "shrink_order" "leader")
    (:math "surround" "width" "stretch" "shrink" "stretch_order" "shrink_order")
    (:kern "kern" "expansion_factor")
    (:margin_kern "width" "glyph")
    (:disc "pre" "post" "replace")
    (:dir "direction")
    (:ins "height" "head")
    (:adjust "head")))

(defparameter *driver* "
local chunk = run_chunks('chunks')
local out = io.open('out.txt', 'w')
local current, notes
local function dump(n, parts)
  parts[#parts + 1] = '['
  while n do
    local kind = node.type(n.id)
    parts[#parts + 1] = kind .. ':' .. (n.subtype or 0)
    for _, field in ipairs(FIELDS[kind] or {}) do
      local value = n[field]
      if type(value) == 'userdata' then dump(value, parts)
      elseif field == 'glue_set' then
        parts[#parts + 1] = string.unpack('<i4', string.pack('<f', value))
      else parts[#parts + 1] = string.format('%d', value or -1) end
    end
    n = n.next
  end
  parts[#parts + 1] = ']'
end
local function hook(mode)
  if mode == 0 then return nil elseif mode == 3 then return false end
  return function(kind, amount, box, first, last)
    notes[#notes + 1] = table.concat({ kind, amount, node.type(box.id), first }, ' ')
    if mode == 2 then
      local rule = node.new('rule')
      rule.width = 77
      return rule
    end
  end
end
local parameters = { 'hbadness', 'hfuzz', 'vbadness', 'vfuzz', 'overfullrule', 'boxmaxdepth',
  'adjustspacing', 'mathsurroundmode', 'glyphdimensionsmode', 'showboxdepth', 'showboxbreadth' }
callback.register('ligaturing', function() end)
callback.register('kerning', function() end)
function start(i)
  local case = chunk(i)
  current, notes = case, {}
  for _, name in ipairs(parameters) do tex[name] = case[name] end
  callback.register('hpack_quality', hook(case.hook))
  callback.register('vpack_quality', hook(case.hook))
  texio.write_nl('log', '<<CASE>>')
end
function finish(...)
  texio.write_nl('log', '<<DONE>>')
  callback.register('hpack_quality', nil)
  callback.register('vpack_quality', nil)
  local parts = { tex.inputlineno }
  for _, value in ipairs { ... } do
    if type(value) == 'userdata' then dump(value, parts)
    else parts[#parts + 1] = string.format('%d', value) end
  end
  for _, note in ipairs(notes) do parts[#parts + 1] = note end
  out:write(table.concat(parts, ' '), '\\n')
  out:flush()
end
local function nth(n, count)
  while n and count > 0 do n, count = n.next, count - 1 end
  return n
end
function run(i)
  start(i)
  local case = current
  local list, direction = case.list, case.direction
  if direction < 0 then direction = nil end
  if case.operation == 'dimensions' then
    local stop = nth(list, case['end'])
    local w, h, d
    if direction then
      w, h, d = node.dimensions(case.ratio / 1024, case.sign, case.order, list, stop, direction)
    else
      w, h, d = node.dimensions(case.ratio / 1024, case.sign, case.order, list, stop)
    end
    return finish(w, h, d, list)
  end
  local pack = case.operation == 'vpack' and node.vpack or node.hpack
  local box, badness
  if direction then
    box, badness = pack(list, case.size, case.mode, DIRECTIONS[direction])
  else
    box, badness = pack(list, case.size, case.mode)
  end
  if case.operation == 'range' then
    local first = nth(box.head, case.first) or box.head
    local stop = nth(first, case['end'])
    local w, h, d
    if stop then w, h, d = node.rangedimensions(box, first, stop)
    else w, h, d = node.rangedimensions(box, first) end
    return finish(badness, w, h, d, box)
  end
  finish(badness, box)
end
function write_list() node.write(current.list) end
DIRECTIONS = { [0] = 'TLT', 'TRT', 'LTL', 'RTT' }
")

(defun lua-name (keyword) (substitute #\_ #\- (string-downcase keyword)))

(defun case-chunk (case)
  (with-output-to-string (s)
    (format s "return {operation='~a',mode='~a',list=L{" (lua-name (getf case :operation))
            (lua-name (setting case :mode)))
    (dolist (tree (getf case :list)) (lua-tree tree s) (write-string "," s))
    (write-string "}" s)
    (loop for key in *defaults* by #'cddr
          unless (eq key :mode)
            do (format s ",['~a']=~d" (lua-name key) (setting case key)))
    (write-string "}" s)))

(defun case-line (case number)
  "The line of TeX that runs CASE."
  (flet ((made (name)
           (format nil "\\~a bdir ~d ~a ~dsp{\\directlua{write_list()}}" name
                   (setting case :direction)
                   (if (eq (setting case :mode) :exactly) "to" "spread")
                   (setting case :size))))
    (let ((operation (getf case :operation)))
      (ecase operation
        ((:hpack :vpack :range :dimensions)
         (format nil "\\textdirection~d \\bodydirection~d \\directlua{run(~d)}"
                 (setting case :textdirection) (setting case :bodydirection) number))
        (:hbox (format nil "\\directlua{start(~d)}\\setbox0\\vbox{~a}~
                            \\directlua{finish(tex.box[0].head)}"
                       number (made "hbox")))
        ((:vbox :vtop)
         (format nil "\\directlua{start(~d)}\\setbox0~a\\directlua{finish(\\the\\badness,tex.box[0])}"
                 number (made (lua-name operation))))))))

(defun segments (log)
  (loop with start = 0
        for from = (search "<<CASE>>" log :start2 start)
        for to = (and from (search "<<DONE>>" log :start2 from))
        while to
        collect (subseq log (+ from 8) to)
        do (setf start to)))

(defun luatex-results (cases)
  "For each case its line of results and its log."
  (multiple-value-bind (log out)
      (run-luatex
       (format nil "\\input fonts.tex~%\\directlua{dofile('builders.lua') dofile('fields.lua') ~
                    dofile('driver.lua')}~%~{~a~%~}"
               (loop for case in cases for i from 1 collect (case-line case i)))
       "fonts.tex" (font-setup)
       "builders.lua" *lua-builders*
       "fields.lua" (format nil "FIELDS = {~:{~(~a~) = {~@{'~a'~^, ~}},~%~}}" *dumped-fields*)
       "driver.lua" *driver*
       "chunks" (format nil "~{~a~%~}" (mapcar #'case-chunk cases)))
    (let ((lines (remove "" (uiop:split-string (or out "") :separator '(#\Newline))
                         :test #'string=)))
      (loop for nil in cases
            for line = (pop lines)
            for texts = (segments log) then (rest texts)
            collect (list line (first texts))))))

(defun dump (value stream)
  (cond ((integerp value) (format stream " ~d" value))
        ((stringp value) (format stream " ~a" value))
        (t
         (write-string " [" stream)
         (do-nodes (node value)
           (let ((kind (node-type-name (node-id node))))
             (format stream " ~a:~d" kind (node-subtype node))
             (dolist (field (rest (assoc kind *dumped-fields* :test #'string-equal)))
               (let ((value (node-field node (if (string= field "direction") "dir" field))))
                 (etypecase value
                   (null (write-string " -1" stream))
                   (integer (format stream " ~d" value))
                   (single-float
                    (format stream " ~d" (sb-kernel:single-float-bits value)))
                   (node (dump value stream)))))))
         (write-string " ]" stream))))

(defvar *notes* '())

(defun quality-hook (mode)
  (ecase mode
    (0 nil)
    (3 :disabled)
    ((1 2)
     (lambda (kind amount box first line)
       (declare (ignore line))
       (push (format nil "~(~a~) ~d ~a ~d" kind amount (node-type-name (node-id box)) first)
             *notes*)
       (when (= mode 2)
         (let ((rule (new-rule))) (setf (rule-width rule) 77) rule))))))

(defun case-packer (case &optional (line 0))
  (flet ((value (key) (setting case key)))
    (make-packer
     :fonts (or *font-table* (setf *font-table* (load-fonts)))
     :printer (make-instance 'report-printer :depth (value :showboxdepth)
                                             :breadth (value :showboxbreadth))
     :line line
     :hbadness (value :hbadness) :hfuzz (value :hfuzz)
     :vbadness (value :vbadness) :vfuzz (value :vfuzz)
     :overfull-rule (value :overfullrule) :box-max-depth (value :boxmaxdepth)
     :adjust-spacing (value :adjustspacing) :math-surround-mode (value :mathsurroundmode)
     :glyph-dimensions-mode (value :glyphdimensionsmode)
     :text-direction (value :textdirection) :body-direction (value :bodydirection)
     :hpack-quality (quality-hook (value :hook)) :vpack-quality (quality-hook (value :hook)))))

(defun build-list (case)
  (build-value (cons :list (getf case :list))))

(defun pack-case (packer case vertical)
  (funcall (if vertical #'vpack #'hpack) packer (build-list case)
           :size (setting case :size) :mode (setting case :mode)
           :direction (setting case :direction)))

(defun nth-node (node count)
  (loop repeat count while node do (setf node (node-next node)))
  node)

(defun under-construction (list)
  (let ((head (new-node +temp+)))
    (setf (node-next head) list)
    head))

(defun run-hbox (packer case)
  "What \\hbox adds to a vertical list."
  (let* ((head (under-construction (build-list case)))
         (after (new-node +temp+)) (before (new-node +temp+)))
    (setf (packer-adjust-tail packer) after
          (packer-pre-adjust-tail packer) before)
    (let ((box (package-hbox packer head (tail-of-list head)
                             :size (setting case :size) :mode (setting case :mode)
                             :direction (setting case :direction))))
      (setf (node-next (packer-pre-adjust-tail packer)) box
            (node-next box) (node-next after))
      (node-next before))))

(defun case-values (packer case)
  (ecase (getf case :operation)
    (:hpack (let ((box (pack-case packer case nil))) (list (packer-last-badness packer) box)))
    (:vpack (let ((box (pack-case packer case t))) (list (packer-last-badness packer) box)))
    (:range
     (let* ((box (pack-case packer case nil))
            (badness (packer-last-badness packer))
            (first (or (nth-node (box-list box) (setting case :first)) (box-list box))))
       (multiple-value-bind (w h d)
           (range-sizes packer box first (nth-node first (setting case :end)))
         (list badness w h d box))))
    (:dimensions
     (let ((list (build-list case)))
       (multiple-value-bind (w h d)
           (natural-sizes packer list (nth-node list (setting case :end))
                          :ratio (coerce (/ (setting case :ratio) 1024) 'single-float)
                          :sign (setting case :sign) :order (setting case :order)
                          :direction (setting case :direction))
         (list w h d list))))
    (:hbox (list (run-hbox packer case)))
    ((:vbox :vtop)
     (let ((box (funcall (if (eq (getf case :operation) :vtop) #'package-vtop #'package-vbox)
                         packer (under-construction (build-list case))
                         :size (setting case :size) :mode (setting case :mode)
                         :direction (setting case :direction))))
       (list (packer-last-badness packer) box)))))

(defun print-warning (printer message)
  "LuaTeX's normal_warning for the tag nodes."
  (put-line-break printer)
  (put-text printer (format nil "warning  (nodes): ~a" message))
  (put-line-break printer))

(defun our-result (case line)
  (let* ((*notes* '()) (*fonts* *font-names*)
         (packer (case-packer case line))
         (printer (packer-printer packer)))
    (setf (log-offset printer) 8)
    (let ((values (handler-bind ((node-warning (lambda (warning)
                                                 (print-warning printer warning)
                                                 (muffle-warning warning))))
                    (case-values packer case))))
      (put-fresh-line printer)
      (list (with-output-to-string (s)
              (format s "~d" line)
              (dolist (value (append values (reverse *notes*))) (dump value s)))
            (get-output-stream-string (log-octets printer))))))

(defun first-line-number (text)
  (if text (or (parse-integer text :junk-allowed t) 0) 0))

(defun shows-minimum-integer-p (result)
  "LuaTeX prints -2^31 as --32768.0; the arithmetic module cannot print it."
  (and (second result) (search "--32768.0" (second result))))

(defun cases-agree-p (cases)
  (every-result-right-p (lambda (case theirs)
                          (unless (shows-minimum-integer-p theirs)
                            (let ((ours (our-result case (first-line-number (first theirs)))))
                              (unless (equal ours theirs)
                                (list :case case :luatex theirs :lisptex ours)))))
                        cases (luatex-results cases)))
