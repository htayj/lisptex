(in-package :lisptex.math.tests)

;;; Running cases here and in LuaTeX. Both give one line per case with every node of the
;;; resulting hlist, and the errors reported on the way.

(defparameter *dumped-fields*
  '((:hlist "width" "height" "depth" "shift" "direction" "glue_order" "glue_sign" "glue_set"
     "head")
    (:vlist "width" "height" "depth" "shift" "direction" "glue_order" "glue_sign" "glue_set"
     "head")
    (:rule "width" "height" "depth" "direction" "index" "transform")
    (:glyph "font" "char")
    (:glue "width" "stretch" "shrink" "stretch_order" "shrink_order")
    (:math "surround" "width" "stretch" "shrink" "stretch_order" "shrink_order")
    (:kern "kern")
    (:penalty "penalty")))

(defparameter *driver* "
local chunk = run_chunks('chunks')
local out = io.open('out.txt', 'w')
STYLES = { [0] = 'display', 'crampeddisplay', 'text', 'crampedtext', 'script', 'crampedscript',
  'scriptscript', 'crampedscriptscript' }
function N(kind, subtype, ...)
  local n = node.new(kind, subtype)
  local arguments = { ... }
  for i = 1, select('#', ...), 2 do n[arguments[i]] = arguments[i + 1] end
  return n
end
function L(nodes)
  for i = 2, #nodes do nodes[i - 1].next = nodes[i] nodes[i].prev = nodes[i - 1] end
  return nodes[1]
end
function dump(n, parts)
  parts[#parts + 1] = '['
  while n do
    local kind = node.type(n.id)
    parts[#parts + 1] = kind .. ':' .. n.subtype
    for _, field in ipairs(FIELDS[kind] or {}) do
      local value = n[field]
      if type(value) == 'userdata' then dump(value, parts)
      elseif field == 'glue_set' then
        parts[#parts + 1] = string.unpack('<i4', string.pack('<f', value))
      else parts[#parts + 1] = string.format('%d', value or -1) end
    end
    if ATTRIBUTES then
      local a = n.attr
      if a then
        local entries = {}
        a = a.next
        while a do
          entries[#entries + 1] = a.number .. '=' .. a.value
          a = a.next
        end
        parts[#parts + 1] = '{' .. table.concat(entries, ',') .. '}'
      end
    end
    n = n.next
  end
  parts[#parts + 1] = ']'
end
function write_result(list)
  local parts = {}
  if list then dump(list, parts) else parts[1] = '[ ]' end
  out:write((table.concat(parts, ' '):gsub('%[ %]', '[]')), '\\n')
  out:flush()
end
function run(i)
  local case = chunk(i)
  texio.write_nl('log', '<<CASE>>')
  local list = node.mlist_to_hlist(case.list, STYLES[case.style], case.penalties)
  texio.write_nl('log', '<<DONE>>')
  write_result(list)
  if list then node.flush_list(list) end
end
")

(defparameter *style-commands*
  #("displaystyle" "crampeddisplaystyle" "textstyle" "crampedtextstyle" "scriptstyle"
    "crampedscriptstyle" "scriptscriptstyle" "crampedscriptscriptstyle"))

(defun parameter-assignment (key style value)
  (format nil "\\Umath~a\\~a=~a " (math-parameter-name (math-parameter-code key))
          (svref *style-commands* style)
          (etypecase value
            (integer (if (eq key :radical-degree-raise)
                         (format nil "~d" value)
                         (format nil "~dsp" value)))
            (keyword (format nil "\\~(~a~)muskip" value))
            (cons (destructuring-bind (width stretch shrink stretch-order shrink-order) value
                    (flet ((amount (n order)
                             (format nil "~d~a" n
                                     (svref #("mu" "fi" "fil" "fill" "filll") order))))
                      (format nil "~dmu plus ~a minus ~a\\relax" width
                              (amount stretch stretch-order) (amount shrink shrink-order))))))))

(defun case-assignments (case)
  "TeX source for the settings of CASE."
  (with-output-to-string (s)
    (loop for (family size font) in (getf case :families)
          do (format s "\\~a~d=\\~a " (svref *size-commands* size) family
                     (font-command font)))
    (loop for (key style value) in (getf case :parameters)
          do (write-string (parameter-assignment key style value) s))
    (loop for (name . value) in (getf case :integers)
          do (format s "\\~a=~d~:[~;sp~] " name value
                     (member name *dimension-names* :test #'string=)))))

(defun case-chunk (case)
  (with-output-to-string (s)
    (format s "return {style=~d,penalties=~:[false~;true~],list=L{" (getf case :style)
            (getf case :penalties))
    (dolist (tree (getf case :mlist)) (lua-tree tree s) (write-string "," s))
    (write-string "}}" s)))

(defun case-line (case number)
  (format nil "\\begingroup ~a\\directlua{run(~d)}\\endgroup\\noindent\\par"
          (case-assignments case) number))

(defun segments (log)
  (loop with start = 0
        for from = (search "<<CASE>>" log :start2 start)
        for to = (and from (search "<<DONE>>" log :start2 from))
        while to
        collect (subseq log (+ from 8) to)
        do (setf start to)))

(defun error-lines (text)
  "The messages of the errors in a piece of a log, each cut at the width of a log line."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        when (and (> (length line) 2) (string= "! " line :end2 2))
          collect (cut-message (subseq line 2))))

(defun cut-message (message)
  (subseq message 0 (min 60 (length message))))

(defvar *attributes* nil "Whether the dumps show attribute lists.")

(defparameter *reference-seconds* 120)
(defparameter *reference-kilobytes* 2000000)

(defun run-reference (tex &rest files)
  "RUN-LUATEX of the nodes tests, with a time limit and a memory limit on LuaTeX. Return the
log, the text of out.txt, and whether LuaTeX ran out of time."
  (lisptex.nodes.tests::with-scratch (directory)
    (flet ((path (name) (merge-pathnames name directory))
           (text (name)
             (let ((path (merge-pathnames name directory)))
               (and (probe-file path) (lisptex.nodes.tests::read-octet-text path)))))
      (lisptex.nodes.tests::write-octet-text lisptex.nodes.tests::*prelude* (path "prelude.lua"))
      (loop for (name content) on files by #'cddr
            do (lisptex.nodes.tests::write-octet-text content (path name)))
      (lisptex.nodes.tests::write-octet-text
       (format nil "~a~a~%\\end~%" lisptex.nodes.tests::*preamble* tex) (path "oracle.tex"))
      (multiple-value-bind (output error-output status)
          (uiop:run-program
           (list "bash" "-c"
                 (format nil "ulimit -v ~d; exec timeout -s KILL ~d ~a --ini --interaction=batchmode oracle.tex"
                         *reference-kilobytes* *reference-seconds*
                         (namestring (lisptex.nodes.tests::luatex-path))))
           :directory directory :output nil :ignore-error-status t)
        (declare (ignore output error-output))
        (values (or (text "oracle.log") "") (text "out.txt") (eql status 137))))))

(defun luatex-results (cases &key (setup (plain-setup)) (line #'case-line)
                               (chunk #'case-chunk))
  "For each case the dump of its result and the errors in its log. LuaTeX stops at the hundredth
error of a paragraph: such a case gets :GAVE-UP, and those after it come from a new run."
  (multiple-value-bind (log out timed-out)
      (run-reference
       (format nil "\\input setup.tex~%\\directlua{dofile('fields.lua') dofile('driver.lua')}~%~
                    ~{~a~%~}"
               (loop for case in cases for i from 1 collect (funcall line case i)))
       "setup.tex" setup
       "fonts.lua" (table-fonts-lua)
       "fields.lua" (format nil "ATTRIBUTES = ~:[false~;true~]~%FIELDS = {~:{~(~a~) = {~@{'~a'~^, ~}},~%~}}"
                            *attributes* *dumped-fields*)
       "driver.lua" *driver*
       "chunks" (format nil "~{~a~%~}" (mapcar chunk cases)))
    (let* ((lines (butlast (uiop:split-string (or out "") :separator '(#\Newline))))
           (texts (segments log))
           (done (length lines)))
      (append (loop repeat done
                    collect (list (pop lines) (error-lines (or (pop texts) ""))))
              (cond ((>= done (length cases)) '())
                    ((search "100 errors" log)
                     (cons (list :gave-up nil)
                           (and (nthcdr (1+ done) cases)
                                (luatex-results (nthcdr (1+ done) cases) :setup setup :line line
                                                                         :chunk chunk))))
                    (t (loop repeat (- (length cases) done)
                             collect (list (if timed-out :timeout :missing) nil))))))))

(defun dump (list stream)
  (cond ((null list) (write-string "[]" stream))
        (t
         (write-string "[" stream)
         (do-nodes (node list)
           (let ((kind (node-type-name (node-id node))))
             (format stream " ~a:~d" kind (node-subtype node))
             (dolist (field (rest (assoc kind *dumped-fields* :test #'string-equal)))
               (let ((value (node-field node (if (string= field "direction") "dir" field))))
                 (etypecase value
                   (null (if (string= field "head")
                             (write-string " -1" stream)
                             (write-string " -1" stream)))
                   (integer (format stream " ~d" value))
                   (single-float (format stream " ~d" (signed-float-bits value)))
                   (node (write-string " " stream) (dump value stream)))))
             (when (and *attributes* (node-attr node))
               (format stream " {~{~a~^,~}}"
                       (loop for (number . value) in (attribute-pairs (node-attr node))
                             collect (format nil "~d=~d" number value))))))
         (write-string " ]" stream))))

(defun signed-float-bits (value)
  (sb-kernel:single-float-bits value))

(defun apply-settings (state case)
  (loop for (family size font) in (getf case :families)
        do (setf (family-font state family size) font))
  (loop for (key style value) in (getf case :parameters)
        do (setf (math-parameter state key style)
                 (etypecase value
                   (integer value)
                   (keyword (copy-node (ecase value
                                         (:thin (math-state-thin-mu-skip state))
                                         (:med (math-state-med-mu-skip state))
                                         (:thick (math-state-thick-mu-skip state)))))
                   (cons (destructuring-bind (width stretch shrink stretch-order shrink-order)
                             value
                           (mu-spec (* width 65536) (* stretch 65536) (* shrink 65536)
                                    stretch-order shrink-order))))))
  (loop for (name . value) in (getf case :integers)
        do (set-integer state name value)))

(defmacro with-collected-errors ((state errors) &body body)
  `(let ((,errors '()))
     (setf (math-state-error-hook ,state)
           (lambda (message help)
             (declare (ignore help))
             (push (cut-message (format nil "~a." message)) ,errors)))
     ,@body))

(defun our-result (case &key (state (plain-state)))
  (apply-settings state case)
  (recall-last-character state)
  (with-collected-errors (state errors)
    (let ((list (unwind-protect
                     (mlist-to-hlist state (build-value (cons :list (getf case :mlist)))
                                     (getf case :style) (getf case :penalties))
                  (note-last-character state))))
      (prog1 (list (with-output-to-string (s) (dump list s))
                   (reverse errors))
        (flush-node-list list)))))

(defun cases-agree-p (cases &rest arguments)
  (with-fresh-fonts
    (all-cases-agree-p cases arguments)))

(defun all-cases-agree-p (cases arguments)
  (loop for case in cases
        for theirs in (apply #'luatex-results cases arguments)
        always (let ((ours (handler-case (our-result case)
                             (error (e) (list (format nil "~a" e) nil)))))
                 (or (if (eq (first theirs) :gave-up)
                         (when (>= (length (second ours)) 100)
                           (start-new-run)
                           t)
                         (equal ours theirs))
                     (progn (setf *difference* (list :case case :luatex theirs :lisptex ours))
                            nil)))))
