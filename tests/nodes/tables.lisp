(in-package :lisptex.nodes.tests)

(defparameter *table-dump* "
local out = io.open('out.txt', 'w')
local function dump(tag, t)
  out:write(tag)
  if t then
    local keys = {}
    for k in pairs(t) do keys[#keys + 1] = k end
    table.sort(keys)
    for _, k in ipairs(keys) do out:write(' ', k, '=', t[k]) end
  else
    out:write(' nil')
  end
  out:write('\\n')
end
local function guarded(tag, f, ...)
  local ok, t = pcall(f, ...)
  dump(tag, ok and t or nil)
end
dump('types', node.types())
dump('whatsits', node.whatsits())
for i = -1, 60 do
  if i ~= 8 then guarded('fields ' .. i, node.fields, i) end
  dump('subtypes ' .. i, node.subtypes(i))
end
for i = -1, 60 do guarded('whatsit fields ' .. i, node.fields, 8, i) end
for name in io.lines('names') do
  dump('subtypes ' .. name, node.subtypes(name))
  dump('values ' .. name, node.values(name))
end
out:close()
")

(defun dump-line (tag table)
  (format nil "~a~:[ nil~;~:*~{ ~a~}~]" tag
          (loop for (key . name) in (sort (copy-list table) #'< :key #'car)
                collect (format nil "~d=~a" key name))))

(defun guarded (function &rest arguments)
  (handler-case (apply function arguments) (node-error () nil)))

(defun table-names ()
  (remove-duplicates
   (append (mapcar #'cdr (node-types)) (mapcar #'cdr (node-whatsits))
           '("list" "leader" "fill" "marginkern" "pdf_destination" "direction" "pdf_window"
             "color_stack" "pagestate" "directions" "nonsense"))
   :test #'string=))

(p:define-test tables-agree-with-luatex
  (let ((names (table-names)))
    (p:is equal
          (uiop:split-string
           (string-right-trim '(#\Newline)
                              (nth-value 1 (run-luatex "\\directlua{dofile('dump.lua')}"
                                                       "dump.lua" *table-dump*
                                                       "names" (format nil "~{~a~%~}" names))))
           :separator '(#\Newline))
          (append
           (list (dump-line "types" (node-types)) (dump-line "whatsits" (node-whatsits)))
           (loop for i from -1 to 60
                 unless (= i 8)
                   collect (dump-line (format nil "fields ~d" i) (guarded #'node-fields i))
                 collect (dump-line (format nil "subtypes ~d" i) (node-subtypes i)))
           (loop for i from -1 to 60
                 collect (dump-line (format nil "whatsit fields ~d" i)
                                    (guarded #'node-fields 8 i)))
           (loop for name in names
                 collect (dump-line (format nil "subtypes ~a" name) (node-subtypes name))
                 collect (dump-line (format nil "values ~a" name) (node-values name)))))))

(p:define-test every-reported-field-is-readable
  (flet ((check (node subtype)
           (loop for (nil . name) in (node-fields (node-id node) subtype)
                 for field = (find-field node name)
                 do (p:true field "field ~a of ~a" name node)
                    (when (field-reader field)
                      (p:finish (setf (node-field node name) (node-field node name))
                                "field ~a of ~a" name node)))))
    (loop for (id) in (node-types)
          unless (= id +whatsit+) do (check (new-node id) nil))
    (loop for (subtype) in (node-whatsits)
          do (check (new-node +whatsit+ subtype) subtype))))
