(in-package :lisptex.nodes.tests)

;;; A case is a list of operations on +SLOTS+ variables that hold nodes. After each operation both
;;; engines report its result, the attributes of every node, which nodes share a list, and how
;;; many nodes of each type exist.

(defconstant +slots+ 6)

(defparameter *slot-types*
  '("glyph" "glyph" "hlist" "hlist" "disc" "noad" "fraction" "margin_kern" "penalty" "unset"
    "glue_spec" "temp"))

(defun random-operation ()
  (flet ((slot () (random +slots+))
         (number () (random 5))
         (value () (pick 0 1 2 3 -5 100 +unused-attribute+)))
    (case (random 13)
      ((0 1 2) (list :new (slot) (nth (random (length *slot-types*)) *slot-types*)))
      ((3 4) (list :set (slot) (number) (value)))
      (5 (list :unset (slot) (number) (value)))
      (6 (list :has (slot) (number) (value)))
      ((7 8) (list :copy (slot) (slot)))
      (9 (list :register (number) (value)))
      (10 (pick (list :share (slot) (slot)) (list :current (slot)) (list :clear (slot))))
      (11 (list :flush (slot)))
      (12 (list :nest (slot) (slot))))))

(defun random-program ()
  (loop repeat (between 1 40) collect (random-operation)))

(defun simpler-operations (operation)
  (loop for argument in (rest operation)
        for i from 1
        append (and (integerp argument)
                    (loop for simpler in (simpler-integers argument)
                          when (or (>= simpler 0) (and (= i 3) (minusp argument)))
                            collect (append (subseq operation 0 i) (list simpler)
                                            (nthcdr (1+ i) operation))))))

(defun simpler-programs (program)
  (remove nil (append (shorter-lists program) (simpler-elements program #'simpler-operations))))

(defun nesting-field (type)
  (cdr (assoc type '(("hlist" . "head") ("disc" . "post") ("noad" . "nucleus")
                     ("fraction" . "num") ("margin_kern" . "glyph") ("glyph" . "components"))
              :test #'string=)))

(defun attribute-text (value)
  (if (= value +unused-attribute+) "nil" (format nil "~d" value)))

(defun set-or-unset (node number value)
  "What node.set_attribute does with the value that means unset."
  (if (= value +unused-attribute+)
      (unset-attribute node number value)
      (set-attribute node number value)))

(defstruct engine
  (slots (make-array +slots+ :initial-element nil))
  (registers (make-array 5 :initial-element +unused-attribute+))
  (base '()))

(defun register-pairs (engine)
  (loop for value across (engine-registers engine)
        for number from 0
        unless (= value +unused-attribute+) collect (cons number value)))

(defun perform (engine operation)
  "Run one operation and return the text of its result."
  (let ((slots (engine-slots engine)))
    (flet ((node (slot) (svref slots slot)))
      (or (destructuring-bind (name a &optional b (c +unused-attribute+)) operation
            (ecase name
              (:new (setf (svref slots a) (new-node (node-type-id b))) nil)
              (:set (when (node a) (set-or-unset (node a) b c)) nil)
              (:unset (when (node a) (attribute-text (unset-attribute (node a) b c))))
              (:has (when (node a) (attribute-text (has-attribute (node a) b c))))
              (:copy (when (node a) (setf (svref slots b) (copy-node (node a)))) nil)
              (:register
               (setf (svref (engine-registers engine) a) b
                     *attribute-source* (lambda () (register-pairs engine)))
               (invalidate-attribute-cache)
               nil)
              (:share
               (when (and (node a) (node b) (has-attributes-p (node a)) (has-attributes-p (node b)))
                 (assign-attributes (node a) (node-attr (node b))))
               nil)
              (:current
               (when (and (node a) (has-attributes-p (node a)))
                 (assign-attributes (node a) (current-attributes)))
               nil)
              (:clear
               (when (and (node a) (has-attributes-p (node a))) (assign-attributes (node a) nil))
               nil)
              (:flush (flush-node (node a)) (setf (svref slots a) nil) nil)
              (:nest
               (let ((field (and (node a) (nesting-field (node-type-name (node-id (node a)))))))
                 (when (and field (node b) (/= a b) (has-attributes-p (node b))
                            (null (node-field (node a) field)))
                   (setf (node-field (node a) field) (node b)
                         (svref slots b) nil)))
               nil)))
          "-"))))

(defun usage-difference (usage base)
  (loop for (name . count) in usage
        for change = (- count (or (cdr (assoc name base :test #'string=)) 0))
        unless (zerop change) collect (format nil "~d ~a" change name)))

(defun observe (engine)
  (let ((lists '()))
    (with-output-to-string (s)
      (loop for node across (engine-slots engine)
            for attributes = (and node (node-attr node))
            do (cond ((null node) (write-string " ." s))
                     ((null attributes) (format s " ~a" (node-type-name (node-id node))))
                     (t
                      (unless (member attributes lists)
                        (setf lists (append lists (list attributes))))
                      (format s " ~a@~d{~{~a~^,~}}" (node-type-name (node-id node))
                              (1+ (position attributes lists))
                              (loop for (number . value) in (attribute-pairs attributes)
                                    collect (format nil "~d=~d" number value))))))
      (format s " | ~{~a~^, ~}" (usage-difference (node-usage) (engine-base engine))))))

(defun program-report (engine program)
  (loop for operation in program
        for result = (perform engine operation)
        collect (format nil "~a~a" result (observe engine))))

(defparameter *attribute-driver* "
local out = io.open('out.txt', 'w')
local unused = -0x7FFFFFFF
local names = node.types()
local nesting = { hlist = 'head', disc = 'post', noad = 'nucleus', fraction = 'num',
                  margin_kern = 'glyph', glyph = 'components' }
local slots, direct = {}, node.direct
local ops = {}
local function text(v) return v and string.format('%d', v) or 'nil' end
local function name(n) return names[n.id] end
local function attributed(n) return n.id <= 29 and n.id ~= 15 end
function ops.new(a, b) slots[a] = node.new(b) end
function ops.set(a, b, c) if slots[a] then node.set_attribute(slots[a], b, c) end end
function ops.unset(a, b, c) if slots[a] then return text(node.unset_attribute(slots[a], b, c)) end end
function ops.has(a, b, c) if slots[a] then return text(node.has_attribute(slots[a], b, c)) end end
function ops.copy(a, b) if slots[a] then slots[b] = node.copy(slots[a]) end end
function ops.register(a, b) tex.setattribute(a, b) end
function ops.share(a, b)
  if slots[a] and slots[b] and attributed(slots[a]) and attributed(slots[b]) then
    slots[a].attr = slots[b].attr
  end
end
function ops.current(a)
  if slots[a] and attributed(slots[a]) then slots[a].attr = node.current_attr() end
end
function ops.clear(a) if slots[a] and attributed(slots[a]) then slots[a].attr = nil end end
function ops.flush(a) if slots[a] then node.flush_node(slots[a]) slots[a] = nil end end
function ops.nest(a, b)
  local field = slots[a] and nesting[name(slots[a])]
  if field and slots[b] and a ~= b and attributed(slots[b]) and not slots[a][field] then
    slots[a][field] = slots[b]
    slots[b] = nil
  end
end
local function usage()
  local counts, order = {}, {}
  for count, kind in status.node_mem_usage:gmatch('(%d+) ([%w_]+)') do
    counts[kind] = tonumber(count)
    order[#order + 1] = kind
  end
  return counts, order
end
local base = usage()
local function observe()
  local seen, count = {}, 0
  for i = 0, 5 do
    local n = slots[i]
    if not n then out:write(' .') else
      local list = attributed(n) and n.attr
      out:write(' ', name(n))
      if list then
        local key = direct.todirect(list)
        if not seen[key] then count = count + 1 seen[key] = count end
        local pairs_, at = {}, list.next
        while at do pairs_[#pairs_ + 1] = at.number .. '=' .. at.value at = at.next end
        out:write('@', seen[key], '{', table.concat(pairs_, ','), '}')
      end
    end
  end
  local counts, order = usage()
  local changes = {}
  for _, kind in ipairs(order) do
    local change = counts[kind] - (base[kind] or 0)
    if change ~= 0 then changes[#changes + 1] = change .. ' ' .. kind end
  end
  out:write(' | ', table.concat(changes, ', '), '\\n')
end
for line in io.lines('programs') do
  if line == 'program' then out:write(line, '\\n') else
    local words = {}
    for word in line:gmatch('%S+') do words[#words + 1] = math.tointeger(tonumber(word)) or word end
    out:write(ops[words[1]](words[2], words[3], words[4]) or '-')
    observe()
  end
end
out:close()
")

(defun luatex-reports (programs)
  "The lines each program wrote."
  (let ((lines (rest (uiop:split-string
                      (string-right-trim
                       '(#\Newline)
                       (nth-value 1 (run-luatex "\\directlua{dofile('driver.lua')}"
                                                "driver.lua" *attribute-driver*
                                                "programs"
                                                (format nil "~:{program~%~@{~{~(~a~)~^ ~}~%~}~}"
                                                        programs))))
                      :separator '(#\Newline)))))
    (loop while lines
          collect (loop until (or (null lines) (string= (first lines) "program"))
                        collect (pop lines))
          do (pop lines))))

(defun attribute-histories-agree-p (programs)
  "The state goes on from one program to the next, as it does in the reference."
  (let ((*attribute-source* nil) (engine (make-engine)))
    (reset-node-usage)
    (invalidate-attribute-cache)
    (every-result-right-p (lambda (program theirs)
                            (let* ((ours (program-report engine program))
                                   (at (mismatch theirs ours :test #'equal)))
                              (when at
                                (list :case program :luatex (nth at theirs) :lisptex (nth at ours)))))
                          programs (luatex-reports programs))))

(p:define-test attributes-copies-and-flushes-agree-with-luatex
  (agrees #'attribute-histories-agree-p
          (make-instance 'batch-generator :make #'random-program :simplify #'simpler-programs
                                          :size 60)
          :trials (trials)))

;;; Copying and flushing whole trees

(defun tree-usage-report (tree)
  "Usage after building, copying and flushing TREE."
  (let* ((original (build-tree tree)) (built (node-usage-string))
         (copy (copy-node original)) (copied (node-usage-string)))
    (flush-node original)
    (let ((left (node-usage-string)))
      (flush-node copy)
      (list built copied left (node-usage-string)))))

(defparameter *tree-driver* "
local out = io.open('out.txt', 'w')
function N(kind, subtype, ...)
  local n = node.new(kind, subtype)
  local arguments = { ... }
  for i = 1, select('#', ...), 2 do n[arguments[i]] = arguments[i + 1] end
  return n
end
local base = status.node_mem_usage
assert(base == '1 dir', base)
local function report()
  local usage = ', ' .. status.node_mem_usage
  usage = usage:gsub(', (%d+) dir', function(n)
    return n == '1' and '' or ', ' .. math.tointeger(n - 1) .. ' dir'
  end)
  out:write(usage:sub(3), '\\n')
end
for chunk in io.lines('chunks') do
  local original = assert(load('return ' .. chunk))()
  report()
  local copy = node.copy(original)
  report()
  node.flush_node(original)
  report()
  node.flush_node(copy)
  report()
end
out:close()
")

(defun tree-usage-agrees-p (trees)
  (let* ((text (nth-value 1 (run-luatex
                             (format nil "~a\\directlua{dofile('builders.lua') dofile('driver.lua')}"
                                     *font-setup*)
                             "builders.lua" *lua-builders* "driver.lua" *tree-driver*
                             "chunks" (with-output-to-string (s)
                                        (dolist (tree trees)
                                          (lua-tree tree s)
                                          (terpri s))))))
         (lines (butlast (uiop:split-string text :separator '(#\Newline))))
         (*attribute-source* nil))
    (reset-node-usage)
    (every-result-right-p (same-as-luatex #'tree-usage-report)
                          trees
                          (loop while lines
                                collect (loop repeat 4 while lines collect (pop lines))))))

(defun flushable-tree-p (tree)
  "A user whatsit without a known value type is an error when flushed."
  (and (well-formed-p tree)
       (not (and (string= (first tree) "whatsit") (= (second tree) 9)
                 (member (tree-field tree "type") '(nil 0))))
       (every (lambda (field) (or (not (consp (cdr field)))
                                  (every #'flushable-tree-p (cddr field))))
              (cddr tree))))

(defun random-flushable-tree ()
  (loop for tree = (random-tree (nth (random (length *horizontal*)) *horizontal*) 5)
        when (flushable-tree-p tree) return tree))

(defun flushable-trees (size)
  (make-instance 'batch-generator
                 :make #'random-flushable-tree
                 :simplify (lambda (tree) (remove-if-not #'flushable-tree-p (simpler-trees tree)))
                 :size size))

(p:define-test copying-and-flushing-trees-leaves-the-same-nodes-as-luatex
  (agrees #'tree-usage-agrees-p (flushable-trees 250) :trials (trials)))

(defun copy-display-difference (tree)
  (let* ((*attribute-source* nil)
         (node (build-tree tree))
         (copy (copy-node node)))
    (flet ((shown (node) (logged-box node :depth 100 :breadth 1000)))
      (let ((original (shown node)) (before (shown copy)))
        (flush-node node)
        (let ((after (shown copy)))
          (unless (and (string= original before) (string= original after))
            (list :case tree :original original :copy before :after-the-flush after)))))))

(p:define-test copies-are-displayed-like-their-originals
  (agrees (lambda (trees) (every-case-right-p #'copy-display-difference trees))
          (flushable-trees 2000)))
