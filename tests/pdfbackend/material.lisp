(in-package :lisptex.pdfbackend.tests)

;;; Pages are the box trees of lisptex-shipout/tests. A whatsit of the PDF back end is in them as a
;;; special whose text starts with @ and has its fields separated by bars, so that generation,
;;; packing, shrinking and serialization all stay as they are. Before shipping, both sides replace
;;; these specials by the nodes they name.

(defun marker (kind &rest fields)
  (list :special (format nil "@~a~{|~a~}" kind fields)))

(defun split-fields (text)
  (loop for start = 0 then (1+ end)
        for end = (position #\| text :start start)
        collect (subseq text start end)
        while end))

(defun marker-fields (node)
  "The fields of the marker NODE, or NIL if it is another node."
  (and (nodes:whatsit-p node)
       (= (nodes:node-subtype node) nodes:+special-whatsit+)
       (let ((text (nodes:write-whatsit-tokens node)))
         (and (plusp (length text)) (char= (char text 0) #\@) (split-fields (subseq text 1))))))

(defun field-length (field) (if (string= field "r") nodes:+null-flag+ (parse-integer field)))
(defun field-tokens (field) (if (string= field "") nil field))
(defun target (named field) (if (= named 1) field (parse-integer field)))

(defun make-whatsit (subtype &rest settings)
  "SETTINGS are names of LuaTeX fields and values."
  (let ((node (nodes:new-node nodes:+whatsit+ subtype)))
    (loop for (name value) on settings by #'cddr do (setf (nodes:node-field node name) value))
    node))

(defun set-size (node width height depth)
  (setf (nodes:region-width node) (field-length width)
        (nodes:region-height node) (field-length height)
        (nodes:region-depth node) (field-length depth))
  node)

(defun make-action (kind named target file window data)
  (let ((node (make-whatsit 23 "action_type" kind "named_id" named "new_window" window)))
    (setf (nodes:action-target node) (if (string= target "") 0 (target named target))
          (nodes:action-file node) (field-tokens file)
          (nodes:action-tokens node) data)
    node))

(defun marker-node (backend forms objects fields)
  "The node for FIELDS. FORMS and OBJECTS are the numbers of the document's forms and objects."
  (destructuring-bind (kind &rest arguments) fields
    (flet ((text (n) (nth n arguments))
           (number (n) (parse-integer (nth n arguments)))
           (is (name) (string= kind name)))
      (flet ((sized (start node)
               (set-size node (text start) (text (+ start 1)) (text (+ start 2)))))
        (cond ((is "literal") (make-whatsit 16 "mode" (number 0) "data" (text 1)))
              ((is "late") (make-whatsit 17 "mode" (number 0) "data" (text 1)))
              ((is "object") (make-whatsit 18 "objnum" (nth (number 0) objects)))
              ((is "annotation")
               (sized 0 (make-whatsit 19 "objnum" (backend:reserve-annotation backend)
                                         "data" (text 3))))
              ((is "start")
               (sized 0 (make-whatsit
                         20 "objnum" (backend:reserve-annotation backend)
                            "link_attr" (field-tokens (text 3))
                            "action" (make-action (number 4) (number 5) (text 6) (text 7)
                                                  (number 8) (text 9)))))
              ((is "register")
               (make-whatsit shipout::+late-lua+
                             "data" (format nil "pdf.registerannot(~d)" (nth (number 0) objects))))
              ((is "end") (make-whatsit 21))
              ((is "destination")
               (let ((node (sized 0 (make-whatsit 22 "named_id" (number 3) "dest_type" (number 5)
                                                     "xyz_zoom" (number 6)
                                                     "objnum" (if (= (number 7) 0)
                                                                  0
                                                                  (first objects))))))
                 (setf (nodes:destination-target node) (target (number 3) (text 4)))
                 node))
              ((or (is "thread") (is "startthread"))
               (let ((node (sized 0 (make-whatsit (if (is "thread") 24 25) "named_id" (number 3)))))
                 (setf (nodes:thread-target node) (target (number 3) (text 4))
                       (nodes:thread-attributes node) (field-tokens (text 5)))
                 node))
              ((is "endthread") (make-whatsit 26))
              ((is "color")
               (make-whatsit 29 "stack" (number 0) "cmd" (number 1) "data" (text 2)))
              ((is "matrix") (make-whatsit 30 "data" (text 0)))
              ((is "save") (make-whatsit 31))
              ((is "restore") (make-whatsit 32))
              ((is "linkstate") (make-whatsit 33 "value" (number 0)))
              ((is "form")
               (let ((node (nodes:new-node nodes:+rule+ 1)))
                 (setf (nodes:rule-width node) (number 1) (nodes:rule-height node) (number 2)
                       (nodes:rule-depth node) (number 3)
                       (nodes:rule-index node) (nth (number 0) forms))
                 node))
              (t (error "There is no marker ~a." kind)))))))

(defun replace-markers (head make)
  "The list HEAD with what MAKE returns for the fields of each marker."
  (let ((nodes (loop for node = head then (nodes:node-next node) while node collect node)))
    (let ((new (loop for node in nodes
                     for fields = (marker-fields node)
                     collect (cond (fields (funcall make fields))
                                   (t (replace-markers-inside node make) node)))))
      (loop for (a b) on new when b do (nodes:couple-nodes a b))
      (first new))))

(defun replace-markers-inside (node make)
  (typecase node
    (nodes:box
     (setf (nodes:box-list node) (replace-markers (nodes:box-list node) make)))
    (nodes:glue
     (when (nodes:glue-leader node)
       (setf (nodes:glue-leader node) (replace-markers (nodes:glue-leader node) make))))
    (nodes:disc
     (setf (nodes:disc-replace node) (replace-markers (nodes:disc-replace node) make)))))

(defparameter *marker-lua* "
local function split(text)
  local fields = {}
  for field in (text .. '|'):gmatch('([^|]*)|') do fields[#fields + 1] = field end
  return fields
end
local function length(s) return s == 'r' and -1073741824 or tonumber(s) end
local function sized(n, f, i)
  n.width, n.height, n.depth = length(f[i]), length(f[i + 1]), length(f[i + 2])
  return n
end
local function W(name) return node.new('whatsit', name) end
local function id(named, s) return named == 1 and s or tonumber(s) end
forms, objects = {}, {}
markers = {}
local make = markers
function make.literal(f) local n = W('pdf_literal') n.mode = tonumber(f[2]) n.data = f[3] return n end
function make.late(f) local n = W('pdf_late_literal') n.mode = tonumber(f[2]) n.data = f[3] return n end
function make.object(f) local n = W('pdf_refobj') n.objnum = objects[f[2] + 1] return n end
function make.register(f)
  local n = W('late_lua') n.data = 'pdf.registerannot(' .. objects[f[2] + 1] .. ')' return n
end
function make.annotation(f)
  local n = sized(W('pdf_annot'), f, 2)
  n.objnum = pdf.reserveobj('annot') n.data = f[5]
  return n
end
function make.start(f)
  local n = sized(W('pdf_start_link'), f, 2)
  n.objnum = pdf.reserveobj('annot')
  if f[5] ~= '' then n.link_attr = f[5] end
  local a = W('pdf_action')
  a.action_type = tonumber(f[6]) a.named_id = tonumber(f[7]) a.new_window = tonumber(f[10])
  if f[8] ~= '' then a.action_id = id(tonumber(f[7]), f[8]) end
  if f[9] ~= '' then a.file = f[9] end
  a.data = f[11]
  n.action = a
  return n
end
make['end'] = function() return W('pdf_end_link') end
function make.destination(f)
  local n = sized(W('pdf_dest'), f, 2)
  n.named_id = tonumber(f[5]) n.dest_id = id(tonumber(f[5]), f[6])
  n.dest_type = tonumber(f[7]) n.xyz_zoom = tonumber(f[8])
  n.objnum = f[9] == '0' and 0 or objects[1]
  return n
end
local function thread(name)
  return function(f)
    local n = sized(W(name), f, 2)
    n.named_id = tonumber(f[5]) n.thread_id = id(tonumber(f[5]), f[6])
    if f[7] ~= '' then n.thread_attr = f[7] end
    return n
  end
end
make.thread, make.startthread = thread('pdf_thread'), thread('pdf_start_thread')
function make.endthread() return W('pdf_end_thread') end
function make.color(f)
  local n = W('pdf_colorstack') n.stack = tonumber(f[2]) n.command = tonumber(f[3]) n.data = f[4]
  return n
end
function make.matrix(f) local n = W('pdf_setmatrix') n.data = f[2] return n end
function make.save() return W('pdf_save') end
function make.restore() return W('pdf_restore') end
function make.linkstate(f) local n = W('pdf_link_state') n.value = tonumber(f[2]) return n end
function make.form(f)
  local n = node.new('rule', 'box')
  n.width, n.height, n.depth = tonumber(f[3]), tonumber(f[4]), tonumber(f[5])
  n.index = forms[f[2] + 1]
  return n
end
local special, whatsit = node.subtype('special'), node.id('whatsit')
function M(head)
  local nodes, n = {}, head
  while n do nodes[#nodes + 1] = n n = n.next end
  for i, n in ipairs(nodes) do
    local kind = node.type(n.id)
    if n.id == whatsit and n.subtype == special and n.data and n.data:sub(1, 1) == '@' then
      local f = split(n.data:sub(2))
      nodes[i] = make[f[1]](f)
    elseif kind == 'hlist' or kind == 'vlist' then
      n.head = M(n.head)
    elseif kind == 'glue' then
      if n.leader then n.leader = M(n.leader) end
    elseif kind == 'disc' then
      n.replace = M(n.replace)
    end
  end
  for i = 2, #nodes do nodes[i - 1].next = nodes[i] nodes[i].prev = nodes[i - 1] end
  if nodes[1] then nodes[1].prev = nil nodes[#nodes].next = nil end
  return nodes[1]
end
")

;;; Generators

(defun random-extent () (if (chance 0.4) "r" (st::random-length -2 30)))
(defun random-size () (list (random-extent) (random-extent) (random-extent)))
(defun random-name ()
  "No other name stands for the same octets as the hexadecimal one, for LuaTeX's warning about such
names shows what follows them in memory."
  (pick "alpha" "beta" "gamma" "abc" "a\\142c" "<646566>" "with space" "(paren)"))

(defun random-identifier ()
  "Whether it is a name, and the identifier."
  (if (chance 0.5) (list 1 (random-name)) (list 0 (between 1 6))))

(defun random-mode () "Every literal mode but font, which is an error." (between 0 4))

(defun random-color () "Never empty: LuaTeX crashes at the next page." (pick "1 0 0 rg" "0.5 g 0.5 G"))

(defun random-operators ()
  (pick "1 0 0 rg" "0.5 g 0.5 G" "0 0 1 RG" "2 w" "" "% comment" "0 0 10 10 re S"))

(defun random-action ()
  "Kind, whether named, target, file, new window and tokens."
  (case (random 6)
    ((0 1 2) `(1 ,@(random-identifier) "" 0 ""))
    (3 `(1 1 ,(random-name) "other.pdf" ,(between 0 2) ""))
    (4 `(0 0 ,(between 1 4) ,(pick "" "other.pdf") 0 "/Fit"))
    (5 '(3 0 "" "" 0 "/A << /S /URI /URI (http://localhost) >>"))))

(defun random-mark (form-count object-count image-count)
  "A whatsit that may be anywhere."
  (case (random 13)
    ((0 1) (marker "literal" (random-mode) (random-operators)))
    (2 (marker "late" (random-mode) (random-operators)))
    ((3 4) (apply #'marker "annotation" (append (random-size) '("/Subtype /Text"))))
    ((5 6) (apply #'marker "destination"
                  (append (random-size) (random-identifier)
                          (list (between 0 7) (pick 0 0 1500 2000 1050)
                                (if (and (plusp object-count) (chance 0.15)) 1 0)))))
    ((7 8) (marker "color" 0 (between 0 3) (random-color)))
    (9 (if (plusp object-count) (marker "object" (random object-count)) '(:penalty)))
    (10 (if (plusp form-count)
            (marker "form" (random form-count) (st::random-length 1 40)
                    (st::random-length 1 30) (st::random-length 0 9))
            '(:penalty)))
    (11 (marker "linkstate" (between 0 1)))
    (12 (if (plusp image-count) (marker "image" (random image-count)) '(:penalty)))))

(defun start-marker ()
  (apply #'marker "start" (append (random-size) (list (pick "" "/Border [0 0 1]"))
                                  (random-action))))

(defun random-matrix ()
  (pick "1 0 0 1" "0 1 -1 0" "0.5 0 0 0.5" "0.866 0.5 -0.5 0.866" "1 0 0.2 1"))

(defun insert-at (items position &rest new)
  (append (subseq items 0 position) new (nthcdr position items)))

(defun insert-pair (items first last)
  "ITEMS with FIRST somewhere and LAST after it."
  (let* ((start (random (1+ (length items))))
         (end (+ start (random (1+ (- (length items) start))))))
    (insert-at (apply #'insert-at items end last) start first)))

(defun insert-pairs (items)
  (when (chance 0.3) (setf items (insert-pair items (start-marker) (list (marker "end")))))
  (when (chance 0.15)
    (setf items (insert-pair items (marker "save") (list (marker "restore"))))
    (when (chance 0.7)
      (let ((start (position (marker "save") items :test #'equal)))
        (setf items (insert-at items (1+ start) (marker "matrix" (random-matrix)))))))
  items)

(defun line-p (item) (and (eq (first item) :box) (eq (second item) :h)))

(defun insert-long-link (items)
  "A link from one hbox directly in the vertical list ITEMS to a later one."
  (let ((lines (loop for item in items for i from 0 when (line-p item) collect i)))
    (if (or (null (rest lines)) (chance 0.5))
        items
        (let ((start (first lines)) (end (nth (between 1 (1- (length lines))) lines)))
          (loop for item in items
                for i from 0
                collect (cond ((= i start) (with-items item (append (sixth item)
                                                                    (list (start-marker)))))
                              ((= i end) (with-items item (cons (marker "end") (sixth item))))
                              (t item)))))))

(defun with-items (box items) (append (subseq box 0 5) (list items)))

(defun insert-thread (items)
  "Beads; startthread and most uses of endthread stop LuaTeX."
  (if (chance 0.85)
      items
      (insert-at items (random (1+ (length items)))
                 (apply #'marker "thread"
                        (append (random-size) (random-identifier)
                                (list (pick "" "/I << /Title (t) >>")))))))

(defun decorated (item form-count object-count image-count)
  "The box tree ITEM with PDF whatsits put into it."
  (flet ((inside (items)
           (loop for item in items collect (decorated item form-count object-count image-count)))
         (sprinkled (items)
           (loop repeat (pick 0 0 0 1 1 2)
                 do (setf items (insert-at items (random (1+ (length items)))
                                           (random-mark form-count object-count image-count))))
           items))
    (case (first item)
      (:box
       (let ((items (sprinkled (inside (sixth item)))))
         (with-items item (if (line-p item)
                              (insert-pairs items)
                              (insert-thread (insert-long-link items))))))
      (:leaders
       (append (butlast item) (list (decorated (fourth item) form-count object-count image-count))))
      (t (decorated-rules item)))))

(defun decorated-rules (item)
  "ITEM with plain rules for those that need an object."
  (case (first item)
    (:rule (plain-rule item))
    (:leaders (append (butlast item) (list (decorated-rules (fourth item)))))
    ((:disc :text) (list (first item) (second item) (mapcar #'decorated-rules (third item))))
    (:box (with-items item (mapcar #'decorated-rules (sixth item))))
    (t item)))

(defun plain-rule (rule)
  "Rules of the subtypes for forms and images need an object, or LuaTeX reads memory at random."
  (if (member (sixth rule) '(1 2))
      (append (subseq rule 0 5) '(0) (nthcdr 6 rule))
      rule))
