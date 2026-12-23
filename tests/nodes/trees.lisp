(in-package :lisptex.nodes.tests)

;;; A tree is (type subtype (field . value)...), a value being a number, a string (also standing
;;; for the tokens of its characters) or (:list tree...).

(defparameter *horizontal*
  '("glyph" "glyph" "glyph" "glue" "glue" "kern" "penalty" "hlist" "vlist" "rule" "disc" "math"
    "whatsit" "ins" "mark" "adjust" "boundary" "dir" "local_par" "margin_kern" "unset"
    "noad" "noad" "radical" "fraction" "accent" "fence" "style" "choice"
    "math_char" "delim" "temp" "span" "passive" "page_insert")
  "Everything a list can hold, noads included: before mlist_to_hlist they share lists with glue.")
(defparameter *noads*
  '("noad" "noad" "radical" "fraction" "accent" "fence" "style" "choice" "glue" "penalty"))
(defparameter *kernels* '("math_char" "math_char" "sub_box" "sub_mlist" "math_text_char"))
(defparameter *whatsits*
  '(0 1 2 3 4 7 8 9 16 17 19 20 21 22 24 25 26 27 28 29 30 31 32 33 15))

(defun random-dimension ()
  (case (random 6)
    (0 0)
    (1 (between -3 3))
    (2 (* 65536 (between -20 20)))
    (3 (pick (- (ash 1 30)) (1- (ash 1 30)) (ash 1 30) (- 1 (ash 1 30))))
    (t (between -9999999 9999999))))

(defun random-integer ()
  (pick 0 (between -10 10) (between -100000 100000) 2147483647 -2147483647 -100000000))

(defun random-char ()
  (case (random 12)
    (0 (between 0 31))
    (1 (between 128 255))
    (2 (between 256 #x10ffff))
    (3 (between #x110000 #x1100ff))
    (4 (pick 0 10 13 9 127 #x7ff #x800 #xffff #x10000 #xd800))
    (t (between 32 126))))

(defun random-text ()
  (coerce (loop repeat (random 9)
                collect (if (chance 0.1)
                            (code-char (between 160 #x2fff))
                            (char "abcXYZ019 ./#$_^~\"" (random 18))))
          'string))

(defun random-glue-set ()
  (case (random 5)
    (0 0f0)
    (1 (float (between -30000 30000) 1f0))
    (2 (pick 20000f0 -20000f0 20000.5f0 -20001f0 1f-7 -1f-7 1f10 0.5f0 7.62939453125f-6))
    (t (/ (float (between -4000000 4000000) 1f0) 1048576f0))))

(defun random-list (types depth length)
  (when (plusp depth)
    (let ((trees (loop repeat (if (and (> length 1) (chance 0.1)) 9 (random (1+ length)))
                       collect (random-tree (nth (random (length types)) types) (1- depth)))))
      (and trees (cons :list trees)))))

(defun random-single (types depth)
  (list :list (random-tree (nth (random (length types)) types) (1- depth))))

(defun random-value (kind depth)
  (ecase kind
    (:dimension (random-dimension))
    (:integer (random-integer))
    (:char (random-char))
    (:font (pick 0 1 2 3 1 77))
    (:order (between 0 5))
    (:sign (between 0 3))
    (:direction (between 0 3))
    (:glue-set (random-glue-set))
    (:text (random-text))
    (:byte (random 256))
    (:bit (random 2))
    (:language (between -1 16383))
    (:word (random 65536))
    (:fam (pick (random 16) (random 16) 15 16 (random 256) -1))
    (:delimiter-char (pick 0 (random 256) (random 256) 255 256 65535 65536
                             (random #x10ffff)))
    (:options (logior (random 64) (if (chance 0.7) 8 0)))
    (:stream (between -2 19))
    (:horizontal (random-list *horizontal* depth 4))
    (:glyphs (random-list '("glyph" "glyph" "glyph" "disc" "glue" "rule" "math" "hlist" "kern")
                          depth 3))
    (:leader (random-list '("hlist" "vlist" "rule") depth 1))
    (:one-glyph (random-list '("glyph") depth 1))
    (:mlist (random-list *noads* depth 3))
    (:kernel (random-list *kernels* depth 1))
    (:math-char (random-list '("math_char") depth 1))
    (:delim (random-list '("delim") depth 1))
    (:action (random-single '("action") 1))))

(defun shape (type subtype)
  "The fields to generate, as (field kind)."
  (cond
    ((string= type "whatsit")
     (ecase subtype
       (0 '(("stream" :stream) ("name" :text) ("area" :text) ("ext" :text)))
       (1 '(("stream" :stream) ("data" :text)))
       (2 '(("stream" :stream)))
       ((3 4 8 30) '(("data" :text)))
       ((16 17) '(("mode" :order) ("data" :text)))
       (19 '(("width" :dimension) ("depth" :dimension) ("height" :dimension) ("data" :text)))
       (20 '(("width" :dimension) ("height" :dimension) ("link_attr" :text) ("action" :action)))
       (29 '(("stack" :byte) ("command" :sign) ("data" :text)))
       (33 '(("value" :integer)))
       ((7 9 15 21 22 23 24 25 26 27 28 31 32) '())))
    (t
     (cdr (assoc type
                 '(("glyph" ("char" :char) ("font" :font) ("components" :glyphs)
                    ("lang" :language) ("left" :byte) ("right" :byte) ("uchyph" :bit)
                    ("xoffset" :dimension) ("yoffset" :dimension) ("expansion_factor" :integer)
                    ("data" :integer))
                   ("glue" ("width" :dimension) ("stretch" :dimension) ("shrink" :dimension)
                    ("stretch_order" :order) ("shrink_order" :order) ("leader" :leader))
                   ("kern" ("kern" :dimension) ("expansion_factor" :integer))
                   ("penalty" ("penalty" :integer))
                   ("hlist" ("direction" :direction) ("width" :dimension) ("depth" :dimension)
                    ("height" :dimension) ("shift" :dimension) ("glue_order" :order)
                    ("glue_sign" :sign) ("glue_set" :glue-set) ("head" :horizontal))
                   ("vlist" ("direction" :direction) ("width" :dimension) ("depth" :dimension)
                    ("height" :dimension) ("shift" :dimension) ("glue_order" :order)
                    ("glue_sign" :sign) ("glue_set" :glue-set) ("head" :horizontal))
                   ("unset" ("direction" :direction) ("width" :dimension) ("depth" :dimension)
                    ("height" :dimension) ("shrink" :dimension) ("glue_order" :order)
                    ("glue_sign" :order) ("stretch" :dimension) ("head" :horizontal))
                   ("rule" ("width" :dimension) ("depth" :dimension) ("height" :dimension)
                    ("direction" :direction) ("index" :integer) ("left" :dimension)
                    ("right" :dimension) ("transform" :integer))
                   ("disc" ("pre" :horizontal) ("post" :horizontal) ("replace" :horizontal)
                    ("penalty" :word))
                   ("math" ("surround" :dimension) ("width" :dimension) ("stretch" :dimension)
                    ("shrink" :dimension) ("stretch_order" :order) ("shrink_order" :order))
                   ("ins" ("cost" :integer) ("depth" :dimension) ("height" :dimension)
                    ("head" :horizontal))
                   ("mark" ("class" :byte) ("mark" :text))
                   ("adjust" ("head" :horizontal))
                   ("boundary" ("value" :integer))
                   ("dir" ("direction" :direction) ("level" :integer))
                   ("local_par" ("pen_inter" :integer) ("pen_broken" :integer)
                    ("direction" :direction) ("box_left" :horizontal)
                    ("box_left_width" :dimension) ("box_right" :horizontal)
                    ("box_right_width" :dimension))
                   ("margin_kern" ("width" :dimension) ("glyph" :one-glyph))
                   ("choice" ("display" :mlist) ("text" :mlist) ("script" :mlist)
                    ("scriptscript" :mlist))
                   ("noad" ("nucleus" :kernel) ("sub" :kernel) ("sup" :kernel)
                    ("options" :options))
                   ("radical" ("nucleus" :kernel) ("sub" :kernel) ("sup" :kernel)
                    ("left" :delim) ("degree" :kernel) ("width" :dimension) ("options" :options))
                   ("fraction" ("width" :dimension) ("num" :kernel) ("denom" :kernel)
                    ("left" :delim) ("right" :delim) ("middle" :delim) ("fam" :byte)
                    ("options" :options))
                   ("accent" ("nucleus" :kernel) ("sub" :kernel) ("sup" :kernel)
                    ("top_accent" :math-char) ("bot_accent" :math-char)
                    ("overlay_accent" :math-char) ("fraction" :integer))
                   ("fence" ("delim" :delim) ("italic" :dimension) ("height" :dimension)
                    ("depth" :dimension) ("options" :options) ("class" :byte))
                   ("math_char" ("fam" :integer) ("char" :char))
                   ("math_text_char" ("fam" :integer) ("char" :char))
                   ("sub_box" ("head" :horizontal))
                   ("sub_mlist" ("head" :mlist))
                   ("delim" ("small_fam" :fam) ("small_char" :delimiter-char)
                    ("large_fam" :fam) ("large_char" :delimiter-char)))
                 :test #'string=)))))

(defun random-subtype (type)
  (flet ((up-to (n) (if (chance 0.95) (between 0 n) (pick (1+ n) 255 256 65535))))
    (cond ((string= type "whatsit") (nth (random (length *whatsits*)) *whatsits*))
          ((string= type "glue") (if (chance 0.3) (between 98 103) (between 0 103)))
          ((string= type "glyph") (pick 0 1 2 2 10 18 26 (random 32) (+ 256 (random 32))))
          ((string= type "kern") (pick 0 1 2 3 99 4))
          ((string= type "accent") (between 0 4))
          ((string= type "dir") (random 2))
          ((string= type "style") (between 0 9))
          ((string= type "noad") (up-to 13))
          ((string= type "ins") (random 65536))
          ((string= type "unset") (pick 0 1 (random 300)))
          (t (let ((names (node-subtypes type))) (up-to (if names (car (car (last names))) 1)))))))

(defun random-fields (fields depth)
  (loop for (field kind) in fields
        for value = (and (chance 0.7) (random-value kind depth))
        when value collect (cons field value)))

(defun random-target (named)
  (if named (random-text) (random-integer)))

(defun random-special-fields (type subtype depth)
  "Fields whose values depend on each other."
  (cond
    ((equal type "action")
     (let* ((kind (random 4)) (named (if (zerop kind) (pick 0 2) (random 4)))
            (file (chance 0.5)))
       `(("action_type" . ,kind) ("named_id" . ,named)
         ("action_id" . ,(random-target (logbitp 0 named)))
         ,@(when file `(("file" . ,(random-text))))
         ("data" . ,(random-text))
         ,@(when (and (chance 0.5) (or (not file) (logbitp 1 named)))
             `(("struct_id" . ,(random-target (logbitp 1 named))))))))
    ((not (string= type "whatsit")) '())
    ((= subtype 9)
     (let ((kind (pick 97 100 110 115 116 0)))
       `(("user_id" . ,(random-integer)) ("type" . ,kind)
         ,@(let ((value (case kind
                          ((100 0) (random-integer))
                          ((115 116) (random-text))
                          (110 (random-value :horizontal depth)))))
             (and value `(("value" . ,value)))))))
    ((= subtype 22)
     (let ((named (random 2)))
       `(("named_id" . ,named) ("dest_id" . ,(random-target (= named 1)))
         ("dest_type" . ,(random 9)) ("xyz_zoom" . ,(pick 0 (between 1 5000)))
         ("width" . ,(random-dimension)) ("height" . ,(random-dimension)))))
    ((<= 24 subtype 25)
     (let ((named (random 2)))
       `(("named_id" . ,named) ("thread_id" . ,(random-target (= named 1)))
         ("depth" . ,(random-dimension))
         ,@(when (chance 0.5) `(("thread_attr" . ,(random-text)))))))))

(defun random-tree (type depth)
  (if (string= type "action")
      `("whatsit" 23 ,@(random-special-fields "action" 23 depth))
      (loop for subtype = (random-subtype type)
            for tree = `(,type ,subtype
                               ,@(random-special-fields type subtype depth)
                               ,@(random-fields (shape type subtype) depth))
            when (well-formed-p tree) return tree)))

(defun tree-field (tree field)
  (cdr (assoc field (cddr tree) :test #'string=)))

(defun matching-target-p (tree named-bit field)
  (let ((value (tree-field tree field)))
    (or (null value)
        (eq (stringp value) (logbitp named-bit (or (tree-field tree "named_id") 0))))))

(defun well-formed-p (tree)
  "Whether LuaTeX can show TREE without reading unset memory or stopping."
  (destructuring-bind (type subtype &rest fields) tree
    (and (every (lambda (field)
                  (or (not (consp (cdr field))) (every #'well-formed-p (cddr field))))
                fields)
         (cond
           ((member type '("hlist" "vlist") :test #'string=) (tree-field tree "direction"))
           ((string= type "accent")
            (case subtype
              (1 (tree-field tree "top_accent"))
              (2 (tree-field tree "bot_accent"))
              (3 (and (tree-field tree "top_accent") (tree-field tree "bot_accent")))
              (t t)))
           ((string= type "whatsit")
            (case subtype
              (9 (let ((value (tree-field tree "value")))
                   (or (null value)
                       (case (tree-field tree "type")
                         ((115 116) (stringp value))
                         (110 (consp value))
                         ((100 0 nil) (integerp value))))))
              (20 (tree-field tree "action"))
              (22 (matching-target-p tree 0 "dest_id"))
              ((24 25) (matching-target-p tree 0 "thread_id"))
              (23 (and (matching-target-p tree 0 "action_id")
                       (matching-target-p tree 1 "struct_id")
                       (not (and (zerop (or (tree-field tree "action_type") 0))
                                 (logbitp 0 (or (tree-field tree "named_id") 0))))
                       (or (not (tree-field tree "file"))
                           (not (integerp (tree-field tree "struct_id"))))))
              (t t)))
           (t t)))))

(defun simpler-values (value)
  (etypecase value
    (integer (simpler-integers value))
    (float (remove value '(0f0 1f0)))
    (string (append (and (plusp (length value))
                         (list (subseq value 1) (subseq value 0 (1- (length value)))))
                    (and (some (lambda (c) (char/= c #\a)) value)
                         (list (substitute-if #\a (constantly t) value)))))
    (cons (loop for trees in (append (shorter-lists (rest value))
                                     (simpler-elements (rest value) #'simpler-trees))
                when trees collect (cons :list trees)))))

(defun simpler-trees (tree)
  (destructuring-bind (type subtype &rest fields) tree
    (remove-if-not
     #'well-formed-p
     (append
      (loop for (nil . value) in fields when (consp value) append (rest value))
      (loop for fewer in (shorter-lists fields) collect (list* type subtype fewer))
      (loop for (field . value) in fields
            for i from 0
            append (loop for simpler in (simpler-values value)
                         collect (list* type subtype
                                        (append (subseq fields 0 i) (list (cons field simpler))
                                                (nthcdr (1+ i) fields)))))
      (unless (string= type "whatsit")
        (loop for simpler in (simpler-integers subtype) collect (list* type simpler fields)))))))

(defun link-nodes (nodes)
  (loop for (a b) on nodes when b do (couple-nodes a b))
  (first nodes))

(defun build-value (value)
  (if (consp value) (link-nodes (mapcar #'build-tree (rest value))) value))

(defun build-tree (tree)
  (destructuring-bind (type subtype &rest fields) tree
    (let ((node (new-node (node-type-id type) subtype)))
      (loop for (field . value) in fields
            do (setf (node-field node (if (string= field "direction") "dir" field))
                     (build-value value)))
      node)))

(defun lua-value (value stream)
  (etypecase value
    (integer (format stream "~d" value))
    (float (multiple-value-bind (significand exponent sign) (integer-decode-float value)
             (format stream "~d*2.0^~d" (* sign significand) exponent)))
    (string (write-string (lua-string value) stream))
    (cons (write-string "L{" stream)
     (dolist (tree (rest value)) (lua-tree tree stream) (write-string "," stream))
     (write-string "}" stream))))

(defun lua-tree (tree stream)
  (destructuring-bind (type subtype &rest fields) tree
    (format stream "N(\"~a\",~d" type subtype)
    (loop for (field . value) in fields
          do (format stream ",\"~a\"," field)
             (lua-value value stream))
    (write-string ")" stream)))

;;; LuaTeX's display of a delimiter reads the three words after its node, so the builder puts a
;;; zero glue node there.

(defparameter *lua-builders* "
function guarded_delimiter(subtype)
  local address = node.direct.todirect
  while true do
    local delimiter, guard = node.new('delim', subtype), node.new('glue')
    if address(guard) == address(delimiter) + 4 then return delimiter end
  end
end
function N(kind, subtype, ...)
  local n = kind == 'delim' and guarded_delimiter(subtype) or node.new(kind, subtype)
  local arguments = { ... }
  for i = 1, select('#', ...), 2 do n[arguments[i]] = arguments[i + 1] end
  return n
end
function L(nodes)
  for i = 2, #nodes do nodes[i - 1].next = nodes[i] nodes[i].prev = nodes[i - 1] end
  return nodes[1]
end
")
