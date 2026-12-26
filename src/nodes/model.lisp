(in-package :lisptex.nodes)

(deftype halfword () '(signed-byte 32))
(deftype quarterword () '(unsigned-byte 16))

(defconstant +null-flag+ (- (ash 1 30)) "A running rule dimension.")
(defconstant +default-thickness+ (ash 1 30))
(defconstant +unused-attribute+ (- 1 (ash 1 31)))

(defstruct (node (:copier nil) (:constructor nil))
  (id 0 :type (unsigned-byte 8))
  (subtype 0 :type quarterword)
  (freed nil :type boolean)
  (next nil :type (or null node))
  (prev nil :type (or null node)))

(export '(node node-p node-id node-subtype node-next node-prev node-freed))

(defmethod print-object ((node node) stream)
  (print-unreadable-object (node stream :type t :identity t)
    (format stream "~a/~d~:[~; freed~]" (node-type-name (node-id node)) (node-subtype node)
            (node-freed node))))

(defmacro define-node (name (parent) &body slots)
  "SLOTS are (name default [type]), of type halfword unless given."
  (let ((accessors (loop for (slot) in slots collect (intern (format nil "~a-~a" name slot))))
        (predicate (intern (format nil "~a-P" name))))
    `(progn
       (defstruct (,name (:include ,parent) (:copier nil) (:predicate ,predicate)
                         (:constructor ,(intern (format nil "%MAKE-~a" name))))
         ,@(loop for (slot default type) in slots
                 collect `(,slot ,default :type ,(or type 'halfword))))
       (export '(,name ,predicate ,@accessors)))))

(define-node plain (node))

(define-node attribute-list (node)
  (references 0))

(define-node attribute (node)
  (number 0)
  (value 0))

(define-node attributed (node)
  (attr nil (or null attribute-list)))

(defun has-attributes-p (node) (type-has-attributes-p (node-id node)))
(defun has-subtype-p (node) (type-has-subtype-p (node-id node)))
(defun has-prev-p (node) (type-has-subtype-p (node-id node)))

(declaim (inline node-attr))
(defun node-attr (node)
  (and (attributed-p node) (attributed-attr node)))

(define-node spacing (attributed)
  (width 0)
  (stretch 0)
  (shrink 0)
  (stretch-order 0)
  (shrink-order 0))

(define-node glue (spacing)
  (leader nil (or null node))
  (synctex 0 (unsigned-byte 64)))

(define-node glue-spec (spacing))

(define-node math (spacing)
  (surround 0)
  (synctex 0 (unsigned-byte 64)))

(defun glue-zero-p (node)
  (and (zerop (spacing-width node)) (zerop (spacing-stretch node)) (zerop (spacing-shrink node))))

(define-node kern (attributed)
  (width 0)
  (expansion 0)
  (synctex 0 (unsigned-byte 64)))

(define-node margin-kern (attributed)
  (width 0)
  (glyph nil (or null node)))

(define-node penalty (attributed)
  (amount 0))

(define-node boundary (attributed)
  (value 0))

(define-node dir (attributed)
  (direction 0)
  (level 0)
  (reference-h 0)
  (reference-v 0)
  (current-h 0)
  (current-v 0))

(define-node local-par (attributed)
  (inter-penalty 0)
  (broken-penalty 0)
  (direction 0)
  (left-box nil (or null node))
  (left-width 0)
  (right-box nil (or null node))
  (right-width 0))

(define-node box (attributed)
  (width 0)
  (depth 0)
  (height 0)
  (shift 0)
  (direction -1)
  (list nil (or null node))
  (glue-order 0 quarterword)
  (glue-sign 0 quarterword)
  (glue-set 0f0 single-float)
  (stretch 0)
  (synctex 0 (unsigned-byte 64)))

(export 'box-shrink)
(declaim (inline box-shrink (setf box-shrink)))
(defun box-shrink (box)
  "The shrink of an unset box, which shares its slot with the shift of a finished one."
  (box-shift box))
(defun (setf box-shrink) (value box)
  (setf (box-shift box) value))

(define-node rule (attributed)
  (width +null-flag+)
  (depth +null-flag+)
  (height +null-flag+)
  (direction -1)
  (index 0)
  (transform 0)
  (left 0)
  (right 0)
  (synctex 0 (unsigned-byte 64)))

(define-node ins (attributed)
  (cost 0)
  (depth 0)
  (height 0)
  (split-top nil (or null spacing))
  (list nil (or null node)))

(define-node mark (attributed)
  (class 0)
  (tokens nil t))

(define-node adjust (attributed)
  (list nil (or null node)))

(define-node glyph (attributed)
  (char 0)
  (font 0)
  (language-data #x101 (unsigned-byte 32))
  (components nil (or null node))
  (x-offset 0)
  (y-offset 0)
  (expansion 0)
  (data 0)
  (synctex 0 (unsigned-byte 64)))

(declaim (inline sign-extend-32 pack-synctex node-synctex-p
                 node-synctex-word (setf node-synctex-word)
                 node-synctex-tag (setf node-synctex-tag)
                 node-synctex-line (setf node-synctex-line)
                 set-node-synctex))

(defun sign-extend-32 (u)
  (declare (type (unsigned-byte 32) u))
  (if (logbitp 31 u) (- u #x100000000) u))

(defun pack-synctex (tag line)
  (declare (type integer tag line))
  (logior (ash (ldb (byte 32 0) tag) 32) (ldb (byte 32 0) line)))

(defun node-synctex-p (node)
  (typep node '(or glyph glue kern box rule math)))

(defun node-synctex-word (node)
  (typecase node
    (glyph (glyph-synctex node))
    (glue (glue-synctex node))
    (kern (kern-synctex node))
    (box (box-synctex node))
    (rule (rule-synctex node))
    (math (math-synctex node))
    (t 0)))

(defun (setf node-synctex-word) (word node)
  (declare (type (unsigned-byte 64) word))
  (typecase node
    (glyph (setf (glyph-synctex node) word))
    (glue (setf (glue-synctex node) word))
    (kern (setf (kern-synctex node) word))
    (box (setf (box-synctex node) word))
    (rule (setf (rule-synctex node) word))
    (math (setf (math-synctex node) word)))
  word)

(defun node-synctex-tag (node)
  (sign-extend-32 (ldb (byte 32 32) (node-synctex-word node))))

(defun (setf node-synctex-tag) (tag node)
  (setf (node-synctex-word node)
        (logior (ash (ldb (byte 32 0) tag) 32)
                (ldb (byte 32 0) (node-synctex-word node))))
  tag)

(defun node-synctex-line (node)
  (sign-extend-32 (ldb (byte 32 0) (node-synctex-word node))))

(defun (setf node-synctex-line) (line node)
  (setf (node-synctex-word node)
        (logior (logand (node-synctex-word node) #xFFFFFFFF00000000)
                (ldb (byte 32 0) line)))
  line)

(defun set-node-synctex (node tag line)
  (setf (node-synctex-word node) (pack-synctex tag line))
  (values))

(declaim (ftype (function (integer integer integer integer) (values (unsigned-byte 32) &optional))
                pack-language-data))
(defun pack-language-data (uc-hyph language left right)
  "LuaTeX's make_lang_data. A negative LANGUAGE spills into the uc-hyph bit, as it does there."
  (flet ((minimum (n) (if (< 0 n 256) n 255)))
    (ldb (byte 32 0)
         (+ (if (plusp uc-hyph) (ash 1 31) 0)
            (ash language 16)
            (ash (minimum left) 8)
            (minimum right)))))

(defun glyph-language (glyph)
  (let ((language (ldb (byte 15 16) (glyph-language-data glyph))))
    (if (logbitp 14 language) (- language (ash 1 15)) language)))
(defun glyph-left-min (glyph) (ldb (byte 8 8) (glyph-language-data glyph)))
(defun glyph-right-min (glyph) (ldb (byte 8 0) (glyph-language-data glyph)))
(defun glyph-uc-hyph (glyph) (ldb (byte 1 31) (glyph-language-data glyph)))

(defun repack (glyph &key (uc-hyph (glyph-uc-hyph glyph)) (language (glyph-language glyph))
                       (left (glyph-left-min glyph)) (right (glyph-right-min glyph)))
  (setf (glyph-language-data glyph) (pack-language-data uc-hyph language left right)))

(defun (setf glyph-language) (value glyph) (repack glyph :language value) value)
(defun (setf glyph-left-min) (value glyph) (repack glyph :left value) value)
(defun (setf glyph-right-min) (value glyph) (repack glyph :right value) value)
(defun (setf glyph-uc-hyph) (value glyph) (repack glyph :uc-hyph value) value)

(defun character-glyph-p (glyph) (logbitp 0 (node-subtype glyph)))
(defun ligature-glyph-p (glyph) (logbitp 1 (node-subtype glyph)))
(defun ghost-glyph-p (glyph) (logbitp 2 (node-subtype glyph)))

(define-node nesting (node)
  (tail nil (or null node)))

(defun make-nesting (subtype)
  (%make-nesting :id +nested-list+ :subtype subtype))

(define-node disc (attributed)
  (penalty 0)
  (pre-head (make-nesting 5) nesting)
  (post-head (make-nesting 7) nesting)
  (replace-head (make-nesting 9) nesting))

(defun tail-of-list (node)
  (loop for next = (node-next node)
        while next do (setf node next))
  node)

(defun fill-nesting (head list)
  (when list (setf (node-prev list) nil))
  (setf (nesting-tail head) (and list (tail-of-list list))
        (node-next head) list))

(defun disc-pre (disc) (node-next (disc-pre-head disc)))
(defun disc-post (disc) (node-next (disc-post-head disc)))
(defun disc-replace (disc) (node-next (disc-replace-head disc)))
(defun (setf disc-pre) (list disc) (fill-nesting (disc-pre-head disc) list))
(defun (setf disc-post) (list disc) (fill-nesting (disc-post-head disc) list))
(defun (setf disc-replace) (list disc) (fill-nesting (disc-replace-head disc) list))

(defun attach-disc-part (disc part list)
  "Fill PART (:PRE, :POST or :REPLACE) of DISC the way \\- and \\discretionary do: the first node
points back at the head of its part, so that kerns and ligatures before it are kept. The SETF
functions are set_disc_field, which Lua and the hyphenator use; it clears that link."
  (let ((head (ecase part
                (:pre (disc-pre-head disc))
                (:post (disc-post-head disc))
                (:replace (disc-replace-head disc)))))
    (fill-nesting head list)
    (when list (setf (node-prev list) head))
    list))

(define-node choice (attributed)
  (display nil (or null node))
  (text nil (or null node))
  (script nil (or null node))
  (script-script nil (or null node)))

(define-node noad (attributed)
  (nucleus nil (or null node))
  (sub nil (or null node))
  (sup nil (or null node))
  (translation nil (or null node))
  (italic 0)
  (width 0)
  (height 0)
  (depth 0)
  (options 0)
  (fam 0))

(define-node radical (noad)
  (left nil (or null node))
  (degree nil (or null node)))

(define-node accent (noad)
  (top nil (or null node))
  (bottom nil (or null node))
  (overlay nil (or null node))
  (fraction 0))

(define-node fence (noad)
  (delim nil (or null node))
  (class 0)
  (same-size 0))

(define-node fraction (noad)
  (thickness 0)
  (numerator nil (or null node))
  (denominator nil (or null node))
  (left nil (or null node))
  (right nil (or null node))
  (middle nil (or null node)))

(define-node kernel (attributed)
  (fam 0)
  (char 0)
  (list nil (or null node)))

(define-node delim (attributed)
  (small-fam 0)
  (small-char 0)
  (large-fam 0)
  (large-char 0))

(define-node page-insert (spacing)
  (height 0)
  (last-insert nil (or null node))
  (best-insert nil (or null node)))

(define-node split-insert (page-insert)
  (broken-pointer nil (or null node))
  (broken-insert nil (or null node)))

(define-node span (node)
  (link nil (or null node))
  (count 0)
  (width 0))

(define-node whatsit (attributed))

(define-node open-whatsit (whatsit)
  (stream 0)
  (name "" string)
  (area "" string)
  (extension "" string))

(define-node write-whatsit (whatsit)
  (stream 0)
  (tokens nil t))

(define-node late-lua (whatsit)
  (register 0)
  (kind 0)
  (data nil t)
  (name nil t))

(define-node user-whatsit (whatsit)
  (number 0)
  (kind 0)
  (value 0 t))

(define-node literal (whatsit)
  (mode 0)
  (kind 0)
  (data nil t))

(define-node object-reference (whatsit)
  (object 0))

(define-node region (whatsit)
  (width 0)
  (depth 0)
  (height 0)
  (bottom 0)
  (margin 0))

(define-node annotation (region)
  (data nil t)
  (object 0))

(define-node action (whatsit)
  (kind 0)
  (named 0)
  (target 0 t)
  (file nil t)
  (new-window 0)
  (tokens nil t)
  (references 0)
  (structure 0 t))

(define-node start-link (region)
  (attributes nil t)
  (action nil (or null action))
  (object 0))

(define-node destination (region)
  (kind 0)
  (named 0)
  (target 0 t)
  (zoom 0)
  (object 0))

(define-node thread (region)
  (named 0)
  (target 0 t)
  (attributes nil t))

(define-node color-stack (whatsit)
  (stack 0)
  (command 0)
  (data nil t))

(define-node set-matrix (whatsit)
  (data nil t))

(define-node link-state (whatsit)
  (value 0))
