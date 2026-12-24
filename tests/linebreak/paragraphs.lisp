(in-package :lisptex.linebreak.tests)

;;; Fonts 1 and 2 are cmr10 at 10pt and 12pt, with protrusion and expansion codes that the
;;; reference gets from *FONT-SETUP*. Font 3 is a font made in Lua from the hyphen and the
;;; letters a to m of cmr10.

(defparameter *font-sizes* '((1 . 655360) (2 . 786432) (3 . 655360)))
(defparameter *lua-font-chars* (cons 45 (loop for c from 97 to 109 collect c)))
(defparameter *expansion* '(10 30 20) "Step, stretch and shrink of both fonts.")
(defparameter *coded-chars* (cons 45 (loop for c from 97 to 122 collect c)))

(defun left-code (font char) (* 10 (mod (+ char font) 7)))
(defun right-code (font char) (* 10 (mod (* 3 (+ char font)) 9)))
(defun expansion-code (font char)
  (cond ((zerop (mod (+ char font) 11)) 0)
        ((zerop (mod char 5)) 500)
        (t 1000)))

(defvar *test-fonts* nil)
(defvar *metrics* (make-hash-table) "The fonts of the fonts module by number.")

(defclass recording-fonts (pack:font-table)
  ((lost :initform '() :accessor lost
         :documentation "The characters reported missing, latest first.")))

(defmethod pack:note-lost-char ((fonts recording-fonts) font char)
  (push (list (if (= font 3) "luafont" "cmr10") char) (lost fonts)))

(defun make-test-fonts (&key (expansions (list *expansion* *expansion* *expansion*)))
  (let ((table (make-instance 'recording-fonts))
        (octets (read-octets (kpsewhich "cmr10.tfm"))))
    (loop for (id . size) in *font-sizes*
          for (step stretch shrink) in expansions
          for font = (fonts:load-tfm octets :name "cmr10" :size size)
          do (when (= id 3)
               (loop for c being the hash-keys of (fonts:font-chars font)
                     unless (member c *lua-font-chars*) do (remhash c (fonts:font-chars font))))
             (setf (gethash id *metrics*) font)
             (pack:add-font table id font)
             (pack:set-font-expansion table id stretch shrink step)
             (dolist (c *coded-chars*)
               (pack:set-char-expansion table id c (expansion-code id c))
               (pack:set-char-protrusion table id c :left (left-code id c))
               (pack:set-char-protrusion table id c :right (right-code id c))))
    table))

(defun test-fonts ()
  (or *test-fonts* (setf *test-fonts* (make-test-fonts))))

(defun metric-of (font char)
  (test-fonts)
  (fonts:find-char (gethash font *metrics*) char))

(defun font-setup ()
  (with-output-to-string (s)
    (format s "\\font\\ten=cmr10 \\font\\twelve=cmr10 at 12pt~%")
    (format s "\\directlua{local f = font.read_tfm('cmr10', 655360) ~
               local all = f.characters f.characters = {} ~
               for _, c in ipairs{~{~d~^,~}} do f.characters[c] = all[c] end ~
               f.name = 'luafont' ~
               tex.definefont('three', font.define(f))}~%" *lua-font-chars*)
    (loop for (id name) in '((1 "ten") (2 "twelve") (3 "three"))
          do (format s "\\expandglyphsinfont\\~a ~d ~d ~d~%" name
                     (second *expansion*) (third *expansion*) (first *expansion*))
             (dolist (c *coded-chars*)
               (format s "\\lpcode\\~a~d=~d \\rpcode\\~a~d=~d \\efcode\\~a~d=~d~%"
                       name c (left-code id c) name c (right-code id c)
                       name c (expansion-code id c))))))

;;; A paragraph is a list of items:
;;;   (:g font char)  (:glue width stretch stretch-order shrink shrink-order subtype)
;;;   (:pen amount)  (:kern width subtype)  (:disc subtype penalty pre post replace)
;;;   (:math subtype surround width stretch shrink)  (:box width height depth)
;;;   (:rule width height depth)  (:par direction inter broken left-box right-box)
;;;   (:dir subtype direction)  (:adjust subtype)  (:mark)  (:boundary subtype value)

(defvar *lua-setters* t
  "True when the nodes must come out as the reference's node library makes them: its setter
keeps 16 bits of the penalty of a discretionary.")

(defun build-list (items)
  (let ((head nil) (tail nil))
    (dolist (item items head)
      (let ((node (build-item item)))
        (if tail (couple-nodes tail node) (setf head node))
        (setf tail node)))))

(defun build-box (spec)
  (destructuring-bind (width height depth) (rest spec)
    (let ((box (new-node +hlist+)))
      (setf (box-width box) width
            (box-height box) height
            (box-depth box) depth
            (box-direction box) 0)
      box)))

(defun build-item (item)
  (ecase (first item)
    (:g (new-glyph (second item) (third item)))
    (:glue
     (destructuring-bind (width stretch stretch-order shrink shrink-order subtype) (rest item)
       (let ((glue (new-node +glue+ subtype)))
         (setf (spacing-width glue) width
               (spacing-stretch glue) stretch
               (spacing-stretch-order glue) stretch-order
               (spacing-shrink glue) shrink
               (spacing-shrink-order glue) shrink-order)
         glue)))
    (:pen (new-penalty (second item)))
    (:kern (new-kern (second item) (third item)))
    (:disc
     (destructuring-bind (subtype penalty pre post replace) (rest item)
       (let ((disc (new-disc (if *lua-setters* (ldb (byte 16 0) penalty) penalty) subtype)))
         (setf (disc-pre disc) (build-list pre)
               (disc-post disc) (build-list post)
               (disc-replace disc) (build-list replace))
         disc)))
    (:math
     (destructuring-bind (subtype surround width stretch shrink) (rest item)
       (let ((math (new-math surround subtype)))
         (setf (spacing-width math) width
               (spacing-stretch math) stretch
               (spacing-shrink math) shrink)
         math)))
    (:box (build-box item))
    (:rule
     (destructuring-bind (width height depth) (rest item)
       (let ((rule (new-rule)))
         (setf (rule-width rule) width
               (rule-height rule) height
               (rule-depth rule) depth
               (rule-direction rule) 0)
         rule)))
    (:par
     (destructuring-bind (direction inter broken left right) (rest item)
       (let ((par (new-node +local-par+)))
         (setf (local-par-direction par) direction
               (local-par-inter-penalty par) inter
               (local-par-broken-penalty par) broken)
         (when left
           (setf (local-par-left-box par) (build-box left)
                 (local-par-left-width par) (second left)))
         (when right
           (setf (local-par-right-box par) (build-box right)
                 (local-par-right-width par) (second right)))
         par)))
    (:dir
     (let ((dir (new-node +dir+ (second item))))
       (setf (dir-direction dir) (third item))
       dir))
    (:adjust
     (let ((adjust (new-node +adjust+ (second item))))
       (setf (adjust-list adjust) (new-penalty (+ 7 (second item))))
       adjust))
    (:mark (new-node +mark+))
    (:boundary
     (let ((boundary (new-node +boundary+ (second item))))
       (setf (boundary-value boundary) (third item))
       boundary))))

(defun lua-list (items stream)
  (if (null items)
      (write-string "nil" stream)
      (progn
        (write-string "L{" stream)
        (loop for (item . more) on items
              do (lua-item item stream)
                 (when more (write-string "," stream)))
        (write-string "}" stream))))

(defun lua-box (spec stream)
  (if spec
      (format stream "B(~{~d~^,~})" (rest spec))
      (write-string "nil" stream)))

(defun lua-item (item stream)
  (ecase (first item)
    (:g (format stream "G(~d,~d)" (second item) (third item)))
    (:glue (format stream "S(~{~d~^,~})" (rest item)))
    (:pen (format stream "P(~d)" (second item)))
    (:kern (format stream "K(~d,~d)" (second item) (third item)))
    (:disc
     (destructuring-bind (subtype penalty pre post replace) (rest item)
       (format stream "D(~d,~d," subtype penalty)
       (lua-list pre stream)
       (write-string "," stream)
       (lua-list post stream)
       (write-string "," stream)
       (lua-list replace stream)
       (write-string ")" stream)))
    (:math (format stream "M(~{~d~^,~})" (rest item)))
    (:box (lua-box item stream))
    (:rule (format stream "R(~{~d~^,~})" (rest item)))
    (:par
     (destructuring-bind (direction inter broken left right) (rest item)
       (format stream "PAR(~d,~d,~d," direction inter broken)
       (lua-box left stream)
       (format stream ",~d," (if left (second left) 0))
       (lua-box right stream)
       (format stream ",~d)" (if right (second right) 0))))
    (:dir (format stream "DIR(~d,~d)" (second item) (third item)))
    (:adjust (format stream "ADJ(~d)" (second item)))
    (:mark (write-string "MARK()" stream))
    (:boundary (format stream "BND(~d,~d)" (second item) (third item)))))

(defparameter *lua-builders* "
function L(t)
  local head, tail
  for _, n in ipairs(t) do
    if tail then tail.next = n n.prev = tail else head = n end
    tail = n
  end
  return head
end
function G(f, c) local n = node.new('glyph') n.font = f n.char = c return n end
function S(w, st, sto, sh, sho, sub)
  local n = node.new('glue', sub)
  n.width = w n.stretch = st n.stretch_order = sto n.shrink = sh n.shrink_order = sho
  return n
end
function SPEC(w, st, sto, sh, sho)
  local n = node.new('glue_spec')
  n.width = w n.stretch = st n.stretch_order = sto n.shrink = sh n.shrink_order = sho
  return n
end
function P(v) local n = node.new('penalty') n.penalty = v return n end
function K(w, s) local n = node.new('kern', s) n.kern = w return n end
function D(s, p, pre, post, rep)
  local n = node.new('disc', s)
  n.penalty = p n.pre = pre n.post = post n.replace = rep
  return n
end
function M(s, sur, w, st, sh)
  local n = node.new('math', s)
  n.surround = sur n.width = w n.stretch = st n.shrink = sh
  return n
end
function B(w, h, d)
  local n = node.new('hlist')
  n.width = w n.height = h n.depth = d n.direction = 0
  return n
end
function R(w, h, d)
  local n = node.new('rule')
  n.width = w n.height = h n.depth = d n.direction = 0
  return n
end
function PAR(dir, inter, broken, left, lw, right, rw)
  local n = node.new('local_par')
  n.direction = dir n.pen_inter = inter n.pen_broken = broken
  n.box_left = left n.box_left_width = lw n.box_right = right n.box_right_width = rw
  return n
end
function DIR(s, d) local n = node.new('dir', s) n.direction = d return n end
function ADJ(s) local n = node.new('adjust', s) n.head = P(7 + s) return n end
function MARK() return node.new('mark') end
function BND(s, v) local n = node.new('boundary', s) n.value = v return n end
")

;;; Parameters are a property list with the slot names of PARAMETERS as keys; skips are
;;; (width stretch stretch-order shrink shrink-order); the club and widow penalties are an
;;; integer or a list.

(defparameter *default-parameters*
  '(:pardir 0 :pretolerance -1 :tolerance 10000 :emergency-stretch 0 :looseness 0
    :adjust-spacing 0 :tracing-lost-chars 0 :par-shape nil :adj-demerits 0 :protrude-chars 0 :line-penalty 10
    :last-line-fit 0 :double-hyphen-demerits 0 :final-hyphen-demerits 0 :hang-indent 0
    :hsize 6553600 :hang-after 1 :left-skip (0 0 0 0 0) :right-skip (0 0 0 0 0)
    :inter-line-penalty 0 :club 0 :widow 0 :broken-penalty 0 :tracing 0))

(defun parameter (plist key)
  (getf plist key (getf *default-parameters* key)))

(defun build-spec (values)
  (destructuring-bind (width stretch stretch-order shrink shrink-order) values
    (let ((spec (new-spec)))
      (setf (spacing-width spec) width
            (spacing-stretch spec) stretch
            (spacing-stretch-order spec) stretch-order
            (spacing-shrink spec) shrink
            (spacing-shrink-order spec) shrink-order)
      spec)))

(defun build-parameters (plist)
  (flet ((value (key) (parameter plist key)))
    (let ((club (value :club))
          (widow (value :widow))
          (inter (value :inter-line-penalty)))
      (make-parameters
       :pardir (value :pardir)
       :pretolerance (value :pretolerance)
       :tracing-paragraphs (value :tracing)
       :tolerance (value :tolerance)
       :emergency-stretch (value :emergency-stretch)
       :looseness (value :looseness)
       :adjust-spacing (value :adjust-spacing)
       :par-shape (and (value :par-shape) (coerce (value :par-shape) 'vector))
       :adj-demerits (value :adj-demerits)
       :protrude-chars (value :protrude-chars)
       :line-penalty (value :line-penalty)
       :last-line-fit (value :last-line-fit)
       :double-hyphen-demerits (value :double-hyphen-demerits)
       :final-hyphen-demerits (value :final-hyphen-demerits)
       :hang-indent (value :hang-indent)
       :hsize (value :hsize)
       :hang-after (value :hang-after)
       :left-skip (build-spec (value :left-skip))
       :right-skip (build-spec (value :right-skip))
       :inter-line-penalty (if (listp inter) 0 inter)
       :club-penalty (if (listp club) 0 club)
       :club-penalties (and (consp club) (coerce club 'vector))
       :widow-penalty (if (listp widow) 0 widow)
       :widow-penalties (and (consp widow) (coerce widow 'vector))
       :broken-penalty (value :broken-penalty)))))

(defun lua-parameters (plist stream)
  (flet ((value (key) (parameter plist key))
         (penalties (value)
           (if (listp value) (format nil "{~{~d~^,~}}" value) (format nil "~d" value))))
    (format stream "{pardir='~a',pretolerance=~d,tracingparagraphs=~d,tolerance=~d,~
                    emergencystretch=~d,looseness=~d,adjustspacing=~d,adjdemerits=~d,~
                    protrudechars=~d,linepenalty=~d,lastlinefit=~d,doublehyphendemerits=~d,~
                    finalhyphendemerits=~d,hangindent=~d,hsize=~d,hangafter=~d,~
                    leftskip=SPEC(~{~d~^,~}),rightskip=SPEC(~{~d~^,~}),~
                    interlinepenalty=~a,clubpenalty=~a,widowpenalty=~a,brokenpenalty=~d"
            (if (zerop (value :pardir)) "TLT" "TRT")
            (value :pretolerance) (value :tracing) (value :tolerance) (value :emergency-stretch)
            (value :looseness) (value :adjust-spacing) (value :adj-demerits)
            (value :protrude-chars) (value :line-penalty) (value :last-line-fit)
            (value :double-hyphen-demerits) (value :final-hyphen-demerits)
            (value :hang-indent) (value :hsize) (value :hang-after)
            (value :left-skip) (value :right-skip)
            (penalties (value :inter-line-penalty)) (penalties (value :club))
            (penalties (value :widow)) (value :broken-penalty))
    (when (value :par-shape)
      (format stream ",parshape={~{{~d,~d}~^,~}}"
              (loop for (indent . width) in (value :par-shape) collect indent collect width)))
    (write-string "}" stream)))

;;; Random paragraphs.

(defparameter *paragraph-end* '((:pen 10000) (:glue 0 65536 2 0 0 15)))

(defun random-letter (font)
  (list :g font (between 97 122)))

(defun random-text (font max)
  (loop repeat (between 1 max) collect (random-letter font)))

(defun random-discretionary (font)
  "A list of one discretionary, or of a first and second one."
  (let ((penalty (pick 50 50 0 100 (between -200 400)))
        (hyphen (list :g font 45)))
    (cond ((chance 0.12)
           (list (list :disc 4 penalty
                       (list (random-letter font) hyphen)
                       (random-text font 2)
                       (and (chance 0.7) (random-text font 2)))
                 (list :disc 5 penalty
                       (list (random-letter font) (random-letter font) hyphen)
                       (and (chance 0.8) (random-text font 1))
                       (random-text font 3))))
          (t
           (list (list :disc (pick 0 1 2 3 3) penalty
                       (cond ((chance 0.8) (list hyphen))
                             ((chance 0.5) (list (random-letter font) hyphen)))
                       (and (chance 0.15) (random-text font 2))
                       (and (chance 0.15)
                            (if (chance 0.3)
                                (list (random-letter font) (list :kern (between -30000 30000) 0)
                                      (random-letter font))
                                (random-text font 2)))))))))

(defun random-word ()
  (let ((font (pick 1 1 1 2)))
    (loop for i from 0 to (between 0 5)
          when (chance (if (plusp i) 0.15 0.08))
            collect (list :kern (between -40000 40000) (pick 0 0 2)) into items
          when (and (plusp i) (chance 0.25))
            append (random-discretionary font) into items
          collect (random-letter font) into items
          finally (return (if (chance 0.12)
                              (append items
                                      (list (list :disc (pick 0 1 2 3) (pick 50 0 200)
                                                  (and (chance 0.7) (list (list :g font 45)))
                                                  nil
                                                  (and (chance 0.4) (list (list :g font 45))))))
                              items)))))

(defun random-pair-word ()
  "A word that is mostly first and second discretionaries."
  (let ((font (pick 1 1 2)))
    (loop repeat (between 1 3)
          collect (random-letter font)
          append (let ((penalty (pick 50 0 100)))
                   (list (list :disc 4 penalty
                               (list (random-letter font) (list :g font 45))
                               (random-text font 2)
                               (and (chance 0.6) (random-text font 2)))
                         (list :disc 5 penalty
                               (list (random-letter font) (random-letter font) (list :g font 45))
                               (and (chance 0.7) (random-text font 1))
                               (random-text font 3))))
          collect (random-letter font))))

(defun random-pair-case (&rest overrides)
  (list :items (append (list '(:par 0 0 0 nil nil))
                       (loop with words = (between 2 7)
                             for i from 1 to words
                             append (random-pair-word)
                             when (< i words) collect (random-space))
                       *paragraph-end*)
        :params (append overrides
                        (list :hsize (pt (between 25 90)) :tolerance 10000
                              :adjust-spacing (pick 0 0 2) :protrude-chars (pick 0 0 2)
                              :broken-penalty (pick 0 100)))))

(defun random-space ()
  (list :glue (between 150000 300000) (between 0 200000) 0 (between 0 100000) 0 (pick 0 13 14)))

(defun random-separator ()
  "Items between two words."
  (let ((space (random-space)))
    (case (random 24)
      ((0 1) (list (list :pen (pick 0 50 -50 200 10000 (between -300 300))) space))
      (2 (list space (list :pen (pick 0 100 10000 (between -300 300)))))
      (3 (list (list :kern (between -50000 100000) (pick 1 3)) space))
      (4 (list (list :pen -10000)))
      (5 (list space (list :box (between 0 600000) (between 0 500000) (between 0 200000)) space))
      (6 (list space (list :rule (between 0 300000) (between 0 500000) (between 0 200000))))
      (7 (list (list :mark) space))
      (8 (list (list :adjust (pick 0 0 1)) space))
      (9 (list space space))
      (10 (list (list :glue (between 0 200000) (between 1 3) (between 1 4) 0 0 0)))
      (11 (list (list :kern (between 0 100000) 1)))
      (12 (list (list :boundary (pick 0 1 2 2 3) (between 0 3)) space))
      (13 (list space (list :boundary 2 (between 0 3))))
      (t (list space)))))

(defun random-math ()
  (let ((surround (pick 0 0 (between 0 100000)))
        (skip (if (chance 0.25)
                  (list (between 0 200000) (between 0 100000) (between 0 50000))
                  (list 0 0 0))))
    (append (list (list* :math 0 surround skip))
            (random-text 1 3)
            (when (chance 0.5) (cons (random-space) (random-text 1 2)))
            (when (chance 0.2) (list (list :pen (between -100 500))))
            (list (list* :math 1 surround skip)))))

(defun random-local-par (&optional first)
  "Only the first one has boxes: the reference frees the boxes of a later one that a line
break discards while breakpoints still refer to them."
  (flet ((box () (and first (chance 0.15) (list :box (between 0 400000) 300000 0))))
    (list :par 0
          (if (chance 0.15) (between -200 200) 0)
          (if (chance 0.15) (between -200 200) 0)
          (box)
          (box))))

(defun random-items (words)
  (append
   (list (random-local-par t))
   (when (chance 0.5) (list (list :box (pick 0 0 655360 1310720) 0 0)))
   (loop for i from 0 below words
         append (cond ((chance 0.08) (random-math))
                      ((chance 0.04)
                       (append (list (list :dir 0 (pick 1 1 0)))
                               (random-word)
                               (when (chance 0.5) (cons (random-space) (random-word)))
                               (list (list :dir 1 (pick 1 1 0)))))
                      (t (random-word)))
         when (< i (1- words))
           append (random-separator)
         when (chance 0.03)
           collect (random-local-par))
   (case (random 12)
     (0 (list (list :glue 0 65536 2 0 0 15)))
     (1 (list (list :pen 10000) (list :glue 0 0 0 0 0 15)))
     (2 (list (list :pen 10000) (list :glue (between 0 300000) 65536 (between 1 4) 0 0 15)))
     (t *paragraph-end*))))

(defun random-skip ()
  (if (chance 0.75)
      '(0 0 0 0 0)
      (list (between -100000 400000)
            (pick 0 0 (between 0 300000)) (pick 0 0 0 2)
            (pick 0 (between 0 100000)) 0)))

(defun random-penalties ()
  (if (chance 0.8)
      (pick 0 0 150 (between -300 300))
      (loop repeat (between 1 4) collect (between -200 300))))

(defun random-parameters ()
  (let ((hsize (pt (between 50 260))))
    (list :pardir (pick 0 0 0 1)
          :pretolerance (pick -1 -1 100 200 1000 10000)
          :tolerance (pick 200 500 2000 10000 10000 10000 (between 0 400))
          :emergency-stretch (pick 0 0 0 (between 0 2000000))
          :looseness (pick 0 0 0 0 1 -1 2 -2)
          :adj-demerits (pick 0 10000 10000 (between -5000 50000))
          :line-penalty (pick 10 10 0 200 (between -50 300))
          :double-hyphen-demerits (pick 0 10000 (between -5000 20000))
          :final-hyphen-demerits (pick 0 5000 (between -5000 20000))
          :hang-indent (pick 0 0 0 (pt 20) (- (pt 15)))
          :hang-after (pick 1 1 2 -1 -2 0)
          :hsize hsize
          :par-shape (and (chance 0.15)
                          (loop repeat (between 1 4)
                                collect (cons (pt (between 0 30))
                                              (- hsize (pt (between 0 40))))))
          :left-skip (random-skip)
          :right-skip (random-skip)
          :inter-line-penalty (random-penalties)
          :club (random-penalties)
          :widow (random-penalties)
          :broken-penalty (pick 0 0 100 (between -100 300))
          :protrude-chars (pick 0 0 0 1 2 2)
          :adjust-spacing (pick 0 0 0 1 2 2 3)
          :last-line-fit (pick 0 0 0 500 1000 1000))))

(defun random-case (&rest overrides)
  (list :items (random-items (between 1 14))
        :params (append overrides (random-parameters))))

(defun without-some-chars (items)
  "ITEMS with some glyphs replaced by characters their font lacks, or set in the Lua font."
  (loop for item in items
        collect (case (first item)
                  (:g (case (random 9)
                        ((0 1) (list :g (pick 1 2) (pick 128 200 255 256 8211 #x1F600)))
                        ((2 3) (list :g 3 (third item)))
                        (t item)))
                  (:disc
                   (destructuring-bind (subtype penalty &rest texts) (rest item)
                     (list* :disc subtype penalty (mapcar #'without-some-chars texts))))
                  (t item))))

(defun case-items (case) (getf case :items))
(defun case-params (case) (getf case :params))

;;; Shrinking.

(defun without-range (list start end)
  (append (subseq list 0 start) (nthcdr end list)))

(defun shorter-lists (list)
  "LIST without ever smaller pieces, largest first."
  (loop for piece = (ceiling (length list) 2) then (floor piece 2)
        while (plusp piece)
        append (loop for start from 0 below (length list) by piece
                     collect (without-range list start (min (length list) (+ start piece))))))

(defun simpler-items (item)
  (case (first item)
    (:disc
     (destructuring-bind (subtype penalty pre post replace) (rest item)
       (append (when pre (list (list :disc subtype penalty nil post replace)))
               (when post (list (list :disc subtype penalty pre nil replace)))
               (when replace (list (list :disc subtype penalty pre post nil)))
               (unless (zerop penalty) (list (list :disc subtype 0 pre post replace)))
               (when (< 0 subtype 4) (list (list :disc 0 penalty pre post replace))))))
    (:glue
     (destructuring-bind (width stretch stretch-order shrink shrink-order subtype) (rest item)
       (append (unless (zerop shrink)
                 (list (list :glue width stretch stretch-order 0 0 subtype)))
               (unless (zerop stretch)
                 (list (list :glue width 0 0 shrink shrink-order subtype)))
               (unless (zerop subtype)
                 (list (list :glue width stretch stretch-order shrink shrink-order 0))))))
    (:par
     (unless (equal item '(:par 0 0 0 nil nil))
       (list '(:par 0 0 0 nil nil))))
    (:g (unless (equal item '(:g 1 97)) (list '(:g 1 97))))))

(defun well-formed-p (items)
  "A local_par first, a glue last, and the two discretionaries of a pair together."
  (and (eq (first (first items)) :par)
       (eq (first (first (last items))) :glue)
       (loop for (item next) on items
             for previous = nil then current
             for current = item
             always (and (or (not (equal (subseq item 0 (min 2 (length item))) '(:disc 4)))
                             (equal (subseq next 0 (min 2 (length next))) '(:disc 5)))
                         (or (not (equal (subseq item 0 (min 2 (length item))) '(:disc 5)))
                             (and previous
                                  (equal (subseq previous 0 (min 2 (length previous)))
                                         '(:disc 4))))))))

(defun simpler-cases (case)
  (remove-if-not (lambda (candidate) (well-formed-p (case-items candidate)))
                 (simpler-cases* case)))

(defun simpler-cases* (case)
  (let ((items (case-items case))
        (params (case-params case)))
    (flet ((with-items (items) (list :items items :params params)))
      (append
       (mapcar #'with-items (shorter-lists items))
       (loop for (key value) on params by #'cddr
             unless (equal value (getf *default-parameters* key))
               collect (list :items items
                             :params (loop for (k v) on params by #'cddr
                                           unless (eq k key) collect k and collect v)))
       (loop for item in items
             for i from 0
             append (loop for simpler in (simpler-items item)
                          collect (with-items (append (subseq items 0 i) (list simpler)
                                                      (nthcdr (1+ i) items)))))))))

(defun shrink-case (case fails-p &key (limit 400))
  "The smallest case found for which FAILS-P is still true."
  (let ((runs 0))
    (loop for simpler = (find-if (lambda (candidate)
                                   (and (< runs limit)
                                        (progn (incf runs) (funcall fails-p candidate))))
                                 (simpler-cases case))
          while simpler do (setf case simpler))
    case))
