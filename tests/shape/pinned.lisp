(in-package :lisptex.shape.tests)

;;; Small lists that show what the passes do. A list is written as a string in which a
;;; discretionary shows as {pre|post|replace}, a kern as ~ and a boundary as !. In the font ff
;;; gives g, fi gives h, gi gives c, and there is a kern between a and v.

(defparameter *pinned-program*
  '(() ((118 5)) () () () () ((102 0 103) (105 0 104)) ((105 0 99)) () ()))

(defparameter *pinned-font*
  (fonts:load-tfm (coerce (fonts:write-tfm (dense-tfm nil *pinned-program*)) 'fonts:octets)))

(defun pinned-shaper (&rest parameters)
  (let ((table (hyph:make-language-table)))
    (hyph:lang-new 0 table)
    (let ((language (hyph:lang-new 1 table)))
      (hyph:load-patterns language "a1b")
      (hyph:load-hyphenation language "ba-ba-ab ca{x}{y}{bc}d"))
    (apply #'make-shaper :find-font (constantly *pinned-font*) :languages table
                         :hyphen-penalty 50 :ex-hyphen-penalty 60 :automatic-hyphen-penalty 70
                         parameters)))

(defun characters (string &key (left 1) (right 1) (language 1) (uc-hyph 1))
  (loop for char across string
        collect (cond ((char= char #\Space) (new-node +glue+))
                      ((char= char #\!) (new-node +boundary+ +cancel-boundary+))
                      (t (new-character 1 (char-code char)
                                        (pack-language-data uc-hyph language left right))))))

(defun nodes-text (head)
  (with-output-to-string (s)
    (do-nodes (node head)
      (typecase node
        (glyph (write-char (code-char (glyph-char node)) s))
        (glue (write-char #\Space s))
        (kern (write-char #\~ s))
        (boundary (write-char #\! s))
        (disc (format s "{~a|~a|~a}" (nodes-text (disc-pre node)) (nodes-text (disc-post node))
                      (nodes-text (disc-replace node))))))))

(defun headed (nodes)
  (let ((head (new-node +temp+)))
    (link-items (cons head nodes))
    head))

(defun hyphenated (string &key shaper (left 1) (right 1) (language 1) (uc-hyph 1))
  (let ((head (headed (characters string :left left :right right :language language
                                         :uc-hyph uc-hyph))))
    (hyphenate (or shaper (pinned-shaper)) head (tail-of-list head))
    (values (nodes-text (node-next head)) head)))

(p:define-test patterns-and-minima
  (p:is string= "a{-||}bca{-||}b" (hyphenated "abcab"))
  (p:is string= "abca{-||}b" (hyphenated "abcab" :left 2))
  (p:is string= "a{-||}bcab" (hyphenated "abcab" :right 2))
  (p:is string= "abcab" (hyphenated "abcab" :left 0))
  (p:is string= "abcab" (hyphenated "abcab" :language 0))
  (p:is string= "Abca{-||}b" (hyphenated "Abcab" :left 2))
  (p:is string= "Abcab" (hyphenated "Abcab" :uc-hyph 0)))

(p:define-test exceptions
  (p:is string= "ba{-||}ba{-||}ab" (hyphenated "babaab" :left 3 :right 3))
  (p:is string= "ca{x|y|bc}d" (hyphenated "cabcd")))

(p:define-test explicit-hyphens
  (p:is string= "ca{-||-}ab" (hyphenated "ca-ab"))
  (p:is string= "ca-{-||-}ab" (hyphenated "ca--ab"))
  (p:is string= "ca-ab" (hyphenated "ca-ab" :shaper (pinned-shaper :automatic-hyphen-mode 2)))
  (p:is string= "{-||-}ca" (hyphenated "-ca"))
  (p:is string= "-ca" (hyphenated "-ca" :shaper (pinned-shaper :automatic-hyphen-mode 1)))
  (loop for (mode penalty) in '((0 60) (1 50) (4 70) (9 60))
        for head = (nth-value 1 (hyphenated "c-c" :shaper (pinned-shaper
                                                           :hyphen-penalty-mode mode)))
        for disc = (node-next (node-next head))
        do (p:is = +automatic-disc+ (node-subtype disc))
           (p:is = penalty (disc-penalty disc))))

(defun shaped (string &key (mode 0) kerning)
  (let* ((shaper (pinned-shaper :discretionary-ligature-mode mode))
         (parts (uiop:split-string string :separator "{}"))
         (nodes (loop for part in parts
                      for bars = (uiop:split-string part :separator "|")
                      append (if (rest bars)
                                 (let ((disc (new-disc 50 +explicit-disc+)))
                                   (destructuring-bind (pre post replace) bars
                                     (setf (disc-pre disc) (link-items (characters pre))
                                           (disc-post disc) (link-items (characters post))
                                           (disc-replace disc) (link-items (characters replace))))
                                   (list disc))
                                 (characters part))))
         (head (headed nodes)))
    (ligature shaper head (tail-of-list head))
    (if kerning
        (nodes-text (node-kerning shaper (node-next head)))
        (values (nodes-text (node-next head)) head))))

(p:define-test ligatures-across-discretionaries
  (p:is string= "cg ch cc" (shaped "cff cfi cffi"))
  (p:is string= "cfic" (shaped "cf!ic"))
  (p:is string= "c{f-|i|h}c" (shaped "cf{-||}ic"))
  (p:is string= "c{f-|h|c}c" (shaped "cf{-||}fic")))

(p:define-test adjacent-discretionaries
  (p:is string= "c{f-|h|c}{f-|i|g-}" (shaped "cf{-||}f{-||}i"))
  (p:is string= "c{f-|h|c}" (shaped "cf{-||}f{-||}i" :mode 1))
  (p:is string= "c{g-|i|c}" (shaped "cf{-||}f{-||}i" :mode 2)))

(p:define-test pinned-ligatures-and-kerns-agree-with-luatex
  (flet ((item (code) (list 'glyph code (1+ (length *real-fonts*)) 0 1 1 1 1 nil)))
    (let* ((octets (fonts:write-tfm (dense-tfm nil *pinned-program*)))
           (hyphen (list 'disc +explicit-disc+ 50 (list (item 45)) '() '() nil))
           (cases (loop for word in '((99 102 - 102 105 99) (99 102 - 105 99) (97 - 118 99)
                                      (99 102 - 102 - 105) (97 118 99) (102 102 105))
                        append
                        (loop for mode from 0 to 2
                              collect (make-shape-case
                                       :items (loop for part in word
                                                    collect (if (eq part '-) hyphen (item part)))
                                       :head-p t
                                       :parameters (substitute-default
                                                    :discretionary-ligature-mode mode)
                                       :languages (loop for nil in *languages*
                                                        collect (default-values
                                                                 *language-parameters*)))))))
      (p:is eq nil (compare-cases (list octets) cases)))))

(p:define-test breaks-after-a-word-agree-with-luatex
  (flet ((item (code) (list 'glyph code 3 2 2 2 1 1 nil)))
    (p:is eq nil
          (compare-cases
           '()
           (loop for neighbour in '(("glue" "width" 1001 "stretch" 1002 "shrink" 1003)
                                    ("kern" "kern" 1001 "expansion_factor" 1002)
                                    ("hlist" "width" 1001 "depth" 1002 "height" 1003)
                                    ("vlist" "width" 1001 "depth" 1002 "height" 1003)
                                    ("rule" "width" 1001 "depth" 1002 "height" 1003)
                                    ("rule") ("dir" "level" 3)
                                    ("ins" "cost" 1001 "depth" 1002 "height" 1003))
                 collect (make-shape-case
                          :items (list (item 102) (item 108) (list* 'other (first neighbour) 0 nil (rest neighbour))
                                       (list 'other "glue" 0 nil))
                          :head-p t :parameters (default-values *parameters*)
                          :languages (substitute '(45 98 0 0 3) nil (list '(45 0 0 0 0) nil
                                                                          '(45 0 0 0 0)
                                                                          '(45 0 0 0 0)))))))))

(p:define-test formulas-agree-with-luatex
  (flet ((case-of (string)
           (make-shape-case
            :items (loop for char across string
                         collect (case char
                                   (#\< (list 'other "math" 0 nil))
                                   (#\> (list 'other "math" 1 nil))
                                   (#\Space (list 'other "glue" 0 nil))
                                   (t (list 'glyph (char-code char) 1 1 1 1 1 1 nil))))
            :head-p t :parameters (default-values *parameters*)
            :languages (loop for nil in *languages*
                             collect (default-values *language-parameters*)))))
    (p:is eq nil (compare-cases '() (mapcar #'case-of
                                            '("a <abc> abc" "a <abc> abc <abc> abc"
                                              "a <abc <abc> abc> abc" "a <abc" "a > abc abc"))))))

(p:define-test kerns
  (p:is string= "a~vc" (shaped "avc" :kerning t))
  (p:is string= "a{-||~}vc" (shaped "a{-||}vc" :kerning t)))

;; TAIL can be NIL, which LuaTeX reads as the node at address 0.
(p:define-test the-kern-pass-runs-without-a-tail
  (let ((head (headed (characters "avc"))))
    (p:is eq nil (new-ligkern (pinned-shaper) head nil :ligaturing :disabled))
    (p:is string= "a~vc" (nodes-text (node-next head)))))

(defun fresh-random-list ()
  (link-items (cons (new-node +temp+)
                    (mapcar #'build-item (random-items (1+ (length *real-fonts*)))))))

(defun dumped (head) (with-output-to-string (s) (dump-list head nil nil s)))

(p:define-test engine-entry-points-run-the-same-passes
  (let ((shaper (build-shaper (list (random-dense-font)))) (seen '()))
    (loop repeat 200
          do (let* ((head (fresh-random-list))
                    (other (copy-node-list head)))
               (new-hyphenation shaper head (tail-of-list head))
               (new-ligkern shaper head (tail-of-list head))
               (new-hyphenation shaper other (tail-of-list other)
                                (lambda (h tail) (hyphenate shaper h tail)))
               (new-ligkern shaper other (tail-of-list other)
                            :ligaturing (lambda (h tail) (node-ligaturing shaper h tail))
                            :kerning (lambda (h tail)
                                       (when (node-next h) (node-kerning shaper (node-next h)
                                                                         tail))))
               (unless (string= (dumped head) (dumped other)) (push (dumped head) seen))))
    (p:is equal '() seen))
  (let* ((head (headed (characters "abcab")))
         (tail (tail-of-list head)))
    (new-hyphenation (pinned-shaper) head tail :disabled)
    (p:is eq tail (new-ligkern (pinned-shaper) head tail :ligaturing :disabled
                                                         :kerning :disabled))
    (p:is string= "abcab" (nodes-text (node-next head)))))

;;; Ligaturing up to a node inside a word leaves the right boundary character before the rest of
;;; the word. A second pass then runs the program of that character.

(defparameter *split-word-driver* "
local d, head, tail, last = node.direct
for i, char in ipairs{98, 98, 97, 98} do
  local n = d.new('glyph', 1)
  d.setfont(n, font.id('dense'), char)
  if tail then d.setlink(tail, n) else head = n end
  tail = n
  if i == 2 then last = n end
end
head = d.ligaturing(head, last)
head = d.ligaturing(head)
local out = io.open('out.txt', 'w')
for n in d.traverse(head) do out:write(string.format('%d ', d.getchar(n))) end
out:close()
")

(p:define-test the-right-boundary-character-ligatures-with-what-follows
  (let* ((octets (fonts:write-tfm
                  (dense-tfm 104 (append (loop for code in *dense-codes*
                                               collect (and (= code 104) '((97 0 99))))
                                         '(nil)))))
         (font (fonts:load-tfm octets))
         (shaper (make-shaper :find-font (constantly font)))
         (glyphs (loop for char in '(98 98 97 98) collect (new-glyph 1 char)))
         (head (link-items glyphs)))
    (setf head (node-ligaturing shaper head (second glyphs))
          head (node-ligaturing shaper head))
    (let ((ours (format nil "~{~d ~}" (loop for node = head then (node-next node)
                                            while node collect (glyph-char node)))))
      (p:is equal "98 98 99 98 -2 " ours)
      (p:is equal ours
            (nth-value 1 (lisptex.nodes.tests::run-luatex
                          "\\font\\dense=dense\\relax\\directlua{dofile('driver.lua')}"
                          "dense.tfm" (map 'string #'code-char octets)
                          "driver.lua" *split-word-driver*))))))

;;; Discretionaries from \\discretionary, whose parts point back at their heads, against those that
;;; Lua fills, whose parts do not.

(defparameter *discretionary-driver* "
local out = io.open('out.txt', 'w')
local function items(n)
  local t = {}
  while n do
    local kind = node.type(n.id)
    if kind == 'glyph' then t[#t + 1] = n.char
    elseif kind == 'kern' then t[#t + 1] = 'k' .. n.kern
    elseif kind == 'disc' then
      t[#t + 1] = '{' .. items(n.pre) .. '|' .. items(n.post) .. '|' .. items(n.replace) .. '}'
    else t[#t + 1] = kind end
    n = n.next
  end
  return table.concat(t, ' ')
end
function filled(before, pre, post, replace, after)
  local function glyphs(text)
    local head, tail
    for char in text:gmatch('.') do
      local n = node.new('glyph', 1)
      n.font, n.char, n.lang = font.current(), char:byte(), 0
      if head then tail.next, n.prev = n, tail else head = n end
      tail = n
    end
    return head
  end
  local disc = node.new('disc', 0)
  disc.pre, disc.post, disc.replace = glyphs(pre), glyphs(post), glyphs(replace)
  local head, last = glyphs(before), glyphs(after)
  node.tail(head).next, disc.prev = disc, node.tail(head)
  disc.next, last.prev = last, disc
  node.write(head)
end
function report() out:write(items(tex.box[0].head), '\\n') out:flush() end
")

(defun coded-items (head)
  (format nil "~{~a~^ ~}"
          (loop for node = head then (node-next node)
                while node
                collect (etypecase node
                          (glyph (glyph-char node))
                          (kern (format nil "k~d" (kern-width node)))
                          (disc (format nil "{~a|~a|~a}" (coded-items (disc-pre node))
                                        (coded-items (disc-post node))
                                        (coded-items (disc-replace node))))))))

(defun shaped-discretionary (shaper parts attached)
  (destructuring-bind (before pre post replace after) parts
    (flet ((glyphs (text) (link-items (characters text :language 0))))
      (let ((disc (new-disc 0 +discretionary-disc+)))
        (loop for (part text) in `((:pre ,pre) (:post ,post) (:replace ,replace))
              for list = (glyphs text)
              do (cond (attached (attach-disc-part disc part list))
                       (t (ecase part
                            (:pre (setf (disc-pre disc) list))
                            (:post (setf (disc-post disc) list))
                            (:replace (setf (disc-replace disc) list))))))
        (let ((head (headed (append (characters before :language 0) (list disc)
                                    (characters after :language 0)))))
          (new-ligkern shaper head (tail-of-list head))
          (coded-items (node-next head)))))))

(defun random-letters (low high)
  (coerce (loop repeat (between low high) collect (pick-from "avwoyfi")) 'string))

(p:define-test kerns-next-to-the-parts-of-discretionaries-agree-with-luatex
  (let* ((cases (cons '("a" "v" "" "v" "a")
                      (loop repeat 400
                            collect (list (random-letters 1 2) (random-letters 0 2)
                                          (random-letters 0 2) (random-letters 0 2)
                                          (random-letters 1 2)))))
         (out (nth-value
               1 (lisptex.nodes.tests::run-luatex
                  (format nil "\\font\\f=cmr10 \\f \\directlua{dofile('driver.lua')}~%~
                               ~:{\\setbox0\\hbox{~a\\discretionary{~a}{~a}{~a}~a}\\directlua{report()}~%~}~
                               ~:{\\setbox0\\hbox{\\directlua{filled('~a','~a','~a','~a','~a')}}~
                               \\directlua{report()}~%~}"
                          cases cases)
                  "driver.lua" *discretionary-driver*)))
         (theirs (butlast (uiop:split-string out :separator '(#\Newline))))
         (font (fonts:load-tfm (font-octets "cmr10") :size -1000))
         (shaper (make-shaper :find-font (constantly font)
                              :languages (hyph:make-language-table))))
    (flet ((ours (attached)
             (loop for case in cases collect (shaped-discretionary shaper case attached))))
      (let* ((attached (ours t)) (filled (ours nil)))
        (p:is string/= (first attached) (first filled))
        (p:is equal nil (loop for case in (append cases cases)
                              for mine in (append attached filled)
                              for reference = (pop theirs)
                              unless (equal mine reference)
                                return (list case :lisptex mine :luatex reference)))))))

;;; Ligaturing removes boundaries and the kern pass removes glyphs that nobody sees. If that leaves
;;; nothing, LuaTeX stops with a failed assertion: \hbox{\boundary 0} is enough.

(defparameter *vanishing-kinds* '(:boundary :boundary :word-boundary :ghost :ghost :dirs :kern)
  "Nodes that a pass removes, and some that stay.")

(defun vanishing-nodes (kind)
  (ecase kind
    (:boundary (list (new-node +boundary+ +cancel-boundary+)))
    (:word-boundary (list (new-node +boundary+ +word-boundary+)))
    (:ghost (let ((glyph (new-node +glyph+ 4)))
              (setf (glyph-char glyph) 97)
              (list glyph)))
    (:dirs (list (new-node +dir+ 0) (new-node +dir+ 1)))
    (:kern (list (new-node +kern+ 1)))))

(defun vanishing-lua (kind)
  (ecase kind
    (:boundary "n('boundary',0)")
    (:word-boundary "n('boundary',3)")
    (:ghost "n('glyph',4,'char',97)")
    (:dirs "n('dir',0,'dir','+TRT') n('dir',1,'dir','-TRT')")
    (:kern "n('kern',1)")))

(defun our-remains (kinds)
  "The types of the nodes left of KINDS, or :STOPPED."
  (let ((head (headed (mapcan #'vanishing-nodes kinds)))
        (shaper (pinned-shaper)))
    (handler-case
        (progn (new-hyphenation shaper head (tail-of-list head))
               (new-ligkern shaper head (tail-of-list head))
               (loop for node = (node-next head) then (node-next node)
                     while node collect (node-id node)))
      (shape-error () :stopped))))

(defun luatex-remains (kinds direction)
  (with-scratch (directory)
    (flet ((path (name) (merge-pathnames name directory)))
      (write-octet-text
       (format nil "\\catcode`\\{=1 \\catcode`\\}=2
\\directlua{tex.enableprimitives('',tex.extraprimitives())
function n(id,subtype,field,value)
  local new = node.new(id,subtype) if field then new[field] = value end node.write(new) end}
\\setbox2\\hbox dir ~a{\\directlua{~{~a ~}}}
\\directlua{local out = io.open('out.txt','w') out:write('(')
for item in node.traverse(tex.box[2].list) do out:write(item.id,' ') end
out:write(')') out:close()}\\end~%" direction (mapcar #'vanishing-lua kinds))
       (path "oracle.tex"))
      (let ((status (nth-value 2 (uiop:run-program
                                  (list "bash" "-c"
                                        "ulimit -v 2000000; ulimit -c 0; exec timeout 20 \"$@\""
                                        "luatex" (namestring (luatex-path)) "--ini"
                                        "--interaction=batchmode" "oracle.tex")
                                  :directory directory :output nil :ignore-error-status t))))
        (cond ((probe-file (path "out.txt"))
               (values (read-from-string (read-octet-text (path "out.txt")))))
              ((= status 134) :stopped)
              (t (list :status status)))))))

(defun remains-difference (case)
  (destructuring-bind (direction . kinds) case
    (let ((theirs (luatex-remains kinds direction))
          (ours (our-remains kinds)))
      (unless (equal ours theirs)
        (list :case case :luatex theirs :lisptex ours)))))

(p:define-test lists-that-vanish-stop-the-run-as-in-luatex
  (p:is eq :stopped (our-remains '(:boundary)))
  (p:is eq :stopped (our-remains '(:ghost)))
  (p:is equal '() (our-remains '()))
  (p:is equal nil (remains-difference '("TRT" :boundary)))
  (p:is equal nil (remains-difference '("TLT" :ghost)))
  (agrees (lambda (cases) (every-case-right-p #'remains-difference cases :seconds 60))
          (make-instance 'batch-generator
                         :size (trials)
                         :make (lambda ()
                                 (cons (pick "TLT" "TRT" "LTL" "RTT")
                                       (loop repeat (between 0 4)
                                             collect (pick-from *vanishing-kinds*))))
                         :simplify (lambda (case)
                                     (mapcar (lambda (kinds) (cons (first case) kinds))
                                             (shorter-lists (rest case)))))))
