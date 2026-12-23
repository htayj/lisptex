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
