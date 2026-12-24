(in-package :lisptex.engine.tests)

;;; The M3 families build boxes and paragraphs inside \setbox and then show them, so no page is
;;; made. A program is a list of atoms (i a b): i picks a fragment of TeX or Lua out of a
;;; section of builder-fragments.txt, a and b fill its placeholders:
;;;   @a @b  the numbers themselves      @s @t  small numbers
;;;   @d @e  dimensions                  @n     a penalty
;;;   @c     a character code            @r     a box register
;;;   @w     three words

(defun read-fragments (&rest files)
  (let ((sections (make-hash-table :test #'equal))
        (current nil))
    (dolist (file files)
      (with-open-file (in (asdf:system-relative-pathname "lisptex-engine" file)
                          :external-format :latin-1)
        (loop for line = (read-line in nil)
              while line
              do (if (and (> (length line) 3) (string= "== " line :end2 3))
                     (setf current (subseq line 3)
                           (gethash current sections) '())
                     (push line (gethash current sections))))))
    (loop for name being the hash-keys of sections using (hash-value lines)
          do (setf (gethash name sections) (coerce (reverse lines) 'vector)))
    sections))

(defparameter *fragments*
  (read-fragments "tests/engine/builder-fragments.txt" "tests/engine/page-fragments.txt"))

(defun section (name)
  (or (gethash name *fragments*) (error "no fragments ~A" name)))

(defun words (a b)
  (let ((words (section "words")))
    (format nil "~A ~A ~A" (pick words a) (pick words (+ a b)) (pick words (* 7 b)))))

(defun fill-fragment (fragment a b)
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length fragment))
          do (let ((char (char fragment i)))
               (cond ((and (char= char #\@) (< (1+ i) (length fragment))
                           (find (char fragment (1+ i)) "abstdencrw"))
                      (ecase (char fragment (1+ i))
                        (#\a (format out "~D" a))
                        (#\b (format out "~D" b))
                        (#\s (format out "~D" (mod a 10)))
                        (#\t (format out "~D" (mod b 5)))
                        (#\d (format out "~D.~Dpt" (- (mod a 37) 6) (mod b 10)))
                        (#\e (format out "~Dpt" (mod b 29)))
                        (#\n (format out "~D" (- (mod (+ (* a 37) b) 12000) 1000)))
                        (#\c (format out "~D" (+ 33 (mod a 90))))
                        (#\r (format out "~D" (1+ (mod b 4))))
                        (#\w (write-string (words a b) out)))
                      (incf i 2))
                     (t (write-char char out)
                        (incf i)))))))

(defun fragment (name atom &optional (rotate 0))
  (destructuring-bind (i a b) atom
    (let ((numbers (list i a b)))
      (fill-fragment (pick (section name) (nth (mod rotate 3) numbers))
                     (nth (mod (+ rotate 1) 3) numbers)
                     (nth (mod (+ rotate 2) 3) numbers)))))

(defun fragments (name atoms &optional (rotate 0))
  (loop for atom in atoms collect (fragment name atom rotate)))

(defun joined (lines)
  "The lines as one piece of TeX without spaces between them."
  (loop for line in lines collect (format nil "~A%" line)))

(defparameter *builder-setup*
  '("\\showboxdepth=100 \\showboxbreadth=100 \\tracingonline=1 "
    "\\font\\tenrm=cmr10 \\font\\sevenrm=cmr7 \\font\\tenit=cmti10 \\font\\tentt=cmtt10 "
    "\\font\\big=cmr10 at 14.4pt \\font\\twit=cmti10 scaled 1200 \\tenrm"
    "\\baselineskip=12pt \\hsize=200pt \\parindent=15pt \\tolerance=1000 "
    "\\def\\break{\\penalty-10000 }\\def\\nobreak{\\penalty10000 }"))

(defparameter *pattern-setup*
  '("\\patterns{1a 1e 1i 1o 1u 2b1b 2n1n 4s1t .ma4 1na 2t1h}"
    "\\hyphenation{man-u-script}"
    "\\lefthyphenmin=2 \\righthyphenmin=3 \\hyphenchar\\tenit=`- "))

(defparameter *lua-setup*
  '("\\directlua{function dump(h, d) d = d or '' if not h then texio.write_nl(d..'nil') return end"
    " for n in node.traverse(h) do local t = node.type(n.id) local s = d..t..' '..n.subtype"
    " if t == 'glyph' then s = s..' '..n.char..' '..n.font..' '..n.width"
    " elseif t == 'hlist' or t == 'vlist' then s = s..' '..n.width..' '..n.height..' '..n.depth"
    "..' '..n.shift..' '..math.floor(n.glue_set*10000+0.5)..' '..n.glue_sign..' '..n.glue_order"
    " elseif t == 'glue' then s = s..' '..n.width..' '..n.stretch..' '..n.shrink"
    "..' '..n.stretch_order..' '..n.shrink_order"
    " elseif t == 'kern' then s = s..' '..n.kern elseif t == 'penalty' then s = s..' '..n.penalty"
    " elseif t == 'rule' then s = s..' '..n.width..' '..n.height..' '..n.depth end"
    " texio.write_nl(s) if t == 'hlist' or t == 'vlist' then dump(n.head, d..'.') end"
    " if t == 'disc' then dump(n.pre, d..'<') dump(n.post, d..'>') dump(n.replace, d..'=') end"
    " end end}"))

(defparameter *box-report*
  "\\message{\\the\\wd2,\\the\\ht2,\\the\\dp2,\\the\\badness}")

(def-generator builder-atom ()
  (generator (tuple (integer 0 999) (integer 0 999) (integer 0 999))))

(def-generator builder-atoms ()
  (generator (list (builder-atom) :min-length 1 :max-length 10)))

(defun builder-program (lines)
  (program (append *builder-setup* lines)))

(defun render-hbox (atoms)
  (builder-program
   (append (list "\\setbox1\\hbox{ab\\kern3pt\\hskip 2pt plus 1pt}"
                 (format nil "\\setbox2\\hbox~A{%" (fragment "spec" (first atoms) 2)))
           (joined (fragments "hbox" atoms))
           (list "}" "\\showbox2" *box-report* "\\showbox1"))))

(defun render-vbox (atoms)
  (builder-program
   (append (list "\\setbox1\\hbox{ab\\kern3pt\\hskip 2pt plus 1pt}"
                 (format nil "\\setbox2\\~A~A{%"
                         (pick #("vbox" "vtop" "vbox" "vbox") (second (first atoms)))
                         (fragment "spec" (first atoms) 2)))
           (joined (fragments "vbox" atoms))
           (list "}" "\\showbox2" *box-report* "\\showbox3"))))

(defun render-paragraph (atoms)
  (builder-program
   (append (list "\\setbox2\\vbox{%")
           (joined (fragments "para-params" atoms))
           (list "\\relax")
           (fragments "para-text" atoms 1)
           (list "\\par\\showthe\\prevgraf}" "\\showbox2" *box-report*))))

(defun render-hyphenation (atoms)
  (builder-program
   (append *pattern-setup*
           (list "\\setbox2\\vbox{\\hsize=90pt \\pretolerance=-1 %")
           (joined (fragments "hyph-params" atoms))
           (list "\\relax")
           (fragments "hyph-text" atoms 1)
           (list "\\par\\showthe\\prevgraf}" "\\showbox2" *box-report*))))

(defun render-unboxing (atoms)
  (let ((half (ceiling (length atoms) 2)))
    (builder-program
     (append (list "\\setbox1\\hbox{%")
             (joined (fragments "unbox-h" (subseq atoms 0 half) 1))
             (list "}" "\\setbox3\\vbox{%")
             (joined (fragments "unbox-v" (subseq atoms half) 1))
             (list "}" "\\setbox2\\hbox{%")
             (joined (fragments "unbox-ops-h" atoms))
             (list "}" "\\showbox2" "\\setbox4\\vbox{%")
             (joined (fragments "unbox-ops-v" atoms 2))
             (list "}" "\\showbox4" "\\showbox1" "\\showbox3" *box-report*)))))

(defun render-lua-access (atoms)
  (builder-program
   (append *lua-setup*
           (list "\\setbox1\\hbox to 100pt{%")
           (joined (fragments "unbox-h" atoms 1))
           (list "}"
                 (format nil "\\setbox3\\vbox{\\hsize=150pt ~A\\par}"
                         (fragment "para-text" (first atoms) 2)))
           (loop for atom in atoms
                 collect (if (< (mod (third atom) 5) 4)
                             (format nil "\\directlua{~A}" (fragment "lua" atom))
                             (fragment "lua-tex" atom)))
           (list "\\showbox1" "\\showbox2" "\\showbox3" *box-report*))))

(defun render-callbacks (atoms)
  (builder-program
   (append *lua-setup* *pattern-setup*
           (loop for atom in atoms
                 collect (format nil "\\directlua{~A}" (fragment "callbacks" atom))
                 collect (fragment "callback-tex" atom 1))
           (list *box-report*))))

(define-family-test hbox-material (generator (builder-atoms)) #'render-hbox)
(define-family-test vbox-material (generator (builder-atoms)) #'render-vbox)
(define-family-test paragraphs (generator (builder-atoms)) #'render-paragraph)
(define-family-test hyphenation (generator (builder-atoms)) #'render-hyphenation)
(define-family-test unboxing (generator (builder-atoms)) #'render-unboxing)
(define-family-test lua-node-access (generator (builder-atoms)) #'render-lua-access)
(define-family-test node-callbacks (generator (builder-atoms)) #'render-callbacks)
