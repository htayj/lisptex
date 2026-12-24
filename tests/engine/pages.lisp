(in-package :lisptex.engine.tests)

;;; The M4 families make pages on the main vertical list and ship them, so the transcript shows
;;; the page builder's decisions and the DVI file its result. A program is a list of atoms as in
;;; the M3 families, with fragments from page-fragments.txt.

(defparameter *reserve-node-memory*
  '("\\directlua{local kept = {}"
    " for _, kind in ipairs{'hlist', 'rule', 'ins', 'mark', 'glue', 'kern', 'penalty',"
    " 'glue_spec', 'temp', 'page_insert'} do"
    " for i = 1, 2000 do kept[rawlen(kept) + 1] = node.new(kind) end end"
    " for _, n in ipairs(kept) do node.free(n) end}")
  "luatex --ini starts with little node memory and moves it when it grows; fire_up then loses the
rest of a split insertion (docs/reports/x-pagehang.md). Free nodes of every size prevent that.")

(defparameter *page-setup*
  '("\\showboxdepth=100 \\showboxbreadth=100 \\tracingonline=1 "
    "\\font\\tenrm=cmr10 \\font\\sevenrm=cmr7 \\font\\tenit=cmti10 \\tenrm"
    "\\baselineskip=12pt \\hsize=200pt \\parindent=15pt \\tolerance=10000 "
    "\\vsize=60pt \\maxdepth=2pt \\topskip=10pt \\maxdeadcycles=4 "
    "\\count100=1000 \\dimen100=40pt \\skip100=6pt plus 2pt \\count101=500 \\dimen101=30pt "
    "\\def\\line#1{\\hbox to\\hsize{#1\\hfil}}"
    "\\def\\break{\\penalty-10000 }\\def\\nobreak{\\penalty10000 }"
    "\\def\\vfil{\\vskip 0pt plus 1fil }\\def\\vfill{\\vskip 0pt plus 1fill }"
    "\\def\\vss{\\vskip 0pt plus 1fil minus 1fil }"
    "\\setbox1\\hbox{b\\kern3pt x}\\setbox2\\vbox{\\line{u}\\kern4pt\\line{v}\\penalty50\\line{w}}"
    "\\directlua{local t = lua.get_functions_table()"
    " for i = 0, 4 do t[i] = function() texio.write_nl('lf'..i..' '..tex.count[0]) end end}"))

(defparameter *page-report*
  '("\\message{[\\the\\pagetotal,\\the\\pagegoal,\\the\\deadcycles,\\the\\outputpenalty]}"
    "\\showlists"))

(defun page-program (params output body &key tracing)
  (program (append *reserve-node-memory* *page-setup*
                   (and tracing '("\\tracingpages=1 \\tracingoutput=1 "))
                   params (list output) body *page-report*)))

(defun split-atoms (atoms)
  "The atoms that choose parameters and those that make the body."
  (let ((n (max 1 (floor (length atoms) 3))))
    (values (subseq atoms 0 (min n (1- (length atoms)))) (subseq atoms (min n (1- (length atoms)))))))

(defun output-routine (atom &optional (often 2))
  "An \\output for one program in OFTEN, none otherwise."
  (if (zerop (mod (second atom) often))
      (fragment "output-routines" atom 2)
      ""))

(defun mixed-items (sections atoms)
  "A fragment for each atom, and after most of them a line or two so that pages fill up."
  (loop for atom in atoms
        for k from 0
        for section = (pick sections (third atom))
        collect (fragment section atom)
        append (case (mod (first atom) 4)
                 (0 '())
                 (1 (list (format nil "\\line{k~D}" k)))
                 (t (list (format nil "\\line{k~D}\\line{(~D)}" k k))))))

(defun render-page-breaking (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (fragments "page-params" params) (output-routine (first atoms) 3)
                  (mixed-items #("page-items" "page-items" "align-items" "page-items") body)
                  :tracing (evenp (first (first atoms))))))

(defun render-insertions (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (fragments "page-params" params) (output-routine (first atoms) 2)
                  (mixed-items #("insert-items" "page-items" "insert-items") body)
                  :tracing (evenp (first (first atoms))))))

(defun render-marks (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (fragments "page-params" params) (output-routine (first atoms) 2)
                  (mixed-items #("mark-items" "page-items" "mark-items") body)
                  :tracing (evenp (first (first atoms))))))

(defun render-output-routines (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (fragments "page-params" params) (output-routine (first atoms) 1)
                  (mixed-items #("page-items" "insert-items" "mark-items" "page-items") body)
                  :tracing (evenp (first (first atoms))))))

(defun render-whatsits (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (fragments "page-params" params) (output-routine (first atoms) 3)
                  (mixed-items #("whatsit-items" "page-items" "whatsit-items") body)
                  :tracing (evenp (first (first atoms))))))

(defun render-page-tracing (atoms)
  (multiple-value-bind (params body) (split-atoms atoms)
    (page-program (fragments "page-params" params) (output-routine (first atoms) 2)
                  (mixed-items #("page-items" "insert-items" "mark-items" "whatsit-items"
                                 "page-lua" "page-items" "align-items")
                               body)
                  :tracing t)))

(def-generator page-atoms ()
  (generator (tuple (builder-atoms) (builder-atoms) (builder-atoms) (builder-atoms))))

(defmacro define-page-family (name render)
  "The lists of a program are joined, so that programs are long enough for several pages while
each list stays within the size check-it shrinks well."
  `(define-family-test ,name (generator (page-atoms))
     (lambda (parts) (,render (apply #'append parts)))))

(define-page-family page-breaking render-page-breaking)
(define-page-family insertions render-insertions)
(define-page-family marks render-marks)
(define-page-family output-routines render-output-routines)
(define-page-family whatsits render-whatsits)
(define-page-family page-tracing render-page-tracing)
