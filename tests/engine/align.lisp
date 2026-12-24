(in-package :lisptex.engine.tests)

;;; The M5 alignment families build alignments inside \setbox and show them, so no page is
;;; made. Programs are lists of atoms as in builder.lisp; the fragments are in
;;; align-fragments.txt. A preamble is made of column fragments, a row of cell fragments with
;;; separators between them and a row end after them, so the numbers of columns, cells, spans,
;;; omits and \noaligns all come from the atoms.

(defun read-align-fragments ()
  (let ((sections (make-hash-table :test #'equal))
        (current nil))
    (with-open-file (in (asdf:system-relative-pathname "lisptex-engine"
                                                       "tests/engine/align-fragments.txt")
                        :external-format :latin-1)
      (loop for line = (read-line in nil)
            while line
            do (if (and (> (length line) 3) (string= "== " line :end2 3))
                   (setf current (subseq line 3)
                         (gethash current sections) '())
                   (push line (gethash current sections)))))
    (loop for name being the hash-keys of sections using (hash-value lines)
          do (setf (gethash name sections) (coerce (reverse lines) 'vector)))
    sections))

(defparameter *align-fragments* (read-align-fragments))

(defun align-section (name)
  (or (gethash name *align-fragments*) (error "no fragments ~A" name)))

(defun align-fragment (name atom &optional (rotate 0))
  (destructuring-bind (i a b) atom
    (let ((numbers (list i a b)))
      (fill-fragment (pick (align-section name) (nth (mod rotate 3) numbers))
                     (nth (mod (+ rotate 1) 3) numbers)
                     (nth (mod (+ rotate 2) 3) numbers)))))

(defun align-fragments (name atoms &optional (rotate 0))
  (loop for atom in atoms collect (align-fragment name atom rotate)))

(defparameter *align-setup*
  '("\\catcode`\\&=4 "
    "\\def\\strut{\\vrule height 8.5pt depth 3.5pt width 0pt }\\def\\quad{\\hskip 10pt }"
    "\\def\\hrulefill{\\leaders\\hrule\\hfill}\\def\\raggedright{\\rightskip=0pt plus 20pt }"
    "\\def\\vcenterless#1{\\hbox{#1}}"
    "\\setbox1\\hbox{ab\\kern3pt\\hskip 2pt plus 1pt}"))

(defun align-program (lines)
  (builder-program (append *align-setup* lines)))

(defun column-count (atoms limit)
  (1+ (mod (second (first atoms)) limit)))

(defun align-preamble (prefix atoms columns)
  (format nil "~{~A~^&~}\\cr%"
          (loop for k below columns
                for (i a b) = (first atoms)
                collect (align-fragment (format nil "~A-preamble" prefix)
                                        (list (+ i (* 3 k)) (+ a k) (+ b (* 5 k)))))))

(defun align-row (prefix atom cells)
  "A row of at most CELLS cells: cell fragments, separators between them, a row end."
  (destructuring-bind (i a b) atom
    (with-output-to-string (out)
      (dotimes (k (1+ (mod b cells)))
        (when (> k 0)
          (write-string (fill-fragment (pick (align-section (format nil "~A-sep" prefix))
                                             (+ a (* 3 k)))
                                       i b)
                        out))
        (write-string (fill-fragment (pick (align-section (format nil "~A-cell" prefix))
                                           (+ i (* 7 k)))
                                     (+ a k) b)
                      out))
      (write-string (fill-fragment (pick (align-section (format nil "~A-rowend" prefix))
                                         (+ a b))
                                   b i)
                    out)
      (write-char #\% out))))

(defun align-rows (prefix atoms cells)
  (loop for atom in atoms collect (align-row prefix atom cells)))

(defun definitions (name)
  (coerce (align-section name) 'list))

(defun render-halign (atoms)
  (let ((columns (column-count atoms 4)))
    (align-program
     (append (list "\\setbox2\\vbox{%")
             (joined (align-fragments "h-params" (subseq atoms 0 (min 2 (length atoms))) 1))
             (list (format nil "\\halign~A{%" (align-fragment "spec" (first atoms) 2))
                   (align-preamble "h" atoms columns))
             (align-rows "h" atoms columns)
             (list "}\\showlists}" "\\showbox2" *box-report*)))))

(defun render-valign (atoms)
  (let ((columns (column-count atoms 3))
        (in-paragraph (oddp (third (first atoms)))))
    (align-program
     (append (list (if in-paragraph
                       "\\setbox2\\vbox{\\hsize=150pt start %"
                       "\\setbox2\\hbox{%"))
             (joined (align-fragments "v-params" (subseq atoms 0 (min 2 (length atoms))) 1))
             (list (format nil "\\valign~A{%" (align-fragment "spec" (first atoms) 2))
                   (align-preamble "v" atoms columns))
             (align-rows "v" atoms columns)
             (list (if in-paragraph "} end\\par\\showlists}" "}\\showlists}")
                   "\\showbox2" *box-report*)))))

(defun render-periodic (atoms)
  (align-program
   (append (definitions "p-defs")
           (list "\\setbox2\\vbox{%")
           (joined (align-fragments "h-params" (subseq atoms 0 1) 1))
           (list (format nil "\\halign~A{%" (align-fragment "spec" (first atoms) 2))
                 (format nil "~A%" (align-fragment "p-preamble" (first atoms))))
           (align-rows "h" atoms 8)
           (list "}}" "\\showbox2" *box-report*))))

(defun render-align-errors (atoms)
  (align-program
   (append (definitions "e-defs")
           (list "\\setbox2\\vbox{\\hsize=100pt %")
           (align-fragments "errors" atoms)
           (list "\\par\\showlists}" "\\showbox2" *box-report*))))

(defun render-align-cells (atoms)
  (let ((columns (column-count atoms 3)))
    (align-program
     (append (list "\\setbox2\\vbox{\\hsize=200pt %")
             (joined (align-fragments "c-params" (subseq atoms 0 (min 2 (length atoms))) 1))
             (list (format nil "\\halign~A{%" (align-fragment "spec" (first atoms) 2))
                   (align-preamble "c" atoms columns))
             (align-rows "c" atoms columns)
             (list "}}" "\\showbox2" *box-report*)))))

(defun render-align-macros (atoms)
  (align-program
   (append (definitions "m-defs")
           (list "\\setbox2\\vbox{%")
           (joined (align-fragments "h-params" (subseq atoms 0 1) 1))
           (list (format nil "\\halign~A{%" (align-fragment "spec" (first atoms) 2))
                 (format nil "~A%" (align-fragment "m-preamble" (first atoms) 1)))
           (loop for atom in atoms collect (format nil "~A%" (align-fragment "m-row" atom)))
           (list "}}" "\\showbox2" *box-report*))))

(defun render-align-callbacks (atoms)
  (align-program
   (append *lua-setup*
           (loop for atom in atoms
                 collect (format nil "\\directlua{~A}" (align-fragment "cb" atom))
                 collect (align-fragment "cb-tex" atom 1))
           (list *box-report*))))

(define-family-test halign (generator (builder-atoms)) #'render-halign)
(define-family-test valign (generator (builder-atoms)) #'render-valign)
(define-family-test periodic-preambles (generator (builder-atoms)) #'render-periodic)
(define-family-test align-errors (generator (builder-atoms)) #'render-align-errors)
(define-family-test align-cells (generator (builder-atoms)) #'render-align-cells)
(define-family-test align-macros (generator (builder-atoms)) #'render-align-macros)
(define-family-test align-callbacks (generator (builder-atoms)) #'render-align-callbacks)
