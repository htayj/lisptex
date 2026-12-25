(in-package :lisptex.engine.tests)

;;; The M6 LaTeX families. A program is a whole document run from the dvilualatex format: a class
;;; with options, preamble lines, then fragments of latex-fragments.txt chosen by a list of atoms
;;; as in plain.lisp. The reference runs TeX Live's dvilualatex; lisptex runs the format it dumped
;;; itself from dvilualatex.ini. Level 1 with the DVI octets, so the .aux, .toc, .lof and .lot
;;; files are compared too.

(defun read-utf-8-fragments (file)
  (let ((sections (make-hash-table :test #'equal))
        (current nil))
    (with-open-file (in (asdf:system-relative-pathname "lisptex-engine" file)
                        :external-format :utf-8)
      (loop for line = (read-line in nil)
            while line
            do (if (and (> (length line) 3) (string= "== " line :end2 3))
                   (setf current (subseq line 3)
                         (gethash current sections) '())
                   (push line (gethash current sections)))))
    (loop for name being the hash-keys of sections using (hash-value lines)
          do (setf (gethash name sections) (coerce (reverse lines) 'vector)))
    sections))

(defparameter *latex-fragments* (read-utf-8-fragments "tests/engine/latex-fragments.txt"))

(defun latex-section (name)
  (or (gethash name *latex-fragments*) (error "no fragments ~A" name)))

(defun fill-latex (fragment a b)
  "FRAGMENT with its <<x>> places filled. LaTeX names contain @, so the places of FILL-FRAGMENT
cannot be used."
  (with-output-to-string (out)
    (loop with i = 0
          with end = (length fragment)
          while (< i end)
          do (if (and (< (+ i 4) end)
                      (string= "<<" fragment :start2 i :end2 (+ i 2))
                      (find (char fragment (+ i 2)) "abstercwl")
                      (string= ">>" fragment :start2 (+ i 3) :end2 (+ i 5)))
                 (progn
                   (ecase (char fragment (+ i 2))
                     (#\a (format out "~D" a))
                     (#\b (format out "~D" b))
                     (#\s (format out "~D" (mod a 10)))
                     (#\t (format out "~D" (mod b 5)))
                     (#\e (format out "~Dpt" (mod b 29)))
                     (#\r (format out "~D" (1+ (mod b 4))))
                     (#\c (format out "~D" (+ 33 (mod a 90))))
                     (#\w (write-string (pick (section "words") (+ a (* 7 b) i)) out))
                     (#\l (format out "~C~C" (code-char (+ 97 (mod a 26)))
                                  (code-char (+ 97 (mod (floor a 26) 26))))))
                   (incf i 5))
                 (progn (write-char (char fragment i) out)
                        (incf i))))))

(defun latex-fragment (name atom &optional (rotate 0))
  (destructuring-bind (i a b) atom
    (let ((numbers (list i a b)))
      (fill-latex (pick (latex-section name) (nth (mod rotate 3) numbers))
                  (nth (mod (+ rotate 1) 3) numbers)
                  (nth (mod (+ rotate 2) 3) numbers)))))

(defparameter *latex-classes* #("article" "report" "article" "book" "article"))

(defparameter *latex-options*
  #("11pt" "12pt" "twoside" "twocolumn" "titlepage" "draft" "leqno,fleqn" "a4paper" "landscape"
    "openany" "10pt,notitlepage" "onecolumn,oneside" "final" "openbib" "letterpaper,12pt"
    "twoside,twocolumn" "a5paper,11pt" "openright,twoside" "nosuchoption"))

(defun latex-class-line (atom classes)
  (destructuring-bind (i a b) atom
    (format nil "\\documentclass~:[[~A]~;~*~]{~A}"
            (zerop (mod b 3)) (pick *latex-options* a) (pick classes i))))

(defun latex-geometry (atom)
  "Small pages for three programs in four, so that a short program makes several pages."
  (destructuring-bind (i a b) atom
    (declare (ignore b))
    (if (zerop (mod i 4))
        ""
        (format nil "\\setlength\\textheight{~Dpc}\\setlength\\textwidth{~Dpc}"
                (+ 12 (mod a 14)) (+ 18 (mod i 12))))))

(defun latex-filler (atom)
  (destructuring-bind (i a b) atom
    (let ((sentences (latex-section "latex-filler")))
      (case (mod (+ i a b) 4)
        (0 "")
        (1 (fill-latex (pick sentences a) a b))
        (t (format nil "~A ~A" (fill-latex (pick sentences b) b a)
                   (fill-latex (pick sentences (+ a i)) i b)))))))

(defun latex-body (sections atoms)
  (loop for atom in atoms
        collect (latex-fragment (pick sections (third atom)) atom)
        collect (latex-filler atom)
        collect ""))

(defun render-latex (sections atoms &key (tracing 6) (params 4) (classes *latex-classes*) pdf
                     &allow-other-keys)
  "One atom in PARAMS gives a preamble line; one program in TRACING shows the pages it ships.
With PDF the streams of the file are left uncompressed."
  (let* ((count (min (floor (length atoms) params) (1- (length atoms))))
         (first (first atoms)))
    (format nil "~{~A~%~}"
            (append (list (latex-class-line first classes) (latex-geometry first))
                    (and pdf '("\\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 "))
                    (loop for atom in (subseq atoms 0 count)
                          collect (latex-fragment "latex-preamble" atom))
                    (list "\\begin{document}")
                    (and (zerop (mod (second first) tracing))
                         '("\\tracingonline=1 \\showboxbreadth=10000 \\showboxdepth=10000 \\tracingoutput=1 "))
                    (latex-body sections (subseq atoms count))
                    (list "\\end{document}")))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *latex-families*
    '((latex-classes #("latex-classes"))
      (latex-sectioning #("latex-sectioning" "latex-sectioning" "latex-classes")
       :classes #("article" "report" "book"))
      (latex-lists #("latex-lists" "latex-lists" "latex-classes"))
      (latex-tabular #("latex-tabular" "latex-tabular" "latex-classes"))
      (latex-floats #("latex-floats" "latex-floats" "latex-tabular" "latex-classes"))
      (latex-footnotes #("latex-footnotes" "latex-footnotes" "latex-lists"))
      (latex-xrefs #("latex-xrefs" "latex-xrefs" "latex-sectioning" "latex-floats") :passes 2
       :classes #("article" "report" "book"))
      (latex-counters #("latex-counters" "latex-counters" "latex-sectioning"))
      (latex-newcommand #("latex-newcommand"))
      (latex-environments #("latex-environments" "latex-environments" "latex-lists"))
      (latex-expl3 #("latex-expl3"))
      (latex-xparse #("latex-xparse" "latex-xparse" "latex-expl3"))
      (latex-hooks #("latex-hooks" "latex-hooks" "latex-classes" "latex-sectioning"))
      (latex-nfss #("latex-nfss" "latex-nfss" "latex-classes"))
      (latex-errors #("latex-errors" "latex-classes" "latex-errors" "latex-tabular"
                      "latex-errors" "latex-lists" "latex-floats" "latex-errors"))
      (latex-pdf-classes #("latex-classes") :format "lualatex" :pdf t)
      (latex-pdf-sectioning #("latex-sectioning" "latex-sectioning" "latex-classes")
       :classes #("article" "report" "book") :format "lualatex" :pdf t)
      (latex-pdf-text #("latex-lists" "latex-tabular" "latex-footnotes" "latex-environments")
       :format "lualatex" :pdf t)
      (latex-pdf-floats #("latex-floats" "latex-floats" "latex-tabular" "latex-classes")
       :format "lualatex" :pdf t)
      (latex-pdf-xrefs #("latex-xrefs" "latex-xrefs" "latex-sectioning" "latex-floats") :passes 2
       :classes #("article" "report" "book") :format "lualatex" :pdf t)
      (latex-pdf-nfss #("latex-nfss" "latex-nfss" "latex-classes") :format "lualatex" :pdf t))))

;;; The format. lisptex dumps dvilualatex.fmt once for the test process into the directory that
;;; LISPTEX_FORMATS names; the reference finds TeX Live's file.

(defun dump-latex-format (name engine)
  "Let lisptex read NAME.ini as INITEX and keep the format. Returns the run, or NIL."
  (let* ((harness:*read-limit* (* 64 1024 1024))
         (run (harness:run-engine (harness:subject-engine) (format nil "\\input ~A.ini~%" name)
                                  :arguments (list (format nil "--jobname=~A" name)
                                                   (format nil "--progname=~A" name)
                                                   (format nil "--engine=~A" engine))
                                  :environment (harness::format-dump-environment name)
                                  :timeout 300))
         (format (cdr (assoc (format nil "~A.fmt" name) (harness:run-files run)
                             :test #'string=))))
    (and format
         (with-open-file (out (merge-pathnames (format nil "~A.fmt" name)
                                               (format-directory :subject))
                              :direction :output :if-exists :supersede
                              :external-format :latin-1)
           (write-string format out)
           run))))

(defvar *latex-formats-ready* '())

(defun latex-format-ready-p (name)
  (or (member name *latex-formats-ready* :test #'string=)
      (and (dump-latex-format name (harness::document-format-engine
                                    (harness:find-document-format name)))
           (push name *latex-formats-ready*))))

(defun latex-verdict (source &key (passes 1) (format "dvilualatex"))
  (let* ((comparison (harness:compare source :level 1 :timeout *program-timeout*
                                             :format (harness:find-document-format format)
                                             :passes passes))
         (reference (harness:comparison-reference comparison))
         (subject (harness:comparison-subject comparison)))
    (values (cond ((eq :timeout (harness:run-status reference)) :timed-out)
                  ((and (eq :signaled (harness:run-status reference))
                        (or (eq :signaled (harness:run-status subject))
                            (and (eq :exited (harness:run-status subject))
                                 (not (eql 0 (harness:run-code subject))))))
                   :crashed)
                  ((and (harness:clean-p comparison) (same-opaque-files-p comparison)) :agreed)
                  (t :diverged))
            comparison)))

(defmacro define-latex-family (name sections &rest options)
  `(define-test ,name
     :parent parity
     (cond ((and *only-families*
                 (not (member ,(string name) *only-families* :test #'string=)))
            (skip "not among LISPTEX_ENGINE_FAMILIES"))
           ((and (engines-available-p) (latex-format-ready-p ,(getf options :format "dvilualatex")))
            (is = 0 (tally-diverged
                     (check-generated
                      ',name (generator (page-atoms))
                      (lambda (parts) (render-latex ,sections (apply #'append parts) ,@options))
                      (lambda (source)
                        (latex-verdict source :passes ,(getf options :passes 1)
                                              :format ,(getf options :format "dvilualatex")))))))
           (t (skip "luatex or build/lisptex is not available, or no format was dumped")))))

(macrolet ((define-all ()
             `(progn
                ,@(loop for (name sections . options) in *latex-families*
                        collect `(define-latex-family ,name ,sections ,@options)))))
  (define-all))

;;; INITEX with the ini files of the two LaTeX formats: terminal and log but for the two lines
;;; that count LuaTeX's strings and memory words.

(defun ini-transcript (engine name arguments)
  (let ((run (harness:run-engine engine (format nil "\\input ~A.ini~%" name)
                                 :arguments (list* (format nil "--jobname=~A" name)
                                                   (format nil "--progname=~A" name)
                                                   arguments)
                                 :timeout 300)))
    (and (eql 0 (harness:run-code run)) (dump-transcript run name))))

(defun same-ini-transcripts-p (name engine)
  (let ((reference (ini-transcript (harness:reference-engine engine) name '()))
        (subject (ini-transcript (harness:subject-engine) name
                                 (list (format nil "--engine=~A" engine)))))
    (unless (equal reference subject)
      (loop for kind in '("terminal" "log")
            for expected in reference
            for found in subject
            do (loop for a in expected
                     for b in found
                     for line from 1
                     unless (string= a b)
                       do (format t "~&--- ~A.ini ~A line ~D~%- ~A~%+ ~A~%" name kind line a b)
                          (return))))
    (and reference (equal reference subject))))

(define-test latex-ini-transcripts
  (if (engines-available-p)
      (progn (true (same-ini-transcripts-p "dvilualatex" "luatex"))
             (true (same-ini-transcripts-p "lualatex" "luahbtex")))
      (skip "luatex or build/lisptex is not available")))
