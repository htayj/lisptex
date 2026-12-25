(in-package :lisptex.main)

;;; SBCL compiles the dispatch code of generic functions and the constructors of classes when they
;;; are first used, which costs every run of a fresh image some 50 ms. WARM-UP runs a few jobs in
;;; the process that is about to save the image, so that this code is part of it.

(defparameter *warm-up-document*
  "\\documentclass{article}
\\usepackage{amsmath,hyperref,tikz}
\\begin{document}
\\tableofcontents
\\section{One}\\label{one}
Text \\emph{with} \\textbf{fonts}, a footnote\\footnote{Note.} and a reference to \\ref{one}.
A paragraph that is long enough to be broken into lines, with some difficult hyphenation inside,
so that every part of the paragraph builder has been used once before the image is saved.
\\begin{equation} \\int_0^1 \\sqrt{\\frac{x^2}{y_i}}\\,dx = \\left(\\sum_{i=1}^n a_i\\right) \\end{equation}
\\begin{tabular}{|l|r|}\\hline a & b\\\\\\hline\\end{tabular}
\\begin{itemize}\\item one \\item two\\end{itemize}
\\begin{figure}\\tikz\\draw[red,->] (0,0) -- (1,1) circle (3pt) node {A};\\caption{A}\\end{figure}
\\directlua{for n in node.traverse(tex.box[255] or node.new('glyph')) do local id = n.id end}
\\url{http://localhost/}
\\end{document}
")

(defun lisptex-variables ()
  (let ((symbols '()))
    (dolist (package (list-all-packages) symbols)
      (when (eql 0 (search "LISPTEX." (package-name package)))
        (do-symbols (symbol package)
          (when (and (eq package (symbol-package symbol))
                     (eq :special (sb-cltl2:variable-information symbol))
                     (not (constantp symbol)))
            (push symbol symbols)))))))

(defun variable-restorer (symbol)
  "A function that gives SYMBOL its present value again, with the present elements if that value is
an array or a hash table."
  (unless (boundp symbol)
    (return-from variable-restorer (lambda () (makunbound symbol))))
  (let* ((value (symbol-value symbol))
         (restore (typecase value
                    (hash-table
                     (let ((entries (loop for key being the hash-keys of value using (hash-value entry)
                                          collect (cons key entry))))
                       (lambda ()
                         (clrhash value)
                         (loop for (key . entry) in entries do (setf (gethash key value) entry)))))
                    ((and (simple-array * (*)) (not string))
                     (let ((elements (copy-seq value)))
                       (lambda () (replace value elements))))
                    (t (constantly nil)))))
    (declare (type function restore))
    (lambda ()
      (setf (symbol-value symbol) value)
      (funcall restore))))

(defun call-restoring-variables (function)
  (let ((restorers (mapcar #'variable-restorer (lisptex-variables))))
    (unwind-protect (funcall function)
      (mapc #'funcall restorers))))

(defun warm-up-job (directory name format text &rest options)
  (let ((file (format nil "~A.tex" name)))
    (with-open-file (out (merge-pathnames file directory) :direction :output
                                                          :if-exists :supersede)
      (write-string text out))
    (run-command-line (append (list "--interaction=batchmode" "--engine=luahbtex")
                              format options (list file)))))

(defun run-warm-up-jobs (directory)
  (let ((formats (uiop:getenv "LISPTEX_FORMATS")))
    (sb-posix:setenv "LISPTEX_FORMATS" (uiop:native-namestring directory) 1)
    (unwind-protect
         (progn
           (warm-up-job directory "plain" '("--ini")
                        "\\input plain \\outputmode=0 Text $x^2$ \\vfill\\eject \\bye")
           (when (eql 0 (run-command-line '("--ini" "--interaction=batchmode" "--engine=luahbtex"
                                            "--progname=lualatex" "--jobname=lualatex"
                                            "lualatex.ini")))
             (dolist (output '("--output-format=pdf" "--output-format=pdf" "--output-format=dvi"))
               (warm-up-job directory "latex" '("--progname=lualatex" "--fmt=lualatex")
                            *warm-up-document* output))))
      (if formats
          (sb-posix:setenv "LISPTEX_FORMATS" formats 1)
          (sb-posix:unsetenv "LISPTEX_FORMATS")))))

(defun warm-up ()
  "Run the warm-up jobs in a scratch directory. Without a TeX Live they fail, and the image is only
slower to start."
  (let ((directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp
                     (concatenate 'string
                                  (string-right-trim "/" (uiop:native-namestring
                                                          (uiop:temporary-directory)))
                                  "/lisptex-warm-XXXXXX")))))
    (unwind-protect
         (handler-case
             (uiop:with-current-directory (directory)
               (call-restoring-variables (lambda () (run-warm-up-jobs directory))))
           (error (condition)
             (format *error-output* "~&warm-up: ~A~%" condition)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))
  ;; The collector does not move large arrays. After a full collection the new ones lie low in the
  ;; heap, and the image file, which reaches up to the highest object, stays short.
  (sb-ext:gc :full t)
  (lisptex.engine::prepare-eqtb))
