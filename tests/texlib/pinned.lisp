(in-package :lisptex.texlib.tests)

(defparameter *programs-directory*
  (merge-pathnames "programs/" (asdf:system-relative-pathname "lisptex-texlib" "tests/texlib/")))

(define-test pinned-programs
  (if (engines-available-p)
      (dolist (path (sort (directory (merge-pathnames "*.tex" *programs-directory*))
                          #'string< :key #'namestring))
        (let ((comparison (harness:compare (uiop:read-file-string path :external-format :latin-1)
                                           :level 1 :timeout 30)))
          (unless (harness:clean-p comparison)
            (format t "~&--- ~A~%" (pathname-name path))
            (harness:report-comparison comparison))
          (true (harness:clean-p comparison) (pathname-name path))))
      (skip "luatex or build/lisptex is not available")))

;;; File lookup: the engine against kpsewhich.

(defun program-lines (program &rest arguments)
  (handler-case
      (remove "" (uiop:run-program (cons program arguments) :output :lines
                                                            :ignore-error-status t)
              :test #'string=)
    (error () '())))

(defun tree-file-names (limit)
  "Names of files below the tex directories of the main TeX Live tree, a fixed sample of LIMIT."
  (let* ((root (first (program-lines "kpsewhich" "-var-value" "TEXMFDIST")))
         (names '()))
    (when root
      (dolist (directory '("tex/plain/base/" "tex/generic/iftex/" "tex/latex/base/"
                           "tex/plain/etex/" "tex/generic/babel/" "tex/latex/tools/"))
        (dolist (path (directory (merge-pathnames "*.*" (concatenate 'string root "/" directory))))
          (when (and (pathname-name path) (plusp (length (pathname-name path))))
            (push (file-namestring path) names)))))
    (let ((sorted (sort (remove-duplicates names :test #'string=) #'string<)))
      (if (<= (length sorted) limit)
          sorted
          (loop with step = (/ (length sorted) limit)
                for i from 0 below limit
                collect (nth (floor (* i step)) sorted))))))

(defun engine-lookups (names)
  "What kpse.find_file answers inside the engine for each of NAMES."
  (let* ((lines (list (format nil "\\directlua{local out = io.open('found.txt', 'w') for _, n in ipairs({~{'~A'~^, ~}}) do out:write(n, ' ', tostring(kpse.find_file(n, 'tex', true)), nl) end out:close()}"
                              names)))
         (run (harness:run-engine (harness:subject-engine) (program lines) :timeout 120))
         (text (cdr (assoc "found.txt" (harness:run-files run) :test #'string=)))
         (table (make-hash-table :test #'equal)))
    (dolist (line (uiop:split-string (or text "") :separator '(#\Newline)))
      (let ((space (position #\Space line)))
        (when space
          (setf (gethash (subseq line 0 space) table) (subseq line (1+ space))))))
    table))

(defun engine-opens-p (names)
  "Whether \\openin reaches each of NAMES, by \\ifeof."
  (let* ((lines (loop for name in names
                      collect (format nil "\\openin3=~A \\immediate\\write-1{OPEN ~A \\ifeof3 no\\else yes\\fi}\\closein3 "
                                      name name)))
         (run (harness:run-engine (harness:subject-engine) (program lines) :timeout 120))
         (log (cdr (assoc "main.log" (harness:run-files run) :test #'string=)))
         (table (make-hash-table :test #'equal)))
    (dolist (line (uiop:split-string (or log "") :separator '(#\Newline)))
      (when (uiop:string-prefix-p "OPEN " line)
        (let ((space (position #\Space line :start 5)))
          (setf (gethash (subseq line 5 space) table) (subseq line (1+ space))))))
    table))

(defparameter *lookup-sample*
  (let ((text (uiop:getenvp "LISPTEX_TEXLIB_LOOKUPS")))
    (if text (parse-integer text) 40)))

(define-test kpse-lookup
  (let ((names (and (engines-available-p) (tree-file-names *lookup-sample*))))
    (if names
        (let* ((names (append names '("nosuchfile-lisptex.tex" "plain" "story")))
               (found (engine-lookups names))
               (opened (engine-opens-p names))
               (disagreements 0))
          (dolist (name names)
            (let* ((expected (first (program-lines "kpsewhich" "-format=tex" "-must-exist" name)))
                   (actual (gethash name found))
                   (lookup-ok (string= (or expected "nil") (or actual "missing")))
                   (open-ok (string= (if expected "yes" "no") (or (gethash name opened) "missing"))))
              (unless (and lookup-ok open-ok)
                (incf disagreements)
                (format t "~&LOOKUP ~A: kpsewhich ~A, engine ~A, openin ~A~%" name expected actual
                        (gethash name opened)))))
          (format t "~&LOOKUP files=~D disagreements=~D~%" (length names) disagreements)
          (is = 0 disagreements))
        (skip "luatex, build/lisptex or the TeX Live tree is not available"))))

;;; The names the libraries take from the engine: those it defines, so that the set does not
;;; depend on whether the engine was compiled or loaded in the process that built the libraries.

(define-test engine-names
  (let ((texlib (find-package :lisptex.texlib))
        (engine (find-package :lisptex.engine))
        (missing '())
        (stray '()))
    (do-symbols (symbol engine)
      (when (eq (symbol-package symbol) engine)
        (multiple-value-bind (other status) (find-symbol (symbol-name symbol) texlib)
          (let ((same (and status (eq other symbol))))
            (cond ((lisptex.texlib::engine-name-p symbol) (unless same (push symbol missing)))
                  (same (push symbol stray)))))))
    (is equal '() missing)
    (is equal '() stray)))
