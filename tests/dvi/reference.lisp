(in-package #:lisptex.dvi.tests)

(defun find-program (name)
  (let ((directory (uiop:getenv "LISPTEX_TEXBIN")))
    (loop for dir in (if directory
                         (list directory)
                         (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":"))
          for path = (format nil "~a/~a" dir name)
          when (probe-file path) return path)))

(defun read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      v)))

(defun tfm-scaled-width (tfm code scale)
  "TeX82 sections 571-572."
  (flet ((half (i) (+ (* 256 (aref tfm i)) (aref tfm (1+ i)))))
    (let* ((lh (half 2))
           (bc (half 4))
           (ec (half 6))
           (char-info (+ 24 (* 4 lh)))
           (widths (+ char-info (* 4 (1+ (- ec bc)))))
           (at (+ widths (* 4 (aref tfm (+ char-info (* 4 (- code bc)))))))
           (z scale)
           (alpha 16))
      (loop while (>= z #x800000)
            do (setf z (floor z 2) alpha (* alpha 2)))
      (let ((beta (floor 256 alpha))
            (alpha (* alpha z)))
        (let ((sw (floor (+ (floor (+ (floor (* (aref tfm (+ at 3)) z) 256)
                                      (* (aref tfm (+ at 2)) z))
                                   256)
                            (* (aref tfm (+ at 1)) z))
                         beta)))
          (if (zerop (aref tfm at)) sw (- sw alpha)))))))

(defun tfm-width-function (kpsewhich)
  (let ((cache (make-hash-table :test #'equal)))
    (lambda (font code)
      (let ((tfm (or (gethash (dvi-font-name font) cache)
                     (setf (gethash (dvi-font-name font) cache)
                           (read-octets
                            (string-trim '(#\Newline)
                                         (uiop:run-program
                                          (list kpsewhich
                                                (format nil "~a.tfm" (dvi-font-name font)))
                                          :output :string)))))))
        (tfm-scaled-width tfm code (dvi-font-scale font))))))

(defparameter *reference-source*
  "\\font\\a=cmr10 \\font\\b=cmbx12 at 20pt \\font\\c=cmmi7 \\font\\d=cmr17 at 300pt
\\hsize=300pt \\vsize=400pt \\parindent=15pt \\tolerance=10000
\\def\\s{The quick brown fox jumps over the lazy dog. AVAVAV office efficient flower. }
\\def\\t{\\s\\s\\s\\b Bold text breaking over lines. \\a\\s {\\c xyz} \\s\\par}
\\output={\\shipout\\vbox{\\special{page}\\box255}\\global\\advance\\count0 1 }
\\a \\t\\t\\t
\\hbox{x\\raise3pt\\hbox{y}\\lower2pt\\hbox{z}\\vrule width 2pt height 5pt depth 1pt\\special{hello world}}
\\hrule
\\hbox{\\leaders\\hbox to 7pt{.}\\hskip 100pt\\vrule}
\\vbox to 50pt{\\leaders\\hbox{o}\\vfill}
\\hbox{\\leaders\\vrule\\hskip 40pt \\hbox{\\hbox{}} \\hbox{\\hbox{\\hskip 3pt}}q}
\\t\\t\\t\\t\\t\\t\\t\\t\\t\\t\\t\\t
\\moveright 20pt\\vbox{\\moveleft 3pt\\hbox{moved}\\hbox{\\d W\\a tail}}
\\vfill\\penalty-10000
\\hbox{}\\penalty-10000
\\end
")

(defun compile-reference (tex arguments source directory)
  (with-open-file (out (merge-pathnames "ref.tex" directory) :direction :output
                                                             :if-exists :supersede)
    (write-string source out))
  (uiop:run-program (append (list tex) arguments (list "ref.tex"))
                    :directory directory :input nil :output nil :error-output nil
                    :ignore-error-status t)
  (read-octets (merge-pathnames "ref.dvi" directory)))

(defun check-reference (program arguments source optimization)
  (let ((tex (find-program program))
        (kpsewhich (find-program "kpsewhich")))
    (if (not (and tex kpsewhich))
        (p:skip "reference TeX not on PATH or LISPTEX_TEXBIN"
          (p:true nil))
        (let ((directory (uiop:ensure-directory-pathname
                          (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t)))))
          (unwind-protect
               (let* ((bytes (compile-reference tex arguments source directory))
                      (document (parse-dvi bytes :char-width (tfm-width-function kpsewhich)))
                      (rewritten (write-dvi document :optimization optimization)))
                 (p:true (< 3 (length (document-pages document))))
                 (p:true (< 5000 (length bytes)))
                 (p:is = (length bytes) (length rewritten))
                 (p:is eql nil (mismatch bytes rewritten)))
            (uiop:delete-directory-tree directory :validate t))))))

(defparameter *long-source*
  (let ((body (subseq *reference-source* 0 (search "\\end" *reference-source*))))
    (format nil "~a~{~a~}\\end~%" body
            (loop repeat 3
                  collect "\\t\\t\\t\\t\\t\\t\\t\\t\\t\\t\\vfill\\penalty-10000 "))))

(p:define-test tex82-output-is-reproduced-byte-for-byte
  (check-reference "tex" '("--output-format=dvi" "--interaction=batchmode")
                   *long-source* :tex))

(p:define-test luatex-output-is-reproduced-byte-for-byte
  (check-reference "luatex" '("--output-format=dvi" "--interaction=batchmode")
                   *long-source* :none))
