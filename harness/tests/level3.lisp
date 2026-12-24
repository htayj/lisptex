(in-package :lisptex.harness.tests)

(define-test level3 :parent harness)

(defparameter *quick-renderings* '((72 :rgb)))

(defun plain-document (words &key (before "") (inside "") (after ""))
  "A PDF document with one page for each list of numbers in WORDS and hooks for perturbations."
  (list "\\input plain"
        "\\directlua{tex.enableprimitives('', tex.extraprimitives())}"
        "\\outputmode=1 \\pdfvariable compresslevel=0"
        before
        (format nil "\\noindent ~{word~D ~}A" (list (or (first words) '(0))))
        (format nil "~A VA office\\par" inside)
        (format nil "~{\\vfil\\eject \\noindent page ~{word~D ~}~}" (rest words))
        after
        "\\bye"))

(defparameter *luatex-perturbations*
  '((:none () :identical)
    (:reordered-objects (:before "\\pdfextension obj reserveobjnum \\pdfextension obj reserveobjnum ") :same-structure)
    (:info (:before "\\pdfextension info{/Title (Another)}") :same-pixels)
    (:moved-glyph (:inside "\\kern 1bp") :different)
    (:changed-font (:inside "\\sevenrm") :different)
    (:one-more-page (:after "\\vfil\\eject one more") :different))
  "Kind, arguments of PLAIN-DOCUMENT and the verdict that a comparison with the plain one must give.")

(defun binary-result (name left-source right-source
                      &key (left (reference-engine)) (right (reference-engine)))
  "The result of comparing the file NAME that two engines make of two sources."
  (call-with-runs
   (lambda (a)
     (call-with-runs
      (lambda (b)
        (compare-binaries name (run-file-path (first a) name) (run-file-path (first b) name)
                          :left-directory (run-directory (first a))
                          :right-directory (run-directory (first b))))
      (list right) right-source))
   (list left) left-source))

(defun perturbed-result (words perturbation)
  (binary-result "main.pdf" (plain-document words) (apply #'plain-document words perturbation)))

(defmacro with-quick-renderings (&body body)
  `(let ((lisptex.harness::*renderings* *quick-renderings*)) ,@body))

(defun call-with-pictures (function)
  (lisptex.harness::call-with-scratch-directory
   (lambda (directory)
     (let ((*picture-directory* directory)) (funcall function directory)))))

(define-test every-perturbation-has-its-verdict
  :parent level3
  (call-with-pictures
   (lambda (directory)
     (declare (ignore directory))
     (with-quick-renderings
       (loop for (kind perturbation verdict) in *luatex-perturbations*
             do (let ((result (perturbed-result '((1 2 3) (4 5)) perturbation)))
                  (is eq verdict (result-verdict result) "~A: ~A" kind
                      (with-output-to-string (s) (report-result result :stream s)))))))))

(define-test comparison-is-reflexive-and-sees-every-perturbation
  :parent level3
  (call-with-pictures
   (lambda (directory)
     (declare (ignore directory))
     (with-quick-renderings
       (let ((check-it:*num-trials* 6)
             (check-it:*list-size* 3))
         (property (check-it:tuple (list (list (integer 0 99))) (integer 0 5)) (input)
           (destructuring-bind (words kind) input
             (destructuring-bind (name perturbation verdict) (nth kind *luatex-perturbations*)
               (declare (ignore name))
               (eq verdict (result-verdict (perturbed-result words perturbation)))))))))))

(define-test a-difference-is-located
  :parent level3
  (call-with-pictures
   (lambda (directory)
     (let* ((result (perturbed-result '((1 2) (3)) '(:inside "\\kern 1bp")))
            (first (first (result-differences result)))
            (report (with-output-to-string (s) (report-result result :stream s))))
       (is equal "page 1/Contents" (difference-path first))
       (true (search "operator " (difference-summary first)))
       (true (search "page 1 at 72 dpi rgb: " report))
       (true (search "page 1 at 300 dpi gray: " report))
       (is = 1 (length (directory (concatenate 'string directory "/*.ppm"))))))
   ))

(define-test other-engines-are-seen
  :parent level3
  (call-with-pictures
   (lambda (directory)
     (declare (ignore directory))
     (with-quick-renderings
       (let ((source '("\\input plain" "\\ifx\\directlua\\undefined \\pdfoutput=1 \\else"
                       "\\directlua{tex.enableprimitives('', tex.extraprimitives())}\\outputmode=1 \\fi"
                       "Some office words." "\\bye")))
         (flet ((verdict (command)
                  (let ((comparison (compare source :level 3 :reference (reference-engine)
                                                    :subject (subject-engine command))))
                    (false (clean-p comparison))
                    (result-verdict (first (comparison-results comparison))))))
           (is eq :same-pixels (verdict "luahbtex"))
           (is eq :different (verdict "pdftex"))))))))

(define-test one-scaled-point-moves-a-dvi-glyph
  :parent level3
  (flet ((source (kern) (list "\\input plain" (format nil "a~A b" kern) "\\bye")))
    (is eq :identical (result-verdict (binary-result "main.dvi" (source "") (source ""))))
    (let ((moved (binary-result "main.dvi" (source "") (source "\\kern1sp"))))
      (is eq :different (result-verdict moved))
      (true (search (format nil "~%+right 1~%")
                    (with-output-to-string (s) (report-result moved :stream s)))))))

(define-test trailer-id-is-checked-not-ignored
  :parent level3
  (let ((run (first (run-engines (list (reference-engine)) (plain-document '((1)))))))
    (let ((pdf (cdr (assoc "main.pdf" (run-files run) :test #'string=))))
      (true (search (trailer-id (run-directory run) "main.pdf") pdf))
      (false (search (trailer-id "/elsewhere" "main.pdf") pdf)))))

(define-test content-streams-are-split-into-operators
  :parent level3
  (is equal '("BT" "/F1 9.96 Tf" "[ (a\\)(b) c) -20 <41> ] TJ" "<< /A [ 1 ] >> BDC" "ET"
              "BI /W 1 ID  a(b EI" "f")
      (content-operators
       (format nil "BT/F1 9.96 Tf[(a\\)(b) c)-20<41>]TJ <</A[1]>>BDC % note~%ET BI /W 1 ID a(b EI f"))))

(define-test level-3-exit-status
  :parent level3
  (flet ((status (&rest arguments)
           (let ((*standard-output* (make-broadcast-stream))
                 (*error-output* (make-broadcast-stream)))
             (main (append arguments (list "--level=3" "--pdf" "--no-cache"
                                           (uiop:native-namestring (sample "level3.tex"))))))))
    (is = 0 (status "--self"))
    (is = 1 (status "--subject=luahbtex"))
    (is = 2 (status "--accept=nothing"))
    (is = 2 (status "--format=nothing"))))
