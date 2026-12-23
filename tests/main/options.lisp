(in-package :lisptex.main.tests)

(define-test options)

(defparameter *settings*
  '((:ini "ini" nil)
    (:halt "halt-on-error" nil)
    (:interaction "interaction" "batchmode")
    (:interaction "interaction" "nonstopmode")
    (:jobname "jobname" "job")
    (:jobname "jobname" "other.name")
    (:format "fmt" "plain")
    (:directory "output-directory" "out")))

(defun spell (setting dashes separator)
  (destructuring-bind (key name value) setting
    (declare (ignore key))
    (let ((option (concatenate 'string dashes name)))
      (cond ((null value) (list option))
            ((eq separator :equals) (list (format nil "~A=~A" option value)))
            (t (list option value))))))

(defun summary (options)
  (list (options-ini options) (options-halt-on-error options) (options-interaction options)
        (options-jobname options) (options-format options) (options-output-directory options)
        (options-first-line options) (options-warnings options)))

(defun expected-summary (settings operands)
  (flet ((lookup (key) (third (find key settings :key #'first :from-end t)))
         (present (key) (and (find key settings :key #'first) t)))
    (list (present :ini) (present :halt)
          (let ((mode (lookup :interaction))) (and mode (intern (string-upcase mode) :keyword)))
          (lookup :jobname) (lookup :format) (lookup :directory)
          (format nil "~{~A~^ ~}" operands) '())))

(defun decode-setting (n)
  (nth (mod n (length *settings*)) *settings*))

(define-test spelling-and-placement-do-not-matter
  :parent options
  (true
   (check-it:check-it
    (check-it:generator
     (check-it:tuple
      (list (check-it:tuple (integer 0 7) (boolean) (boolean)))
      (integer 0 10)))
    (lambda (input)
      (destructuring-bind (choices position) input
        (let* ((settings (mapcar (lambda (choice) (decode-setting (first choice))) choices))
               (spelled (mapcar (lambda (setting choice)
                                  (spell setting
                                         (if (second choice) "--" "-")
                                         (if (third choice) :equals :space)))
                                settings choices))
               (split (min position (length spelled)))
               (arguments (append (apply #'append (subseq spelled 0 split))
                                  (list "main.tex")
                                  (apply #'append (subseq spelled split)))))
          (equal (expected-summary settings '("main.tex"))
                 (summary (parse-arguments arguments)))))))))

(define-test unknown-input-is-reported
  :parent options
  (is = 1 (length (options-warnings (parse-arguments '("--bogus" "a.tex")))))
  (is = 1 (length (options-warnings (parse-arguments '("--interaction=foo" "a.tex")))))
  (is = 1 (length (options-warnings (parse-arguments '("a.tex" "--jobname")))))
  (is equal "a.tex" (options-first-line (parse-arguments '("--bogus" "a.tex")))))

(define-test unique-prefixes-are-accepted
  :parent options
  (is eq :batchmode (options-interaction (parse-arguments '("--inter=batchmode"))))
  (is = 1 (length (options-warnings (parse-arguments '("--output=x"))))))

(define-test jobname
  :parent options
  (flet ((job (&rest arguments) (effective-jobname (parse-arguments arguments))))
    (is equal "a" (job "a.tex"))
    (is equal "a" (job "dir.d/a"))
    (is equal "a.b" (job "a.b.tex"))
    (is equal "zz" (job "--jobname=zz" "a.tex"))
    (is equal "a" (job "a.tex" "\\end"))
    (is equal "texput" (job "\\relax" "a.tex"))
    (is equal "texput" (job))))
