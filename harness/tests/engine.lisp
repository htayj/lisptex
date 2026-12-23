(in-package :lisptex.harness.tests)

(define-test engines :parent harness)

(defun shell-engine (script)
  (make-engine :name "shell" :command (list "sh" "-c" script)))

(defun shell-compare (left right &rest options)
  (apply #'compare "" :reference (shell-engine left) :subject (shell-engine right) options))

(defun artifacts (comparison)
  (mapcar #'divergence-artifact (comparison-divergences comparison)))

(define-test every-kind-of-divergence-is-seen
  :parent engines
  (true (clean-p (shell-compare "pwd; date > /dev/null; echo hi > a.aux" "pwd; echo hi > a.aux")))
  (is equal '("exit status") (artifacts (shell-compare "exit 0" "exit 3")))
  (is equal '("terminal") (artifacts (shell-compare "echo a" "echo b")))
  (is equal '("terminal") (artifacts (shell-compare "echo a >&2" "true")))
  (is equal '("a.aux") (artifacts (shell-compare "echo a > a.aux" "echo b > a.aux")))
  (is equal '("a.aux") (artifacts (shell-compare "echo a > a.aux" "true")))
  (is equal '("sub/a") (artifacts (shell-compare "true" "mkdir sub; echo a > sub/a")))
  (is equal '("main.tex") (artifacts (shell-compare "true" "echo a > main.tex")))
  (is equal '("raw") (artifacts (shell-compare "printf '\\377' > raw" "printf '\\376' > raw")))
  (is equal '("main.dvi") (artifacts (shell-compare "echo a > main.dvi" "true")))
  (true (clean-p (shell-compare "echo a > main.dvi" "echo b > main.dvi"))))

(define-test hung-and-killed-engines-are-never-clean
  :parent engines
  (let ((start (get-internal-real-time))
        (comparison (shell-compare "sleep 60" "sleep 60" :timeout 1)))
    (false (clean-p comparison))
    (is eq :timeout (run-status (comparison-subject comparison)))
    (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))))
  (false (clean-p (shell-compare "kill -9 $$" "kill -9 $$"))))

(define-test missing-engines-are-errors
  :parent engines
  (fail (compare "" :reference (make-engine :name "none" :command '("no-such-luatex"))
                    :subject (shell-engine "true"))
      'engine-not-found)
  (fail (compare "" :reference (shell-engine "true")
                    :subject (make-engine :name "none" :command '("/no/such/lisptex")))
      'engine-not-found))

(define-test scratch-directories-are-removed
  :parent engines
  (let ((run (run-engine (shell-engine "true") "")))
    (false (uiop:directory-exists-p (concatenate 'string (run-directory run) "/")))))

(define-test inputs-and-stdin-reach-the-engine
  :parent engines
  (let ((run (run-engine (shell-engine "cat; cat main.tex extra") '("source")
                         :stdin (format nil "typed~%") :inputs '(("extra" . "more")))))
    (is equal (format nil "typed~%source~%more") (run-terminal run))
    (is equal '() (run-files run))))
