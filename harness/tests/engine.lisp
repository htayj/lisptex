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

(define-test entries-for-the-environment-replace-the-pinned-ones
  :parent engines
  (flet ((zone (&rest environment)
           (run-terminal (run-engine (shell-engine "echo zone $TZ") "" :environment environment))))
    (true (search "zone UTC" (zone)))
    (true (search "zone XYZ5" (zone "TZ=XYZ5"))))
  (let ((default (run-terminal (run-engine (shell-engine "echo mpl=${max_print_line:-unset} el=${error_line:-unset} hel=${half_error_line:-unset}") "")))
        (overridden (run-terminal (run-engine (shell-engine "echo mpl=${max_print_line:-unset} el=${error_line:-unset} hel=${half_error_line:-unset}") ""
                                              :environment '("max_print_line=1000" "error_line=120" "half_error_line=60")))))
    (true (search "mpl=unset el=unset hel=unset" default))
    (true (search "mpl=1000 el=120 hel=60" overridden))))

(define-test inputs-and-stdin-reach-the-engine
  :parent engines
  (let ((run (run-engine (shell-engine "cat; cat main.tex extra") '("source")
                         :stdin (format nil "typed~%") :inputs '(("extra" . "more")))))
    (is equal (format nil "typed~%source~%more") (run-terminal run))
    (is equal '() (run-files run))))

(defun repeated (line bytes)
  (format nil "yes '~A' | head -c ~D" line bytes))

(define-test long-outputs-are-cut
  :parent engines
  (let* ((*read-limit* 10000)
         (run (run-engine (shell-engine (format nil "~A; ~A > main.log; echo ok > small"
                                                (repeated "terminal" 500000) (repeated "log" 500000)))
                          "")))
    (flet ((file (name) (cdr (assoc name (run-files run) :test #'string=))))
      (true (truncated-p (run-terminal run)))
      (true (truncated-p (file "main.log")))
      (false (truncated-p (file "small")))
      (is <= 11000 (length (run-terminal run)))
      (is <= 11000 (length (file "main.log")))
      (true (uiop:string-prefix-p (lines-text '("log" "log")) (file "main.log"))))))

(define-test cut-outputs-compare-by-their-common-prefix
  :parent engines
  (let ((*read-limit* 10000))
    (flet ((logs (left right) (shell-compare left right))
           (report-text (comparison)
             (with-output-to-string (output) (report-comparison comparison :stream output))))
      (true (clean-p (logs (format nil "~A > main.log" (repeated "a" 300000))
                           (format nil "~A > main.log" (repeated "a" 400000)))))
      (true (search "cut" (report-text (logs (repeated "a" 300000) (repeated "a" 400000)))))
      (is equal '("main.log")
          (artifacts (logs (format nil "(echo b; ~A) > main.log" (repeated "a" 300000))
                           (format nil "~A > main.log" (repeated "a" 300000)))))
      (is equal '("main.log")
          (artifacts (logs (format nil "~A > main.log" (repeated "a" 300000))
                           (format nil "~A > main.log" (repeated "a" 2000)))))
      (is equal '("side")
          (artifacts (logs (format nil "head -c 300000 /dev/zero | tr '\\0' x > side")
                           (format nil "head -c 300000 /dev/zero | tr '\\0' y > side")))))
    (true (clean-p (logs-with-paths)))))

(defun logs-with-paths ()
  "Runs whose output names their directories and addresses, wrapped or not, all the way."
  (shell-compare
   "echo 'This is A, Version 1'; for i in $(seq 900); do echo \"$PWD/x table: 0x55d0c0a81234\"; done"
   "echo 'This is BBBBBBBB, Version 1.22222'; for i in $(seq 900); do echo \"$PWD/x table: 0x7f00a812\"; done"))

(define-test cutting-never-hides-a-difference-before-the-cut
  :parent engines
  (property (check-it:tuple (integer 1200 3000) (integer 0 800) (integer 0 800)) (input)
    (destructuring-bind (limit left right) input
      (let ((*read-limit* limit))
        (flet ((lines (count) (lines-text (loop for i below count collect (format nil "l~D" i)))))
          (let* ((a (lines left))
                 (b (lines right))
                 (cut-a (cut-text a))
                 (cut-b (cut-text b))
                 (equal-p (same-text-p cut-a cut-b)))
            (if (= left right)
                equal-p
                (or (not equal-p)
                    (and (> (max (length a) (length b)) limit)
                         (>= (min (length a) (length b))
                             (- limit lisptex.harness::+cut-margin+)))))))))))

(define-test an-overwritten-long-input-is-seen
  :parent engines
  (let* ((*read-limit* 100)
         (source (lines-text (loop repeat 100 collect "source")))
         (run (run-engine (shell-engine "echo more >> main.tex") source))
         (untouched (run-engine (shell-engine "true") source)))
    (is equal '("main.tex") (mapcar #'car (run-files run)))
    (is equal '() (run-files untouched))))

(define-test synctex-files-compare-decompressed-octets-masking-only-run-directory
  :parent engines
  (true (clean-p (shell-compare
                  "printf 'SyncTeX Version:1\\nInput:1:%s/./main.tex\\n!10\\n' \"$PWD\" | gzip -c > main.synctex.gz"
                  "printf 'SyncTeX Version:1\\nInput:1:%s/./main.tex\\n!10\\n' \"$PWD\" | gzip -c > main.synctex.gz")))
  (is equal '("main.synctex.gz")
      (artifacts (shell-compare
                  "printf 'SyncTeX Version:1\\nInput:1:%s/./main.tex\\n!10\\n' \"$PWD\" | gzip -c > main.synctex.gz"
                  "printf 'SyncTeX Version:1\\nInput:1:%s/./main.tex\\n!11\\n' \"$PWD\" | gzip -c > main.synctex.gz")))
  (is equal '("main.synctex.gz")
      (artifacts (shell-compare
                  "printf 'SyncTeX Version:1\\n' | gzip -c > main.synctex.gz"
                  "printf 'SyncTeX Version:1' | gzip -c > main.synctex.gz")))
  (is equal '("main.synctex.gz")
      (artifacts (shell-compare
                  "printf 'SyncTeX Version:1\\n' | gzip -c > main.synctex.gz"
                  "printf 'SyncTeX Version:1\\n' > main.synctex.gz")))
  (is equal '("main.synctex")
      (artifacts (shell-compare
                  "printf 'This is LuaTeX, Version 1.22\\n' > main.synctex"
                  "printf 'This is lisptex, Version 0.0.1\\n' > main.synctex")))
  (is equal '("main.synctex")
      (artifacts (shell-compare
                  "printf 'addr: 0x55d0c0a81234\\n' > main.synctex"
                  "printf 'addr: 0x7f00a812\\n' > main.synctex")))
  (true (clean-p (shell-compare
                  "printf 'SyncTeX Version:2\\nInput:1:%s/./main.tex\\n' \"$PWD\" | gzip -c > main.synctex"
                  "printf 'SyncTeX Version:2\\nInput:1:%s/./main.tex\\n' \"$PWD\" | gzip -c > main.synctex")))
  (is equal '("main.synctex.gz")
      (artifacts (shell-compare
                  "printf 'SyncTeX Version:1\\n' | gzip -c > main.synctex.gz"
                  "true"))))

(define-test inputs-have-a-fixed-date
  :parent engines
  (let ((run (run-engine (shell-engine "date -u -r main.tex +%Y-%m-%dT%H:%M:%S") "")))
    (true (search "2001-09-09T01:46:40" (run-terminal run)))))

(define-test identical-nontranscript-fast-path-stays-strict
  :parent engines
  (true (clean-p (shell-compare
                  "printf 'cache data line 1\\nline 2\\n' > data.lua"
                  "printf 'cache data line 1\\nline 2\\n' > data.lua")))
  (is equal '("data.lua")
      (artifacts (shell-compare
                  "printf 'cache data line 1\\nline 2\\n' > data.lua"
                  "printf 'cache data line 1\\nline 3\\n' > data.lua")))
  (is equal '("data.lua")
      (artifacts (shell-compare
                  "printf '%s/a\\n' \"$PWD\" > data.lua"
                  "printf '%s/a\\n' \"${PWD%run1}run0\" > data.lua")))
  (let ((*read-limit* 64))
    (true (clean-p (shell-compare
                    "printf '0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdefextra' > data.lua"
                    "printf '0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdefextra' > data.lua")))
    (is equal '("data.lua")
        (artifacts (shell-compare
                    "printf '0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdefextra' > data.lua"
                    "printf '0123456789abcdefX123456789abcdef0123456789abcdef0123456789abcdefextra' > data.lua")))))

(define-test corpus-outcome-trims-run-files-and-keeps-pages
  :parent engines
  (let ((ref (lisptex.harness::make-run
              :by (shell-engine "true") :status :exited :code 0
              :terminal "big terminal output"
              :files '(("main.log" . "Output written on main.pdf (3 pages, 1234 bytes).")
                       ("cache/big.lua" . "huge cached table"))
              :directory "/tmp/r0" :location "/tmp/r0" :passes 2 :seconds 1.5)))
    (is = 3 (lisptex.harness::output-pages ref))
    (let ((trimmed (lisptex.harness::trim-run ref)))
      (is equal "" (run-terminal trimmed))
      (is equal '() (run-files trimmed))
      (is = 2 (run-passes trimmed))
      (is = 0 (run-code trimmed))
      (is = 1.5 (run-seconds trimmed)))))
