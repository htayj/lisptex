(in-package :lisptex.harness.tests)

(define-test tools :parent harness)

(defun write-executable (path content)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string content stream))
  (sb-posix:chmod (uiop:native-namestring path) #o755))

(defun call-with-fake-tools (scripts function)
  (lisptex.harness::call-with-scratch-directory
   (lambda (bin-dir)
     (loop for (name . body) in scripts
           do (write-executable (lisptex.harness::native bin-dir name) body))
     (let ((path-env (format nil "PATH=~A:~A" bin-dir (or (uiop:getenv "PATH") ""))))
       (funcall function path-env bin-dir)))))

(define-test tools-run-isolated-per-engine-and-compare-strictly
  :parent tools
  (call-with-fake-tools
   '(("biber" . "#!/bin/sh
target=\"$1\"
printf '[12] Config.pm:324> INFO - This is Biber 2.21\\n' > \"$target.blg\"
printf '[55] biber:342> INFO - === Sun Dec 27, 2026, 00:59:20\\n' >> \"$target.blg\"
printf '[77] Biber.pm:421> INFO - Dir %s\\n' \"$PWD\" >> \"$target.blg\"
cat \"$target.bcf\" > \"$target.bbl\"
echo \"Biber ran on $target\"
"))
   (lambda (path-env bin-dir)
     (declare (ignore bin-dir))
     (let ((left (shell-engine "echo 'bcf-v1' > main.bcf; if [ -f main.bbl ]; then echo 'done' > main.aux; fi"))
           (right (shell-engine "echo 'bcf-v1' > main.bcf; if [ -f main.bbl ]; then echo 'done' > main.aux; fi"))
           (diff-bcf (shell-engine "echo 'bcf-v2' > main.bcf; if [ -f main.bbl ]; then echo 'done' > main.aux; fi")))
       (let ((clean (compare "" :reference left :subject right
                                :tools '(:biber) :environment (list path-env))))
         (true (clean-p clean))
         (is = 3 (run-passes (comparison-reference clean)))
         (is = 1 (length (run-tool-runs (comparison-reference clean))))
         (is equal "biber" (tool-run-name (first (run-tool-runs (comparison-reference clean)))))
         (is = 0 (tool-run-code (first (run-tool-runs (comparison-reference clean))))))
       (let ((div (compare "" :reference left :subject diff-bcf
                              :tools '(:biber) :environment (list path-env))))
         (false (clean-p div))
         (true (member "main.bcf" (artifacts div) :test #'string=))
         (true (member "main.bbl" (artifacts div) :test #'string=)))))))

(define-test every-bibliography-and-index-file-is-compared-strictly
  :parent tools
  (dolist (file '("main.aux" "main.bcf" "main.bbl" "main.blg" "main.run.xml" "main.idx" "main.ind"))
    (let ((cmp (shell-compare (format nil "echo left > ~A" file)
                              (format nil "echo right > ~A" file))))
      (is equal (list file) (artifacts cmp) "file ~A" file)))
  (let ((cmp (shell-compare
              "printf '[10] Config.pm:324> INFO - Biber\\n[50] biber:342> INFO - === Sun Dec 27, 2026, 00:59:20\\n[90] Utils.pm:479> ERROR - BibTeX subsystem: /tmp/biber_tmp_aaaa/0123456789abcdef0123456789abcdef_101.utf8, line 3\\n' > main.blg"
              "printf '[99] Config.pm:324> INFO - Biber\\n[88] biber:342> INFO - === Mon Jan  5, 2026, 12:34:56\\n[120] Utils.pm:479> ERROR - BibTeX subsystem: /var/tmp/biber_tmp_zzzz/0123456789abcdef0123456789abcdef_999.utf8, line 3\\n' > main.blg")))
    (true (clean-p cmp)))
  (let ((cmp (shell-compare
              "printf '[10] Utils.pm:479> ERROR - BibTeX subsystem: /tmp/biber_tmp_aaaa/0123456789abcdef0123456789abcdef_101.utf8, line 3\\n' > main.blg"
              "printf '[10] Utils.pm:479> ERROR - BibTeX subsystem: /tmp/biber_tmp_zzzz/0123456789abcdef0123456789abcdef_999.utf8, line 4\\n' > main.blg")))
    (is equal '("main.blg") (artifacts cmp))))

(define-test hanging-tool-times-out-and-is-never-clean
  :parent tools
  (call-with-fake-tools
   '(("biber" . "#!/bin/sh
sleep 60
"))
   (lambda (path-env bin-dir)
     (declare (ignore bin-dir))
     (let* ((start (get-internal-real-time))
            (engine (shell-engine "echo x > main.bcf"))
            (cmp (compare "" :reference engine :subject engine
                             :tools '(:biber) :tool-timeout 1 :environment (list path-env))))
       (false (clean-p cmp))
       (is eq :timeout (run-status (comparison-reference cmp)))
       (is eq :timeout (tool-run-status (first (run-tool-runs (comparison-reference cmp)))))
       (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))))))

(define-test unknown-and-missing-tools-signal-errors
  :parent tools
  (fail (run-engine (shell-engine "true") "" :tools '(:rm)) 'error)
  (fail (run-engine (shell-engine "true") "" :tools '(:bibtex8)
                    :environment '("PATH=/nonexistent"))
      'tool-not-found))

(define-test nonzero-tool-exit-continues-passes-and-compares-status
  :parent tools
  (call-with-fake-tools
   '(("biber" . "#!/bin/sh
target=\"$1\"
echo \"error on $target\" > \"$target.blg\"
if grep -q fail \"$target.bcf\"; then exit 2; fi
echo \"ok\" > \"$target.bbl\"
exit 0
"))
   (lambda (path-env bin-dir)
     (declare (ignore bin-dir))
     (let* ((failing (shell-engine "echo fail > main.bcf"))
            (passing (shell-engine "echo ok > main.bcf"))
            (both-fail (compare "" :reference failing :subject failing
                                   :tools '(:biber) :environment (list path-env)))
            (mismatch (compare "" :reference failing :subject passing
                                  :tools '(:biber) :environment (list path-env))))
       (true (clean-p both-fail))
       (is = 2 (run-passes (comparison-reference both-fail)))
       (is = 2 (tool-run-code (first (run-tool-runs (comparison-reference both-fail)))))
       (false (clean-p mismatch))
       (true (member "tool pass 1 (biber) exit status" (artifacts mismatch) :test #'string=))))))

(define-test tools-support-all-five-names-output-dir-and-spaces
  :parent tools
  (call-with-fake-tools
   '(("bibtex8" . "#!/bin/sh
printf 'pwd=%s arg=%s bib=%s\\n' \"$PWD\" \"$1\" \"$BIBINPUTS\" > \"$1.bbl\"
echo ok > \"$1.blg\"
")
     ("makeindex" . "#!/bin/sh
printf 'idx=%s\\n' \"$1\" > \"$1.ind\"
echo ok > \"$1.ilg\"
")
     ("makeglossaries" . "#!/bin/sh
printf 'args=%s|%s|%s\\n' \"$1\" \"$2\" \"$3\" > \"$2/$3.gls\"
echo ok > \"$2/$3.glg\"
"))
   (lambda (path-env bin-dir)
     (declare (ignore bin-dir))
     (let ((engine (shell-engine "echo aux > 'out/my paper.aux'; echo idx > 'out/my paper.idx'; echo ist > 'out/my paper.ist'; echo glo > 'out/my paper.glo'")))
       (let ((cmp (compare "" :reference engine :subject engine
                              :jobname "my paper" :output-directory "out"
                              :tools '(:bibtex8 :makeindex :makeglossaries)
                              :environment (list path-env))))
         (true (clean-p cmp))
         (let ((files (run-files (comparison-reference cmp))))
           (true (assoc "out/my paper.bbl" files :test #'string=))
           (true (assoc "out/my paper.ind" files :test #'string=))
           (true (assoc "out/my paper.gls" files :test #'string=))
           (true (search "arg=my paper bib=.:..:"
                         (cdr (assoc "out/my paper.bbl" files :test #'string=))))
           (true (search "idx=out/my paper"
                         (cdr (assoc "out/my paper.ind" files :test #'string=))))
           (true (search "args=-d|out|my paper"
                         (cdr (assoc "out/my paper.gls" files :test #'string=))))))))))

(define-test tool-reruns-when-pass-updates-its-input
  :parent tools
  (call-with-fake-tools
   '(("biber" . "#!/bin/sh
cat \"$1.bcf\" > \"$1.bbl\"
"))
   (lambda (path-env bin-dir)
     (declare (ignore bin-dir))
     (let* ((engine (shell-engine "if [ ! -f main.bbl ]; then echo v1 > main.bcf; elif grep -q v1 main.bbl; then echo v2 > main.bcf; fi"))
            (run (run-engine engine "" :tools '(:biber) :environment (list path-env))))
       (is = 3 (run-passes run))
       (is = 2 (length (run-tool-runs run)))
       (is equal (format nil "v2~%")
           (cdr (assoc "main.bbl" (run-files run) :test #'string=)))))))

(define-test cache-records-tools-jobname-and-output-directory
  :parent tools
  (call-with-cache
   (lambda (cache-dir)
     (declare (ignore cache-dir))
     (call-with-fake-tools
      '(("bibtex8" . "#!/bin/sh
echo ran > \"$1.bbl\"
echo tool-output
"))
      (lambda (path-env bin-dir)
        (declare (ignore bin-dir))
        (let* ((engine (make-engine :name "reference"
                                    :command (list "sh" "-c" "echo aux > 'out/my paper.aux'")))
               (fresh (run-engine engine "" :cache :use :jobname "my paper" :output-directory "out"
                                            :tools '(:bibtex8) :environment (list path-env)))
               (cached (run-engine engine "" :cache :use :jobname "my paper" :output-directory "out"
                                             :tools '(:bibtex8) :environment (list path-env))))
          (is equal "my paper" (run-jobname cached))
          (is equal "out" (run-output-directory cached))
          (is = 1 (length (run-tool-runs cached)))
          (is equal (tool-run-output (first (run-tool-runs fresh)))
              (tool-run-output (first (run-tool-runs cached))))
          (is equal (run-files fresh) (run-files cached))))))))
