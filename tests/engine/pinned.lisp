(in-package :lisptex.engine.tests)

(defparameter *programs-directory*
  (merge-pathnames "programs/" (asdf:system-relative-pathname "lisptex-engine" "tests/engine/")))

(define-test pinned-programs
  (if (engines-available-p)
      (dolist (path (sort (directory (merge-pathnames "*.tex" *programs-directory*))
                          #'string< :key #'namestring))
        (let ((comparison (harness:compare (uiop:read-file-string path :external-format :latin-1)
                                           :level 1 :timeout 30)))
          (unless (harness:clean-p comparison)
            (format t "~&--- ~A~%" (pathname-name path))
            (harness:report-comparison comparison))
          (true (harness:clean-p comparison) (pathname-name path))
          (true (same-opaque-files-p comparison) (pathname-name path))))
      (skip "luatex or build/lisptex is not available")))

(define-test pinned-mktexpk
  (if (engines-available-p)
      (let* ((path (merge-pathnames "pdf-mktexpk.tex" *programs-directory*))
             (comparison (harness:compare (uiop:read-file-string path :external-format :latin-1)
                                          :level 3 :accept :identical :timeout 30
                                          :environment '("MKTEXPK=1"))))
        (unless (harness:clean-p comparison)
          (format t "~&--- pdf-mktexpk (MKTEXPK=1)~%")
          (harness:report-comparison comparison))
        (true (harness:clean-p comparison) "pdf-mktexpk")
        (is = 0 (harness:run-code (harness:comparison-subject comparison))))
      (skip "luatex or build/lisptex is not available")))
