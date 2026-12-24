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
