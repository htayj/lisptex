(require :asdf)

(defpackage :lisptex.test-runner (:use :cl))
(in-package :lisptex.test-runner)

(defvar *reports* '())

(defun fail (control &rest arguments)
  (format t "~&~?~%" control arguments)
  (finish-output)
  (uiop:quit 1 nil))

(defun record-reports ()
  (sb-int:encapsulate (uiop:find-symbol* :test :parachute) 'record
                      (lambda (function &rest arguments)
                        (let ((report (apply function arguments)))
                          (push report *reports*)
                          report))))

(defun failed-report-p (report)
  (not (eq :passed (uiop:symbol-call :parachute :status report))))

(let* ((name (first (uiop:command-line-arguments)))
       (root (uiop:pathname-parent-directory-pathname
              (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))))
       (tests (concatenate 'string name "/tests")))
  (dolist (directory (list root (merge-pathnames "harness/" root)))
    (push directory asdf:*central-registry*))
  (handler-bind ((error (lambda (condition)
                          (sb-debug:print-backtrace :count 20)
                          (fail "~A: ~A" (type-of condition) condition))))
    (asdf:load-system "parachute")
    (record-reports)
    (unless (asdf:find-system tests nil)
      (format t "~&no ~A system~%" tests)
      (uiop:quit 2))
    (asdf:test-system tests)
    (cond ((null *reports*) (fail "~A ran no parachute tests" tests))
          ((some #'failed-report-p *reports*) (fail "~A failed" tests))
          (t (uiop:quit 0)))))
