(in-package :lisptex.main.tests)

(define-test command-line)

(defun run-captured (&rest arguments)
  (let* ((code nil)
         (output (with-output-to-string (output)
                   (setf code (run-command-line arguments :output output
                                                          :errors (make-broadcast-stream))))))
    (values code output)))

(define-test informational-actions
  :parent command-line
  (multiple-value-bind (code output) (run-captured "--version")
    (is = 0 code)
    (true (search "This is lisptex, Version" output)))
  (multiple-value-bind (code output) (run-captured "--help")
    (is = 0 code)
    (true (search "Usage: lisptex" output))))

(define-test first-line-commands-run-and-write-a-log
  :parent command-line
  (let ((directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp (uiop:native-namestring
                                       (merge-pathnames "lisptex-main-XXXXXX"
                                                        (uiop:temporary-directory)))))))
    (unwind-protect
         (multiple-value-bind (code output)
             (run-captured "--ini" "--interaction=nonstopmode" "--jobname=job"
                           (format nil "--output-directory=~A" (uiop:native-namestring directory))
                           "\\message{hello}\\undefined\\end")
           (is = 1 code)
           (true (search "(INITEX)" output))
           (true (search "hello" output))
           (true (search "! Undefined control sequence." output))
           (true (search "**\\message{hello}"
                         (uiop:read-file-string (merge-pathnames "job.log" directory)))))
      (uiop:delete-directory-tree directory :validate t))))
