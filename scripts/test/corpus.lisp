(require :asdf)

(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))))
  (push (merge-pathnames "harness/" root) asdf:*central-registry*)
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (asdf:load-system "lisptex-harness")))

(let ((status (uiop:symbol-call :lisptex.harness :corpus-main)))
  (finish-output)
  (uiop:quit status))
