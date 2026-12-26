(require :asdf)

(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))))
      (target (uiop:parse-native-namestring (first (uiop:command-line-arguments)))))
  (push root asdf:*central-registry*)
  (asdf:load-system "lisptex")
  (uiop:symbol-call :lisptex.main :warm-up)
  (sb-ext:save-lisp-and-die target :executable t
                                   :save-runtime-options :accept-runtime-options
                                   :toplevel (uiop:find-symbol* :toplevel :lisptex.main)))
