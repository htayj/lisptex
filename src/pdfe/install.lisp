(in-package :lisptex.pdfe)

(defun library-function-names () (sort (mapcar #'car *functions*) #'string<))

(defun install-table (state name functions)
  "Make the global table NAME, which is also in package.loaded."
  (lua:lua-create-table state 0 (length functions))
  (loop for (key . function) in functions
        do (lua:lua-push-function state function)
           (lua:lua-set-field state -2 key))
  (lua:lua-get-field state lua:+lua-registryindex+ "_LOADED")
  (when (lua:lua-table-p state -1)
    (lua:lua-push-value state -2)
    (lua:lua-set-field state -2 name))
  (lua:lua-pop state 1)
  (lua:lua-set-global state name))

(defun open-pdfe-library (state &key (warning (lambda (tag text) (warn "~a: ~a" tag text)))
                                     memory-document)
  "Install the tables pdfe and pdfscanner in the Lua STATE. WARNING and MEMORY-DOCUMENT are those
of PDFE-LIBRARY."
  (let ((library (make-pdfe-library state warning memory-document)))
    (flet ((bound (function) (lambda (state) (funcall function library state))))
      (loop for (kind . name) in *kinds*
            do (lua:lua-register-metatable
                state name
                :metamethods (loop for (its-kind method . function) in *metamethods*
                                   when (eq its-kind kind)
                                     collect (cons method (bound function)))))
      (lua:lua-register-metatable state *scanner* :methods *scanner-methods*)
      (install-table state "pdfe" (loop for (name . function) in *functions*
                                        collect (cons name (bound function))))
      (install-table state "pdfscanner" (list (cons "scan" (bound #'scan)))))
    library))
