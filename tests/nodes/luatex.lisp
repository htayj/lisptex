(in-package :lisptex.nodes.tests)

(defun luatex-path ()
  (loop for directory in (uiop:getenv-pathnames "PATH" :ensure-directory t)
        for path = (probe-file (merge-pathnames "luatex" directory))
        when path return path))

(defmacro with-scratch ((directory) &body body)
  `(let ((,directory (uiop:ensure-directory-pathname
                      (format nil "~alisptex-nodes-~36r/"
                              (namestring (uiop:temporary-directory))
                              (random (ash 1 62) (make-random-state t))))))
     (ensure-directories-exist ,directory)
     (unwind-protect (progn ,@body)
       (unless (uiop:getenvp "LISPTEX_KEEP_SCRATCH")
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)))))

(defun write-octet-text (string path)
  (with-open-file (s path :direction :output :if-exists :supersede :external-format :latin-1)
    (write-string string s)))

(defun read-octet-text (path)
  (with-open-file (s path :external-format :latin-1)
    (let* ((text (make-string (file-length s))))
      (subseq text 0 (read-sequence text s)))))

(defparameter *preamble* "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 \\newlinechar=-1
\\directlua{tex.enableprimitives('',tex.extraprimitives()) dofile('prelude.lua')}
")

(defparameter *prelude* "
function run_chunks(name)
  local chunks = {}
  for chunk in io.lines(name) do chunks[#chunks + 1] = chunk end
  return function(i) return assert(load(chunks[i]))() end
end
")

(defun run-luatex (tex &rest files)
  "Run TEX after the preamble, with FILES (name text ...) beside it. Return the log and the text of
out.txt, if there is one. Text is read and written as octets."
  (with-scratch (directory)
    (flet ((path (name) (merge-pathnames name directory)))
      (write-octet-text *prelude* (path "prelude.lua"))
      (loop for (name text) on files by #'cddr
            do (write-octet-text text (path name)))
      (write-octet-text (format nil "~a~a~%\\end~%" *preamble* tex) (path "oracle.tex"))
      (uiop:run-program (list (namestring (luatex-path))
                              "--ini" "--interaction=batchmode" "oracle.tex")
                        :directory directory :output nil :ignore-error-status t)
      (values (read-octet-text (path "oracle.log"))
              (and (probe-file (path "out.txt")) (read-octet-text (path "out.txt")))))))

(defun utf-8 (string)
  "The UTF-8 octets of STRING as characters."
  (map 'string #'code-char (sb-ext:string-to-octets string :external-format :utf-8)))

(defun lua-string (string)
  (format nil "\"~{\\~3,'0d~}\"" (map 'list #'char-code (utf-8 string))))
