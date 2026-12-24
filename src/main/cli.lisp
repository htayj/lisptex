(in-package :lisptex.main)

(defparameter *usage*
  "Usage: lisptex [OPTION]... [TEXNAME[.tex]] [COMMANDS]
   or: lisptex [OPTION]... \\FIRST-LINE

   --fmt=FORMAT              load the format file FORMAT
   --file-line-error         start error messages with file:line:
   --halt-on-error           stop processing at the first error
   --help                    display help and exit
   --ini                     be iniluatex, for dumping formats
   --interaction=STRING      batchmode, nonstopmode, scrollmode or errorstopmode
   --jobname=STRING          set the job name to STRING
   --lua=FILE                load and execute the Lua initialization script FILE
   --luaonly                 run a Lua file, then exit
   --[no-]shell-escape       disable/enable system commands
   --shell-restricted        restrict system commands to a list of commands
   --safer                   disable easily exploitable Lua commands
   --output-directory=DIR    use existing DIR as the directory to write files in
   --output-format=FORMAT    'dvi' or 'pdf'
   --version                 display version and exit
")

(defun texlua-name-p (program)
  (and (search "texlua" program) t))

(defun run-command-line (arguments &key (output *standard-output*) (errors *error-output*)
                                     (program "lisptex"))
  "Run lisptex with the list of strings ARGUMENTS and return its exit code. Under a PROGRAM name
that contains texlua it runs a Lua script, as with --luaonly."
  (let ((options (parse-arguments (if (texlua-name-p program)
                                      (cons "--luaonly" arguments)
                                      arguments)
                                  :program program)))
    (format errors "~{lisptex: ~A~%~}" (options-warnings options))
    (ecase (options-action options)
      (:help (write-string *usage* output) 0)
      (:version (format output "~A~%" (banner options)) 0)
      (:run (run-engine options output)))))

(defun toplevel ()
  (sb-ext:disable-debugger)
  (let ((code (handler-case (run-command-line (uiop:command-line-arguments)
                                              :program (or (uiop:argv0) "lisptex"))
                (error (condition)
                  (format *error-output* "lisptex: ~A~%" condition)
                  1))))
    (finish-output *standard-output*)
    (finish-output *error-output*)
    (uiop:quit code)))
