(in-package :lisptex.main)

(defparameter *usage*
  "Usage: lisptex --lua=FILE [OPTION]... [TEXNAME[.tex]] [COMMANDS]
   or: lisptex --lua=FILE [OPTION]... \\FIRST-LINE
   or: lisptex --lua=FILE [OPTION]... &FMT ARGS

  Run lisptex on TEXNAME, usually creating TEXNAME.pdf.  Any remaining COMMANDS are processed as
  input after TEXNAME is read.  Options have to come before TEXNAME.

  If the first non-option argument begins with a backslash, all non-option arguments are an input
  line; if it begins with a &, the next word is the format to read.

   --cnf-line=STRING             parse STRING as a configuration file line
   --credits                     display credits and exit
   --debug-format                enable format debugging
   --draftmode                   switch on draft mode (generates no output PDF)
   --[no-]check-dvi-total-pages  exit when DVI exceeds 65535 pages (default: check)
   --[no-]file-line-error        disable/enable file:line:error style messages
   --[no-]file-line-error-style  aliases of --[no-]file-line-error
   --engine=STRING               be luatex or luahbtex, which has the luaharfbuzz library
                                 (default: by the name of the program)
   --fmt=FORMAT                  load the format file FORMAT
   --halt-on-error               stop processing at the first error
   --help                        display help and exit
   --ini                         be the initial program, for dumping formats
   --interaction=STRING          batchmode, nonstopmode, scrollmode or errorstopmode
   --jobname=STRING              set the job name to STRING
   --kpathsea-debug=NUMBER       set path searching debugging flags according to the bits of NUMBER
   --lua=FILE                    load and execute a lua initialization script
   --luadebug                    enable lua debug library
   --[no-]mktex=FMT              disable/enable mktexFMT generation (FMT=tex/tfm)
   --nosocket                    disable the lua socket library
   --no-socket                   disable the lua socket library
   --socket                      enable the lua socket library
   --output-comment=STRING       use STRING for DVI file comment instead of date
   --output-directory=DIR        use existing DIR as the directory to write files in
   --output-format=FORMAT        use FORMAT for job output; FORMAT is 'dvi' or 'pdf'
   --progname=STRING             set the program name to STRING
   --recorder                    enable filename recorder
   --safer                       disable easily exploitable lua commands
   --[no-]shell-escape           disable/enable system commands
   --shell-restricted            restrict system commands to a list of commands given in texmf.cnf
   --synctex=NUMBER              enable synctex
   --utc                         init time to UTC
   --version                     display version and exit

  --luaonly                      run a lua file, then exit
  --luaconly                     byte-compile a lua file, then exit
  --luahashchars                 the bits used by current Lua interpreter for strings hashing
")

(defparameter *credits*
  "lisptex runs with parts of LuaTeX and the libraries it is built from:

lua       : Roberto Ierusalimschy, Waldemar Celes and Luiz Henrique de Figueiredo
metapost  : John Hobby, Taco Hoekwater, Luigi Scarso, Hans Hagen and friends
luatex    : Hans Hagen, Hartmut Henkel, Taco Hoekwater and Luigi Scarso
harfbuzz  : Behdad Esfahbod and others
luaharfbuzz : Deepak Jois, Khaled Hosny
")

(defun compile-lua (arguments program)
  "Be texluac. The C code ends the process itself when something is wrong."
  (let ((library (merge-pathnames "luac.so" (uiop:getenv "LISPTEX_LUALIBS")))
        (arguments (cons program arguments)))
    (cffi:load-foreign-library library)
    (finish-output *standard-output*)
    (cffi:with-foreign-object (argv :pointer (1+ (length arguments)))
      (loop for argument in arguments
            for i from 0
            do (setf (cffi:mem-aref argv :pointer i)
                     (cffi:foreign-string-alloc argument :encoding :utf-8)))
      (setf (cffi:mem-aref argv :pointer (length arguments)) (cffi:null-pointer))
      (cffi:foreign-funcall "luac_main" :int (length arguments) :pointer argv :int))))

(defun texluac-name-p (program)
  (string-equal "texluac" (file-stem program)))

(defun run-command-line (arguments &key (output *standard-output*) (errors *error-output*)
                                     (program "lisptex"))
  "Run lisptex with the list of strings ARGUMENTS and return its exit code. Under a PROGRAM name
that contains texlua it runs a Lua script, as with --luaonly."
  (if (and arguments (texluac-name-p program))
      (compile-lua arguments program)
      (let ((options (parse-arguments arguments :program program)))
        (format errors "~{~A~%~}" (mapcar (lambda (warning) (format nil "~A: ~A" program warning))
                                          (options-warnings options)))
        (ecase (options-action options)
          (:help (write-string *usage* output) 0)
          (:version
           (format output "~A~%~%Execute  'lisptex --credits'  for credits and version details.~%"
                   (banner options))
           0)
          (:credits (format output "~A~%~%~A" (banner options) *credits*) 0)
          (:compile (compile-lua (rest arguments) "luatex"))
          (:run (let ((*error-output* errors))
                  (run-engine options output)))))))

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
