(in-package :lisptex.main)

(defun install-pdfe-libraries (state libraries)
  (declare (ignore libraries))
  (lisptex.pdfe:open-pdfe-library state :warning #'lisptex.engine::normal-warning))

(lisptex.engine:register-lua-library "pdfe" 'install-pdfe-libraries)

(loop for (name . fn)
        in `(("luatex_engine" . ,(lambda () lisptex.lualibs:*engine*))
             ("kpse_used" . ,(lambda () (if lisptex.engine::kpse 1 0)))
             ("luadebug_option" . ,(lambda () (if (lisptex.engine::job-lua-debug lisptex.engine::job) 1 0)))
             ("output_directory" . ,(lambda () (lisptex.engine::job-output-directory lisptex.engine::job)))
             ("max_strings" . ,(lambda () lisptex.engine::max-strings))
             ("hash_extra" . ,(lambda () (lisptex.eqtb:hash-extra lisptex.engine::eqtb)))
             ("stack_size" . ,(lambda () (lisptex.tokens:input-stack-size lisptex.engine::in)))
             ("nest_size" . ,(lambda () lisptex.engine::nest-size))
             ("param_size" . ,(lambda () (lisptex.tokens:input-param-size lisptex.engine::in)))
             ("buf_size" . ,(lambda () (lisptex.tokens:input-buf-size lisptex.engine::in)))
             ("save_size" . ,(lambda () (lisptex.eqtb:save-size lisptex.engine::eqtb))))
      do (setf (cdr (assoc name lisptex.texlib::*status-fields* :test #'string=)) fn))

(defvar *run-options* nil "The OPTIONS of the current run, or NIL for a run without a command line.")
(defvar *recorder* nil)
(defvar *run-engine* nil "The engine of the current run, for what is left to do after it.")

(defun apply-parameter-options (options)
  (macrolet ((parameter (code) `(lisptex.engine::int-par ,code)))
    (when (options-output-format options)
      (setf (parameter lisptex.eqtb:+output-mode-code+)
            (if (eq :pdf (options-output-format options)) 1 0)))
    (when (options-draft-mode options)
      (setf (parameter lisptex.eqtb:+draft-mode-code+) 1))))

(defun script-finished-p (state)
  "Whether luatex-core.lua has run, which follows the --lua script. LuaTeX records nothing before."
  (lisptex.lua:lua-get-global state "LUATEXCOREVERSION")
  (prog1 (not (eq (lisptex.lua:lua-type state -1) :nil))
    (lisptex.lua:lua-pop state 1)))

(defun recording-functions (state)
  "Functions of a file name that record it as read and as written, or NIL twice."
  (when *recorder*
    (let ((recorder *recorder*))
      (flet ((recording (kind)
               (lambda (name)
                 (when (and lisptex.engine::kpse
                            (or (null (options-lua-init *run-options*)) (script-finished-p state)))
                   (record recorder kind name))
                 (values))))
        (values (recording "INPUT") (recording "OUTPUT"))))))

(defun install-host (state libraries)
  "Connect the C libraries, the kpse library and the recorder with the running engine."
  (declare (ignore libraries))
  (let ((lua-only (lisptex.engine:job-lua-only lisptex.engine::job)))
    (unless lua-only
      (multiple-value-bind (record-input record-output) (recording-functions state)
        (lisptex.lualibs:set-tex-host
         state
         :warning #'lisptex.engine::normal-warning
         :batch-mode-p (lambda ()
                         (= lisptex.print:+batch-mode+
                            (lisptex.print:printer-interaction lisptex.engine::printer)))
         :prompt (lambda () (lisptex.engine::tprint-nl "lua> ") (values))
         :record-input record-input)
        (let ((binding lisptex.engine::lua-kpse))
          (setf (lisptex.luakpse::kpse-binding-record-input binding) record-input
                (lisptex.luakpse::kpse-binding-record-output binding) record-output
                (lisptex.engine::job-record-input lisptex.engine::job) record-input
                (lisptex.engine::job-record-output lisptex.engine::job) record-output))))
    (when *run-options*
      (setf *run-engine* lisptex.engine::*e*)
      (unless lua-only
        (apply-parameter-options *run-options*)))))

(lisptex.engine:register-lua-library "host" 'install-host)
