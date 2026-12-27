(in-package #:lisptex.engine)

(defvar *lua-library-installers* '()
  "Functions of a Lua state and its lualibs LIBRARIES object. START-LUA calls them, oldest first,
between opening LuaTeX's general libraries and applying luatex-core.lua. This is how the tex,
token, callback, status, texio and node libraries reach the engine's state.")

(defun register-lua-library (name installer)
  "Add INSTALLER under NAME, replacing an earlier installer of that name."
  (let ((entry (assoc name *lua-library-installers* :test #'string=)))
    (if entry
        (setf (cdr entry) installer)
        (setf *lua-library-installers*
              (append *lua-library-installers* (list (cons name installer))))))
  name)

(defparameter *traceback-source*
  (uiop:read-file-string
   (asdf:system-relative-pathname "lisptex-engine" "src/engine/traceback.lua")))

(defstruct (lua-token (:constructor make-lua-token (tok &optional origin)))
  "A token userdata: one token and where it came from."
  (tok 0 :type fixnum)
  (origin nil))

;;; Leaving the run from inside Lua. A Lisp exit may not cross Lua's C frames, so the exit is kept
;;; in PENDING-EXIT, Lua unwinds with an error of its own, and the Lisp caller signals it again.

(defparameter *exit-marker* "lisptex: the run is ending")

(defun call-guarded (function arguments)
  (when pending-exit (lua:lua-raise *exit-marker*))
  (handler-case
      (handler-bind ((tb:capacity-exceeded
                       (lambda (condition)
                         (overflow (tb:capacity-exceeded-name condition)
                                   (tb:capacity-exceeded-size condition))))
                     (tb:confusion
                       (lambda (condition)
                         (confusion (tb:confusion-place condition)))))
        (apply function arguments))
    (pr:engine-exit (condition)
      (setf pending-exit condition)
      (lua:lua-raise *exit-marker*))))

(defun resume-pending-exit ()
  (when pending-exit
    (let ((condition pending-exit))
      (setf pending-exit nil)
      (error condition))))

(defgeneric lua-userdata-name (value)
  (:documentation "The metatable name of the userdata VALUE becomes in Lua, or NIL.")
  (:method (value) (declare (ignore value)) nil)
  (:method ((value lua-token)) "luatex.token"))

(defun push-lua-value (state value)
  (let ((name (and (typep value 'structure-object) (lua-userdata-name value))))
    (cond ((nd:node-p value) (push-node-value state value))
          (name (lua:lua-push-userdata state value name))
          ((simple-vector-p value)
           (lua:lua-create-table state (length value) 0)
           (loop for element across value
                 for i from 1
                 do (push-lua-value state element)
                    (lua:lua-raw-set-i state -2 i)))
          (t (lua:lua-push-lisp state value)))))

(defun lua-primitive (function)
  "FUNCTION as a Lua C function: arguments arrive as Lisp values, strings as octets."
  (lambda (state)
    (let* ((count (lua:lua-get-top state))
           (arguments (loop for i from 1 to count
                            collect (if (and node-library
                                             (nl:userdata-node-p node-library state i))
                                        (handler-case (nl:userdata-node node-library state i)
                                          (lua:lua-raise-error () nil))
                                        (lua:lua-to-lisp state i))))
           (results (multiple-value-list (call-guarded function arguments))))
      (lua:lua-check-stack state (+ 4 (length results)))
      (dolist (result results)
        (push-lua-value state result))
      (length results))))

(defun push-primitive-table (state primitives)
  "A table of PRIMITIVES, an alist of names and Lisp functions."
  (lua:lua-new-table state)
  (loop for (name . function) in primitives
        do (lua:lua-push-function state (lua-primitive function))
           (lua:lua-set-field state -2 name)))

(defun run-lua-library-chunk (state source chunk-name libraries primitives)
  "Call the chunk SOURCE with lualibs' argument checkers and a table of PRIMITIVES."
  (lua:with-lua-stack-guard (state 0)
    (lua:lua-load-string state source :chunk-name chunk-name)
    (lua:lua-push-ref state (ll::libraries-support libraries))
    (push-primitive-table state primitives)
    (lua:lua-pcall state 2 0)))

;;; Protected calls and LuaTeX's report of what went wrong in them.

(defun c-string-octets (octets)
  (let ((end (position 0 octets)))
    (if end (subseq octets 0 end) octets)))

(defun luatex-error (fatal)
  "luatex_error: report the error value on top of the Lua stack."
  (let ((message (and (eq (lua:lua-type lua-state -1) :string)
                      (c-string-octets (lua:lua-to-bytes lua-state -1)))))
    (when message (setf last-lua-error message))
    (if fatal
        (normal-error "lua" message)
        (normal-warning "lua" message))))

(defun luatex-registry-state ()
  "How many entries the array of Lua's registry has when LuaTeX 1.22 starts to read its input (the
names of lua_key_index and what luainit.c keeps there), and the references it has released by then.
Measured: luahbtex has six entries more, and with unrestricted shell escape the released reference
is in use."
  (let ((length (if (string= ll:*engine* "luahbtex") 784 778)))
    (if (eq (shell-escape-setting) :unrestricted)
        (values (1+ length) '())
        (values length (list (1+ length))))))

(defun exception-table-references ()
  "The hook of lisptex.hyph that keeps a registry reference per table of exceptions, as texlang.c
does."
  (let ((references (make-hash-table :test #'eq)))
    (lambda (language event)
      (when (and lua-state (lua:lua-state-open-p lua-state))
        (ecase event
          (:create (lua:lua-new-table lua-state)
           (setf (gethash language references) (lua:lua-raw-ref lua-state)))
          (:clear (let ((reference (gethash language references)))
                    (when reference
                      (lua:lua-raw-unref lua-state reference)
                      (remhash language references)))))))))

(defun note-format-exceptions ()
  "undump_language_data loads the exceptions of every language of the format, lowest number
first, and so takes a registry reference for each."
  (when hy:*exception-table-hook*
    (loop for language across (hy:language-table-languages languages)
          when (and language (hy:tex-language-exceptions language))
            do (funcall hy:*exception-table-hook* language :create))))

(defun lua-traced-pcall (argument-count)
  "lua_pcall of the function below its ARGUMENT-COUNT arguments, under lua_traceback. Returns the
status; a failed call leaves its error value on the stack."
  (let* ((state lua-state)
         (base (- (lua:lua-get-top state) argument-count)))
    (lua:lua-push-ref state lua-traceback)
    (lua:lua-insert state base)
    (let ((status (lua:lua-raw-pcall state argument-count 0 base)))
      (lua:lua-remove state base)
      (resume-pending-exit)
      status)))

(defun lua-run-pushed (argument-count)
  "Call the function and arguments on the Lua stack as LuaTeX calls a chunk for TeX."
  (let ((status (lua-traced-pcall argument-count)))
    (unless (= status lua:+lua-ok+)
      (lua:lua-collect-garbage lua-state)
      (luatex-error (/= status lua:+lua-errrun+)))))

(defmacro with-lua-call (() &body body)
  "BODY as one entry into Lua from TeX: lua_active, and the stack as it was."
  (let ((top (gensym "TOP")))
    `(let ((,top (lua:lua-get-top lua-state)))
       (incf lua-active)
       (setf (ll:libraries-call-level lua-libraries) lua-active)
       (unwind-protect (progn ,@body)
         (decf lua-active)
         (setf (ll:libraries-call-level lua-libraries) lua-active)
         (when (lua:lua-state-open-p lua-state)
           (lua:lua-set-top lua-state ,top))))))

(defun lua-load-chunk (octets chunk-name)
  "luaL_loadbuffer. True when the chunk is on the stack; otherwise the error has been reported."
  (handler-case (progn (lua:lua-load-bytes lua-state octets :chunk-name chunk-name) t)
    (lua:lua-condition (condition)
      (lua:lua-push-bytes lua-state (lua:lua-condition-error-object condition))
      (luatex-error (not (typep condition 'lua:lua-syntax-error)))
      nil)))

(defun lua-chunk-name (name default)
  "NAME is a token list, a \\luaname register number minus 65536, or 0."
  (cond ((not (integerp name)) (tokenlist-to-cstring name t))
        ((minusp name)
         (or (gethash (+ name 65536) (ll:libraries-names lua-libraries)) default))
        (t default)))

(defun lua-token-call (tokens name)
  "luatokencall: run the text of TOKENS as a Lua chunk."
  (with-lua-call ()
    (let ((octets (tokenlist-to-cstring tokens t)))
      (when (and (plusp (length octets))
                 (lua-load-chunk octets (lua-chunk-name name "=[\\directlua]")))
        (lua-run-pushed 0)))))

(defun lua-function-call (slot)
  "luafunctioncall: call entry SLOT of the functions table with SLOT."
  (with-lua-call ()
    (let ((state lua-state))
      (lua:lua-push-ref state (ll:libraries-functions lua-libraries))
      (lua:lua-raw-get-i state -1 slot)
      (when (eq (lua:lua-type state -1) :function)
        (lua:lua-push-integer state slot)
        (lua-run-pushed 1)))))

(defun lua-bytecode-call (slot)
  (with-lua-call ()
    (let* ((bytecodes (ll:libraries-bytecodes lua-libraries))
           (code (gethash slot bytecodes)))
      (cond ((and (null code)
                  (> slot (loop for index being the hash-keys of bytecodes
                                maximize index into largest
                                finally (return (or largest -1)))))
             (lua-panic "bytecode register out of range"))
            ((or (null code) (zerop (length code)))
             (lua-panic "undefined bytecode register"))
            ((handler-case (progn (lua:lua-load-bytes lua-state code :chunk-name "bytecode") t)
               (lua:lua-condition () nil))
             (lua:lua-push-integer lua-state slot)
             (lua-run-pushed 1))
            (t (lua-panic "bytecode register doesn't load well"))))))

(defvar *local-call-escape* nil
  "True while tex.runtoks runs a function. LuaTeX calls it unprotected, so its error leaves local
control at once and belongs to the chunk that called tex.runtoks.")

(defun lua-local-call (index)
  "The function tex.runtoks left at INDEX of the local functions table."
  (with-lua-call ()
    (lua:lua-push-ref lua-state lua-local-functions)
    (lua:lua-raw-get-i lua-state -1 index)
    (when (eq (lua:lua-type lua-state -1) :function)
      (let ((status (lua-traced-pcall 0)))
        (unless (= status lua:+lua-ok+)
          (cond ((and *local-call-escape* (eq (lua:lua-type lua-state -1) :string))
                 (throw 'local-call-failure (lua:lua-to-bytes lua-state -1)))
                (t (lua:lua-collect-garbage lua-state)
                   (luatex-error (/= status lua:+lua-errrun+)))))))))

(defun lua-panic (message)
  "An error raised outside any protected call ends LuaTeX at once."
  (update-terminal)
  (let ((error-output (sb-sys:make-fd-stream 2 :output t :buffering :none)))
    (format error-output "PANIC: unprotected error in call to Lua API (~A)~%" message))
  (error 'pr:engine-exit :code 134))

(defun lua-call-after (thunk)
  "The common frame of every TeX command that runs Lua: forget earlier prints, run, read new ones."
  (setf luacstrings 0)
  (funcall thunk)
  (when (plusp luacstrings)
    (lua-string-start)))

;;; The text a token list has for Lua.

(defvar *in-lua-escape* nil)

(defun tokenlist-to-cstring (tokens inhibit-par &key quiet)
  "tokenlist_to_cstring: the octets of TOKENS, without any \\par tokens when INHIBIT-PAR.
QUIET is tokenlist_to_xstring, which leaves out whatever has no proper text."
  (declare (type tk:token-list tokens))
  (let ((out (make-array (+ 64 (* 2 (length tokens))) :element-type 'octet))
        (size 0)
        (escape (int-par +escape-char-code+))
        (match-chr 35)
        (n 48))
    (declare (type octets out) (type (integer 0 #.(ash most-positive-fixnum -4)) size)
             (type fixnum match-chr n))
    (labels ((out-byte (b)
               (declare (type fixnum b))
               (when (= size (length out))
                 (setf out (replace (make-array (* 2 size) :element-type 'octet) out)))
               (setf (aref out size) (logand b 255))
               (incf size))
             (out-code (code)
               (declare (type (unsigned-byte 32) code))
               (cond ((< code #x80) (out-byte code))
                     ((< code #x800)
                      (out-byte (logior #xC0 (ash code -6)))
                      (out-byte (logior #x80 (logand code #x3F))))
                     ((< code #x10000)
                      (out-byte (logior #xE0 (ash code -12)))
                      (out-byte (logior #x80 (logand (ash code -6) #x3F)))
                      (out-byte (logior #x80 (logand code #x3F))))
                     ((< code #x110000)
                      (out-byte (logior #xF0 (ash code -18)))
                      (out-byte (logior #x80 (logand (ash code -12) #x3F)))
                      (out-byte (logior #x80 (logand (ash code -6) #x3F)))
                      (out-byte (logior #x80 (logand code #x3F))))
                     (t (out-byte code))))
             (out-string (string)
               (declare (type string string))
               (loop for char across string do (out-code (char-code char))))
             (out-esc (string)
               (when (and (> escape 0) (< escape #x110000)) (out-code escape))
               (out-string string)))
      (loop for token across tokens
            do (cond
                 ((>= token +cs-token-flag+)
                  (unless (and inhibit-par (= token par-token))
                    (let ((cs (- token +cs-token-flag+)))
                      (cond ((= cs +null-cs+)
                             (unless quiet
                               (out-esc "csname")
                               (out-esc "endcsname")))
                            (t
                             (let ((name (cs-name-string cs)))
                               (cond ((= cs +undefined-control-sequence+)
                                      (unless quiet (out-esc "IMPOSSIBLE.")))
                                     ((null name) (unless quiet (out-esc "NONEXISTENT.")))
                                     ((tb:active-name-p name)
                                      (out-string (subseq name 1)))
                                     (t
                                      (when (and (>= escape 0) (< escape #x110000))
                                        (out-code escape))
                                      (out-string name)
                                      (when (or (/= (length name) 1)
                                                (= (cat-code-of (char-code (char name 0)))
                                                   +letter-cmd+))
                                        (out-byte 32))))))))))
                 (t
                  (let ((cmd (ash token -21))
                        (chr (logand token #x1FFFFF)))
                    (cond ((or (= cmd +left-brace-cmd+) (= cmd +right-brace-cmd+)
                               (= cmd +math-shift-cmd+) (= cmd +tab-mark-cmd+)
                               (= cmd +sup-mark-cmd+) (= cmd +sub-mark-cmd+)
                               (= cmd +spacer-cmd+) (= cmd +letter-cmd+)
                               (= cmd +other-char-cmd+))
                           (out-code chr))
                          ((= cmd +mac-param-cmd+)
                           (when (and (zerop is-in-csname) (not *in-lua-escape*))
                             (out-code chr))
                           (out-code chr))
                          ((= cmd tk:+out-param-cmd+)
                           (out-code match-chr)
                           (cond ((<= chr 9) (out-byte (+ chr 48)))
                                 (t (out-byte 33) (return))))
                          ((= cmd tk:+match-cmd+)
                           (setf match-chr chr)
                           (out-code chr)
                           (incf n)
                           (out-byte n)
                           (when (> n 57) (return)))
                          ((= cmd tk:+end-match-cmd+)
                           (when (zerop chr) (out-byte 45) (out-byte 62)))
                          (quiet)
                          (t (let ((text (pr:internal-token-text (pr:printer-host printer)
                                                                 cmd chr)))
                               (when text (out-esc text))))))))))
    (subseq out 0 size)))

;;; What Lua prints for TeX to read (the spindles of ltexlib.c).

(defconstant +default-cat-table+ -1)
(defconstant +no-cat-table+ -2)

(defstruct (rope (:constructor make-rope (text token partial cattable)))
  (text nil :type (or null octets))
  (token nil)
  (partial nil)
  (cattable +default-cat-table+ :type fixnum))

(defstruct (lua-source (:constructor make-lua-source (ropes)))
  (ropes '() :type list)
  (cattable +default-cat-table+ :type fixnum))

(defmethod tk:source-close ((source lua-source))
  (setf (lua-source-ropes source) '()))

(defmethod tk:source-read-line ((source lua-source))
  nil)

(defmethod tk:source-last-line-p ((source lua-source))
  t)

(defun lua-store (text token partial cattable)
  "luac_store: queue a line, a piece of one, or a token for TeX to read after this Lua call."
  (incf luacstrings)
  (push (make-rope text token partial cattable) write-spindle)
  (values))

(defun lua-string-start ()
  "lua_string_start: a new input level that reads what Lua has printed so far."
  (check-file-levels)
  (let* ((source (make-lua-source (nreverse write-spindle)))
         (level (tk:push-file in source :kind :lua :name 21 :eager nil)))
    (setf write-spindle '()
          (tk:level-state level) tk:+state-mid-line+
          (tk:level-line level) 0)
    (note-file-level)
    level))

(defvar *constant-catcode-tables* (make-array 16 :initial-element nil))

(defun constant-catcode-table (catcode)
  "A catcode table in which every character has CATCODE."
  (or (svref *constant-catcode-tables* catcode)
      (setf (svref *constant-catcode-tables* catcode)
            (let ((page (make-array 256 :element-type '(unsigned-byte 4)
                                        :initial-element catcode)))
              (tk::%make-catcode-table
               :valid t
               :pages (make-array tk::+catcode-pages+ :initial-element page))))))

(defun lua-line-table (source)
  "The catcodes of the current line of SOURCE: a table, or NIL for a detokenized line."
  (let ((cattable (lua-source-cattable source)))
    (cond ((= cattable +default-cat-table+)
           (tk::find-catcode-table catcodes (int-par +cat-code-table-code+)))
          ((= cattable +no-cat-table+) nil)
          ((> cattable -255) (tk::find-catcode-table catcodes cattable))
          (t (constant-catcode-table (logand (- (- cattable) 255) 15))))))

(defun lua-next-line (input level source)
  "next_line for Lua input. True when LEVEL has a new line; NIL when the input stack changed."
  (incf (tk:level-line level))
  (let ((rope (and (not (tk::input-force-eof input)) (pop (lua-source-ropes source)))))
    (cond
      ((null rope)
       (setf (tk::input-force-eof input) nil)
       (tk:end-file-reading input)
       nil)
      ((rope-text rope)
       (let* ((text (rope-text rope))
              (start (tk:level-start level))
              (last (+ start (length text)))
              (buffer (tk:input-buffer input))
              (partial (rope-partial rope))
              (end-line-char (int-par +end-line-char-code+)))
         (declare (type fixnum start last))
         (check-buffer-overflow (1+ last))
         (when (< (length buffer) (+ last 32))
           (setf buffer (replace (make-array (* 2 (+ last 32)) :element-type 'octet
                                                               :initial-element 0)
                                 buffer)
                 (tk:input-buffer input) buffer))
         (replace buffer text :start1 start)
         (unless partial
           (loop while (and (> (1- last) start) (= 32 (aref buffer (1- last))))
                 do (decf last)))
         (setf (lua-source-cattable source) (rope-cattable rope))
         (unless partial
           (setf (tk:level-state level) tk:+state-new-line+))
         (cond ((or (null (lua-source-ropes source)) partial
                    (= (rope-cattable rope) +no-cat-table+)
                    (< end-line-char 0) (> end-line-char 127))
                (setf (tk:level-limit level) (1- last)))
               (t (setf (aref buffer last) end-line-char
                        (tk:level-limit level) last)))
         (setf (tk::input-first input) (1+ (tk:level-limit level))
               (tk:level-loc level) start)
         t))
      ((rope-token rope)
       (tk:back-input input (rope-token rope))
       nil)
      (t (setf (tk::input-force-eof input) nil)
         (tk:end-file-reading input)
         nil))))

(defun lua-get-next-file (input level)
  "get_next_file for a level of Lua input: lines may be partial and carry their own catcodes."
  (declare (type tk::input input) (type tk:level level))
  (let* ((source (tk:level-source level))
         (table (lua-line-table source))
         (chr 0)
         (cat 0))
    (declare (type fixnum chr cat))
    (macrolet ((deliver (cmd-form chr-form)
                 `(progn (setf (tk:input-cur-cmd input) ,cmd-form
                               (tk:input-cur-chr input) ,chr-form)
                         (return-from lua-get-next-file t))))
      (tagbody
       switch
         (when (> (tk:level-loc level) (tk:level-limit level))
           (unless (lua-next-line input level source)
             (return-from lua-get-next-file nil))
           (setf table (lua-line-table source))
           (go switch))
         (let ((buf (tk:input-buffer input))
               (loc (tk:level-loc level)))
           (declare (type fixnum loc))
           (setf chr (tk::decode-at input buf loc)
                 (tk:level-loc level) loc))
       reswitch
         (setf cat (tk::level-cat table chr))
         (let ((state (tk:level-state level)))
           (case cat
             (#.tk:+cat-ignore+ (go switch))
             (#.tk:+cat-escape+
              (setf (tk:level-state level) (tk::scan-control-sequence input level table))
              (return-from lua-get-next-file t))
             (#.tk:+cat-active+
              (tk::set-cs-meaning input (tk:active-cs (tk::input-env input) chr
                                                      (not (tk:input-no-new-cs input))))
              (setf (tk:level-state level) tk:+state-mid-line+)
              (return-from lua-get-next-file t))
             (#.tk:+cat-sup-mark+
              (let ((replacement (tk::process-sup-mark input level chr)))
                (when replacement
                  (setf chr replacement)
                  (go reswitch)))
              (setf (tk:level-state level) tk:+state-mid-line+)
              (deliver cat chr))
             (#.tk:+cat-invalid+
              (tk:tokenizer-error (tk::input-env input) :invalid-character chr)
              (return-from lua-get-next-file nil))
             (#.tk:+cat-spacer+
              (unless (= state tk:+state-mid-line+) (go switch))
              (setf (tk:level-state level) tk:+state-skip-blanks+)
              (deliver cat 32))
             (#.tk:+cat-car-ret+
              (setf (tk:level-loc level) (1+ (tk:level-limit level)))
              (cond ((= state tk:+state-mid-line+) (deliver tk:+cat-spacer+ 32))
                    ((= state tk:+state-skip-blanks+) (go switch))
                    (t (tk::set-cs-meaning input (tk:par-cs (tk::input-env input)))
                       (return-from lua-get-next-file t))))
             (#.tk:+cat-comment+
              (setf (tk:level-loc level) (1+ (tk:level-limit level)))
              (go switch))
             (#.tk:+cat-left-brace+
              (setf (tk:level-state level) tk:+state-mid-line+)
              (incf (tk:input-align-state input))
              (deliver cat chr))
             (#.tk:+cat-right-brace+
              (setf (tk:level-state level) tk:+state-mid-line+)
              (decf (tk:input-align-state input))
              (deliver cat chr))
             (t
              (setf (tk:level-state level) tk:+state-mid-line+)
              (deliver cat chr))))))))

;;; Starting the interpreter (luainterpreter of luastuff.c, lua_initialize of luainit.c).

(defun shell-escape-setting ()
  (cond ((job-lua-only job) :unrestricted)
        ((<= (job-shell-enabled job) 0) :disabled)
        ((job-shell-restricted job) :restricted)
        (t :unrestricted)))

(defun safer-setting ()
  (and (job-safer job) (not (job-lua-only job))))

(defun parse-shell-escape-commands (text)
  (let ((result '())
        (start 0)
        (len (length text)))
    (loop for comma = (position #\, text :start start)
          while comma
          do (push (subseq text start comma) result)
             (setf start (1+ comma)))
    (when (< start len)
      (push (subseq text start) result))
    (nreverse result)))

(defun init-shell-escape ()
  (cond ((< (job-shell-enabled job) 0)
         (setf (job-shell-enabled job) 0))
        (t
         (when (= (job-shell-enabled job) 0)
           (let ((v1 (and kpse (kp:kpse-var-value kpse "shell_escape"))))
             (when (and v1 (plusp (length v1)))
               (let ((c (char v1 0)))
                 (cond ((or (char= c #\t) (char= c #\y) (char= c #\1))
                        (setf (job-shell-enabled job) 1))
                       ((char= c #\p)
                        (setf (job-shell-enabled job) 1
                              (job-shell-restricted job) t)))))))
         (when (and (/= (job-shell-enabled job) 0) (job-shell-restricted job))
           (let ((v2 (and kpse (kp:kpse-var-value kpse "shell_escape_commands"))))
             (when v2
               (setf (job-shell-escape-commands job)
                     (parse-shell-escape-commands v2))))))))

(defun make-configured-kpse (exe prog)
  (let ((instance (kp:make-kpse exe prog :output-directory (job-output-directory job))))
    (dolist (line (job-cnf-lines job))
      (kp:kpse-apply-cnf-line instance line))
    (setf (kp::%kpse-debug instance)
          (logior (kp::%kpse-debug instance) (job-kpathsea-debug job))
          (kp::%kpse-record-input instance) (job-record-input job)
          (kp::%kpse-record-output instance) (job-record-output job))
    instance))

(defun progname-from-input (input)
  (let* ((slash (position #\/ input :from-end t))
         (base (if slash (subseq input (1+ slash)) input))
         (dot (position #\. base :from-end t)))
    (if dot (subseq base 0 dot) base)))

(defun init-kpse ()
  (let ((prog (job-progname job))
        (fmt (job-format job))
        (default-prog ll:*engine*))
    (cond ((null prog) (setf prog fmt))
          ((null fmt) (setf fmt prog)))
    (when (null prog)
      (cond (ini
             (when (job-input-name job)
               (setf prog (progname-from-input (job-input-name job))))
             (unless prog
               (setf prog default-prog)))
            (t
             (unless fmt
               (setf fmt default-prog))
             (setf prog fmt))))
    (setf (job-progname job) prog
          (job-format job) fmt)
    (let ((instance (make-configured-kpse "luatex" prog)))
      (setf kpse instance)
      (when lua-kpse
        (setf (lk::kpse-binding-instance lua-kpse) instance))
      (init-shell-escape)
      (init-start-time)
      (when lua-libraries
        (setf (ll:libraries-kpse-used-p lua-libraries) t))
      instance)))

(defun fix-dumpname ()
  (when (and (null (job-format job)) (not ini))
    (quit-startup "no format given, quitting~%")))

(defun quit-startup (control &rest arguments)
  "What luainit.c prints on the terminal before it gives up."
  (let ((out (or (and printer (pr:printer-term-out printer))
                 (job-terminal job)
                 *standard-output*))
        (text (apply #'format nil control arguments)))
    (if (subtypep (stream-element-type out) 'integer)
        (write-sequence (string-octets text) out)
        (write-string text out))
    (finish-output out))
  (pr:exit-run printer 1))

(defun startup-file-path (given)
  "find_filename: GIVEN where it is, or under $LUATEXDIR."
  (flet ((file (name)
           (let* ((path (native-path name))
                  (probed (and (plusp (length name)) (probe-file path))))
             (and probed
                  (not (uiop:directory-pathname-p probed))
                  (handler-case
                      (with-open-file (stream probed :direction :input :element-type 'octet)
                        (and stream (if work-directory path name)))
                    (file-error () nil))))))
    (or (file given)
        (let ((directory (uiop:getenvp "LUATEXDIR")))
          (and directory
               (plusp (length directory))
               (file (concatenate 'string
                                  (if (char= (char directory (1- (length directory))) #\/)
                                      (subseq directory 0 (1- (length directory)))
                                      directory)
                                  "/" given)))))))

(defun lua-round-number (state index)
  (let ((x (lua:lua-to-number state index)))
    (if (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))
        #x-80000000
        (let ((f (floor (+ x 0.5d0))))
          (if (<= #x-80000000 f #x7FFFFFFF)
              f
              #x-80000000)))))

(defun texconfig-boolean (state name default)
  (lua:with-lua-stack-guard (state 0)
    (lua:lua-get-global state "texconfig")
    (unwind-protect
         (if (eq (lua:lua-type state -1) :table)
             (progn
               (lua:lua-get-field state -1 name)
               (unwind-protect
                    (case (lua:lua-type state -1)
                      (:boolean (lua:lua-to-boolean state -1))
                      (:number (/= 0 (lua:lua-to-integer state -1)))
                      (t default))
                 (lua:lua-pop state 1)))
             default)
      (lua:lua-pop state 1))))

(defun texconfig-number (state name default)
  (lua:with-lua-stack-guard (state 0)
    (lua:lua-get-global state "texconfig")
    (unwind-protect
         (if (eq (lua:lua-type state -1) :table)
             (progn
               (lua:lua-get-field state -1 name)
               (unwind-protect
                    (if (eq (lua:lua-type state -1) :number)
                        (lua-round-number state -1)
                        default)
                 (lua:lua-pop state 1)))
             default)
      (lua:lua-pop state 1))))

(defun texconfig-string (state name)
  (lua:with-lua-stack-guard (state 0)
    (lua:lua-get-global state "texconfig")
    (unwind-protect
         (if (eq (lua:lua-type state -1) :table)
             (progn
               (lua:lua-get-field state -1 name)
               (unwind-protect
                    (if (eq (lua:lua-type state -1) :string)
                        (values (octets-string (c-string-octets (lua:lua-to-bytes state -1))) t)
                        (values nil nil))
                 (lua:lua-pop state 1)))
             (values nil nil))
      (lua:lua-pop state 1))))

(defun apply-texconfig (state)
  (unless (job-input-name job)
    (multiple-value-bind (value present) (texconfig-string state "jobname")
      (when present (setf (job-input-name job) value))))
  (unless (job-format job)
    (multiple-value-bind (value present) (texconfig-string state "formatname")
      (when present (setf (job-format job) value))))
  (let ((kpse-init (texconfig-boolean state "kpse_init" t)))
    (setf (job-kpse-init job) kpse-init)
    (when kpse-init
      (setf (job-lua-init-active job) nil)
      (init-kpse)))
  (setf (job-check-dvi-total-pages job)
        (texconfig-boolean state "check_dvi_total_pages" (job-check-dvi-total-pages job))
        (pr:printer-trace-file-names printer)
        (texconfig-boolean state "trace_file_names" (pr:printer-trace-file-names printer))
        trace-extra-newline
        (texconfig-boolean state "trace_extra_newline" trace-extra-newline)
        (pr:printer-file-line-error printer)
        (texconfig-boolean state "file_line_error" (pr:printer-file-line-error printer))
        (pr:printer-halt-on-error printer)
        (texconfig-boolean state "halt_on_error" (pr:printer-halt-on-error printer)))
  (let* ((current (ecase (job-interaction job)
                    (:batchmode 0) (:nonstopmode 1)
                    (:scrollmode 2) (:errorstopmode 3)
                    ((nil) 4)))
         (value (texconfig-number state "interaction" current)))
    (when (or (< value 0) (> value 4))
      (setf value 4))
    (setf (job-interaction job)
          (ecase value
            (0 :batchmode) (1 :nonstopmode)
            (2 :scrollmode) (3 :errorstopmode)
            (4 nil))
          interaction
          (if (= value 4) +error-stop-mode+ value)))
  (multiple-value-bind (value present) (texconfig-string state "shell_escape")
    (when (and present (plusp (length value)))
      (let ((c (char value 0)))
        (cond ((or (char= c #\t) (char= c #\y) (char= c #\1))
               (setf (job-shell-enabled job) 1))
              ((char= c #\p)
               (setf (job-shell-enabled job) 1
                     (job-shell-restricted job) t))))))
  (when (and (/= (job-shell-enabled job) 0) (job-shell-restricted job))
    (multiple-value-bind (value present) (texconfig-string state "shell_escape_commands")
      (when present
        (setf (job-shell-escape-commands job)
              (parse-shell-escape-commands value)))))
  (let ((st (texconfig-number state "start_time" -1)))
    (when (< st 0)
      (setf st (texconfig-number state "SOURCE_DATE_EPOCH" -1)))
    (when (>= st 0)
      (setf (pdf-start-time pdf-state) st)))
  (setf (job-utc job)
        (texconfig-boolean state "use_utc_time" (job-utc job)))
  (fix-dumpname))

(defun finalize-startup-security (libraries)
  (cond ((job-output-directory job)
         (sb-posix:setenv "TEXMF_OUTPUT_DIRECTORY" (job-output-directory job) 1))
        (t
         (let ((dir (sb-ext:posix-getenv "TEXMF_OUTPUT_DIRECTORY")))
           (when (and dir (plusp (length dir)))
             (setf (job-output-directory job) dir
                   output-directory (uiop:ensure-directory-pathname
                                     (sb-ext:parse-native-namestring dir)))))))
  (let ((out-dir (job-output-directory job)))
    (when (and out-dir (plusp (length out-dir)))
      (dolist (inst (remove-duplicates
                     (remove nil (list kpse (and lua-kpse (lk::kpse-binding-instance lua-kpse))))))
        (setf (kp::%kpse-output-directory inst) out-dir)
        (kp::kpse-xputenv inst "TEXMF_OUTPUT_DIRECTORY" out-dir))))
  (when (and (/= (job-shell-enabled job) 0) (not (job-shell-restricted job)))
    (setf (job-lua-debug job) t))
  (setf (ll:libraries-shell-escape libraries) (shell-escape-setting)
        (ll:libraries-debug-library-p libraries) (and (job-lua-debug job) t)
        (ll:libraries-kpse-used-p libraries) (and kpse t)
        (pr:printer-shell-status printer)
        (cond ((= (job-shell-enabled job) 0) nil)
              ((job-shell-restricted job) :restricted)
              (t :enabled))))

(defun check-texconfig-init ()
  (when (and lua-state (lua:lua-state-open-p lua-state))
    (let ((state lua-state))
      (lua:with-lua-stack-guard (state 0)
        (lua:lua-get-global state "texconfig")
        (unwind-protect
             (when (eq (lua:lua-type state -1) :table)
               (lua:lua-get-field state -1 "init")
               (unwind-protect
                    (when (eq (lua:lua-type state -1) :function)
                      (lua:lua-push-value state -1)
                      (let ((status (lua:lua-raw-pcall state 0 0 0)))
                        (resume-pending-exit)
                        (unless (= status lua:+lua-ok+)
                          (let ((message (if (eq (lua:lua-type state -1) :string)
                                             (octets-string (c-string-octets (lua:lua-to-bytes state -1)))
                                             "(null)")))
                            (lua:lua-pop state 1)
                            (format *error-output* "This went wrong: ~A~%" message)
                            (finish-output *error-output*)
                            (tex-error)))))
                 (lua:lua-pop state 1)))
          (lua:lua-pop state 1))))))

(defun hide-tex-tables (state)
  "What texlua does to the globals of TeX: hide_lua_table of luainit.c, then init_tex_table of
ltexlib.c. A script cannot start TeX here, so the three functions of the new tex table say so."
  (dolist (name '("tex" "token" "node" "pdf"))
    (lua:lua-push-nil state)
    (lua:lua-set-global state name))
  (lua:lua-create-table state 0 3)
  (dolist (name '("initialize" "run" "finish"))
    (let ((message (format nil "tex.~A is not supported in a Lua script" name)))
      (lua:lua-push-function state (lambda (state)
                                     (declare (ignore state))
                                     (lua:lua-raise message))))
    (lua:lua-set-field state -2 name))
  (lua:lua-set-global state "tex"))

(defun run-startup-file (state libraries)
  "The --lua script, or with --luaonly the script that is the whole run."
  (let* ((given (job-lua-init job))
         (lua-only (job-lua-only job))
         (path (and given (startup-file-path given))))
    (cond
      ((null path)
       (if given
           (quit-startup "~:[Configuration~;Script~] file ~A not found~%" lua-only given)
           (quit-startup "No ~:[configuration~;script~] file given~%" lua-only)))
      (t
       (when lua-only
         (ll:finish-libraries state libraries)
         (hide-tex-tables state))
       (flet ((failure-text ()
                (if (eq (lua:lua-type state -1) :string)
                    (octets-string (c-string-octets (lua:lua-to-bytes state -1)))
                    "(null)")))
         (handler-case (lua:lua-load-file state path)
           (lua:lua-condition (condition)
             (quit-startup "~A~%" (lua:lua-condition-message condition))))
         (let ((status (lua:lua-raw-pcall state 0 0 0)))
           (resume-pending-exit)
           (unless (= status lua:+lua-ok+)
             (quit-startup "~A~%" (failure-text)))))
       (when lua-only
         (pr:exit-run printer 0))
       (apply-texconfig state)))))

(defun start-lua ()
  "Create the Lua state of this run with every library the loaded systems provide."
  (let ((state (lua:make-lua-state))
        (ready nil))
    (unwind-protect
         (let ((libraries (ll:open-libraries
                           state
                           :shell-escape (shell-escape-setting)
                           :safer (safer-setting)
                           :debug-library (and (job-lua-debug job) t)
                           :kpse-used nil
                           :command-filter
                           (lambda (command)
                             (multiple-value-bind (code safe)
                                 (shell-command-permission (octets-string command))
                               (values code (and safe (string-octets safe)))))
                           :startup-file (job-lua-init job)
                           :arguments (job-arguments job)
                           :script-index (job-script-index job))))
           (setf hy:*exception-table-hook* (exception-table-references))
           (setf lua-state state
                 lua-libraries libraries
                 lua-kpse (lk:install-kpse-library state libraries
                                                   :instance nil
                                                   :make-instance #'make-configured-kpse))
           (lua:with-lua-stack-guard (state 0)
             (lua:lua-load-string state *traceback-source* :chunk-name "=[texlib traceback]")
             (lua:lua-pcall state 0 1)
             (setf lua-traceback (lua:lua-ref state))
             (lua:lua-new-table state)
             (setf lua-local-functions (lua:lua-ref state))
             (lua:lua-new-table state)
             (setf lua-callbacks (lua:lua-ref state)
                   callbacks (make-hash-table :test #'equal)))
           (loop for (nil . installer) in *lua-library-installers*
                 do (funcall installer state libraries))
           (lua:lua-new-table state)
           (lua:lua-set-global state "texconfig")
           (setf ready t)
           (flet ((pad ()
                    (multiple-value-call #'lua:lua-pad-registry state (luatex-registry-state))))
             (cond ((or (job-lua-init job) (job-lua-only job))
                    (pad)
                    (run-startup-file state libraries)
                    (finalize-startup-security libraries)
                    (ll:finish-libraries state libraries))
                   (t
                    (init-kpse)
                    (fix-dumpname)
                    (finalize-startup-security libraries)
                    (ll:finish-libraries state libraries)
                    (pad)))))
      (unless ready
        (lua:close-lua-state state)
        (setf lua-state nil)))))

(defun stop-lua ()
  (when (and lua-state (lua:lua-state-open-p lua-state))
    (lua:close-lua-state lua-state))
  (setf lua-state nil))

;;; Callbacks (lcallbacklib.c). The functions live in a Lua table keyed by name; CALLBACKS
;;; remembers which names hold a function and which were switched off with a boolean.

(defun callback-defined (name)
  "callback_defined: :FUNCTION, :DISABLED or NIL."
  (and callbacks (values (gethash name callbacks))))

(defun callback-function-p (name)
  (eq (callback-defined name) :function))

(defun callback-complaint (expected state index)
  (format *error-output* "callback should return ~A, not: ~A~%" expected
          (string-downcase (symbol-name (lua:lua-type state index)))))

(defun callback-line (octets)
  "A line a callback returned: trailing spaces go, the first character stays."
  (let ((end (length octets)))
    (loop while (and (> end 1) (= (aref octets (1- end)) 32)) do (decf end))
    (subseq octets 0 end)))

(defun callback-results (spec)
  "The values a callback left on the stack, as the result letters of SPEC ask for them.
Returns T and the list, or NIL."
  (let ((state lua-state)
        (results '()))
    (loop for letter across spec
          for index from (- (length spec))
          do (let ((type (lua:lua-type state index)))
               (flet ((fail (expected)
                        (when expected (callback-complaint expected state index))
                        (return-from callback-results nil)))
                 (ecase letter
                   (#\b (push (cond ((eq type :nil) nil)
                                    ((eq type :boolean) (lua:lua-to-boolean state index))
                                    (t (fail "a boolean")))
                              results))
                   (#\d (push (if (eq type :number)
                                  (or (lua:lua-to-integer state index) 0)
                                  (fail "a number"))
                              results))
                   (#\f (push (if (eq type :number)
                                  (lua:lua-to-number state index)
                                  (fail "a number"))
                              results))
                   ((#\S #\L) (push (if (eq type :string)
                                        (lua:lua-to-bytes state index)
                                        (fail "a string"))
                                    results))
                   (#\R (push (cond ((eq type :nil) nil)
                                    ((and (eq type :boolean)
                                          (not (lua:lua-to-boolean state index)))
                                     nil)
                                    ((eq type :string) (lua:lua-to-bytes state index))
                                    (t (fail "a string, false or nil")))
                              results))
                   (#\l (push (cond ((eq type :nil) (fail nil))
                                    ((eq type :string)
                                     (callback-line (lua:lua-to-bytes state index)))
                                    (t (fail "a string")))
                              results))
                   (#\* (lua:lua-push-value state index)
                    (push (lua:lua-ref state) results))))))
    (values t (nreverse results))))

(defun call-pushed-callback (argument-count arguments spec)
  "do_run_callback: the function and ARGUMENT-COUNT values are on the stack; ARGUMENTS follow."
  (let ((state lua-state))
    (dolist (argument arguments)
      (push-lua-value state argument))
    (incf lua-active)
    (let ((status (lua:lua-raw-pcall state
                                   (+ argument-count (length arguments)) (length spec) 0)))
      (decf lua-active)
      (resume-pending-exit)
      (cond ((/= status lua:+lua-ok+)
             (cond ((not (pr:printer-log-open-p printer))
                    (format *error-output* "error in callback: ~A~%"
                            (if (eq (lua:lua-type state -1) :string)
                                (octets-string (lua:lua-to-bytes state -1))
                                "(null)"))
                    (tex-error))
                   (t (lua:lua-collect-garbage state)
                      (luatex-error (/= status lua:+lua-errrun+))))
             nil)
            (t (callback-results spec))))))

(defun run-callback (name arguments &optional (spec ""))
  "run_callback. Returns true and the list of results when the callback ran and answered as SPEC
wants; SPEC has a letter for each result, as in lcallbacklib.c."
  (when (callback-function-p name)
    (let* ((state lua-state)
           (top (lua:lua-get-top state)))
      (unwind-protect
           (progn
             (lua:lua-push-ref state lua-callbacks)
             (lua:lua-get-field state -1 name)
             (when (eq (lua:lua-type state -1) :function)
               (incf callback-count)
               (call-pushed-callback 0 arguments spec)))
        (when (lua:lua-state-open-p state)
          (lua:lua-set-top state top))))))

(defun run-saved-callback (reference name &optional (spec ""))
  "run_saved_callback: the function NAME of the table kept under REFERENCE, called with the table."
  (let* ((state lua-state)
         (top (lua:lua-get-top state)))
    (unwind-protect
         (progn
           (lua:lua-push-ref state reference)
           (when (eq (lua:lua-type state -1) :table)
             (lua:lua-get-field state -1 name)
             (when (eq (lua:lua-type state -1) :function)
               (incf saved-callback-count)
               (lua:lua-push-value state -2)
               (call-pushed-callback 1 '() spec))))
      (when (lua:lua-state-open-p state)
        (lua:lua-set-top state top)))))

(defun callback-key-name (keyword)
  (substitute #\_ #\- (string-downcase (symbol-name keyword))))

(defmethod pr:callback-defined-p ((host environment) name)
  (let ((state (callback-defined (callback-key-name name))))
    (or (eq state :function)
        (and state (member name '(:start-run :stop-run)) t))))

(defmethod pr:run-callback ((host environment) name &rest arguments)
  (let ((lua-name (callback-key-name name)))
    (case name
      (:process-output-buffer
       (multiple-value-bind (ok results)
           (run-callback lua-name
                         (list (let ((text (first arguments)))
                                 (if (stringp text) (string-octets text) text)))
                         "L")
         (and ok (first results))))
      ((:start-file :stop-file)
       (run-callback lua-name
                     (cons (1+ (position (first arguments) '(:tex :map :image :subset :font)))
                           (and (rest arguments)
                                (list (string-octets (second arguments))))))
       nil)
      (t (run-callback lua-name '()) nil))))

;;; Files read through the open_read_file callback.

(defstruct (lua-reader (:constructor make-lua-reader (reference)))
  reference)

(defun hide-unread-line ()
  "While the first line of a file level is being fetched LuaTeX has no limit for it yet; an
error context then shows nothing after the line number."
  (let ((level (tk:current-level in)))
    (when (and (level-file-p level) (<= (tk:level-line level) 1))
      (setf (tk:level-limit level) (1- (tk:level-start level))))))

(defmethod tk:source-read-line ((source lua-reader))
  (hide-unread-line)
  (multiple-value-bind (ok results) (run-saved-callback (lua-reader-reference source) "reader" "l")
    (and ok
         (let ((line (first results)))
           (values line (length line))))))

(defmethod tk:source-close ((source lua-reader))
  (let ((reference (lua-reader-reference source)))
    (when reference
      (setf (lua-reader-reference source) nil)
      (run-saved-callback reference "close")
      (lua:lua-unref lua-state reference))))

(defun lay-line-in-buffer (octets length)
  "Put a line just read where input_ln leaves it: at the start of the current level, which still
has the limit of its previous line, so an error context printed now shows the mixture LuaTeX shows."
  (let* ((level (tk:current-level in))
         (start (tk:level-start level))
         (buffer (tk:input-buffer in)))
    (when (< (length buffer) (+ start length 2))
      (setf buffer (replace (make-array (* 2 (+ start length 2))
                                        :element-type 'octet :initial-element 0)
                            buffer)
            (tk:input-buffer in) buffer))
    (replace buffer octets :start1 start :end2 length)
    (setf (aref buffer (+ start length)) 32)))

(defun process-input-line (octets length)
  "The process_input_buffer callback on a line read from a file. Returns the line and its length."
  (if (callback-function-p "process_input_buffer")
      (let ((end length))
        (hide-unread-line)
        (lay-line-in-buffer octets length)
        (loop while (and (> end 0) (= (aref octets (1- end)) 32)) do (decf end))
        (multiple-value-bind (ok results)
            (run-callback "process_input_buffer" (list (subseq octets 0 end)) "l")
          (if ok
              (values (first results) (length (first results)))
              (values octets end))))
      (values octets length)))

(defun kpse-unavailable (callback-name)
  (quit-startup "missing kpse replacement callback '~A', quitting~%" callback-name))

(defun active-kpse ()
  (or kpse (and lua-kpse (lk::kpse-binding-instance lua-kpse))))

(defun kpse-find-raw (name format must-exist)
  (let ((instance (active-kpse)))
    (and instance
         (let ((found (kp:kpse-find-file instance name format must-exist)))
           (and found (plusp (length found)) found)))))

(defun kpse-find (name format must-exist)
  (unless (job-kpse-init job)
    (kpse-unavailable "find_read_file"))
  (and kpse
       (let ((found (kp:kpse-find-file kpse name format must-exist)))
         (and found (plusp (length found)) found))))

(defun standard-read-file (name)
  "What kpathsea answers for the TeX input NAME: the current directory first, then the tree."
  (or (find-input-file name)
      (kpse-find name :tex t)))

(defun find-in-output-directory (name)
  (let ((out-dir (job-output-directory job)))
    (when (and out-dir (plusp (length out-dir))
               (not (uiop:string-prefix-p "/" name)))
      (standard-read-file (concatenate 'string out-dir "/" name)))))

(defun find-read-file (name n)
  "luatex_find_read_file: the path of the file NAME for \\input (N = 0) or \\openin stream N."
  (cond ((callback-function-p "find_read_file")
         (multiple-value-bind (ok results)
             (run-callback "find_read_file" (list n (string-octets name)) "R")
           (and ok (first results) (octets-string (c-string-octets (first results))))))
        ((not (job-kpse-init job))
         (kpse-unavailable "find_read_file"))
        (t (or (find-in-output-directory name)
               (standard-read-file name)))))

(defun quote-shell-arguments (command)
  "The command line shell_cmd_is_allowed runs for COMMAND in restricted mode, with every argument
in single quotes, and the name of its program. NIL and the name for a quotation error."
  (let* ((start (or (position-if-not #'whitespace-char-p command) (length command)))
         (end (or (position-if #'whitespace-char-p command :start start) (length command)))
         (name (subseq command start end))
         (pre t)
         (position end))
    (values
     (with-output-to-string (safe)
       (write-string name safe)
       (loop while (< position (length command))
             do (let ((char (char command position)))
                  (cond ((char= char #\')
                         (return-from quote-shell-arguments (values nil name)))
                        ((char= char #\")
                         (unless pre (write-char #\' safe))
                         (setf pre nil)
                         (write-char #\' safe)
                         (let ((close (position #\" command :start (1+ position))))
                           (when (or (null close)
                                     (find #\' command :start position :end close)
                                     (and (< (1+ close) (length command))
                                          (not (whitespace-char-p (char command (1+ close))))))
                             (return-from quote-shell-arguments (values nil name)))
                           (write-string command safe :start (1+ position) :end close)
                           (setf position close)))
                        ((and pre (not (whitespace-char-p char)))
                         (setf pre nil)
                         (write-char #\' safe)
                         (write-char char safe))
                        ((and (not pre) (whitespace-char-p char))
                         (setf pre t)
                         (write-char #\' safe)
                         (write-char char safe))
                        (t (write-char char safe))))
                (incf position))
       (unless pre (write-char #\' safe)))
     name)))

(defun whitespace-char-p (char)
  (or (char= char #\Space) (<= 9 (char-code char) 13)))

(defun shell-command-permission (command)
  "shell_cmd_is_allowed: 0 if the program of COMMAND is not among shell_escape_commands, -1 for a
quotation error, else 2 with the command line to run; and the name of the program."
  (multiple-value-bind (safe name) (quote-shell-arguments command)
    (let ((allowed (job-shell-escape-commands job)))
      (cond ((or (string= name "") (not (member name allowed :test #'string=)))
             (values 0 nil name))
            ((null safe) (values -1 nil name))
            (t (values 2 safe name))))))

(defun allowed-shell-command (command)
  "runpopen's choice: the command line to hand to the shell, or NIL after its message on the
standard error stream."
  (if (eq (shell-escape-setting) :unrestricted)
      command
      (multiple-value-bind (code safe name) (shell-command-permission command)
        (case code
          (2 safe)
          (0 (format sb-sys:*stderr* "~%runpopen command not allowed: ~A~%" name)
           (finish-output sb-sys:*stderr*)
           nil)
          (t (format sb-sys:*stderr* "~%runpopen quotation error in command line: ~A~%" command)
           (finish-output sb-sys:*stderr*)
           nil)))))

(defun read-pipe (command)
  "What a pipe opened to read from COMMAND delivers, as octets; NIL if it may not run."
  (let ((line (allowed-shell-command command)))
    (when line
      (finish-output sb-sys:*stdout*)
      (let ((process (sb-ext:run-program "/bin/sh" (list "-c" line)
                                         :input nil :output :stream :error t :wait nil
                                         :external-format :latin-1
                                         :directory (and work-directory
                                                         (sb-ext:native-namestring work-directory)))))
        (unwind-protect
             (let ((text (with-output-to-string (out)
                           (loop for char = (read-char (sb-ext:process-output process) nil)
                                 while char do (write-char char out)))))
               (map 'octets #'char-code text))
          (sb-ext:process-wait process)
          (sb-ext:process-close process))))))

(defun open-read-pipe (name)
  "open_in_or_pipe for a name that begins with a bar."
  (record-input (subseq name 1))
  (let ((octets (read-pipe (subseq name 1))))
    (and octets (values (tk:make-octets-source octets) name))))

(defun open-read-source (name n)
  "lua_a_open_in: a line source for the file NAME and the name it was found under, or NIL."
  (let ((found (if (and (plusp (length name)) (char= (char name 0) #\|))
                   name
                   (find-read-file name n))))
    (cond ((null found) nil)
          ((callback-function-p "open_read_file")
           (multiple-value-bind (ok results)
               (run-callback "open_read_file" (list (string-octets found)) "*")
             (let ((reference (and ok (first results))))
               (cond ((null reference) nil)
                     ((progn (lua:lua-push-ref lua-state reference)
                             (prog1 (eq (lua:lua-type lua-state -1) :nil)
                               (lua:lua-pop lua-state 1)))
                      (lua:lua-unref lua-state reference)
                      nil)
                     (t (values (make-lua-reader reference) found))))))
          ((and (eq found name) (char= (char found 0) #\|)
                (not (eq (shell-escape-setting) :disabled)))
           (open-read-pipe found))
          (t (let* ((path (and (active-kpse)
                               (or (find-input-file found)
                                   (kpse-find-raw found :tex (= n 0)))))
                    (stream (and path
                                 (open (native-path path) :element-type 'octet
                                                          :if-does-not-exist nil))))
               (when stream
                 (record-input path)
                 (values (tk:make-stream-source stream :close t) path)))))))
