(in-package :lisptex.main)

(deftype interaction-mode ()
  '(member nil :batchmode :nonstopmode :scrollmode :errorstopmode))

(defstruct options
  (action :run :type (member :run :help :version))
  (ini nil :type boolean)
  (interaction nil :type interaction-mode)
  (jobname nil :type (or null string))
  (format nil :type (or null string))
  (output-directory nil :type (or null string))
  (output-format nil :type (or null string))
  (halt-on-error nil :type boolean)
  (file-line-error nil :type boolean)
  (first-line "" :type string)
  (lua-init nil :type (or null string))
  (lua-only nil :type boolean)
  (safer nil :type boolean)
  (shell-escape nil :type (member nil :disabled :unrestricted :restricted))
  (arguments '() :type list)
  (script-index 0 :type fixnum)
  (warnings '() :type list))

(defparameter *option-table*
  '(("ini" :flag :ini)
    ("halt-on-error" :flag :halt-on-error)
    ("file-line-error" :flag :file-line-error)
    ("file-line-error-style" :flag :file-line-error)
    ("no-file-line-error" :flag :no-file-line-error)
    ("no-file-line-error-style" :flag :no-file-line-error)
    ("interaction" :value :interaction)
    ("jobname" :value :jobname)
    ("fmt" :value :format)
    ("output-directory" :value :output-directory)
    ("output-format" :value :output-format)
    ("lua" :value :lua)
    ("luaonly" :flag :lua-only)
    ("safer" :flag :safer)
    ("shell-escape" :flag :shell-escape)
    ("no-shell-escape" :flag :no-shell-escape)
    ("shell-restricted" :flag :shell-restricted)
    ("help" :action :help)
    ("version" :action :version)))

(defun find-option (name)
  (or (assoc name *option-table* :test #'string=)
      (let ((matches (remove-if-not (lambda (entry) (uiop:string-prefix-p name (first entry)))
                                    *option-table*)))
        (when (and (plusp (length name)) (= 1 (length matches)))
          (first matches)))))

(defun option-argument-p (argument)
  (and (> (length argument) 1) (char= #\- (char argument 0))))

(defun split-option (argument)
  (let* ((name-start (if (uiop:string-prefix-p "--" argument) 2 1))
         (equals (position #\= argument :start name-start)))
    (values (subseq argument name-start equals)
            (and equals (subseq argument (1+ equals))))))

(defun parse-interaction (value)
  (find value '(:batchmode :nonstopmode :scrollmode :errorstopmode) :test #'string-equal))

(defun apply-value (options key value)
  (ecase key
    (:interaction
     (let ((mode (parse-interaction value)))
       (if mode
           (setf (options-interaction options) mode)
           (warn-option options "warning: Ignoring unknown argument `~A' to --interaction." value))))
    (:jobname (setf (options-jobname options) value))
    (:format (setf (options-format options) value))
    (:output-directory (setf (options-output-directory options) value))
    (:output-format (setf (options-output-format options) value))
    (:lua (setf (options-lua-init options) value))))

(defun apply-flag (options key)
  (ecase key
    (:ini (setf (options-ini options) t))
    (:halt-on-error (setf (options-halt-on-error options) t))
    (:file-line-error (setf (options-file-line-error options) t))
    ;; LuaTeX stores -1 for the negative option and tests the flag for non-zero.
    (:no-file-line-error (setf (options-file-line-error options) t))
    (:lua-only (setf (options-lua-only options) t))
    (:safer (setf (options-safer options) t))
    (:shell-escape (setf (options-shell-escape options) :unrestricted))
    (:no-shell-escape (setf (options-shell-escape options) :disabled))
    (:shell-restricted (setf (options-shell-escape options) :restricted))))

(defun lua-file-name-p (name)
  (let ((length (length name)))
    (and (> length 4)
         (member (subseq name (- length 4)) '(".lua" ".luc" ".LUA" ".LUC") :test #'string=)
         t)))

(defun warn-option (options control &rest arguments)
  (push (apply #'format nil control arguments) (options-warnings options)))

(defun parse-arguments (arguments &key (program "lisptex"))
  "Parse luatex-style ARGUMENTS. Options may follow the file name, as in getopt_long_only; a Lua
script named with --luaonly, or as the first operand, ends the options and keeps the rest for
its `arg' table."
  (let ((options (make-options :arguments (cons program arguments)))
        (operands '())
        (index 0))
    (flet ((take ()
             (incf index)
             (pop arguments)))
      (loop while arguments
            for argument = (take)
            do (cond
                 ((string= argument "--")
                  (setf operands (revappend arguments operands)
                        arguments '()))
                 ((not (option-argument-p argument))
                  (cond ((and (null operands)
                              (or (options-lua-only options)
                                  (and (null (options-lua-init options))
                                       (lua-file-name-p argument))))
                         (setf (options-lua-only options) t
                               (options-lua-init options) argument
                               (options-script-index options) index
                               arguments '()))
                        (t (push argument operands))))
                 (t
                  (multiple-value-bind (name inline-value) (split-option argument)
                    (destructuring-bind (&optional full-name kind key) (find-option name)
                      (ecase kind
                        ((nil) (warn-option options "unrecognized option '~A'" argument))
                        (:flag (apply-flag options key))
                        (:action (setf (options-action options) key))
                        (:value
                         (cond (inline-value (apply-value options key inline-value))
                               (arguments (apply-value options key (take)))
                               (t (warn-option options "option '--~A' requires an argument"
                                               full-name)))
                         (when (eq key :lua)
                           (setf (options-script-index options) index))))))))))
    (when (and (options-lua-only options) (null (options-lua-init options)))
      (setf (options-script-index options) (1+ index)))
    (setf (options-first-line options) (format nil "~{~A~^ ~}" (nreverse operands))
          (options-warnings options) (nreverse (options-warnings options)))
    options))

(defun effective-jobname (options)
  (or (options-jobname options)
      (let* ((line (options-first-line options))
             (file (subseq line 0 (position #\Space line))))
        (if (or (string= file "") (find (char file 0) "\\&"))
            "texput"
            (let* ((slash (position #\/ file :from-end t))
                   (name (subseq file (if slash (1+ slash) 0)))
                   (dot (position #\. name :from-end t)))
              (if (and dot (plusp dot)) (subseq name 0 dot) name))))))
