(in-package #:lisptex.luakpse)

(defparameter *kpse-source* (source "lisptex-luakpse" "src/luakpse/kpse.lua"))

(defstruct (kpse-binding (:constructor %make-kpse-binding))
  "The `kpse' library of one Lua state. INSTANCE is kpathsea's default instance, NIL until the
program name is set."
  (instance nil :type (or null lisptex.kpse:kpse-instance))
  (make-instance (error "make-instance") :type function)
  (libraries (error "libraries") :type libraries)
  (record-input nil :type (or null function))
  (record-output nil :type (or null function)))

(defun default-instance (binding)
  (or (kpse-binding-instance binding)
      (error "kpse used before set_program_name")))

(defun instance-of (binding object)
  "OBJECT is the first argument of a primitive: a kpse.new instance, or NIL for the default one."
  (if (typep object 'lisptex.kpse:kpse-instance)
      object
      (default-instance binding)))

(defun permission (libraries command)
  "lua_check_permissions, with the engine's shell escape settings."
  (ecase (libraries-shell-escape libraries)
    (:disabled (values :false "all command execution is disabled"))
    (:unrestricted (values t command))
    (:restricted
     (multiple-value-bind (code safe) (funcall (libraries-command-filter libraries) command)
       (case code
         (0 (values :false "specific command execution disabled"))
         (1 (values t command))
         (2 (values t safe))
         (t (values :false "bad command line quoting")))))))

(defun kpse-primitives (binding)
  (macrolet ((on (lambda-list &body body)
               `(primitive (lambda (object ,@lambda-list)
                             (let ((kpse (instance-of binding object)))
                               ,@body)))))
    (list
     (cons "ready" (primitive (lambda () (boolean-value (kpse-binding-instance binding)))))
     (cons "set_program_name"
           (primitive
            (lambda (executable program)
              (let ((instance (kpse-binding-instance binding)))
                (if instance
                    (lisptex.kpse:kpse-reset-program-name instance (text program))
                    (setf (kpse-binding-instance binding)
                          (funcall (kpse-binding-make-instance binding)
                                   (text executable) (text program)))))
              (values))))
     (cons "new"
           (lambda (state)
             (let ((executable (text (lua-to-bytes state 1)))
                   (program (text (lua-to-bytes state 2))))
               (lua-push-userdata state
                                  (funcall (kpse-binding-make-instance binding) executable program)
                                  "luatex.kpathsea")
               1)))
     (cons "find_file"
           (on (name format must)
             (values (lisptex.kpse:kpse-find-file kpse (text name) (text format) must))))
     (cons "lookup"
           (on (name format dpi path all must &rest subdirectories)
             (values-list
              (or (lisptex.kpse:kpse-lookup-list
                   kpse (text name)
                   :format (and format (text format))
                   :dpi dpi
                   :path (and path (text path))
                   :all (eq all t)
                   :must-exist (eq must t)
                   :subdir (mapcar #'text subdirectories))
                  (list nil)))))
     (cons "init_prog"
           (on (prefix dpi mode fallback)
             (lisptex.kpse:kpse-init-prog kpse (text prefix) dpi (text mode)
                                          (and fallback (text fallback)))
             (values)))
     (cons "show_path"
           (on (format) (values (lisptex.kpse:kpse-show-path kpse (text format)))))
     (cons "readable_file"
           (on (name) (values (lisptex.kpse:kpse-readable-file kpse (text name)))))
     (cons "expand_path"
           (on (path) (values (lisptex.kpse:kpse-expand-path kpse (text path)))))
     (cons "expand_braces"
           (on (path) (values (lisptex.kpse:kpse-expand-braces kpse (text path)))))
     (cons "expand_var"
           (on (string) (values (lisptex.kpse:kpse-expand-var kpse (text string)))))
     (cons "var_value"
           (on (name) (values (lisptex.kpse:kpse-var-value kpse (text name)))))
     (cons "in_name_ok"
           (on (name) (boolean-value (lisptex.kpse:kpse-in-name-ok kpse (text name)))))
     (cons "in_name_ok_silent_extended"
           (on (name)
             (boolean-value (lisptex.kpse:kpse-in-name-ok-silent-extended kpse (text name)))))
     (cons "out_name_ok"
           (on (name) (boolean-value (lisptex.kpse:kpse-out-name-ok kpse (text name)))))
     (cons "out_name_ok_silent_extended"
           (on (name)
             (boolean-value (lisptex.kpse:kpse-out-name-ok-silent-extended kpse (text name)))))
     (cons "version" (primitive (lambda () lisptex.kpse:+kpathsea-version+)))
     (cons "default_texmfcnf" (primitive (lambda () (lisptex.kpse:default-texmfcnf))))
     (cons "record_input_file"
           (primitive (lambda (name)
                        (when (kpse-binding-record-input binding)
                          (funcall (kpse-binding-record-input binding) name))
                        (values))))
     (cons "record_output_file"
           (primitive (lambda (name)
                        (when (kpse-binding-record-output binding)
                          (funcall (kpse-binding-record-output binding) name))
                        (values))))
     (cons "check_permission"
           (primitive (lambda (command)
                        (permission (kpse-binding-libraries binding) command)))))))

(defun module-finder (binding)
  "The lookup behind luainit.c's searchers, for LIBRARIES-MODULE-FINDER."
  (lambda (name kind)
    (let ((instance (kpse-binding-instance binding)))
      (if instance
          (let ((file (lisptex.kpse:kpse-find-file instance (text name) kind 0)))
            (when (and file (kpse-binding-record-input binding))
              (funcall (kpse-binding-record-input binding)
                       (lua-octets file)))
            file)
          :inactive))))

(defun install-kpse-library (state libraries &key instance
                                              (make-instance #'lisptex.kpse:make-kpse)
                                              record-input record-output)
  "Define the global `kpse' and point `require' at it. Call between OPEN-LIBRARIES and
FINISH-LIBRARIES. INSTANCE is the already initialized default instance, as in a TeX run; without
it Lua has to call kpse.set_program_name, as in texlua. MAKE-INSTANCE takes the executable and
program names. RECORD-INPUT and RECORD-OUTPUT take a file name's octets."
  (let ((binding (%make-kpse-binding :instance instance
                                     :make-instance make-instance
                                     :libraries libraries
                                     :record-input record-input
                                     :record-output record-output)))
    (run-library-chunk state *kpse-source* "=[luakpse kpse]" "luatex.kpathsea"
                       (kpse-primitives binding))
    (setf (libraries-module-finder libraries) (module-finder binding))
    binding))
