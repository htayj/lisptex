(in-package :lisptex.harness)

(defstruct engine
  (name "" :type string)
  (command '() :type list)
  (default-p nil :type boolean)
  (dialect :luatex :type (member :luatex :lisptex)))

(defstruct document-format
  "How TeX Live runs a format: as PROGRAM, which is the binary ENGINE and loads the format FILE.
With a PRELUDE there is no format file: INITEX reads those commands before the document."
  (name "" :type string)
  (program "" :type string)
  (engine "luatex" :type string)
  (file "" :type string)
  (prelude "" :type string))

(defparameter *document-formats*
  (list*
   (make-document-format :name "ini-plain" :program "luatex" :prelude "\\input plain ")
   (loop for (name program engine file) in '(("luatex" "luatex" "luatex" "luatex")
                                            ("luahbtex" "luahbtex" "luahbtex" "luahbtex")
                                            ("lualatex" "lualatex" "luahbtex" "lualatex")
                                            ("dvilualatex" "dvilualatex" "luatex" "dvilualatex")
                                            ("luahblatex" "lualatex" "luahbtex" "lualatex")
                                            ("lualatex-dev" "lualatex-dev" "luahbtex" "lualatex-dev"))
        collect (make-document-format :name name :program program :engine engine :file file)))
  "TeX Live has no luahblatex: its lualatex already is LuaHBTeX.")

(defun find-document-format (name)
  (find name *document-formats* :key #'document-format-name :test #'string=))

(defparameter *format-packages*
  '(("lualatex" . "latex-bin") ("dvilualatex" . "latex-bin") ("lualatex-dev" . "latex-bin-dev")
    ("luahbtex" . "luahbtex") ("luatex" . "luatex"))
  "The TeX Live package that owns a format file.")

(defun format-dump-environment (file)
  "What INITEX needs in its environment to dump the format FILE as the reference's format was
dumped: from the same files, as LISPTEX_FORMAT_TREES lists PACKAGE=TREE entries separated by
colons, and at the same time, LISPTEX_FORMAT_EPOCH."
  (let* ((package (cdr (assoc file *format-packages* :test #'string=)))
         (prefix (and package (concatenate 'string package "=")))
         (entry (and prefix
                     (find-if (lambda (entry) (uiop:string-prefix-p prefix entry))
                              (uiop:split-string (or (uiop:getenvp "LISPTEX_FORMAT_TREES") "")
                                                 :separator ":")))))
    (append (and entry (list (concatenate 'string "TEXMFDIST=" (subseq entry (length prefix)))))
            (let ((epoch (uiop:getenvp "LISPTEX_FORMAT_EPOCH")))
              (and epoch (list (concatenate 'string "SOURCE_DATE_EPOCH=" epoch)))))))

(define-condition engine-not-found (error)
  ((engine :initarg :engine :reader missing-engine))
  (:report (lambda (condition stream)
             (let ((engine (missing-engine condition)))
               (format stream "engine ~A: no executable ~S (command ~{~A~^ ~})"
                       (engine-name engine) (first (engine-command engine))
                       (engine-command engine))))))

(define-condition tool-not-found (error)
  ((tool :initarg :tool :reader missing-tool))
  (:report (lambda (condition stream)
             (format stream "tool ~A: no executable in PATH" (missing-tool condition)))))

(defparameter *allowed-tools* '("biber" "bibtex" "bibtex8" "makeindex" "makeglossaries"))

(defstruct tool-spec
  (name "" :type string)
  (arguments '() :type list)
  (target nil :type (or null string)))

(defun parse-tool-spec (spec)
  (etypecase spec
    (tool-spec spec)
    ((or string symbol)
     (let ((name (string-downcase (string spec))))
       (unless (member name *allowed-tools* :test #'string=)
         (error "unknown tool ~A (allowed: ~{~A~^, ~})" spec *allowed-tools*))
       (make-tool-spec :name name)))
    (cons
     (let ((name (string-downcase (string (first spec))))
           (rest (rest spec)))
       (unless (member name *allowed-tools* :test #'string=)
         (error "unknown tool ~A (allowed: ~{~A~^, ~})" (first spec) *allowed-tools*))
       (if (and rest (keywordp (first rest)))
           (destructuring-bind (&key target args) rest
             (make-tool-spec :name name :target target :arguments args))
           (make-tool-spec :name name :arguments rest))))))

(defun parse-tools (tools)
  (mapcar #'parse-tool-spec tools))

(defun tool-spec-label (spec)
  (let ((name (tool-spec-name spec))
        (target (tool-spec-target spec)))
    (if target
        (format nil "~A (~A)" name target)
        name)))

(defstruct tool-run
  (pass 1 :type fixnum)
  (name "" :type string)
  (status :exited :type (member :exited :signaled :timeout))
  (code 0 :type (or null integer))
  (output "" :type string))

(defparameter *harness-directory* (asdf:system-source-directory "lisptex-harness"))

(defun parse-native (name)
  (uiop:parse-native-namestring name))

(defun split-command (command)
  (remove "" (uiop:split-string command :separator " ") :test #'string=))

(defun reference-engine (&optional command)
  (let ((command (or command (uiop:getenvp "LISPTEX_REFERENCE"))))
    (make-engine :name "reference" :default-p (null command)
                 :command (split-command (or command "luatex")))))

(defun command-dialect (command)
  (let ((program (or (first command) "")))
    (if (uiop:string-prefix-p "lisptex" (subseq program (1+ (or (position #\/ program :from-end t) -1))))
        :lisptex
        :luatex)))

(defun subject-engine (&optional command)
  (let ((command (split-command
                  (or command
                      (uiop:getenvp "LISPTEX")
                      (uiop:native-namestring
                       (merge-pathnames "build/lisptex"
                                        (uiop:pathname-parent-directory-pathname
                                         *harness-directory*)))))))
    (make-engine :name "lisptex" :command command :dialect (command-dialect command))))

(defun format-engine (engine format)
  "ENGINE with the command that runs FORMAT: :INI, NIL for its default format, the name of a format
file or a DOCUMENT-FORMAT."
  (flet ((with (&rest arguments)
           (let ((copy (copy-engine engine)))
             (setf (engine-command copy) (append (engine-command engine) arguments))
             copy))
         (option (name value) (format nil "--~A=~A" name value)))
    (etypecase format
      (null engine)
      ((eql :ini) (with "--ini"))
      (string (with (option "fmt" format)))
      (document-format
       (let ((program (option "progname" (document-format-program format)))
             (file (option "fmt" (document-format-file format))))
         (cond ((string/= "" (document-format-prelude format)) (with "--ini"))
               ((engine-default-p engine)
                (let ((copy (copy-engine engine)))
                  (setf (engine-command copy) (list (document-format-program format)))
                  copy))
               ((eq :lisptex (engine-dialect engine))
                (with (option "engine" (document-format-engine format)) program file))
               (t (with program file))))))))

(defun search-path-for (program &optional path-string)
  (loop for directory in (uiop:split-string (or path-string (uiop:getenv "PATH") "") :separator ":")
        for path = (concatenate 'string directory "/" program)
        when (and (string/= directory "")
                  (uiop:file-exists-p (uiop:parse-native-namestring path)))
          return path))

(defun environment-path (environment)
  (let ((entry (find-if (lambda (item) (uiop:string-prefix-p "PATH=" item)) environment)))
    (and entry (subseq entry 5))))

(defun executable-path (engine)
  "Absolute path of ENGINE's program. Symbolic links are kept: TeX engines dispatch on their name."
  (let ((program (first (engine-command engine))))
    (or (cond ((null program) nil)
              ((find #\/ program)
               (let ((path (merge-pathnames (uiop:parse-native-namestring program) (uiop:getcwd))))
                 (and (uiop:file-exists-p path) (uiop:native-namestring path))))
              (t (search-path-for program)))
        (error 'engine-not-found :engine engine))))

(defun tool-executable-path (tool-name &optional environment)
  (or (search-path-for tool-name (environment-path environment))
      (error 'tool-not-found :tool tool-name)))

(defstruct run
  (by nil :type (or null engine))
  (status :exited :type (member :exited :signaled :timeout))
  (code 0 :type (or null integer))
  (terminal "" :type string)
  (files '() :type list)
  (tool-runs '() :type list)
  (jobname "main" :type string)
  (output-directory nil :type (or null string))
  (directory "" :type string)
  (location "" :type string)
  (passes 1 :type fixnum)
  (seconds 0.0 :type single-float))

(defun run-log-name (run)
  (let ((base (concatenate 'string (run-jobname run) ".log"))
        (out (run-output-directory run)))
    (if (and out (plusp (length out)))
        (concatenate 'string (string-right-trim "/" out) "/" base)
        base)))

(defun run-file-path (run name)
  "Where the file NAME written in RUN is while the run directories exist."
  (native (run-location run) name))

(defparameter *pinned-environment*
  '("SOURCE_DATE_EPOCH=1000000000" "FORCE_SOURCE_DATE=1" "TZ=UTC" "LC_ALL=C"
    "PERL_HASH_SEED=0" "PERL_PERTURB_KEYS=NO"))

(defun run-environment (&optional extra)
  "The environment of an engine without the variables that the entries EXTRA set."
  (labels ((name (entry) (subseq entry 0 (position #\= entry)))
           (without (names entries)
             (remove-if (lambda (entry) (member (name entry) names :test #'string=)) entries)))
    (let ((given (mapcar #'name extra)))
      (append (without given *pinned-environment*)
              (without (list* "max_print_line" "error_line" "half_error_line" "TEXMFOUTPUT"
                              "TEXMF_OUTPUT_DIRECTORY"
                              (append given (mapcar #'name *pinned-environment*)))
                       (sb-ext:posix-environ))))))

(defun native (directory name)
  (uiop:parse-native-namestring (concatenate 'string directory "/" name)))

(defun read-octets (path &optional count)
  "Read PATH, or its first COUNT octets, as a string with one character per octet, so invalid UTF-8
compares exactly."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (or count (file-length stream)) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      (sb-ext:octets-to-string octets :external-format :latin-1))))

(defparameter *read-limit*
  (parse-integer (or (uiop:getenvp "LISPTEX_HARNESS_READ_LIMIT") "4194304"))
  "How many octets of the terminal output and of each file a RUN keeps. An engine that loops can
write more than fits into the heap.")

(defparameter *cut-marker* (format nil "~%<CUT: the harness kept only the start>~%")
  "Ends the text of an output that was longer than *READ-LIMIT*.")

(defun truncated-p (text)
  (uiop:string-suffix-p text *cut-marker*))

(defun cut-text (text)
  "TEXT as READ-OUTPUT returns the content of a file."
  (if (> (length text) *read-limit*)
      (concatenate 'string (subseq text 0 *read-limit*) *cut-marker*)
      text))

(defun octet-count (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (file-length stream)))

(defun read-output (path)
  "READ-OCTETS, but only up to *READ-LIMIT* octets, followed by *CUT-MARKER* if there are more."
  (let ((size (octet-count path)))
    (if (> size *read-limit*)
        (concatenate 'string (read-octets path *read-limit*) *cut-marker*)
        (read-octets path))))

(defun write-text (path text)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text stream)))

(defun source-text (source)
  (etypecase source
    (string source)
    (pathname (uiop:read-file-string source :external-format :latin-1))
    (list (format nil "~{~A~%~}" source))))

(defun write-input (path source)
  (if (pathnamep source)
      (uiop:copy-file source path)
      (write-text path (source-text source))))

(defparameter *file-size-limit-kib* 65536)

(defun format-prelude (format)
  (if (document-format-p format) (document-format-prelude format) ""))

(defun first-line (level format seed)
  "What the engine reads first: the name of the document, or commands that end by reading it. SEED
is for formats that have \\setrandomseed."
  (let ((prelude (format nil "~A~@[\\setrandomseed ~D ~]" (format-prelude format) seed))
        (load "\\directlua{dofile(\"nodedump.lua\")}"))
    (cond ((and (/= level 2) (string= prelude "")) "main.tex")
          ((/= level 2) (format nil "~A\\input main.tex " prelude))
          ((or (eq format :ini) (string/= (format-prelude format) ""))
           (format nil "\\catcode123=1 \\catcode125=2 ~A\\catcode123=12 \\catcode125=12 ~A\\input main.tex "
                   load prelude))
          (t (format nil "~A~A\\input main.tex " load prelude)))))

(defun extract-option-value (arguments names)
  (loop for rest on arguments
        for arg = (first rest)
        do (dolist (name names)
             (let ((eq-prefix (concatenate 'string name "=")))
               (cond ((uiop:string-prefix-p eq-prefix arg)
                      (return-from extract-option-value (subseq arg (length eq-prefix))))
                     ((and (string= arg name) (second rest))
                      (return-from extract-option-value (second rest))))))))

(defun resolve-jobname (jobname arguments)
  (or jobname
      (extract-option-value arguments '("--jobname" "-jobname"))
      "main"))

(defun resolve-output-directory (output-directory arguments)
  (let ((dir (or output-directory
                 (extract-option-value arguments '("--output-directory" "-output-directory")))))
    (and dir (plusp (length dir)) (string-right-trim "/" dir))))

(defun engine-arguments (level format interaction output seed arguments
                         &key jobname output-directory)
  (let ((has-jobname (extract-option-value arguments '("--jobname" "-jobname")))
        (has-outdir (extract-option-value arguments '("--output-directory" "-output-directory")))
        (eff-jobname (or jobname "main")))
    (append (list (format nil "--interaction=~(~A~)" interaction))
            (unless has-jobname (list (format nil "--jobname=~A" eff-jobname)))
            (when output (list (format nil "--output-format=~(~A~)" output)))
            (when (and output-directory (plusp (length output-directory)) (not has-outdir))
              (list (format nil "--output-directory=~A" output-directory)))
            arguments
            (list (first-line level format seed)))))

(defparameter *reference-memory-limit-kib* 8388608
  "Address space of the reference engine. lisptex reserves its heap and has no such limit.")

(defstruct job
  engine command process directory output input inputs deadline
  (environment '()) (timeout 30) (tool-timeout 60) (passes 1) (pass 1)
  (state '()) (start (get-internal-real-time))
  (jobname "main" :type string)
  (output-directory nil :type (or null string))
  (tools '() :type list)
  (tool-states '() :type list)
  (tool-runs '() :type list)
  (phase :engine :type (member :engine :tool))
  (pending-tools '() :type list)
  (current-tool nil)
  (tool-output nil)
  (tool-counter 0 :type fixnum))

(defun engine-inputs (level source inputs)
  (append (list (cons "main.tex" source))
          (when (= level 2)
            (list (cons "nodedump.lua" (merge-pathnames "nodedump.lua" *harness-directory*))))
          inputs))

(defun relative-parent-path (subpath)
  (let ((parts (remove-if (lambda (part) (or (string= part "") (string= part ".")))
                          (uiop:split-string (string-right-trim "/" subpath) :separator "/"))))
    (if parts
        (format nil "~{~A~^/~}" (make-list (length parts) :initial-element ".."))
        ".")))

(defun prepend-search-path (environment variable prefix)
  (let* ((eq-prefix (concatenate 'string variable "="))
         (existing (find-if (lambda (entry) (uiop:string-prefix-p eq-prefix entry)) environment))
         (rest (remove-if (lambda (entry) (uiop:string-prefix-p eq-prefix entry)) environment))
         (new-value (if existing
                        (concatenate 'string prefix ":" (subseq existing (length eq-prefix)))
                        (concatenate 'string prefix ":"))))
    (cons (concatenate 'string eq-prefix new-value) rest)))

(defun tool-invocation (spec directory jobname output-directory)
  (let ((name (tool-spec-name spec))
        (target (or (tool-spec-target spec) jobname))
        (extra (tool-spec-arguments spec))
        (out-dir (and output-directory (plusp (length output-directory))
                      (string-right-trim "/" output-directory))))
    (cond
      ((string= name "biber")
       (values name
               (append (when out-dir (list (format nil "--output-directory=~A" out-dir)))
                       extra
                       (list target))
               directory
               nil))
      ((or (string= name "bibtex") (string= name "bibtex8"))
       (if out-dir
           (let* ((rel-up (relative-parent-path out-dir))
                  (search-prefix (concatenate 'string ".:" rel-up)))
             (values name
                     (append extra (list target))
                     (concatenate 'string directory "/" out-dir)
                     (list (cons "BIBINPUTS" search-prefix)
                           (cons "BSTINPUTS" search-prefix))))
           (values name (append extra (list target)) directory nil)))
      ((string= name "makeindex")
       (values name
               (append extra (list (if out-dir
                                       (concatenate 'string out-dir "/" target)
                                       target)))
               directory
               nil))
      ((string= name "makeglossaries")
       (values name
               (append (when out-dir (list "-d" out-dir)) extra (list target))
               directory
               nil))
      (t (error "unknown tool ~A" name)))))

(defun start-process (job)
  (setf (job-phase job) :engine
        (job-deadline job)
        (+ (get-internal-real-time) (* (job-timeout job) internal-time-units-per-second))
        (job-process job)
        (sb-ext:run-program
         "sh"
         (list* "-c" (format nil "ulimit -c 0; ulimit -f ~D; ~@[ulimit -v ~D; ~]exec \"$@\""
                             *file-size-limit-kib*
                             (and (string= "reference" (engine-name (job-engine job)))
                                  *reference-memory-limit-kib*))
                "sh" (job-command job))
         :search t :wait nil :directory (native (job-directory job) "")
         :environment (append (job-environment job) (run-environment (job-environment job)))
         :input (job-input job)
         :output (job-output job) :if-output-exists :supersede
         :error :output))
  job)

(defun start-tool-process (job spec)
  (multiple-value-bind (program arguments workdir path-prefixes)
      (tool-invocation spec (job-directory job) (job-jobname job) (job-output-directory job))
    (let* ((env (append (job-environment job) (run-environment (job-environment job))))
           (executable (tool-executable-path program env))
           (counter (incf (job-tool-counter job)))
           (tool-out (uiop:parse-native-namestring
                      (format nil "~A.tool-~D" (job-directory job) counter))))
      (dolist (pair path-prefixes)
        (setf env (prepend-search-path env (car pair) (cdr pair))))
      (setf (job-phase job) :tool
            (job-current-tool job) spec
            (job-tool-output job) tool-out
            (job-deadline job)
            (+ (get-internal-real-time) (* (job-tool-timeout job) internal-time-units-per-second))
            (job-process job)
            (sb-ext:run-program
             "sh"
             (list* "-c" (format nil "ulimit -c 0; ulimit -f ~D; exec \"$@\""
                                 *file-size-limit-kib*)
                    "sh" executable arguments)
             :search t :wait nil :directory (native workdir "")
             :environment env
             :input nil
             :output tool-out :if-output-exists :supersede
             :error :output))))
  job)

(defparameter *input-date* 1000000000
  "The date of every input file, so that what a document builds from one is always newer.")

(defun start-job (engine source directory
                  &key (level 1) (format :ini) (interaction :nonstopmode) output
                    arguments inputs stdin environment seed (timeout 30) (tool-timeout 60)
                    passes jobname output-directory tools)
  (let* ((engine (format-engine engine format))
         (program (executable-path engine))
         (parsed-tools (parse-tools tools))
         (effective-passes (or passes (if parsed-tools 6 1)))
         (effective-jobname (resolve-jobname jobname arguments))
         (effective-out-dir (resolve-output-directory output-directory arguments))
         (inputs (engine-inputs level source inputs))
         (texts '())
         (input (uiop:parse-native-namestring (concatenate 'string directory ".stdin"))))
    (dolist (spec parsed-tools)
      (tool-executable-path (tool-spec-name spec) environment))
    (ensure-directories-exist (native directory ""))
    (when effective-out-dir
      (ensure-directories-exist (native directory (concatenate 'string effective-out-dir "/"))))
    (loop for (name . content) in inputs
          for path = (native directory name)
          do (write-input (ensure-directories-exist path) content)
             (sb-posix:utimes path *input-date* *input-date*))
    (write-text input (or stdin ""))
    (setf texts (loop for (name) in inputs
                      collect (cons name (read-octets (native directory name)))))
    (start-process
     (make-job
      :engine engine :directory directory :input input
      :output (uiop:parse-native-namestring (concatenate 'string directory ".terminal"))
      :command (append (list program)
                       (rest (engine-command engine))
                       (engine-arguments level format interaction output seed arguments
                                         :jobname effective-jobname
                                         :output-directory effective-out-dir))
      :environment environment :timeout timeout :tool-timeout tool-timeout
      :passes effective-passes :jobname effective-jobname :output-directory effective-out-dir
      :tools parsed-tools :inputs texts :state (input-state texts)))))

(defun directory-files (directory)
  "The files under DIRECTORY as a list of (NAME . PATH)."
  (let ((root (uiop:native-namestring (native directory ""))))
    (sort (loop for path in (directory (merge-pathnames
                                        (make-pathname :name :wild :type :wild
                                                       :directory '(:relative :wild-inferiors))
                                        (native directory ""))
                                       :resolve-symlinks nil)
                unless (uiop:directory-pathname-p path)
                  collect (cons (subseq (uiop:native-namestring path) (length root)) path))
          #'string< :key #'car)))

(defun collect-files (directory inputs)
  (loop for (name . path) in (directory-files directory)
        unless (let ((input (assoc name inputs :test #'string=)))
                 (and input
                      (= (length (cdr input)) (octet-count path))
                      (string= (cdr input) (read-octets path))))
          collect (cons name (read-output path))))

(defparameter *result-types* '("log" "pdf" "dvi" "nodes" "terminal" "synctex" "gz"
                               "blg" "ilg" "glg" "alg")
  "Files that no later pass reads.")

(defun auxiliary-state (directory)
  "The names and contents of the files in DIRECTORY that the next pass can read."
  (loop for (name . path) in (directory-files directory)
        unless (member (file-type name) *result-types* :test #'string-equal)
          collect (cons name (sb-md5:md5sum-file path))))

(defun parse-brace-arg (text start)
  (when (and start (< start (length text)) (char= (char text start) #\{))
    (let ((close (position #\} text :start (1+ start))))
      (when close
        (values (subseq text (1+ start) close) (1+ close))))))

(defun parse-newglossary-extensions (path)
  (let ((extensions '()))
    (when (uiop:file-exists-p path)
      (with-open-file (stream path :external-format :latin-1)
        (loop for line = (read-line stream nil)
              while line
              for pos = (search "\\@newglossary{" line)
              when pos
                do (multiple-value-bind (name p1) (parse-brace-arg line (+ pos 13))
                     (declare (ignore name))
                     (multiple-value-bind (log p2) (parse-brace-arg line p1)
                       (declare (ignore log))
                       (multiple-value-bind (in p3) (parse-brace-arg line p2)
                         (declare (ignore in))
                         (multiple-value-bind (out p4) (parse-brace-arg line p3)
                           (declare (ignore p4))
                           (when (and out (plusp (length out)))
                             (pushnew out extensions :test #'string=)))))))))
    (or (nreverse extensions) '("glo" "acn"))))

(defun tool-input-state (spec directory jobname output-directory)
  (let ((files (directory-files directory))
        (name (tool-spec-name spec))
        (target (or (tool-spec-target spec) jobname))
        (prefix (if (and output-directory (plusp (length output-directory)))
                    (concatenate 'string (string-right-trim "/" output-directory) "/")
                    "")))
    (flet ((exists (rel) (assoc rel files :test #'string=))
           (hash-matching (predicate)
             (loop for (rel . path) in files
                   when (funcall predicate rel)
                     collect (cons rel (sb-md5:md5sum-file path)))))
      (cond
        ((string= name "biber")
         (let ((bcf (concatenate 'string prefix target ".bcf")))
           (when (exists bcf)
             (hash-matching (lambda (rel)
                              (or (string= rel bcf)
                                  (string-equal "bib" (file-type rel))))))))
        ((or (string= name "bibtex") (string= name "bibtex8"))
         (let ((aux (concatenate 'string prefix target ".aux")))
           (when (exists aux)
             (hash-matching (lambda (rel)
                              (or (and (uiop:string-prefix-p prefix rel)
                                       (string-equal "aux" (file-type rel)))
                                  (string-equal "bib" (file-type rel))
                                  (string-equal "bst" (file-type rel))))))))
        ((string= name "makeindex")
         (let ((idx (concatenate 'string prefix target ".idx")))
           (when (exists idx)
             (hash-matching (lambda (rel)
                              (or (string= rel idx)
                                  (string-equal "ist" (file-type rel))))))))
        ((string= name "makeglossaries")
         (let ((aux (concatenate 'string prefix target ".aux"))
               (ist (concatenate 'string prefix target ".ist"))
               (xdy (concatenate 'string prefix target ".xdy")))
           (let ((aux-entry (exists aux)))
             (when (and aux-entry (or (exists ist) (exists xdy)))
               (let ((exts (parse-newglossary-extensions (cdr aux-entry))))
                 (hash-matching
                  (lambda (rel)
                    (or (string= rel aux)
                        (string= rel ist)
                        (string= rel xdy)
                        (some (lambda (ext)
                                (string= rel (concatenate 'string prefix target "." ext)))
                              exts)))))))))
        (t nil)))))

(defun triggered-tools (job)
  (let ((triggered '()))
    (dolist (spec (job-tools job))
      (let ((state (tool-input-state spec (job-directory job)
                                     (job-jobname job) (job-output-directory job)))
            (entry (assoc spec (job-tool-states job))))
        (when (and state (or (null entry) (not (equalp state (cdr entry)))))
          (if entry
              (setf (cdr entry) state)
              (push (cons spec state) (job-tool-states job)))
          (push spec triggered))))
    (nreverse triggered)))

(defun kill-process (process)
  (sb-ext:process-kill process sb-posix:sigkill :process-group)
  (sb-ext:process-wait process))

(defun ended-status (job)
  "How the current pass of JOB ended, or NIL while it runs. A pass that is out of time is killed."
  (let ((process (job-process job)))
    (cond ((not (sb-ext:process-alive-p process))
           (if (eq :signaled (sb-ext:process-status process)) :signaled :exited))
          ((> (get-internal-real-time) (job-deadline job))
           (kill-process process)
           :timeout))))

(defun finish-job-run (job status code)
  (let ((seconds (/ (float (- (get-internal-real-time) (job-start job)) 1.0)
                    internal-time-units-per-second)))
    (make-run :by (job-engine job)
              :status status
              :code code
              :terminal (read-output (job-output job))
              :files (collect-files (job-directory job) (job-inputs job))
              :tool-runs (nreverse (copy-list (job-tool-runs job)))
              :jobname (job-jobname job)
              :output-directory (job-output-directory job)
              :directory (job-directory job)
              :location (job-directory job)
              :passes (job-pass job)
              :seconds seconds)))

(defun step-job (job)
  "The RUN of JOB if it has ended, after starting another pass or tool if needed, or NIL."
  (let ((status (ended-status job)))
    (cond
      ((null status) nil)
      ((eq (job-phase job) :tool)
       (let ((code (sb-ext:process-exit-code (job-process job))))
         (push (make-tool-run :pass (job-pass job)
                              :name (tool-spec-label (job-current-tool job))
                              :status status
                              :code code
                              :output (read-output (job-tool-output job)))
               (job-tool-runs job))
         (cond
           ((not (eq status :exited))
            (finish-job-run job status code))
           (t
            (pop (job-pending-tools job))
            (cond
              ((job-pending-tools job)
               (start-tool-process job (first (job-pending-tools job)))
               nil)
              (t
               (setf (job-state job) (auxiliary-state (job-directory job)))
               (incf (job-pass job))
               (start-process job)
               nil))))))
      (t
       (let ((code (sb-ext:process-exit-code (job-process job))))
         (if (and (eq status :exited)
                  (< (job-pass job) (job-passes job))
                  (eql 0 code))
             (let ((state (auxiliary-state (job-directory job))))
               (if (equalp state (job-state job))
                   (finish-job-run job status code)
                   (let ((pending (triggered-tools job)))
                     (cond
                       (pending
                        (setf (job-pending-tools job) pending)
                        (start-tool-process job (first pending))
                        nil)
                       (t
                        (setf (job-state job) state)
                        (incf (job-pass job))
                        (start-process job)
                        nil)))))
             (finish-job-run job status code)))))))

(defun finish-jobs (jobs)
  "The runs of JOBS, in order."
  (let ((runs (make-list (length jobs) :initial-element nil)))
    (loop
      (loop for job in jobs
            for cell on runs
            unless (car cell) do (setf (car cell) (step-job job)))
      (when (every #'identity runs) (return runs))
      (sleep 0.002))))

(defun input-state (inputs)
  (sort (loop for (name . text) in inputs
              collect (cons name (sb-md5:md5sum-string text :external-format :latin-1)))
        #'string< :key #'car))

(defun abandon-job (job)
  (when (sb-ext:process-alive-p (job-process job))
    (kill-process (job-process job))))

(defun call-with-scratch-directory (function &key keep)
  (let* ((base (string-right-trim
                "/" (uiop:native-namestring (truename (uiop:temporary-directory)))))
         (directory (sb-posix:mkdtemp (concatenate 'string base "/lisptex-XXXXXX"))))
    (unwind-protect (funcall function directory)
      (unless keep
        (uiop:delete-directory-tree (native directory "") :validate t)))))

(defun call-with-runs (function engines source &rest options &key keep cache &allow-other-keys)
  "Run every engine on SOURCE at once, each in its own directory, and call FUNCTION with the list of
runs while the directories exist. The directory names have equal length so that TeX's line breaking of
paths in the log agrees between runs. With CACHE, :USE or :REFRESH, the runs of the reference are
taken from and put into the reference cache."
  (let ((options (uiop:remove-plist-keys '(:keep :cache) options))
        (jobs '()))
    (call-with-scratch-directory
     (lambda (base)
       (unwind-protect
            (let ((starts
                    (loop for engine in engines
                          for index from 0
                          for directory = (format nil "~A/run~D" base index)
                          for key = (and cache (string= "reference" (engine-name engine))
                                         (cache-key engine source directory options))
                          for cached = (and key (eq cache :use) (cached-run key directory))
                          collect (or cached
                                      (let ((job (apply #'start-job engine source directory options)))
                                        (push job jobs)
                                        (cons key job))))))
              (let ((runs (finish-jobs (loop for start in starts
                                             unless (run-p start) collect (cdr start)))))
                (funcall function
                         (loop for start in starts
                               collect (if (run-p start)
                                           start
                                           (let ((run (pop runs)))
                                             (when (car start) (store-run (car start) run))
                                             run))))))
         (mapc #'abandon-job jobs)))
     :keep keep)))

(defun run-engines (engines source &rest options)
  (apply #'call-with-runs #'identity engines source options))

(defun run-engine (engine source &rest options)
  "Run ENGINE on SOURCE (a string, list of lines, or pathname) and return a RUN."
  (first (apply #'run-engines (list engine) source options)))
