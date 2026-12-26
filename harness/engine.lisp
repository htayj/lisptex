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

(defun search-path-for (program)
  (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
        for path = (concatenate 'string directory "/" program)
        when (and (string/= directory "")
                  (uiop:file-exists-p (uiop:parse-native-namestring path)))
          return path))

(defun executable-path (engine)
  "Absolute path of ENGINE's program. Symbolic links are kept: TeX engines dispatch on their name."
  (let ((program (first (engine-command engine))))
    (or (cond ((null program) nil)
              ((find #\/ program)
               (let ((path (merge-pathnames (uiop:parse-native-namestring program) (uiop:getcwd))))
                 (and (uiop:file-exists-p path) (uiop:native-namestring path))))
              (t (search-path-for program)))
        (error 'engine-not-found :engine engine))))

(defstruct run
  (by nil :type (or null engine))
  (status :exited :type (member :exited :signaled :timeout))
  (code 0 :type (or null integer))
  (terminal "" :type string)
  (files '() :type list)
  (directory "" :type string)
  (location "" :type string)
  (passes 1 :type fixnum)
  (seconds 0.0 :type single-float))

(defun run-file-path (run name)
  "Where the file NAME written in RUN is while the run directories exist."
  (native (run-location run) name))

(defparameter *pinned-environment*
  '("SOURCE_DATE_EPOCH=1000000000" "FORCE_SOURCE_DATE=1" "TZ=UTC" "LC_ALL=C"))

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

(defun engine-arguments (level format interaction output seed arguments)
  (append (list (format nil "--interaction=~(~A~)" interaction) "--jobname=main")
          (when output (list (format nil "--output-format=~(~A~)" output)))
          arguments
          (list (first-line level format seed))))

(defparameter *reference-memory-limit-kib* 8388608
  "Address space of the reference engine. lisptex reserves its heap and has no such limit.")

(defstruct job
  engine command process directory output input inputs deadline
  (environment '()) (timeout 30) (passes 1) (pass 1) (state '()) (start (get-internal-real-time)))

(defun engine-inputs (level source inputs)
  (append (list (cons "main.tex" source))
          (when (= level 2)
            (list (cons "nodedump.lua" (merge-pathnames "nodedump.lua" *harness-directory*))))
          inputs))

(defun start-process (job)
  (setf (job-deadline job)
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

(defparameter *input-date* 1000000000
  "The date of every input file, so that what a document builds from one is always newer.")

(defun start-job (engine source directory
                  &key (level 1) (format :ini) (interaction :nonstopmode) output
                    arguments inputs stdin environment seed (timeout 30) (passes 1))
  (let* ((engine (format-engine engine format))
         (program (executable-path engine))
         (inputs (engine-inputs level source inputs))
         (texts '())
         (input (uiop:parse-native-namestring (concatenate 'string directory ".stdin"))))
    (ensure-directories-exist (native directory ""))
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
                       (engine-arguments level format interaction output seed arguments))
      :environment environment :timeout timeout :passes passes
      :inputs texts :state (input-state texts)))))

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

(defparameter *result-types* '("log" "pdf" "dvi" "nodes" "terminal" "synctex" "gz")
  "Files that no later pass reads.")

(defun auxiliary-state (directory)
  "The names and contents of the files in DIRECTORY that the next pass can read."
  (loop for (name . path) in (directory-files directory)
        unless (member (file-type name) *result-types* :test #'string-equal)
          collect (cons name (sb-md5:md5sum-file path))))

(defun rerun-needed-p (job)
  "Whether the pass that just ended changed what it read, as latexmk decides. The rule stops at an
error, as latexmk does without -f."
  (and (< (job-pass job) (job-passes job))
       (eql 0 (sb-ext:process-exit-code (job-process job)))
       (let ((state (auxiliary-state (job-directory job))))
         (not (equalp state (shiftf (job-state job) state))))))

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

(defun step-job (job)
  "The RUN of JOB if it has ended, after starting another pass if that is needed, or NIL."
  (let ((status (ended-status job)))
    (cond ((null status) nil)
          ((and (eq status :exited) (rerun-needed-p job))
           (incf (job-pass job))
           (start-process job)
           nil)
          (t
           (let ((seconds (/ (float (- (get-internal-real-time) (job-start job)) 1.0)
                             internal-time-units-per-second)))
             (make-run :by (job-engine job)
                       :status status
                       :code (sb-ext:process-exit-code (job-process job))
                       :terminal (read-output (job-output job))
                       :files (collect-files (job-directory job) (job-inputs job))
                       :directory (job-directory job)
                       :location (job-directory job)
                       :passes (job-pass job)
                       :seconds seconds))))))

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
