(in-package :lisptex.harness)

(defstruct engine
  (name "" :type string)
  (command '() :type list))

(define-condition engine-not-found (error)
  ((engine :initarg :engine :reader missing-engine))
  (:report (lambda (condition stream)
             (let ((engine (missing-engine condition)))
               (format stream "engine ~A: no executable ~S (command ~{~A~^ ~})"
                       (engine-name engine) (first (engine-command engine))
                       (engine-command engine))))))

(defparameter *harness-directory* (asdf:system-source-directory "lisptex-harness"))

(defun split-command (command)
  (remove "" (uiop:split-string command :separator " ") :test #'string=))

(defun reference-engine (&optional command)
  (make-engine :name "reference"
               :command (split-command (or command (uiop:getenvp "LISPTEX_REFERENCE") "luatex"))))

(defun subject-engine (&optional command)
  (make-engine :name "lisptex"
               :command (split-command
                         (or command
                             (uiop:getenvp "LISPTEX")
                             (uiop:native-namestring
                              (merge-pathnames "build/lisptex"
                                               (uiop:pathname-parent-directory-pathname
                                                *harness-directory*)))))))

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
  (directory "" :type string))

(defparameter *pinned-environment*
  '("SOURCE_DATE_EPOCH=1000000000" "FORCE_SOURCE_DATE=1" "TZ=UTC" "LC_ALL=C"))

(defun run-environment ()
  (flet ((name (entry) (subseq entry 0 (position #\= entry))))
    (let ((pinned (list* "max_print_line" "error_line" "half_error_line" "TEXMFOUTPUT"
                         "TEXMF_OUTPUT_DIRECTORY" (mapcar #'name *pinned-environment*))))
      (append *pinned-environment*
              (remove-if (lambda (entry) (member (name entry) pinned :test #'string=))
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

(defun nodedump-line (format)
  (let ((load "\\directlua{dofile(\"nodedump.lua\")}"))
    (if (eq format :ini)
        (format nil "\\catcode123=1 \\catcode125=2 ~A\\catcode123=12 \\catcode125=12 \\input main.tex "
                load)
        (format nil "~A\\input main.tex " load))))

(defun engine-arguments (level format interaction arguments)
  (append (cond ((eq format :ini) '("--ini"))
                (format (list (format nil "--fmt=~A" format))))
          (list (format nil "--interaction=~(~A~)" interaction) "--jobname=main")
          arguments
          (list (if (= level 2) (nodedump-line format) "main.tex"))))

(defstruct job engine process directory output inputs deadline)

(defun start-job (engine source directory
                  &key (level 1) (format :ini) (interaction :nonstopmode)
                    arguments inputs stdin (timeout 30))
  (let ((program (executable-path engine))
        (inputs (append (list (cons "main.tex" source))
                        (when (= level 2)
                          (list (cons "nodedump.lua"
                                      (merge-pathnames "nodedump.lua" *harness-directory*))))
                        inputs))
        (output (concatenate 'string directory ".terminal"))
        (input (concatenate 'string directory ".stdin")))
    (ensure-directories-exist (native directory ""))
    (loop for (name . content) in inputs
          do (write-input (ensure-directories-exist (native directory name)) content))
    (write-text (uiop:parse-native-namestring input) (or stdin ""))
    (make-job
     :engine engine :directory directory :output output
     :inputs (loop for (name) in inputs
                   collect (cons name (read-octets (native directory name))))
     :deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
     :process (sb-ext:run-program
               "sh"
               (list* "-c" (format nil "ulimit -c 0; ulimit -f ~D; exec \"$@\"" *file-size-limit-kib*)
                      "sh"
                      (append (list program)
                              (rest (engine-command engine))
                              (engine-arguments level format interaction arguments)))
               :search t :wait nil :directory (native directory "")
               :environment (run-environment)
               :input (uiop:parse-native-namestring input)
               :output (uiop:parse-native-namestring output) :if-output-exists :supersede
               :error :output))))

(defun await-process (process deadline)
  "Return true if PROCESS ended before DEADLINE; otherwise kill its process group."
  (loop while (sb-ext:process-alive-p process)
        do (when (> (get-internal-real-time) deadline)
             (sb-ext:process-kill process sb-posix:sigkill :process-group)
             (sb-ext:process-wait process)
             (return nil))
           (sleep 0.002)
        finally (return t)))

(defun collect-files (directory inputs)
  (let ((root (uiop:native-namestring (native directory ""))))
    (sort (loop for path in (directory (merge-pathnames
                                        (make-pathname :name :wild :type :wild
                                                       :directory '(:relative :wild-inferiors))
                                        (native directory ""))
                                       :resolve-symlinks nil)
                for name = (uiop:native-namestring path)
                unless (uiop:directory-pathname-p path)
                  unless (let ((input (assoc (subseq name (length root)) inputs :test #'string=)))
                           (and input
                                (= (length (cdr input)) (octet-count path))
                                (string= (cdr input) (read-octets path))))
                    collect (cons (subseq name (length root)) (read-output path)))
          #'string< :key #'car)))

(defun finish-job (job)
  (let* ((process (job-process job))
         (in-time (await-process process (job-deadline job)))
         (status (cond ((not in-time) :timeout)
                       ((eq :signaled (sb-ext:process-status process)) :signaled)
                       (t :exited))))
    (make-run :by (job-engine job)
              :status status
              :code (sb-ext:process-exit-code process)
              :terminal (read-output (uiop:parse-native-namestring (job-output job)))
              :files (collect-files (job-directory job) (job-inputs job))
              :directory (job-directory job))))

(defun abandon-job (job)
  (when (sb-ext:process-alive-p (job-process job))
    (sb-ext:process-kill (job-process job) sb-posix:sigkill :process-group)
    (sb-ext:process-wait (job-process job))))

(defun call-with-scratch-directory (function &key keep)
  (let* ((base (string-right-trim
                "/" (uiop:native-namestring (truename (uiop:temporary-directory)))))
         (directory (sb-posix:mkdtemp (concatenate 'string base "/lisptex-XXXXXX"))))
    (unwind-protect (funcall function directory)
      (unless keep
        (uiop:delete-directory-tree (native directory "") :validate t)))))

(defun run-engines (engines source &rest options &key keep &allow-other-keys)
  "Run every engine on SOURCE at once, each in its own directory. The directory names have equal
length so that TeX's line breaking of paths in the log agrees between runs."
  (let ((options (uiop:remove-plist-key :keep options))
        (jobs '()))
    (call-with-scratch-directory
     (lambda (base)
       (unwind-protect
            (progn
              (loop for engine in engines
                    for index from 0
                    do (push (apply #'start-job engine source
                                    (format nil "~A/run~D" base index) options)
                             jobs))
              (mapcar #'finish-job (reverse jobs)))
         (mapc #'abandon-job jobs)))
     :keep keep)))

(defun run-engine (engine source &rest options)
  "Run ENGINE on SOURCE (a string, list of lines, or pathname) and return a RUN."
  (first (apply #'run-engines (list engine) source options)))
