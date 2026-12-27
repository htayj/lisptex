(in-package :lisptex.harness)

(defparameter *cache-directory*
  (or (uiop:getenvp "LISPTEX_REF_CACHE")
      (uiop:native-namestring (merge-pathnames ".cache/lisptex-ref" (user-homedir-pathname))))
  "Holds one directory for each cached run of the reference.")

(defparameter *cache-limit*
  (* 1048576 (parse-integer (or (uiop:getenvp "LISPTEX_REF_CACHE_MIB") "512")))
  "Octets the cache may use. The entries not used for the longest time go first.")

(defparameter *cache-version* 2
  "Part of every key; to be raised when the content of an entry or the way of running changes.")

(defparameter *environment-prefixes* '("TEX" "MF" "KPATHSEA" "LUA" "OSFONTDIR" "BIBINPUTS" "BSTINPUTS")
  "Variables that begin with one of these change what the reference reads.")

(defun relevant-environment ()
  (sort (remove-if-not (lambda (entry)
                         (some (lambda (prefix) (uiop:string-prefix-p prefix entry))
                               *environment-prefixes*))
                       (run-environment))
        #'string<))

(defun hexadecimal (octets)
  (format nil "~(~{~2,'0X~}~)" (coerce octets 'list)))

(defun content-hash (content)
  (hexadecimal (if (pathnamep content)
                   (sb-md5:md5sum-file content)
                   (sb-md5:md5sum-string (source-text content) :external-format :utf-8))))

(defun tool-cache-identity (spec &optional environment)
  (let* ((name (tool-spec-name spec))
         (path (search-path-for name (environment-path environment)))
         (real (and path (uiop:native-namestring (truename (uiop:parse-native-namestring path))))))
    (list name (tool-spec-arguments spec) (tool-spec-target spec) path real)))

(defun cache-key (engine source directory options)
  "The name of the entry for the run START-JOB would make. The length of DIRECTORY is part of it
because it moves the line breaks in the log."
  (destructuring-bind (&key (level 1) (format :ini) (interaction :nonstopmode) output arguments
                         inputs stdin environment seed timeout tool-timeout passes
                         jobname output-directory tools)
      options
    (declare (ignore timeout tool-timeout))
    (let* ((engine (format-engine engine format))
           (parsed-tools (parse-tools tools))
           (effective-passes (or passes (if parsed-tools 6 1)))
           (effective-jobname (resolve-jobname jobname arguments))
           (effective-out-dir (resolve-output-directory output-directory arguments)))
      (hexadecimal
       (sb-md5:md5sum-string
        (with-standard-io-syntax
          (prin1-to-string
           (list *cache-version*
                 (executable-path engine)
                 (uiop:native-namestring (truename (uiop:parse-native-namestring
                                                    (executable-path engine))))
                 (rest (engine-command engine))
                 (engine-arguments level format interaction output seed arguments
                                   :jobname effective-jobname
                                   :output-directory effective-out-dir)
                 effective-passes effective-jobname effective-out-dir
                 (mapcar (lambda (spec) (tool-cache-identity spec environment)) parsed-tools)
                 (or stdin "") (length directory) *read-limit*
                 *pinned-environment* environment (relevant-environment)
                 (loop for (name . content) in (engine-inputs level source inputs)
                       collect (list name (content-hash content))))))
        :external-format :utf-8)))))

(defun entry-directory (key)
  (concatenate 'string (string-right-trim "/" *cache-directory*) "/" key))

(defun delete-tree (directory)
  (uiop:delete-directory-tree (native directory "") :validate t :if-does-not-exist :ignore))

(defun rename-directory (from to)
  "Rename FROM to TO in one step. False if there already is something at TO or FROM is gone."
  (handler-case (progn (sb-posix:rename from to) t)
    (sb-posix:syscall-error () nil)))

(defun cached-run (key directory)
  "The run stored under KEY, its files copied to DIRECTORY, or NIL. Another process may remove the
entry at any moment, which counts as not having it."
  (let ((entry (entry-directory key)))
    (handler-case
        (let ((meta (with-open-file (stream (native entry "meta") :if-does-not-exist nil)
                      (and stream (with-standard-io-syntax
                                    (let ((*read-eval* nil)) (read stream)))))))
          (when meta
            (destructuring-bind (&key command code run-directory passes seconds files
                                      (jobname "main") output-directory tool-runs)
                meta
              (sb-posix:utime entry)
              (ensure-directories-exist (native directory ""))
              (loop for (name size) in files
                    for target = (ensure-directories-exist (native directory name))
                    do (uiop:copy-file (native entry (concatenate 'string "files/" name)) target)
                       (unless (= size (octet-count target))
                         (error "damaged cache entry ~A" key)))
              (make-run :by (make-engine :name "reference" :command command)
                        :status :exited :code code
                        :terminal (read-output (native entry "terminal"))
                        :files (loop for (name) in files
                                     collect (cons name (read-output (native directory name))))
                        :tool-runs (loop for spec in tool-runs
                                         for idx from 0
                                         collect (destructuring-bind (&key pass name status code) spec
                                                   (make-tool-run
                                                    :pass pass :name name :status status :code code
                                                    :output (read-output
                                                             (native entry (format nil "tool-~D" idx))))))
                        :jobname jobname
                        :output-directory output-directory
                        :directory run-directory :location directory
                        :passes passes :seconds seconds))))
      (error ()
        (uiop:delete-directory-tree (native directory "") :validate t :if-does-not-exist :ignore)
        nil))))

(defun store-run (key run)
  "Keep RUN, whose directory still exists, under KEY. Only runs that ended by themselves are kept.
The entry appears under its name in one step, so other processes see it whole or not at all."
  (when (eq :exited (run-status run))
    (handler-case
        (progn
          (ensure-directories-exist (native *cache-directory* ""))
          (let ((new (sb-posix:mkdtemp (entry-directory "new-XXXXXX"))))
            (unwind-protect
                 (let ((files (loop for (name) in (run-files run)
                                    for path = (run-file-path run name)
                                    do (uiop:copy-file path (ensure-directories-exist
                                                             (native new (concatenate 'string "files/" name))))
                                    collect (list name (octet-count path)))))
                   (uiop:copy-file (uiop:parse-native-namestring
                                    (concatenate 'string (run-location run) ".terminal"))
                                   (native new "terminal"))
                   (let ((tool-meta
                           (loop for tr in (run-tool-runs run)
                                 for idx from 0
                                 do (with-open-file (stream (native new (format nil "tool-~D" idx))
                                                            :direction :output
                                                            :if-exists :supersede
                                                            :element-type '(unsigned-byte 8))
                                      (write-sequence
                                       (sb-ext:string-to-octets (tool-run-output tr)
                                                                :external-format :latin-1)
                                       stream))
                                 collect (list :pass (tool-run-pass tr)
                                               :name (tool-run-name tr)
                                               :status (tool-run-status tr)
                                               :code (tool-run-code tr)))))
                     (with-open-file (stream (native new "meta") :direction :output)
                       (with-standard-io-syntax
                         (prin1 (list :command (engine-command (run-by run)) :code (run-code run)
                                      :run-directory (run-directory run) :passes (run-passes run)
                                      :seconds (run-seconds run) :files files
                                      :jobname (run-jobname run)
                                      :output-directory (run-output-directory run)
                                      :tool-runs tool-meta)
                                stream))))
                   (unless (rename-directory new (entry-directory key))
                     (discard-entry key)
                     (rename-directory new (entry-directory key))))
              (delete-tree new)))
          (trim-cache))
      (error (condition)
        (format *error-output* "~&reference cache not written: ~A~%" condition)))))

(defun discard-entry (key)
  "Move the entry away under a name nobody looks for, then delete it."
  (let ((old (sb-posix:mkdtemp (entry-directory "old-XXXXXX"))))
    (rename-directory (entry-directory key) (concatenate 'string old "/entry"))
    (delete-tree old)))

(defun tree-size (directory)
  (loop for (nil . path) in (directory-files directory)
        sum (handler-case (octet-count path) (error () 0))))

(defun cache-entries ()
  "The entries as a list of (KEY TIME SIZE), the one used last first."
  (let ((entries '()))
    (dolist (path (uiop:subdirectories (native *cache-directory* "")))
      (let ((key (car (last (pathname-directory path)))))
        (when (and (= 32 (length key)) (every (lambda (c) (digit-char-p c 16)) key))
          (handler-case
              (push (list key (sb-posix:stat-mtime (sb-posix:stat (entry-directory key)))
                          (tree-size (entry-directory key)))
                    entries)
            (error () nil)))))
    (sort entries #'> :key #'second)))

(defun trim-cache ()
  "Discard the entries that do not fit into *CACHE-LIMIT*."
  (let ((total 0))
    (loop for (key nil size) in (cache-entries)
          do (incf total size)
             (when (> total *cache-limit*)
               (discard-entry key)))))
