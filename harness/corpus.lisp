(in-package :lisptex.harness)

(defstruct document
  (name "" :type string)
  (path nil :type pathname)
  (format "lualatex" :type string)
  (output nil :type (member nil :pdf :dvi))
  (passes 1 :type fixnum)
  (level 3 :type (member 1 2 3))
  (grade 0 :type fixnum)
  (tags '() :type list)
  (inputs '() :type list)
  (environment '() :type list)
  (arguments '() :type list)
  (tools '() :type list)
  (jobname "main" :type string)
  (output-directory nil :type (or null string))
  (seed nil :type (or null integer))
  (timeout 60 :type fixnum)
  (tool-timeout 60 :type fixnum))

(defparameter *corpus-directory* (merge-pathnames "corpus/" *harness-directory*))

(defparameter *lvt-manifest*
  (parse-native (or (uiop:getenvp "LISPTEX_LVT_MANIFEST")
                    (uiop:native-namestring
                     (merge-pathnames ".cache/lisptex-lvt/manifest.lisp" (user-homedir-pathname)))))
  "Written by scripts/test/import-lvt.sh.")

(defun read-document (entry directory)
  (destructuring-bind (path &key (name path) (format "lualatex") output (passes 1) (level 3) (grade 0) tags inputs
                              environment arguments tools (jobname "main") output-directory
                              seed (timeout 60) (tool-timeout 60))
      entry
    (flet ((absolute (name) (merge-pathnames (parse-native name) directory)))
      (make-document
       :name (format nil "~A~@[ (~{~(~A~)~^, ~})~]" name
                     (append (and (eq output :dvi) '(:dvi))
                             (and (member format '("ini-plain" "lualatex-dev") :test #'string=)
                                  (list format))))
       :path (absolute path) :format format :output output :passes passes :level level :grade grade
       :tags (mapcar #'string-downcase tags) :environment environment :arguments arguments
       :tools (parse-tools tools) :jobname jobname :output-directory output-directory
       :seed seed :timeout timeout :tool-timeout tool-timeout
       :inputs (loop for input in inputs
                     collect (destructuring-bind (name from)
                                 (if (consp input)
                                     input
                                     (list (subseq input (1+ (or (position #\/ input :from-end t) -1)))
                                           input))
                               (cons name (absolute from))))))))

(defun read-manifest (path)
  (with-open-file (stream path)
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (loop for entry = (read stream nil)
              while entry
              collect (read-document entry (uiop:pathname-directory-pathname path)))))))

(defun test-file-p (document)
  (member "lvt" (document-tags document) :test #'string=))

(defun output-pages (run)
  "The number of pages the log of RUN reports, or 0."
  (let* ((log (cdr (assoc (run-log-name run) (run-files run) :test #'string=)))
         (needle (format nil "Output written on ~A." (run-jobname run)))
         (start (and log (search needle log :from-end t)))
         (open (and start (position #\( log :start start))))
    (or (and open (parse-integer log :start (1+ open) :junk-allowed t)) 0)))

(defun document-options (document level)
  (list :level level :format (or (find-document-format (document-format document))
                                 (error "~A: unknown format ~A" (document-name document)
                                        (document-format document)))
        :output (document-output document) :passes (if (test-file-p document)
                                                            (document-passes document)
                                                            (max 6 (document-passes document)))
        :inputs (document-inputs document) :environment (document-environment document)
        :tools (document-tools document) :jobname (document-jobname document)
        :output-directory (document-output-directory document)
        :seed (document-seed document) :timeout (document-timeout document)
        :tool-timeout (document-tool-timeout document)))

(defstruct outcome
  (document nil :type document)
  (reference nil :type (or null run))
  (subject nil :type (or null run))
  (pages 0 :type fixnum)
  (verdict "" :type string)
  (clean nil :type boolean)
  (divergences '() :type list)
  (report "" :type string))

(defun trim-run (run)
  "RUN without its terminal text or output file contents, so a long corpus run does not retain
every file of every finished document."
  (and run
       (make-run :by (run-by run) :status (run-status run) :code (run-code run)
                 :directory (run-directory run) :location (run-location run)
                 :passes (run-passes run) :seconds (run-seconds run))))

(defun worst-verdict (results)
  (first (sort (mapcar #'result-verdict results) #'>
               :key (lambda (verdict) (position verdict *verdicts*)))))

(defun compare-document (document level &key reference subject cache accept limit keep arguments)
  "Compare the runs of DOCUMENT. It is broken, whatever the comparison says, if the reference itself
reports an error; an .lvt file may do so."
  (let* ((level (or level (document-level document)))
         (all-arguments (append (document-arguments document) arguments))
         (comparison (apply #'compare (document-path document)
                            :reference reference :subject subject :cache cache :accept accept
                            :keep keep :arguments all-arguments (document-options document level)))
         (worst (worst-verdict (comparison-results comparison)))
         (ref (comparison-reference comparison))
         (sub (comparison-subject comparison))
         (pages (output-pages ref))
         (broken-p (and (not (test-file-p document))
                        (not (eql 0 (run-code ref))))))
    (make-outcome
     :document document :reference (trim-run ref)
     :subject (trim-run sub) :pages pages
     :clean (and (clean-p comparison) (not broken-p))
     :verdict (cond (broken-p "broken")
                    (worst (string-downcase worst))
                    ((clean-p comparison) "clean")
                    (t "different"))
     :divergences (mapcar #'divergence-artifact (comparison-divergences comparison))
     :report (concatenate
              'string
              (if (and (clean-p comparison) (member worst '(nil :identical)))
                  ""
                  (with-output-to-string (stream)
                    (report-comparison comparison :stream stream :limit limit)))
              (if keep
                  (format nil "kept ~A~%     ~A~%"
                          (run-directory ref)
                          (run-directory sub))
                  "")))))

(defun run-document (document level &key reference cache arguments &allow-other-keys)
  "Only run the reference. An .lvt file has to reach its \\END, any other document must end with 0."
  (declare (ignore level))
  (let* ((all-arguments (append (document-arguments document) arguments))
         (run (first (apply #'run-engines (list reference) (document-path document)
                            :cache cache :arguments all-arguments (document-options document 1))))
         (log (or (cdr (assoc (run-log-name run) (run-files run) :test #'string=)) ""))
         (pages (output-pages run))
         (verdict (cond ((not (eq :exited (run-status run))) (describe-status run))
                        ((and (test-file-p document) (not (search "END-TEST-LOG" log)))
                         (if (search "START-TEST-LOG" log) "no end" "no start"))
                        ((and (not (test-file-p document)) (/= 0 (run-code run)))
                         (describe-status run))
                        (t "ran"))))
    (make-outcome :document document :reference (trim-run run) :pages pages :verdict verdict
                  :clean (string= verdict "ran"))))

(defun select-documents (documents tags names shard)
  (let ((selected (remove-if-not
                   (lambda (document)
                     (and (if (or tags names) t (not (test-file-p document)))
                          (every (lambda (tag) (member tag (document-tags document) :test #'string=))
                                 tags)
                          (or (null names)
                              (some (lambda (name) (search name (document-name document))) names))))
                   documents)))
    (if shard
        (loop for document in selected
              for index from 0
              when (= (1- (car shard)) (mod index (cdr shard))) collect document)
        selected)))

(defun pass-remark (outcome)
  (let ((expected (document-passes (outcome-document outcome)))
        (run (outcome-reference outcome)))
    (when (and run (not (test-file-p (outcome-document outcome))) (/= expected (run-passes run)))
      (format nil "the manifest says ~D passes" expected))))

(defun write-row (outcome width)
  (let ((document (outcome-document outcome))
        (reference (outcome-reference outcome))
        (subject (outcome-subject outcome)))
    (format t "~&~VA ~12A ~1D ~6D ~5D ~6,1F ~:[     -~;~:*~6,1F~]  ~A~@[: ~{~A~^, ~}~]~@[ [~A]~]~%"
            width (document-name document) (document-format document) (document-grade document)
            (if reference (run-passes reference) 0)
            (outcome-pages outcome)
            (if reference (run-seconds reference) 0.0)
            (and subject (run-seconds subject))
            (outcome-verdict outcome) (outcome-divergences outcome) (pass-remark outcome))
    (finish-output)))

(defun summary-value (outcomes level mode)
  (flet ((seconds (run) (if run (run-seconds run) :null)))
    `(:dict
      ("mode" . ,mode)
      ("level" . ,(or level :null))
      ("total" . ,(length outcomes))
      ("clean" . ,(count-if #'outcome-clean outcomes))
      ("documents"
       . ,(loop for outcome in outcomes
                for document = (outcome-document outcome)
                for reference = (outcome-reference outcome)
                collect `(:dict ("name" . ,(document-name document))
                                ("format" . ,(document-format document))
                                ("grade" . ,(document-grade document))
                                ("tags" . ,(document-tags document))
                                ("expected_level" . ,(document-level document))
                                ("verdict" . ,(outcome-verdict outcome))
                                ("clean" . ,(if (outcome-clean outcome) :true :false))
                                ("divergences" . ,(outcome-divergences outcome))
                                ("passes" . ,(if reference (run-passes reference) 0))
                                ("expected_passes" . ,(document-passes document))
                                ("pages" . ,(outcome-pages outcome))
                                ("exit_code" . ,(or (and reference (run-code reference)) :null))
                                ("reference_seconds" . ,(seconds reference))
                                ("subject_seconds" . ,(seconds (outcome-subject outcome)))))))))

(defun write-summary (path value)
  (let* ((path (uiop:native-namestring (ensure-directories-exist path)))
         (new (concatenate 'string path ".new")))
    (with-open-file (stream (parse-native new) :direction :output :if-exists :supersede
                                               :external-format :utf-8)
      (write-json value stream)
      (terpri stream))
    (sb-posix:rename new path)))

(defun map-in-threads (function items jobs)
  "Apply FUNCTION to ITEMS in JOBS threads and return the values in order."
  (let ((results (make-array (length items)))
        (queue (loop for item in items for index from 0 collect (cons index item)))
        (lock (sb-thread:make-mutex))
        (failure nil))
    (flet ((work ()
             (loop for next = (sb-thread:with-mutex (lock) (and (not failure) (pop queue)))
                   while next
                   do (handler-case
                          (setf (aref results (car next)) (funcall function (cdr next)))
                        (error (condition)
                          (sb-thread:with-mutex (lock) (setf failure condition)))))))
      (if (= jobs 1)
          (work)
          (mapc #'sb-thread:join-thread
                (loop repeat jobs collect (sb-thread:make-thread #'work)))))
    (when failure (error failure))
    (coerce results 'list)))

(defparameter *corpus-usage*
  "Usage: corpus.sh [OPTION]... [NAME]...

Run the documents of harness/corpus whose name contains a NAME (default: all) through the reference
and lisptex and compare them. Auxiliary files are made stable first, by up to 6 passes.

   --tag=TAG            only documents with TAG; may be repeated, all must match. The .lvt files that
                        import-lvt.sh found are used only if a tag or name selects them (tag lvt)
   --level=N            1, 2 or 3; default the level in the manifest
   --accept=VERDICT     as for diff.sh
   --synctex=N          pass --synctex=N to the engines
   --self               run the reference twice, without the cache: the check for determinism
   --reference-only     run only the reference and tell whether the documents run
   --subject=COMMAND    default $LISPTEX or build/lisptex
   --jobs=N             documents at a time; default 1
   --shard=I/N          only every Nth document, beginning with the Ith
   --no-cache, --refresh, --pictures=DIR   as for diff.sh
   --summary=FILE       JSON summary; default build/corpus-summary.json
   --quiet              no reports about differences, only the table
   --full               do not truncate diffs
   --keep               keep the run directories and print their paths
   --list               list the documents and stop

Exit status: 0 all clean, 1 some diverged, 2 usage or setup error.
")

(defun parse-shard (value)
  (let* ((slash (position #\/ value))
         (index (and slash (handler-case (parse-integer value :end slash)
                             (parse-error () nil))))
         (count (and slash (handler-case (parse-integer value :start (1+ slash))
                             (parse-error () nil)))))
    (if (and index count (<= 1 index count))
        (cons index count)
        (usage-error "bad value for --shard: ~A" value))))

(defun parse-corpus-arguments (arguments)
  (let ((options (list :cache :use :accept :same-structure :jobs 1 :limit 40
                       :summary (asdf:system-relative-pathname "lisptex-harness"
                                                               "../build/corpus-summary.json")))
        (tags '())
        (names '()))
    (dolist (argument arguments)
      (if (not (uiop:string-prefix-p "--" argument))
          (push argument names)
          (let* ((equals (position #\= argument))
                 (name (subseq argument 2 equals))
                 (value (if equals (subseq argument (1+ equals)) "")))
            (flet ((is (candidate) (string= name candidate))
                   (put (key value) (setf (getf options key) value)))
              (cond ((is "tag") (push (string-downcase value) tags))
                    ((is "level") (put :level (parse-number name value '(1 2 3))))
                    ((is "accept") (put :accept (parse-verdict value)))
                    ((is "synctex")
                     (let ((n (handler-case (parse-integer value) (parse-error () nil))))
                       (unless n (usage-error "bad value for --synctex: ~A" value))
                       (put :arguments (append (getf options :arguments)
                                               (list (format nil "--synctex=~D" n))))))
                    ((is "self") (put :mode "self"))
                    ((is "reference-only") (put :mode "reference-only"))
                    ((is "subject") (put :subject value))
                    ((is "jobs") (put :jobs (parse-number name value nil)))
                    ((is "shard") (put :shard (parse-shard value)))
                    ((is "no-cache") (put :cache nil))
                    ((is "refresh") (put :cache :refresh))
                    ((is "pictures") (setf *picture-directory* (picture-directory value)))
                    ((is "summary") (put :summary (merge-pathnames (parse-native value) (uiop:getcwd))))
                    ((is "quiet") (put :quiet t))
                    ((is "full") (put :limit nil))
                    ((is "keep") (put :keep t))
                    ((is "list") (put :list t))
                    (t (usage-error "unknown option ~A" argument)))))))
    (list* :tags tags :names names options)))

(defun corpus-documents ()
  (append (read-manifest (merge-pathnames "manifest.lisp" *corpus-directory*))
          (when (uiop:file-exists-p *lvt-manifest*) (read-manifest *lvt-manifest*))))

(defun run-corpus (documents &key (mode "compare") level subject cache accept limit jobs summary quiet
                                 keep arguments
                               &allow-other-keys)
  (let* ((reference (reference-engine))
         (self-p (string= mode "self"))
         (subject (cond (self-p (rename-engine reference "itself"))
                        ((string= mode "compare") (subject-engine subject))))
         (function (if subject #'compare-document #'run-document))
         (width (reduce #'max documents :key (lambda (d) (length (document-name d)))))
         (lock (sb-thread:make-mutex)))
    (format t "~VA ~12A g passes pages  ref s subj s  verdict~%" width "document" "format")
    (let ((outcomes (map-in-threads
                     (lambda (document)
                       (let ((outcome (funcall function document level :reference reference
                                               :subject subject :cache (if self-p nil cache)
                                               :accept (if self-p :identical accept) :limit limit
                                               :keep keep :arguments arguments)))
                         (sb-thread:with-mutex (lock)
                           (write-row outcome width)
                           (unless quiet (write-string (outcome-report outcome))))
                         outcome))
                     documents jobs)))
      (let ((clean (count-if #'outcome-clean outcomes)))
        (write-summary summary (summary-value outcomes level mode))
        (format t "~D document~:P, ~D clean; summary in ~A~%" (length outcomes) clean
                (uiop:native-namestring summary))
        (if (= clean (length outcomes)) 0 1)))))

(defun corpus-main (&optional (arguments (uiop:command-line-arguments)))
  "Run the corpus as the command line says and return the exit status."
  (if (member "--help" arguments :test #'string=)
      (progn (write-string *corpus-usage*) 0)
      (handler-case
          (let* ((options (parse-corpus-arguments arguments))
                 (documents (select-documents (corpus-documents) (getf options :tags)
                                              (getf options :names) (getf options :shard))))
            (cond ((null documents) (usage-error "no such document"))
                  ((getf options :list)
                   (dolist (document documents 0)
                     (format t "~A ~A grade ~D level ~D ~(~{~A~^,~}~)~%" (document-name document)
                             (document-format document) (document-grade document)
                             (document-level document) (document-tags document))))
                  (t (apply #'run-corpus documents options))))
        (usage-error (condition)
          (format *error-output* "~A~2%~A" condition *corpus-usage*)
          2)
        (error (condition)
          (format *error-output* "harness error: ~A~%" condition)
          2))))
