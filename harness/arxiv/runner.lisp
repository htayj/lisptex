(require :asdf)
(require :sb-posix)
(require :sb-md5)

(let* ((arxiv-dir (uiop:pathname-directory-pathname *load-truename*))
       (harness-dir (uiop:pathname-parent-directory-pathname arxiv-dir)))
  (push harness-dir asdf:*central-registry*)
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (asdf:load-system "lisptex-harness")))

(defpackage :lisptex.arxiv
  (:use :cl))
(in-package :lisptex.arxiv)

(defparameter *arxiv-directory* (uiop:pathname-directory-pathname *load-truename*))
(defparameter *repo-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-parent-directory-pathname *arxiv-directory*)))

(defparameter *default-cache* "/home/taylor/.cache/lisptex-tmp/arxiv")
(defparameter *default-format-cache* "/home/taylor/.cache/lisptex-tmp/x-arxiv-formats/")
(defparameter *default-ref-cache* "/home/taylor/.cache/lisptex-tmp/arxiv-ref-cache")

(defparameter *ini-files*
  '(("luatex" . "luatex.ini") ("luahbtex" . "luatex.ini") ("lualatex" . "lualatex.ini")
    ("lualatex-dev" . "lualatex.ini") ("dvilualatex" . "dvilualatex.ini")))

(defparameter *excluded-main-artifacts*
  '("main.tex" "main.log" "main.pdf" "main.dvi" "main.aux" "main.toc" "main.out"
    "main.lof" "main.lot" "main.fls" "main.fdb_latexmk" "main.synctex.gz"
    "main.nav" "main.snm" "main.vrb"))

(defstruct paper
  (id "" :type string)
  (field "" :type string)
  (year 0 :type fixnum)
  (main "" :type string)
  (sha256 "" :type string))

(defstruct outcome
  (paper nil :type paper)
  (bbl-mapped nil :type boolean)
  (ref-status "fail" :type string)
  (ref-code nil :type (or null integer))
  (ref-passes 0 :type fixnum)
  (ref-pages 0 :type fixnum)
  (ref-seconds 0.0 :type single-float)
  (subj-status "fail" :type string)
  (subj-code nil :type (or null integer))
  (subj-passes 0 :type fixnum)
  (subj-pages 0 :type fixnum)
  (subj-seconds 0.0 :type single-float)
  (ref-pdf nil :type boolean)
  (subj-pdf nil :type boolean)
  (pdf-verdict "none" :type string)
  (verdict "broken" :type string)
  (clean nil :type boolean)
  (identical-all nil :type boolean)
  (terminal-agree nil :type boolean)
  (log-agree nil :type boolean)
  (status-agree nil :type boolean)
  (divergences '() :type list)
  (missing-files '() :type list)
  (ref-first-error "" :type string)
  (pdf-diff-count 0 :type fixnum)
  (pdf-first-diff "" :type string)
  (report "" :type string))

(defun format-cache-root ()
  (uiop:ensure-directory-pathname
   (or (uiop:getenvp "LISPTEX_FORMAT_CACHE") *default-format-cache*)))

(defun build-hash (program)
  (format nil "~(~{~2,'0X~}~)"
          (coerce (sb-md5:md5sum-string
                   (format nil "~{~2,'0X~}~@[ ~A~]~@[ ~A~]"
                           (coerce (sb-md5:md5sum-file program) 'list)
                           (uiop:getenvp "LISPTEX_FORMAT_TREES")
                           (uiop:getenvp "LISPTEX_FORMAT_EPOCH")))
                  'list)))

(defun dump-format (command format directory)
  (let* ((file (lisptex.harness::document-format-file format))
         (ini (cdr (assoc file *ini-files* :test #'string=)))
         (work (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp (uiop:native-namestring (merge-pathnames "dump-XXXXXX" directory)))))
         (made (merge-pathnames (format nil "~A.fmt" file) work)))
    (when ini
      (format *error-output* "~&dumping ~A.fmt for lisptex~%" file)
      (finish-output *error-output*)
      (let ((start (get-internal-real-time)))
        (sb-ext:run-program
         "timeout"
         (append (list "600") command
                 (list "--ini" "--interaction=nonstopmode"
                       (format nil "--engine=~A" (lisptex.harness::document-format-engine format))
                       (format nil "--progname=~A" (lisptex.harness::document-format-program format))
                       (format nil "--jobname=~A" file)
                       ini))
         :search t :directory work :input nil :output nil :error nil
         :environment (let* ((trees (lisptex.harness::format-dump-environment file))
                             (base (remove-if (lambda (entry)
                                                (some (lambda (prefix) (uiop:string-prefix-p prefix entry))
                                                      '("TEXMF=" "TEXMFDBS=" "TEXFONTMAPS=")))
                                              (lisptex.harness::run-environment trees))))
                        (append trees base)))
        (cond ((uiop:file-exists-p made)
               (rename-file made (merge-pathnames (format nil "~A.fmt" file) directory))
               (format *error-output* "~&~A.fmt: ~,1F s~%" file
                       (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
              (t
               (error "no ~A.fmt was dumped; transcript in ~A~A.log"
                      file (uiop:native-namestring work) file)))))))

(defun prune-builds (root keep)
  (let ((old (nthcdr 3
                     (sort (remove (uiop:native-namestring keep) (uiop:subdirectories root)
                                   :key #'uiop:native-namestring :test #'string=)
                           #'> :key (lambda (directory) (or (file-write-date directory) 0))))))
    (dolist (directory old)
      (uiop:delete-directory-tree directory :validate (lambda (path) (uiop:subpathp path root))))))

(defun prepare-format (format-name subject-cmd)
  (let* ((format (or (lisptex.harness:find-document-format format-name)
                     (error "unknown format ~A" format-name)))
         (file (lisptex.harness::document-format-file format))
         (engine (lisptex.harness:subject-engine subject-cmd))
         (program (lisptex.harness::executable-path engine))
         (command (cons program (rest (lisptex.harness:engine-command engine))))
         (root (format-cache-root))
         (directory (ensure-directories-exist
                     (uiop:ensure-directory-pathname
                      (merge-pathnames (build-hash program) root)))))
    (unless (or (string= file "")
                (uiop:file-exists-p (merge-pathnames (format nil "~A.fmt" file) directory)))
      (dump-format command format directory))
    (prune-builds root directory)
    (sb-posix:setenv "LISPTEX_FORMATS"
                     (format nil "~A~@[:~A~]" (uiop:native-namestring directory)
                             (uiop:getenvp "LISPTEX_FORMATS"))
                     1)))

(defun read-manifest (path)
  (with-open-file (stream path :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (loop for entry = (read stream nil)
              while entry
              collect (destructuring-bind (&key id field year main sha256) entry
                        (make-paper :id id
                                    :field (string-downcase (string field))
                                    :year year
                                    :main main
                                    :sha256 sha256)))))))

(defun directory-part (relpath)
  (let ((slash (position #\/ relpath :from-end t)))
    (if slash (subseq relpath 0 (1+ slash)) "")))

(defun stem-part (relpath)
  (let* ((slash (or (position #\/ relpath :from-end t) -1))
         (dot (position #\. relpath :start (1+ slash) :from-end t)))
    (if dot (subseq relpath 0 dot) relpath)))

(defun bbl-file-p (name)
  (and (>= (length name) 4)
       (string-equal ".bbl" (subseq name (- (length name) 4)))))

(defun paper-inputs (paper cache-dir)
  (let* ((raw-src-dir (concatenate 'string (string-right-trim "/" cache-dir) "/" (paper-id paper) "/src"))
         (src-path (or (handler-case (truename (lisptex.harness::native raw-src-dir ""))
                         (file-error () nil))
                       (error "missing unpacked source for ~A under ~A (run scripts/test/arxiv.sh fetch)"
                              (paper-id paper) raw-src-dir)))
         (src-dir (string-right-trim "/" (uiop:native-namestring src-path)))
         (files (lisptex.harness::directory-files src-dir)))
    (unless files
      (error "missing unpacked source for ~A under ~A (run scripts/test/arxiv.sh fetch)"
             (paper-id paper) src-dir))
    (let* ((main (paper-main paper))
           (main-dir (directory-part main))
           (strip-prefix (and (plusp (length main-dir))
                              (every (lambda (pair) (uiop:string-prefix-p main-dir (car pair)))
                                     files)))
           (effective-files (if strip-prefix
                                (loop for (name . path) in files
                                      collect (cons (subseq name (length main-dir)) path))
                                files))
           (effective-main (if strip-prefix (subseq main (length main-dir)) main))
           (main-entry (assoc effective-main effective-files :test #'string=))
           (effective-dir (directory-part effective-main))
           (extra-env (when (plusp (length effective-dir))
                        (list (format nil "TEXINPUTS=.:./~A//:"
                                      (string-right-trim "/" effective-dir)))))
           (inputs (loop for pair in effective-files
                         unless (member (car pair) *excluded-main-artifacts* :test #'string=)
                           collect pair))
           (bbl-mapped (and (assoc "main.bbl" inputs :test #'string=) t)))
      (unless main-entry
        (error "main file ~A not found in ~A" main src-dir))
      (unless bbl-mapped
        (let* ((expected-bbl (concatenate 'string (stem-part effective-main) ".bbl"))
               (direct (assoc expected-bbl effective-files :test #'string=))
               (same-dir-bbls (unless direct
                                (loop for pair in effective-files
                                      when (and (string= effective-dir (directory-part (car pair)))
                                                (bbl-file-p (car pair)))
                                        collect pair)))
               (chosen (or direct (and (= 1 (length same-dir-bbls)) (first same-dir-bbls)))))
          (when chosen
            (push (cons "main.bbl" (cdr chosen)) inputs)
            (setf bbl-mapped t))))
      (values (cdr main-entry) inputs extra-env bbl-mapped))))

(defun unwrap-log-lines (text)
  (let ((lines (lisptex.harness::split-lines text))
        (out '())
        (current ""))
    (dolist (line lines)
      (setf current (concatenate 'string current line))
      (unless (<= 79 (length line) 80)
        (push current out)
        (setf current "")))
    (when (plusp (length current))
      (push current out))
    (nreverse out)))

(defun extract-missing-files (log-text)
  (let ((found '()))
    (flet ((scan (line prefix suffix)
             (loop with pos = 0
                   for start = (search prefix line :start2 pos)
                   while start
                   do (let* ((name-start (+ start (length prefix)))
                             (end (search suffix line :start2 name-start)))
                        (cond (end
                               (let ((name (subseq line name-start end)))
                                 (when (and (plusp (length name)) (< (length name) 120))
                                   (pushnew name found :test #'string=)))
                               (setf pos (+ end (length suffix))))
                              (t (setf pos name-start)))))))
      (dolist (line (unwrap-log-lines log-text))
        (scan line "File `" "' not found")
        (scan line "I can't find file `" "'")))
    (nreverse found)))

(defun extract-first-error (log-text)
  (or (find-if (lambda (line) (uiop:string-prefix-p "! " line))
               (unwrap-log-lines log-text))
      ""))

(defun run-status-label (run)
  (ecase (lisptex.harness:run-status run)
    (:exited (if (eql 0 (lisptex.harness:run-code run)) "ok" "fail"))
    (:timeout "timeout")
    (:signaled "signal")))

(defun output-pages (run)
  (let* ((log (cdr (assoc "main.log" (lisptex.harness:run-files run) :test #'string=)))
         (start (and log (search "Output written on main." log :from-end t)))
         (open (and start (position #\( log :start start))))
    (or (and open (parse-integer log :start (1+ open) :junk-allowed t)) 0)))

(defun subject-crashed-p (ref subj)
  (or (not (eq :exited (lisptex.harness:run-status subj)))
      (and (search "lisptex: " (lisptex.harness:run-terminal subj))
           (not (search "lisptex: " (lisptex.harness:run-terminal ref))))
      (and (search "PANIC:" (lisptex.harness:run-terminal subj))
           (not (search "PANIC:" (lisptex.harness:run-terminal ref))))))

(defun evaluate-paper (paper &key cache-dir format-obj reference subject level passes timeout
                               accept ref-cache limit keep reference-only)
  (handler-case
      (multiple-value-bind (main-path inputs extra-env bbl-mapped)
          (paper-inputs paper cache-dir)
        (if reference-only
            (let* ((ref (first (lisptex.harness:run-engines
                                (list reference) main-path
                                :level 1 :format format-obj :passes passes :inputs inputs
                                :environment extra-env :arguments '("--no-shell-escape")
                                :timeout timeout :cache ref-cache :keep keep)))
                   (ref-log (or (cdr (assoc "main.log" (lisptex.harness:run-files ref) :test #'string=)) ""))
                   (ref-status (run-status-label ref))
                   (ref-pdf (and (assoc "main.pdf" (lisptex.harness:run-files ref) :test #'string=) t)))
              (make-outcome
               :paper paper :bbl-mapped bbl-mapped
               :ref-status ref-status :ref-code (lisptex.harness:run-code ref)
               :ref-passes (lisptex.harness:run-passes ref)
               :ref-pages (output-pages ref)
               :ref-seconds (lisptex.harness:run-seconds ref)
               :subj-status "skipped" :ref-pdf ref-pdf :subj-pdf nil
               :pdf-verdict "none" :verdict ref-status
               :clean (string= ref-status "ok")
               :missing-files (extract-missing-files ref-log)
               :ref-first-error (extract-first-error ref-log)))
            (let* ((cmp (lisptex.harness:compare
                         main-path
                         :reference reference :subject subject :level level
                         :format format-obj :passes passes :inputs inputs
                         :environment extra-env :arguments '("--no-shell-escape")
                         :timeout timeout :cache ref-cache :accept accept :keep keep))
                   (ref (lisptex.harness:comparison-reference cmp))
                   (subj (lisptex.harness:comparison-subject cmp))
                   (divs (lisptex.harness:comparison-divergences cmp))
                   (div-names (mapcar #'lisptex.harness:divergence-artifact divs))
                   (results (lisptex.harness:comparison-results cmp))
                   (pdf-res (find "main.pdf" results :key #'lisptex.harness::result-name :test #'string=))
                   (pdf-verdict (if pdf-res
                                    (string-downcase (lisptex.harness:result-verdict pdf-res))
                                    "none"))
                   (ref-status (run-status-label ref))
                   (subj-status (run-status-label subj))
                   (ref-pdf (and (assoc "main.pdf" (lisptex.harness:run-files ref) :test #'string=) t))
                   (subj-pdf (and (assoc "main.pdf" (lisptex.harness:run-files subj) :test #'string=) t))
                   (term-agree (not (member "terminal" div-names :test #'string=)))
                   (log-agree (not (member "main.log" div-names :test #'string=)))
                   (status-agree (not (member "exit status" div-names :test #'string=)))
                   (broken-p (or (subject-crashed-p ref subj)
                                 (and (string= ref-status "ok") (not (string= subj-status "ok")))
                                 (and ref-pdf (not subj-pdf))
                                 (and (not (string= ref-status "ok"))
                                      (not status-agree)
                                      (not (member (lisptex.harness:run-code subj) '(0 1))))))
                   (verdict (cond (broken-p "broken")
                                  (pdf-res pdf-verdict)
                                  ((and (not ref-pdf) (not subj-pdf) (lisptex.harness:clean-p cmp))
                                   "identical")
                                  (t "different")))
                   (clean (and (lisptex.harness:clean-p cmp) (not broken-p)))
                   (identical-all (and clean (or (not ref-pdf) (string= pdf-verdict "identical"))))
                   (ref-log (or (cdr (assoc "main.log" (lisptex.harness:run-files ref) :test #'string=)) ""))
                   (first-diff (and pdf-res (first (lisptex.harness:result-differences pdf-res))))
                   (report (concatenate
                            'string
                            (if (and identical-all (null divs))
                                ""
                                (with-output-to-string (stream)
                                  (lisptex.harness:report-comparison cmp :stream stream :limit limit)))
                            (if keep
                                (format nil "kept ~A~%     ~A~%"
                                        (lisptex.harness:run-directory ref)
                                        (lisptex.harness:run-directory subj))
                                ""))))
              (make-outcome
               :paper paper :bbl-mapped bbl-mapped
               :ref-status ref-status :ref-code (lisptex.harness:run-code ref)
               :ref-passes (lisptex.harness:run-passes ref)
               :ref-pages (output-pages ref)
               :ref-seconds (lisptex.harness:run-seconds ref)
               :subj-status subj-status :subj-code (lisptex.harness:run-code subj)
               :subj-passes (lisptex.harness:run-passes subj)
               :subj-pages (output-pages subj)
               :subj-seconds (lisptex.harness:run-seconds subj)
               :ref-pdf ref-pdf :subj-pdf subj-pdf
               :pdf-verdict pdf-verdict :verdict verdict
               :clean clean :identical-all identical-all
               :terminal-agree term-agree :log-agree log-agree :status-agree status-agree
               :divergences div-names
               :missing-files (extract-missing-files ref-log)
               :ref-first-error (extract-first-error ref-log)
               :pdf-diff-count (if pdf-res (lisptex.harness:result-difference-count pdf-res) 0)
               :pdf-first-diff (if first-diff
                                   (format nil "~A: ~A"
                                           (lisptex.harness:difference-path first-diff)
                                           (lisptex.harness:difference-summary first-diff))
                                   "")
               :report report))))
    (error (condition)
      (make-outcome
       :paper paper :ref-status "error" :subj-status "error"
       :verdict "broken" :clean nil :identical-all nil
       :divergences (list "harness-error")
       :report (format nil "harness error on ~A: ~A~%" (paper-id paper) condition)))))

(defun outcome-json (o)
  (let ((p (outcome-paper o)))
    `(:dict
      ("id" . ,(paper-id p))
      ("field" . ,(paper-field p))
      ("year" . ,(paper-year p))
      ("main" . ,(paper-main p))
      ("sha256" . ,(paper-sha256 p))
      ("bbl_mapped" . ,(if (outcome-bbl-mapped o) :true :false))
      ("ref_status" . ,(outcome-ref-status o))
      ("ref_code" . ,(or (outcome-ref-code o) :null))
      ("ref_passes" . ,(outcome-ref-passes o))
      ("ref_pages" . ,(outcome-ref-pages o))
      ("ref_seconds" . ,(outcome-ref-seconds o))
      ("subj_status" . ,(outcome-subj-status o))
      ("subj_code" . ,(or (outcome-subj-code o) :null))
      ("subj_passes" . ,(outcome-subj-passes o))
      ("subj_pages" . ,(outcome-subj-pages o))
      ("subj_seconds" . ,(outcome-subj-seconds o))
      ("ref_pdf" . ,(if (outcome-ref-pdf o) :true :false))
      ("subj_pdf" . ,(if (outcome-subj-pdf o) :true :false))
      ("pdf_verdict" . ,(outcome-pdf-verdict o))
      ("verdict" . ,(outcome-verdict o))
      ("clean" . ,(if (outcome-clean o) :true :false))
      ("identical_all" . ,(if (outcome-identical-all o) :true :false))
      ("terminal_agree" . ,(if (outcome-terminal-agree o) :true :false))
      ("log_agree" . ,(if (outcome-log-agree o) :true :false))
      ("status_agree" . ,(if (outcome-status-agree o) :true :false))
      ("divergences" . ,(outcome-divergences o))
      ("missing_files" . ,(outcome-missing-files o))
      ("ref_first_error" . ,(outcome-ref-first-error o))
      ("pdf_diff_count" . ,(outcome-pdf-diff-count o))
      ("pdf_first_diff" . ,(outcome-pdf-first-diff o)))))

(defun write-summary (path outcomes mode level)
  (let* ((native (uiop:native-namestring (ensure-directories-exist path)))
         (tmp (concatenate 'string native ".new"))
         (value `(:dict
                  ("mode" . ,mode)
                  ("level" . ,level)
                  ("total" . ,(length outcomes))
                  ("clean" . ,(count-if #'outcome-clean outcomes))
                  ("identical_all" . ,(count-if #'outcome-identical-all outcomes))
                  ("papers" . ,(mapcar #'outcome-json outcomes)))))
    (with-open-file (stream (uiop:parse-native-namestring tmp)
                            :direction :output :if-exists :supersede :external-format :utf-8)
      (lisptex.harness:write-json value stream)
      (terpri stream))
    (sb-posix:rename tmp native)))

(defun write-row (o)
  (let ((p (outcome-paper o)))
    (format t "~&~14A ~7A ~4D  ~7A ~3D ~4D  ~14A ~4A ~4A  ~6,1F ~6,1F~@[: ~{~A~^, ~}~]~%"
            (paper-id p) (paper-field p) (paper-year p)
            (if (string= "ok" (outcome-ref-status o))
                "ok"
                (format nil "~A(~A)" (outcome-ref-status o) (or (outcome-ref-code o) "-")))
            (outcome-ref-passes o) (outcome-ref-pages o)
            (outcome-verdict o)
            (if (outcome-terminal-agree o) "ok" "diff")
            (if (outcome-log-agree o) "ok" "diff")
            (outcome-ref-seconds o) (outcome-subj-seconds o)
            (outcome-divergences o))
    (finish-output)))

(defparameter *usage*
  "Usage: arxiv.sh [fetch|sample|verify|report ...]
   or: arxiv.sh [OPTION]... [ID]...

Run arXiv papers from harness/arxiv/manifest.lisp through lualatex and lisptex at level 3.

   --cache=DIR          unpacked papers directory (default /home/taylor/.cache/lisptex-tmp/arxiv)
   --manifest=FILE      default harness/arxiv/manifest.lisp
   --format=NAME        default lualatex
   --level=N            1, 2 or 3 (default 3)
   --passes=N           max passes for stable references (default 6)
   --timeout=SECONDS    per-pass timeout (default 120)
   --accept=VERDICT     identical, same-structure (default) or same-pixels
   --field=FIELD        only papers from FIELD; may be repeated
   --shard=I/N          only every Nth paper, starting at I
   --jobs=N             papers at a time (default 1)
   --self               compare reference with itself
   --reference-only     run reference only
   --subject=COMMAND    default $LISPTEX or build/lisptex
   --no-cache, --refresh, --pictures=DIR
   --summary=FILE       JSON output (default build/arxiv-summary.json)
   --quiet              suppress per-paper diff reports
   --full               do not truncate diffs
   --keep               keep run directories
   --list               list selected papers and exit
")

(defun parse-args (arguments)
  (let ((opts (list :cache *default-cache*
                    :manifest (merge-pathnames "manifest.lisp" *arxiv-directory*)
                    :format "lualatex"
                    :level 3
                    :passes 6
                    :timeout 120
                    :accept :same-structure
                    :jobs 1
                    :mode "compare"
                    :ref-cache :use
                    :limit 40
                    :summary (merge-pathnames "build/arxiv-summary.json" *repo-root*)))
        (fields '())
        (ids '()))
    (dolist (arg arguments)
      (if (not (uiop:string-prefix-p "--" arg))
          (push arg ids)
          (let* ((eq-pos (position #\= arg))
                 (name (subseq arg 2 eq-pos))
                 (val (if eq-pos (subseq arg (1+ eq-pos)) "")))
            (flet ((is (x) (string= name x))
                   (put (k v) (setf (getf opts k) v)))
              (cond ((is "cache") (put :cache val))
                    ((is "manifest") (put :manifest (merge-pathnames (uiop:parse-native-namestring val)
                                                                     (uiop:getcwd))))
                    ((is "format") (put :format val))
                    ((is "level") (put :level (lisptex.harness::parse-number name val '(1 2 3))))
                    ((is "passes") (put :passes (lisptex.harness::parse-number name val nil)))
                    ((is "timeout") (put :timeout (lisptex.harness::parse-number name val nil)))
                    ((is "accept") (put :accept (lisptex.harness::parse-verdict val)))
                    ((is "field") (push (string-downcase val) fields))
                    ((is "shard") (put :shard (lisptex.harness::parse-shard val)))
                    ((is "jobs") (put :jobs (lisptex.harness::parse-number name val nil)))
                    ((is "self") (put :mode "self"))
                    ((is "reference-only") (put :mode "reference-only"))
                    ((is "subject") (put :subject val))
                    ((is "no-cache") (put :ref-cache nil))
                    ((is "refresh") (put :ref-cache :refresh))
                    ((is "pictures") (setf lisptex.harness:*picture-directory*
                                           (lisptex.harness::picture-directory val)))
                    ((is "summary") (put :summary (merge-pathnames (uiop:parse-native-namestring val)
                                                                   (uiop:getcwd))))
                    ((is "quiet") (put :quiet t))
                    ((is "full") (put :limit nil))
                    ((is "keep") (put :keep t))
                    ((is "list") (put :list t))
                    (t (lisptex.harness::usage-error "unknown option ~A" arg)))))))
    (list* :fields (nreverse fields) :ids (nreverse ids) opts)))

(defun select-papers (papers fields ids shard)
  (let ((selected (remove-if-not
                   (lambda (p)
                     (and (or (null fields) (member (paper-field p) fields :test #'string=))
                          (or (null ids) (some (lambda (id) (search id (paper-id p))) ids))))
                   papers)))
    (if shard
        (loop for p in selected
              for idx from 0
              when (= (1- (car shard)) (mod idx (cdr shard))) collect p)
        selected)))

(defun main ()
  (let ((arguments (uiop:command-line-arguments)))
    (when (member "--help" arguments :test #'string=)
      (write-string *usage*)
      (uiop:quit 0))
    (unless (uiop:getenvp "LISPTEX_REF_CACHE")
      (setf lisptex.harness:*cache-directory* *default-ref-cache*))
    (unless (uiop:getenvp "LISPTEX_REF_CACHE_MIB")
      (setf lisptex.harness:*cache-limit* (* 1024 1048576)))
    (handler-case
        (let* ((opts (parse-args arguments))
               (papers (select-papers (read-manifest (getf opts :manifest))
                                      (getf opts :fields) (getf opts :ids) (getf opts :shard))))
          (cond ((null papers)
                 (lisptex.harness::usage-error "no papers matched"))
                ((getf opts :list)
                 (dolist (p papers)
                   (format t "~A ~A ~D ~A ~A~%" (paper-id p) (paper-field p)
                           (paper-year p) (paper-main p) (paper-sha256 p)))
                 (uiop:quit 0))
                (t
                 (let* ((mode (getf opts :mode))
                        (self-p (string= mode "self"))
                        (ref-only-p (string= mode "reference-only"))
                        (format-name (getf opts :format))
                        (format-obj (or (lisptex.harness:find-document-format format-name)
                                        (lisptex.harness::usage-error "unknown format ~A" format-name)))
                        (reference (lisptex.harness:reference-engine))
                        (subject (cond (ref-only-p nil)
                                       (self-p (lisptex.harness::rename-engine reference "itself"))
                                       (t
                                        (prepare-format format-name (getf opts :subject))
                                        (lisptex.harness:subject-engine (getf opts :subject)))))
                        (ref-cache (if self-p nil (getf opts :ref-cache)))
                        (accept (if self-p :identical (getf opts :accept)))
                        (quiet (getf opts :quiet))
                        (outcomes '()))
                   (format t "~14A ~7A ~4A  ~7A ~3A ~4A  ~14A ~4A ~4A  ~6A ~6A~%"
                           "paper" "field" "year" "lualat" "pas" "pgs" "verdict" "term" "log"
                           "ref s" "sub s")
                   (dolist (p papers)
                     (let ((o (evaluate-paper p
                                              :cache-dir (getf opts :cache)
                                              :format-obj format-obj
                                              :reference reference
                                              :subject subject
                                              :level (getf opts :level)
                                              :passes (getf opts :passes)
                                              :timeout (getf opts :timeout)
                                              :accept accept
                                              :ref-cache ref-cache
                                              :limit (getf opts :limit)
                                              :keep (getf opts :keep)
                                              :reference-only ref-only-p)))
                       (push o outcomes)
                       (write-row o)
                       (unless quiet (write-string (outcome-report o)))
                       (finish-output)))
                   (setf outcomes (nreverse outcomes))
                   (write-summary (getf opts :summary) outcomes mode (getf opts :level))
                   (let ((clean (count-if #'outcome-clean outcomes))
                         (identical (count-if #'outcome-identical-all outcomes)))
                     (format t "~D paper~:P, ~D clean (~D identical); summary in ~A~%"
                             (length outcomes) clean identical
                             (uiop:native-namestring (getf opts :summary)))
                     (finish-output)
                     (uiop:quit (if (= clean (length outcomes)) 0 1)))))))
      (lisptex.harness::usage-error (c)
        (format *error-output* "~A~2%~A" c *usage*)
        (uiop:quit 2))
      (error (c)
        (format *error-output* "arxiv harness error: ~A~%" c)
        (uiop:quit 2)))))

(main)
