(in-package :lisptex.harness)

(defparameter *opaque-types* '("dvi" "pdf" "fmt" "gz")
  "Outputs whose presence is compared but whose bytes belong to parity levels 2 and 3.")

(defparameter *level-3-types* '("dvi" "pdf"))

(defstruct divergence
  (artifact "" :type string)
  (kind :content :type (member :status :missing :extra :content :binary))
  (script '() :type list))

(defstruct comparison
  (reference nil :type run)
  (subject nil :type run)
  (divergences '() :type list)
  (results '() :type list))

(defun clean-p (comparison)
  (null (comparison-divergences comparison)))

(defun file-type (name)
  (let ((dot (position #\. name :from-end t)))
    (if dot (subseq name (1+ dot)) "")))

(defun transcript-p (name &optional reference subject)
  (or (string= name "main.log")
      (uiop:string-suffix-p name "/main.log")
      (and reference (string= name (run-log-name reference)))
      (and subject (string= name (run-log-name subject)))))

(defun blg-file-p (name)
  (string-equal "blg" (file-type name)))

(defun describe-exit (status code)
  (ecase status
    (:exited (format nil "exit code ~D" code))
    (:signaled (format nil "killed by signal ~D" code))
    (:timeout "timed out")))

(defun describe-status (run)
  (describe-exit (run-status run) (run-code run)))

(defun status-divergence (reference subject)
  (let ((left (describe-status reference))
        (right (describe-status subject)))
    (unless (and (eq :exited (run-status reference))
                 (eq :exited (run-status subject))
                 (string= left right))
      (make-divergence :artifact "exit status" :kind :status
                       :script (replace-script (list left) (list right))))))

(defconstant +cut-margin+ 1000
  "What is ignored before a cut. NORMALIZE cannot mask a path, an address or a line that is cut in
two; none of them is this long.")

(defun comparable-lines (left right &key left-directory right-directory transcript biber-log tool-output)
  "The normalized lines of both texts. If a text was cut, both end where the shorter cut one does,
since masking can move the cut: a path or a banner may be longer on one side."
  (flet ((lines (text directory)
           (normalize text :directory directory :transcript transcript
                           :biber-log biber-log :tool-output tool-output))
         (uncut (text)
           (if (truncated-p text)
               (subseq text 0 (- (length text) (length *cut-marker*)))
               text)))
    (let ((cut-p (list (truncated-p left) (truncated-p right)))
          (lines (list (lines (uncut left) left-directory) (lines (uncut right) right-directory))))
      (if (notany #'identity cut-p)
          (values-list lines)
          (let* ((texts (mapcar #'join-lines lines))
                 (end (loop for text in texts
                            for cut in cut-p
                            when cut minimize (max 0 (- (length text) +cut-margin+)))))
            (flet ((prefix (text)
                     (append (split-lines (subseq text 0 (min end (length text))))
                             (list "<CUT>"))))
              (values (prefix (first texts)) (prefix (second texts)))))))))

(defun same-text-p (left right)
  "Whether two texts agree as far as they were kept."
  (multiple-value-call #'equal (comparable-lines left right)))

(defun directory-absent-p (text directory)
  (or (zerop (length directory))
      (let* ((slash (position #\/ directory :from-end t))
             (parent (and slash (position #\/ directory :end slash :from-end t)))
             (tail (if parent (subseq directory (1+ parent)) directory))
             (head (subseq directory 0 (min 12 (length directory)))))
        (and (not (search head text))
             (not (search tail text))))))

(defun text-divergence (artifact left right reference subject transcript &key biber-log tool-output)
  (when (and (not transcript) (string= left right)
             (directory-absent-p left (run-directory reference))
             (directory-absent-p right (run-directory subject)))
    (return-from text-divergence nil))
  (multiple-value-bind (left right)
      (comparable-lines left right :left-directory (run-directory reference)
                                   :right-directory (run-directory subject)
                                   :transcript transcript
                                   :biber-log biber-log
                                   :tool-output tool-output)
    (unless (equal left right)
      (make-divergence :artifact artifact :kind :content :script (diff-lines left right)))))

(defun synctex-file-p (name)
  (or (uiop:string-suffix-p name ".synctex.gz")
      (uiop:string-suffix-p name ".synctex")))

(defun gzip-octets-p (octets)
  (and (>= (length octets) 2)
       (= (aref octets 0) #x1F)
       (= (aref octets 1) #x8B)))

(defun mask-literal-directory (text directory)
  (let ((needle (and directory (string-right-trim "/" directory))))
    (if (or (null needle) (zerop (length needle)))
        text
        (let ((needle-len (length needle)))
          (with-output-to-string (output)
            (loop with position = 0
                  for match = (search needle text :start2 position)
                  while match
                  do (write-string text output :start position :end match)
                     (write-string "<WORKDIR>" output)
                     (setf position (+ match needle-len))
                  finally (write-string text output :start position)))))))

(defun read-synctex-octets (run name entry)
  (let ((path (and (plusp (length (run-location run))) (run-file-path run name))))
    (if (and path (uiop:file-exists-p path))
        (values (read-file-octets path) path)
        (values (sb-ext:string-to-octets (cdr entry) :external-format :latin-1) nil))))

(defun decompress-synctex (path)
  (handler-case (values (tool-text (list "gzip" "-dc" (uiop:native-namestring path))) nil)
    (tool-error (condition)
      (values nil (princ-to-string condition)))))

(defun synctex-divergence (name left-entry right-entry reference subject)
  (multiple-value-bind (left-raw left-path) (read-synctex-octets reference name left-entry)
    (multiple-value-bind (right-raw right-path) (read-synctex-octets subject name right-entry)
      (let ((left-gz (gzip-octets-p left-raw))
            (right-gz (gzip-octets-p right-raw)))
        (unless (eq left-gz right-gz)
          (return-from synctex-divergence
            (make-divergence
             :artifact name :kind :content
             :script (replace-script (list (if left-gz "gzip compressed" "uncompressed"))
                                     (list (if right-gz "gzip compressed" "uncompressed"))))))
        (let ((compressed (or left-gz (uiop:string-suffix-p name ".synctex.gz"))))
          (multiple-value-bind (left-text left-err)
              (if compressed
                  (if left-path
                      (decompress-synctex left-path)
                      (values nil "cannot decompress in-memory synctex"))
                  (values (octets-text left-raw) nil))
            (multiple-value-bind (right-text right-err)
                (if compressed
                    (if right-path
                        (decompress-synctex right-path)
                        (values nil "cannot decompress in-memory synctex"))
                    (values (octets-text right-raw) nil))
              (when (or left-err right-err)
                (return-from synctex-divergence
                  (make-divergence
                   :artifact name :kind :content
                   :script (replace-script (list (or left-err "decompressed ok"))
                                           (list (or right-err "decompressed ok"))))))
              (let ((left-masked (mask-literal-directory left-text (run-directory reference)))
                    (right-masked (mask-literal-directory right-text (run-directory subject))))
                (unless (string= left-masked right-masked)
                  (let ((left-lines (split-lines left-masked))
                        (right-lines (split-lines right-masked)))
                    (make-divergence
                     :artifact name :kind :content
                     :script (if (equal left-lines right-lines)
                                 (replace-script
                                  (list (format nil "~D octets (differs in line endings)"
                                                (length left-masked)))
                                  (list (format nil "~D octets (differs in line endings)"
                                                (length right-masked))))
                                 (diff-lines left-lines right-lines)))))))))))))

(defun file-divergence (name reference subject)
  (let ((left (assoc name (run-files reference) :test #'string=))
        (right (assoc name (run-files subject) :test #'string=)))
    (cond ((null right) (make-divergence :artifact name :kind :missing))
          ((null left) (make-divergence :artifact name :kind :extra))
          ((synctex-file-p name) (synctex-divergence name left right reference subject))
          ((member (file-type name) *opaque-types* :test #'string-equal) nil)
          (t (text-divergence name (cdr left) (cdr right) reference subject
                              (transcript-p name reference subject)
                              :biber-log (blg-file-p name))))))

(defun tool-run-key (tr)
  (cons (tool-run-pass tr) (tool-run-name tr)))

(defun tool-divergences (reference subject)
  (let ((left-runs (run-tool-runs reference))
        (right-runs (run-tool-runs subject))
        (keys '()))
    (dolist (tr left-runs)
      (pushnew (tool-run-key tr) keys :test #'equal))
    (dolist (tr right-runs)
      (pushnew (tool-run-key tr) keys :test #'equal))
    (setf keys (nreverse keys))
    (loop for key in keys
          for left = (find key left-runs :key #'tool-run-key :test #'equal)
          for right = (find key right-runs :key #'tool-run-key :test #'equal)
          for label = (format nil "tool pass ~D (~A)" (car key) (cdr key))
          append
          (cond
            ((null right) (list (make-divergence :artifact label :kind :missing)))
            ((null left) (list (make-divergence :artifact label :kind :extra)))
            (t
             (let ((status-diff
                     (let ((ls (describe-exit (tool-run-status left) (tool-run-code left)))
                           (rs (describe-exit (tool-run-status right) (tool-run-code right))))
                       (unless (and (eq :exited (tool-run-status left))
                                    (eq :exited (tool-run-status right))
                                    (string= ls rs))
                         (make-divergence :artifact (concatenate 'string label " exit status")
                                          :kind :status
                                          :script (replace-script (list ls) (list rs))))))
                   (output-diff
                     (text-divergence (concatenate 'string label " output")
                                      (tool-run-output left) (tool-run-output right)
                                      reference subject nil :tool-output t)))
               (remove nil (list status-diff output-diff))))))))

(defun binary-results (reference subject)
  (loop for (name) in (run-files reference)
        when (and (assoc name (run-files subject) :test #'string=)
                  (member (file-type name) *level-3-types* :test #'string-equal))
          collect (compare-binaries name (run-file-path reference name) (run-file-path subject name)
                                    :left-directory (run-directory reference)
                                    :right-directory (run-directory subject))))

(defun compare-runs (reference subject &key (level 1) (accept :same-structure))
  "Compare two runs. At level 3 their directories must still exist."
  (let ((comparison (compare-texts reference subject)))
    (when (= level 3)
      (let ((results (binary-results reference subject)))
        (setf (comparison-results comparison) results
              (comparison-divergences comparison)
              (append (comparison-divergences comparison)
                      (loop for result in results
                            unless (verdict-accepted-p (result-verdict result) accept)
                              collect (make-divergence :artifact (result-name result)
                                                       :kind :binary))))))
    comparison))

(defun compare-texts (reference subject)
  (let ((names (sort (union (mapcar #'car (run-files reference)) (mapcar #'car (run-files subject))
                            :test #'string=)
                     #'string<)))
    (make-comparison
     :reference reference
     :subject subject
     :divergences (remove nil
                          (append (list (status-divergence reference subject)
                                        (text-divergence "terminal"
                                                         (run-terminal reference) (run-terminal subject)
                                                         reference subject t))
                                  (tool-divergences reference subject)
                                  (mapcar (lambda (name) (file-divergence name reference subject))
                                          names))))))

(defun compare (source &rest options
                &key (reference (reference-engine)) (subject (subject-engine)) (level 1) (accept :same-structure)
                &allow-other-keys)
  "Run both engines on SOURCE and compare status, terminal, log and every file written.

SOURCE is a string, a list of lines or a pathname. Remaining OPTIONS:
  :LEVEL       1, 2 to also compare shipped-out node lists through nodedump.lua, or 3 to compare,
               besides what level 1 does, the PDF and DVI files
  :ACCEPT      the worst verdict on a PDF or DVI file that is no divergence: :IDENTICAL,
               :SAME-STRUCTURE (default) or :SAME-PIXELS
  :FORMAT      :INI (default), a format name, a DOCUMENT-FORMAT, or NIL for the engine's default
  :OUTPUT      :PDF or :DVI, or NIL for what the format and the document choose
  :PASSES      run each engine up to so many times until its auxiliary files are stable; default 1
  :CACHE       :USE to take the reference run from the cache if it is there, :REFRESH to replace it
  :INTERACTION :NONSTOPMODE (default), :BATCHMODE, :SCROLLMODE or :ERRORSTOPMODE
  :STDIN       text supplied on standard input
  :INPUTS      alist of extra file names to contents, in the forms SOURCE accepts
  :SEED        a number to give to \\setrandomseed before the document, which is not otherwise pinned
  :ENVIRONMENT extra \"NAME=value\" entries for the environment
  :ARGUMENTS   extra command line options
  :TIMEOUT     seconds before an engine is killed
  :KEEP        true to keep the run directories"
  (apply #'call-with-runs
         (lambda (runs)
           (compare-runs (first runs) (second runs) :level level :accept accept))
         (list reference subject) source
         (uiop:remove-plist-keys '(:reference :subject :accept) options)))

(defun cut-artifacts (comparison)
  "The names of the outputs of which only a part was compared."
  (let ((runs (list (comparison-reference comparison) (comparison-subject comparison))))
    (remove-duplicates
     (loop for run in runs
           when (truncated-p (run-terminal run)) collect "terminal"
           append (loop for (name . text) in (run-files run)
                        when (truncated-p text) collect name))
     :test #'string= :from-end t)))

(defun report-comparison (comparison &key (stream *standard-output*) (limit 60))
  "Write a readable account of COMPARISON to STREAM."
  (flet ((label (run) (format nil "~{~A~^ ~}" (engine-command (run-by run)))))
    (let ((divergences (comparison-divergences comparison)))
      (if (null divergences)
          (format stream "clean: ~A, terminal~{, ~A~} agree~%"
                  (describe-status (comparison-reference comparison))
                  (mapcar #'car (run-files (comparison-reference comparison))))
          (format stream "DIVERGED: ~{~A~^, ~}~%--- ~A~%+++ ~A~%"
                  (mapcar #'divergence-artifact divergences)
                  (label (comparison-reference comparison))
                  (label (comparison-subject comparison))))
      (format stream "~@[only the start was compared, the rest was cut: ~{~A~^, ~}~%~]"
              (cut-artifacts comparison))
      (dolist (result (comparison-results comparison))
        (report-result result :stream stream :limit limit))
      (dolist (divergence divergences)
        (ecase (divergence-kind divergence)
          (:binary)
          (:missing (format stream "== ~A: written only by the reference~%"
                            (divergence-artifact divergence)))
          (:extra (format stream "== ~A: written only by the subject~%"
                          (divergence-artifact divergence)))
          ((:status :content)
           (format stream "== ~A~%" (divergence-artifact divergence))
           (write-unified (divergence-script divergence) stream :limit limit)))))))
