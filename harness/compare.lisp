(in-package :lisptex.harness)

(defparameter *opaque-types* '("dvi" "pdf" "fmt" "gz")
  "Outputs whose presence is compared but whose bytes belong to parity levels 2 and 3.")

(defstruct divergence
  (artifact "" :type string)
  (kind :content :type (member :status :missing :extra :content))
  (script '() :type list))

(defstruct comparison
  (reference nil :type run)
  (subject nil :type run)
  (divergences '() :type list))

(defun clean-p (comparison)
  (null (comparison-divergences comparison)))

(defun file-type (name)
  (let ((dot (position #\. name :from-end t)))
    (if dot (subseq name (1+ dot)) "")))

(defun transcript-p (name)
  (string= name "main.log"))

(defun describe-status (run)
  (ecase (run-status run)
    (:exited (format nil "exit code ~D" (run-code run)))
    (:signaled (format nil "killed by signal ~D" (run-code run)))
    (:timeout "timed out")))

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

(defun comparable-lines (left right &key left-directory right-directory transcript)
  "The normalized lines of both texts. If a text was cut, both end where the shorter cut one does,
since masking can move the cut: a path or a banner may be longer on one side."
  (flet ((lines (text directory)
           (normalize text :directory directory :transcript transcript))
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

(defun text-divergence (artifact left right reference subject transcript)
  (multiple-value-bind (left right)
      (comparable-lines left right :left-directory (run-directory reference)
                                   :right-directory (run-directory subject)
                                   :transcript transcript)
    (unless (equal left right)
      (make-divergence :artifact artifact :kind :content :script (diff-lines left right)))))

(defun file-divergence (name reference subject)
  (let ((left (assoc name (run-files reference) :test #'string=))
        (right (assoc name (run-files subject) :test #'string=)))
    (cond ((null right) (make-divergence :artifact name :kind :missing))
          ((null left) (make-divergence :artifact name :kind :extra))
          ((member (file-type name) *opaque-types* :test #'string-equal) nil)
          (t (text-divergence name (cdr left) (cdr right) reference subject (transcript-p name))))))

(defun compare-runs (reference subject)
  (let ((names (sort (union (mapcar #'car (run-files reference)) (mapcar #'car (run-files subject))
                            :test #'string=)
                     #'string<)))
    (make-comparison
     :reference reference
     :subject subject
     :divergences (remove nil
                          (list* (status-divergence reference subject)
                                 (text-divergence "terminal"
                                                  (run-terminal reference) (run-terminal subject)
                                                  reference subject t)
                                 (mapcar (lambda (name) (file-divergence name reference subject))
                                         names))))))

(defun compare (source &rest options
                &key (reference (reference-engine)) (subject (subject-engine)) &allow-other-keys)
  "Run both engines on SOURCE and compare status, terminal, log and every file written.

SOURCE is a string, a list of lines or a pathname. Remaining OPTIONS:
  :LEVEL       1, or 2 to also compare shipped-out node lists through nodedump.lua
  :FORMAT      :INI (default), a format name, or NIL for the engine's default format
  :INTERACTION :NONSTOPMODE (default), :BATCHMODE, :SCROLLMODE or :ERRORSTOPMODE
  :STDIN       text supplied on standard input
  :INPUTS      alist of extra file names to contents, in the forms SOURCE accepts
  :ARGUMENTS   extra command line options
  :TIMEOUT     seconds before an engine is killed
  :KEEP        true to keep the run directories"
  (destructuring-bind (reference-run subject-run)
      (apply #'run-engines (list reference subject) source
             (uiop:remove-plist-keys '(:reference :subject) options))
    (compare-runs reference-run subject-run)))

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
      (dolist (divergence divergences)
        (ecase (divergence-kind divergence)
          (:missing (format stream "== ~A: written only by the reference~%"
                            (divergence-artifact divergence)))
          (:extra (format stream "== ~A: written only by the subject~%"
                          (divergence-artifact divergence)))
          ((:status :content)
           (format stream "== ~A~%" (divergence-artifact divergence))
           (write-unified (divergence-script divergence) stream :limit limit)))))))
