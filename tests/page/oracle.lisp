(in-package :lisptex.page.tests)

;;; The same cases in LuaTeX: the items as TeX source, an output routine that shows what the
;;; builder handed over, and the transcript between two markers.

(defparameter *reference-seconds* (trials "LISPTEX_PAGE_REFERENCE_SECONDS" "60"))
(defparameter *reference-kilobytes* 2000000)
(defparameter *transcript-kilobytes* 20000
  "The limit on what LuaTeX may write, so that a loop cannot fill the disk or our heap.")

(defun run-reference (source)
  "The transcript of LuaTeX run on SOURCE in a scratch directory, or NIL if it wrote none, and the
exit status, which is 137 after a timeout: KILL goes to the process group, timeout included."
  (with-scratch (directory)
    (let ((log (merge-pathnames "oracle.log" directory)))
      (write-octet-text source (merge-pathnames "oracle.tex" directory))
      (let ((status (nth-value
                     2 (uiop:run-program
                        (list "bash" "-c"
                              (format nil "ulimit -v ~d; ulimit -f ~d; exec timeout -s KILL ~d ~a ~
                                           --ini --interaction=batchmode oracle.tex"
                                      *reference-kilobytes* *transcript-kilobytes*
                                      *reference-seconds* (namestring (luatex-path))))
                        :directory directory :output nil :error-output nil
                        :ignore-error-status t))))
        (values (and (/= status 137) (probe-file log) (read-octet-text log)) status)))))

(defun item-source (item)
  (case (first item)
    (:insert
     (destructuring-bind (class cost split-top-skip split-max-depth items) (rest item)
       (format nil "\\insert~d{\\floatingpenalty=~d \\splittopskip=~a \\splitmaxdepth=~dsp ~a}"
               class cost (glue-source split-top-skip) split-max-depth (simple-sources items))))
    (:vsplit
     (destructuring-bind (height mode items back) (rest item)
       (format nil "\\setbox1\\vbox{~a}\\setbox2\\vsplit1 ~a ~dsp \\showbox1 \\showbox2 ~
                    \\ifnum\\savingvdiscards>0 \\setbox3\\vbox{\\splitdiscards}\\showbox3 \\fi~
                    \\immediate\\write-1{@S ~a}~:[~;\\prevdepth=~dsp \\box2 ~]"
               (simple-sources items) (if (eq mode :exactly) "to" "upto") height
               (marks-source "splitfirstmarks" "splitbotmarks") back +ignore-depth+)))
    (:set
     (destructuring-bind (name value) (rest item)
       (if (consp name)
           (format nil "\\~(~a~)~d=~d~:[~;sp~] " (first name) (second name) value
                   (eq (first name) :dimen))
           (format nil "\\~a=~d~:[sp~;~] " (remove #\- (string-downcase name)) value
                   (eq name :holding-inserts)))))
    (:fill (format nil "\\setbox~d\\hbox{}" (second item)))
    (:status
     (format nil "\\edef\\last{\\the\\lastpenalty:\\the\\lastkern:\\the\\lastskip}~
                  \\immediate\\write-1{@T ~a:\\the\\insertpenalties:\\the\\deadcycles:~
                  \\the\\outputpenalty:\\last}"
             (page-dimens-source)))
    (t (simple-source item))))

(defun marks-source (&rest primitives)
  (format nil "~{~a~^:~}"
          (loop for class in *mark-classes*
                append (loop for primitive in primitives
                             collect (format nil "\\~a~d " primitive class)))))

(defun page-dimens-source ()
  (format nil "~{\\the\\~a~^:~}"
          '("pagegoal" "pagetotal" "pagestretch" "pagefilstretch" "pagefillstretch"
            "pagefilllstretch" "pageshrink" "pagedepth")))

(defun void-source (classes)
  (format nil "~{\\setbox0\\box~d ~}" classes))

(defun output-source (case)
  (let ((classes (case-classes case)))
    (destructuring-bind (kind &rest arguments) (getf case :output)
      (if (eq kind :none)
          ""
          (format nil "\\output={\\showbox255 ~{\\showbox~d ~}~
                       \\ifnum\\savingvdiscards>0 \\setbox3\\vbox{\\pagediscards}\\showbox3 \\fi~
                       \\immediate\\write-1{@O ~a:\\the\\outputpenalty:\\the\\insertpenalties:~
                       \\the\\deadcycles:~a}~a}~%"
                  classes
                  (marks-source "topmarks" "firstmarks" "botmarks")
                  (page-dimens-source)
                  (ecase kind
                    (:consume
                     (destructuring-bind (void-inserts reset-cycles) arguments
                       (format nil "\\setbox0\\box255 ~a~:[~;\\global\\deadcycles=0 ~]"
                               (if void-inserts (void-source classes) "") reset-cycles)))
                    (:reinsert
                     (destructuring-bind (times vsize void-inserts) arguments
                       (format nil "\\ifnum\\count1<~d \\global\\advance\\count1 by 1 ~
                                    \\global\\vsize=~dsp \\unvbox255 \\penalty\\outputpenalty ~
                                    \\else\\setbox0\\box255 \\global\\deadcycles=0 \\fi ~a"
                               times vsize (if void-inserts (void-source classes) ""))))))))))

(defparameter *reserve-node-memory*
  "\\directlua{
local kept = {}
for _, kind in ipairs{'hlist', 'rule', 'ins', 'mark', 'glue', 'kern', 'penalty', 'glue_spec',
                      'temp', 'page_insert'} do
  for i = 1, 2000 do kept[rawlen(kept) + 1] = node.new(kind) end
end
for _, n in ipairs(kept) do node.free(n) end}"
  "Leaves LuaTeX with free nodes of every size a case needs. It starts with 500 words of node memory
and moves the block when it grows. If that happens while fire_up prunes the rest of a split
insertion, the insertion keeps its old list, and LuaTeX goes on with wrong pages or loops.")

(defun case-source (case)
  (with-output-to-string (s)
    (format s "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 \\newlinechar=-1~%")
    (format s "~a~%" *reserve-node-memory*)
    (format s "\\directlua{tex.enableprimitives('',tex.extraprimitives()) ~
               callback.register('start_page_number', function() end) ~
               callback.register('stop_page_number', function() end)}~%")
    (format s "\\showboxdepth=100 \\showboxbreadth=1000 \\tracingpages=1 \\tracingoutput=1~%")
    (format s "\\vbadness=10000 \\hbadness=10000 \\vfuzz=~dsp \\boxmaxdepth=~:*~dsp~%"
            arith:+max-dimen+)
    (format s "\\vsize=~dsp \\maxdepth=~dsp \\splitmaxdepth=~dsp~%"
            (getf case :vsize) (getf case :max-depth) (getf case :split-max-depth))
    (format s "\\topskip=~a \\splittopskip=~a~%"
            (glue-source (getf case :top-skip)) (glue-source (getf case :split-top-skip)))
    (format s "\\holdinginserts=~d \\savingvdiscards=~d \\maxdeadcycles=~d~%"
            (getf case :holding-inserts) (getf case :saving-vdiscards)
            (getf case :max-dead-cycles))
    (loop for (class count dimen skip) in (getf case :classes)
          do (format s "\\count~d=~d \\dimen~d=~dsp \\skip~d=~a~%"
                     class count class dimen class (glue-source skip)))
    (write-string (output-source case) s)
    (format s "\\immediate\\write-1{@START}~%")
    (dolist (item (getf case :items))
      (format s "~a~%" (item-source item)))
    (format s "\\immediate\\write-1{@END}~%\\end~%")))

(defun split-lines (text)
  (uiop:split-string text :separator '(#\Newline)))

(defun context-bottom-p (line)
  "The line of an error's context that quotes the input file."
  (and (> (length line) 2) (string= "l." line :end2 2) (digit-char-p (char line 2))))

(defun without-error-details (lines)
  "LINES without what follows the message of an error: its context, help and closing empty
line. The message itself stays, except for the OK of \\showbox."
  (let ((kept '()))
    (loop while lines
          do (let ((line (pop lines)))
               (cond ((and (> (length line) 1) (string= "! " line :end2 2))
                      (unless (string= line "! OK.") (push line kept))
                      (loop while (and lines (not (context-bottom-p (first lines))))
                            do (pop lines))
                      (pop lines)
                      (pop lines)
                      (loop while lines until (string= (pop lines) "")))
                     (t (push line kept)))))
    (nreverse kept)))

(defun between-markers (log)
  (let* ((start (search (format nil "@START~%") log))
         (end (and start (search (format nil "@END~%") log :start2 start))))
    (and end (subseq log (+ start 7) end))))

(defun reference-log (case)
  "What LuaTeX writes for CASE between the markers, or NIL if the run failed, and its status."
  (multiple-value-bind (log status) (run-reference (case-source case))
    (let ((text (and log (between-markers log))))
      (values (and text
                   (format nil "~{~a~%~}" (without-error-details (butlast (split-lines text)))))
              status))))

(defun luatex-difference (case)
  (multiple-value-bind (theirs status) (reference-log case)
    (if (null theirs)
        (list :case case :inconclusive :luatex :status status)
        (let ((ours (with-deadline (*case-seconds* case :lisptex) (run-case case))))
          (cond ((listp ours) ours)
                ((string/= ours theirs) (list :case case :luatex theirs :lisptex ours)))))))

(defun oracle-trials () (trials "LISPTEX_PAGE_ORACLE_TRIALS" "120"))

(defun check-against-luatex (make)
  (let ((*judge-seconds* (+ *case-seconds* *reference-seconds* 10)))
    (all-right #'luatex-difference make #'simpler-case (oracle-trials))))

(defun random-case-with-output (&rest outputs)
  (let ((case (random-case)))
    (setf (getf case :output) (apply #'pick outputs))
    case))

(p:define-test builder-decisions-agree-with-luatex
  (check-against-luatex (lambda () (random-case-with-output '(:none)))))

(p:define-test output-routine-material-agrees-with-luatex
  (check-against-luatex
   (lambda ()
     (random-case-with-output (list :consume (chance 0.7) (chance 0.8))
                              (list :consume t t)
                              (list :reinsert (between 1 3) (random-length 20 300)
                                    (chance 0.5))))))
