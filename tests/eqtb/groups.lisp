(in-package #:lisptex.eqtb.tests)

;;; Groups are opened in `luatex --ini' and by the same saves on our side, then
;;; \showgroups is compared. Nothing is closed: the report only describes open groups.

(define-test show-groups)

(defconstant +exactly+ 0)
(defconstant +additional+ 1)

(defstruct opener tex modes groups (push '()) (adjustable nil))

(defun spec (size &optional (level +additional+))
  (list +saved-boxspec+ level size))

(defun box-records (size level)
  (list (list +saved-boxcontext+ 0 0) (spec size level) (list +saved-boxdir+ 0 0)
        (list +saved-boxattr+ 0 0) (list +saved-boxpack+ 0 0)))

(defun math-records (&rest before)
  (append before (list (list +saved-textdir+ 0 0))))

(defparameter *vertical* '(:vertical :internal-vertical))
(defparameter *lists* '(:vertical :internal-vertical :horizontal :restricted-horizontal))
(defparameter *horizontal* '(:horizontal :restricted-horizontal))
(defparameter *formulas* '(:math :display-math))
(defparameter *anywhere* (append *lists* *formulas*))

(defun box-openers ()
  (loop for (tex modes) in `(("" ,*anywhere*)
                             ("\\setbox3=" ,*anywhere*)
                             ("\\global\\setbox3=" ,*anywhere*)
                             ("\\shipout" ,*anywhere*)
                             ("\\moveright 5pt" ,*vertical*)
                             ("\\raise 5pt" ,(append *horizontal* *formulas*)))
        append (loop for (box group mode) in `(("\\hbox" ,+hbox-group+ :restricted-horizontal)
                                               ("\\vbox" ,+vbox-group+ :internal-vertical)
                                               ("\\vtop" ,+vtop-group+ :internal-vertical))
                     append (loop for (keyword size level)
                                    in `(("" 0 ,+additional+)
                                         (" to 10pt" ,(* 10 +unity+) ,+exactly+)
                                         (" to -5pt" ,(* -5 +unity+) ,+exactly+)
                                         (" spread 2pt" ,(* 2 +unity+) ,+additional+))
                                  collect (make-opener
                                           :tex (format nil "~A~A~A{" tex box keyword)
                                           :modes modes
                                           :adjustable (find tex '("" "\\moveright 5pt" "\\raise 5pt")
                                                             :test #'string=)
                                           :groups (list (cons group (box-records size level)))
                                           :push (list (make-nest-level mode)))))))

(defun other-openers ()
  (flet ((opener (tex modes groups &rest push)
           (make-opener :tex tex :modes modes :groups groups :push push))
         (level (mode &optional left-p) (make-nest-level mode left-p)))
    (let ((align (list (list +align-group+ (spec 0)) (list +align-group+)))
          (text :restricted-horizontal)
          (inner :internal-vertical))
      (list
       (opener "{" *lists* (list (list +simple-group+)))
       (opener "{" *formulas* (list (cons +math-group+ (math-records))) (level :math))
       (opener "\\begingroup" *anywhere* (list (list +semi-simple-group+)))
       (make-opener :tex "\\noindent" :modes *vertical* :push (list (level :horizontal)))
       (opener "$" *vertical* (list (cons +math-shift-group+ (math-records)))
               (level :horizontal) (level :math))
       (opener "$" *horizontal* (list (cons +math-shift-group+ (math-records))) (level :math))
       (opener "$$" *vertical* (list (cons +math-shift-group+ (math-records)))
               (level :display-math))
       (opener "\\eqno" '(:display-math)
               (list (cons +math-shift-group+ (math-records (list +saved-eqno+ 0 0))))
               (level :math))
       (opener "\\leqno" '(:display-math)
               (list (cons +math-shift-group+ (math-records (list +saved-eqno+ 0 1))))
               (level :math))
       (opener "\\halign{#\\cr" *vertical* align (level inner) (level text) (level text))
       (opener "\\halign to 30pt{#\\cr\\noalign{" *vertical*
               (list (list +align-group+ (spec (* 30 +unity+) +exactly+))
                     (list +align-group+) (list +no-align-group+))
               (level inner))
       (opener "\\valign spread 3pt{#\\cr" *horizontal*
               (list (list +align-group+ (spec (* 3 +unity+))) (list +align-group+))
               (level text) (level inner) (level inner))
       (opener "\\insert7{" *lists* (list (list +insert-group+ (list +saved-insert+ 0 7)))
               (level inner))
       (opener "\\vadjust{" *horizontal*
               (list (list +insert-group+ (list +saved-adjust+ 0 0))) (level inner))
       (opener "\\vadjust pre{" *horizontal*
               (list (list +insert-group+ (list +saved-adjust+ 0 1))) (level inner))
       (opener "\\discretionary{" *horizontal*
               (list (list +disc-group+ (list +saved-disc+ 0 0))) (level text))
       (opener "\\discretionary{}{" *horizontal*
               (list (list +disc-group+ (list +saved-disc+ 0 1))) (level text))
       (opener "\\discretionary{}{}{" *horizontal*
               (list (list +disc-group+ (list +saved-disc+ 0 2))) (level text))
       (opener "\\vcenter to 4pt{" *formulas*
               (list (list +vcenter-group+ (spec (* 4 +unity+) +exactly+))) (level inner))
       (opener "\\mathchoice{" *formulas*
               (list (cons +math-choice-group+ (math-records (list +saved-choices+ 0 0))))
               (level :math))
       (opener "\\mathchoice{}{}{}{" *formulas*
               (list (cons +math-choice-group+ (math-records (list +saved-choices+ 0 3))))
               (level :math))
       (opener "\\left." *formulas* (list (cons +math-left-group+ (math-records)))
               (level :math t))
       (opener "\\left.\\middle." *formulas* (list (cons +math-left-group+ (math-records)))
               (level :math))))))

(defparameter *openers* (coerce (append (box-openers) (other-openers)) 'simple-vector))

(defun open-group (eqtb group records line)
  (loop for (type level value) in records
        for offset from 0
        do (set-saved-record eqtb offset type level value))
  (incf (save-ptr eqtb) (length records))
  (setf (line (eqtb-host eqtb)) line)
  (new-save-level eqtb group))

(defun run-openers (choices)
  "Open one group per element of CHOICES, which picks among the openers valid in the
current mode. Returns the TeX lines and our report."
  (let ((eqtb (fresh-eqtb))
        (nest (list (make-nest-level :vertical)))
        (lines '()))
    (loop for choice in choices
          for line from 2
          do (let* ((mode (nest-level-mode (first nest)))
                    (valid (remove-if-not (lambda (opener) (member mode (opener-modes opener)))
                                          *openers*))
                    (opener (svref valid (mod choice (length valid)))))
               (push (opener-tex opener) lines)
               (loop for (group . records) in (opener-groups opener)
                     do (open-group eqtb
                                    (if (and (= group +hbox-group+)
                                             (opener-adjustable opener)
                                             (member mode *vertical*))
                                        +adjusted-hbox-group+
                                        group)
                                    records line))
               (dolist (level (opener-push opener))
                 (push level nest))))
    (values (nreverse lines)
            (with-output-to-string (stream)
              (write-save-groups eqtb (coerce (reverse nest) 'simple-vector) stream)))))

(defun luatex-groups (lines)
  (let* ((log (luatex-log
               (format nil "~A\\catcode`\\#=6 \\catcode`\\$=3 \\tracingonline0~%~
                            ~{~A~%~}\\showgroups~%\\end~%"
                       *preamble* lines)))
         (from (member-if (lambda (line) (eql 0 (search "### " line))) log))
         (to (position-if (lambda (line) (eql 0 (search "### bottom level" line))) from)))
    (and to (subseq from 0 (1+ to)))))

(defun same-report-line-p (ours theirs)
  "Equal, or ours names \\eqno or \\leqno where LuaTeX prints a node address as one."
  (or (string= ours theirs)
      (let ((unknown (search "[unknown command code! (" theirs))
            (name (or (search "\\eqno" ours) (search "\\leqno" ours))))
        (and unknown name (string= ours theirs :end1 name :end2 unknown)))))

(defun groups-like-luatex-p (choices)
  (multiple-value-bind (lines report) (run-openers choices)
    (let ((ours (rest (uiop:split-string report :separator '(#\Newline))))
          (theirs (luatex-groups lines)))
      (or (and (= (length ours) (length theirs))
               (every #'same-report-line-p ours theirs))
          (progn (format *debug-io* "~&~{~A~%~}ours:~%~{~A~%~}theirs:~%~{~A~%~}" lines ours theirs)
                 nil)))))

(define-test "every opener shows as in luatex"
  :parent show-groups
  (if (luatex-available-p)
      (loop for mode-path in '(() ("\\noindent") ("\\hbox{") ("$") ("$$"))
            do (let ((prefix (loop for tex in mode-path
                                   collect (position tex (remove-if-not
                                                          (lambda (opener)
                                                            (member :vertical (opener-modes opener)))
                                                          *openers*)
                                                     :key #'opener-tex :test #'string=)))
                     (mode (cond ((null mode-path) :vertical)
                                 ((string= (first mode-path) "\\noindent") :horizontal)
                                 ((string= (first mode-path) "\\hbox{") :restricted-horizontal)
                                 ((string= (first mode-path) "$") :math)
                                 (t :display-math))))
                 (dotimes (index (count-if (lambda (opener) (member mode (opener-modes opener)))
                                           *openers*))
                   (true (groups-like-luatex-p (append prefix (list index)))
                         "~S ~D" mode-path index))))
      (skip "luatex is not on the path" (true nil))))

(define-test "random nests of groups show as in luatex"
  :parent show-groups
  (if (luatex-available-p)
      (check-property (generator (list (integer 0 1000) :max-length 9))
                      #'groups-like-luatex-p :trials 300)
      (skip "luatex is not on the path" (true nil))))

(defun mag-errors (log)
  (loop for (line next) on log
        when (eql 0 (search "! I" line))
          collect (if (eql (char line (1- (length line))) #\;)
                      (format nil "~A~%~A" line next)
                      line)))

(defclass error-host (recording-host)
  ((errors :initform '() :accessor errors)))

(defmethod host-error ((host error-host) message help)
  (declare (ignore help))
  (push (format nil "! ~A." message) (errors host)))

(defun mag-like-luatex-p (mags)
  (let ((eqtb (make-eqtb :host (make-instance 'error-host) :zero-glue (make-glue))))
    (dolist (mag mags)
      (setf (int-par eqtb +mag-code+) mag)
      (prepare-magnification eqtb))
    (let* ((log (luatex-log
                 (format nil "~A~%~{\\mag=~D \\dimen0=1truein\\relax~%~}~
                              \\directlua{texio.write_nl('log','P '..tex.mag)}~%\\end~%"
                         *preamble* mags)))
           (mag (find-if (lambda (line) (eql 0 (search "P " line))) log)))
      (and (equal (reverse (errors (eqtb-host eqtb))) (mag-errors log))
           (eql (int-par eqtb +mag-code+) (parse-integer mag :start 2 :junk-allowed t))))))

(define-test "prepare_mag corrects \\mag as luatex does"
  :parent show-groups
  (if (luatex-available-p)
      (check-property (generator (list (or (integer -5 40000) (or 0 1 1000 2000 32768 32769))
                                       :min-length 1 :max-length 6))
                      #'mag-like-luatex-p :trials 100)
      (skip "luatex is not on the path" (true nil))))

(define-test "the first magnification fixes the true inch"
  :parent show-groups
  (let ((eqtb (fresh-eqtb)))
    (setf (int-par eqtb +mag-code+) 2000)
    (prepare-magnification eqtb)
    (is = 2368143 (true-inch eqtb))))

;;; Traces replayed with LuaTeX's line breaking, as a printer would, against a transcript
;;; that keeps the default max_print_line of 79.

(defconstant +max-print-line+ 79)

(defclass transcript-host (recording-host)
  ((output :initform (make-string-output-stream) :reader output)
   (column :initform 0 :accessor column)))

(defun end-line (host)
  (terpri (output host))
  (setf (column host) 0))

(defun put-char (host char kind)
  "tprint tests the column before counting a character and print_char after it, so a
line filled by tprint holds one more."
  (let ((width (cond ((< (char-code char) #x80) 1)
                     ((< (char-code char) #x800) 2)
                     ((< (char-code char) #x10000) 3)
                     (t 4))))
    (when (and (> width 1) (>= (+ (column host) width) +max-print-line+))
      (end-line host))
    (write-char char (output host))
    (let ((before (column host)))
      (incf (column host) width)
      (when (if (eq kind :tprint)
                (= (+ before width -1) +max-print-line+)
                (= (column host) +max-print-line+))
        (end-line host)))))

(defmethod host-diagnostic-operations ((host transcript-host) operations fresh-line-p)
  (when (and fresh-line-p (plusp (column host)))
    (end-line host))
  (loop for (kind . argument) in operations
        do (ecase kind
             ((:print :tprint) (loop for char across argument do (put-char host char kind)))
             (:code (put-char host (code-char argument) :print))
             (:newline (end-line host))
             (:fresh-line (when (plusp (column host)) (end-line host)))))
  ;; end_diagnostic
  (when (plusp (column host))
    (end-line host)))

;; show_token_list sends the arrow through tprint and the body through print.
(defmethod host-print-token-list ((host transcript-host) (value tokens) limit stream)
  (declare (ignore limit))
  (let ((text (tokens-text value)))
    (tprint-text (subseq text 0 2) stream)
    (write-string (subseq text 2) stream)))

(defun long-trace-lines (lines)
  (loop for line in lines
        collect (if (eql 0 (search "(./t.tex" line)) (subseq line 8) line)))

(defun unwrapped-luatex-log (source)
  "Like LUATEX-LOG but with the engine's own line length."
  (let ((directory (uiop:ensure-directory-pathname
                    (string-trim '(#\Newline)
                                 (uiop:run-program '("mktemp" "-d") :output :string)))))
    (unwind-protect
         (progn
           (with-open-file (out (merge-pathnames "t.tex" directory)
                                :direction :output :external-format :utf-8)
             (write-string source out))
           (uiop:run-program '("env" "max_print_line=79" "timeout" "60" "luatex" "--ini"
                               "--interaction=batchmode" "t.tex")
                             :directory directory :ignore-error-status t)
           (uiop:read-file-lines (merge-pathnames "t.log" directory) :external-format :utf-8))
      (uiop:delete-directory-tree directory :validate t))))

(defun long-name (spec)
  "A control sequence name long enough to push a trace past the line length."
  (destructuring-bind (length letter) spec
    (format nil "~v@{~A~:*~}" length (string letter))))

(def-generator long-trace-program ()
  (generator
   (list (tuple (or :count :dimen :skip :macro :chardef :umathcode)
                (tuple (integer 30 90) (or #\a #\b #\é #\€))
                (integer 0 16000)
                (or nil t))
         :min-length 1 :max-length 8)))

(defun run-long (operations eqtb stream)
  "Assignments to long-named control sequences and to registers, inside one group."
  (loop for (kind name-spec n global) in operations
        for name = (long-name name-spec)
        for globalp = (resolve-global eqtb global)
        do (when global (write-string "\\global" stream))
           (flet ((meaning (command value)
                    (let ((location (lookup-cs eqtb name t)))
                      (assign eqtb location +relax-cmd+ +too-big-char+ globalp)
                      (assign eqtb location command value globalp))))
             (ecase kind
               (:count
                (format stream "\\count~D=~D\\relax~%" (mod n 65536) (* n 12345))
                (assign-word eqtb (+ +count-base+ (mod n 65536)) (* n 12345) globalp))
               (:dimen
                (format stream "\\dimen~D=~Dsp\\relax~%" (mod n 65536) (* n 12345))
                (assign-word eqtb (+ +scaled-base+ (mod n 65536)) (* n 12345) globalp))
               (:skip
                (format stream "\\skip~D=~Dpt plus ~Dfil minus ~Dpt\\relax~%" (mod n 65536) n n n)
                (assign eqtb (+ +skip-base+ (mod n 65536)) +glue-ref-cmd+
                        (make-glue :width (* n +unity+) :stretch (* n +unity+) :stretch-order :fil
                                   :shrink (* n +unity+))
                        globalp))
               (:macro
                (format stream "\\def\\~A{~D}~%" name n)
                (assign eqtb (lookup-cs eqtb name t) +call-cmd+
                        (make-tokens :text (format nil "->~D" n)) globalp))
               (:chardef
                (format stream "\\chardef\\~A=~D\\relax~%" name n)
                (meaning +char-given-cmd+ n))
               (:umathcode
                (format stream "\\Umathcode~D=7 ~D ~D\\relax~%" n (mod n 256) n)
                (set-math-code eqtb n 7 (mod n 256) n globalp))))))

(defun long-traces-like-luatex-p (program)
  (let* ((eqtb (make-eqtb :host (make-instance 'transcript-host) :zero-glue (make-glue)))
         (host (eqtb-host eqtb))
         (body (with-output-to-string (stream)
                 (setf (int-par eqtb +tracing-assigns-code+) 2
                       (int-par eqtb +tracing-restores-code+) 2
                       (line host) 3)
                 (dolist (char '(#\é #\€))
                   (set-cat-code eqtb (char-code char) +letter-cmd+ t))
                 (new-save-level eqtb +simple-group+)
                 (eq-word-define eqtb (+ +int-base+ +no-local-whatsits-code+) 0)
                 (eq-word-define eqtb (+ +int-base+ +no-local-dirs-code+) 0)
                 (run-long program eqtb stream)
                 (unsave eqtb)))
         (theirs (long-trace-lines
                  (unwrapped-luatex-log
                   (format nil "~A~%\\catcode`é=11 \\catcode`€=11 \\tracingrestores2 \\tracingassigns2~%{~A}~%\\end~%"
                           *preamble* body))))
         (ours (uiop:split-string (string-right-trim '(#\Newline)
                                                     (get-output-stream-string (output host)))
                                  :separator '(#\Newline)))
         (start (position (first ours) theirs :test #'string=))
         (found (and start (subseq theirs start (min (length theirs) (+ start (length ours)))))))
    ;; The file's closing parenthesis follows the last trace.
    (when found
      (setf found (append (butlast found)
                          (list (string-right-trim ")" (car (last found)))))))
    (or (equal ours found)
        (progn (format *debug-io* "~&~A~%ours:~%~{~A~%~}theirs:~%~{~A~%~}" body ours theirs)
               nil))))

(define-test "traces longer than a line break as in luatex"
  :parent show-groups
  (if (luatex-available-p)
      (check-property (generator (long-trace-program)) #'long-traces-like-luatex-p :trials 150)
      (skip "luatex is not on the path" (true nil))))
