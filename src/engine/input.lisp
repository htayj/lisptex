(in-package #:lisptex.engine)

;;; The tokenizer's view of the engine.

(defun octets-to-name (octets start end)
  (declare (type octets octets) (type fixnum start end))
  (if (loop for i from start below end always (< (aref octets i) 128))
      (let ((name (make-string (- end start))))
        (loop for i from start below end
              for j from 0
              do (setf (schar name j) (code-char (aref octets i))))
        name)
      (coerce (tk:octets-to-string (subseq octets start end)) 'simple-string)))

(defmethod tk:cs-intern ((env environment) octets start end create)
  (tb:lookup-cs eqtb (octets-to-name octets start end) (and create t)))

(defmethod tk:cs-name ((env environment) cs)
  (let ((name (and (plusp cs) (tb:cs-text eqtb cs))))
    (and name (string-octets name))))

(defmethod tk:active-cs ((env environment) char create)
  (tb:lookup-active eqtb char (and create t)))

(defmethod tk:null-cs ((env environment)) +null-cs+)
(defmethod tk:par-cs ((env environment)) par-loc)

(defmethod tk:cs-meaning ((env environment) cs)
  (let ((value (equiv cs)))
    (values (eq-type cs) (if (typep value 'fixnum) value 0))))

(defmethod tk:env-catcodes ((env environment)) catcodes)
(defmethod tk:current-catcode-table ((env environment)) (int-par +cat-code-table-code+))
(defmethod tk:end-line-char ((env environment)) (int-par +end-line-char-code+))
(defmethod tk:escape-char ((env environment)) (int-par +escape-char-code+))
(defmethod tk:every-eof ((env environment)) (equiv +every-eof-loc+))

(defmethod tk:every-eof-started ((env environment) tokens)
  (when (> (int-par +tracing-macros-code+) 1)
    (trace-token-list tokens +token-every-eof-text+)))

(defmethod tk:file-ended ((env environment) kind)
  (declare (ignore kind))
  (when (zerop (int-par +suppress-outer-error-code+))
    (setf cur-cs 0)
    (check-outer-validity)))

(defmethod tk:tokenizer-error ((env environment) kind &rest arguments)
  (ecase kind
    (:invalid-character
     (setf deletions-allowed nil)
     (error-with "Text line contains an invalid character"
                 "A funny symbol that I can't read has just been input."
                 "Continue, and I'll forget that it ever happened.")
     (setf deletions-allowed t))
    (:invalid-utf8
     (setf deletions-allowed nil)
     (error-with "String contains an invalid utf-8 sequence"
                 "A funny symbol that I can't read has just been (re)read."
                 "Just continue, I'll change it to 0xFFFD.")
     (setf deletions-allowed t))
    (:six-hex-digits (error-with "^^^^^^ needs six hex digits"))
    (:six-hex-digits-end-of-input (error-with "^^^^^^ needs six hex digits, end of input"))
    (:four-hex-digits (error-with "^^^^ needs four hex digits"))
    (:four-hex-digits-end-of-input (error-with "^^^^ needs four hex digits, end of input"))
    (:input-stack-full (overflow "input stack size" (first arguments)))
    (:param-stack-full (overflow "parameter stack size" (first arguments)))
    (:interwoven-alignment-preambles
     (fatal-error "(interwoven alignment preambles are not allowed)"))))

;;; Line sources that tell the engine when a file level closes.

(defstruct (engine-source (:constructor make-engine-source (inner kind &optional stream)))
  inner
  kind
  stream)

(defun buf-size-overflow ()
  (format *error-output*
          "! Unable to read an entire line---bufsize=~D.~%Please increase buf_size in texmf.cnf.~%"
          (tk:input-buf-size in))
  (finish-output *error-output*)
  (pr:exit-run printer 1))

(defun check-buffer-overflow (wsize)
  (declare (type fixnum wsize))
  (let ((size (tk:input-buf-size in)))
    (when (>= wsize size)
      (let ((nsize (+ size (truncate size 5) 5)))
        (when (< nsize wsize)
          (setf nsize (+ wsize 5)))
        (setf (tk:input-buf-size in) nsize)))))

(defmethod tk:source-read-line ((source engine-source))
  (multiple-value-bind (octets length) (tk:source-read-line (engine-source-inner source))
    (cond ((and octets (eq (engine-source-kind source) :file))
           (let ((level (tk:current-level in)))
             (unless (lua-reader-p (engine-source-inner source))
               (when (and level (>= (1+ (+ (tk:level-start level) length)) (tk:input-buf-size in)))
                 (buf-size-overflow)))
             (multiple-value-bind (res len) (process-input-line octets length)
               (when level
                 (check-buffer-overflow (1+ (+ (tk:level-start level) len))))
               (values res len))))
          (octets
           (let ((level (tk:current-level in)))
             (when level
               (check-buffer-overflow (1+ (+ (tk:level-start level) length)))))
           (values octets length))
          (t (values nil 0)))))

(defmethod tk:source-last-line-p ((source engine-source))
  (tk:source-last-line-p (engine-source-inner source)))

(defmethod tk:source-close ((source engine-source))
  (let ((kind (engine-source-kind source)))
    (when (and (plusp (int-par +tracing-nesting-code+))
               (member kind '(:file :scantokens :traced-scantokens)))
      (let ((depth (file-level-depth)))
        (when (or (/= (aref grp-stack depth) (cur-boundary))
                  (not (eq (aref if-stack depth) cond-stack)))
          (file-warning depth))))
    (when (eq kind :file)
      (pr:report-stop-file printer :tex)
      (decf open-parens))
    (when (eq kind :traced-scantokens)
      (tprint ")")
      (decf open-parens))
    (when (and (plusp (int-par +tracing-scan-tokens-code+))
               (member kind '(:traced-scantokens :traced-scantextokens :scantextokens)))
      (when (or (eq kind :traced-scantokens) (eq kind :scantextokens)
                (eq kind :traced-scantextokens))
        (print-char 41)))
    (tk:source-close (engine-source-inner source))
    (when (engine-source-stream source)
      (close (engine-source-stream source)))))

(defstruct terminal-source
  (pending nil))

(defmethod tk:source-read-line ((source terminal-source))
  (let ((line (terminal-source-pending source)))
    (cond (line
           (setf (terminal-source-pending source) nil)
           (values line (length line)))
          (t
           (when (< selector +log-only+) (open-log-file))
           (cond ((> interaction +nonstop-mode+)
                  (let ((level (input-level 0)))
                    (when (<= (tk:level-limit level) (tk:level-start level))
                      (tprint-nl "(Please type a command or say `\\end')")))
                  (print-ln)
                  (let ((typed (prompt-input "*")))
                    (values typed (length typed))))
                 (t (fatal-error "*** (job aborted, no legal \\end found)")))))))

(defun file-level-depth ()
  "Index of the innermost file level, the key of the per-file nesting records."
  (or (loop with levels = (tk::input-levels in)
            for i of-type fixnum from (1- (tk:input-depth in)) downto 0
            when (level-file-p (svref levels i)) return i)
      0))

(defun note-file-level ()
  (let ((depth (1- (tk:input-depth in))))
    (when (>= depth (length if-stack))
      (adjust-array if-stack (* 2 (1+ depth)) :initial-element nil)
      (adjust-array grp-stack (* 2 (1+ depth)) :initial-element 0))
    (setf (aref if-stack depth) cond-stack
          (aref grp-stack depth) (cur-boundary))))

(defun file-warning (depth)
  (declare (ignorable depth))
  (let ((groups (loop with boundary = (cur-boundary)
                      with level = (cur-level)
                      with group = (cur-group)
                      until (or (= boundary (aref grp-stack depth)) (<= level 1))
                      collect (cons group level)
                      do (decf level)
                         (let ((position boundary))
                           (setf group (aref (tb::%save-levels eqtb) position)
                                 boundary (svref (tb::%save-values eqtb) position))))))
    (dolist (entry groups)
      (tprint-nl "Warning: end of file when ")
      (print-str (group-description (car entry) (1- (cdr entry))))
      (tprint " is incomplete")))
  (let ((stack cond-stack) (limit if-limit) (type cur-if) (line if-line))
    (loop until (eq stack (aref if-stack depth))
          while stack
          do (tprint-nl "Warning: end of file when ")
             (print-cmd-chr +if-test-cmd+ type)
             (when (= limit +fi-code+) (tprint-esc "else"))
             (print-if-line line)
             (tprint " is incomplete")
             (let ((record (pop stack)))
               (setf line (cond-line record)
                     type (cond-cur-if record)
                     limit (cond-limit record)))))
  (print-ln)
  (when (> (int-par +tracing-nesting-code+) 1) (show-context))
  (when (= history +spotless+) (setf history +warning-issued+)))

(defun group-description (group level)
  (if (= group +bottom-level+)
      "bottom level"
      (format nil "~A group (level ~D)" (svref tb::*group-names* group) level)))

;;; get_next and friends.

(defun resolve-outer-command (input from-list)
  "What get_next does with a control sequence whose command is outer_call or above."
  (cond ((= cur-cmd +dont-expand-cmd+)
         (let ((token (loop for token = (tk:take-raw-token input)
                            until token
                            do (tk:end-token-list input)
                            finally (return token))))
           (declare (type fixnum token))
           (setf cur-cs (- token +cs-token-flag+)
                 cur-cmd (eq-type cur-cs))
           (cond ((> cur-cmd +max-command-cmd+)
                  (setf cur-cmd +relax-cmd+
                        cur-chr +no-expand-flag+))
                 (t (setf cur-chr (equiv cur-cs))))))
        ((and (<= cur-cmd +end-template-cmd+)
              (zerop (the fixnum (int-par +suppress-outer-error-code+))))
         (check-outer-validity)
         ;; get_next_tokenlist takes cur_chr from equiv(cur_cs) after the check, and
         ;; the check has cleared cur_cs: the blank it leaves is character 0.
         (when (and from-list (= cur-cs 0))
           (setf cur-chr 0)))))

(defun get-next ()
  (declare (optimize speed))
  (let ((input in)
        (table eqtb)
        (cs 0)
        (cmd 0)
        (chr 0)
        (from-list nil))
    (declare (type tk:input input) (type tb:eqtb table) (type fixnum cs cmd))
    (loop
      (let ((level (tk:current-level input)))
        (cond ((null level)
               (fatal-error "*** (job aborted, no legal \\end found)"))
              ((/= (tk:level-state level) tk:+state-token-list+)
               (setf (tk:input-cur-cs input) 0)
               (when (if (eq (tk:level-kind level) :lua)
                         (lua-get-next-file input level)
                         (tk::get-next-file input level))
                 (setf cs (tk:input-cur-cs input)
                       cmd (tk:input-cur-cmd input)
                       chr (tk:input-cur-chr input))
                 (when (and (/= cs 0) (>= cmd +call-cmd+))
                   (setf chr (tb:equiv table cs)))
                 (return)))
              ((>= (tk:level-loc level) (tk:level-tend level))
               (tk:end-token-list input))
              (t
               (let* ((loc (tk:level-loc level))
                      (token (aref (tk:level-tokens level) loc)))
                 (setf (tk:level-loc level) (1+ loc))
                 (cond ((>= token +cs-token-flag+)
                        (setf cs (- token +cs-token-flag+)
                              cmd (tb:eq-type table cs)
                              chr (tb:equiv table cs)
                              from-list t)
                        (unless (or (typep chr 'fixnum) (>= cmd +call-cmd+))
                          (setf chr 0))
                        (return))
                       (t
                        (setf cmd (tk:token-cmd token)
                              chr (tk:token-chr token))
                        (case cmd
                          (#.tk:+cat-left-brace+ (incf (tk:input-align-state input)))
                          (#.tk:+cat-right-brace+ (decf (tk:input-align-state input))))
                        (unless (= cmd tk:+out-param-cmd+)
                          (return))
                        (tk:push-token-list
                         input
                         (svref (tk::input-params input)
                                (+ (tk::level-param-start level) (the fixnum chr) -1))
                         +token-parameter+))))))))
    (setf cur-cs cs
          cur-cmd cmd
          cur-chr chr)
    (when (and (/= cs 0) (>= cmd +outer-call-cmd+))
      (resolve-outer-command input from-list))
    (when (and (<= +tab-mark-cmd+ cur-cmd +car-ret-cmd+)
               (zerop (tk:input-align-state input)))
      (insert-vj-template)
      (get-next))))

(defun get-token ()
  (declare (optimize speed))
  (let ((input in))
    (setf (tk:input-no-new-cs input) nil)
    (get-next)
    (setf (tk:input-no-new-cs input) t)
    (setf cur-tok (if (zerop cur-cs)
                      (+ (ash cur-cmd 21) (the fixnum cur-chr))
                      (+ +cs-token-flag+ cur-cs)))))

(defmacro do-listed-tokens ((token index level) &body body)
  "Run BODY for the tokens left in LEVEL if it is a token list, up to a return, and leave the rest."
  (let ((tokens (gensym "TOKENS")) (end (gensym "END")))
    `(when (and ,level (= (tk:level-state ,level) tk:+state-token-list+))
       (let ((,tokens (tk:level-tokens ,level))
             (,index (tk:level-loc ,level))
             (,end (tk:level-tend ,level)))
         (declare (type tk:token-list ,tokens) (type (integer 0 #.(ash most-positive-fixnum -2))
                                                     ,index ,end))
         (loop while (< ,index ,end)
               do (let ((,token (aref ,tokens ,index))) ,@body)
                  (incf ,index))
         (setf (tk:level-loc ,level) ,index)))))

(defun move-plain-tokens (buffer &optional (delimiter -1))
  "Move the tokens up to a brace, a parameter, \\par, DELIMITER or anything else get-next or its
callers act on from the current token list to BUFFER, and return their number."
  (declare (type token-buffer buffer) (type fixnum delimiter) (optimize speed))
  (let* ((level (tk:current-level in))
         (table eqtb)
         (par par-token)
         (start (if level (tk:level-loc level) 0))
         (moved 0))
    (declare (type tb:eqtb table) (type fixnum par start moved))
    (do-listed-tokens (token index level)
      (when (or (= token delimiter)
                (if (>= token +cs-token-flag+)
                    (let ((command (tb:eq-type table (- token +cs-token-flag+))))
                      (or (= token par)
                          (<= +tab-mark-cmd+ command +mac-param-cmd+)
                          (>= command +outer-call-cmd+)))
                    (not (< +mac-param-cmd+ (tk:token-cmd token) tk:+cat-active+))))
        (return)))
    (when level
      (setf moved (- (tk:level-loc level) start))
      (when (plusp moved)
        (store-tokens buffer (tk:level-tokens level) start (tk:level-loc level))))
    moved))

(defun skip-plain-tokens ()
  "Skip tokens of the current token list that are nothing to pass-text."
  (declare (optimize speed))
  (let ((level (tk:current-level in))
        (input in)
        (table eqtb))
    (declare (type tk:input input) (type tb:eqtb table))
    (do-listed-tokens (token index level)
      (if (>= token +cs-token-flag+)
          (let ((command (tb:eq-type table (- token +cs-token-flag+))))
            (when (or (= command +fi-or-else-cmd+)
                      (= command +if-test-cmd+)
                      (<= +tab-mark-cmd+ command +car-ret-cmd+)
                      (>= command +outer-call-cmd+))
              (return)))
          (let ((command (tk:token-cmd token)))
            (cond ((= command tk:+cat-left-brace+) (incf (tk:input-align-state input)))
                  ((= command tk:+cat-right-brace+) (decf (tk:input-align-state input)))
                  ((or (<= +tab-mark-cmd+ command +car-ret-cmd+)
                       (>= command tk:+cat-active+))
                   (return))))))))

(defun back-input ()
  (tk:back-input in cur-tok))

(defun back-token (token)
  (tk:back-input in token))

(defun print-input-level ()
  (cond ((callback-function-p "input_level_string")
         (multiple-value-bind (ok results)
             (run-callback "input_level_string" (list (1- (tk:input-depth in))) "S")
           (let ((text (and ok (first results))))
             (if (and text (plusp (length text)))
                 (tprint-nl (c-string-octets text))
                 (when trace-extra-newline
                   (print-ln))))))
        (t
         (let ((m level-max))
           (cond ((/= m 0)
                  (let ((l (1- (tk:input-depth in)))
                        (c (if (> level-chr 0) level-chr 46)))
                    (cond ((> l m)
                           (tprint-nl "[")
                           (print-int (* (truncate l m) m))
                           (print-code 93)
                           (setf l (mod l m)))
                          (trace-extra-newline
                           (print-ln)))
                    (loop while (plusp l)
                          do (print-code c)
                             (decf l))))
                 (trace-extra-newline
                  (print-ln)))))))

(defun trace-token-list (tokens type)
  (begin-diagnostic)
  (print-input-level)
  (cond ((= type +token-mark-text+) (tprint-esc "mark"))
        ((= type +token-write-text+) (tprint-esc "write"))
        (t (print-cmd-chr +assign-toks-cmd+ (+ (- type +token-output-text+) +output-routine-loc+))))
  (tprint "->")
  (token-show tokens)
  (end-diagnostic nil))

(defun begin-token-list (tokens type)
  (when tokens
    (tk:push-token-list in tokens type)
    (when (and (>= type +token-output-text+) (> (int-par +tracing-macros-code+) 1))
      (trace-token-list tokens type))))

(defun back-list (tokens)
  (tk:push-token-list in tokens +token-backed-up+))

(defun ins-list (tokens)
  (tk:push-token-list in tokens +token-inserted+))

(defun token-vector (&rest tokens)
  (make-array (length tokens) :element-type '(unsigned-byte 32) :initial-contents tokens))

(defun cs-display-string (cs)
  "cs_to_string: the name with a backslash, whatever \\escapechar is."
  (if (or (= cs 0) (= cs +null-cs+))
      "\\csname\\endcsname"
      (let ((name (or (cs-name-string cs) "")))
        (if (tb:active-name-p name)
            (subseq name 1)
            (concatenate 'string "\\" name)))))

(defun check-outer-validity ()
  (when (/= scanner-status +status-normal+)
    (setf deletions-allowed nil)
    (when (/= cur-cs 0)
      (let ((level (top-level)))
        (when (or (null level)
                  (not (level-file-p level))
                  (< (level-iname level) 1)
                  (> (level-iname level) 17))
          (tk:push-token-list in (token-vector (+ +cs-token-flag+ cur-cs)) +token-backed-up+)))
      (setf cur-cmd +spacer-cmd+
            cur-chr 32))
    (cond
      ((> scanner-status +status-skipping+)
       (runaway)
       (let ((start (cond ((= cur-cs 0) "File ended")
                          (t (setf cur-cs 0) "Forbidden control sequence found")))
             (what "unknown")
             (tokens nil))
         (cond ((= scanner-status +status-defining+)
                (setf what "definition" tokens (token-vector (tok +right-brace-cmd+ #\}))))
               ((= scanner-status +status-matching+)
                (setf what "use" tokens (token-vector par-token)
                      long-state +outer-call-cmd+))
               ((= scanner-status +status-aligning+)
                (setf what "preamble"
                      tokens (token-vector (+ +cs-token-flag+ +frozen-cr+)
                                           (tok +right-brace-cmd+ #\}))
                      (tk:input-align-state in) -1000000))
               ((= scanner-status +status-absorbing+)
                (setf what "text" tokens (token-vector (tok +right-brace-cmd+ #\})))))
         (when tokens
           (tk:push-token-list in tokens +token-inserted+))
         (error-with (format nil "~A while scanning ~A of ~A" start what
                             (cs-display-string warning-index))
                     "I suspect you have forgotten a `}', causing me"
                     "to read past where you wanted me to stop."
                     "I'll try to recover; but if the error is serious,"
                     "you'd better type `E' or `X' now and fix your file.")))
      (t
       (let ((help-first (cond ((/= cur-cs 0)
                                (setf cur-cs 0)
                                "A forbidden control sequence occurred in skipped text.")
                               (t "The file ended while I was skipping conditional text.")))
             (name (octets-string (with-new-string () (print-cmd-chr +if-test-cmd+ cur-if)))))
         (setf cur-tok (+ +cs-token-flag+ +frozen-fi+))
         (back-input)
         (setf (tk:level-token-type (top-level)) +token-inserted+)
         (error-with (format nil "Incomplete ~A; all text was ignored after line ~D"
                             name skip-line)
                     help-first
                     "This kind of error happens when you say `\\if...' and forget"
                     "the matching `\\fi'. I've inserted a `\\fi'; this might work."))))
    (setf deletions-allowed t)))

;;; Files.

(defun native-path (name)
  (merge-pathnames (sb-ext:parse-native-namestring name)
                   (or work-directory *default-pathname-defaults*)))

(defun find-input-file (name)
  "The name LuaTeX would report for the input file NAME, or NIL when there is none."
  (let ((candidates (if (and (>= (length name) 4)
                             (string= ".tex" name :start2 (- (length name) 4)))
                        (list name (concatenate 'string name ".tex"))
                        (list (concatenate 'string name ".tex") name))))
    (dolist (candidate candidates)
      (let ((path (native-path candidate)))
        (when (and (plusp (length candidate))
                   (probe-file path)
                   (not (uiop:directory-pathname-p (probe-file path))))
          (return (if (or (uiop:string-prefix-p "/" candidate)
                          (uiop:string-prefix-p "./" candidate)
                          (uiop:string-prefix-p "../" candidate))
                      candidate
                      (concatenate 'string "./" candidate))))))))

(defun pack-file-name ()
  (concatenate 'string cur-area cur-name cur-ext))

(defun split-file-name (full)
  (let* ((slash (position #\/ full :from-end t))
         (area-end (if slash (1+ slash) 0))
         (dot (position #\. full :from-end t :start area-end)))
    (setf cur-area (subseq full 0 area-end)
          cur-name (subseq full area-end (or dot (length full)))
          cur-ext (if dot (subseq full dot) ""))))

(defun scan-file-name ()
  (setf name-in-progress t)
  (let ((bytes (make-array 32 :element-type 'octet :adjustable t :fill-pointer 0))
        (quoted nil))
    (loop do (get-x-token)
          while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
    (flet ((more-name (c)
             (cond ((and (= c 32) (not quoted)) nil)
                   ((= c 34) (setf quoted (not quoted)) t)
                   (t (vector-push-extend c bytes) t))))
      (loop
        (when (or (> cur-cmd +other-char-cmd+)
                  (not (integerp cur-chr))
                  (> cur-chr +biggest-char+))
          (back-input)
          (return))
        (when (and (= cur-chr 32) (not quoted))
          (let ((level (top-level)))
            (when (and level (level-file-p level)
                       (> (tk:level-loc level) (tk:level-limit level)))
              (return))))
        (if (> cur-chr 127)
            (unless (every #'more-name (tk:codes-to-octets (list cur-chr)))
              (return))
            (unless (more-name cur-chr)
              (return)))
        (get-x-token)))
    (split-file-name (octets-string (coerce bytes 'octets))))
  (setf name-in-progress nil))

(defun scan-file-name-toks ()
  (let ((save-status scanner-status)
        (save-def-ref def-ref))
    (split-file-name (octets-string (tokens-to-octets (scan-toks nil t))))
    (setf scanner-status save-status
          def-ref save-def-ref)))

(defun scan-file-name-any ()
  (loop do (get-x-token)
        while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
  (back-input)
  (if (/= cur-cmd +left-brace-cmd+)
      (scan-file-name)
      (scan-file-name-toks)))

(defun prompt-file-name (what extension)
  (print-err (format nil (if (string= what "input file name")
                             "I can't find file `~A'."
                             "I can't write on file `~A'.")
                     (pack-file-name)))
  (when (or (string= extension ".tex") (string= extension ""))
    (show-context))
  (when (string= what "input file name")
    (tprint-nl "(Press Enter to retry, or Control-D to exit)"))
  (tprint-nl "Please type another ")
  (tprint what)
  (when (< interaction +scroll-mode+)
    (fatal-error "*** (job aborted, file error in nonstop mode)"))
  (let ((typed (octets-string (prompt-input ": "))))
    (let ((saved cur-name))
      (split-file-name (string-trim " " typed))
      (when (string= cur-ext "") (setf cur-ext extension))
      (when (string= cur-name "") (setf cur-name saved)))
    (pack-file-name)))


(defun check-file-levels ()
  "The test of begin_file_reading: in_open counts the levels above the terminal that read lines."
  (let ((open (loop for i from 1 below (tk:input-depth in)
                    count (level-file-p (input-level i)))))
    (when (>= open max-in-open)
      (overflow "text input levels" max-in-open))
    (check-buffer-overflow (1+ (tk::input-first in)))))

(defun push-file-level (source kind iname &optional before-read)
  (tk:push-file in source :kind kind :name iname :eager (eq kind :file)
                          :before-read (lambda (level)
                                         (declare (ignore level))
                                         (note-file-level)
                                         (when before-read
                                           (funcall before-read)))))

(defun start-input ()
  (scan-file-name-any)
  (check-file-levels)
  (let ((name (pack-file-name)))
    (multiple-value-bind (source found)
        (loop
          (multiple-value-bind (source found) (open-read-source name 0)
            (when source (return (values source found))))
          (setf name (prompt-file-name "input file name" "")))
      (unless job-name
        (let* ((slash (position #\/ found :from-end t))
               (base (subseq found (if slash (1+ slash) 0)))
               (dot (position #\. base :from-end t)))
          (setf job-name (or requested-job-name
                             (if (and dot (plusp dot)) (subseq base 0 dot) base))))
        (open-log-file))
      (pr:report-start-file printer :tex found)
      (incf open-parens)
      (push-file-level (make-engine-source source :file) :file found
                       (lambda ()
                         (setf synctex-current-file found)
                         (when (and synctex (zerop (sy:synctex-get-no-files synctex)))
                           (sy:synctex-start-input synctex)))))))

(defun input-file-names ()
  (loop for i from 0 below (tk:input-depth in)
        for level = (input-level i)
        when (and (level-file-p level) (stringp (tk:level-name level)))
          collect (tk:level-name level)))

(defun split-pseudo-lines (octets newline)
  (let ((lines '())
        (start 0)
        (length (length octets)))
    (loop while (< start length)
          do (let ((end (or (position newline octets :start start) length)))
               (push (subseq octets start end) lines)
               (setf start (if (< end length) (1+ end) end))))
    (nreverse lines)))

(defun pseudo-start (textokens)
  (scan-general-text)
  (let* ((octets (tokens-to-octets cur-val))
         (lines (split-pseudo-lines octets (int-par +new-line-char-code+)))
         (traced (plusp (int-par +tracing-scan-tokens-code+)))
         (source (make-engine-source (tk:make-pseudo-file lines)
                                     (cond ((and traced textokens) :traced-scantextokens)
                                           (traced :traced-scantokens)
                                           (textokens :scantextokens)
                                           (t :scantokens)))))
    (check-file-levels)
    (when traced
      (cond ((> term-offset (- max-print-line 3)) (print-ln))
            ((or (plusp term-offset) (plusp file-offset)) (print-char 32)))
      (tprint "( ")
      (incf open-parens)
      (update-terminal))
    (let ((level (tk:push-file in source :kind (if textokens :scantextokens :scantokens)
                                         :name (cond (textokens 19) (traced 20) (t 18)))))
      (declare (ignorable level))
      (note-file-level))))

(defun record-input (name)
  "recorder_record_input, for a file the engine has opened to read."
  (kp:kpse-record-input-file kpse name))

(defun record-output (name)
  "recorder_record_output of luatex_open_output: NAME under the output directory."
  (kp:kpse-record-output-file
   kpse
   (if (and output-directory (not (uiop:string-prefix-p "/" name)))
       (concatenate 'string (string-right-trim "/" (sb-ext:native-namestring output-directory))
                    "/" name)
       name)))

(defun open-output-stream (name)
  (let ((clean (remove #\" name)))
    (handler-case
        (and (or (null kpse) (kp:kpse-out-name-ok kpse clean))
             (open (merge-pathnames (sb-ext:parse-native-namestring clean)
                                    (or output-directory work-directory *default-pathname-defaults*))
                   :direction :output :if-exists :supersede :element-type 'octet))
      (error () nil))))

(defun open-log-file ()
  (unless job-name
    (setf job-name (or requested-job-name "texput")))
  (pr:open-log-file printer)
  (when (pr:printer-log-name printer)
    (setf (pr:printer-log-name printer) (remove #\" (pr:printer-log-name printer)))))

(defun begin-inserted-line (octets)
  "The `I' option of the error dialogue: read OCTETS as a line of terminal input."
  (check-file-levels)
  (let ((level (tk:push-file in (tk:make-pseudo-file (list octets)) :kind :scantextokens
                                                                   :name 0)))
    (declare (ignorable level))
    (note-file-level)))
