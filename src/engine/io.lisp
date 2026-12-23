(in-package #:lisptex.engine)

(defun issue-message ()
  (let* ((c cur-chr)
         (text (tokens-to-octets (scan-toks nil t))))
    (if (eql c 0)
        (pr:issue-message printer text)
        (pr:issue-error-message printer text))))

(defun shift-case ()
  (let* ((upper (= cur-chr +uc-code-base+))
         (tokens (copy-seq (scan-toks nil nil))))
    (flet ((shifted (c)
             (if upper (tb:uc-code eqtb c) (tb:lc-code eqtb c))))
      (loop for i from 0 below (length tokens)
            for token = (aref tokens i)
            do (cond ((< token +cs-token-flag+)
                      (let* ((c (logand token #x1FFFFF))
                             (new (shifted c)))
                        (when (/= new 0)
                          (setf (aref tokens i) (+ (- token c) new)))))
                     (t (let ((name (cs-name-string (- token +cs-token-flag+))))
                          (when (and name (tb:active-name-p name))
                            (let ((new (shifted (tb:active-char name))))
                              (when (/= new 0)
                                (setf (aref tokens i)
                                      (+ +cs-token-flag+
                                         (tb:lookup-active eqtb new t)))))))))))
    (back-list tokens)))

(defun show-save-groups ()
  (tprint-nl "")
  (pr:replay-print-operations
   printer
   (tb:call-with-print-operations
    (lambda (stream)
      (tb:write-save-groups eqtb (vector (tb:make-nest-level :vertical)) stream)))))

(defun show-whatever ()
  (let ((key (prim-key +xray-cmd+ cur-chr)))
    (case key
      ((:show :showthe :showtokens)
       (let ((tokens (unless (eq key :show) (the-toks))))
         (when (eq key :show) (get-token))
         (pr:begin-show printer)
         (tprint-nl "> ")
         (cond ((eq key :show)
                (when (/= cur-cs 0)
                  (sprint-cs cur-cs)
                  (print-char 61))
                (print-meaning))
               (t (show-token-list tokens 0 (length tokens)))))
       (pr:end-show printer))
      (t
       (when (eq key :showbox) (scan-register-num))
       (pr:begin-show printer :diagnostic t)
       (case key
         (:showlists
          (tprint-nl "")
          (print-ln)
          (tprint-nl "### ")
          (tprint "vertical mode entered at line 0")
          (tprint-nl "prevdepth ")
          (if (<= prev-depth -65536000)
              (tprint "ignored")
              (print-scaled prev-depth)))
         (:showbox
          (tprint-nl "> \\box")
          (print-int cur-val)
          (print-char 61)
          (tprint "void"))
         (:showgroups (show-save-groups))
         (:showifs
          (tprint-nl "")
          (print-ln)
          (cond ((null cond-stack)
                 (tprint-nl "### ")
                 (tprint "no active conditionals"))
                (t (let ((n (length cond-stack))
                         (type cur-if) (line if-line) (limit if-limit))
                     (dolist (record cond-stack)
                       (tprint-nl "### level ")
                       (print-int n)
                       (tprint ": ")
                       (print-cmd-chr +if-test-cmd+ type)
                       (when (= limit +fi-code+) (tprint-esc "else"))
                       (print-if-line line)
                       (decf n)
                       (setf type (cond-cur-if record)
                             line (cond-line record)
                             limit (cond-limit record))))))))
       (pr:end-long-show printer)))))

;;; \openin, \read.

(defun close-read-file (n)
  (let ((file (aref read-file n)))
    (when file
      (tk:source-close file)
      (setf (aref read-file n) nil))))

(defun open-or-close-in ()
  (let ((c cur-chr) (n 0))
    (scan-four-bit-int)
    (setf n cur-val)
    (unless (eq (aref read-open n) :closed)
      (close-read-file n)
      (setf (aref read-open n) :closed))
    (when (/= c 0)
      (scan-optional-equals)
      (scan-file-name-any)
      (let ((source (open-read-source (pack-file-name) (1+ n))))
        (when source
          (setf (aref read-file n) source
                (aref read-open n) :just-open))))))

(defun read-source-line (m)
  (multiple-value-bind (octets length) (tk:source-read-line (aref read-file m))
    (if octets (process-input-line octets length) (values nil 0))))

(defun read-file-line (m)
  "The next line of \\read stream M as fresh octets with trailing spaces removed, or NIL.
While Lua may run, the stream is an input level with nothing on its line, as in read_toks."
  (multiple-value-bind (octets length)
      (cond ((or (lua-reader-p (aref read-file m)) (callback-function-p "process_input_buffer"))
             (let ((level (tk:push-file in (tk:make-pseudo-file nil) :kind :read :name (1+ m)
                                                                     :eager nil)))
               (setf (tk:level-limit level) (1- (tk:level-start level)))
               (multiple-value-prog1 (read-source-line m)
                 (tk::pop-level in))))
            (t (read-source-line m)))
    (and octets
         (let ((end length))
           (loop while (and (> end 0) (= (aref octets (1- end)) 32)) do (decf end))
           (subseq octets 0 end)))))

(defun read-toks (n r j)
  (let ((buffer (make-token-buffer))
        (m (if (or (< n 0) (> n 15)) 16 n))
        (save-align (tk:input-align-state in)))
    (setf scanner-status +status-defining+
          warning-index r
          def-ref buffer)
    (store-token buffer +end-match-token+)
    (setf (tk:input-align-state in) 1000000)
    (loop
      (let ((line nil))
        (cond
          ((eq (aref read-open m) :closed)
           (cond ((> interaction +nonstop-mode+)
                  (cond ((< n 0) (setf line (prompt-input "")))
                        (t (print-ln)
                           (sprint-cs r)
                           (setf line (prompt-input " ="))
                           (setf n -1))))
                 (t (tk:push-file in (tk:make-pseudo-file (list (make-array 0 :element-type 'octet)))
                                  :kind :read :name (1+ m) :eager t)
                    (fatal-error "*** (cannot \\read from terminal in nonstop modes)"))))
          ((eq (aref read-open m) :just-open)
           (setf line (read-file-line m))
           (cond (line (setf (aref read-open m) :normal))
                 (t (close-read-file m)
                    (setf (aref read-open m) :closed))))
          (t
           (setf line (read-file-line m))
           (unless line
             (close-read-file m)
             (setf (aref read-open m) :closed)
             (when (/= (tk:input-align-state in) 1000000)
               (runaway)
               (print-err "File ended within \\read")
               (help "This \\read has unbalanced braces.")
               (setf (tk:input-align-state in) 1000000)
               (tex-error)))))
        (let ((line (or line (make-array 0 :element-type 'octet))))
          (cond
            ((eql j 1)
             (let ((codes (tk:octets-to-codes line))
                   (end-line (int-par +end-line-char-code+)))
               (when (<= 0 end-line 127)
                 (setf codes (append codes (list end-line))))
               (dolist (code codes)
                 (store-token buffer (if (= code 32) +space-token+ (+ code +other-token+))))))
            (t
             (tk:push-file in (tk:make-pseudo-file (list line)) :kind :read :name (1+ m))
             (loop
               (get-token)
               (when (= cur-tok 0) (return))
               (when (< (tk:input-align-state in) 1000000)
                 (loop do (get-token) until (= cur-tok 0))
                 (setf (tk:input-align-state in) 1000000)
                 (return))
               (store-token buffer cur-tok))
             (tk:end-file-reading in)))))
      (when (= (tk:input-align-state in) 1000000) (return)))
    (setf cur-val (make-macro (buffer-tokens buffer) 1 nil)
          scanner-status +status-normal+
          (tk:input-align-state in) save-align)))

;;; \openout, \write, \closeout.

(defun write-loc ()
  (tb:lookup-cs eqtb "write" nil))

(defun expand-macros-in-token-list (tokens)
  (let ((end-write-token (+ +cs-token-flag+ +end-write+))
        (old-mode mode))
    (tk:push-token-list in (token-vector (tok +right-brace-cmd+ #\}) end-write-token)
                        +token-inserted+)
    (begin-token-list tokens +token-write-text+)
    (tk:push-token-list in (token-vector (tok +left-brace-cmd+ #\{)) +token-inserted+)
    (setf mode 0
          cur-cs (write-loc))
    (let ((result (scan-toks nil t)))
      (get-token)
      (when (/= cur-tok end-write-token)
        (error-with "Unbalanced write command"
                    "On this page there's a \\write with fewer real {'s than }'s."
                    "I can't handle that very well; good luck.")
        (loop do (get-token) until (= cur-tok end-write-token)))
      (setf mode old-mode)
      (tk:end-token-list in)
      result)))

(defun write-out (stream-number tokens)
  (pr:write-out printer stream-number (tokens-to-octets (expand-macros-in-token-list tokens))))

(defun open-write-file (j)
  (when (string= cur-ext "") (setf cur-ext ".tex"))
  (pr:open-write-file printer j cur-name :area cur-area :extension cur-ext))

(defun do-extension (immediate)
  (cond
    ((= cur-cmd +extension-cmd+)
     (let ((key (prim-key +extension-cmd+ cur-chr)))
       (case key
         (:openout
          (scan-limited-int pr:+last-file-selector+ nil)
          (let ((j cur-val))
            (scan-optional-equals)
            (scan-file-name-any)
            (when immediate (open-write-file j))))
         (:write
          (let ((k cur-cs) (j 0))
            (scan-int)
            (setf j cur-val
                  cur-cs k)
            (let ((tokens (scan-toks nil nil)))
              (when immediate (write-out j tokens)))))
         (:closeout
          (scan-limited-int pr:+last-file-selector+ nil)
          (when immediate (pr:close-write-file printer cur-val)))
         (:special
          (scan-keyword "shipout")
          (scan-toks nil t))
         (:immediate
          (get-x-token)
          (do-extension t))
         (:deferred
          (get-x-token)
          (do-extension nil))
         (:endlocalcontrol (end-local-control))
         (t (unimplemented "this extension")))))
    (t (back-input))))

(defun run-normal ()
  (let ((key (prim-key +normal-cmd+ cur-chr)))
    (case key
      ((:savecatcodetable :initcatcodetable)
       (scan-int)
       (cond ((or (< cur-val 0) (> cur-val #x7FFF))
              (print-err "Invalid \\catcode table")
              (help "All \\catcode table ids must be between 0 and 0x7FFF")
              (tex-error))
             ((= cur-val (int-par +cat-code-table-code+))
              (print-err "Invalid \\catcode table")
              (help "You cannot overwrite the current \\catcode table")
              (tex-error))
             ((eq key :savecatcodetable)
              (tk:save-catcode-table catcodes (int-par +cat-code-table-code+) cur-val)
              (tb:copy-cat-codes eqtb (int-par +cat-code-table-code+) cur-val))
             (t (tk:init-catcode-table catcodes cur-val)
                (tb:initex-cat-codes eqtb cur-val))))
      (:setrandomseed
       (scan-int)
       (setf random-seed (abs cur-val))
       (ar:set-random-seed rng random-seed))
      (:savepos)
      (:latelua
       (let ((name (scan-lua-state)))
         (push (list :tokens name (scan-toks nil nil)) late-lua)))
      (:lateluafunction
       (scan-int)
       (push (list :function 0 cur-val) late-lua))
      (t (unimplemented "this command")))))
