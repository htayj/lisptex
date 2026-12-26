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
      (tb:write-save-groups eqtb (nest-levels) stream)))))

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
         (:showlists (show-activities))
         (:showbox
          (tprint-nl "> \\box")
          (print-int cur-val)
          (print-char 61)
          (if (null (box-reg cur-val))
              (tprint "void")
              (show-box (box-reg cur-val))))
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
  (let ((source (aref read-file m)))
    (multiple-value-bind (octets length) (tk:source-read-line source)
      (cond (octets
             (let ((level (tk:current-level in)))
               (unless (lua-reader-p source)
                 (when (and level (>= (1+ (+ (tk:level-start level) length)) (tk:input-buf-size in)))
                   (buf-size-overflow)))
               (multiple-value-bind (res len) (process-input-line octets length)
                 (when level
                   (check-buffer-overflow (1+ (+ (tk:level-start level) len))))
                 (values res len))))
            (t (values nil 0))))))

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
      (check-file-levels)
      (let ((level (tk:push-file in (tk:make-pseudo-file nil) :kind :read :name (1+ m) :eager nil))
            (line nil)
            (line-length 0))
        (setf (tk:level-limit level) (1- (tk:level-start level)))
        (cond
          ((eq (aref read-open m) :closed)
           (cond ((> interaction +nonstop-mode+)
                  (cond ((< n 0) (setf line (prompt-input "")))
                        (t (print-ln)
                           (sprint-cs r)
                           (setf line (prompt-input " ="))
                           (setf n -1)))
                  (setf line-length (length line)))
                 (t
                  (setf (tk:level-limit level) 0)
                  (fatal-error "*** (cannot \\read from terminal in nonstop modes)"))))
          ((eq (aref read-open m) :just-open)
           (multiple-value-bind (octets length) (read-source-line m)
             (cond (octets
                    (setf line octets line-length length
                          (aref read-open m) :normal))
                   (t (close-read-file m)
                      (setf (aref read-open m) :closed)))))
          (t
           (multiple-value-bind (octets length) (read-source-line m)
             (cond (octets
                    (setf line octets line-length length))
                   (t
                    (close-read-file m)
                    (setf (aref read-open m) :closed)
                    (when (/= (tk:input-align-state in) 1000000)
                      (runaway)
                      (print-err "File ended within \\read")
                      (help "This \\read has unbalanced braces.")
                      (setf (tk:input-align-state in) 1000000)
                      (tex-error)))))))
        (let ((octets (or line (make-array 0 :element-type 'octet))))
          (tk::firm-up-line in level octets (if line line-length 0)
                            (int-par +end-line-char-code+) nil nil)
          (setf (tk:level-source level) nil
                (tk:level-state level) tk:+state-new-line+)
          (cond
            ((eql j 1)
             (let ((buf (tk:input-buffer in))
                   (limit (tk:level-limit level)))
               (loop while (<= (tk:level-loc level) limit)
                     do (let ((loc (tk:level-loc level)))
                          (multiple-value-bind (code invalid) (tk:decode-utf8 buf loc)
                            (when invalid
                              (tk:tokenizer-error env :invalid-utf8))
                            (setf (tk:level-loc level) (+ loc (tk:utf8-size code)))
                            (store-token buffer
                                         (if (= code 32)
                                             +space-token+
                                             (+ code +other-token+))))))))
            (t
             (loop
               (get-token)
               (when (= cur-tok 0) (return))
               (when (< (tk:input-align-state in) 1000000)
                 (loop do (get-token) until (= cur-tok 0))
                 (setf (tk:input-align-state in) 1000000)
                 (return))
               (store-token buffer cur-tok)))))
        (tk:end-file-reading in))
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

(defun do-extension (immediate &optional deferred)
  (cond
    ((= cur-cmd +extension-cmd+)
     (let ((key (prim-key +extension-cmd+ cur-chr)))
       (case key
         (:openout
          (let ((previous cur-tail)
                (node (new-whatsit "open")))
            (setf (nd:open-whatsit-stream node) (scan-write-stream t))
            (scan-optional-equals)
            (scan-file-name-any)
            (setf (nd:open-whatsit-name node) cur-name
                  (nd:open-whatsit-area node) cur-area
                  (nd:open-whatsit-extension node) cur-ext)
            (when immediate (do-immediate node previous))))
         (:write
          (let* ((k cur-cs)
                 (previous cur-tail)
                 (node (new-whatsit "write")))
            (setf (nd:write-whatsit-stream node) (scan-write-stream nil)
                  cur-cs k)
            (setf (nd:write-whatsit-tokens node) (scan-toks nil nil))
            (when immediate (do-immediate node previous))))
         (:closeout
          (let ((previous cur-tail)
                (node (new-whatsit "close")))
            (setf (nd:write-whatsit-stream node) (scan-write-stream t)
                  (nd:write-whatsit-tokens node) nil)
            (when immediate (do-immediate node previous))))
         (:special
          (let* ((late (or (scan-keyword "shipout") deferred))
                 (node (new-whatsit (if late "late_special" "special"))))
            (setf (nd:write-whatsit-stream node) 0
                  (nd:write-whatsit-tokens node) (scan-toks nil (not late)))))
         (:immediate
          (get-x-token)
          (do-extension t nil))
         (:deferred
          (get-x-token)
          (do-extension nil t))
         (:endlocalcontrol (end-local-control))
         (t (cond ((do-backend-extension key immediate deferred))
                  (immediate (back-input))
                  (t (confusion "invalid extension")))))))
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
      (:savepos (new-whatsit "save_pos"))
      (:latelua
       (let ((node (new-whatsit "late_lua")))
         (setf (nd:late-lua-name node) (scan-lua-state)
               (nd:late-lua-data node) (scan-toks nil nil))))
      (:lateluafunction
       (let ((node (new-whatsit "late_lua")))
         (setf (nd:late-lua-kind node) 2)
         (scan-int)
         (setf (nd:late-lua-data node) cur-val)))
      (:expandglyphsinfont (read-expand-font))
      (t (unimplemented "this command")))))
