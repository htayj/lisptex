(in-package #:lisptex.engine)

(defun help (&rest lines)
  (apply #'pr:set-help printer lines))

(defun tex-error ()
  "LuaTeX's error(): finish an error message begun with PRINT-ERR."
  (pr:report-error printer))

(defun error-with (message &rest help-lines)
  "tex_error: print MESSAGE as an error with the given help lines."
  (apply #'pr:tex-error printer message help-lines))

(declaim (inline level-file-p))
(defun level-file-p (level)
  (declare (type tk:level level))
  (/= (tk:level-state level) tk:+state-token-list+))

(defun level-iname (level)
  "LuaTeX's name field of a file level: 0 terminal, 1-17 \\read, 18-20 pseudo files, 22 a real file."
  (let ((name (tk:level-name level)))
    (if (integerp name) name 22)))

(defun input-level (index)
  (tk:input-level in index))

(defun input-ptr ()
  (tk:input-depth in))

(defun top-level ()
  (tk:current-level in))

(defun current-file-level ()
  "The innermost level that reads lines and has a line number of its own."
  (loop with levels = (tk::input-levels in)
        for i of-type fixnum from (1- (tk:input-depth in)) downto 0
        for level = (svref levels i)
        when (and (level-file-p level) (not (<= 1 (level-iname level) 17)))
          return level))

(defun current-line ()
  (let ((level (current-file-level)))
    (if level (tk:level-line level) 0)))

(defmethod host-line ((host environment))
  (current-line))

(defmethod pr:file-line ((host environment))
  "print_file_line: the innermost file that \\input opened, with the line it is at."
  (loop for i from (1- (tk:input-depth in)) downto 0
        for level = (input-level i)
        when (and (level-file-p level) (stringp (tk:level-name level)))
          return (values (tk:level-name level) (tk:level-line level))))

;;; What the printer asks of the engine.

(defmethod pr:new-line-char ((host environment)) (int-par +new-line-char-code+))
(defmethod pr:tracing-online ((host environment)) (int-par +tracing-online-code+))
(defmethod pr:tracing-lost-chars ((host environment)) (int-par +tracing-lost-chars-code+))
(defmethod pr:error-context-lines ((host environment)) (int-par +error-context-lines-code+))
(defmethod pr:show-stream ((host environment)) (int-par +show-stream-code+))
(defmethod pr:error-help ((host environment)) (equiv +err-help-loc+))

(defmethod pr:internal-token-text ((host environment) command chr)
  (cond ((= command +assign-int-cmd+)
         (and (<= +backend-int-base+ chr +backend-int-last+) "[internal backend integer]"))
        ((= command +assign-dimen-cmd+)
         (and (<= +backend-dimen-base+ chr +backend-dimen-last+) "[internal backend dimension]"))
        ((= command +assign-toks-cmd+)
         (and (<= +backend-toks-base+ chr +backend-toks-last+) "[internal backend tokenlist]"))
        ((= command +node-cmd+) "[internal node pointer]")
        ((= command +lua-call-cmd+) "[internal lua function call]")
        ((= command +lua-expandable-call-cmd+) "[internal expandable lua function call]")
        ((= command +lua-local-call-cmd+) "[internal local lua function call]")
        (t "BAD")))
(defmethod pr:job-date ((host environment)) (values year month day minutes))

(defmethod pr:context-levels ((host environment))
  "The input levels, innermost first. Once the final cleanup has closed them all, what is left
is the first line of the terminal, which LuaTeX still has as its current input."
  (let ((levels '()))
    (tk:map-input-levels
     (lambda (level)
       (push (if (level-file-p level)
                 (let ((name (tk:level-name level)))
                   (pr:make-line-context :name (level-iname level)
                                         :file-name (and (stringp name) name)
                                         :line (tk:level-line level)
                                         :buffer (tk:input-buffer in)
                                         :start (tk:level-start level)
                                         :loc (tk:level-loc level)
                                         :limit (tk:level-limit level)))
                 (let ((name (tk:level-name level)))
                   (pr:make-token-context :type (tk:level-token-type level)
                                          :cs (if (integerp name) name 0)
                                          :tokens (tk:level-tokens level)
                                          :start (tk:level-start level)
                                          :loc (tk:level-loc level)
                                          :end (tk:level-tend level))))
             levels))
     in)
    (or (nreverse levels)
        (let* ((line (string-octets terminal-line))
               (count (length line)))
          (list (pr:make-line-context
                 :name 0 :file-name nil :line 0
                 :buffer (concatenate 'octets line #(13))
                 :start 0 :loc (1+ count) :limit count))))))

(defmethod pr:open-output ((host environment) name stream-number)
  (declare (ignore stream-number))
  (let* ((clean (remove #\" name))
         (stream (open-output-stream clean)))
    (when stream (record-output clean))
    stream))

(defmethod pr:delete-tokens ((host environment) count)
  (let ((saved-tok cur-tok) (saved-cmd cur-cmd) (saved-chr cur-chr)
        (saved-align (tk:input-align-state in)))
    (setf (tk:input-align-state in) 1000000)
    (loop repeat count do (get-token))
    (setf cur-tok saved-tok cur-cmd saved-cmd cur-chr saved-chr
          (tk:input-align-state in) saved-align)))

(defmethod pr:insert-line ((host environment) octets)
  (begin-inserted-line octets))

(defmethod pr:terminal-eof ((host environment))
  (let ((level (top-level)))
    (when (and level (level-file-p level))
      (setf (tk:level-limit level) 0))))

(defmethod pr:drop-finished-insertions ((host environment))
  (loop for level = (top-level)
        while (and level (> (tk:input-depth in) 1) (level-file-p level)
                   (eql (tk:level-name level) 0)
                   (> (tk:level-loc level) (tk:level-limit level)))
        do (tk:end-file-reading in)))

(defmethod pr:finish-output-file ((host environment) (p pr:printer) fatal-p)
  (finish-shipping fatal-p)
  (finish-synctex (not (null (pr:printer-log p)))))

(defmethod pr:print-statistics ((host environment) (p pr:printer) log)
  "The line that counts LuaTeX's strings has no counterpart here, and the words of memory and the
octets of the fonts are zeros. The node memory report goes through the printer as
print_node_mem_stats does, so it reaches the terminal and leaves both at the start of a line."
  (when (plusp (int-par +tracing-stats-code+))
    (write-sequence
     (string-octets
      (format nil "~%~%Here is how much of LuaTeX's memory you used:~% 0,0 words of node,token memory allocated"))
     log)
    (pr:tprint-nl p " 0 words of node memory still in use:")
    (pr:tprint-nl p "   ")
    (pr:tprint p " nodes")
    (pr:tprint-nl p "   avail lists: ")
    (pr:print-nlp p)
    (write-sequence
     (string-octets
      (format nil " ~D multiletter control sequences out of 65536+~D~% ~D font~:P using 0 bytes~%"
              (tb:cs-count eqtb) (tb:hash-extra eqtb) (fl:max-font-id font-table)))
     log)
    (write-sequence
     (string-octets
      (format nil " ~Di,~Dn,~Dp,~Db,~Ds stack positions out of ~Di,~Dn,~Dp,~Db,~Ds~%"
              (max 0 (1- (tk:input-max-depth in))) max-nest (tk:input-max-params in)
              (1+ (tk:input-max-buffer in)) (+ 6 (tb:max-save-stack eqtb))
              (tk:input-stack-size in) nest-size (tk:input-param-size in)
              (tk:input-buf-size in) (tb:save-size eqtb)))
     log)))

(defun back-error ()
  (back-input)
  (tex-error))

(defun ins-error ()
  (back-input)
  (setf (tk:level-token-type (top-level)) +token-inserted+)
  (tex-error))

(defun runaway ()
  (when (> scanner-status +status-skipping+)
    (let ((tokens nil))
      (cond ((= scanner-status +status-defining+)
             (tprint-nl "Runaway definition")
             (setf tokens def-ref))
            ((= scanner-status +status-matching+)
             (tprint-nl "Runaway argument")
             (setf tokens match-ref))
            ((= scanner-status +status-aligning+)
             (tprint-nl "Runaway preamble")
             (setf tokens (template-in-progress)))
            ((= scanner-status +status-absorbing+)
             (tprint-nl "Runaway text")
             (setf tokens def-ref)))
      (print-char 63)
      (print-ln)
      (when (token-buffer-p tokens)
        (setf tokens (buffer-tokens tokens)))
      (when tokens
        (show-token-list tokens 0 (length tokens) :limit (- error-line 10))))))
