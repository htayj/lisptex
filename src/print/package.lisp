(defpackage #:lisptex.print
  (:use #:cl)
  (:import-from #:lisptex.arith #:format-scaled #:scaled)
  (:import-from #:lisptex.tokens
                #:octet #:octets #:string-to-octets #:make-octet-buffer #:to-octets
                #:escape-char #:end-line-char #:cs-name #:null-cs #:env-catcodes
                #:current-catcode-table)
  (:export
   ;; host protocol
   #:print-host #:escape-char #:end-line-char
   #:new-line-char #:tracing-online #:tracing-lost-chars #:error-context-lines #:show-stream
   #:context-levels #:file-line #:error-help #:internal-token-text
   #:job-date #:output-name-ok-p #:open-output #:close-output #:terminal-eof
   #:drop-finished-insertions #:delete-tokens #:insert-line #:edit-file #:finish-output-file #:print-statistics
   #:callback-defined-p #:run-callback
   ;; printer
   #:printer #:make-printer #:printer-host #:printer-term-out #:printer-selector #:printer-tally
   #:printer-term-offset #:printer-file-offset #:printer-interaction #:printer-history
   #:printer-error-count #:printer-deletions-allowed #:printer-ok-to-interrupt
   #:printer-interrupt #:printer-help #:printer-use-error-help #:printer-long-help-seen
   #:printer-log-open-p #:printer-log-name #:printer-job-name #:printer-banner
   #:printer-format-ident #:printer-shell-status #:printer-first-line
   #:printer-escape-controls #:printer-new-string-line #:printer-halt-on-error
   #:printer-file-line-error #:printer-default-exit-code #:printer-trace-file-names
   #:printer-current-file-name #:printer-inhibit-par-tokens
   #:printer-max-print-line #:printer-error-line #:printer-half-error-line
   #:configure-printer-limits
   #:printer-last-error #:printer-last-error-context
   #:printer-last-warning-tag #:printer-last-warning
   #:+last-file-selector+ #:+no-print+ #:+term-only+ #:+log-only+ #:+term-and-log+
   #:+pseudo+ #:+new-string+
   #:+batch-mode+ #:+nonstop-mode+ #:+scroll-mode+ #:+error-stop-mode+
   #:+spotless+ #:+warning-issued+ #:+error-message-issued+ #:+fatal-error-stop+
   #:write-file-selector-p #:update-terminal #:with-new-string #:with-new-line-char
   ;; printing
   #:print-ln #:print-char #:print-code #:print-octets #:lprint #:print-nlp #:print-nl
   #:print-esc #:tprint #:tprint-nl #:tprint-esc
   #:print-int #:print-two #:print-hex #:print-roman-int #:print-scaled #:print-glue
   #:print-spec #:print-file-name
   #:print-cs #:sprint-cs #:show-token-list #:token-show
   #:begin-diagnostic #:end-diagnostic #:with-diagnostic
   ;; context
   #:line-context #:make-line-context #:line-context-p #:line-context-name #:line-context-line
   #:line-context-buffer #:line-context-loc #:line-context-limit
   #:token-context #:make-token-context #:token-context-p
   #:set-trick-count #:show-context
   ;; errors
   #:engine-exit #:engine-exit-code #:with-engine-exit
   #:print-err #:print-ignored-err #:flush-err #:report-error #:set-help #:tex-error
   #:int-error #:fixup-selector #:normalize-selector #:succumb #:fatal-error #:overflow
   #:confusion #:jump-out #:exit-run #:do-final-end #:check-interrupt #:pause-for-instructions
   #:normal-error #:normal-warning #:char-warning
   ;; files and terminal
   #:prompt-input #:term-input #:print-banner #:open-log-file #:ensure-log-file
   #:prompt-file-name #:file-can-be-written-p #:open-write-file #:close-write-file
   #:write-out #:finalize-write-files #:report-start-file #:report-stop-file
   #:close-files-and-terminate #:print-transcript-hint
   #:texio-write #:texio-write-nl
   ;; commands
   #:issue-message #:issue-error-message #:set-interaction #:begin-show #:end-show
   #:end-long-show #:write-stream-selector
   ;; adapters
   #:printing-host #:printing-env #:host-printer #:replay-print-operations))
