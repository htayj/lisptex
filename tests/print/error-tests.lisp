(in-package #:lisptex.print.tests)

(defun text (&rest lines) (format nil "~{~A~^~%~}" lines))

(defun run-error (&key (mode +nonstop-mode+) typed (selector +term-and-log+) host (count 1) help)
  "Report COUNT errors and return the printer, its terminal and transcript text, and the exit code."
  (let* ((host (or host (make-instance 'test-host :levels (list (line-level "a" "b")
                                                                (line-level "" "" :name 0)))))
         (p (printer-for host :interaction mode :selector selector
                              :term-in (and typed (typed-lines typed))))
         (log (log-sink p))
         (code (with-engine-exit (p)
                 (loop repeat count do (apply #'tex-error p "Oops" help)))))
    (values p (utf8 (terminal-sink p)) (utf8 log) code)))

(define-test help-goes-to-the-transcript
  (multiple-value-bind (p terminal log code) (run-error :help '("Help one" "Help two"))
    (is string= (text "! Oops." "l.1 a" "     b" "") terminal)
    (is string= (text "! Oops." "l.1 a" "     b" "Help one" "Help two" "" "") log)
    (is eq nil code)
    (is = 1 (printer-error-count p))
    (is = +error-message-issued+ (printer-history p))))

(define-test batch-mode-is-silent-on-the-terminal
  (multiple-value-bind (p terminal log) (run-error :mode +batch-mode+ :selector +log-only+)
    (is string= "" terminal)
    (true (search "! Oops." log))
    (is = +log-only+ (printer-selector p))))

(define-test one-hundred-errors
  (multiple-value-bind (p terminal log code) (run-error :count 200)
    (is = 100 (printer-error-count p))
    (is = 1 code)
    (is = +fatal-error-stop+ (printer-history p))
    (true (search "(That makes 100 errors; please try again.)" log))
    (true (uiop:string-suffix-p terminal (format nil "Transcript written on main.log.~%")))))

(define-test shows-do-not-count-as-errors
  (let ((p (printer-for (make-instance 'test-host) :interaction +nonstop-mode+)))
    (loop repeat 300
          do (begin-show p)
             (tprint-nl p "> ")
             (print-int p 0)
             (end-show p))
    (is = 0 (printer-error-count p))))

(define-test end-of-file-on-the-terminal
  (multiple-value-bind (p terminal log code) (run-error :mode +error-stop-mode+)
    (declare (ignore p))
    (is = 1 code)
    (true (search (text "? " "! Emergency stop." "l.1 " "    " "") terminal))
    (true (search "End of file on the terminal!" log))))

(define-test dialog-changes-interaction
  (loop for (answer mode name) in `(("q" ,+batch-mode+ "batchmode") ("R" ,+nonstop-mode+ "nonstopmode")
                                    ("s" ,+scroll-mode+ "scrollmode"))
        do (multiple-value-bind (p terminal log) (run-error :mode +error-stop-mode+
                                                            :typed (list answer))
             (is = mode (printer-interaction p))
             (is = (if (= mode +batch-mode+) +log-only+ +term-and-log+) (printer-selector p))
             (true (search (format nil "OK, entering \\~A" name) log))
             (is eq (/= mode +batch-mode+)
                 (and (search (format nil "OK, entering \\~A..." name) terminal) t)))))

(define-test dialog-reaches-the-engine
  (flet ((events (&rest typed)
           (let ((host (make-instance 'test-host
                                      :levels (list (line-level "a" "b" :line 9 :file-name "f.tex")
                                                    (line-level "" "" :name 0)))))
             (multiple-value-bind (p terminal log code)
                 (run-error :host host :mode +error-stop-mode+ :typed typed)
               (declare (ignore p log))
               (values (reverse (host-events host)) code terminal)))))
    (is equal '((:delete 1) (:delete 23)) (events "1" "234" ""))
    (is equal '((:insert " \\foo")) (events "i\\foo"))
    (is equal '((:insert "\\foo")) (events "I" "\\foo"))
    (multiple-value-bind (events code terminal) (events "e")
      (is equal '((:edit "f.tex" 9)) events)
      (is = 1 code)
      (true (search "You want to edit file f.tex at line 9" terminal)))
    (is = 1 (nth-value 1 (events "x")))))

(define-test user-error-help
  (let* ((host (make-instance 'test-host :levels (list (line-level "a" "b"))))
         (p (printer-for host :interaction +scroll-mode+)))
    (issue-error-message p "one")
    (issue-error-message p "two")
    (setf (error-help host) (tokens-of host "my help"))
    (issue-error-message p "three")
    (let ((log (utf8 (log-sink p))))
      (true (search "Hercule Poirot" log))
      (true (search "(That was another \\errmessage.)" log))
      (true (search (text "" "my help" "") log)))
    (false (printer-use-error-help p))))

(define-test fatal-errors
  (flet ((run (function &rest keys)
           (let* ((p (apply #'printer-for (make-instance 'test-host) :interaction +nonstop-mode+ keys))
                  (log (log-sink p))
                  (code (with-engine-exit (p) (funcall function p))))
             (is = 1 code)
             (utf8 log))))
    (true (search "! TeX capacity exceeded, sorry [save size=10]."
                  (run (lambda (p) (overflow p "save size" 10)))))
    (true (search "! TeX capacity exceeded, sorry [hash size=5]."
                  (run (lambda (p)
                         (declare (ignore p))
                         (error 'lisptex.eqtb:capacity-exceeded :name "hash size" :size 5)))))
    (true (search "! This can't happen (vpack)." (run (lambda (p) (confusion p "vpack")))))
    (true (search "! I can't go on meeting you like this."
                  (run (lambda (p) (confusion p "vpack")) :history +error-message-issued+)))
    (true (search "! error:  (font): bad" (run (lambda (p) (normal-error p "font" "bad")))))))

(define-test exit-codes
  (flet ((code (history &rest keys)
           (let ((p (apply #'printer-for (make-instance 'test-host) :history history keys)))
             (with-engine-exit (p) (jump-out p)))))
    (is = 0 (code +spotless+))
    (is = 7 (code +warning-issued+ :default-exit-code 7))
    (is = 1 (code +error-message-issued+ :default-exit-code 7))))

(define-test halt-on-error
  (let ((p (printer-for (make-instance 'test-host) :interaction +nonstop-mode+ :halt-on-error t)))
    (is = 1 (with-engine-exit (p) (tex-error p "Oops")))
    (is = +fatal-error-stop+ (printer-history p))))

(define-test file-line-error-style
  (let ((p (printer-for (make-instance 'test-host :file-line '("./a.tex" 12))
                        :interaction +nonstop-mode+ :file-line-error t)))
    (tex-error p "Oops")
    (true (uiop:string-prefix-p "./a.tex:12: Oops." (utf8 (terminal-sink p))))))

(define-test warnings
  (let ((p (printer-for (make-instance 'test-host))))
    (normal-warning p "pdf" "careful")
    (is string= (text "" "warning  (pdf): careful" "") (utf8 (terminal-sink p)))
    (is = +warning-issued+ (printer-history p))))

(define-test missing-characters
  (loop for (level terminal-p errors) in '((0 nil 0) (1 nil 0) (2 t 0) (3 t 1) (4 t 0) (5 t 1))
        do (let ((p (printer-for (make-instance 'test-host :tracing-lost-chars level)
                                 :interaction +nonstop-mode+)))
             (char-warning p "cmr10" 233)
             (let ((message "Missing character: There is no é (U+00E9) in font cmr10!"))
               (is eq terminal-p (and (search message (utf8 (terminal-sink p))) t))
               (is eq (plusp level) (and (search message (utf8 (log-sink p))) t)))
             (is = errors (printer-error-count p)))))

(define-test interruptions
  (let ((p (printer-for (make-instance 'test-host) :interaction +batch-mode+ :selector +log-only+
                                                   :term-in (typed-lines '("")) :interrupt t)))
    (check-interrupt p)
    (true (search "! Interruption." (utf8 (terminal-sink p))))
    (is = +error-stop-mode+ (printer-interaction p))
    (false (printer-interrupt p))
    (true (printer-deletions-allowed p))))

(define-test error-callbacks
  (let* ((host (make-instance 'test-host :levels (list (line-level "a" "b"))
                                         :callbacks (list (cons :show-error-message (constantly nil))
                                                          (cons :show-error-hook (constantly nil)))))
         (p (printer-for host :interaction +nonstop-mode+)))
    (tex-error p "Oops")
    (is equal '((:show-error-message) (:show-error-hook)) (reverse (host-events host)))
    (is string= "! Oops" (octets-to-string (printer-last-error p)))
    (true (search (text "l.1 a" "    b") (octets-to-string (printer-last-error-context p))))
    (is = 0 (count 111 (sink-octets (terminal-sink p))))))

(defun octets-of-file (path)
  (with-open-file (in path :element-type 'octet)
    (let ((octets (make-array (file-length in) :element-type 'octet)))
      (read-sequence octets in)
      octets)))

(define-test write-files-reach-the-disk-however-the-run-ends
  (loop for (name end) in `(("normal-error" ,(lambda (p) (normal-error p "font" "bad")))
                            ("final-end" ,#'do-final-end)
                            ("exit-run" ,(lambda (p) (exit-run p 3)))
                            ("fatal-error" ,(lambda (p) (fatal-error p "stop")))
                            ("jump-out" ,#'jump-out))
        do (uiop:with-temporary-file (:pathname path :type "aux")
             (let ((p (make-printer :host (make-instance 'print-host)
                                    :term-out (make-instance 'sink) :interaction +nonstop-mode+
                                    :job-name "main" :log-name "main.log" :selector +term-only+)))
               (open-write-file p 3 (uiop:native-namestring path) :extension "")
               (write-out p 3 "kept")
               (true (with-engine-exit (p) (funcall end p)) "~a does not end the run" name)
               (false (file-can-be-written-p p 3) "~a leaves the file open" name)
               (is equalp (string-to-octets (text "kept" "")) (octets-of-file path)
                   "~a loses what was written" name)))))
