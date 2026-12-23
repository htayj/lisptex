(in-package #:lisptex.print.tests)

(define-test write-stream-numbers
  (is = +term-only+ (write-stream-selector -1))
  (is = 0 (write-stream-selector 0))
  (is = 127 (write-stream-selector 127))
  (is = +term-and-log+ (write-stream-selector 128)))

(define-test closed-streams-write-to-the-terminal
  (loop for (number terminal-p) in '((3 t) (16 t) (17 t) (18 t) (128 t) (-1 nil))
        do (let ((p (printer-for (make-instance 'test-host))))
             (write-out p number "text")
             (is string= (if terminal-p (text "text" "") "") (utf8 (terminal-sink p)))
             (is string= (text "text" "") (utf8 (log-sink p)))
             (is = +term-and-log+ (printer-selector p)))))

(define-test write-files-have-no-line-limit
  (true (holds (generator (tuple (integer 0 127) (text-generator)))
               (lambda (input)
                 (destructuring-bind (number indices) input
                   (let* ((host (make-instance 'test-host))
                          (p (printer-for host))
                          (octets (codes-octets (pool-text indices))))
                     (open-write-file p number "side")
                     (write-out p number octets)
                     (close-write-file p number)
                     (and (equalp (concatenate 'octets octets #(10))
                                  (sink-octets (file-named host "side.tex")))
                          (not (file-can-be-written-p p number)))))))))

(define-test openout-leaves-a-note-in-the-transcript
  (let* ((host (make-instance 'test-host))
         (p (printer-for host)))
    (open-write-file p 5 "side" :extension ".aux")
    (is string= (text "" "\\openout5 = side.aux" "") (utf8 (log-sink p)))
    (is string= "" (utf8 (terminal-sink p)))))

(define-test unwritable-files-prompt-for-another-name
  (let* ((host (make-instance 'test-host :unwritable '("bad.tex")))
         (p (printer-for host :term-in (typed-lines '("  \"new name\" junk")))))
    (open-write-file p 1 "bad")
    (true (file-named host "new name.tex"))
    (true (search (text "! I can't write on file `bad.tex'." "Please type another output file name: ")
                  (utf8 (terminal-sink p)))))
  (let ((p (printer-for (make-instance 'test-host :unwritable '("bad.tex"))
                        :interaction +nonstop-mode+)))
    (is = 1 (with-engine-exit (p) (open-write-file p 1 "bad")))
    (true (search "! Emergency stop." (utf8 (terminal-sink p))))))

(define-test opening-the-transcript
  (let* ((host (make-instance 'test-host))
         (p (printer-for host :log nil :selector +term-only+ :job-name "job" :banner "Banner "
                              :shell-status :restricted
                              :first-line (string-to-octets "job.tex"))))
    (texio-write p +log-only+ "early")
    (is string= "" (utf8 (terminal-sink p)))
    (setf (printer-job-name p) "job")
    (open-log-file p)
    (is = +term-and-log+ (printer-selector p))
    (is string= (text "Banner  (INITEX)  9 SEP 2001 01:46"
                      " restricted system commands enabled." "**job.tex" "")
        (utf8 (file-named host "job.log")))))

(define-test early-texio-output-waits-for-the-transcript
  (let* ((host (make-instance 'test-host))
         (p (printer-for host :log nil :selector +term-only+)))
    (texio-write p nil "one" "two")
    (texio-write-nl p +log-only+ "three")
    (is string= "onetwo" (utf8 (terminal-sink p)))
    (open-log-file p)
    (true (uiop:string-suffix-p (utf8 (file-named host "texput.log"))
                                (text "**" "onetwo" "three" "")))))

(define-test report-files
  (let ((p (printer-for (make-instance 'test-host))))
    (report-start-file p :tex "./a b.tex")
    (issue-message p "hi")
    (report-stop-file p :tex)
    (report-start-file p :font "cm.pfb")
    (report-stop-file p :font)
    (is string= "(\"./a b.tex\" hi)<<cm.pfb>>" (utf8 (terminal-sink p)))))

(define-test closing-lines
  (flet ((run (history interaction)
           (let ((p (printer-for (make-instance 'test-host) :history history
                                                            :interaction interaction)))
             (when (= interaction +batch-mode+) (fixup-selector p))
             (print-transcript-hint p)
             (close-files-and-terminate p)
             (utf8 (terminal-sink p))))
         (hint () "(see the transcript file for additional information)")
         (written () "Transcript written on main.log."))
    (is string= (text (written) "") (run +spotless+ +nonstop-mode+))
    (is string= (text (hint) (written) "") (run +warning-issued+ +error-stop-mode+))
    (is string= (text (hint) (written) "") (run +error-message-issued+ +scroll-mode+))
    (is string= (text (written) "") (run +error-message-issued+ +error-stop-mode+))
    (is string= "" (run +error-message-issued+ +batch-mode+))))
