(in-package #:lisptex.print)

(defun term-input (p)
  "Read a line from the terminal, echo it on the transcript, and return its octets without
trailing spaces. At end of file the run ends with a fatal error."
  (update-terminal p)
  (multiple-value-bind (line length)
      (and (printer-term-in p) (lisptex.tokens:source-read-line (printer-term-in p)))
    (unless line
      (terminal-eof (printer-host p))
      (fatal-error p "End of file on the terminal!"))
    (let* ((end (or (position 32 line :end length :from-end t :test #'/=) -1))
           (octets (subseq line 0 (1+ end))))
      (setf (printer-term-offset p) 0)
      (decf (printer-selector p))
      (loop for byte across octets do (print-char p byte))
      (print-ln p)
      (incf (printer-selector p))
      octets)))

(defun prompt-input (p prompt)
  (tprint p prompt)
  (term-input p))

(defun shell-status-line (p)
  (if (eq (printer-shell-status p) :restricted)
      " restricted system commands enabled."
      " system commands enabled."))

(defun print-banner (p)
  "The first lines on the terminal."
  (cond ((callback-defined-p (printer-host p) :start-run)
         (run-callback (printer-host p) :start-run))
        (t
         (let ((term (printer-term-out p)))
           (raw-octets term (as-octets (printer-banner p)))
           (print-octets p (printer-format-ident p))
           (print-ln p)
           (when (printer-shell-status p)
             (raw-octets term (as-octets (shell-status-line p)))
             (raw-octets term (as-octets (string #\Newline)))))))
  (values))

(defun month-name (month)
  (if (<= 1 month 12)
      (aref #("JAN" "FEB" "MAR" "APR" "MAY" "JUN" "JUL" "AUG" "SEP" "OCT" "NOV" "DEC")
            (1- month))
      "   "))

(defun log-banner (p)
  (let ((log (printer-log p))
        (newline (string #\Newline)))
    (flet ((raw (&rest strings)
             (dolist (string strings) (raw-octets log (as-octets string)))))
      (raw (printer-banner p))
      (print-octets p (printer-format-ident p))
      (multiple-value-bind (year month day minutes) (job-date (printer-host p))
        (print-chars p "  ")
        (print-int p day)
        (print-char p 32)
        (raw (month-name month))
        (print-char p 32)
        (print-int p year)
        (print-char p 32)
        (print-two p (floor minutes 60))
        (print-char p 58)
        (print-two p (mod minutes 60)))
      (when (printer-shell-status p)
        (raw newline (shell-status-line p)))
      (when (printer-file-line-error p)
        (raw newline " file:line:error style messages enabled.")))))

(declaim (ftype function prompt-file-name))

(defun open-log-file (p)
  "Open the transcript and let it catch up with the terminal."
  (let ((old-selector (printer-selector p))
        (host (printer-host p)))
    (unless (printer-job-name p)
      (setf (printer-job-name p) "texput"))
    (let ((name (concatenate 'string (printer-job-name p) ".log")))
      (loop until (setf (printer-log p)
                        (and (output-name-ok-p host name) (open-output host name nil)))
            do (setf (printer-selector p) +term-only+
                     name (prompt-file-name p "transcript file name" ".log"
                                            :name (printer-job-name p) :extension ".log")))
      (setf (printer-log-name p) name))
    (setf (printer-selector p) +log-only+)
    (unless (callback-defined-p host :start-run)
      (log-banner p)
      (tprint-nl p "**")
      (loop for byte across (printer-first-line p) do (print-char p byte))
      (print-ln p))
    (when (printer-loggable-info p)
      (raw-octets (printer-log p) (printer-loggable-info p))
      (raw-octets (printer-log p) (as-octets (string #\Newline)))
      (setf (printer-loggable-info p) nil))
    (setf (printer-selector p) (+ old-selector 2))
    (values)))

(defun ensure-log-file (p)
  (unless (printer-job-name p)
    (open-log-file p)))

(defun scan-typed-name (octets)
  "Area, name and extension (or NIL) of the file name typed at the start of OCTETS."
  (let ((quoted nil)
        (name (make-octet-buffer)))
    (loop for i from (or (position 32 octets :test #'/=) (length octets)) below (length octets)
          for byte = (aref octets i)
          until (and (= byte 32) (not quoted))
          do (if (= byte 34)
                 (setf quoted (not quoted))
                 (vector-push-extend byte name)))
    (let* ((text (lisptex.tokens:octets-to-string (to-octets name)))
           (slash (position #\/ text :from-end t))
           (start (if slash (1+ slash) 0))
           (dot (position #\. text :from-end t :start start)))
      (values (subseq text 0 start)
              (subseq text start dot)
              (and dot (subseq text dot))))))

(defun prompt-file-name (p kind default-extension &key (area "") (name "") (extension ""))
  "Complain that the file AREA NAME EXTENSION cannot be used and return the name typed instead.
KIND is \"input file name\" or the like."
  (let ((input-p (string= kind "input file name"))
        (host (printer-host p)))
    (print-err p (format nil "I can't ~A file `~A~A~A'."
                         (if input-p "find" "write on") area name extension))
    (cond ((callback-defined-p host :show-error-hook)
           (flush-err p)
           (run-callback host :show-error-hook))
          (t
           (when (member default-extension '(".tex" "") :test #'string=)
             (show-context p))
           (when input-p
             (tprint-nl p "(Press Enter to retry, or Control-D to exit)"))))
    (tprint-nl p "Please type another ")
    (tprint p kind)
    (when (< (printer-interaction p) +scroll-mode+)
      (fatal-error p "*** (job aborted, file error in nonstop mode)"))
    (multiple-value-bind (new-area new-name new-extension) (scan-typed-name (prompt-input p ": "))
      (concatenate 'string new-area
                   (if (string= new-name "") name new-name)
                   (or new-extension default-extension)))))

(defun file-can-be-written-p (p stream-number)
  (and (write-file-selector-p stream-number)
       (svref (printer-write-files p) stream-number)
       t))

(defun close-write-file (p stream-number)
  (let ((stream (svref (printer-write-files p) stream-number)))
    (when stream
      (close-output (printer-host p) stream)
      (setf (svref (printer-write-files p) stream-number) nil)))
  (values))

(defun try-open-write-file (p stream-number name)
  (let ((host (printer-host p)))
    (when (output-name-ok-p host name)
      (when (and (/= (printer-selector p) +term-only+) (printer-log p))
        (raw-octets (printer-log p)
                    (as-octets (format nil "~%\\openout~D = ~A~%" stream-number name))))
      (setf (svref (printer-write-files p) stream-number)
            (open-output host name stream-number)))))

(defun open-write-file (p stream-number name &key (area "") (extension ".tex"))
  "\\openout: open AREA NAME EXTENSION as a \\write stream, asking for another name as long as
that fails."
  (close-write-file p stream-number)
  (loop with full-name = (concatenate 'string area name extension)
        until (try-open-write-file p stream-number full-name)
        do (setf full-name (prompt-file-name p "output file name" ".tex"
                                             :area area :name name :extension extension)))
  (values))

(defun finalize-write-files (p)
  (dotimes (stream-number (1+ +last-file-selector+) (values))
    (close-write-file p stream-number)))

(defun write-stream-selector (number)
  "The selector \\write NUMBER stands for: negative numbers mean the transcript, numbers above
127 the terminal and the transcript."
  (cond ((minusp number) +term-only+)
        ((> number +last-file-selector+) +term-and-log+)
        (t number)))

(defun write-out (p number text)
  "Execute \\write NUMBER with the expanded TEXT."
  (let ((old-selector (printer-selector p))
        (stream (write-stream-selector number))
        (octets (as-octets text)))
    (cond ((file-can-be-written-p p stream)
           (setf (printer-selector p) stream)
           (when (callback-defined-p (printer-host p) :process-output-buffer)
             (setf octets (or (run-callback (printer-host p) :process-output-buffer octets)
                              octets))))
          (t
           (when (and (= stream +term-only+) (= old-selector +term-and-log+))
             (setf (printer-selector p) +log-only+))
           (tprint-nl p "")))
    (lprint p octets)
    (print-ln p)
    (setf (printer-selector p) old-selector)
    (values)))

(defun separate-item (p length)
  "Make room on the line for an item of LENGTH bytes, set off by a space if the line is not empty."
  (cond ((> (+ (printer-term-offset p) length) (- (printer-max-print-line p) 2))
         (print-ln p))
        ((or (plusp (printer-term-offset p)) (plusp (printer-file-offset p)))
         (print-char p 32))))

(defparameter *file-brackets*
  '((:tex "(" . ")") (:map "{" . "}") (:image "<" . ">") (:subset "<" . ">") (:font "<<" . ">>")))

(defun report-start-file (p type name)
  "Show that the engine starts reading a file; TYPE is :tex, :map, :image, :subset or :font."
  (when (printer-trace-file-names p)
    (let ((host (printer-host p))
          (bracket (cadr (assoc type *file-brackets*))))
      (cond ((callback-defined-p host :start-file) (run-callback host :start-file type name))
            ((eq type :tex)
             (separate-item p (length (as-octets name)))
             (tprint p bracket)
             (print-file-name p name)
             (update-terminal p))
            (t (tprint p bracket)
               (tprint p name)
               (update-terminal p)))))
  (values))

(defun report-stop-file (p type)
  (when (printer-trace-file-names p)
    (let ((host (printer-host p)))
      (cond ((callback-defined-p host :stop-file) (run-callback host :stop-file type))
            (t (tprint p (cddr (assoc type *file-brackets*)))
               (update-terminal p)))))
  (values))

(defun print-transcript-hint (p)
  "At the end of a run, refer the user to the transcript if it holds more than the terminal showed."
  (when (and (not (callback-defined-p (printer-host p) :stop-run))
             (or (= (printer-history p) +warning-issued+)
                 (and (/= (printer-history p) +spotless+)
                      (< (printer-interaction p) +error-stop-mode+)))
             (= (printer-selector p) +term-and-log+))
    (with-selector (p +term-only+)
      (tprint-nl p "(see the transcript file for additional information)")))
  (values))

(defun close-files-and-terminate (p)
  "Finish all output files and say where the transcript is."
  (let* ((host (printer-host p))
         (silent-p (callback-defined-p host :stop-run)))
    (finalize-write-files p)
    (when (and (printer-log p) (not silent-p))
      (print-statistics host p (printer-log p)))
    (multiple-value-bind (override-silent override-p)
        (finish-output-file host p (= (printer-history p) +fatal-error-stop+))
      (when override-p
        (setf silent-p override-silent)))
    (when (printer-log p)
      (write-byte 10 (printer-log p))
      (decf (printer-selector p) 2)
      (when (and (= (printer-selector p) +term-only+) (not silent-p))
        (tprint-nl p "Transcript written on ")
        (print-file-name p (printer-log-name p))
        (print-char p 46)
        (print-ln p))
      (close-output host (printer-log p))
      (setf (printer-log p) nil))
    (when (callback-defined-p host :wrapup-run)
      (run-callback host :wrapup-run))
    (values)))

(defun texio-write-early (p selector separator strings)
  (dolist (string strings)
    (let ((octets (as-octets string)))
      (when (/= selector +log-only+)
        (raw-octets (printer-term-out p) separator)
        (raw-octets (printer-term-out p) octets))
      (when (/= selector +term-only+)
        (setf (printer-loggable-info p)
              (if (printer-loggable-info p)
                  (concatenate 'octets (printer-loggable-info p) separator octets)
                  octets))))))

(defun texio-print (p selector strings separator print)
  (if (printer-job-name p)
      (let ((old-selector (printer-selector p)))
        (when selector
          (setf (printer-selector p) selector))
        (when (or (= (printer-selector p) +no-print+) (> (printer-selector p) +term-and-log+))
          (normalize-selector p))
        (dolist (string strings)
          (funcall print p string))
        (setf (printer-selector p) old-selector))
      (texio-write-early p (or selector +term-and-log+) separator strings))
  (values))

(defun texio-write (p selector &rest strings)
  "Lua's texio.write. SELECTOR is a selector or NIL for the current one. Before the job has a
name, the transcript part is kept until the transcript opens."
  (texio-print p selector strings (as-octets "") #'tprint))

(defun texio-write-nl (p selector &rest strings)
  "Lua's texio.write_nl."
  (texio-print p selector strings (as-octets (string #\Newline)) #'tprint-nl))
