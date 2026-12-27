(in-package :lisptex.harness)

(defun split-lines (text)
  (loop with start = 0
        for end = (position #\Newline text :start start)
        while (or end (< start (length text)))
        collect (subseq text start end)
        while end
        do (setf start (1+ end))))

(defun join-lines (lines)
  (format nil "~{~A~%~}" lines))

(defun match-wrapped (needle text start)
  "Match NEEDLE at START in TEXT, ignoring newlines inside the match.
Return the end position and the number of newlines skipped, or NIL."
  (loop with position = start
        with newlines = 0
        for character across needle
        do (loop while (and (> position start) (< position (length text))
                            (char= #\Newline (char text position)))
                 do (incf position)
                    (incf newlines))
           (unless (and (< position (length text)) (char= character (char text position)))
             (return nil))
           (incf position)
        finally (return (values position newlines))))

(defun mask-directory (text directory)
  (with-output-to-string (output)
    (loop with position = 0
          for candidate = (position #\/ text :start position)
          while candidate
          do (write-string text output :start position :end candidate)
             (multiple-value-bind (end newlines) (match-wrapped directory text candidate)
               (cond (end
                      (write-string "<WORKDIR>" output)
                      (loop repeat newlines do (terpri output))
                      (setf position end))
                     (t
                      (write-char #\/ output)
                      (setf position (1+ candidate)))))
          finally (write-string text output :start position))))

(defun address-end (text start)
  "End of the hexadecimal address whose digits begin at START, following one break at the print width."
  (let ((line-start (let ((newline (position #\Newline text :end start :from-end t)))
                      (if newline (1+ newline) 0)))
        (digits 0)
        (position start))
    (loop while (and (< position (length text)) (< digits 12))
          do (let ((character (char text position)))
               (cond ((digit-char-p character 16)
                      (incf digits))
                     ((and (char= character #\Newline)
                           (>= (- position line-start) 60)
                           (< (1+ position) (length text))
                           (digit-char-p (char text (1+ position)) 16)))
                     (t (return)))
               (incf position)))
    (and (>= digits 6) position)))

(defun mask-addresses (text)
  (with-output-to-string (output)
    (loop with position = 0
          for candidate = (position #\: text :start position)
          while candidate
          do (let* ((digits (or (match-wrapped ": 0x" text candidate) (1+ candidate)))
                    (end (and (> digits (1+ candidate)) (address-end text digits))))
               (write-string text output :start position :end digits)
               (cond (end
                      (write-string "<ADDRESS>" output)
                      (when (find #\Newline text :start digits :end end)
                        (terpri output))
                      (setf position end))
                     (t (setf position digits))))
          finally (write-string text output :start position))))

(defun banner-line-p (line)
  (and (uiop:string-prefix-p "This is " line) (search ", Version " line)))

(defun mask-banner (lines)
  (let ((banner (position-if #'banner-line-p lines :end (min 5 (length lines)))))
    (if banner
        (append (subseq lines 0 banner)
                (list (if (search "(INITEX)" (nth banner lines)) "<BANNER> (INITEX)" "<BANNER>"))
                (nthcdr (1+ banner) lines))
        lines)))

(defparameter *statistics-blocks*
  '(("Here is how much of " . "<MEMORY STATISTICS>")
    ("PDF statistics: " . "<PDF STATISTICS>")))

(defun node-memory-line-p (line)
  (and (uiop:string-prefix-p " " line)
       (uiop:string-suffix-p line " words of node memory still in use:")))

(defun drop-block (lines prefix)
  (member-if-not (lambda (line) (uiop:string-prefix-p prefix line)) lines))

(defun avail-continuation-p (line)
  (and (plusp (length line))
       (every (lambda (c) (or (digit-char-p c) (char= c #\:) (char= c #\,))) line)))

(defun wrapped-continuation-p (line kind)
  (and (>= (length line) 60)
       (ecase kind
         (:nodes (not (uiop:string-suffix-p line " nodes")))
         (:avail t))))

(defun drop-wrapped-block (lines prefix)
  "LINES without the leading ones that begin with PREFIX, or that continue a line of node counts
broken at the print width: of a statistics block only that line goes through the printer."
  (loop with mode = nil
        while lines
        for line = (first lines)
        do (cond ((eq mode :nodes)
                  (pop lines)
                  (setf mode (and (wrapped-continuation-p line :nodes) :nodes)))
                 ((and (eq mode :avail) (avail-continuation-p line))
                  (pop lines)
                  (setf mode (and (wrapped-continuation-p line :avail) :avail)))
                 ((uiop:string-prefix-p prefix line)
                  (pop lines)
                  (setf mode (cond ((uiop:string-prefix-p "   avail lists:" line)
                                    (and (wrapped-continuation-p line :avail) :avail))
                                   ((uiop:string-prefix-p "   " line)
                                    (and (wrapped-continuation-p line :nodes) :nodes))
                                   (t nil))))
                 (t (return)))
           (when (and (null mode) (>= (length line) 60) (equal "" (first lines)))
             (pop lines))
           (when (and (eq mode :avail) (equal "" (first lines)))
             (pop lines)
             (setf mode nil)))
  lines)

(defun drop-node-memory (lines)
  "LINES without the rest of a node memory report: up to its line of free lists, and what follows
that if the line was broken at the print width."
  (let ((lists (position-if (lambda (line) (uiop:string-prefix-p "   avail lists:" line)) lines
                            :end (min 16 (length lines)))))
    (cond ((null lists) (drop-block lines "   "))
          (t
           (let ((avail-line (nth lists lines))
                 (rest (nthcdr (1+ lists) lines)))
             (loop while (and (>= (length avail-line) 60)
                              rest
                              (avail-continuation-p (first rest)))
                   do (setf avail-line (pop rest)))
             (if (and (<= 79 (length avail-line) 80) (equal "" (first rest)))
                 (rest rest)
                 rest))))))

(defun mask-between (line start end)
  "LINE with what stands between the texts START and END masked."
  (let* ((from (+ (search start line) (length start)))
         (to (search end line :start2 from)))
    (concatenate 'string (subseq line 0 from) "<N>" (subseq line to))))

(defun compared-statistics-line (line)
  "What of LINE of a statistics block both engines have to agree on, if anything: the number of
control sequences, the number of fonts, and the largest use of every stack but the buffer."
  (cond ((not (uiop:string-prefix-p " " line)) nil)
        ((search " multiletter control sequences out of " line) line)
        ((and (search " font" line) (search " using " line) (uiop:string-suffix-p line " bytes"))
         (mask-between line " using " " bytes"))
        ((search "s stack positions out of " line) (mask-between line "p," "b,"))))

(defun mask-statistics (lines)
  "The statistics blocks are masked but for what compared-statistics-line keeps."
  (loop while lines
        for line = (pop lines)
        for block = (assoc-if (lambda (prefix) (uiop:string-prefix-p prefix line)) *statistics-blocks*)
        append (cond (block
                      (let ((rest (drop-wrapped-block lines " ")))
                        (prog1 (cons (cdr block)
                                     (remove nil (mapcar #'compared-statistics-line
                                                         (ldiff lines rest))))
                          (setf lines rest))))
                     ((node-memory-line-p line)
                      (setf lines (drop-node-memory lines))
                      (list "<NODE MEMORY>"))
                     (t (list line)))))

(defun mask-pdf-size (line)
  (let ((comma (and (uiop:string-prefix-p "Output written on " line)
                    (search ".pdf (" line)
                    (uiop:string-suffix-p line " bytes).")
                    (position #\, line :from-end t))))
    (if comma
        (concatenate 'string (subseq line 0 comma) ", <SIZE> bytes).")
        line)))

(defun mask-bad-value (line)
  (let ((marker (search ": Bad value (" line)))
    (if (and marker (search ") in environment or texmf.cnf for " line :start2 marker))
        (concatenate 'string "<PROGRAM>" (subseq line marker))
        line)))

(defun ascii-digits-p (text start end)
  (and (< start end)
       (loop for i from start below end
             always (let ((c (char text i))) (char<= #\0 c #\9)))))

(defun ascii-hex-p (text start end)
  (and (< start end)
       (loop for i from start below end
             always (let ((c (char text i)))
                      (or (char<= #\0 c #\9) (char<= #\a c #\f) (char<= #\A c #\F))))))

(defun temp-name-char-p (c)
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (char= c #\_) (char= c #\-)))

(defun biber-file-char-p (c)
  (or (temp-name-char-p c) (char= c #\.)))

(defun biber-path-delimiter-p (c)
  (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline) (char= c #\Return)
      (char= c #\') (char= c #\") (char= c #\() (char= c #\)) (char= c #\,)
      (char= c #\;) (char= c #\:)))

(defparameter *biber-log-levels* '("INFO" "WARN" "ERROR" "FATAL" "DEBUG" "TRACE"))

(defparameter *biber-weekdays* '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))

(defparameter *biber-months*
  '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defun biber-log-header-end (line)
  (let ((len (length line)))
    (when (and (> len 6) (char= (char line 0) #\[))
      (let ((close (position #\] line :start 1)))
        (when (and close
                   (ascii-digits-p line 1 close)
                   (< (+ close 2) len)
                   (char= (char line (1+ close)) #\Space))
          (let* ((file-start (+ close 2))
                 (colon (position #\: line :start file-start)))
            (when (and colon
                       (> colon file-start)
                       (loop for i from file-start below colon
                             always (biber-file-char-p (char line i))))
              (let ((gt (position #\> line :start (1+ colon))))
                (when (and gt
                           (ascii-digits-p line (1+ colon) gt)
                           (< (+ gt 2) len)
                           (char= (char line (1+ gt)) #\Space))
                  (let* ((lvl-start (+ gt 2))
                         (dash (search " - " line :start2 lvl-start)))
                    (when (and dash
                               (member (subseq line lvl-start dash) *biber-log-levels*
                                       :test #'string=))
                      (values close colon gt (+ dash 3)))))))))))))

(defun mask-biber-elapsed (line)
  (multiple-value-bind (close colon gt msg-start) (biber-log-header-end line)
    (declare (ignore colon gt))
    (if msg-start
        (concatenate 'string "[<MS>" (subseq line close))
        line)))

(defun mask-biber-timestamp (line)
  (let ((marker (search "> INFO - === " line)))
    (if marker
        (let* ((ts-start (+ marker (length "> INFO - === ")))
               (prefix-end marker)
               (colon (position #\: line :end prefix-end :from-end t)))
          (if (and colon
                   (ascii-digits-p line (1+ colon) prefix-end)
                   (>= colon 7)
                   (string= line "] biber" :start1 (- colon 7) :end1 colon)
                   (= (- (length line) ts-start) 26)
                   (member (subseq line ts-start (+ ts-start 3)) *biber-weekdays* :test #'string=)
                   (char= (char line (+ ts-start 3)) #\Space)
                   (member (subseq line (+ ts-start 4) (+ ts-start 7)) *biber-months* :test #'string=)
                   (char= (char line (+ ts-start 7)) #\Space)
                   (let ((d1 (char line (+ ts-start 8)))
                         (d2 (char line (+ ts-start 9))))
                     (and (or (char= d1 #\Space) (char<= #\0 d1 #\9))
                          (char<= #\0 d2 #\9)))
                   (string= line ", " :start1 (+ ts-start 10) :end1 (+ ts-start 12))
                   (ascii-digits-p line (+ ts-start 12) (+ ts-start 16))
                   (string= line ", " :start1 (+ ts-start 16) :end1 (+ ts-start 18))
                   (ascii-digits-p line (+ ts-start 18) (+ ts-start 20))
                   (char= (char line (+ ts-start 20)) #\:)
                   (ascii-digits-p line (+ ts-start 21) (+ ts-start 23))
                   (char= (char line (+ ts-start 23)) #\:)
                   (ascii-digits-p line (+ ts-start 24) (+ ts-start 26)))
              (concatenate 'string (subseq line 0 ts-start) "<TIMESTAMP>")
              line))
        line)))

(defun scan-temp-suffix (text start)
  (loop with i = start
        while (and (< i (length text)) (temp-name-char-p (char text i)))
        do (incf i)
        finally (return i)))

(defun mask-biber-temp-paths (text)
  (let ((len (length text)))
    (with-output-to-string (output)
      (loop with pos = 0
            for marker = (search "/biber_tmp_" text :start2 pos)
            while marker
            do (let* ((suffix-start (+ marker (length "/biber_tmp_")))
                      (dir-end (scan-temp-suffix text suffix-start))
                      (path-start (loop for i downfrom marker above pos
                                        when (biber-path-delimiter-p (char text (1- i)))
                                          return i
                                        finally (return pos))))
                 (cond
                   ((and (> dir-end suffix-start)
                         (< path-start len)
                         (char= (char text path-start) #\/))
                    (write-string text output :start pos :end path-start)
                    (write-string "<BIBER_TMP>" output)
                    (cond
                      ((and (<= (+ dir-end 39) len)
                            (char= (char text dir-end) #\/)
                            (ascii-hex-p text (1+ dir-end) (+ dir-end 33))
                            (char= (char text (+ dir-end 33)) #\_))
                       (let* ((pid-start (+ dir-end 34))
                              (pid-end (loop for i from pid-start below len
                                             while (char<= #\0 (char text i) #\9)
                                             finally (return i))))
                         (if (and (> pid-end pid-start)
                                  (<= (+ pid-end 5) len)
                                  (string= text ".utf8" :start1 pid-end :end1 (+ pid-end 5)))
                             (progn
                               (write-char #\/ output)
                               (write-string text output :start (1+ dir-end) :end (+ dir-end 33))
                               (write-string "_<PID>.utf8" output)
                               (setf pos (+ pid-end 5)))
                             (setf pos dir-end))))
                      ((let ((prefix "/biber_Text_BibTeX_STDERR_"))
                         (and (<= (+ dir-end (length prefix)) len)
                              (string= text prefix :start1 dir-end :end1 (+ dir-end (length prefix)))))
                       (let ((end (scan-temp-suffix text (+ dir-end (length "/biber_Text_BibTeX_STDERR_")))))
                         (write-string "/biber_Text_BibTeX_STDERR_<TMP>" output)
                         (setf pos end)))
                      ((let ((prefix "/biber_remote_data_source_"))
                         (and (<= (+ dir-end (length prefix)) len)
                              (string= text prefix :start1 dir-end :end1 (+ dir-end (length prefix)))))
                       (let ((end (scan-temp-suffix text (+ dir-end (length "/biber_remote_data_source_")))))
                         (write-string "/biber_remote_data_source_<TMP>" output)
                         (setf pos end)))
                      (t (setf pos dir-end))))
                   (t
                    (write-string text output :start pos :end suffix-start)
                    (setf pos suffix-start))))
            finally (write-string text output :start pos)))))

(defun normalize (text &key directory transcript biber-log tool-output)
  "Return the lines of TEXT with volatile content masked. TRANSCRIPT enables the rules that only
apply to terminal and log output. BIBER-LOG enables biber .blg timing, timestamp, and temporary
path masks. TOOL-OUTPUT enables temporary path masks for tool stdout/stderr."
  (let* ((temp-masked (if (or biber-log tool-output transcript)
                          (mask-biber-temp-paths text)
                          text))
         (masked (mask-addresses (if directory (mask-directory temp-masked directory) temp-masked)))
         (lines (split-lines masked)))
    (cond
      (transcript
       (mapcar (lambda (line) (mask-bad-value (mask-pdf-size line)))
               (mask-statistics (mask-banner lines))))
      (biber-log
       (mapcar (lambda (line) (mask-biber-timestamp (mask-biber-elapsed line))) lines))
      (t lines))))
