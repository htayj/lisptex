(in-package :lisptex.harness)

(defparameter *print-line-widths* '(79 80)
  "Where LuaTeX breaks lines on the terminal and, by an off-by-one of its own, strings in the log.")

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
                           (member (- position line-start) *print-line-widths*)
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

(defun drop-wrapped-block (lines prefix)
  "LINES without the leading ones that begin with PREFIX, or that continue a line of node counts
broken at the print width: of a statistics block only that line goes through the printer."
  (loop with continued = nil
        while (and lines (or continued (uiop:string-prefix-p prefix (first lines))))
        do (let ((line (pop lines)))
             (setf continued (and (or continued (uiop:string-prefix-p "   " line))
                                  (member (length line) *print-line-widths*)
                                  t))))
  lines)

(defun drop-node-memory (lines)
  "LINES without the rest of a node memory report: up to its line of free lists, and what follows
that if the line was broken at the print width."
  (let ((lists (position-if (lambda (line) (uiop:string-prefix-p "   avail lists:" line)) lines
                            :end (min 8 (length lines)))))
    (cond ((null lists) (drop-block lines "   "))
          ((member (length (nth lists lines)) *print-line-widths*) (nthcdr (+ lists 2) lines))
          (t (nthcdr (1+ lists) lines)))))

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

(defun normalize (text &key directory transcript)
  "Return the lines of TEXT with volatile content masked. TRANSCRIPT enables the rules that only
apply to terminal and log output."
  (let* ((masked (mask-addresses (if directory (mask-directory text directory) text)))
         (lines (split-lines masked)))
    (if transcript
        (mapcar #'mask-pdf-size (mask-statistics (mask-banner lines)))
        lines)))
