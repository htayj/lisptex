(in-package :lisptex.pdffont-t1)

(defparameter +standard-names+
  (let ((names (make-glyph-names)))
    (flet ((fill-from (start &rest list)
             (loop for name in list
                   for code from start
                   when name do (setf (svref names code) name))))
      (fill-from #x20 "space" "exclam" "quotedbl" "numbersign" "dollar" "percent" "ampersand"
                 "quoteright" "parenleft" "parenright" "asterisk" "plus" "comma" "hyphen"
                 "period" "slash" "zero" "one" "two" "three" "four" "five" "six" "seven"
                 "eight" "nine" "colon" "semicolon" "less" "equal" "greater" "question" "at")
      (loop for code from (char-code #\A) to (char-code #\Z)
            do (fill-from code (string (code-char code)))
               (fill-from (+ code 32) (string (code-char (+ code 32)))))
      (fill-from #x5b "bracketleft" "backslash" "bracketright" "asciicircum" "underscore"
                 "quoteleft")
      (fill-from #x7b "braceleft" "bar" "braceright" "asciitilde")
      (fill-from #xa1 "exclamdown" "cent" "sterling" "fraction" "yen" "florin" "section"
                 "currency" "quotesingle" "quotedblleft" "guillemotleft" "guilsinglleft"
                 "guilsinglright" "fi" "fl" nil "endash" "dagger" "daggerdbl" "periodcentered"
                 nil "paragraph" "bullet" "quotesinglbase" "quotedblbase" "quotedblright"
                 "guillemotright" "ellipsis" "perthousand" nil "questiondown" nil "grave"
                 "acute" "circumflex" "tilde" "macron" "breve" "dotaccent" "dieresis" nil
                 "ring" "cedilla" nil "hungarumlaut" "ogonek" "caron" "emdash")
      (fill-from #xe1 "AE" nil "ordfeminine")
      (fill-from #xe8 "Lslash" "Oslash" "OE" "ordmasculine")
      (fill-from #xf1 "ae" nil nil nil "dotlessi")
      (fill-from #xf8 "lslash" "oslash" "oe" "germandbls"))
    names))

(defun standard-glyph-name (code)
  (svref +standard-names+ code))

(defconstant +escape+ 32 "Added to the second byte of a two-byte charstring command.")
(defconstant +return+ 11)

(defparameter +fixed-arity-commands+
  (let ((table (make-array 256 :initial-element nil)))
    (loop for (command arity)
            on (list 1 2 3 2 4 1 5 2 6 1 7 1 8 6 13 2 21 2 22 1 30 4 31 4
                     (+ +escape+ 1) 6 (+ +escape+ 2) 6 (+ +escape+ 6) 5 (+ +escape+ 7) 4
                     (+ +escape+ 33) 2)
          by #'cddr
          do (setf (svref table command) arity))
    table)
  "Commands that need exactly this many operands on the stack and then clear it.")

(defparameter +token-pairs+
  '((" RD" "NP") (" -|" "|") (" RD" "noaccess put") (" -|" "noaccess put")))

(defun store-charstring (t1 entry)
  (declare (type type1 t1) (type charstring entry))
  (let* ((line (t1-line t1))
         (start (t1-data-start t1))
         (tail (position 10 line :start (+ start (t1-data-length t1)))))
    (setf (cs-data entry) (subseq line (- start 4) (1+ tail))
          (cs-length entry) (t1-data-length t1)
          (cs-valid-p entry) t)))

(defun find-token-pair (data)
  (find-if (lambda (pair)
             (destructuring-bind (open close) pair
               (and (loop for c across open for byte across data
                          always (= byte (char-code c)))
                    (suffix-p data (length data) close))))
           +token-pairs+))

(defun subr-entry (t1 number)
  (let ((subrs (or (t1-subrs t1) #())))
    (unless (< -1 number (length subrs))
      (fail-type1 "Subrs array: entry index out of range '~d'" number))
    (svref subrs number)))

(defun store-subr (t1)
  (let* ((text (octets-text (t1-line t1) 0 (t1-data-start t1)))
         (number (scan-number text (1+ (position #\Space text))))
         (entry (subr-entry t1 number)))
    (store-charstring t1 entry)
    (unless (t1-token-pair t1)
      (setf (t1-token-pair t1) (find-token-pair (cs-data entry))))))

(defun store-glyph (t1 limit)
  (let* ((text (octets-text (t1-line t1) 0 (t1-data-start t1)))
         (name (subseq text (min 1 (position #\Space text)) (position #\Space text)))
         (entry (make-charstring)))
    (when (>= (length (t1-glyphs t1)) limit)
      (fail-type1 "CharStrings dict: more entries than dict size '~d'" limit))
    (setf (cs-name entry) name)
    (store-charstring t1 entry)
    (vector-push-extend entry (t1-glyphs t1))
    (unless (gethash name (t1-glyphs-by-name t1))
      (setf (gethash name (t1-glyphs-by-name t1)) entry))))

(defun append-return (entry)
  "End ENTRY's charstring with a return command, keeping what follows the data."
  (declare (type charstring entry))
  (let* ((data (cs-data entry))
         (end (+ 4 (cs-length entry)))
         (plain (crypt data +charstring-key+ 4 end :decrypt))
         (fixed (concatenate 'octets plain (list +return+))))
    (setf (cs-data entry)
          (concatenate 'octets (subseq data 0 4)
                       (crypt fixed +charstring-key+ 0 (length fixed) :encrypt)
                       (subseq data end)))
    (incf (cs-length entry))))

(defun mark-glyph (t1 name)
  (let ((entry (gethash name (t1-glyphs-by-name t1))))
    (cond ((null entry) (complain "type 1" "glyph '~a' undefined" name))
          ((not (cs-used-p entry))
           (setf (cs-used-p entry) t)
           (mark-dependencies t1 entry (format nil "CharString (/~a)" name))))))

(defun mark-subr (t1 number)
  "Marks a subr and what it calls. A subr already marked is still interpreted, because it
may leave operands on the stack or change the hint replacement subr."
  (let ((entry (subr-entry t1 number)))
    (when (cs-valid-p entry)
      (setf (cs-used-p entry) t)
      (unless (eql (mark-dependencies t1 entry (format nil "Subr '~d'" number)) +return+)
        (complain "type 1"
                  "last command in subr '~d' is not a RETURN; I will add it now but please consider fixing the font"
                  number)
        (append-return entry)))
    (cs-valid-p entry)))

(defun mark-accented-parts (t1 base accent)
  (let ((names (list (standard-glyph-name (logand base 255))
                     (standard-glyph-name (logand accent 255))))
        (descriptor (t1-descriptor t1)))
    (dolist (name names) (mark-glyph t1 name))
    (unless (map-entry-cid-keyed-p (descriptor-map-entry descriptor))
      (dolist (name names)
        (setf (gethash name (descriptor-glyphs descriptor)) t)))))

(defun mark-dependencies (t1 entry label)
  "Interpret ENTRY far enough to mark the subrs and accent parts it uses; returns its last
command."
  (declare (type type1 t1) (type charstring entry))
  (let* ((plain (crypt (cs-data entry) +charstring-key+ 4 (+ 4 (cs-length entry)) :decrypt))
         (i (min (t1-len-iv t1) (length plain)))
         (stack (t1-stack t1))
         (last-command nil))
    (declare (type octets plain) (type index i))
    (labels ((bad (control &rest arguments)
               (fail-type1 "~a: ~?" label control arguments))
             (next ()
               (when (>= i (length plain)) (bad "unexpected end of data"))
               (prog1 (aref plain i) (incf i)))
             (operand (value)
               (unless (vector-push value stack) (bad "stack overflow")))
             (need (count)
               (unless (<= 0 count (fill-pointer stack))
                 (bad "invalid access '~d' to stack, '~d' entries" count (fill-pointer stack))))
             (from-top (n)
               (need n)
               (aref stack (- (fill-pointer stack) n)))
             (drop (count)
               (need count)
               (decf (fill-pointer stack) count))
             (check-arity (arity)
               (let ((depth (fill-pointer stack)))
                 (unless (= depth arity)
                   (bad "~:[more~;less~] arguments on stack '~d' than required '~d'"
                        (< depth arity) depth arity))))
             (number-from (byte)
               (cond ((<= byte 246) (- byte 139))
                     ((<= byte 250) (+ (ash (- byte 247) 8) 108 (next)))
                     ((<= byte 254) (- (+ (ash (- byte 251) 8) 108 (next))))
                     (t (let ((value 0))
                          (loop repeat 4 do (setf value (logior (ash value 8) (next))))
                          (if (logbitp 31 value) (- value (ash 1 32)) value)))))
             (call-subr ()
               (let ((number (from-top 1)))
                 (drop 1)
                 (unless (mark-subr t1 number) (bad "cannot call subr '~d'" number))))
             (call-other-subr ()
               (when (= (from-top 1) 3)
                 (setf (t1-last-hint-subr t1) (from-top 3)))
               (drop (+ 2 (from-top 2))))
             (execute (command)
               (let ((arity (and (< command 256) (svref +fixed-arity-commands+ command))))
                 (setf last-command command)
                 (when arity (check-arity arity))
                 (case command
                   (10 (call-subr))
                   (11)
                   (#.(+ 32 12) (drop 2) (operand 0))
                   (#.(+ 32 16) (call-other-subr))
                   (#.(+ 32 17) (operand (t1-last-hint-subr t1)))
                   (#.(+ 32 6)
                    (let ((base (aref stack 3)) (accent (aref stack 4)))
                      (setf (fill-pointer stack) 0)
                      (mark-accented-parts t1 base accent)))
                   ((9 14 #.(+ 32 0)) (setf (fill-pointer stack) 0))
                   (t (unless arity (bad "command not valid: ~d" command))
                      (setf (fill-pointer stack) 0))))))
      (loop while (< i (length plain))
            do (let ((byte (next)))
                 (cond ((>= byte 32) (operand (number-from byte)))
                       ((= byte 12) (execute (+ +escape+ (next))))
                       (t (execute byte))))))
    last-command))
