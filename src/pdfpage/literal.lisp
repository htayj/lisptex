(in-package #:lisptex.pdfpage)

(defun octets-prefix-p (prefix octets start)
  (let ((end (+ start (length prefix))))
    (and (<= end (length octets))
         (loop for char across prefix
               for i from start
               always (= (char-code char) (aref octets i))))))

(defun parse-special (octets)
  "The literal mode and text start of a pdf: special, or NIL."
  (when (or (octets-prefix-p "pdf:" octets 0) (octets-prefix-p "PDF:" octets 0))
    (loop for (prefix . mode) in '(("direct:" . :direct) ("page:" . :page) ("text:" . :text)
                                   ("raw:" . :raw) ("origin:" . :origin))
          when (octets-prefix-p prefix octets 4)
            return (values mode (+ 4 (length prefix)))
          finally (return (values :origin 4)))))

(defun set-literal-mode (w mode x y)
  "Bring the stream into the state MODE asks for (Lua literals, pdf.print, virtual fonts)."
  (declare (type literal-mode mode) (type position-sp x y))
  (ecase mode
    (:origin (enter-page-mode w)
     (move-page-origin w x y))
    (:page (enter-page-mode w))
    (:text (enter-text-mode w))
    (:font (enter-font-mode w))
    (:direct (leave-array w)
     (setf (page-writer-need-matrix-p w) t))
    (:raw (leave-array w))
    (:special (fail "bad literal mode")))
  nil)

(defun put-prepared-literal (w octets mode x y &key (start 0))
  (when (eq mode :font)
    (fail "bad literal mode"))
  (set-literal-mode w (if (eq mode :text) :font mode) x y)
  (write-bytes w (if (zerop start) octets (subseq octets start)))
  (put-byte w 10))

(defun put-literal (w octets mode x y &key lua-p)
  "Write OCTETS as \\pdfextension literal does. LUA-P marks data set from Lua, whose
:text mode stays inside the text object. Mode :special parses a \\special."
  (declare (type page-writer w) (type octets octets) (type literal-mode mode)
           (type position-sp x y))
  (if lua-p
      (progn (set-literal-mode w mode x y)
             (write-bytes w octets)
             (put-byte w 10))
      (let ((octets (take-string w octets)))
        (if (eq mode :special)
            (multiple-value-bind (mode start) (parse-special octets)
              (cond (mode (put-prepared-literal w octets mode x y :start start))
                    ((not (or (octets-prefix-p "src:" octets 0) (octets-prefix-p "SRC:" octets 0)))
                     (warn-user w nil "Non-PDF special ignored!"))))
            (put-prepared-literal w octets mode x y))))
  nil)

(defun put-save (w x y)
  (declare (type position-sp x y))
  (push (make-saved-position x y (when (eq (page-writer-kind w) :page)
                                   (length (page-writer-matrices w))))
        (page-writer-positions w))
  (put-prepared-literal w (ascii "q") :origin x y)
  nil)

(defun put-restore (w x y)
  (declare (type position-sp x y))
  (let ((saved (pop (page-writer-positions w))))
    (if (null saved)
        (warn-user w "pdf backend" "'restore' is missing a 'save'")
        (let ((dx (- x (saved-position-x saved)))
              (dy (- y (saved-position-y saved))))
          (unless (and (zerop dx) (zerop dy))
            (warn-user w "pdf backend" "misplaced 'restore' by (~dsp, ~dsp)" dx dy))
          (when (saved-position-matrix-depth saved)
            (setf (fill-pointer (page-writer-matrices w))
                  (min (saved-position-matrix-depth saved) (length (page-writer-matrices w))))))))
  (put-prepared-literal w (ascii "Q") :origin x y)
  nil)

(defun put-matrix (w octets x y)
  "Write the \\pdfextension setmatrix whose four numbers are OCTETS."
  (declare (type octets octets) (type position-sp x y))
  (let ((string (take-string w octets)))
    (when (eq (page-writer-kind w) :page)
      (let ((values (scan-matrix string)))
        (if values
            (push-matrix w values x y)
            (let ((capturing-p (page-writer-capturing-output-p w)))
              (setf (page-writer-capturing-output-p w) t)
              (warn-user w "pdf backend" "unrecognized format of setmatrix: ~a"
                         (map 'string #'code-char string))
              (setf (page-writer-capturing-output-p w) capturing-p)))))
    (let ((printed (take-string w (empty-octets))))
      (put-prepared-literal w (concatenate 'octets string printed (ascii " 0 0 cm")) :origin x y)))
  nil)
