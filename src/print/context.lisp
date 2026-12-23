(in-package #:lisptex.print)

(defstruct line-context
  "An input level that reads lines. NAME follows LuaTeX: 0 is the terminal, 1 to 17 a \\read
stream, 18 to 20 \\scantokens, 21 Lua, and anything larger a file. FILE-NAME is what the
editor should open."
  (name 0 :type (integer 0))
  (file-name nil)
  (line 0 :type integer)
  (buffer (make-array 0 :element-type 'octet) :type octets)
  (start 0 :type fixnum)
  (loc 0 :type fixnum)
  (limit -1 :type fixnum))

(defstruct token-context
  "An input level that reads a token list. TYPE is LuaTeX's token_type; CS names the macro of a
macro level."
  (type 3 :type (integer 0))
  (cs 0 :type integer)
  (tokens #() :type vector)
  (start 0 :type fixnum)
  (loc 0 :type fixnum)
  (end 0 :type fixnum))

(defconstant +backed-up+ 3)
(defconstant +macro+ 5)

(defun token-context-exhausted-p (level)
  (>= (token-context-loc level) (token-context-end level)))

(defun print-token-context-type (p level)
  (let ((type (token-context-type level)))
    (if (= type +macro+)
        (progn (print-ln p)
               (print-cs p (token-context-cs level)))
        (tprint-nl p (case type
                       (0 "<argument> ")
                       ((1 2) "<template> ")
                       (3 (if (token-context-exhausted-p level)
                              "<recently read> "
                              "<to be read again> "))
                       (4 "<inserted text> ")
                       (6 "<output> ")
                       (7 "<everypar> ")
                       (8 "<everymath> ")
                       (9 "<everydisplay> ")
                       (10 "<everyhbox> ")
                       (11 "<everyvbox> ")
                       (12 "<everyjob> ")
                       (13 "<everycr> ")
                       (14 "<mark> ")
                       (15 "<everyeof> ")
                       (16 "<write> ")
                       (17 "<local> ")
                       (t "?"))))))

(defun print-line-context-type (p level outermost-p)
  (let ((name (line-context-name level)))
    (cond ((zerop name) (tprint-nl p (if outermost-p "<*>" "<insert> ")))
          ((<= name 17)
           (tprint-nl p "<read ")
           (if (= name 17)
               (print-char p 42)
               (print-int p (1- name)))
           (print-char p 62))
          (t (tprint-nl p "l.")
             (print-int p (line-context-line level))))
    (print-char p 32)))

(defun pseudoprint-line (p level)
  (let* ((buffer (line-context-buffer level))
         (limit (line-context-limit level))
         (end-line-char (end-line-char (printer-host p)))
         (end (if (and (< -1 limit (length buffer)) (eql (aref buffer limit) end-line-char))
                  limit
                  (min (1+ limit) (length buffer)))))
    (loop for i from (line-context-start level) below end
          do (when (= i (line-context-loc level))
               (set-trick-count p))
             (print-char p (aref buffer i)))))

(defun print-trick-range (p start end)
  "Print the pseudoprinted bytes START to END, completing a UTF-8 sequence that END cuts and
dropping stray bytes."
  (let ((buffer (printer-trick-buffer p))
        (size (printer-error-line p)))
    (loop for q from start below end
          for lead = (aref buffer (mod q size))
          for length = (cond ((< lead 128) 1) ((< lead 194) 0) ((< lead 224) 2)
                             ((< lead 240) 3) ((< lead 245) 4) (t 0))
          do (loop for i below length
                   do (print-char p (aref buffer (mod (+ q i) size)))))))

(defun show-context-level (p level outermost-p)
  (setf (printer-tally p) 0)
  (etypecase level
    (line-context (print-line-context-type p level outermost-p))
    (token-context (print-token-context-type p level)))
  (let ((l (printer-tally p))
        (half (printer-half-error-line p))
        (width (printer-error-line p)))
    (setf (printer-tally p) 0
          (printer-trick-count p) +unbounded-trick-count+)
    (with-selector (p +pseudo+)
      (etypecase level
        (line-context (pseudoprint-line p level))
        (token-context
         (show-token-list p (token-context-tokens level)
                          :start (token-context-start level) :end (token-context-end level)
                          :mark (token-context-loc level) :limit 100000))))
    (when (= (printer-trick-count p) +unbounded-trick-count+)
      (set-trick-count p))
    (let* ((first (printer-first-count p))
           (m (- (min (printer-tally p) (printer-trick-count p)) first))
           (cropped-p (> (+ l first) half))
           (n (if cropped-p half (+ l first))))
      (when cropped-p
        (tprint p "..."))
      (print-trick-range p (if cropped-p (+ l first (- half) 3) 0) first)
      (print-ln p)
      (loop repeat n do (print-char p 32))
      (print-trick-range p first (if (<= (+ m n) width)
                                     (+ first m)
                                     (+ first (- width n 3))))
      (when (> (+ m n) width)
        (tprint p "...")))))

(defun show-context (p)
  "Show where the scanner is, from the innermost input level out to the current file."
  (loop with levels = (context-levels (printer-host p))
        with shown = -1
        with context-lines = (error-context-lines (printer-host p))
        for (level . outer) on levels
        for innermost-p = t then nil
        for outermost-p = (null outer)
        for bottom-line-p = (and (line-context-p level)
                                 (or outermost-p (> (line-context-name level) 21)))
        do (setf (printer-base-level p) level
                 (printer-base-level-outermost-p p) outermost-p)
           (cond ((or innermost-p bottom-line-p (< shown context-lines))
                  (when (or innermost-p
                            (line-context-p level)
                            (/= (token-context-type level) +backed-up+)
                            (not (token-context-exhausted-p level)))
                    (show-context-level p level outermost-p)
                    (incf shown)))
                 ((= shown context-lines)
                  (tprint-nl p "...")
                  (incf shown)))
        until bottom-line-p)
  (values))
