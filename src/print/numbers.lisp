(in-package #:lisptex.print)

(defun print-chars (p string)
  "Print ASCII STRING one print_char at a time."
  (loop for char across string
        do (print-char p (char-code char)))
  (values))

(defun print-int (p n)
  (declare (type integer n))
  (print-chars p (format nil "~D" n)))

(defun print-two (p n)
  "The last two digits of N."
  (print-chars p (format nil "~2,'0D" (mod (abs n) 100))))

(defun print-hex (p n)
  "LuaTeX's print_qhex: a nonnegative integer in hexadecimal after a double quote."
  (declare (type (integer 0) n))
  (print-chars p (format nil "\"~:@(~X~)" n)))

(defun print-roman-int (p n)
  "Lowercase roman numeral; prints nothing unless N is positive. Any number of m's is allowed."
  (declare (type integer n))
  (loop for (value . numeral) in '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd")
                                   (100 . "c") (90 . "xc") (50 . "l") (40 . "xl")
                                   (10 . "x") (9 . "ix") (5 . "v") (4 . "iv") (1 . "i"))
        do (loop while (>= n value)
                 do (print-chars p numeral)
                    (decf n value)))
  (values))

(defun print-scaled (p scaled)
  (print-chars p (format-scaled scaled)))

(defun print-glue (p amount order &optional unit)
  "One component of a glue specification. ORDER is as in lisptex.arith."
  (print-scaled p amount)
  (ecase order
    (:normal (when unit (tprint p unit)))
    (:fi (tprint p "fi"))
    (:fil (tprint p "fi") (print-chars p "l"))
    (:fill (tprint p "fi") (print-chars p "ll"))
    (:filll (tprint p "fi") (print-chars p "lll"))))

(defun print-spec (p width stretch stretch-order shrink shrink-order &optional unit)
  "A whole glue specification."
  (print-scaled p width)
  (when unit (tprint p unit))
  (unless (zerop stretch)
    (tprint p " plus ")
    (print-glue p stretch stretch-order unit))
  (unless (zerop shrink)
    (tprint p " minus ")
    (print-glue p shrink shrink-order unit)))

(defun print-file-name (p name)
  "NAME without its double quotes, quoted as a whole if it contains a space."
  (let* ((octets (as-octets name))
         (quote-p (find 32 octets)))
    (when quote-p (print-char p 34))
    (loop for byte across octets
          unless (= byte 34) do (print-char p byte))
    (when quote-p (print-char p 34))
    (values)))
