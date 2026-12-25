(in-package :lisptex.harness.tests)

(define-test normalization :parent harness)

(defun wrap-at (text width)
  "Break TEXT every WIDTH characters of a line, as TeX does when printing."
  (with-output-to-string (output)
    (loop with column = 0
          for character across text
          do (write-char character output)
             (setf column (if (char= character #\Newline) 0 (1+ column)))
             (when (= column width)
               (terpri output)
               (setf column 0)))))

(define-test directories-are-masked-however-they-wrap
  :parent normalization
  (property (list (integer 0 200))
            (value)
    (let ((lines (mapcar (lambda (n) (make-string n :initial-element #\x)) value)))
      (flet ((render (directory)
               (wrap-at (format nil "~{~A ~A/file~%~}"
                                (loop for line in lines collect line collect directory))
                        79)))
        (let ((left (normalize (render "/tmp/lisptex-abc/run0") :directory "/tmp/lisptex-abc/run0"))
              (right (normalize (render "/tmp/lisptex-xyz/run1") :directory "/tmp/lisptex-xyz/run1")))
          (and (equal left right)
               (= (length lines)
                  (count-if (lambda (line) (search "<WORKDIR>" line)) left))))))))

(define-test addresses-are-masked-however-they-wrap
  :parent normalization
  (dolist (width '(79 80))
    (is equal '()
        (loop for indent from 0 to 100
              unless (flet ((render (address)
                              (wrap-at (format nil "~Atable: 0x~A) tail~%"
                                               (make-string indent :initial-element #\-) address)
                                       width)))
                       (equal (normalize (render "5c842c71bc60")) (normalize (render "7fd004de6fcb"))))
                collect indent)
        "indents at width ~D" width)))

(define-test ordinary-text-is-untouched
  :parent normalization
  (property (list (string))
            (lines)
    (let ((lines (mapcar (lambda (line) (remove #\Newline line)) lines)))
      (equal lines (normalize (lines-text lines) :directory "/tmp/lisptex-abc/run0"
                                                 :transcript t))))
  (is equal '("table: 0x12") (normalize (format nil "table: 0x12~%")))
  (is equal '("no final newline") (normalize "no final newline")))

(define-test engine-specific-lines-are-masked
  :parent normalization
  (is equal '("<BANNER> (INITEX)" " restricted" "**a.tex")
      (normalize (lines-text '("This is LuaTeX, Version 1.22.0 (TeX Live)  (INITEX)  23 DEC 2026 06:55"
                               " restricted" "**a.tex"))
                 :transcript t))
  (is equal '("a" "<MEMORY STATISTICS>" "b")
      (normalize (lines-text '("a" "Here is how much of LuaTeX's memory you used:"
                               " 704 strings out of 498916" "   avail lists: 2:5" "b"))
                 :transcript t))
  (is equal '("a" "<MEMORY STATISTICS>" " 22968 multiletter control sequences out of 65536+600000"
              " 29 fonts using <N> bytes"
              " 35i,5n,37p,<N>b,142s stack positions out of 10000i,1000n,20000p,200000b,200000s" "b")
      (normalize (lines-text '("a" "Here is how much of LuaTeX's memory you used:"
                               " 704 strings out of 498916" "   avail lists: 2:5"
                               " 22968 multiletter control sequences out of 65536+600000"
                               " 29 fonts using 4063279 bytes"
                               " 35i,5n,37p,126b,142s stack positions out of 10000i,1000n,20000p,200000b,200000s"
                               "b"))
                 :transcript t))
  (is equal '("<NODE MEMORY>" " kept")
      (normalize (lines-text '(" 215 words of node memory still in use:" "   2 hlist"
                               "   avail lists: 2:5" " kept"))
                 :transcript t))
  (is equal '("Output written on main.pdf (1 page, <SIZE> bytes).")
      (normalize (lines-text '("Output written on main.pdf (1 page, 11166 bytes)."))
                 :transcript t))
  (is equal '("Output written on main.dvi (1 page, 420 bytes).")
      (normalize (lines-text '("Output written on main.dvi (1 page, 420 bytes)."))
                 :transcript t)))

(define-test written-files-keep-transcript-lookalikes
  :parent normalization
  (is equal '("This is X, Version 1") (normalize (format nil "This is X, Version 1~%"))))
