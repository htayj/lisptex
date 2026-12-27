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
  (dolist (width '(60 79 80 120))
    (is equal '()
        (loop for indent from 0 to 140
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
                 :transcript t))
  (is equal '("<PROGRAM>: Bad value (-5) in environment or texmf.cnf for max_print_line, keeping 79.")
      (normalize (lines-text '("/nix/store/abc/bin/luatex: Bad value (-5) in environment or texmf.cnf for max_print_line, keeping 79."))
                 :transcript t))
  (let ((nodes-line (concatenate 'string "   2 hlist, 1 vlist, 3 rule, 4 glue, 5 kern, 6 penalty, "
                                 "10 glyph, 5 attribute, 12 glue_spec, 5 attribute_list nodes"))
        (avail-line (concatenate 'string "   avail lists: 2:5,3:1,4:2,5:1,7:3,9:2,10:1,"
                                 "11:4,12:8,13:2,14:1,15:9,16:3,17:2,18:1,19:4,20:2")))
    (dolist (width '(60 79 200))
      (let ((wrapped-stats
              (concatenate 'string
                           "a" (string #\Newline)
                           "Here is how much of LuaTeX's memory you used:" (string #\Newline)
                           " 704 strings out of 498916" (string #\Newline)
                           " 215 words of node memory still in use:" (string #\Newline)
                           (wrap-at (concatenate 'string nodes-line (string #\Newline)) width)
                           (wrap-at (concatenate 'string avail-line (string #\Newline)) width)
                           " 100 multiletter control sequences out of 65536+600000" (string #\Newline)
                           " 10i,2n,5p,100b,50s stack positions out of 10000i,1000n,20000p,200000b,200000s"
                           (string #\Newline)
                           "b" (string #\Newline)))
            (wrapped-node
              (concatenate 'string
                           " 215 words of node memory still in use:" (string #\Newline)
                           (wrap-at (concatenate 'string nodes-line (string #\Newline)) width)
                           (wrap-at (concatenate 'string avail-line (string #\Newline)) width)
                           " kept" (string #\Newline))))
        (is equal '("a" "<MEMORY STATISTICS>"
                    " 100 multiletter control sequences out of 65536+600000"
                    " 10i,2n,5p,<N>b,50s stack positions out of 10000i,1000n,20000p,200000b,200000s"
                    "b")
            (normalize wrapped-stats :transcript t) "stats width ~D" width)
        (is equal '("<NODE MEMORY>" " kept")
            (normalize wrapped-node :transcript t) "node width ~D" width)))))

(define-test written-files-keep-transcript-lookalikes
  :parent normalization
  (is equal '("This is X, Version 1") (normalize (format nil "This is X, Version 1~%"))))

(define-test statistics-lines-that-end-at-the-print-width
  :parent normalization
  (let ((nodes (format nil "   1 hlist, ~A glyph nodes" (make-string 55 :initial-element #\1)))
        (avail (format nil "   avail lists: 2:~A" (make-string 61 :initial-element #\1))))
    (is = 79 (length nodes))
    (is = 79 (length avail))
    (flet ((text (&rest lines)
             (lines-text (append '("a") lines '("b")))))
      (dolist (nodes (list nodes "   1 hlist nodes"))
        (dolist (avail (list avail "   avail lists: 2:1"))
          (is equal '("a" "<MEMORY STATISTICS>" " 100 multiletter control sequences out of 65536+600000" "b")
              (normalize (wrap-at (text "Here is how much of LuaTeX's memory you used:"
                                        " 215 words of node memory still in use:" nodes avail
                                        " 100 multiletter control sequences out of 65536+600000")
                                  79)
                         :transcript t))
          (is equal '("a" "<NODE MEMORY>" " kept" "b")
              (normalize (wrap-at (text " 215 words of node memory still in use:" nodes avail " kept") 79)
                         :transcript t)))))))

(define-test biber-elapsed-time-mask-is-scoped-to-biber-logs
  :parent normalization
  (let ((left (lines-text
               '("[0] Config.pm:324> INFO - This is Biber 2.21 (beta)"
                 "[57] Biber.pm:421> INFO - Reading 'main.bcf'"
                 "[159] Utils.pm:479> ERROR - bad entry"
                 "[42] not a biber header")))
        (right (lines-text
                '("[2] Config.pm:324> INFO - This is Biber 2.21 (beta)"
                  "[114] Biber.pm:421> INFO - Reading 'main.bcf'"
                  "[301] Utils.pm:479> ERROR - bad entry"
                  "[42] not a biber header"))))
    (is equal (normalize left :biber-log t) (normalize right :biber-log t))
    (is equal '("[<MS>] Config.pm:324> INFO - This is Biber 2.21 (beta)"
                "[<MS>] Biber.pm:421> INFO - Reading 'main.bcf'"
                "[<MS>] Utils.pm:479> ERROR - bad entry"
                "[42] not a biber header")
        (normalize left :biber-log t))
    (false (equal (normalize left) (normalize right)))
    (false (equal (normalize (lines-text '("[10] Biber.pm:421> INFO - Reading 'a.bcf'")) :biber-log t)
                  (normalize (lines-text '("[10] Biber.pm:421> INFO - Reading 'b.bcf'")) :biber-log t)))
    (false (equal (normalize (lines-text '("[10] Biber.pm:421> WARN - msg")) :biber-log t)
                  (normalize (lines-text '("[10] Biber.pm:421> INFO - msg")) :biber-log t)))
    (let ((bibtex-blg (lines-text '("This is BibTeX, Version 0.99d (TeX Live 2025/nixos.org)"
                                    "You've used 5 entries,"))))
      (is equal '("This is BibTeX, Version 0.99d (TeX Live 2025/nixos.org)"
                  "You've used 5 entries,")
          (normalize bibtex-blg :biber-log t)))))

(define-test biber-timestamp-mask-matches-only-biber-date-line
  :parent normalization
  (let ((a (lines-text '("[57] biber:342> INFO - === Sun Dec 27, 2026, 00:59:20")))
        (b (lines-text '("[53] biber:342> INFO - === Wed Jan  7, 2025, 19:05:01")))
        (extra (lines-text '("[53] biber:342> INFO - === Sun Dec 27, 2026, 00:59:20 extra")))
        (other (lines-text '("[53] other:342> INFO - === Sun Dec 27, 2026, 00:59:20"))))
    (is equal '("[<MS>] biber:342> INFO - === <TIMESTAMP>") (normalize a :biber-log t))
    (is equal (normalize a :biber-log t) (normalize b :biber-log t))
    (false (equal (normalize a) (normalize b)))
    (is equal '("[<MS>] biber:342> INFO - === Sun Dec 27, 2026, 00:59:20 extra")
        (normalize extra :biber-log t))
    (is equal '("[<MS>] other:342> INFO - === Sun Dec 27, 2026, 00:59:20")
        (normalize other :biber-log t))))

(define-test biber-temp-path-mask-preserves-file-hash-and-line
  :parent normalization
  (let ((a (lines-text
            '("[159] Utils.pm:479> ERROR - BibTeX subsystem: /home/taylor/.cache/lisptex-tmp/nix-shell.EJ75m5/biber_tmp_OLqn/3b92c3a43883b50258e417775889aed6_1973909.utf8, line 11, syntax error"
              "[160] Biber.pm:123> INFO - TEMP DIR: /tmp/biber_tmp_ab12"
              "[161] bibtex.pm:166> DEBUG - /tmp/biber_tmp_ab12/biber_Text_BibTeX_STDERR_xyz12"
              "[162] Utils.pm:285> DEBUG - /tmp/biber_tmp_ab12/biber_remote_data_source_pq987")))
        (b (lines-text
            '("[140] Utils.pm:479> ERROR - BibTeX subsystem: /var/tmp/biber_tmp_ZZ99/3b92c3a43883b50258e417775889aed6_42.utf8, line 11, syntax error"
              "[141] Biber.pm:123> INFO - TEMP DIR: /var/tmp/biber_tmp_ZZ99"
              "[142] bibtex.pm:166> DEBUG - /var/tmp/biber_tmp_ZZ99/biber_Text_BibTeX_STDERR_00001"
              "[143] Utils.pm:285> DEBUG - /var/tmp/biber_tmp_ZZ99/biber_remote_data_source_99999")))
        (diff-hash (lines-text
                    '("[140] Utils.pm:479> ERROR - BibTeX subsystem: /var/tmp/biber_tmp_ZZ99/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa_42.utf8, line 11, syntax error")))
        (diff-line (lines-text
                    '("[140] Utils.pm:479> ERROR - BibTeX subsystem: /var/tmp/biber_tmp_ZZ99/3b92c3a43883b50258e417775889aed6_42.utf8, line 12, syntax error"))))
    (is equal (normalize a :biber-log t) (normalize b :biber-log t))
    (is equal '("[<MS>] Utils.pm:479> ERROR - BibTeX subsystem: <BIBER_TMP>/3b92c3a43883b50258e417775889aed6_<PID>.utf8, line 11, syntax error"
                "[<MS>] Biber.pm:123> INFO - TEMP DIR: <BIBER_TMP>"
                "[<MS>] bibtex.pm:166> DEBUG - <BIBER_TMP>/biber_Text_BibTeX_STDERR_<TMP>"
                "[<MS>] Utils.pm:285> DEBUG - <BIBER_TMP>/biber_remote_data_source_<TMP>")
        (normalize a :biber-log t))
    (false (equal (first (normalize a :biber-log t)) (first (normalize diff-hash :biber-log t))))
    (false (equal (first (normalize a :biber-log t)) (first (normalize diff-line :biber-log t))))
    (false (equal (normalize a) (normalize b)))
    (is equal '("ERROR - BibTeX subsystem: <BIBER_TMP>/3b92c3a43883b50258e417775889aed6_<PID>.utf8, line 11")
        (normalize (lines-text '("ERROR - BibTeX subsystem: /tmp/biber_tmp_OLqn/3b92c3a43883b50258e417775889aed6_99.utf8, line 11"))
                   :tool-output t))))
