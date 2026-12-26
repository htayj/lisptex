(in-package :lisptex.harness.tests)

(define-test nodedump :parent harness)

(defun sample (name)
  (asdf:system-relative-pathname "lisptex-harness" (concatenate 'string "samples/" name)))

(defun dump (source &rest options)
  (let* ((run (apply #'run-engine (reference-engine) source :level 2 options))
         (nodes (cdr (assoc "main.nodes" (run-files run) :test #'string=))))
    (values (and nodes (normalize nodes)) run)))

(defun count-matching (prefix lines)
  (count-if (lambda (line) (uiop:string-prefix-p prefix (string-left-trim " " line))) lines))

(define-test every-page-is-dumped
  :parent nodedump
  (let ((nodes (dump (sample "pages.tex"))))
    (is = 3 (count-matching "shipout " nodes))
    (true (find-if (lambda (line) (search "attr={5=12}" line)) nodes))
    (true (find-if (lambda (line) (search "name=\"cmr10\"" line)) nodes))
    (dolist (kind '("glyph:" "glue:" "kern:" "rule:" "math:" "hlist:" "vlist:"
                    "whatsit.special:" "whatsit.write:" ".leader"))
      (true (plusp (count-matching kind nodes)) "~A nodes are dumped" kind))))

(define-test dimensions-are-integers
  :parent nodedump
  (let ((nodes (dump (sample "pages.tex"))))
    (dolist (field '(" width=" " height=" " depth=" " kern=" " shift=" " effective="))
      (true (loop for line in nodes
                  for start = (search field line)
                  always (or (null start)
                             (let* ((value (+ start (length field)))
                                    (end (or (position #\Space line :start value) (length line))))
                               (handler-case (parse-integer line :start value :end end)
                                 (parse-error () nil)))))
            "~A is in scaled points" field))))

(define-test dimensions-are-exact
  :parent nodedump
  (let ((nodes (dump '("\\input plain"
                       "\\shipout\\hbox to 30pt{\\hskip 5pt plus 1fil\\kern 3sp\\hskip 0pt plus 1fil}"
                       "\\end"))))
    (true (find-if (lambda (line) (and (search "hlist:" line) (search "width=1966080" line))) nodes))
    (true (find-if (lambda (line) (search " kern=3" line)) nodes))
    (let ((effective (loop for line in nodes
                           for start = (search "effective=" line)
                           when start
                             collect (parse-integer line :start (+ start 10) :junk-allowed t))))
      (is = 2 (length effective))
      (true (<= (abs (- (- 1966080 3) (reduce #'+ effective))) 2)))))

(define-test every-box-specification-is-accepted
  :parent nodedump
  (multiple-value-bind (nodes run)
      (dump '("\\input plain"
              "\\setbox3\\hbox{q}\\setbox4\\vbox to 20pt{\\hrule\\vfil\\hrule}"
              "\\shipout\\copy3 \\shipout\\box3 \\shipout\\box3"
              "\\shipout\\vtop{\\hbox{a}}\\shipout\\vsplit4 to 10pt"
              "\\setbox5\\vbox{\\hbox{z}\\global\\setbox6\\lastbox}\\shipout\\box6"
              "\\end"))
    (is = 5 (count-matching "shipout " nodes))
    (true (search "(5 pages" (run-terminal run)))))

(define-test loading-the-dumper-does-not-change-the-output
  :parent nodedump
  (flet ((dvi (level)
           (cdr (assoc "main.dvi" (run-files (run-engine (reference-engine) (sample "pages.tex")
                                                         :level level))
                       :test #'string=))))
    (true (plusp (length (dvi 1))))
    (is string= (dvi 1) (dvi 2))))

(define-test dumping-does-not-expand-delayed-writes
  :parent nodedump
  (let ((run (nth-value 1 (dump '("\\input plain"
                                  "\\directlua{hits=0}"
                                  "\\immediate\\openout4=\\jobname.aux"
                                  "\\shipout\\vbox{\\write4{\\directlua{hits=hits+1 tex.print(hits)}}}"
                                  "\\end")))))
    (is equal '("1") (normalize (cdr (assoc "main.aux" (run-files run) :test #'string=))))))
