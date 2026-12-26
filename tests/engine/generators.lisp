(in-package :lisptex.engine.tests)

;;; Every family is a setup (lines defining the helpers its statements use), a generator of one
;;; statement and a renderer from a statement to lines. Statements only reach main control through
;;; \message, \show, \showthe, \write and assignments, so a program stays inside the macro
;;; processor unless error recovery spills tokens. An \outer macro expands to a \message, since
;;; the recovery from its forbidden uses runs it in main control.

;;; Macro definitions and calls.

(defparameter *delimiters* #("." "," ";" "\\relax " "ab" "!" ": " "\\o "))
(defparameter *arguments* #("a" "{b}" "{}" "{c d}" "{{e}}" "f g" "\\o " "{\\o h}" "1" "{a.b}"))
(defparameter *macro-setup* '("\\def\\o{O}"))

(def-generator macro-statement ()
  (generator (tuple (integer 0 15)
                    (integer 0 3)
                    (list (tuple (integer 0 3) (integer 0 7)) :max-length 5)
                    (list (integer 0 14) :max-length 8)
                    (list (integer 0 9) :max-length 5)
                    (integer 0 14)
                    (integer 0 5))))

(defun render-macro (statement)
  (destructuring-bind (prefix kind parameters body arguments fault extras) statement
    (let* ((count (length parameters))
           (delimiter (lambda (parameter)
                        (destructuring-bind (style index) parameter
                          (if (>= style 2) (pick *delimiters* index) ""))))
           (brace-delimited (= extras 0))
           (outer (>= prefix 14))
           (prefixes (if outer
                         (format nil "~:[~;\\long~]\\outer" (oddp prefix))
                         (format nil "~:[~;\\long~]~:[~;\\global~]~:[~;\\protected~]"
                                 (logbitp 0 prefix) (logbitp 1 prefix) (logbitp 2 prefix))))
           (parameter-text
             (format nil "~{~A~}~:[~;#~]"
                     (loop for parameter in parameters
                           for i from 1
                           collect (format nil "#~D~A" i (funcall delimiter parameter)))
                     brace-delimited))
           (body-text
             (format nil "~{~A~}"
                     (loop for atom in body
                           collect (cond ((< atom 9)
                                          (if (zerop count) "x" (format nil "#~D" (1+ (mod atom count)))))
                                         (t (pick #("y" "z" "{w}" "\\o " "-" " ") (- atom 9)))))))
           (call
             (format nil "\\m ~{~A~}~:[~;{}~]"
                     (loop for parameter in parameters
                           for i from 0
                           for argument = (if (< i (length arguments))
                                              (pick *arguments* (nth i arguments))
                                              "a")
                           collect (format nil "~A~A~A"
                                           (if (and (= fault 1) (= i 0)) "\\par " "")
                                           argument
                                           (if (and (= fault 0) (= i (1- count)))
                                               ""
                                               (funcall delimiter parameter))))
                     brace-delimited)))
      (append
       (list (format nil "~A~A\\m~A{~:[~A~;\\message{<~A>}~]}" prefixes
                     (pick #("\\def" "\\gdef" "\\edef" "\\xdef") kind)
                     parameter-text outer body-text)
             "\\show\\m")
       (when outer (list call))
       (list (if (= fault 2)
                 "\\message{[\\m]}"
                 (format nil "\\message{~:[[~A]~;~A~]}" outer call))
             (format nil "\\edef\\r{~A}\\show\\r" call))))))

;;; Conditional trees.

(defparameter *condition-setup* '("\\def\\ta{A}\\def\\tb{A}\\def\\tc{C}"))
(defparameter *condition-tokens* #("\\ta" "\\tb" "\\tc" "\\relax" "a" "b" "\\undefinedx"))

(defun condition-tree-generator (depth)
  "Trees are built to an explicit DEPTH; a leaf is a letter or, rarely, a stray \\else, \\fi or \\or."
  (if (<= depth 0)
      (generator (or (integer 0 25) (integer 0 29)))
      (generator (or (integer 0 25)
                     (integer 0 29)
                     (condition-node-generator depth)
                     (condition-node-generator depth)))))

(defun condition-node-generator (depth)
  (generator (tuple (integer 0 11) (integer 0 5) (integer -3 3) (integer -3 3)
                    (condition-tree-generator (1- depth)) (condition-tree-generator (1- depth))
                    (integer 0 3))))

(def-generator condition-statement ()
  (generator (tuple (condition-node-generator 3) (integer 0 5))))

(defun render-condition-tree (tree)
  (if (integerp tree)
      (if (< tree 26)
          (string (code-char (+ 97 tree)))
          (pick #("\\else " "\\fi " "\\or " "\\relax ") (- tree 26)))
      (destructuring-bind (kind unless a b then else omit-else) tree
        (let ((relation (pick "<=>" (+ a b 6)))
              (token-a (pick *condition-tokens* (+ a 3)))
              (token-b (pick *condition-tokens* (+ b 3))))
          (format nil "~:[~;\\unless~]~A~A~:[\\else ~A~;~*~]\\fi "
                  (= unless 0)
                  (ecase kind
                    (0 (format nil "\\ifnum~D~C~D " a relation b))
                    (1 (format nil "\\ifodd~D " a))
                    (2 (format nil "\\ifx~A~A " token-a token-b))
                    (3 (format nil "\\if\\noexpand~A\\noexpand~A " token-a token-b))
                    (4 (format nil "\\ifcat~A~A"
                               (pick #("a" "b" "1" "\\relax" "\\noexpand\\ta") (+ a 3))
                               (pick #("a" "b" "1" "\\relax" "\\noexpand\\ta") (+ b 3))))
                    (5 (if (oddp a) "\\iftrue " "\\iffalse "))
                    (6 (format nil "\\ifdefined~A " token-a))
                    (7 (format nil "\\ifcsname ~A\\endcsname "
                               (pick #("ta" "nope" "relax" "t\\ta") (+ a 3))))
                    (8 (format nil "\\ifdim~Dpt~C~D.5pt " a relation b))
                    (9 (format nil "\\ifcase~D ~A\\or " a (render-condition-tree then)))
                    (10 (pick #("\\ifvmode " "\\ifhmode " "\\ifmmode " "\\ifinner ") (+ a 3)))
                    (11 (format nil "\\ifabsnum~D~C~D " a relation b)))
                  (render-condition-tree (if (= kind 9) else then))
                  (= omit-else 0)
                  (render-condition-tree else))))))

(defun render-condition (statement)
  (destructuring-bind (tree tracing) statement
    (let ((text (render-condition-tree tree)))
      (append (when (= tracing 0) (list "\\tracingifs=1 \\tracingonline=1 "))
              (list (format nil "\\message{~A}" text)
                    (format nil "\\edef\\r{~A}\\show\\r" text))
              (when (= tracing 0) (list "\\tracingifs=0 \\tracingonline=0 "))))))

;;; Expression trees.

(def-generator expression-leaf ()
  (generator (or (integer -9 9)
                 (integer 0 3)
                 (integer -70000 70000)
                 (integer 2147483640 2147483647))))

(defun expression-tree-generator (depth)
  (if (<= depth 0)
      (generator (expression-leaf))
      (generator (or (expression-leaf)
                     (expression-node-generator depth)
                     (expression-node-generator depth)))))

(defun expression-node-generator (depth)
  (generator (tuple (integer 0 3)
                    (expression-tree-generator (1- depth)) (expression-tree-generator (1- depth))
                    (integer 0 3))))

(def-generator expression-statement ()
  (generator (tuple (integer 0 3) (expression-node-generator 4) (integer 0 2))))

(defun render-expression (tree leaf)
  "Render TREE for \\numexpr when LEAF is NIL; otherwise LEAF renders the dimension-like leaves
and the right operand of a product or quotient is an integer subexpression."
  (if (integerp tree)
      (if leaf (funcall leaf tree) (format nil "~D" tree))
      (destructuring-bind (operator left right parentheses) tree
        (let ((text (format nil "~A~C~A"
                            (render-expression left leaf)
                            (char "+-*/" operator)
                            (if (and leaf (>= operator 2))
                                (format nil "\\numexpr ~A\\relax " (render-expression right nil))
                                (render-expression right leaf)))))
          (if (= parentheses 0) text (format nil "(~A)" text))))))

(defun render-expression-statement (statement)
  (destructuring-bind (kind tree style) statement
    (let* ((small (lambda (n) (rem n 4000)))
           (text
             (ecase kind
               (0 (format nil "\\numexpr ~A\\relax" (render-expression tree nil)))
               (1 (format nil "\\dimexpr ~A\\relax"
                          (render-expression
                           tree (lambda (n) (format nil "~D.~Dpt" (funcall small n) (mod n 7))))))
               (2 (format nil "\\glueexpr ~A\\relax"
                          (render-expression
                           tree (lambda (n)
                                  (format nil "~Dpt plus ~Dpt minus ~D~A"
                                          (funcall small n) (mod n 5) (mod n 3)
                                          (pick #("pt" "fil" "fill" "filll") n))))))
               (3 (format nil "\\muexpr ~A\\relax"
                          (render-expression
                           tree (lambda (n)
                                  (format nil "~Dmu plus ~D~A" (funcall small n) (mod n 4)
                                          (pick #("mu" "fil") n)))))))))
      (ecase style
        (0 (list (format nil "\\message{\\the~A}" text)))
        (1 (list (format nil "\\showthe~A" text)))
        (2 (list (format nil "~A=~A \\message{\\the~:*~:*~A}"
                         (pick #("\\count1" "\\dimen1" "\\skip1" "\\muskip1") kind) text)))))))

;;; Register traffic.

(def-generator register-operation ()
  (generator (tuple (integer 0 4) (integer 0 2) (integer 0 4)
                    (or (integer -9 9) (integer -70000 70000) (integer 1073741800 1073741900))
                    (integer 0 3) (integer 0 9))))

(def-generator register-statement ()
  (generator (tuple (list (register-operation) :max-length 8) (integer 0 5))))

(defparameter *register-dump*
  "\\message{\\the\\count0 ,\\the\\count1 ,\\the\\dimen0 ,\\the\\dimen1 ,\\the\\skip0 ,\\the\\muskip0 ,\\the\\toks0 ,\\the\\toks1 }")

(defun render-register (statement)
  (destructuring-bind (operations tracing) statement
    (let ((lines '())
          (open '()))
      (flet ((emit (control &rest arguments) (push (apply #'format nil control arguments) lines)))
        (when (= tracing 0)
          (emit "\\tracingassigns=1 \\tracingrestores=1 \\tracinggroups=1 \\tracingonline=1 "))
        (dolist (operation operations)
          (destructuring-bind (kind register action operand global group) operation
            (case group
              (0 (push "}" open) (emit "{"))
              (1 (when open (emit "~A" (pop open))))
              (2 (push "\\endgroup" open) (emit "\\begingroup"))
              (3 (emit "~A" *register-dump*)))
            (let* ((name (format nil "~A~D" (pick #("\\count" "\\dimen" "\\skip" "\\muskip" "\\toks") kind)
                                 register))
                   (value (ecase kind
                            (0 (format nil "~D" operand))
                            (1 (format nil "~Dpt" (rem operand 20000)))
                            (2 (format nil "~Dpt plus ~Dpt minus ~Dfil" (rem operand 9000) (mod operand 7)
                                       (mod operand 3)))
                            (3 (format nil "~Dmu plus ~Dfill" (rem operand 9000) (mod operand 5)))
                            (4 (format nil "{t~D}" (mod operand 100)))))
                   (prefix (if (= global 0) "\\global" "")))
              (cond ((= kind 4)
                     (if (= action 0)
                         (emit "~A~A=~A" prefix name value)
                         (emit "~A~A=\\expandafter{\\the~A x}" prefix name name)))
                    (t (ecase action
                         (0 (emit "~A~A=~A " prefix name value))
                         (1 (emit "~A\\advance~A by ~A " prefix name value))
                         (2 (emit "~A\\multiply~A by ~D " prefix name (rem operand 50)))
                         (3 (emit "~A\\divide~A by ~D " prefix name (rem operand 50)))
                         (4 (emit "~A~A=~A~D " prefix name
                                  (pick #("\\count" "\\dimen" "\\skip" "\\muskip") kind)
                                  (mod (1+ register) 3))))
                       (emit "\\showthe~A" name))))))
        (dolist (closer open) (emit "~A" closer))
        (when (= tracing 0)
          (emit "\\tracingassigns=0 \\tracingrestores=0 \\tracinggroups=0 \\tracingonline=0 "))
        (emit "~A" *register-dump*))
      (nreverse lines))))

;;; Control sequence name construction.

(defparameter *csname-setup* '("\\def\\p{pq}\\def\\q{\\p r}\\def\\x{X}\\count1=7 "))
(defparameter *csname-pieces*
  #("a" "b" "1" "\\string\\x " "\\number 12 " "\\p " "\\romannumeral 3 " " " "\\string~" "\\q "
    "\\relax " "\\the\\count1 "))

(def-generator csname-statement ()
  (generator (tuple (integer 0 7)
                    (list (or (integer 0 9) (integer 0 11)) :max-length 5)
                    (integer 0 99))))

(defun render-csname (statement)
  (destructuring-bind (operation pieces tag) statement
    (let ((name (format nil "\\csname ~{~A~}\\endcsname"
                        (mapcar (lambda (piece) (pick *csname-pieces* piece)) pieces)))
          (inner (format nil "~{~A~}" (mapcar (lambda (piece) (pick *csname-pieces* piece)) pieces))))
      (ecase operation
        (0 (list (format nil "\\expandafter\\def~A{B~D}" name tag)
                 (format nil "\\message{~A}" name)))
        (1 (list (format nil "\\message{\\expandafter\\string~A}" name)))
        (2 (list (format nil "\\message{\\ifcsname ~A\\endcsname y\\else n\\fi}" inner)))
        (3 (list (format nil "\\expandafter\\show~A" name)))
        (4 (list (format nil "\\message{\\expandafter\\meaning~A}" name)))
        (5 (list (format nil "\\expandafter\\let~A=\\p \\message{~:*~A}" name)))
        (6 (list (format nil "\\message{\\ifcsname ~A\\endcsname\\expandafter\\string\\lastnamedcs\\fi}"
                         inner)))
        (7 (list (format nil "\\edef\\r{\\begincsname ~A\\endcsname}\\show\\r" inner)
                 (format nil "\\message{\\expandafter\\ifx~A\\relax r\\else d\\fi}" name)))))))

;;; Grouping.

(defparameter *group-setup*
  '("\\def\\A{\\message{A}}\\def\\B{\\message{B}}\\def\\v{V}\\count1=1 "))

(defun group-tree-generator (depth)
  (if (<= depth 0)
      (generator (integer 0 11))
      (generator (or (integer 0 11)
                     (tuple (integer 0 9)
                            (list (group-tree-generator (1- depth)) :max-length 4))))))

(def-generator group-statement ()
  (generator (list (group-tree-generator 3) :max-length 5)))

(defun render-group-tree (tree depth)
  (if (integerp tree)
      (list (pick (vector (format nil "\\def\\v{L~D}" depth)
                          "\\gdef\\v{G}"
                          (format nil "\\count1=~D " (+ 10 depth))
                          "\\global\\count1=7 "
                          "\\aftergroup\\A"
                          "\\message{\\v:\\the\\count1:\\the\\currentgrouplevel:\\the\\currentgrouptype}"
                          "\\afterassignment\\A\\count2=3 "
                          "\\showgroups"
                          "\\aftergroup\\B\\aftergroup\\A"
                          "\\catcode`\\!=11 \\message{\\the\\catcode`\\!}"
                          "\\edef\\v{\\v x}"
                          "\\let\\w=\\v \\message{\\meaning\\w}")
                  tree))
      (destructuring-bind (kind children) tree
        (multiple-value-bind (opener closer)
            (case kind
              ((0 1 2 3) (values "{" "}"))
              ((4 5 6 7) (values "\\begingroup" "\\endgroup"))
              (8 (values "\\begingroup" "}"))
              (t (values "{" "\\endgroup")))
          (append (list opener)
                  (loop for child in children append (render-group-tree child (1+ depth)))
                  (list closer))))))

(defun render-group (statement)
  (append (loop for tree in statement append (render-group-tree tree 0))
          (list "\\message{\\v:\\the\\count1:\\the\\catcode`\\!}"
                "\\directlua{texio.write_nl('stk='..status.max_in_stack)}")))

;;; Token list operations.

(defparameter *text-setup* '("\\def\\x{X}\\def\\y{\\x\\x}\\count1=7 "))
(defparameter *text-atoms*
  #("a" "B" "\\x " "{c}" "~" " " "\\relax " "1" "\\y " "\\noexpand\\x " "\\string\\x "
    "\\the\\count1 " "\\unexpanded{\\x}" "#"))

(def-generator text-statement ()
  (generator (tuple (integer 0 13)
                    (list (or (integer 0 12) (integer 0 13)) :max-length 6)
                    (integer -5 5000))))

(defun render-text (statement)
  (destructuring-bind (operation atoms number) statement
    (let ((text (format nil "~{~A~}" (mapcar (lambda (atom) (pick *text-atoms* atom)) atoms))))
      (list
       (ecase operation
         (0 (format nil "\\message{~A}" text))
         (1 (format nil "\\edef\\r{~A}\\show\\r" text))
         (2 (format nil "\\uppercase{\\message{~A}}" text))
         (3 (format nil "\\lowercase{\\def\\r{~A}}\\show\\r" text))
         (4 (format nil "\\message{\\detokenize{~A}}" text))
         (5 (format nil "\\toks0={~A}\\message{\\the\\toks0}\\showthe\\toks0" text))
         (6 (format nil "\\message{\\expanded{~A}}" text))
         (7 (format nil "\\scantokens{\\message{~A}}" text))
         (8 (format nil "\\def\\r{~A}\\message{\\meaning\\r}" text))
         (9 (format nil "\\immediate\\write16{~A}" text))
         (10 (format nil "\\xdef\\r{~A}\\message{\\expandafter\\string\\r}" text))
         (11 (format nil "\\showtokens{~A}" text))
         (12 (format nil "\\message{\\romannumeral~D \\number~D \\number\\numexpr~D*2\\relax}"
                     number number number))
         (13 (format nil "\\message{\\expandafter\\expandafter\\expandafter\\string\\y ~A}" text)))))))

;;; Files: \write, \read, \readline, \input.

(def-generator file-statement ()
  (generator (tuple (list (list (integer 0 12) :max-length 5) :min-length 1 :max-length 4)
                    (list (integer 0 3) :max-length 6)
                    (integer 0 3))))

(defun render-file (statement)
  (destructuring-bind (written reads wrapper) statement
    (flet ((text (atoms)
             (format nil "~{~A~}" (mapcar (lambda (atom) (pick *text-atoms* atom)) atoms))))
      (append (list "\\immediate\\openout1=side.tex ")
              (loop for atoms in written
                    collect (if (= wrapper 0)
                                (format nil "\\immediate\\write1{\\noexpand\\message{~A}}" (text atoms))
                                (format nil "\\immediate\\write1{~A}" (text atoms))))
              (list "\\immediate\\closeout1 " "\\openin2=side.tex ")
              (loop for kind in reads
                    collect (ecase kind
                              (0 "\\read2 to\\r \\show\\r")
                              (1 "\\readline2 to\\r \\show\\r")
                              (2 "\\message{\\ifeof2 E\\else N\\fi}")
                              (3 "\\global\\read2 to\\r \\message{\\meaning\\r}")))
              (list "\\closein2 ")
              (when (= wrapper 0) (list "\\input side.tex " "\\message{back}"))))))

;;; Programs.

(defparameter *families*
  (list (list *macro-setup* #'render-macro)
        (list *condition-setup* #'render-condition)
        (list '() #'render-expression-statement)
        (list '() #'render-register)
        (list *csname-setup* #'render-csname)
        (list *group-setup* #'render-group)
        (list *text-setup* #'render-text)
        (list *text-setup* #'render-file)))

(defun family-program (index statements)
  (destructuring-bind (setup render) (nth index *families*)
    (program (append setup (loop for statement in statements append (funcall render statement))))))

(defparameter *family-names*
  '(:macro :condition :expression :register :csname :group :text :file))

(defun mixed-program (statements)
  (program (append (remove-duplicates (loop for (setup) in *families* append setup)
                                      :test #'string= :from-end t)
                   (loop for (name statement) in statements
                         append (funcall (second (nth (position name *family-names*) *families*))
                                         statement)))))

(def-generator mixed-statement ()
  (generator (or (tuple :macro (macro-statement))
                 (tuple :condition (condition-statement))
                 (tuple :expression (expression-statement))
                 (tuple :register (register-statement))
                 (tuple :csname (csname-statement))
                 (tuple :group (group-statement))
                 (tuple :text (text-statement))
                 (tuple :file (file-statement)))))
