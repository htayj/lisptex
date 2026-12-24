(in-package :lisptex.pdfe.tests)

;;; Programs are lists of lines of Lua, which use the functions of case.lua.

(defparameter *kinds* '("pdfe.dictionary" "pdfe.array" "pdfe.stream" "pdfe.reference"))

(defun an-object (&rest kinds)
  "An expression for an object of one of KINDS, or now and then something else. Functions that take
any userdata for what they expect must not get that."
  (if (chance 0.95)
      (format nil "pick('~a',~d)" (nth (random (length kinds)) kinds) (between 1 40))
      (pick "nil" "1" "'x'" (format nil "pick('~a',1)" (nth (random 4) *kinds*)))))

(defun an-index () (princ-to-string (pick 0 1 1 2 2 3 4 5 (between -2 30))))

(defun a-key ()
  (pick "'Type'" "'Kids'" "'Parent'" "'Resources'" "'Length'" "'MediaBox'" "'Contents'" "'K1'"
        "'Nothing'" "nil" "true" "'1'"))

(defun a-flag () (pick "" "" ",true" ",false"))

(defun getter-step ()
  (let* ((kind (pick "pdfe.dictionary" "pdfe.array" "pdfe.reference"))
         (object (an-object kind)))
    (format nil "call('~a',~a,~a~a)"
            (pick "getstring" "getinteger" "getnumber" "getboolean" "getname" "getdictionary"
                  "getarray" "getstream")
            object
            (cond ((string= kind "pdfe.array") (if (chance 0.9) (an-index) (a-key)))
                  ((chance 0.7) (format nil "key(~a,~d)" object (between 1 9)))
                  (t (if (chance 0.5) (a-key) (an-index))))
            (a-flag))))

(defun container-step ()
  (flet ((key-of (kind)
           (let ((object (an-object kind)))
             (values object (pick (an-index) (a-key)
                                  (format nil "key(~a,~d)" object (between 1 9)))))))
    (ecase (random 9)
      (0 (multiple-value-bind (object key) (key-of "pdfe.dictionary")
           (format nil "call('getfromdictionary',~a,~a)" object key)))
      (1 (format nil "call('getfromarray',~a,~a)" (an-object "pdfe.array") (an-index)))
      (2 (format nil "if pick('pdfe.stream',1) then call('getfromstream',pick('pdfe.stream',~d),~a) end"
                 (between 1 9) (pick (an-index) (a-key))))
      (3 (format nil "call('getfromreference',~a)" (an-object "pdfe.reference")))
      (4 (format nil "call('dictionarytotable',~a~a)" (an-object "pdfe.dictionary") (a-flag)))
      (5 (format nil "call('arraytotable',~a~a)" (an-object "pdfe.array") (a-flag)))
      (6 (multiple-value-bind (object key) (key-of (pick "pdfe.dictionary" "pdfe.array"
                                                         "pdfe.stream"))
           (format nil "index(~a,~a)" object key)))
      (7 (format nil "size(~a)" (apply #'an-object *kinds*)))
      (8 (format nil "call('getbox',~a,~a)" (an-object "pdfe.dictionary")
                 (pick "'MediaBox'" "'CropBox'" "'ArtBox'" "'Type'" "1"))))))

(defun stream-step ()
  (let ((stream (an-object "pdfe.stream")))
    (case (random 5)
      (0 (format nil "call('readwholestream',~a~a)" stream (a-flag)))
      (1 (format nil "call('openstream',~a~a)" stream (a-flag)))
      ((2 3) (format nil "call('readfromstream',~a)" stream))
      (4 (format nil "call('closestream',~a)" stream)))))

(defun document-step ()
  (pick "facts()" "index(doc(),'Catalog')" "index(doc(),'trailer')" "index(doc(),'Info')"
        "index(doc(),'pages')" "index(doc(),'other')" "index(doc(),1)"
        (format nil "call('getpage',doc(),~a)" (an-index))
        (format nil "call('type',~a)" (apply #'an-object *kinds*))
        "call('getsize','x')" "call('getpages',1)"
        (format nil "call('unencrypt',doc()~a)"
                (pick "" ",'user'" ",nil,'owner'" ",'wrong','owner'" ",'wrong'" ",'user','owner'"))))

(defun random-step ()
  (pick (getter-step) (getter-step) (getter-step) (container-step) (container-step)
        (container-step) (stream-step) (stream-step) (document-step)))

(defun random-program ()
  (append (when (chance 0.3) (list "call('unencrypt',doc(),'user','owner')"))
          (list "facts()")
          (when (chance 0.7) (list "walk()"))
          (loop repeat (between 5 30) collect (random-step))))

;;; Content streams for the scanner. Keys of dictionaries are names, and arrays and dictionaries are
;;; closed, as LuaTeX uses pointers that lead nowhere otherwise.

(defun random-operand (depth)
  (case (random (if (plusp depth) 9 7))
    (0 (princ-to-string (between -1000 1000)))
    (1 (pick "0.5" "-1.25" ".5" "3." "-.75" "1.2.5" "0.123456789"))
    (2 (pick "/Name" "/A#20B" "/F1"))
    (3 (pick "(text)" "(a(b)c)" "(\\101\\7\\n\\(\\q)" "()" "(\\53x)"))
    (4 (pick "<48656c>" "<4 8 6>" "<>"))
    (5 (pick "true" "false"))
    (6 (format nil "% comment~%1"))
    (7 (format nil "[ ~{~a ~}]" (loop repeat (random 4) collect (random-operand (1- depth)))))
    (8 (format nil "<< ~{/K~a ~a ~}>>" (loop repeat (random 3)
                                             append (list (random 5) (random-operand (1- depth))))))))

(defun random-content ()
  (with-output-to-string (s)
    (loop repeat (between 1 8)
          do (if (chance 0.1)
                 (format s "BI /W 1 /H 2 ID ~a~%EI " (pick "abc" "a EI b" (format nil "x~%Ey") ""))
                 (format s "~{~a ~}~a~a" (loop repeat (random 5) collect (random-operand 2))
                         (pick "Tj" "cm" "q" "Do" "T*" "'") (pick " " (string #\Newline)))))
    (when (chance 0.05) (write-string (pick ") q " "> q " "~") s))))

(defun lua-string (text)
  (format nil "'~{\\~3,'0d~}'" (map 'list #'char-code text)))

(defun scan-step (content)
  (format nil "scan(~a,~:*~a,{~{'~a'~^,~}})" (lua-string content) (random-methods)))

(defun random-methods ()
  (loop repeat (between 1 5)
        collect (pick "pop" "pop" "popnumber" "popname" "popstring" "poparray" "popdictionary"
                      "popboolean" "popNumber" "popArray" "popDict")))
