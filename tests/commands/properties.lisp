(in-package #:lisptex.commands.tests)

;;; Random definitions: the pair each one gives a control sequence and its printed meaning.

(define-test properties)

(defparameter *char-commands*
  `((1 . ,+left-brace-cmd+) (2 . ,+right-brace-cmd+) (3 . ,+math-shift-cmd+)
    (4 . ,+tab-mark-cmd+) (6 . ,+mac-param-cmd+) (7 . ,+sup-mark-cmd+)
    (8 . ,+sub-mark-cmd+) (10 . ,+spacer-cmd+) (11 . ,+letter-cmd+)
    (12 . ,+other-char-cmd+)))

(defparameter *register-kinds*
  `((:count "countdef" ,+assign-int-cmd+ ,+count-base+)
    (:dimen "dimendef" ,+assign-dimen-cmd+ ,+scaled-base+)
    (:skip "skipdef" ,+assign-glue-cmd+ ,+skip-base+)
    (:muskip "muskipdef" ,+assign-mu-glue-cmd+ ,+mu-skip-base+)
    (:toks "toksdef" ,+assign-toks-cmd+ ,+toks-base+)
    (:attribute "attributedef" ,+assign-attr-cmd+ ,+attribute-base+)))

(def-generator definition ()
  (generator
   (or (tuple :char (or 1 2 3 4 6 7 8 10 11 12)
              (or (integer 33 126) (integer 160 #xD7FF) (integer #x10000 #x10FFFF)))
       (tuple :chardef (or (integer 0 300) (integer 0 #x10FFFF)))
       (tuple :mathchardef (integer 0 #x7FFF))
       (tuple :umathchardef (integer 0 7) (integer 0 255) (integer 0 #x10FFFF))
       (tuple :register (or :count :dimen :skip :muskip :toks :attribute) (integer 0 65535))
       (tuple :macro (or nil t) (or nil t) (or nil t) (integer 0 999))
       (tuple :luadef (or nil t) (integer 1 100000))
       (tuple :font (or :null :cmr10))
       (tuple :undefined (integer 0 9)))))

(defun definition-tex (definition cs)
  (destructuring-bind (kind . arguments) definition
    (ecase kind
      (:char (destructuring-bind (category code) arguments
               (format nil "\\def\\~a{}\\directlua{token.put_next(token.create('let'),~
                            token.create('~:*~a'),token.create(61,12),token.create(32,10),~
                            token.create(~d,~d))}"
                       cs code category)))
      (:chardef (format nil "\\chardef\\~a=~d " cs (first arguments)))
      (:mathchardef (format nil "\\mathchardef\\~a=~d " cs (first arguments)))
      (:umathchardef (format nil "\\Umathchardef\\~a=~{~d ~d ~d~} " cs arguments))
      (:register (destructuring-bind (register number) arguments
                   (format nil "\\~a\\~a=~d " (second (assoc register *register-kinds*)) cs number)))
      (:macro (destructuring-bind (protected long outer body) arguments
                (format nil "~:[~;\\protected~]~:[~;\\long~]~:[~;\\outer~]\\def\\~a{~d}"
                        protected long outer cs body)))
      (:luadef (destructuring-bind (protected number) arguments
                 (format nil "~:[~;\\protected~]\\luadef\\~a=~d " protected cs number)))
      (:font (if (eq (first arguments) :null)
                 (format nil "\\let\\~a=\\nullfont" cs)
                 (format nil "\\font\\~a=cmr10 " cs)))
      (:undefined ""))))

(defun definition-meaning (definition)
  "The (command, chr) DEFINITION gives, chr being NIL when it is a pointer."
  (destructuring-bind (kind . arguments) definition
    (ecase kind
      (:char (destructuring-bind (category code) arguments
               (values (cdr (assoc category *char-commands*)) code)))
      (:chardef (values +char-given-cmd+ (first arguments)))
      (:mathchardef (values +math-given-cmd+ (first arguments)))
      (:umathchardef (destructuring-bind (class family character) arguments
                       (values +xmath-given-cmd+
                               (logior (ash family 24) (ash class 21) character))))
      (:register (destructuring-bind (register number) arguments
                   (destructuring-bind (command base) (cddr (assoc register *register-kinds*))
                     (values command (+ base number)))))
      (:macro (destructuring-bind (protected long outer body) arguments
                (values (+ +call-cmd+ (if long 1 0) (if outer 2 0))
                        (make-macro :text (format nil "->~d" body) :protected protected))))
      (:luadef (destructuring-bind (protected number) arguments
                 (values (if protected +lua-call-cmd+ +lua-expandable-call-cmd+) number)))
      (:font (values +set-font-cmd+ (if (eq (first arguments) :null) 0 1)))
      (:undefined (values +undefined-cs-cmd+ nil)))))

(defun letters (number)
  (format nil "q~{~c~}"
          (loop for digit across (format nil "~d" number)
                collect (code-char (+ (char-code #\a) (digit-char-p digit))))))

(defun definitions-match-luatex-p (definitions eqtb)
  (let ((records
          (luatex-records
           (with-output-to-string (source)
             (format source "~a~%" *enable*)
             (loop for definition in definitions
                   for index from 0
                   for cs = (letters index)
                   do (format source "~a~%~a~%\\directlua{local t=token.create('~a') ~
                                      texio.write_nl('log','@ '..t.command..'\\string\\t'..t.mode)}~%"
                              (definition-tex definition cs)
                              (if (eq (first definition) :undefined)
                                  (format nil "\\immediate\\write-1{@ \\meaning\\~a}" cs)
                                  (meaning-command cs))
                              cs))))))
    (and (= (length records) (* 2 (length definitions)))
         (loop for definition in definitions
               for ((meaning) (command mode)) on records by #'cddr
               always (multiple-value-bind (our-command chr) (definition-meaning definition)
                        (and (or (eq (first definition) :undefined)
                                 (= our-command (parse-integer command)))
                             (or (member (first definition) '(:macro :undefined :font))
                                 (= (ldb (byte 32 0) chr)
                                    (ldb (byte 32 0) (parse-integer mode))))
                             (string= meaning
                                      (with-output-to-string (stream)
                                        (print-meaning eqtb our-command chr stream)))))))))

(define-test "definitions print as luatex's meaning of them"
  :parent properties
  (luatex-only
   (lambda ()
     (let ((eqtb (fresh-eqtb))
           (*num-trials* 100)
           (*size* #x110000))
       (true (check-it:check-it (generator (list (definition) :min-length 1 :max-length 40))
                                (lambda (definitions)
                                  (definitions-match-luatex-p definitions eqtb))))))))

(define-test "command names and codes are inverse"
  :parent properties
  (loop for code below (length *command-names*)
        do (is = code (command-code (command-name code))))
  (is = +data-cmd+ (command-code "data"))
  (is = +call-cmd+ (command-code "call"))
  (is = +relax-cmd+ (command-code "relax")))

(define-test "show breaks the line that meaning does not"
  :parent properties
  (let ((eqtb (fresh-eqtb))
        (macro (make-macro :text "->x")))
    (flet ((meaning (&rest options)
             (with-output-to-string (stream)
               (apply #'print-meaning eqtb +call-cmd+ macro stream options))))
      (is string= "macro:->x" (meaning))
      (is string= (format nil "macro:~%->x") (meaning :line-breaks t)))))

(define-test "large math families print as in luatex"
  :parent properties
  (luatex-only
   (lambda ()
     (let ((eqtb (fresh-eqtb)))
       (true (definitions-match-luatex-p
              '((:umathchardef 0 127 5) (:umathchardef 0 128 0) (:umathchardef 0 128 5)
                (:umathchardef 7 255 #x10FFFF) (:umathchardef 0 157 38784))
              eqtb))))))
