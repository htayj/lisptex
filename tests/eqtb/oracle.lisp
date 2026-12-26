(in-package #:lisptex.eqtb.tests)

;;; Random programs run through `luatex --ini' and compared trace line by trace line.

(define-test oracle)

(defun luatex-available-p ()
  (handler-case (progn (uiop:run-program '("luatex" "--version")) t)
    ((or uiop:subprocess-error file-error simple-error) () nil)))

(defun luatex-log (source)
  (let ((directory (uiop:ensure-directory-pathname
                    (string-trim '(#\Newline)
                                 (uiop:run-program '("mktemp" "-d") :output :string)))))
    (unwind-protect
         (progn
           (with-open-file (out (merge-pathnames "t.tex" directory)
                                :direction :output :external-format :utf-8)
             (write-string source out))
           (uiop:run-program '("env" "max_print_line=100000" "luatex" "--ini"
                               "--interaction=batchmode" "t.tex")
                             :directory directory :ignore-error-status t)
           (uiop:read-file-lines (merge-pathnames "t.log" directory) :external-format :utf-8))
      (uiop:delete-directory-tree directory :validate t))))

(defparameter *preamble*
  "\\catcode`\\{=1 \\catcode`\\}=2 \\directlua{tex.enableprimitives('',tex.extraprimitives())}")

(defstruct target tex location kind)

(defparameter *targets*
  (flet ((target (tex location kind) (make-target :tex tex :location location :kind kind)))
    (list (target "\\count0" +count-base+ :word)
          (target "\\count65535" (+ +count-base+ 65535) :word)
          (target "\\attribute3" (+ +attribute-base+ 3) :word)
          (target "\\tolerance" (+ +int-base+ +tolerance-code+) :word)
          (target "\\globaldefs" (+ +int-base+ +global-defs-code+) :sign)
          (target "\\escapechar" (+ +int-base+ +escape-char-code+) :escape)
          (target "\\tracingassigns" (+ +int-base+ +tracing-assigns-code+) :flag)
          (target "\\tracingrestores" (+ +int-base+ +tracing-restores-code+) :flag)
          (target "\\tracinggroups" (+ +int-base+ +tracing-groups-code+) :flag)
          (target "\\dimen7" (+ +scaled-base+ 7) :dimen)
          (target "\\hsize" (+ +dimen-base+ +hsize-code+) :dimen)
          (target "\\skip1" (+ +skip-base+ 1) :glue)
          (target "\\parskip" (+ +glue-base+ +par-skip-code+) :glue)
          (target "\\muskip1" (+ +mu-skip-base+ 1) :mu-glue)
          (target "\\thickmuskip" (+ +glue-base+ +thick-mu-skip-code+) :mu-glue)
          (target "\\toks5" (+ +toks-base+ 5) :tokens)
          (target "\\everypar" +every-par-loc+ :tokens)
          (target "\\foo" "foo" :macro)
          (target "\\bar" "bar" :macro)
          (target "\\mathcode97" 97 :math-code)
          (target "\\delcode40" 40 :del-code)
          (target "\\textfont3" 3 :family)
          (target "\\Umathquad\\textstyle" +math-param-quad+ :math-param)
          (target "\\catcode65" 65 :cat-code)
          (target "\\lccode65" 65 :lc-code)
          (target "\\sfcode65" 65 :sf-code))))

(def-generator traced-program ()
  (generator
   (list (or (tuple :assign (integer 0 25) (integer 0 3) (or nil t))
             (tuple :assign (integer 0 25) (integer 0 3) (or nil t))
             (tuple :csname (or "foo" "bar" "zork"))
             (tuple :group (or :simple :semi-simple) (traced-program)))
         :max-length 10)))

(defun assign-target (eqtb target n flag stream)
  "Perform one assignment on EQTB and write the equivalent TeX."
  (let* ((globalp (resolve-global eqtb flag))
         (location (target-location target))
         (scaled (* 3 n 32768)))
    (when flag (write-string "\\global" stream))
    (when (eq (target-kind target) :macro)
      (write-string "\\def" stream))
    (write-string (target-tex target) stream)
    (flet ((word (value)
             (format stream "=~D" value)
             (assign-word eqtb location value globalp))
           (glue (unit)
             (format stream "=~D.5~A plus ~D~:[~A~;fil~*~]" n unit (1+ n) (oddp n) unit)
             (assign eqtb location +glue-ref-cmd+
                     (make-glue :width (+ (* n +unity+) 32768) :stretch (* (1+ n) +unity+)
                                :stretch-order (if (oddp n) :fil :normal))
                     globalp)))
      (ecase (target-kind target)
        (:word (word (- n 1)))
        (:sign (word (- (mod n 3) 1)))
        (:escape (word (aref #(92 33 -1 1114112) n)))
        (:flag (word n))
        (:dimen
         (format stream "=~Dsp" scaled)
         (assign-word eqtb location scaled globalp))
        (:glue (glue "pt"))
        (:mu-glue (glue "mu"))
        (:tokens
         (format stream "={~A}" (make-string n :initial-element #\x))
         (if (zerop n)
             (assign eqtb location +undefined-cs-cmd+ nil globalp)
             (assign eqtb location +call-cmd+
                     (make-tokens :text (make-string n :initial-element #\x)) globalp)))
        (:macro
         (format stream "{~D}" n)
         (assign eqtb (lookup-cs eqtb location t) +call-cmd+
                 (make-tokens :text (format nil "->~D" n)) globalp))
        (:math-code
         (let ((value (aref #(#x8000 #x7161 0 #x12FF) n)))
           (format stream "=~D" value)
           (set-math-code eqtb location (ldb (byte 4 12) value) (ldb (byte 4 8) value)
                          (ldb (byte 8 0) value) globalp)))
        (:del-code
         (let ((value (aref #(0 #x28300 #xFFFFFF #x123456) n)))
           (format stream "=~D" value)
           (set-del-code eqtb location (ldb (byte 4 20) value) (ldb (byte 8 12) value)
                         (ldb (byte 4 8) value) (ldb (byte 8 0) value) globalp)))
        (:family
         (write-string "=\\nullfont" stream)
         (set-family-font eqtb location 0 0 globalp))
        (:math-param
         (format stream "=~Dsp" scaled)
         (set-math-param eqtb location +text-style+ scaled globalp))
        (:cat-code
         (format stream "=~D" (+ 10 n))
         (set-cat-code eqtb location (+ 10 n) globalp))
        (:lc-code
         (format stream "=~D" n)
         (set-lc-code eqtb location n globalp))
        (:sf-code
         (format stream "=~D" n)
         (set-sf-code eqtb location n globalp))))
    (write-string "\\relax " stream)))

(defun run-traced (program eqtb stream)
  "Run PROGRAM on EQTB as main control would and write it to STREAM as TeX."
  (loop for operation in program
        do (ecase (first operation)
             (:assign
              (destructuring-bind (index n flag) (rest operation)
                (assign-target eqtb (nth index *targets*) n flag stream)))
             (:csname
              (format stream "\\expandafter\\ifx\\csname ~A\\endcsname\\relax\\fi " (second operation))
              (make-csname eqtb (second operation)))
             (:group
              (destructuring-bind (group body) (rest operation)
                (let ((semi-simple (eq group :semi-simple)))
                  (write-string (if semi-simple "\\begingroup " "{") stream)
                  (new-save-level eqtb (if semi-simple +semi-simple-group+ +simple-group+))
                  (eq-word-define eqtb (+ +int-base+ +no-local-whatsits-code+) 0)
                  (eq-word-define eqtb (+ +int-base+ +no-local-dirs-code+) 0)
                  (run-traced body eqtb stream)
                  (unsave eqtb)
                  (write-string (if semi-simple "\\endgroup " "}") stream))))
             (:umathchardef
              (destructuring-bind (name class family character flag) (rest operation)
                (let ((globalp (resolve-global eqtb flag))
                      (location (lookup-cs eqtb name t)))
                  (format stream "~:[~;\\global~]\\Umathchardef\\~A=~D ~D ~D\\relax "
                          flag name class family character)
                  (assign eqtb location +relax-cmd+ +too-big-char+ globalp)
                  (assign eqtb location +xmath-given-cmd+
                          (lisptex.eqtb::wrap-word (+ (ash (+ class (* 8 family)) 21) character))
                          globalp))))
             (:umathcode
              (destructuring-bind (code class family character flag) (rest operation)
                (format stream "~:[~;\\global~]\\Umathcode~D=~D ~D ~D\\relax "
                        flag code class family character)
                (set-math-code eqtb code class family character (resolve-global eqtb flag))))
             (:udelcode
              (destructuring-bind (code family character flag) (rest operation)
                (format stream "~:[~;\\global~]\\Udelcode~D=~D ~D\\relax "
                        flag code family character)
                (set-del-code eqtb code family character 0 0 (resolve-global eqtb flag)))))))

(defun final-values (eqtb)
  (format nil "P ~{~D~^ ~}"
          (list (count-register eqtb 0) (count-register eqtb 65535)
                (int-par eqtb +tolerance-code+) (dimen-register eqtb 7)
                (cat-code eqtb 65) (lc-code eqtb 65) (sf-code eqtb 65)
                (math-code-number eqtb 97) (del-code-number eqtb 40))))

(defparameter *final-values-tex*
  "\\directlua{texio.write_nl('log','P '..tex.count[0]..' '..tex.count[65535]..' '..tex.tolerance..' '..tex.dimen[7]..' '..tex.catcode[65]..' '..tex.lccode[65]..' '..tex.sfcode[65]..' '..(\\number\\Umathcodenum97 )..' '..(\\number\\delcode40 ))}")

(defun trace-lines (lines)
  "The diagnostics in a log. LuaTeX starts one on whatever line is open, so the first
follows the file name, and the closing parenthesis of the file follows the last line."
  (loop for line in lines
        for text = (string-right-trim ")" (if (eql 0 (search "(./t.tex{" line))
                                              (subseq line 8)
                                              line))
        when (and (plusp (length text)) (find (char text 0) "{P"))
          collect text))

(defun traces-like-luatex-p (program)
  (let* ((eqtb (fresh-eqtb))
         (start (list +tracing-assigns-code+ +tracing-restores-code+ +tracing-groups-code+))
         (body (with-output-to-string (stream)
                 (dolist (code start) (setf (int-par eqtb code) 2))
                 (setf (line (eqtb-host eqtb)) 3)
                 (run-traced program eqtb stream)))
         (log (luatex-log
               (format nil "~A~%\\tracinggroups2 \\tracingrestores2 \\tracingassigns2~%~A~%~A~%\\end~%"
                       *preamble* body *final-values-tex*))))
    (equal (append (transcript eqtb) (list (final-values eqtb)))
           (trace-lines log))))

(def-generator math-code-program ()
  (generator
   (list (or (tuple :umathchardef (or "mx" "my") (integer 0 7)
                    (or (integer 0 255) (or 0 127 128 255))
                    (or (integer 0 #x10FFFF) (or 0 5 #x10FFFF)) (or nil t))
             (tuple :umathcode (or 0 97 #x10FFFF) (integer 0 7)
                    (or (integer 0 255) (or 0 127 128 255))
                    (or (integer 0 #x10FFFF) (or 0 5 #x10FFFF)) (or nil t))
             (tuple :udelcode (or 0 40 #x10FFFF)
                    (or (integer 0 255) (or 0 127 128 255))
                    (or (integer 0 #x10FFFF) (or 0 5 #x10FFFF)) (or nil t))
             (tuple :group (or :simple :semi-simple) (math-code-program)))
         :max-length 10)))

(defun every-family-program ()
  (loop for family from 0 to 255
        for class = (mod family 8)
        for character = (* family 4369)
        collect (list :group :simple
                      (loop for (value flag) in `((,character nil) (5 t))
                            collect (list :umathchardef "mx" class family value flag)
                            collect (list :umathcode 97 class family value flag)
                            collect (list :udelcode 40 family value flag)))))

(define-test "math code traces match luatex for every family"
  :parent oracle
  (if (luatex-available-p)
      (true (traces-like-luatex-p (every-family-program)))
      (skip "luatex is not on the path" (true nil))))

(define-test "random math code traces match luatex"
  :parent oracle
  (if (luatex-available-p)
      (check-property (generator (math-code-program)) #'traces-like-luatex-p :trials 150)
      (skip "luatex is not on the path" (true nil))))

(define-test "traces and final values match luatex"
  :parent oracle
  (if (luatex-available-p)
      (check-property (generator (traced-program)) #'traces-like-luatex-p :trials 150)
      (skip "luatex is not on the path" (true nil))))

(defun luatex-locations (names)
  (loop for line in (luatex-log
                     (format nil "~A~%\\directlua{for _,n in ipairs{~{'~A'~^,~}} do ~
                                  texio.write_nl('log','P '..(token.create(n).tok-0x1FFFFFFF)) ~
                                  end}~%\\end~%"
                             *preamble* names))
        when (and (> (length line) 2) (string= "P " line :end2 2))
          collect (parse-integer line :start 2 :junk-allowed t)))

(define-test "control sequence ids match luatex"
  :parent oracle
  (if (luatex-available-p)
      (let ((eqtb (fresh-eqtb))
            (names (append '("relax" "count" "hsize" "a" "nolocaldirs" "directlua" "é" "𝔸")
                           (loop for (name) in *primitive-rows*
                                 when (every #'alpha-char-p name) collect name))))
        (loop for (name nil nil nil origin) in *primitive-rows*
              when (member origin '(:tex :core)) do (lookup-cs eqtb name nil))
        (let ((theirs (luatex-locations names)))
          (is = (length names) (length theirs))
          (loop for name in names
                for location in theirs
                for (nil nil nil nil origin) = (assoc name *primitive-rows*
                                                      :test #'string=)
                when (member origin '(:tex :core))
                  do (is = location (lookup-cs eqtb name nil) "\\~A" name))))
      (skip "luatex is not on the path" (true nil))))

(define-test "colliding names get the same ids as in luatex"
  :parent oracle
  (if (luatex-available-p)
      (let* ((state (sb-ext:seed-random-state 1))
             (names (remove-duplicates
                     (loop repeat 6000
                           collect (map-into (make-string (+ 2 (random 5 state)))
                                             (lambda () (code-char (+ 97 (random 26 state))))))
                     :test #'string=))
             (eqtb (fresh-eqtb))
             (ours (loop for name in names collect (lookup-cs eqtb name t)))
             (theirs (loop for line in (luatex-log
                                        (format nil "\\catcode`\\{=1 \\catcode`\\}=2~%~
                                                     ~{\\expandafter\\let\\csname ~A\\endcsname\\relax~%~}~
                                                     \\directlua{for _,n in ipairs{~:*~{'~A'~^,~%~}} do ~
                                                     texio.write_nl('log','P '..(token.create(n).tok-0x1FFFFFFF)) ~
                                                     end}~%\\end~%"
                                                names))
                           when (and (> (length line) 2) (string= "P " line :end2 2))
                             collect (parse-integer line :start 2 :junk-allowed t))))
        (true (> (count-if (lambda (location) (> location +eqtb-size+)) ours) 50))
        (is equal ours theirs))
      (skip "luatex is not on the path" (true nil))))
