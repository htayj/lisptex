(in-package #:lisptex.lualibs.tests)

;;; Random MetaPost programs. An expression generator takes a depth; a program is a list of
;;; statements, so that a counterexample shrinks to a few of them.

(defun gen-source (control &rest generators)
  "Source text from CONTROL, whose ~A directives take what GENERATORS yield."
  (generator (map (lambda (parts) (apply #'format nil control parts))
                  (make-instance 'check-it:tuple-generator :sub-generators generators))))

(defun gen-mp-numeric (depth)
  (let ((leaf (pick "1" "0" "2" "-3" "0.5" "0.33333" "10" "1/3" "72" "100.25" "-0.001" "4095.99998"
                    "32000" "n1" "n2" "n3" "zork" "1.7e3")))
    (if (zerop depth)
        leaf
        (flet ((n () (gen-mp-numeric (1- depth)))
               (z () (gen-mp-pair (1- depth)))
               (p () (gen-mp-path (1- depth))))
          (gen-one-of
           leaf leaf
           (gen-source "(~A~A~A)" (n) (pick "+" "-" "*" "/" "++" "+-+") (n))
           (gen-source "~A(~A)" (pick "sqrt" "sind" "cosd" "floor" "mlog" "mexp" "uniformdeviate"
                                    "abs" "round" "-" "arcsin" "ceiling")
                     (n))
           (gen-source "(~A[~A,~A])" (n) (n) (n))
           (gen-source "~A(~A)" (pick "xpart" "ypart" "angle" "length") (z))
           (gen-source "~A(~A)" (pick "length" "arclength" "turningnumber") (p))
           (gen-source "arctime ~A of (~A)" (n) (p))
           (gen-source "directiontime ~A of (~A)" (z) (p))
           (gen-source "~A(~A)" (pick "xxpart" "xypart" "xpart" "yypart") (gen-mp-transform (1- depth)))
           (gen-source "~A(~A)" (pick "redpart" "greenpart" "bluepart" "blackpart" "greypart")
                     (gen-mp-color (1- depth)))
           (gen-source "~A(~A)" (pick "ASCII" "hex" "oct" "length" "scantokens")
                     (gen-mp-string (1- depth)))
           (pick "normaldeviate" "mpversion" "linejoin" "xpart urcorner v1" "colormodel v1"))))))

(defun gen-mp-pair (depth)
  (let ((leaf (gen-one-of (gen-source "(~A,~A)" (gen-mp-numeric 0) (gen-mp-numeric 0))
                          (pick "z1" "z2" "(0,0)" "(10,0)" "(0,10)"))))
    (if (zerop depth)
        leaf
        (flet ((n () (gen-mp-numeric (1- depth)))
               (z () (gen-mp-pair (1- depth)))
               (p () (gen-mp-path (1- depth))))
          (gen-one-of
           leaf (gen-source "(~A,~A)" (n) (n))
           (gen-source "(~A~A~A)" (z) (pick "+" "-") (z))
           (gen-source "(~A[~A,~A])" (n) (z) (z))
           (gen-source "(~A ~A)" (z) (gen-mp-change (1- depth)))
           (gen-source "(~A ~A of (~A))" (pick "point" "precontrol" "postcontrol") (n) (p))
           (gen-source "((~A) ~A (~A))" (p) (pick "intersectiontimes" "intersectionpoint") (p))
           (gen-source "(penoffset ~A of (~A))" (z) (gen-mp-pen (1- depth)))
           (gen-source "(~A v1)" (pick "llcorner" "urcorner" "ulcorner" "lrcorner")))))))

(defun gen-mp-change (depth)
  "A transformation written after its operand."
  (generator
   (or (map (lambda (name value) (format nil "~A (~A)" name value))
            (pick "scaled" "rotated" "xscaled" "yscaled" "slanted") (gen-mp-numeric depth))
       (map (lambda (name value) (format nil "~A ~A" name value))
            (pick "shifted" "zscaled") (gen-mp-pair depth))
       (pick "transformed t1" "reflectedabout ((0,0),(1,1))" "rotatedaround ((1,2),30)"))))

(defun gen-mp-transform (depth)
  (if (zerop depth)
      (pick "t1" "identity")
      (gen-source "(~A ~A)" (gen-mp-transform (1- depth)) (gen-mp-change (1- depth)))))

(defun gen-mp-joint (depth)
  (gen-one-of
   (pick ".." ".." "--" "---" "..." "&" "{curl 1}..{curl 1}" "..tension atleast 1.."
         "..tension 1.5 and 0.8.." "..tension 0.5..")
   (gen-source "..controls ~A and ~A.." (gen-mp-pair 0) (gen-mp-pair 0))
   (gen-source "{~A}.." (gen-mp-pair 0))
   (gen-source "..{~A}" (gen-mp-pair 0))
   (gen-source "..tension ~A.." (gen-mp-numeric depth))
   (gen-source "{curl ~A}.." (gen-mp-numeric depth))))

(defun gen-mp-path (depth)
  (let ((leaf (pick "p1" "p2" "fullcircle" "unitsquare" "halfcircle scaled 20"
                    "(0,0)..(10,5)..(20,0)" "(0,0)--(5,5)--(5,0)--cycle" "(3,3)")))
    (if (zerop depth)
        leaf
        (gen-one-of
         leaf
         (generator
          (map (lambda (first rest end)
                 (format nil "~A~:{~A~A~}~A" first rest end))
               (gen-mp-pair (1- depth))
               (list (tuple (gen-mp-joint 0) (gen-mp-pair (1- depth))) :min-length 1 :max-length 5)
               (pick "" "..cycle" "--cycle" "" "&cycle")))
         (gen-source "((~A) ~A)" (gen-mp-path (1- depth)) (gen-mp-change (1- depth)))
         (gen-source "subpath ~A of (~A)" (gen-mp-pair 0) (gen-mp-path (1- depth)))
         (gen-source "reverse (~A)" (gen-mp-path (1- depth)))
         (gen-source "makepath (~A)" (gen-mp-pen (1- depth)))))))

(defun gen-mp-pen (depth)
  (let ((leaf (pick "pencircle" "nullpen" "q1" "pencircle scaled 2" "pensquare" "currentpen")))
    (if (zerop depth)
        leaf
        (gen-one-of leaf (gen-source "~A ~A" leaf (gen-mp-change 0))
                    (gen-source "makepen (~A)" (gen-mp-path (1- depth)))))))

(defun gen-mp-color (depth)
  (gen-one-of
   (pick "c1" "red" "black" "(0.1,0.2,0.3)" "(0.1,0.2,0.3,0.4)" "0.7" "background" "(1,2,-1)")
   (gen-source "(~A,~A,~A)" (gen-mp-numeric 0) (gen-mp-numeric 0) (gen-mp-numeric 0))
   (gen-source "(~A*c1)" (gen-mp-numeric depth))
   (gen-source "(~A[red,c1])" (gen-mp-numeric depth))))

(defun gen-mp-string (depth)
  (let ((leaf (pick "\"abc\"" "\"\"" "\"a b\"" "s1" "\"0AF\"" "\"17\"" "\"é\"" "ditto" "jobname")))
    (if (zerop depth)
        leaf
        (gen-one-of leaf
                    (gen-source "decimal(~A)" (gen-mp-numeric (1- depth)))
                    (gen-source "char(~A)" (gen-mp-numeric 0))
                    (gen-source "(~A&~A)" (gen-mp-string (1- depth)) (gen-mp-string (1- depth)))
                    (gen-source "substring ~A of ~A" (gen-mp-pair 0) (gen-mp-string (1- depth)))
                    (gen-source "str ~A" (pick "n1" "a.b" "zork"))
                    (gen-source "fontpart ~A" (pick "v1" "v2"))))))

(defun gen-mp-picture (depth)
  (let ((leaf (pick "v1" "v2" "currentpicture" "nullpicture" "evenly" "withdots")))
    (if (zerop depth)
        leaf
        (gen-one-of
         leaf (gen-source "(~A ~A)" leaf (gen-mp-change 0))
         (gen-source "(~A infont ~A)" (gen-mp-string 1) (pick "\"cmr10\"" "defaultfont" "\"nofont\""))
         (gen-source "dashpattern(on ~A off ~A)" (gen-mp-numeric 0) (gen-mp-numeric 0))
         (gen-source "btex ~A etex" (pick "x" "a \"quoted\" text" "fail" "nothing" ""))
         (gen-source "verbatimtex ~A etex" (pick "\\relax" "nothing"))))))

(defun gen-mp-options ()
  (generator
   (map (lambda (options) (format nil "~{ ~A~}" options))
        (list (gen-one-of
               (gen-source "withpen ~A" (gen-mp-pen 1))
               (gen-source "withcolor ~A" (gen-mp-color 1))
               (gen-source "dashed ~A" (gen-mp-picture 1))
               (gen-source "~A ~A" (pick "withprescript" "withpostscript") (gen-mp-string 0))
               (gen-source "withgreyscale ~A" (gen-mp-numeric 0))
               (pick "withoutcolor" "withcmykcolor (0,1,0,1)" "withrgbcolor (1,0,1)"))
              :max-length 3))))

(defun gen-mp-expression ()
  (gen-one-of (gen-mp-numeric 2) (gen-mp-pair 2) (gen-mp-path 2) (gen-mp-pen 1) (gen-mp-color 1)
              (gen-mp-string 2) (gen-mp-picture 1) (gen-mp-transform 2)
              (gen-source "(~A~A~A)" (gen-mp-numeric 1) (pick "<" "=" "<>" ">=") (gen-mp-numeric 1))
              (gen-source "~A ~A" (pick "known" "numeric" "path" "cycle" "not" "unknown" "odd")
                        (gen-one-of (gen-mp-numeric 1) (gen-mp-path 1)))))

(defun gen-mp-simple-statement ()
  (gen-one-of
   (gen-source "~A:=~A;" (pick "n1" "n2" "n3") (gen-mp-numeric 2))
   (gen-source "~A:=~A;" (pick "z1" "z2") (gen-mp-pair 2))
   (gen-source "~A:=~A;" (pick "p1" "p2" "p1") (gen-mp-path 2))
   (gen-source "q1:=~A;" (gen-mp-pen 2))
   (gen-source "~A:=~A;" (pick "v1" "v2" "currentpicture") (gen-mp-picture 1))
   (gen-source "t1:=~A;" (gen-mp-transform 2))
   (gen-source "c1:=~A;" (gen-mp-color 1))
   (gen-source "s1:=~A;" (gen-mp-string 2))
   (gen-source "~A~A~A;" (gen-mp-numeric 1) (pick "=" ":=" "+x=") (gen-mp-numeric 1))
   (gen-source "~A(~A)~A;" (pick "fill" "draw" "filldraw" "undraw" "drawarrow" "cutdraw")
             (gen-mp-path 2) (gen-mp-options))
   (gen-source "draw ~A~A;" (gen-mp-picture 1) (gen-mp-options))
   (gen-source "addto ~A ~A ~A~A;" (pick "currentpicture" "v1" "zork") (pick "contour" "doublepath")
             (gen-mp-path 1) (gen-mp-options))
   (gen-source "addto v1 also ~A~A;" (gen-mp-picture 1) (gen-mp-options))
   (gen-source "~A ~A to ~A;" (pick "clip" "setbounds") (pick "v1" "currentpicture") (gen-mp-path 1))
   (gen-source "label~A(~A, ~A);" (pick "" ".rt" ".ulft") (gen-mp-string 1) (gen-mp-pair 1))
   (gen-source "show ~A;" (gen-mp-expression))
   (gen-source "~A ~A;" (pick "message" "errmessage" "special" "scantokens" "runscript")
             (gen-mp-string 1))
   (gen-source "~A:=~A;" (pick "linejoin" "linecap" "miterlimit" "truecorners" "tracingchoices"
                             "tracingequations" "tracingonline" "tracingcommands" "charcode"
                             "charwd" "charht" "charic" "randomseed" "prologues" "warningcheck"
                             "showstopping" "tracingoutput" "tracingspecs")
             (gen-mp-numeric 1))
   (gen-source "runscript ~A;"
             (pick "\"return 'n1:=7'\"" "\"return 3\"" "\"error('bad')\"" "\"return nil\""
                   "\"syntax error\"" "\"return 'show s1; zork'\"" "3"))
   (gen-source "filenametemplate ~A;" (pick "\"%j-%c.mps\"" "\"x%3c\"" "\"%z\""))
   (pick "save n1; numeric n1;" "interim linejoin:=0;" ";" ")" "endfor;" "fi;" "numeric n[];"
         "string s1, 3;" "n1=n1+1;" "show zork(;" "if;" "showvariable n1;" "showtoken draw;"
         "showstats;" "input nofile;" "pickup pencircle scaled 3;" "path p1;" "\"unterminated;"
         "clearxy;" "shipout v1;" "randomseed:=3;" "x1+y1=3; x1-y1=n1; show x1,y1;" "end;"
         "outer zork;" "def zork = zork; enddef;" "dashed evenly;")))

(defun gen-mp-statement ()
  (gen-one-of
   (gen-mp-simple-statement) (gen-mp-simple-statement) (gen-mp-simple-statement)
   (gen-mp-simple-statement)
   (gen-source "for i=~A: ~A endfor;" (pick "1,2,5" "1 upto 3" "3 step -1 until 0" "10 downto 9")
             (gen-mp-simple-statement))
   (gen-source "if ~A<~A: ~A else: ~A fi;" (gen-mp-numeric 1) (gen-mp-numeric 1)
             (gen-mp-simple-statement) (gen-mp-simple-statement))
   (gen-source "begingroup save n1; ~A endgroup;" (gen-mp-simple-statement))
   (gen-source "vardef f(expr a) = ~A a enddef; show f(~A);" (gen-mp-simple-statement)
             (gen-mp-expression))
   (gen-source "beginfig(~A); ~A endfig;" (gen-mp-numeric 0) (gen-mp-simple-statement))
   (gen-source "for e within ~A: show e; endfor;" (gen-mp-picture 0))))

(defparameter *mplib-prelude*
  "if unknown mode_setup: input plain; fi
numeric n[], n; pair z[]; path p[]; pen q[]; picture v[]; transform t[]; color c[]; string s[];
boolean b[]; b1:=true; n1:=3; z1:=(10,20); p1:=(0,0)..(10,10)..(20,0)..cycle; p2:=(1,1)--(9,2);
q1:=pencircle scaled 0.4; v1:=nullpicture; addto v1 contour p1; v2:=nullpicture;
t1:=identity rotated 30 shifted (2,3); c1:=(0.2,0.4,0.6); s1:=\"str\";
")

(defun kpse-path (name)
  (string-trim '(#\Newline) (uiop:run-program (list "kpsewhich" name) :output :string)))

(defun mplib-setup ()
  (format nil "local mpcase = dofile(~A)
run, solve = mpcase.run, mpcase.solve
rawset(_G, 'MPFILES', { ['plain'] = ~A, ['plain.mp'] = ~:*~A, ['cmr10'] = ~A, ['cmr10.tfm'] = ~:*~A })"
          (lua-string-literal (source-file "mplib.lua"))
          (lua-string-literal (kpse-path "plain.mp"))
          (lua-string-literal (kpse-path "cmr10.tfm"))))

(defun gen-mp-instance ()
  (generator
   (map (lambda (math interaction utf8 lines)
          (format nil "math_mode = ~S, interaction = ~S, utf8_mode = ~A, ~A random_seed = 5, ~
                       job_name = 'job'"
                  math interaction utf8 lines))
        (pick "scaled" "double" "decimal")
        ;; The first two end the job at the end of the first line.
        (pick "nonstop" "batch" "scroll" "scroll" "scroll" "errorstop" "errorstop" "errorstop")
        (pick "false" "true")
        (pick "" "error_line = 70, print_line = 60," "extensions = 1,"))))

(defun gen-mp-case ()
  (generator
   (tuple (gen-mp-instance)
          (list (list (gen-mp-statement) :min-length 1 :max-length 6) :min-length 1 :max-length 2)
          (pick "nil" "0" "1"))))

(defun render-mp-case (setup)
  (lambda (case)
    (destructuring-bind (instance chunks prologues) case
      (format nil "~A~%try(function() return run({~A}, {~{~A~^, ~}}, ~A) end)"
              setup instance
              (mapcar #'lua-string-literal
                      (cons *mplib-prelude*
                            (mapcar (lambda (statements)
                                      (octet-string
                                       (sb-ext:string-to-octets
                                        (format nil "beginfig(1);~%~{~A~%~}endfig;" statements)
                                        :external-format :utf-8)))
                                    chunks)))
              prologues))))

(defmacro with-crashes-allowed ((name) &body body)
  "BODY may meet inputs that kill the reference, but only rarely."
  `(let ((*crashes* 0))
     ,@body
     (format t "~&~A: ~D cases crash the reference~%" ,name *crashes*)
     (true (<= *crashes* (ceiling *trials* 5)))))

(define-test prop-mplib
  :parent lisptex-lualibs-suite
  (with-bench ()
    (with-crashes-allowed ("mplib")
      (let ((*telling* (list* "%%BoundingBox" 0)))
        (true (check-calls (gen-mp-case) (render-mp-case (mplib-setup))))
        (format t "~&mplib: ~D cases have figures~%" (cdr *telling*))
        (true (>= (cdr *telling*) (floor *trials* 3)))))))

(defun gen-knot ()
  (generator
   (map (lambda (x y fields) (format nil "{ x_coord = ~A, y_coord = ~A~{, ~A~} }" x y fields))
        (pick 0 1 10 -5.5 "nil") (pick 0 2 20 7.25)
        (list (pick "left_curl = 1" "right_curl = 2" "left_tension = 1.5" "right_tension = 0.8"
                    "left_x = 1, left_y = 2" "right_x = 3, right_y = 4" "right_x = 3"
                    "direction_x = 1, direction_y = 1" "direction_x = 0")
              :max-length 2))))

(define-test prop-mplib-solve-path
  :parent lisptex-lualibs-suite
  (with-bench ()
    (with-crashes-allowed ("mplib.solve_path")
      (let ((setup (mplib-setup)))
        (true (check-calls (generator (tuple (gen-mp-instance)
                                             (list (gen-knot) :max-length 5)
                                             (pick "true" "false" "nil")))
                           (lambda (case)
                             (destructuring-bind (instance knots cyclic) case
                               (format nil "~A~%try(function() return solve({~A}, {~{~A~^, ~}}, ~A) end)"
                                       setup instance knots cyclic)))))))))

(defun gen-mplib-api-steps ()
  (gen-steps
   (gen-call "described" (gen-call "mplib.new" (generator (or (gen-junk) (pick '(:pairs "math_mode" "zork") '(:pairs "interaction" 3))))))
   (gen-call "mplib.version") (gen-call "mplib.fields" (gen-junk)) (gen-call "mplib.pen_info" (gen-junk))
   (gen-call "mp:execute" (gen-junk)) (gen-call "mp:execute" "show 1;" (gen-junk))
   (gen-call "mplib.execute" (gen-junk) "show 1;") (gen-call "mp:statistics")
   (gen-call "mp:char_width" (pick "cmr10" "nofont" '(:table) :none) (pick 65 0 300 -1 "x" :none))
   (gen-call "mp:char_height" "cmr10" (gen-small)) (gen-call "mp:char_depth" "cmr10" 103)
   (gen-call "mp:get_numeric" (gen-junk)) (gen-call "mp:get_string" (gen-junk))
   (gen-call "mp:get_boolean" (gen-junk)) (gen-call "mp:get_path" (gen-junk))
   (gen-call "mp:solve_path" (gen-junk) (gen-junk)) (gen-call "mp:zork")
   (gen-call "closed:execute" "show 1;") (gen-call "closed:finish") (gen-call "closed:statistics")
   (gen-call "closed:char_width" "cmr10" 65) (gen-call "closed:get_numeric" "x")
   (gen-call "closed:solve_path" '(:table 1) :true)
   (gen-call "described" '(:lua "mp")) (gen-call "described" '(:lua "closed"))))

(define-test prop-mplib-api
  :parent lisptex-lualibs-suite
  (with-bench ()
    (with-crashes-allowed ("mplib functions")
      (let ((setup (format nil "~A
function described(v) return type(v), (tostring(v):gsub('0x%x+', 'ADDRESS')) end
local function fresh()
  return mplib.new { random_seed = 1, find_file = function(name) return MPFILES[name] end }
end
mp, closed = fresh(), fresh()
closed:finish()"
                           (mplib-setup))))
        (true (check-calls (gen-mplib-api-steps)
                           (lambda (calls) (lua-steps calls :setup setup))))))))
