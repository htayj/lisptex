(in-package #:lisptex.eqtb.tests)

(define-test pinned)

(defmacro traces (expected &body body)
  "Check the diagnostics BODY causes on a fresh table bound to EQTB with tracing on."
  `(let ((eqtb (fresh-eqtb)))
     (setf (int-par eqtb +tracing-assigns-code+) 2
           (int-par eqtb +tracing-restores-code+) 2
           (int-par eqtb +tracing-groups-code+) 1)
     ,@body
     (is equal ,expected (transcript eqtb))))

(define-test "nested groups"
  :parent pinned
  (traces '("{changing \\count1=0}" "{into \\count1=5}" "{reassigning \\count1=5}"
            "{entering semi simple group (level 1) at line 4}"
            "{globally changing \\count1=5}" "{into \\count1=7}"
            "{changing \\count1=7}" "{into \\count1=8}"
            "{entering simple group (level 2) at line 46}"
            "{changing \\count1=8}" "{into \\count1=9}"
            "{globally changing \\dimen2=0.0pt}" "{into \\dimen2=3.0pt}"
            "{restoring \\count1=8}"
            "{leaving simple group (level 2) entered at line 46}"
            "{restoring \\count1=7}"
            "{leaving semi simple group (level 1) entered at line 4}")
    (eq-word-define eqtb (1+ +count-base+) 5)
    (eq-word-define eqtb (1+ +count-base+) 5)
    (setf (line (eqtb-host eqtb)) 4)
    (new-save-level eqtb +semi-simple-group+)
    (geq-word-define eqtb (1+ +count-base+) 7)
    (eq-word-define eqtb (1+ +count-base+) 8)
    (setf (line (eqtb-host eqtb)) 46)
    (new-save-level eqtb +simple-group+)
    (eq-word-define eqtb (1+ +count-base+) 9)
    (geq-word-define eqtb (+ 2 +scaled-base+) (* 3 +unity+))
    (unsave eqtb)
    (unsave eqtb)))

(define-test "value formats"
  :parent pinned
  (traces '("{changing \\skip3=0.0pt}" "{into \\skip3=1.0pt plus 2.0fil minus 3.0pt}"
            "{changing \\thinmuskip=0.0mu}" "{into \\thinmuskip=3.0mu}"
            "{changing \\everypar=}" "{into \\everypar=x}"
            "{changing \\q=undefined}" "{into \\q=\\protected\\long macro:->z}"
            "{changing \\cc=undefined}" "{into \\cc=\\char\"41}"
            "{changing \\mm=undefined}" "{into \\mm=\\mathchar\"1234}"
            "{changing \\ci=undefined}" "{into \\ci=\\count17}"
            "{changing ~=undefined}" "{into ~=macro:->t}"
            "{changing \\parshape=0}" "{into \\parshape=2}"
            "{changing \\interlinepenalties=0}" "{into \\interlinepenalties=2 7\\ETC.}"
            "{changing \\clubpenalties=0}" "{into \\clubpenalties=1 9}"
            "{changing \\pardir TLT}" "{into \\pardir TRT}"
            "{changing \\attribute6=-2147483647}" "{into \\attribute6=9}"
            "{reassigning \\box3=void}")
    (eq-define eqtb (+ 3 +skip-base+) +glue-ref-cmd+
               (make-glue :width +unity+ :stretch (* 2 +unity+) :stretch-order :fil
                          :shrink (* 3 +unity+)))
    (eq-define eqtb (+ +glue-base+ +thin-mu-skip-code+) +glue-ref-cmd+
               (make-glue :width (* 3 +unity+)))
    (eq-define eqtb +every-par-loc+ +call-cmd+ (make-tokens :text "x"))
    (eq-define eqtb (lookup-cs eqtb "q" t) +long-call-cmd+
               (make-tokens :text "->z" :protected t))
    (eq-define eqtb (lookup-cs eqtb "cc" t) +char-given-cmd+ 65)
    (eq-define eqtb (lookup-cs eqtb "mm" t) +math-given-cmd+ #x1234)
    (eq-define eqtb (lookup-cs eqtb "ci" t) +assign-int-cmd+ (+ +count-base+ 17))
    (eq-define eqtb (lookup-active eqtb 126 t) +call-cmd+ (make-tokens :text "->t"))
    (eq-define eqtb +par-shape-loc+ +shape-ref-cmd+ #(2 0))
    (eq-define eqtb +inter-line-penalties-loc+ +shape-ref-cmd+ #(2 7 8))
    (eq-define eqtb +club-penalties-loc+ +shape-ref-cmd+ #(1 9))
    (eq-word-define eqtb (+ +int-base+ +par-direction-code+) 1)
    (eq-word-define eqtb (+ 6 +attribute-base+) 9)
    (eq-define eqtb (+ 3 +box-base+) +box-ref-cmd+ nil)))

(define-test "character codes and math data"
  :parent pinned
  (traces '("{entering simple group (level 1)}"
            "{assigning \\Umathcode97=\"7\"01\"000061}"
            "{assigning \\Udelcode40=\"00000028}"
            "{assigning \\textfont3=\\nullfont}"
            "{assigning \\Umathquad\\textstyle=196608}"
            "{restoring \\Umathcode97=\"7\"01\"000061}"
            "{restoring \\Udelcode40=-1}"
            "{restoring \\textfont3=\\nullfont}"
            "{restoring \\Umathquad\\textstyle=1073741823}"
            "{leaving simple group (level 1)}")
    (new-save-level eqtb +simple-group+)
    (set-math-code eqtb 97 7 1 97 nil)
    (set-del-code eqtb 40 0 40 3 0 nil)
    (set-family-font eqtb 3 0 0 nil)
    (set-math-param eqtb +math-param-quad+ +text-style+ 196608 nil)
    (unsave eqtb)))

(define-test "the escape character is read as each half is printed"
  :parent pinned
  (traces '("{changing \\escapechar=92}" "{into escapechar=-1}"
            "{changing count7=0}" "{into count7=1}"
            "{changing escapechar=-1}" "{into \\escapechar=92}")
    (eq-word-define eqtb (+ +int-base+ +escape-char-code+) -1)
    (eq-word-define eqtb (+ 7 +count-base+) 1)
    (eq-word-define eqtb (+ +int-base+ +escape-char-code+) 92)))

(define-test "globaldefs"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (setf (int-par eqtb +tracing-commands-code+) 2
          (int-par eqtb +global-defs-code+) 1)
    (true (resolve-global eqtb nil))
    (true (resolve-global eqtb t))
    (setf (int-par eqtb +global-defs-code+) -1)
    (false (resolve-global eqtb t))
    (false (resolve-global eqtb nil))
    (is equal '("{\\global enforced}" "{\\global canceled}") (transcript eqtb))))

(define-test "csname defines \\relax locally even under globaldefs"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (setf (int-par eqtb +global-defs-code+) 1)
    (new-save-level eqtb +semi-simple-group+)
    (let ((location (make-csname eqtb "blub")))
      (is = +relax-cmd+ (eq-type eqtb location))
      (is = +too-big-char+ (equiv eqtb location))
      (is = location (last-cs-name eqtb))
      (is = location (lookup-csname eqtb "blub"))
      (unsave eqtb)
      (is = +undefined-cs-cmd+ (eq-type eqtb location))
      (is = location (lookup-cs eqtb "blub" nil))
      (false (lookup-csname eqtb "blub")))
    (false (lookup-csname eqtb "never seen"))
    (is = +undefined-control-sequence+ (lookup-cs eqtb "never seen" nil))))

(define-test "active characters share the hash table under U+FFFF"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (is = (lookup-active eqtb 97 t)
        (lookup-cs eqtb (coerce (list (code-char #xFFFF) #\a) 'string) nil))
    (true (/= (lookup-active eqtb 97 nil) (lookup-cs eqtb "a" t)))))

(define-test "primitives keep their names when redefined"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (true (primitive-meaning-p eqtb "relax"))
    (eq-define eqtb (lookup-cs eqtb "relax" nil) +char-given-cmd+ 65)
    (false (primitive-meaning-p eqtb "relax"))
    (is = +relax-cmd+ (primitive-command (find-primitive eqtb "relax")))
    (is = +relax-cmd+ (eq-type eqtb +frozen-relax+))
    (is = +undefined-control-sequence+ (lookup-cs eqtb "Umathcode" nil))
    (enable-primitive eqtb "Umathcode")
    (true (primitive-meaning-p eqtb "Umathcode"))
    (is string= "luatexUmathcode" (cs-text eqtb (enable-primitive eqtb "Umathcode" "luatex")))
    (is string= "luafunction" (cs-text eqtb (enable-primitive eqtb "luafunction" "lua")))
    (false (enable-primitive eqtb "nosuchprimitive"))))

(define-test "the frozen \\right is called \\right and means \\Umiddle"
  :parent pinned
  (let* ((eqtb (fresh-eqtb))
         (umiddle (find-primitive eqtb "Umiddle")))
    (is equalp "right" (cs-text eqtb +frozen-right+))
    (is = (primitive-command umiddle) (eq-type eqtb +frozen-right+))
    (is eql (primitive-chr umiddle) (equiv eqtb +frozen-right+))
    (false (eql (primitive-chr (find-primitive eqtb "right")) (equiv eqtb +frozen-right+)))))

(define-test "print-cs spacing"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (flet ((shown (location)
             (with-output-to-string (stream) (print-cs eqtb location stream))))
      (is string= "\\foo " (shown (lookup-cs eqtb "foo" t)))
      (is string= "\\a " (shown (lookup-cs eqtb "a" t)))
      (is string= "\\1" (shown (lookup-cs eqtb "1" t)))
      (is string= "~" (shown (lookup-active eqtb 126 t)))
      (is string= "\\csname\\endcsname " (shown +null-cs+)))))

(define-test "copying a category code table forgets its saved values"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (new-save-level eqtb +simple-group+)
    (set-cat-code eqtb 65 13 nil)
    (copy-cat-codes eqtb 0 1)
    (set-cat-code eqtb 66 13 nil 1)
    (initex-cat-codes eqtb 1)
    (unsave eqtb)
    (is = +letter-cmd+ (cat-code eqtb 65))
    (is = +letter-cmd+ (cat-code eqtb 66 1))
    (true (valid-cat-code-table-p eqtb 1))
    (false (valid-cat-code-table-p eqtb 2))))

(define-test "hyphenation codes ignore groups and default to lccodes"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (is = 97 (hj-code eqtb 3 65))
    (hj-codes-from-lc-codes eqtb 3)
    (new-save-level eqtb +simple-group+)
    (set-hj-code eqtb 3 65 7)
    (unsave eqtb)
    (is = 7 (hj-code eqtb 3 65))
    (is = 97 (hj-code eqtb 4 65))))

(define-test "packed math codes"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (is equal '(0 0 200) (multiple-value-list (math-code eqtb 200)))
    (set-math-code eqtb 200 8 0 0 nil)
    (is equal '(8 0 0) (multiple-value-list (math-code eqtb 200)))
    (set-math-code eqtb 200 7 255 5 nil)
    (is = (- (* 2047 (ash 1 21)) (ash 1 32) -5) (math-code-number eqtb 200))
    (is = -1 (del-code-number eqtb 40))
    (set-del-code eqtb 40 0 #x28 3 0 nil)
    (is = #x028300 (del-code-number eqtb 40))))

(define-test "capacity and confusion"
  :parent pinned
  (let ((eqtb (fresh-eqtb)))
    (fail (unsave eqtb) 'confusion))
  (let ((eqtb (make-eqtb :save-size 100)))
    (fail (loop (new-save-level eqtb +simple-group+)) 'capacity-exceeded)
    (is string= "save size"
        (handler-case (loop (new-save-level eqtb +simple-group+))
          (capacity-exceeded (condition) (capacity-exceeded-name condition)))))
  (let ((eqtb (make-eqtb :save-size 1000000)))
    (is string= "grouping levels"
        (handler-case (loop (new-save-level eqtb +simple-group+))
          (capacity-exceeded (condition) (capacity-exceeded-name condition))))
    (is = 65535 (cur-level eqtb))))
