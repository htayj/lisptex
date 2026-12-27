(in-package :lisptex.nodes.tests)

;;; Glyph language data

(defparameter *language-fields* '("lang" "left" "right" "uchyph"))

(defun random-assignments ()
  (loop repeat (between 1 5)
        collect (list (nth (random 4) *language-fields*)
                      (pick 0 1 (between -3 300) (between 0 16383) (between -40000 40000)))))

(defun simpler-assignments (assignments)
  (remove nil
          (append (shorter-lists assignments)
                  (simpler-elements assignments
                                    (lambda (assignment)
                                      (loop for simpler in (simpler-integers (second assignment))
                                            collect (list (first assignment) simpler)))))))

(defparameter *language-driver* "
local out = io.open('out.txt', 'w')
for line in io.lines('cases') do
  local n = node.new('glyph')
  for field, value in line:gmatch('(%a+)=(%-?%d+)') do n[field] = math.tointeger(tonumber(value)) end
  out:write(n.lang, ' ', n.left, ' ', n.right, ' ', n.uchyph, '\\n')
end
out:close()
")

(defun language-text (assignments)
  (let ((glyph (new-node +glyph+)))
    (loop for (field value) in assignments do (setf (node-field glyph field) value))
    (format nil "~{~d~^ ~}"
            (loop for field in *language-fields* collect (node-field glyph field)))))

(defun language-data-agrees-p (cases)
  (let ((theirs (butlast
                 (uiop:split-string
                  (nth-value 1 (run-luatex "\\directlua{dofile('driver.lua')}"
                                           "driver.lua" *language-driver*
                                           "cases" (format nil "~:{~@{~{~a=~d ~}~}~%~}" cases)))
                  :separator '(#\Newline)))))
    (every-result-right-p (same-as-luatex #'language-text) cases theirs)))

(p:define-test language-data-is-packed-as-in-luatex
  (agrees #'language-data-agrees-p
          (make-instance 'batch-generator :make #'random-assignments
                                          :simplify #'simpler-assignments :size 2000)))

;;; Nodes that only TeX itself can make

(defun tex-display (material)
  (first (displays-in-log
          (run-luatex (format nil "~a\\showboxdepth=100 \\showboxbreadth=100 ~
                                   \\immediate\\write-1{<<CASE 1>>}\\setbox0~a\\showbox0"
                              *font-setup* material))
          1)))

(defun display (node)
  (logged-box node :depth 100 :breadth 100))

(defun spec (width stretch stretch-order shrink shrink-order)
  (let ((spec (new-spec)))
    (setf (spacing-width spec) width
          (spacing-stretch spec) stretch
          (spacing-stretch-order spec) stretch-order
          (spacing-shrink spec) shrink
          (spacing-shrink-order spec) shrink-order)
    spec))

(defun vbox (&rest nodes)
  (let ((box (retype-node (new-null-box 0) +vlist+)))
    (setf (box-list box) (link-nodes nodes))
    box))

(p:define-test insertions-show-their-split-skip
  (let ((ins (new-node +ins+ 250)) (rule (new-rule)))
    (setf (rule-height rule) 26214 (rule-depth rule) 0
          (ins-height ins) 26214 (ins-depth ins) (* 4 65536) (ins-cost ins) 77
          (ins-split-top ins) (spec 65536 (* 2 65536) 2 (* 3 65536) 0)
          (ins-list ins) rule)
    (let ((box (vbox ins))
          (theirs (tex-display "\\vbox{\\splittopskip=1pt plus 2fil minus 3pt
\\insert250{\\splitmaxdepth=4pt\\floatingpenalty=77 \\hrule}}")))
      (p:is equal theirs (display box))
      (p:is equal theirs (display (copy-node box))))))

(p:define-test discretionaries-keep-negative-penalties
  (let ((disc (new-disc -50)) (box (new-null-box 0)))
    (setf (box-list box) disc)
    (p:is equal
          (tex-display "\\hbox{\\hyphenpenalty=-50 \\exhyphenpenalty=-50 \\discretionary{}{}{}}")
          (display box))))

(p:define-test parameter-glue-and-leaders-from-tex
  (let ((rule (new-rule)) (leaders (new-glue (spec 0 65536 2 0 0) 101)))
    (setf (glue-leader leaders) rule (rule-width rule) 65536)
    (let ((box (new-null-box 1)))
      (setf (box-width box) 655360 (box-glue-set box) 10f0 (box-glue-sign box) 1
            (box-glue-order box) 2 (box-list box) leaders
            (box-height box) 0)
      (p:is equal
            (tex-display "\\hbox dir TRT to 10pt{\\cleaders\\vrule width 1pt\\hskip 0pt plus 1fil}")
            (display box)))))

;;; References, hooks and errors

(p:define-test hooks-see-every-shared-datum
  (let* ((copied '()) (released '())
         (*copy-datum* (lambda (kind value) (push (cons kind value) copied) (list value)))
         (*release-datum* (lambda (kind value) (push (cons kind value) released)))
         (mark (new-node +mark+)) (literal (new-node +whatsit+ +pdf-literal+)))
    (setf (mark-tokens mark) :text
          (literal-kind literal) 1
          (literal-data literal) 7)
    (p:is equal '(:text) (mark-tokens (copy-node mark)))
    (p:is equal '(7) (literal-data (copy-node literal)))
    (p:is equal '((:lua . 7) (:tokens . :text)) copied)
    (flush-node mark)
    (flush-node literal)
    (p:is equal '((:lua . 7) (:tokens . :text)) released)))

(p:define-test property-hooks-follow-nodes-with-attributes
  (let* ((copies '()) (flushed '())
         (*node-copied* (lambda (copy original) (push (list copy original) copies)))
         (*node-flushed* (lambda (node) (push node flushed)))
         (kern (new-kern 5)) (spec (new-spec)) (copy (copy-node kern)))
    (copy-node spec)
    (p:is equal (list (list copy kern)) copies)
    (flush-node kern)
    (flush-node spec)
    (p:is equal (list kern) flushed)))

(p:define-test links-share-their-action-until-the-last-flush
  (let ((link (new-node +whatsit+ +pdf-start-link+)) (action (new-node +whatsit+ +pdf-action+)))
    (setf (start-link-action link) action)
    (let ((copy (copy-node link)))
      (p:is eq action (start-link-action copy))
      (flush-node link)
      (p:false (node-freed action))
      (flush-node copy)
      (p:true (node-freed action)))))

(p:define-test fractions-share-their-middle-delimiter
  (let ((fraction (new-node +fraction+)))
    (setf (fraction-middle fraction) (new-node +delim+)
          (fraction-left fraction) (new-node +delim+))
    (let ((copy (copy-node fraction)))
      (p:is eq (fraction-middle fraction) (fraction-middle copy))
      (p:isnt eq (fraction-left fraction) (fraction-left copy)))))

(p:define-test freed-nodes-are-refused
  (let ((glyph (new-glyph 0 65))
        (next (new-kern 5)))
    (couple-nodes glyph next)
    (flush-node glyph)
    (p:is eq nil (node-next glyph))
    (flush-node next)
    (p:fail (flush-node glyph) 'node-error)
    (p:fail (flush-node-list glyph) 'node-error)
    (p:is = +temp+ (node-id (handler-bind ((node-warning #'muffle-warning)) (copy-node glyph)))))
  (p:fail (new-node 50) 'node-error)
  (p:fail (new-node +whatsit+ 12) 'node-error)
  (p:fail (node-field (new-glyph 0 65) "width") 'node-error)
  (p:fail (node-field (new-kern 0) "nonsense") 'node-error)
  (p:fail (flush-node (new-node +align-record+)) 'node-error))

(p:define-test freed-node-attributes-do-nothing
  (let ((*attribute-source* nil))
    (invalidate-attribute-cache)
    (let ((warnings '())
          (glyph (new-glyph 0 97))
          (shared-live (new-glyph 0 98))
          (shared-freed (new-glyph 0 99))
          (plain-freed (new-glyph 0 100))
          (spec (new-spec)))
      (set-attribute glyph 1 10)
      (set-attribute shared-live 1 20)
      (assign-attributes shared-freed (node-attr shared-live))
      (flush-node glyph)
      (flush-node shared-freed)
      (flush-node plain-freed)
      (flush-node spec)
      (let ((before (node-usage-string)))
        (handler-bind ((node-warning (lambda (c)
                                       (push (princ-to-string c) warnings)
                                       (muffle-warning c))))
          (set-attribute glyph 1 99)
          (set-attribute glyph 2 42)
          (p:is = +unused-attribute+ (unset-attribute glyph 1))
          (p:is = +unused-attribute+ (unset-attribute glyph 1 10))
          (set-attribute shared-freed 1 77)
          (set-attribute shared-freed 2 88)
          (p:is = +unused-attribute+ (unset-attribute shared-freed 1))
          (set-attribute plain-freed 1 5)
          (p:is = +unused-attribute+ (unset-attribute plain-freed 1))
          (p:is = +unused-attribute+ (unset-attribute spec 1)))
        (p:is equal '() warnings)
        (p:is string= before (node-usage-string))
        (p:is = 20 (has-attribute shared-live 1))
        (p:is = +unused-attribute+ (has-attribute shared-live 2)))
      (flush-node shared-live))))

(p:define-test live-node-freed-attribute-list-warns-with-number
  (let ((*attribute-source* nil))
    (invalidate-attribute-cache)
    (flet ((capture (number-fn)
             (let ((*node-number* number-fn)
                   (warnings '())
                   (glyph (new-glyph 0 97)))
               (set-attribute glyph 1 10)
               (release-attributes (node-attr glyph))
               (handler-bind ((node-warning (lambda (c)
                                              (push (princ-to-string c) warnings)
                                              (muffle-warning c))))
                 (p:is = +unused-attribute+ (unset-attribute glyph 1))
                 (set-attribute glyph 2 30))
               (flush-node glyph)
               (nreverse warnings))))
      (let ((numbered (capture (constantly 4321))))
        (p:is equal '("node 4321 has an attribute list that is free already, case 2"
                      "node 4321 has an attribute list that is free already, case 1")
              numbered)
        (p:true (every (lambda (msg) (null (search "#<" msg))) numbered)))
      (let ((fallback (capture nil)))
        (p:is equal '("node 0 has an attribute list that is free already, case 2"
                      "node 0 has an attribute list that is free already, case 1")
              fallback)
        (p:true (every (lambda (msg) (null (search "#<" msg))) fallback))))))

(p:define-test freed-node-copy-and-double-free-name-node-number
  (let ((*node-number* (constantly 777)))
    (flet ((copy-warning (node)
             (let ((message nil))
               (handler-bind ((node-warning (lambda (c)
                                              (setf message (princ-to-string c))
                                              (muffle-warning c))))
                 (flush-node (copy-node node)))
               message))
           (flush-error (node)
             (handler-case (progn (flush-node node) nil)
               (node-error (c) (princ-to-string c)))))
      (let ((glyph (new-glyph 0 (char-code #\a)))
            (kern (new-kern 5))
            (unnamed (new-node +whatsit+ 5)))
        (flush-node glyph)
        (flush-node kern)
        (flush-node unnamed)
        (let ((messages (list (copy-warning glyph) (flush-error glyph)
                              (copy-warning kern) (flush-error kern)
                              (copy-warning unnamed) (flush-error unnamed))))
          (p:is equal '("attempt to copy free glyph (a) node 777, ignored"
                        "attempt to double-free glyph (a) node 777, ignored"
                        "attempt to copy free kern node 777, ignored"
                        "attempt to double-free kern node 777, ignored"
                        "attempt to copy free (null) node 777, ignored"
                        "attempt to double-free (null) node 777, ignored")
                messages)
          (p:true (every (lambda (msg) (null (search "#<" msg))) messages)))))))

(p:define-test static-node-not-counted-in-usage
  (let ((before (node-usage-string)))
    (make-static-node +temp+)
    (make-static-node +glue-spec+)
    (p:is string= before (node-usage-string))))

(p:define-test list-links-and-discretionary-tails
  (let ((nodes (loop repeat 4 collect (new-kern 1))) (disc (new-disc 0)))
    (loop for (a b) on nodes when b do (setf (node-next a) b))
    (p:is eq (fourth nodes) (tail-of-list (first nodes)))
    (p:is eq (fourth nodes) (fix-node-list (first nodes)))
    (p:is eq (third nodes) (node-prev (fourth nodes)))
    (setf (disc-replace disc) (first nodes))
    (p:is eq (fourth nodes) (nesting-tail (disc-replace-head disc)))
    (let ((part (copy-node-list (first nodes) (third nodes))))
      (p:is eq nil (node-next (node-next part))))
    (let ((copy (copy-node disc)))
      (p:isnt eq (disc-replace-head disc) (disc-replace-head copy))
      (p:is eq (tail-of-list (disc-replace copy)) (nesting-tail (disc-replace-head copy))))))

(p:define-test a-linked-node-prints-without-its-neighbours
  (let ((first (new-kern 1)) (second (new-kern 2)) (box (new-null-box 0)))
    (setf (node-next first) second (node-prev second) first (box-list box) first)
    (let ((*print-level* nil) (*print-length* nil) (*print-circle* nil))
      (dolist (node (list first second box))
        (let ((text (prin1-to-string node)))
          (p:is = 1 (count #\< text))
          (p:true (search (format nil " ~a/~d" (node-type-name (node-id node)) (node-subtype node))
                          text)))))))

(p:define-test only-hlist-and-vlist-nodes-start-without-a-direction
  (let ((ids (list +hlist+ +vlist+ +unset+)))
    (p:is equal '(-1 -1 0) (mapcar (lambda (id) (box-direction (new-node id))) ids))
    (p:is equal (format nil "~{~d ~}" (mapcar (lambda (id) (box-direction (new-node id))) ids))
          (nth-value 1 (run-luatex (format nil "\\directlua{local out = io.open('out.txt', 'w')
for _, id in ipairs{~{~d~^, ~}} do
out:write(node.direct.getfield(node.direct.new(id), 'direction') or -1, ' ') end
out:close()}" ids))))))

;;; The limits on the reference

(p:define-test a-looping-luatex-is-stopped
  (let ((*luatex-seconds* 2))
    (p:true (nth-value 2 (run-luatex "\\directlua{while true do end}"))))
  (p:false (nth-value 2 (run-luatex "\\relax"))))

(p:define-test luatex-has-a-memory-limit
  (flet ((allocate ()
           (nth-value 1 (run-luatex "\\directlua{local text = string.rep('x', 600000000)
local out = io.open('out.txt', 'w') out:write(text:len()) out:close()}"))))
    (p:is equal "600000000" (allocate))
    (let ((*luatex-kilobytes* 500000))
      (p:is equal nil (allocate)))))

(p:define-test attached-parts-point-back-at-their-head
  (loop for (part head) in (list (list :pre #'disc-pre-head) (list :post #'disc-post-head)
                                 (list :replace #'disc-replace-head))
        do (let ((disc (new-disc 0)) (nodes (list (new-kern 1) (new-kern 2))))
             (attach-disc-part disc part (link-nodes nodes))
             (p:is eq (first nodes) (node-next (funcall head disc)))
             (p:is eq (funcall head disc) (node-prev (first nodes)))
             (p:is eq (second nodes) (nesting-tail (funcall head disc)))
             (p:is eq nil (node-prev (node-next (funcall head (copy-node disc)))))
             (attach-disc-part disc part nil)
             (p:is eq nil (nesting-tail (funcall head disc))))))

;;; The deadlines and the shrinking of the generated tests

(defmacro with-own-failure-log (&body body)
  `(let ((*failure-log* (format nil "test-watchdog-~36r.log"
                                (random (ash 1 62) (make-random-state t))))
         (*difference* nil))
     (unwind-protect (progn ,@body)
       (uiop:delete-file-if-exists (scratch-file *failure-log*)))))

(defun shrunk-count (property)
  "What becomes of a failing batch of the numbers 1 to 120."
  (let ((generator (make-instance 'batch-generator
                                  :make (let ((n 0)) (lambda () (incf n)))
                                  :simplify (lambda (n) (when (> n 0) (list (floor n 2) (1- n))))
                                  :size 120)))
    (c:generate generator)
    (setf (c:cached-value generator) (loop for n from 1 to 120 collect n))
    (p:false (funcall property (c:cached-value generator)))
    (c:shrink generator property)
    (c:cached-value generator)))

(p:define-test a-judgement-that-loops-is-a-logged-failure
  (with-own-failure-log
    (p:false (every-case-right-p (lambda (case) (loop until (eql case 0))) '(0 77) :seconds 1/5))
    (p:is = 77 (getf *difference* :case))
    (p:true (getf *difference* :inconclusive))
    (p:true (getf *difference* :frames))
    (p:true (search ":CASE 77" (read-octet-text (scratch-file *failure-log*))))))

(p:define-test an-error-in-a-judgement-is-a-failure
  (p:false (let ((*difference* nil))
             (every-case-right-p (lambda (case) (error "No ~d" case)) '(5)))))

(p:define-test a-reference-that-stops-early-is-a-failure
  (let ((*difference* nil))
    (p:false (every-result-right-p (same-as-luatex #'1+) '(1 2 3) '(2 3)))
    (p:is equal '(:case 3 :luatex nil :lisptex 4) *difference*)))

(p:define-test a-failure-that-returns-shrinks
  (with-own-failure-log
    (p:is equal '(41)
          (shrunk-count (lambda (numbers)
                          (every-case-right-p (lambda (n) (when (> n 40) (list :case n)))
                                              numbers))))))

(p:define-test a-failure-that-does-not-return-is-judged-twice-more
  (with-own-failure-log
    (let ((runs 0))
      (p:is equal '(100)
            (shrunk-count (lambda (numbers)
                            (incf runs)
                            (every-case-right-p (lambda (n)
                                                  (when (and (= runs 1) (= n 100)) (list :case n)))
                                                numbers))))
      (p:true (getf *difference* :not-reproduced))
      (p:is = 3 runs))))

(p:define-test a-failure-that-needs-another-case-shrinks-to-both
  (with-own-failure-log
    (p:is equal '(2 3)
          (shrunk-count (lambda (numbers)
                          (let ((seen nil))
                            (every-case-right-p (lambda (n)
                                                  (when (= n 2) (setf seen t))
                                                  (when (and seen (= n 3)) (list :case n)))
                                                numbers)))))))

(p:define-test shrinking-stops-at-its-deadline
  (with-own-failure-log
    (let ((*shrink-seconds* 1/2) (start (get-internal-real-time)))
      (p:is equal nil
            (rest (shrunk-count (lambda (numbers)
                                  (sleep 1/20)
                                  (every-case-right-p (lambda (n) (when (> n 1) (list :case n)))
                                                      numbers)))))
      (p:true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))))
