(in-package :lisptex.nodes.tests)

;;; A case is a tree for \box0 and the parameters of the display.

(defstruct (shown (:type list)) tree depth breadth escape tracing new-line)

(defun random-shown ()
  (make-shown :tree (random-tree (pick "hlist" "hlist" "vlist") 5)
              :depth (pick 100 100 100 (between -1 9))
              :breadth (pick 1000 1000 (between -1 5))
              :escape (pick 92 92 92 -1 0 47 233 #x263a #x1f600 #x110000)
              :tracing (pick 0 0 (between -1 8))
              :new-line (pick -1 -1 10 0 43)))

(defun simpler-shown (shown)
  (destructuring-bind (tree . parameters) shown
    (append (loop for simpler in (simpler-trees tree)
                  when (member (first simpler) '("hlist" "vlist") :test #'string=)
                    collect (cons simpler parameters))
            (loop for standard in '(100 1000 92 0 -1)
                  for parameter in parameters
                  for i from 0
                  unless (eql parameter standard)
                    collect (cons tree (append (subseq parameters 0 i) (list standard)
                                               (nthcdr (1+ i) parameters)))))))

(defun our-display (shown)
  (logged-box (build-tree (shown-tree shown))
              :depth (shown-depth shown) :breadth (shown-breadth shown)
              :escape-char (shown-escape shown) :tracing-fonts (shown-tracing shown)
              :new-line-char (shown-new-line shown)))

(defun shown-chunk (shown)
  (with-output-to-string (s)
    (write-string "tex.setbox(0," s)
    (lua-tree (shown-tree shown) s)
    (format s ") P(~d,~d,~d,~d,~d)" (shown-depth shown) (shown-breadth shown)
            (shown-escape shown) (shown-tracing shown) (shown-new-line shown))))

(defparameter *show-driver* "
local chunk = run_chunks('chunks')
function P(depth, breadth, escape, tracing, newline)
  tex.showboxdepth = depth
  tex.showboxbreadth = breadth
  tex.escapechar = escape
  tex.tracingfonts = tracing
  tex.newlinechar = newline
end
function show_case(i)
  tex.newlinechar = -1
  texio.write_nl('log', '<<CASE ' .. i .. '>>')
  chunk(i)
end
")

(defun displays-in-log (log count)
  "The texts between `box0=' and `OK.' per case, NIL where the run failed."
  (loop for i from 1 to count
        for start = (search (format nil "<<CASE ~d>>" i) log)
        for box = (and start (search "box0=" log :start2 start))
        for end = (and box (search (format nil "~%~%! OK.") log :start2 box))
        for next = (and start (search "<<CASE" log :start2 (1+ start)))
        collect (and end (or (null next) (< end next))
                     (format nil "~a~%" (subseq log (+ box 5) end)))))

(defun luatex-displays (cases)
  (let ((log (run-luatex
              (format nil "~a\\directlua{dofile('builders.lua') dofile('driver.lua')}~%~
                           ~{\\directlua{show_case(~d)}\\showbox0~%~}"
                      *font-setup*
                      (loop for i from 1 to (length cases) collect i))
              "builders.lua" *lua-builders*
              "driver.lua" *show-driver*
              "chunks" (format nil "~{~a~%~}" (mapcar #'shown-chunk cases)))))
    (displays-in-log log (length cases))))

(defun displays-agree-p (cases)
  (every-result-right-p (lambda (shown theirs)
                          (let ((ours (our-display shown)))
                            (cond ((equal ours theirs) nil)
                                  ((and theirs (> (length theirs) 2000))
                                   (list :case shown :lines (first-difference theirs ours)))
                                  (t (list :case shown :luatex theirs :lisptex ours)))))
                        cases (luatex-displays cases)))

(defun check-displays (make &key (size 250) (trials 1))
  (agrees #'displays-agree-p
          (make-instance 'batch-generator :make make :simplify #'simpler-shown :size size)
          :trials trials))

(p:define-test showbox-agrees-with-luatex
  (check-displays #'random-shown :trials (trials)))

(defun flat-case (trees)
  (make-shown :tree `("hlist" 0 ("direction" . 0) ("head" . (:list ,@trees)))
              :depth 100 :breadth 100000 :escape 92 :tracing 0 :new-line -1))

(defun first-difference (text other)
  "The first differing lines, to keep reports readable."
  (loop for (a b) on (mapcar (lambda (s) (uiop:split-string s :separator '(#\Newline)))
                             (list text other))
        when b return (loop for x in a for y in b unless (equal x y) return (list x y))))

(defun trees-of (types)
  (lambda ()
    (flat-case (loop repeat 8 collect (random-tree (nth (random (length types)) types) 4)))))

(p:define-test whatsits-agree-with-luatex
  (check-displays (trees-of '("whatsit")) :trials 2))

(p:define-test math-lists-agree-with-luatex
  (check-displays (trees-of *noads*) :size 150 :trials 2))

(defun subtype-sweep (type subtypes)
  (flat-case (loop for subtype in subtypes
                   for tree = `(,type ,subtype
                                      ,@(when (member type '("hlist" "vlist") :test #'string=)
                                          '(("direction" . 1))))
                   when (well-formed-p tree) collect tree)))

(p:define-test every-subtype-is-shown-as-in-luatex
  (let ((unflushable '("align_record" "pseudo_file"))
        (unavailable '("whatsit" "glue_spec" "pseudo_line" "shape")))
    (flet ((sweep (type)
             (subtype-sweep type (loop for subtype from 0 to (if (string= type "glue") 103 110)
                                       collect subtype))))
      (p:is equal t
            (displays-agree-p
             (loop for (nil . type) in (node-types)
                   unless (member type (append unflushable unavailable) :test #'string=)
                     collect (sweep type))))
      (dolist (type unflushable)
        (p:is equal t (displays-agree-p (list (sweep type)))))
      (p:is equal t (displays-agree-p (list (subtype-sweep "whatsit" (remove 20 *whatsits*))))))))
