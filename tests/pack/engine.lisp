(in-package :lisptex.pack.tests)

;;; Boxes that TeX itself packs, for the parts the node library cannot reach.

(defun make-tree-list (&rest trees)
  (build-value (cons :list trees)))

(defun glue-tree (subtype width &optional (stretch 0) (stretch-order 0))
  `("glue" ,subtype ("width" . ,width) ("stretch" . ,stretch) ("stretch_order" . ,stretch-order)))

(defun rule-tree (&key (width +null-flag+) (height +null-flag+) (depth +null-flag+))
  `("rule" 0 ("width" . ,width) ("height" . ,height) ("depth" . ,depth)))

(defun reported (function trees size &rest options)
  "What packing TREES to SIZE writes, from the start of a line."
  (let* ((*fonts* *font-names*)
         (packer (apply #'make-packer
                        :fonts nil
                        :printer (make-instance 'report-printer :depth 100 :breadth 100)
                        options)))
    (funcall function packer (apply #'make-tree-list trees) :size size :mode :exactly
                                                            :direction 0)
    (get-output-stream-string (log-octets (packer-printer packer)))))

(defparameter *contexts* "\\showboxdepth=100 \\showboxbreadth=100
\\hsize=50pt \\setbox0\\vbox{\\noindent
\\vrule width 60pt
\\par}
\\setbox0\\vbox{\\halign to 10pt{#\\cr
\\vrule width 20pt\\cr}}
\\setbox0\\hbox{\\valign to 10pt{#\\cr
\\hrule height 20pt\\cr}}
\\output{\\setbox1\\hbox to 1pt{\\vrule width 5pt}\\setbox1\\vbox to 1pt{\\hrule height 5pt}%
\\setbox0\\box255 \\global\\deadcycles=0 }
\\vsize=100pt \\hrule \\penalty-10000
")

(p:define-test reports-name-their-context
  (let ((log (run-luatex *contexts*)) (pt 65536))
    (flet ((appears (text)
             (p:is eql t (and (search text log) t) "~a~%is not in~%~a" text log)))
      (appears (reported #'hpack
                         `(("local_par" 0) ,(rule-tree :width (* 60 pt))
                           ("penalty" 2 ("penalty" . 10000)) ,(glue-tree 15 0) ,(glue-tree 9 0))
                         (* 50 pt) :begin-line 4 :line 6))
      (appears (reported #'hpack
                         `(,(glue-tree 12 0) ("unset" 0 ("width" . ,(* 20 pt)))
                           ,(glue-tree 12 0))
                         (* 10 pt) :begin-line -7 :line 8))
      (appears (reported #'vpack
                         `(,(glue-tree 12 0) ("unset" 0 ("width" . 0) ("height" . ,(* 20 pt)))
                           ,(glue-tree 12 0))
                         (* 10 pt) :begin-line -9 :line 10))
      (appears (reported #'hpack (list (rule-tree :width (* 5 pt))) pt :output-active t))
      (appears (reported #'vpack (list (rule-tree :height (* 5 pt) :depth 0)) pt :output-active t)))))

(defun random-column ()
  "Interline parameters followed by the heights and depths of boxes."
  (list* (random-size) (random-size) (random-size)
         (loop repeat (between 1 4) collect (cons (random-size) (random-size)))))

(defun column-source (column)
  (destructuring-bind (baseline-skip line-skip limit &rest boxes) column
    (format nil "\\setbox0\\vbox{\\baselineskip=~dsp plus 3sp\\lineskip=~dsp minus 2fil~
                 \\lineskiplimit=~dsp ~:{\\hbox{\\vrule height ~dsp depth ~dsp width 1sp}~}}~
                 \\directlua{column()}"
            baseline-skip line-skip limit
            (loop for (height . depth) in boxes collect (list height depth)))))

(defun our-column (column)
  (destructuring-bind (baseline-skip line-skip limit &rest boxes) column
    (let* ((packer (make-packer)) (head (new-node +temp+)) (tail head)
           (previous-depth +ignore-depth+) (baseline (new-spec)) (line (new-spec)))
      (setf (spacing-width baseline) baseline-skip (spacing-stretch baseline) 3
            (spacing-width line) line-skip (spacing-shrink line) 131072 (spacing-shrink-order line) 2)
      (loop for (height . depth) in boxes
            for box = (hpack packer (make-tree-list (rule-tree :width 1 :height height
                                                               :depth depth)))
            do (setf (values tail previous-depth)
                     (append-to-vlist packer box tail previous-depth
                                      :baseline-skip baseline :line-skip line
                                      :line-skip-limit limit)))
      (with-output-to-string (s)
        (do-nodes (node (node-next head))
          (if (glue-p node)
              (format s "~d ~d ~d ~d " (node-subtype node) (spacing-width node)
                      (spacing-stretch node) (spacing-shrink node))
              (format s "box ")))))))

(defun columns-agree-p (columns)
  (multiple-value-bind (log out)
      (run-luatex (format nil "\\directlua{dofile('column.lua')}~%~{~a~%~}"
                          (mapcar #'column-source columns))
                  "column.lua" "
local out = io.open('out.txt', 'w')
function column()
  for n in node.traverse(tex.box[0].head) do
    if node.type(n.id) == 'glue' then
      out:write(string.format('%d %d %d %d ', n.subtype, n.width, n.stretch, n.shrink))
    else out:write('box ') end
  end
  out:write('\\n') out:flush()
end")
    (declare (ignore log))
    (loop for column in columns
          for ours = (our-column column)
          for theirs in (uiop:split-string out :separator '(#\Newline))
          always (or (string= ours theirs)
                     (progn (setf *difference* (list column :luatex theirs :lisptex ours)) nil)))))

(p:define-test interline-glue-agrees-with-luatex
  (agrees #'columns-agree-p
          (make-instance 'batch-generator :make #'random-column
                                          :simplify (constantly '()) :size 300)))

(defparameter *filters* "
local out = io.open('out.txt', 'w')
local function name(value) return value == nil and 'nil' or tostring(value) end
callback.register('hpack_filter', function(head, group, size, mode, direction)
  out:write(table.concat({ 'h', node.type(head.id), group, size, mode, name(direction) }, ' '), '\\n')
  return true
end)
callback.register('vpack_filter', function(head, group, size, mode, depth, direction)
  out:write(table.concat({ 'v', node.type(head.id), group, size, mode, depth, name(direction) },
                         ' '), '\\n')
  return true
end)
")

(p:define-test filters-get-the-arguments-of-the-callbacks
  (let* ((calls '())
         (note (lambda (kind)
                 (lambda (head group size mode &rest more)
                   (push (format nil "~a ~a ~a ~d ~(~a~)~{ ~a~}" kind
                                 (node-type-name (node-id head)) group size mode
                                 (append (butlast more 2)
                                         (list (nth (car (last more 2))
                                                    '("TLT" "TRT" "LTL" "RTT")))))
                         calls)
                   t)))
         (packer (make-packer :box-max-depth 7 :hbadness 10000 :vbadness 10000
                              :hpack-filter (funcall note "h") :vpack-filter (funcall note "v"))))
    (package-hbox packer (under-construction (make-tree-list (rule-tree :width 5))) nil
                  :size 9 :mode :exactly :direction 1 :group "hbox")
    (package-vbox packer (under-construction (make-tree-list (rule-tree :height 5)))
                  :size 3 :mode :additional :direction 0 :group "vbox")
    (package-hbox packer (under-construction nil) nil :direction 0 :group "hbox")
    (p:is equal
          (nth-value 1 (run-luatex "\\directlua{dofile('filters.lua')}\\hbadness=10000
\\boxmaxdepth=7sp \\setbox0\\hbox bdir 1 to 9sp{\\vrule width5sp}
\\setbox0\\vbox bdir 0 spread 3sp{\\hrule height5sp}\\setbox0\\hbox{}
\\directlua{callback.register('vpack_filter',nil)callback.register('hpack_filter',nil)}
" "filters.lua" *filters*))
          (format nil "~{~a~%~}" (reverse calls)))))

(p:define-test filters-replace-drop-and-prepare-lists
  (let* ((order '())
         (list (make-tree-list (rule-tree :width 5)))
         (head (under-construction list))
         (step (lambda (name) (lambda (from to)
                                (push (list name (eq from head) (eq to list)) order))))
         (packer (make-packer :hyphenate (funcall step :hyphenate)
                              :ligkern (funcall step :ligkern)
                              :hpack-filter (constantly (make-tree-list (rule-tree :width 8)))
                              :vpack-filter (constantly nil))))
    (p:is = 8 (box-width (filtered-hpack packer head list)))
    (p:is equal '((:hyphenate t t) (:ligkern t t)) (reverse order))
    (p:is = 5 (box-width (filtered-hpack packer head list :just-pack t)))
    (p:is = 2 (length order))
    (let ((dropped (make-tree-list (rule-tree :width 5))))
      (p:false (box-list (filtered-vpack packer dropped)))
      (p:true (node-freed dropped)))))
