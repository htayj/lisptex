(in-package :lisptex.linebreak.tests)

;;; The reference builds each paragraph through the node library, breaks it with
;;; tex.linebreak and shows the lines in \box100.

(defclass test-printer (stream-printer) ())

(defmethod describe-font ((printer test-printer) font)
  (case font
    (0 (values "nullfont" "nullfont" 0 0))
    (1 (values "cmr10" "ten" 655360 655360))
    (2 (values "cmr10" "twelve" 786432 655360))
    (3 (values "luafont" "three" 655360 655360))))

(defparameter *baseline-skip* (pt 12))
(defparameter *line-skip* (pt 1))
(defparameter *fill-stretch* 65536 "The fil stretch of the glue \\lastlinefit looks at.")

(defun make-builder (plist &optional (fonts (test-fonts)))
  (make-instance 'vlist-builder
                 :packer (pack:make-packer :fonts fonts
                                           :adjust-spacing (parameter plist :adjust-spacing)
                                           :tracing-lost-chars
                                           (parameter plist :tracing-lost-chars))
                 :baseline-skip (build-spec (list *baseline-skip* 0 0 0 0))
                 :line-skip (build-spec (list *line-skip* 0 0 0 0))))

(defun show-lines (list)
  (let ((box (new-node +vlist+)))
    (setf (box-list box) list
          (box-direction box) 0)
    (prog1 (show-box-to-string box :class 'test-printer :depth 10000 :breadth 100000)
      (flush-node box))))

(defun as-latin-1 (text)
  "TEXT as READ-TEXT gives it back once it is in a log."
  (map 'string #'code-char (sb-ext:string-to-octets text :external-format :utf-8)))

(defun break-case (case)
  "The info line, the display of the lines, the \\tracingparagraphs text and the missing
characters of CASE as this implementation makes them."
  (let* ((plist (case-params case))
         (builder (make-builder plist))
         (parameters (build-parameters plist))
         (fill (build-spec (list 0 *fill-stretch* 2 0 0)))
         (result nil)
         (fonts (pack:packer-fonts (builder-packer builder)))
         (trace (with-output-to-string (stream)
                  (setf (lost fonts) '()
                        (parameters-last-line-fill parameters) fill
                        (parameters-printer parameters)
                        (make-instance 'test-printer :stream stream))
                  (setf result (handler-bind ((warning #'muffle-warning))
                                 (line-break (build-list (case-items case)) parameters
                                             builder))))))
    (list (format nil "~d ~d ~d ~d" (result-demerits result) (result-looseness result)
                  (builder-prev-depth builder) (result-prev-graf result))
          (as-latin-1 (show-lines (builder-list builder)))
          (as-latin-1 trace)
          (reverse (lost fonts)))))

(defun case-chunk (case)
  (with-output-to-string (s)
    (write-string "return " s)
    (lua-list (case-items case) s)
    (write-string "," s)
    (lua-parameters (case-params case) s)
    (format s ",~d,~d" (parameter (case-params case) :adjust-spacing)
            (parameter (case-params case) :tracing-lost-chars))))

(defparameter *driver* "
local chunks = {}
for line in io.lines('chunks') do chunks[#chunks + 1] = line end
local out = io.open('out.txt', 'w')
function run(i)
  texio.write_nl('log', '<<CASE ' .. i .. '>>')
  local head, params, adjust, lost = assert(load(chunks[i]))()
  tex.adjustspacing = adjust
  tex.tracinglostchars = lost
  local list, info = tex.linebreak(head, params)
  tex.tracinglostchars = 0
  out:write(string.format('%d %d %d %d %d\\n', i, info.demerits, info.looseness,
                          info.prevdepth, info.prevgraf))
  out:flush()
  local b = node.new('vlist')
  b.direction = 0
  b.list = list
  tex.box[100] = b
end
")

(defun oracle-preamble ()
  (format nil "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6
\\directlua{tex.enableprimitives('',tex.extraprimitives())}
~a\\showboxbreadth=100000 \\showboxdepth=10000 \\tracingonline=0
\\baselineskip=~dsp \\lineskip=~dsp \\lineskiplimit=0pt
\\directlua{dofile('builders.lua') dofile('driver.lua')}
" (font-setup) *baseline-skip* *line-skip*))

(defun split-lines (text)
  (uiop:split-string text :separator '(#\Newline)))

(defun lost-chars-in (text)
  "The font name and the code of every missing character reported in TEXT."
  (loop with message = "Missing character: There is no "
        for start = (search message text) then (search message text :start2 (1+ start))
        while start
        collect (let* ((code (+ 4 (search " (U+" text :start2 start)))
                       (close (position #\) text :start code))
                       (font (+ close (length ") in font "))))
                  (list (subseq text font (position #\! text :start font))
                        (parse-integer text :start code :end close :radix 16)))))

(defun reference-outcomes (cases)
  "For each case the info line, the display, the trace and the missing characters from the
reference, NIL where it failed."
  (multiple-value-bind (log out)
      (run-luatex (format nil "~a~{\\setbox3\\vbox{\\hsize=100pt \\parfillskip=0pt plus ~dfil ~
                                 \\noindent\\hbox{}\\par}\\directlua{run(~d)}\\showbox100~%~}"
                          (oracle-preamble)
                          (loop for i from 1 to (length cases)
                                collect (floor *fill-stretch* 65536) collect i))
                  "builders.lua" *lua-builders*
                  "driver.lua" *driver*
                  "chunks" (format nil "~{~a~%~}" (mapcar #'case-chunk cases)))
    (let ((infos (make-hash-table)))
      (dolist (line (split-lines (or out "")))
        (let ((space (position #\Space line)))
          (when space
            (setf (gethash (parse-integer line :end space) infos) (subseq line (1+ space))))))
      (loop for i from 1 to (length cases)
            for start = (search (format nil "<<CASE ~d>>" i) log)
            for box = (and start (search "box100=" log :start2 start))
            for end = (and box (search (format nil "~%~%! OK.") log :start2 box))
            for next = (and start (search "<<CASE" log :start2 (1+ start)))
            collect (and end (or (null next) (< end next)) (gethash i infos)
                         (list (gethash i infos)
                               (format nil "~a~%" (subseq log (+ box 7) end))
                               (subseq log (min box (+ start 1 (length (format nil "<<CASE ~d>>" i))))
                                       box)
                               (lost-chars-in (subseq log start box))))))))

(defvar *difference* nil)
(defvar *lost-in-reference* 0 "How many missing characters the reference reported.")

(defun first-difference (theirs ours)
  (loop for a in (split-lines theirs)
        for b in (append (split-lines ours) (make-list 100000))
        for line from 1
        unless (equal a b) return (list :line line :luatex a :lisptex b)))

(defun outcome-difference (case theirs)
  (let ((ours (handler-case (sb-ext:with-timeout 10 (break-case case))
                (sb-ext:timeout () (list "timeout" "" "" '()))
                (error (condition)
                  (let ((*print-level* 3) (*print-length* 8))
                    (list (format nil "error: ~a" condition) "" "" '()))))))
    (cond ((null theirs) (list :reference-failed case))
          ((not (equal (first theirs) (first ours)))
           (list :info :luatex (first theirs) :lisptex (first ours)))
          ((not (equal (second theirs) (second ours)))
           (or (first-difference (second theirs) (second ours))
               (list :length :luatex (length (second theirs))
                             :lisptex (length (second ours)))))
          ((not (equal (fourth theirs) (fourth ours)))
           (list :missing-characters :luatex (fourth theirs) :lisptex (fourth ours)))
          ((and (plusp (parameter (case-params case) :tracing))
                (not (eql (mismatch (third ours) (third theirs)) (length (third ours)))))
           (or (first-difference (third theirs) (third ours))
               (list :trace :luatex (third theirs) :lisptex (third ours)))))))

(defun cases-agree-p (cases)
  (loop for case in cases
        for theirs in (reference-outcomes cases)
        for difference = (outcome-difference case theirs)
        when difference
          do (setf *difference* (list difference case))
             (return nil)
        finally (return t)))

(defun differs-from-reference-p (case)
  (outcome-difference case (first (reference-outcomes (list case)))))

(defun check-against-reference (make &key (size 150) (batches 1))
  "Compare SIZE paragraphs from MAKE per batch with the reference; a difference is shrunk and
reported with its paragraph."
  (if (not (oracle-available-p))
      (p:skip "luatex, kpsewhich or cmr10.tfm is missing" (p:true nil))
      (let ((report nil) (compared 0))
        (loop repeat batches
              until report
              do (let ((cases (loop repeat size collect (funcall make))))
                   (loop for case in cases
                         for theirs in (reference-outcomes cases)
                         do (incf compared)
                            (incf *lost-in-reference* (length (fourth theirs)))
                            (when (outcome-difference case theirs)
                              (let ((small (shrink-case case #'differs-from-reference-p)))
                                (setf report (list (differs-from-reference-p small) small)))
                              (return)))))
        (p:is equal nil report)
        (p:true (or report (= compared (* size batches)))))))

(p:define-test agrees-with-luatex
  (check-against-reference #'random-case :size 200 :batches (trials 2)))

(p:define-test protrusion-agrees-with-luatex
  (check-against-reference
   (lambda () (random-case :protrude-chars (pick 1 2 2) :adjust-spacing 0))
   :batches (trials 1)))

(p:define-test expansion-agrees-with-luatex
  (check-against-reference
   (lambda () (random-case :adjust-spacing (pick 1 2 2 3) :tolerance (pick 200 1000 10000)))
   :batches (trials 1)))

(p:define-test last-line-fit-agrees-with-luatex
  (check-against-reference
   (lambda () (random-case :last-line-fit (pick 1 500 1000 1000 2000)
                           :left-skip '(0 0 0 0 0)
                           :right-skip (pick '(0 0 0 0 0) '(65536 100000 0 20000 0))))
   :batches (trials 1)))

(p:define-test line-shapes-agree-with-luatex
  (check-against-reference
   (lambda ()
     (let ((hsize (pt (between 60 200))))
       (if (chance 0.5)
           (random-case :hsize hsize
                        :par-shape (loop repeat (between 1 5)
                                         collect (cons (pt (between 0 40))
                                                       (- hsize (pt (between 0 50))))))
           (random-case :hsize hsize :par-shape nil
                        :hang-indent (pick (pt 20) (- (pt 20)) (pt 7))
                        :hang-after (between -3 3)))))
   :batches (trials 1)))

(p:define-test looseness-agrees-with-luatex
  (check-against-reference
   (lambda () (random-case :looseness (pick 1 -1 2 -2 3 -3)
                           :pretolerance (pick -1 10000 200)
                           :emergency-stretch (pick 0 0 500000)))
   :batches (trials 1)))

(p:define-test tracing-agrees-with-luatex
  ;; The reference writes the reports of its packer after the trace, so ours must be a prefix.
  (check-against-reference
   (lambda () (random-case :tracing 1 :last-line-fit (pick 0 0 1000)))
   :batches (trials 1)))

(p:define-test discretionary-pairs-agree-with-luatex
  (check-against-reference #'random-pair-case :batches (trials 1)))

(defun random-lossy-case (&rest overrides)
  "A paragraph with characters its fonts lack. Where each of them is an error there are fewer than
100, after which LuaTeX ends its run."
  (loop for case = (apply #'random-case :tracing-lost-chars (pick 0 1 2 3 4 4 5 6 7 8) overrides)
        for lossy = (list :items (without-some-chars (case-items case)) :params (case-params case))
        when (or (<= (parameter (case-params case) :tracing-lost-chars) 4)
                 (< (length (fourth (handler-case (break-case lossy)
                                      ((or linebreak-error pack:pack-error) () nil))))
                    90))
          return lossy))

(p:define-test missing-characters-agree-with-luatex
  (let ((*lost-in-reference* 0))
    (check-against-reference #'random-lossy-case :size 200 :batches (trials 1))
    (p:true (or (not (oracle-available-p)) (> *lost-in-reference* 200)))))

(p:define-test missing-characters-agree-with-luatex-when-fonts-expand
  (check-against-reference
   (lambda ()
     (random-lossy-case :adjust-spacing (pick 2 2 3) :protrude-chars (pick 0 1 2)
                        :pretolerance (pick -1 100) :tolerance (pick 200 1000 10000)))
   :batches (trials 1)))

(p:define-test missing-characters-in-discretionaries-agree-with-luatex
  (check-against-reference
   (lambda ()
     (let ((case (random-pair-case :tracing-lost-chars 4)))
       (list :items (without-some-chars (case-items case)) :params (case-params case))))
   :batches (trials 1)))
