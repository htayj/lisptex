(in-package #:lisptex.pdfpage.tests)

(defun find-program (name)
  (loop for directory in (or (let ((texbin (uiop:getenv "LISPTEX_TEXBIN")))
                               (and texbin (list texbin)))
                             (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":"))
        for path = (format nil "~a/~a" directory name)
        when (probe-file path) return path))

(defun read-octets (path)
  (with-open-file (in path :element-type 'octet)
    (let ((octets (make-array (file-length in) :element-type 'octet)))
      (read-sequence octets in)
      octets)))

(defun call-with-temporary-directory (receive)
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t)))))
    (unwind-protect (funcall receive directory)
      (uiop:delete-directory-tree directory :validate t))))

(defun run-luatex (directory source &rest options)
  (with-open-file (out (merge-pathnames "ref.tex" directory)
                       :direction :output :external-format :latin-1)
    (write-string source out))
  (uiop:run-program `(,(find-program "luatex") ,@options "-interaction=batchmode" "ref.tex")
                    :directory directory :ignore-error-status t))

(defvar *format* nil "The dumped format the reference documents run on.")

;; Under -ini LuaTeX stores Lua-made literals as token lists, so documents need a format.
(defun call-with-format (receive)
  (call-with-temporary-directory
   (lambda (directory)
     (run-luatex directory
                 "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6
\\directlua{tex.enableprimitives('',tex.extraprimitives())}
\\dump
"
                 "-ini")
     (let ((*format* (merge-pathnames "ref.fmt" directory)))
       (funcall receive)))))

(defun call-with-reference-run (source receive)
  "Run LuaTeX on SOURCE and call RECEIVE with the run directory."
  (call-with-temporary-directory
   (lambda (directory)
     (run-luatex directory source (format nil "-fmt=~a" (uiop:native-namestring *format*)))
     (funcall receive directory))))

(defparameter *font-specs*
  '((:name "cmr10")
    (:name "cmr10" :size 1310720)
    (:name "cmr10" :slant 167 :extend 900)
    (:name "cmbx10" :size 478413 :squeeze 800 :line-width 300 :render-mode 2)
    (:name "cmti10" :writing-mode :vertical)
    (:name "wideot" :tfm "cmr10" :wide-p t :format :opentype :units-per-em 2048)
    (:name "widetone" :tfm "cmr10" :wide-p t :format :type1 :units-per-em 2048 :size 786432)
    (:name "widekilo" :tfm "cmbx10" :wide-p t :format :opentype :units-per-em 1000)
    (:name "wideplain" :tfm "cmr10" :wide-p t :format :opentype :writing-mode :vertical)
    (:name "cmbx10" :size 9000 :line-width 5000)
    (:name "cmti10" :size 98304000)
    (:name "cmsl10" :slant 250 :extend 1200 :mapped-p t)
    (:name "cmr10" :extend -1100 :squeeze -700)
    (:name "cmr10" :size 1)
    (:name "cmr10" :size 51285249)
    (:name "wideot" :tfm "cmr10" :wide-p t :format :opentype :units-per-em 2048
     :size 65121821)))

(defun lua-font-definition (spec)
  (destructuring-bind (&key name (tfm name) (size 655360) (slant 0) (extend 1000) (squeeze 1000)
                         (line-width 0) (render-mode 0) (writing-mode :horizontal) wide-p
                         (format :type1) (units-per-em 0) mapped-p)
      spec
    (concatenate
     'string
     (format nil "do local f=font.read_tfm('~a',~d) f.name='~a' f.characters[200]={} ~
                      for k,v in pairs(f.characters[66]) do f.characters[200][k]=v end "
             tfm size name)
     "for c,t in pairs(f.characters) do t.kerns=nil t.ligatures=nil t.index=c*7+3 end "
     (if mapped-p "" (format nil "f.slant=~d f.extend=~d " slant extend))
     (format nil "f.squeeze=~d f.width=~d f.mode=~d f.writingmode='~(~a~)' "
             squeeze line-width render-mode writing-mode)
     (if wide-p
         (format nil "f.encodingbytes=2 f.format='~(~a~)' f.units_per_em=~d f.embedding='no' ~
                      f.psname='~a' f.fullname='~a' f.filename='~a' ~
                      f.cidinfo={registry='Adobe',ordering='Identity',supplement=0,version=1} "
                 format units-per-em name name name)
         "")
     (format nil "table.insert(fonts,font.define(f)) end~%"))))

(defun lua-font-source ()
  (format nil "fonts={}~%~{~a~}" (mapcar #'lua-font-definition *font-specs*)))

(defparameter *prelude*
  "\\directlua{
events=io.open('events','w')
callback.register('show_warning_message',function()
  events:write('W ',status.lastwarningtag,': ',status.lastwarningstring,'\\string\\n') end)
~a}
\\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0
\\pdfvariable horigin=0sp \\pdfvariable vorigin=0sp \\pagewidth=1000pt \\pageheight=1000pt
\\pdfextension mapline{=cmr10 CMR10}\\pdfextension mapline{=cmbx10 CMBX10}
\\pdfextension mapline{=cmti10 CMTI10}
\\pdfextension mapline{=cmsl10 CMSL10 \" .25 SlantFont 1.2 ExtendFont \"}
\\directlua{~a
function outline(line)
  local rule=tex.box[1].head
  for k,v in pairs(node.subtypes('rule')) do if v=='outline' then rule.subtype=k end end
  rule.transform=line
end
function lualiteral(mode,data)
  local n=node.new('whatsit','pdf_literal') n.mode=mode n.data=data node.write(n)
end
function matrix()
  events:write('M')
  for _,v in ipairs{pdf.getmatrix()} do
    events:write(' ',(string.pack('>d',v):gsub('.',function(c) return string.format('\\csname @percent\\endcsname02x',c:byte()) end)))
  end
  events:write('\\string\\n')
end
}
\\def\\P#1 #2 #3{\\hbox to 0pt{\\kern#1sp\\raise#2sp\\hbox{#3}\\hss}}
\\def\\G#1 #2 #3 {\\setbox1\\hbox{\\setfontid#1 \\char#2 }\\directlua{tex.box[1].head.expansion_factor=#3}\\box1 }
\\def\\R#1 #2 {\\vrule width#1sp height#2sp depth0sp}
\\def\\O#1 #2 #3 {\\setbox1\\hbox{\\R#1 #2 }\\ifnum\\directlua{tex.sprint(tex.box[1].head and 1 or 0)}=1 \\directlua{outline(#3)}\\fi\\box1 }
\\catcode`\\%=12 \\def\\C{%}\\catcode`\\%=14
\\catcode`\\|=0 |catcode`|\\=12 |def|B{\\}|catcode`|\\=0 \\catcode`\\|=12
\\def\\M{\\latelua{matrix()}}
\\def\\Z{\\wd0=0pt\\ht0=0pt\\dp0=0pt}
")

(defun prelude (&key (silent-p t))
  (let ((text (format nil *prelude*
                      (if silent-p
                          "callback.register('start_page_number',function() end)
callback.register('stop_page_number',function() end)
"
                          "")
                      (lua-font-source)))
        (marker "\\csname @percent\\endcsname"))
    (let ((position (search marker text)))
      (concatenate 'string
                   (subseq text 0 position) "\\csstring\\%" (subseq text (+ position (length marker)))))))

(defstruct metrics number size widths)

(defvar *metrics* nil)

(defun reference-metrics ()
  "Font numbers, sizes and widths of *FONT-SPECS* as LuaTeX loads them."
  (or *metrics*
      (setf *metrics*
            (call-with-reference-run
             (concatenate 'string (prelude) "\\directlua{
local out=io.open('metrics','w')
for _,id in ipairs(fonts) do
  local f=font.getfont(id) or font.fonts[id]
  out:write('(',id,' ',f.size)
  for c,t in pairs(f.characters) do out:write(' (',c,' . ',t.width,')') end
  out:write(')')
end
out:close()}
\\end
")
             (lambda (directory)
               (with-open-file (in (merge-pathnames "metrics" directory))
                 (let ((*read-eval* nil))
                   (loop for entry = (read in nil)
                         while entry
                         collect (destructuring-bind (number size &rest widths) entry
                                   (let ((table (make-hash-table)))
                                     (loop for (code . width) in widths
                                           do (setf (gethash code table) width))
                                     (make-metrics :number number :size size
                                                   :widths table)))))))))))

(defun make-fonts ()
  (coerce
   (loop for spec in *font-specs*
         for metrics in (reference-metrics)
         collect (let ((widths (metrics-widths metrics)))
                   (destructuring-bind (&key name tfm size (format :type1) &allow-other-keys) spec
                     (declare (ignore name tfm size))
                     (let ((options (loop for (key value) on spec by #'cddr
                                          unless (member key '(:name :tfm :size :format :mapped-p))
                                            append (list key value))))
                       (apply #'make-page-font
                              :number (metrics-number metrics) :size (metrics-size metrics)
                              :format format
                              :char-width (lambda (code) (gethash code widths 0))
                              :char-index (lambda (code) (+ 3 (* 7 code)))
                              options)))))
   'vector))

(defun share-resources (plan fonts)
  "Point fonts of one name at the first of them the document uses, as pdf_init_font does."
  (let ((first-uses (make-hash-table :test 'equal)))
    (dolist (page (plan-pages plan))
      (dolist (command (page-plan-commands page))
        (when (glyph-p command)
          (let* ((font (glyph-font command))
                 (name (getf (nth (position font fonts) *font-specs*) :name))
                 (first (or (gethash name first-uses)
                            (setf (gethash name first-uses) font))))
            (unless (eq first font)
              (setf (page-font-base font) first))))))))

(defun mode-keyword (mode)
  (if (eq mode :origin) "" (format nil "~(~a~)" mode)))

(defun tex-text (octets)
  "OCTETS as TeX source. It must not use \\string: LuaTeX adds captured output to the result."
  (with-output-to-string (out)
    (loop for octet across octets
          for char = (code-char octet)
          do (case char
               (#\% (write-string "\\C " out))
               (#\\ (write-string "\\B " out))
               (t (write-char char out))))))

(defun command-source (command base)
  (flet ((at (x y content)
           (format nil "\\P~d ~d {~a}%~%" x (- y base) content)))
    (etypecase command
      (glyph (at (glyph-x command) (glyph-y command)
                 (format nil "\\G~d ~d ~d " (page-font-number (glyph-font command))
                         (glyph-code command) (* 1000 (glyph-expansion command)))))
      (rule (at (rule-x command) (rule-y command)
                (if (eq (rule-kind command) :outline)
                    (format nil "\\O~d ~d ~d " (rule-width command) (rule-height command)
                            (rule-line-width command))
                    (format nil "\\R~d ~d " (rule-width command) (rule-height command)))))
      (literal (at (literal-x command) (literal-y command)
                   (let ((text (tex-text (literal-bytes command)))
                         (mode (literal-placement command)))
                     (cond ((literal-lua-p command)
                            (format nil "\\directlua{lualiteral(~d,[==[~a]==])}"
                                    (position mode '(:origin :page :direct :raw :text :font)) text))
                           ((eq mode :special) (format nil "\\special{~a}" text))
                           (t (format nil "\\pdfextension literal ~a{~a}" (mode-keyword mode) text))))))
      (save-state (at (save-state-x command) (save-state-y command) "\\pdfextension save"))
      (restore-state (at (restore-state-x command) (restore-state-y command)
                         "\\pdfextension restore"))
      (matrix-change (at (matrix-change-x command) (matrix-change-y command)
                         (format nil "\\pdfextension setmatrix{~a}"
                                 (tex-text (matrix-change-bytes command)))))
      (color-change (at (color-change-x command) (color-change-y command)
                        (format nil "\\pdfextension colorstack ~d ~(~a~)~:[~*~;{~a}~]"
                                (color-change-stack command) (color-change-action command)
                                (member (color-change-action command) '(:set :push))
                                (tex-text (color-change-bytes command))))))))

(defconstant +page-height+ (* 1000 65536))

(defun page-origin (page)
  (if (eq (page-plan-kind page) :page) +page-height+ 0))

(defun plan-source (plan &key (silent-p t))
  (with-output-to-string (out)
    (write-string (prelude :silent-p silent-p) out)
    (format out "\\pdfvariable decimaldigits=~d \\pdfvariable pkresolution=~d~%"
            (plan-digits plan) (* 100 (plan-digits plan)))
    (loop for (mode initial page-start-p) in *color-stacks*
          do (format out "\\count255=\\pdffeedback colorstackinit ~:[~;page ~]~(~a~){~a} ~%"
                     page-start-p mode initial))
    (dolist (page (plan-pages plan))
      (format out "\\setbox0\\hbox{~{~a~}\\M}\\Z~%"
              (loop for command in (page-plan-commands page)
                    collect (command-source command (page-origin page))))
      (format out (if (eq (page-plan-kind page) :page)
                      "\\shipout\\box0~%"
                      "\\immediate\\saveboxresource0~%")))
    (format out "\\directlua{events:close()}\\shipout\\hbox{}\\end~%")))

(defstruct outcome octets fonts)

(defun stream-outcome (document stream resources)
  (let ((fonts (and resources (o:pdf-dict-get resources "Font"))))
    (make-outcome :octets (coerce (o:decode-pdf-stream stream) 'octets)
                  :fonts (and fonts (o:pdf-dict-keys (o:parsed-pdf-resolve document fonts))))))

(defun type-name-p (dict key name)
  (let ((value (o:pdf-dict-get dict key)))
    (and (o:pdf-name-p value) (string= name (o:pdf-name-value value)))))

(defun document-outcomes (octets)
  "The page outcomes and the form outcomes of a PDF, each in document order."
  (let* ((document (o:parse-pdf octets))
         (forms '())
         (pages '()))
    (labels ((resolve (object) (o:parsed-pdf-resolve document object))
             (walk (node)
               (if (type-name-p node "Type" "Pages")
                   (map nil (lambda (kid) (walk (resolve kid)))
                        (o:pdf-array-elements (resolve (o:pdf-dict-get node "Kids"))))
                   (push (stream-outcome document (resolve (o:pdf-dict-get node "Contents"))
                                         (resolve (o:pdf-dict-get node "Resources")))
                         pages))))
      (walk (resolve (o:pdf-dict-get
                      (resolve (o:pdf-dict-get (o:parsed-pdf-trailer document) "Root"))
                      "Pages")))
      (dolist (number (o:parsed-pdf-object-numbers document))
        (let ((object (o:parsed-pdf-get-object document number)))
          (when (and (o:pdf-stream-p object)
                     (type-name-p (o:pdf-stream-dict object) "Subtype" "Form"))
            (push (stream-outcome document object
                                  (resolve (o:pdf-dict-get (o:pdf-stream-dict object) "Resources")))
                  forms)))))
    (values (nreverse pages) (nreverse forms))))

(defun read-events (directory)
  (with-open-file (in (merge-pathnames "events" directory) :external-format :latin-1)
    (loop for line = (read-line in nil)
          while line
          unless (uiop:string-prefix-p "W map file" line)
            collect line)))

(defun matrix-event (writer)
  (format nil "M~{ ~a~}"
          (loop for value in (multiple-value-list (current-matrix writer))
                collect (format nil "~(~16,'0x~)"
                                (ldb (byte 64 0) (sb-kernel:double-float-bits value))))))

(defun print-terminal (writer text)
  (when (capturing-output-p writer)
    (capture-output writer (bytes text))))

(defun plan-outcomes (plan &key (silent-p t))
  "What this module makes of PLAN: page outcomes, form outcomes and events."
  (let* ((events '())
         (writer nil)
         (pages '())
         (forms '()))
    (setf writer (make-page-writer
                  :decimal-digits (plan-digits plan)
                  :on-warning (lambda (tag message)
                                (cond (tag (push (format nil "W ~a: ~a" tag message) events))
                                      (t (print-terminal writer message))))))
    (loop for (mode initial page-start-p) in *color-stacks*
          do (define-color-stack writer (bytes initial) :mode mode :page-start-p page-start-p))
    (flet ((run (kind origin commands)
             (when (and (eq kind :page) (not silent-p))
               (print-terminal writer " [0"))
             (begin-page writer :kind kind :y origin)
             (dolist (command commands)
               (write-command writer command))
             (when commands
               (push (matrix-event writer) events))
             (let* ((content (end-page writer))
                    (outcome (make-outcome
                              :octets (page-content-octets content)
                              :fonts (o:pdf-dict-keys
                                      (page-content-font-resources content (constantly 1))))))
               (if (eq kind :page) (push outcome pages) (push outcome forms)))
             (when (and (eq kind :page) (not silent-p))
               (print-terminal writer "]"))))
      (dolist (page (plan-pages plan))
        (run (page-plan-kind page) (page-origin page)
             (or (page-plan-commands page)
                 (list (make-rule :x 0 :y 0 :width 0 :height 0)))))
      (run :page +page-height+ '()))
    (values (nreverse pages) (nreverse forms) (nreverse events))))

(defun first-difference (expected actual)
  (loop for (e . e-rest) on expected
        for a = (pop actual)
        for i from 0
        unless (equalp e a)
          return (list i :expected (if (outcome-p e) (list (octets-text (outcome-octets e)) (outcome-fonts e)) e)
                         :actual (if (outcome-p a) (list (octets-text (outcome-octets a)) (outcome-fonts a)) a))
        when (and (null e-rest) actual)
          return (list :extra actual)))

(defun octets-text (octets)
  (map 'string #'code-char octets))

(defvar *last-difference* nil)

(defun fatal-error-text (directory)
  (let* ((log (uiop:read-file-string (merge-pathnames "ref.log" directory)
                                     :external-format :latin-1))
         (marker "! error:  (pdf backend): ")
         (start (search marker log)))
    (if start
        (let ((start (+ start (length marker))))
          (subseq log start (position #\Newline log :start start)))
        log)))

(defun reference-difference (directory pages forms events failure)
  (let ((pdf (merge-pathnames "ref.pdf" directory)))
    (cond ((not (probe-file pdf))
           (let ((expected (fatal-error-text directory)))
             (unless (equal expected failure)
               (list :fatal-error :expected expected :actual failure))))
          (failure (list :fatal-error :expected nil :actual failure))
          (t (multiple-value-bind (expected-pages expected-forms)
                 (document-outcomes (read-octets pdf))
               (or (first-difference expected-pages pages)
                   (first-difference expected-forms forms)
                   (first-difference (read-events directory) events)))))))

(defun plan-agrees-p (plan fonts &rest options)
  (share-resources plan fonts)
  (multiple-value-bind (pages forms events failure)
      (handler-case (apply #'plan-outcomes plan options)
        (pdfpage-error (condition) (values '() '() '() (princ-to-string condition))))
    (let ((difference
            (call-with-reference-run
             (apply #'plan-source plan options)
             (lambda (directory)
               (reference-difference directory pages forms events failure)))))
      (when difference (setf *last-difference* difference))
      (null difference))))
