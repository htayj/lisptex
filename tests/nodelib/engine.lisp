(in-package :lisptex.nodelib.tests)

;;; The state that packing, shaping and interline glue read, the same on both sides. Font 0 is
;;; \nullfont; language 1 has the patterns and exceptions that server.lua gives luatex too.

(defparameter *engine-setup* "\\directlua{tex.enableprimitives('',tex.extraprimitives())}
\\font\\one=cmr10 \\font\\two=cmti10 \\hyphenchar\\one=45 \\hyphenchar\\two=45
\\exhyphenchar=45 \\firstvalidlanguage=1 \\hyphenpenalty=50 \\exhyphenpenalty=51
\\hbadness=10000 \\vbadness=10000
\\baselineskip=12pt plus 1pt \\lineskip=1pt minus 1fil \\lineskiplimit=2pt
")

(defparameter *patterns* "a1b b1c 1ffi f1f e1a .a2b 2h. d3e o1n e1r n1t s1t 1c")
(defparameter *exceptions* "ab-cd ba-na{n-}{a}{na}n")

(defun font-octets (name)
  (let ((path (string-trim '(#\Newline #\Space)
                           (uiop:run-program (list "kpsewhich" (format nil "~a.tfm" name))
                                             :output :string))))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defun null-font ()
  (fonts:load-tfm (fonts:write-tfm
                   (fonts:make-tfm-file :bc 1 :ec 0 :char-infos (vector) :widths (vector 0)
                                        :lig-kerns (vector) :kerns (vector)
                                        :params (make-array 7 :initial-element 0)))))

(defvar *fonts* nil)

(defun engine-fonts ()
  (or *fonts*
      (setf *fonts* (vector (null-font) (fonts:load-tfm (font-octets "cmr10") :size -1000)
                            (fonts:load-tfm (font-octets "cmti10") :size -1000)))))

(defun engine-packer ()
  (let ((table (make-instance 'pack:font-table)))
    (loop for font across (engine-fonts) for number from 0 do (pack:add-font table number font))
    (pack:make-packer :fonts table :hbadness 10000 :vbadness 10000
                      :hpack-quality (constantly nil) :vpack-quality (constantly nil))))

(defun engine-languages ()
  (let* ((table (hyph:make-language-table)) (language (hyph:lang-new 1 table)))
    (loop for code from 97 to 122 do (hyph:lang-set-hjcode language code code))
    (hyph:load-patterns language *patterns*)
    (hyph:load-hyphenation language *exceptions*)
    table))

(defun engine-shaper ()
  (let ((fonts (engine-fonts)))
    (shape:make-shaper :find-font (lambda (number) (aref fonts number))
                       :hyphen-penalty 50 :ex-hyphen-penalty 51
                       :languages (engine-languages))))

(defun engine-skips ()
  (let ((baseline-skip (nodes:new-spec)) (line-skip (nodes:new-spec)))
    (setf (nodes:spacing-width baseline-skip) (* 12 65536)
          (nodes:spacing-stretch baseline-skip) 65536
          (nodes:spacing-width line-skip) 65536
          (nodes:spacing-shrink line-skip) 65536
          (nodes:spacing-shrink-order line-skip) 2)
    (values baseline-skip line-skip (* 2 65536))))

(defun wire-engine (library)
  (wire-packer library (engine-packer))
  (wire-shaper library (engine-shaper))
  (wire-interline-glue library #'engine-skips))
