(in-package #:lisptex.pdfpage.tests)

(defun plan-of (&rest pages)
  (make-plan :pages (loop for commands in pages
                          collect (make-page-plan :commands commands))))

(defun color (action &optional (text "") (stack 0))
  (make-color-change :stack stack :action action :bytes (bytes text) :x 0 :y 0))

(defun letter (font &optional (x 0) (y 0))
  (make-glyph :font font :code 65 :x x :y y))

(defmacro agrees (plan &rest options)
  `(let ((*last-difference* nil))
     (p:true (plan-agrees-p ,plan fonts ,@options))
     (p:is equal nil *last-difference*)))

(p:define-test empty-colors-leak-terminal-output-into-the-page
  :parent pdfpage
  (with-reference
    (let* ((fonts (make-fonts))
           (font (aref fonts 0)))
      (agrees (plan-of (list (color :push) (letter font) (color :pop) (letter font 1000000))
                       (list (color :push) (letter font) (color :push "1 g") (color :pop))
                       (list (letter font) (color :current) (color :pop) (letter font 2000000))
                       (list (letter font)))
              :silent-p nil))))

(p:define-test fatal-errors-match-luatex
  :parent pdfpage
  (with-reference
    (let* ((fonts (make-fonts))
           (font (aref fonts 0)))
      (agrees (plan-of (list (make-save-state :x 0 :y 0) (make-save-state :x 0 :y 0))))
      (agrees (plan-of (list (letter font)
                             (make-literal :bytes (bytes "0 Tc") :placement :raw :x 0 :y 0)
                             (letter font)))))))

(defparameter *scanned-matrices*
  (list "1 0 0 inf" "1 0 0 infinity" "1 0 0 infix" "1 0 0 -INF x" "1e400 0 0 1" "1e-400 0 0 1"
        "1e-310 0 0 1" "4.9e-324 0 0 2.2250738585072014e-308" "0x 0 0 1" "+.5e+2 0 0 1"
        "- 1 0 0 1" "1e 0 0 1" "1e+ 0 0 1" "1.7976931348623157e308 0 0 1.7976931348623159e308"
        "0x1.fffffffffffff8p0 0 0 0x1p-1080" "0.1 0.2 0.3 123456789012345678901234567890"
        "1..5 2 3" ". 1 1 1" (format nil "1~C2 3 4" #\Tab)
        "0x1p 0 0 1" "0 0 0 0" "-0 0 0 -0" "00012 0 0 1"))

(p:define-test setmatrix-reads-numbers-like-scanf
  :parent pdfpage
  (with-reference
    (let ((fonts (make-fonts)))
      (dolist (text *scanned-matrices*)
        (agrees (plan-of (list (make-matrix-change :bytes (bytes text) :x 100 :y 0))))))))

(defun simple-reference (body receive)
  (call-with-reference-run
   (format nil "~a~a~%\\directlua{events:close()}\\end~%" (prelude) body)
   (lambda (directory)
     (funcall receive (read-octets (merge-pathnames "ref.pdf" directory))))))

(defun page-streams (octets)
  (mapcar (lambda (outcome) (octets-text (outcome-octets outcome))) (document-outcomes octets)))

(defun written (draw &rest options)
  (let ((writer (apply #'make-page-writer options)))
    (begin-page writer)
    (funcall draw writer)
    (octets-text (page-content-octets (end-page writer)))))

(p:define-test user-rules-match-luatex
  :parent pdfpage
  (with-reference
    (p:is equal
          (list (written (lambda (w)
                           (place-user-rule w 100000 65736000
                                            (lambda ()
                                              (set-literal-mode w :page 100000 65736000)
                                              (write-bytes w (bytes "0 0 5 5 re f")))))))
          (simple-reference
           "\\directlua{callback.register('process_rule',function(n,w,h) pdf.print('page','0 0 5 5 re f') end)}
\\setbox0\\hbox{\\P100000 200000 {\\setbox1\\hbox{\\R300000 400000 }\\directlua{
for k,v in pairs(node.subtypes('rule')) do if v=='user' then tex.box[1].head.subtype=k end end}\\box1}}\\Z
\\shipout\\box0"
           #'page-streams))))

(p:define-test forms-are-placed-like-luatex
  :parent pdfpage
  (with-reference
    (p:is equal
          (list (written (lambda (w)
                           (place-xobject w "Fm1" '(2000000 0 0 1500000) 6 12345 65637000)
                           (place-xobject w "Fm1" '(1000000 0 0 1000000) 6 12345 65637000))))
          (simple-reference
           "\\setbox2\\hbox{\\vrule width10pt height8pt depth0pt}\\saveboxresource2
\\setbox0\\hbox{\\P12345 101000 {\\useboxresource width20pt height12pt depth0pt \\lastsavedboxresourceindex}\\P12345 101000 {\\useboxresource\\lastsavedboxresourceindex}}\\Z
\\shipout\\box0"
           #'page-streams))))

(p:define-test resource-names-carry-the-unique-suffix
  :parent pdfpage
  (with-reference
    (let ((font (aref (make-fonts) 0)))
      (simple-reference
       (format nil "\\pdfvariable uniqueresname=1 \\setbox0\\hbox{\\P0 0 {\\G~d 65 0 }}\\Z\\shipout\\box0"
               (page-font-number font))
       (lambda (octets)
         (let* ((outcome (first (document-outcomes octets)))
                (name (first (outcome-fonts outcome)))
                (prefix (format nil "F~d" (page-font-number font)))
                (writer (make-page-writer :resource-suffix (bytes (subseq name (length prefix)))))
                (content (write-page writer (list (letter font 0 +page-height+)))))
           (p:is = (+ 6 (length prefix)) (length name))
           (p:is equalp (outcome-octets outcome) (page-content-octets content))
           (p:is equal (list name)
                 (o:pdf-dict-keys (page-content-font-resources content (constantly 1))))))))))

(defun matches (prefix octets)
  "The texts following PREFIX up to a closing bracket, in file order."
  (let ((text (octets-text octets)))
    (loop for start = (search prefix text) then (search prefix text :start2 end)
          while start
          for end = (position #\] text :start start)
          collect (string-trim " " (subseq text (+ start (length prefix)) end)))))

(p:define-test page-sizes-and-annotations-match-luatex
  :parent pdfpage
  (with-reference
    (let ((sizes (loop repeat 40 collect (1+ (random 60000000 (make-random-state t))))))
      (p:is equal
            (loop for size in sizes
                  collect (format nil "0 0 ~a ~a" (format-bp size 3) (format-bp (* 2 size) 3)))
            (matches "/MediaBox [" (simple-reference
                                    (format nil "~{\\pagewidth=~dsp \\pageheight=2\\pagewidth \\shipout\\hbox{}~%~}" sizes)
                                    #'identity))))
    (dolist (matrix '("0.6 0.8 -0.8 0.6" "2 0 0.5 -1.25" "1 0 0 1"))
      (let* ((x 1234567) (y (+ +page-height+ 7654321))
             (writer (make-page-writer)))
        (begin-page writer)
        (put-save writer 0 +page-height+)
        (put-matrix writer (bytes matrix) 0 +page-height+)
        (p:is equal
              (list (format nil "~{~a~^ ~}"
                            (mapcar (lambda (sp) (format-bp sp 3))
                                    (multiple-value-list
                                     (transform-rectangle writer x (- y 200000)
                                                          (+ x 900000) (+ y 300000))))))
              (matches "/Rect ["
                       (simple-reference
                        (format nil "\\setbox0\\hbox{\\P0 0 {\\pdfextension save \\pdfextension setmatrix{~a}}~
\\P~d ~d {\\pdfextension annot width 900000sp height 300000sp depth 200000sp {/Subtype/Text}}~
\\P0 0 {\\pdfextension restore}}\\Z\\shipout\\box0" matrix x (- y +page-height+))
                        #'identity)))))))

(p:define-test numbers-print-like-the-object-writer
  :parent pdfpage
  (p:true (c:check-it (c:generator (c:tuple (integer 0 9) (integer) (integer 0 9)))
                      (lambda (value)
                        (destructuring-bind (digits n scale) value
                          (let ((mantissa (* n (expt 10 scale)))
                                (writer (make-page-writer)))
                            (begin-page writer)
                            (lisptex.pdfpage::put-number writer mantissa digits)
                            (string= (octets-text (page-content-octets (end-page writer)))
                                     (o:format-pdf-real-scaled mantissa digits)))))
                      :random-state t)))

(p:define-test positions-follow-the-list-direction
  :parent pdfpage
  (flet ((offset (direction) (multiple-value-list (offset-position direction 100 200 3 5))))
    (p:is equal '(103 195) (offset :tlt))
    (p:is equal '(97 195) (offset :trt))
    (p:is equal '(105 197) (offset :ltl))
    (p:is equal '(95 197) (offset :rtt))))

(p:define-test malformed-setmatrix-swallows-its-printed-warning
  :parent pdfpage
  (let ((writer nil))
    (setf writer (make-page-writer
                  :on-warning (lambda (tag message)
                                (print-terminal writer (format nil "warning  (~a): ~a" tag message)))))
    (begin-page writer)
    (put-matrix writer (bytes "1 0 0") 0 0)
    (p:false (capturing-output-p writer))
    (p:is equal (format nil "1 0 0warning  (pdf backend): unrecognized format of setmatrix: 1 0 0 0 0 cm~%")
          (octets-text (page-content-octets (end-page writer))))))

(p:define-test color-stack-limits
  :parent pdfpage
  (let* ((warnings '())
         (writer (make-page-writer :on-warning (lambda (tag message)
                                                 (declare (ignore tag))
                                                 (push message warnings)))))
    (begin-page writer)
    (put-color writer 1 :set (bytes "1 g") 0 0)
    (put-color writer 0 :pop (bytes "") 0 0)
    (p:is equal "" (octets-text (page-content-octets (end-page writer))))
    (p:is equal '("pop empty color page stack 0" "color stack 1 is not initialized") warnings)
    (p:is = 32767 (loop for number = (define-color-stack writer (bytes "")) while number count t))
    (p:is = 32768 (color-stack-count writer))))

(p:define-test misuse-signals-pdfpage-error
  :parent pdfpage
  (let ((writer (make-page-writer)))
    (p:fail (end-page writer) 'pdfpage-error)
    (begin-page writer)
    (p:fail (begin-page writer) 'pdfpage-error)
    (p:fail (put-literal writer (bytes "x") :font 0 0) 'pdfpage-error)
    (p:fail (place-glyph writer (make-page-font :number 1 :extend 0) 65 0 0) 'pdfpage-error)))

(defun spaced-letters (font first step count)
  (loop with x = 0
        repeat count
        for distance from first by step
        collect (letter font x)
        do (incf x distance)))

(p:define-test array-breaks-at-luatex-limits
  :parent pdfpage
  (with-reference
    (let ((fonts (make-fonts)))
      (agrees (plan-of (spaced-letters (aref fonts 9) 9000000 500 30)))
      (agrees (plan-of (spaced-letters (aref fonts 13) 4230000 500 40))))))

(p:define-test font-sizes-round-through-single-floats
  :parent pdfpage
  (with-reference
    (let ((fonts (make-fonts)))
      (agrees (plan-of (list (letter (aref fonts 14)) (letter (aref fonts 15))))))))
