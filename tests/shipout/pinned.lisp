(in-package :lisptex.shipout.tests)

;;; Cases the random runs do not reach, against LuaTeX where that is possible.

(defun rule-box (&key (width 655360) (height 655360) (items '()))
  (let ((box (new-node +hlist+)))
    (setf (box-direction box) 0
          (box-width box) width
          (box-height box) height
          (box-list box) (realize-list (pack:make-packer :fonts (metrics)) items))
    box))

(defun plain-page (items &rest parameters)
  (list (append parameters (list :page-right-offset 4736287 :tracing-output 0 :tracing-online 0))
        (make-list 10 :initial-element 0)
        (list* :box :h 0 0 0 (list items))))

(defun agrees-p (&rest pages)
  (p:is equal nil
        (let ((run (cons 1000 pages)))
          (first-difference (run-pages run) (reference-run run)))))

(p:define-test rules-that-only-take-space
  (loop for subtype from 0 to 10
        do (agrees-p (plain-page `((:rule 65536 65536 0 -1 ,subtype 0 0) (:glyph 1 65 0 0 0))))))

(p:define-test empty-groups-at-buffer-boundaries
  (apply #'agrees-p
         (loop repeat 12
               collect (plain-page
                        (loop for i below 700
                              collect '(:box :h 0 0 0 ((:kern 1 0)))
                              when (zerop (random 5)) collect '(:glyph 1 65 0 0 0))))))

(p:define-test virtual-characters
  (agrees-p (plain-page (loop for char from 32 below 256
                              when (fonts:char-exists-p (font-of 5) char)
                                collect (list :glyph 5 char 0 0 0)
                                and collect (list :glyph 5 char 65536 0 20000)))))

(p:define-test nested-text-directions
  (dolist (page-direction '(0 1))
    (dolist (outer '(0 1 2 3))
      (dolist (inner '(0 1 2 3))
        (agrees-p
         (plain-page `((:glyph 1 65 0 0 0)
                       (:text ,outer ((:glyph 1 66 0 0 30000) (:rule 65536 nil nil -1 0 0 0)
                                      (:text ,inner ((:glyph 1 67 0 0 0) (:glue 65536 0 0 0 0)
                                                     (:box :v 0 0 0 ((:rule 99999 99999 0 -1 0 0 0)))))
                                      (:position) (:lua) (:glyph 1 68 0 0 0)))
                       (:glyph 1 69 0 0 0))
                     :page-direction page-direction))))))

(p:define-test text-directions-measure-glyphs-as-boxes
  "Found by the random runs: negative depths and vertical offsets of glyphs in vertical text."
  (dolist (mode '(0 1 2 3))
    (dolist (glyph '((:glyph 3 66 0 -1 0) (:glyph 5 96 0 0 0) (:glyph 1 103 0 200000 0)
                     (:glyph 1 103 0 -200000 0)))
      (agrees-p (plain-page `((:text 2 (,glyph)) (:glyph 1 115 0 0 0) (:lua))
                            :page-direction 2 :glyph-dimensions-mode mode)
                (plain-page `((:kern 1 0) (:box :h 2 0 0 ((:text 3 (,glyph)) (:glyph 1 115 0 0 0))))
                            :page-direction 0 :glyph-dimensions-mode mode)))))

(p:define-test unmatched-directions
  (flet ((ship (&rest nodes)
           (loop for (a b) on nodes when b do (couple-nodes a b))
           (let ((box (rule-box)))
             (setf (box-list box) (first nodes))
             (mapcar (lambda (mark) (first (last mark 2)))
                     (dvi-marks (simple-host-output (ship-one box 0 0)) (metrics)))))
         (glyph () (first (realize nil '(:glyph 1 65 0 0 0)))))
    (let ((width (values (pack:char-dimensions (metrics) 1 65))))
      (p:is equal (list 0 width) (ship (glyph) (dir-node 1 1) (glyph))
            "an end without a beginning does nothing")
      (p:is equal (list 0 width (* 2 width))
            (reverse (ship (dir-node 1 0) (glyph) (glyph) (glyph)))
            "a beginning without an end reaches to the end of the list"))))

(defun host-with (&rest initargs)
  (install-fonts (apply #'make-instance 'run-host
                        :printer (make-instance 'terminal-and-log :depth 100 :breadth 1000)
                        initargs)))

(defun log-of (host)
  (get-output-stream-string (log-octets (log-file (host-printer host)))))

(p:define-test huge-pages-are-not-output
  (flet ((huge (&key (width 0) (height 0) (h-offset 0) (v-offset 0) (tracing 0))
           (let* ((host (host-with :parameters (list :h-offset h-offset :v-offset v-offset
                                                     :tracing-output tracing)))
                  (shipper (make-shipper host)))
             (ship-out shipper (rule-box :width width :height height))
             (list (simple-host-errors host) (shipper-total-pages shipper) (log-of host)))))
    (let ((limit arith:+max-dimen+))
      (p:is equal '(() 1 "[0]") (huge :width limit :height limit))
      (p:is equal '((:huge-page) 0) (butlast (huge :width limit :h-offset 1)))
      (p:is equal '((:huge-page) 0) (butlast (huge :height limit :v-offset 1)))
      (p:is equal '((:huge-page) 0) (butlast (huge :height (1+ limit) :v-offset -1)))
      (p:is equal (format nil "[0~%The following box has been deleted:~@
                               \\hbox(16383.99998+0.0)x0.0, direction TLT~%~%]")
            (third (huge :height limit :v-offset 1)))
      (p:false (search "deleted" (third (huge :height limit :v-offset 1 :tracing 1)))))))

(p:define-test a-huge-page-agrees-with-luatex
  (with-scratch (directory)
    (let* ((terminal (execute "\\catcode`\\{=1 \\catcode`\\}=2
\\directlua{tex.enableprimitives('',tex.extraprimitives())}\\outputmode=0
\\immediate\\write16{@START}
\\hoffset=16383pt \\shipout\\hbox to 2pt{}\\hoffset=0pt \\shipout\\hbox to 2pt{}
\\immediate\\write16{@END}
\\end
" directory))
           (text (between-markers terminal)))
      (p:true (uiop:string-prefix-p
               (format nil "[0~%! Huge page cannot be shipped out.~%") text))
      (p:true (search (format nil "~%] [0]~%") text)))))

(p:define-test hooks-replace-the-page-number
  (let ((calls '()))
    (flet ((ship (&rest hooks)
             (let ((host (host-with :hooks hooks)))
               (setf calls '())
               (let ((shipper (make-shipper host)))
                 (ship-out shipper (rule-box))
                 (finish-shipping shipper))
               (list (reverse calls) (log-of host))))
           (note (name) (lambda () (push name calls))))
      (let ((written (format nil "~%Output written on oracle.dvi (1 page, 132 bytes).")))
        (p:is equal (list '() (concatenate 'string "[0]" written)) (ship))
        (p:is equal (list '(:start :stop) (subseq written 1))
              (ship :start-page-number (note :start) :stop-page-number (note :stop)))
        (p:is equal (list '() (concatenate 'string "]" written))
              (ship :start-page-number :disabled))
        (p:is equal (list '(:end) "[0]") (ship :stop-run (note :end)))))))

(p:define-test a-job-without-pages
  (let* ((host (host-with)) (shipper (make-shipper host)))
    (finish-shipping shipper)
    (p:is string= (format nil "No pages of output.~%") (log-of host))
    (p:is eq nil (simple-host-output host))))

(p:define-test streams-are-not-written-in-leaders
  (let* ((leader '(:box :h 0 0 0 ((:write "a") (:lua) (:kern 655360 0))))
         (box (first (realize (pack:make-packer :fonts (metrics))
                              `(:box :h 0 0 0 ((:leaders 101 (2000000 0 0 0 0) ,leader)
                                               ,leader))))))
    (setf (box-height box) 655360)
    (let ((kinds (mapcar #'node-subtype (reverse (simple-host-whatsits (ship-one box 0 0))))))
      (p:is equal (list +late-lua+ +late-lua+ +late-lua+ +write-whatsit+ +late-lua+) kinds))))

(p:define-test fatal-errors
  (flet ((kind (function)
           (handler-case (progn (funcall function) nil)
             (shipout-error (e) (shipout-error-kind e)))))
    (let ((column (rule-box :items '((:glyph 1 65 0 0 0)))))
      (retype-node column +vlist+)
      (p:is eq :confusion (kind (lambda () (ship-one column 0 0)))))
    (p:is equal "pdf backend"
          (kind (lambda ()
                  (let* ((host (host-with :parameters (list :output-mode 0)))
                         (shipper (make-shipper host)))
                    (ship-out shipper (rule-box))
                    (setf (lisptex.shipout::simple-host-parameters host) '(:output-mode 1))
                    (ship-out shipper (rule-box))))))))

(p:define-test a-fatal-error-inside-a-page-leaves-a-valid-file
  (let* ((host (host-with)) (shipper (make-shipper host))
         (inner (rule-box :items '((:glyph 1 65 0 0 0)))) (box (rule-box)))
    (retype-node inner +vlist+)
    (setf (box-list box) (first (realize nil '(:glyph 1 66 0 0 0))))
    (couple-nodes (box-list box) inner)
    (p:fail (ship-out shipper box) 'shipout-error)
    (finish-shipping shipper :fatal t)
    (p:is = 1 (length (dvi:document-pages (dvi:parse-dvi (simple-host-output host)))))
    (p:is = 1 (length (dvi-marks (simple-host-output host) (metrics))))))

;;; Virtual fonts with random packets: the metrics of cmr10, characters set in cmr10.

(defun big-endian (n size)
  (loop for shift from (* 8 (1- size)) downto 0 by 8 collect (ldb (byte 8 shift) n)))

(defun random-packet (code)
  "DVI commands. Characters below CODE may be used, so packets do not recur."
  (flet ((distance () (big-endian (between -300000 400000) 4)))
    (loop repeat (between 1 8)
          append (case (random 7)
                   (0 (cons 146 (distance)))
                   (1 (cons 160 (distance)))
                   (2 (cons 132 (append (distance) (distance))))
                   (3 (cons 137 (append (distance) (distance))))
                   (4 (append '(141) (cons 146 (distance)) (list (between 65 122))
                              (cons 160 (distance)) '(142)))
                   (5 (list 133 (between 65 122)))
                   (t (list (min code (between 65 122))))))))

(defun random-virtual-font (tfm)
  (let ((unit (big-endian (ash 1 20) 4)))
    (coerce (append '(247 202 0) (subseq (coerce tfm 'list) 24 28) (big-endian (* 10 (ash 1 20)) 4)
                    '(243 0) (subseq (coerce tfm 'list) 24 28) unit
                    (big-endian (* 10 (ash 1 20)) 4) '(0 5) (map 'list #'char-code "cmr10")
                    (loop for code from 65 to 122
                          for packet = (random-packet code)
                          append (list* (length packet) code 0 0 0 packet))
                    '(248 248 248 248))
            '(simple-array (unsigned-byte 8) (*)))))

(p:define-test random-virtual-characters
  (loop repeat 10
        do (let* ((tfm (read-octets (tex-file "cmr10.tfm")))
                  (vf (random-virtual-font tfm))
                  (font (load-font "cmr10" 655360)))
             (setf (fonts:font-name font) "virt")
             (handler-bind ((warning #'muffle-warning))
               (fonts:parse-vf vf font (lambda (name area size)
                                         (declare (ignore name area size))
                                         (values 1 (font-of 1)))))
             (let ((*extra-files* (list (list "virt.tfm" tfm) (list "virt.vf" vf)))
                   (*loaded-fonts* (append (loaded-fonts) (list font)))
                   (*font-names* (append *font-names* '(("virt" "ff" 655360)))))
               (agrees-p (plain-page
                          (loop for code from 65 to 122
                                collect (list :glyph 7 code 0 0 (pick 0 20000 -30000)))))))))

;;; Another back end on the same traversal.

(defclass recorder (backend)
  ((calls :initform '() :accessor calls)))

(macrolet ((record (&rest names)
             `(progn ,@(loop for (name . arguments) in names
                             collect `(defmethod ,name ((backend recorder) shipper ,@arguments)
                                        (declare (ignorable shipper ,@arguments))
                                        (push ,(intern (symbol-name name) :keyword)
                                              (calls backend)))))))
  (record (open-document) (write-header) (begin-page box) (end-page) (push-list box h v)
          (pop-list box saved) (place-glyph font char expansion) (place-special node)
          (place-whatsit node box h v) (finish-document fatal)))

(defmethod reference-point ((backend recorder) shipper)
  (values 0 (shipper-page-height shipper)))
(defmethod place-rule ((backend recorder) shipper rule width height)
  (push (list (shipper-h shipper) (shipper-v shipper) width height) (calls backend)))

(defclass recording-host (simple-host) ())
(defmethod make-output-backend ((host recording-host) mode)
  (p:is eq :pdf mode)
  (make-instance 'recorder))

(p:define-test other-back-ends-and-forms
  (let* ((host (install-fonts (make-instance 'recording-host
                                             :parameters '(:output-mode 1 :page-height 1000))))
         (shipper (make-shipper host))
         (literal (new-node +whatsit+ +pdf-literal+))
         (box (rule-box :width 100 :height 70 :items '((:rule 30 nil nil -1 0 0 0)))))
    (setf (box-depth box) 20)
    (couple-nodes (box-list box) literal)
    (ship-out shipper box :form)
    (p:is equal '(:open-document :write-header :begin-page :push-list (0 0 30 90) :place-whatsit
                  :pop-list :end-page)
          (reverse (calls (shipper-backend shipper))))
    (p:is equal '(100 90 0) (list (shipper-page-width shipper) (shipper-page-height shipper)
                                  (shipper-total-pages shipper)))
    (setf (calls (shipper-backend shipper)) '())
    (ship-out shipper (rule-box :width 100 :height 70 :items '((:rule 30 nil nil -1 0 0 0))))
    (p:is equal '(0 930 30 70) (find-if #'consp (calls (shipper-backend shipper))))
    (p:is = 1 (shipper-total-pages shipper))))
