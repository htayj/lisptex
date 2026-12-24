(in-package :lisptex.shipout.tests)

;;; Runs of several pages through both engines. A run is
;;;   (magnification page ...), a page (parameters counts box).

(defclass terminal (log-printer) ()
  (:documentation "tprint fills terminal lines up to the limit, log lines one column further."))

(defmethod put-text ((printer terminal) string)
  (loop for char across string
        do (lisptex.nodes.tests::log-char printer (char-code char))))

(defclass terminal-and-log (printer)
  ((terminal :initform (make-instance 'terminal) :reader terminal)
   (log-file :initform (make-instance 'log-printer) :reader log-file)
   (online :initform nil :accessor online)
   (only-log :initform nil :accessor only-log))
  (:documentation "LuaTeX's printing with selector term_and_log or, in displays, log_only."))

(defun sinks (printer)
  (if (only-log printer)
      (list (log-file printer))
      (list (terminal printer) (log-file printer))))

(defmethod put-code ((printer terminal-and-log) code)
  (dolist (sink (sinks printer)) (put-code sink code)))
(defmethod put-text ((printer terminal-and-log) text)
  (dolist (sink (sinks printer)) (put-text sink text)))
(defmethod put-line-break ((printer terminal-and-log))
  (dolist (sink (sinks printer)) (put-line-break sink)))
(defmethod put-tokens ((printer terminal-and-log) tokens)
  (when tokens (put-string printer tokens)))

(defmethod describe-font ((printer terminal-and-log) number)
  (let ((entry (nth (1- number) *font-names*)))
    (if entry
        (values (first entry) (second entry) (third entry)
                (fonts:font-design-size (font-of number)))
        (values (first *raw-font*) nil (second *raw-font*) (second *raw-font*)))))

(defmethod pack:put-fresh-line ((printer terminal-and-log))
  (when (some (lambda (sink) (plusp (log-offset sink))) (sinks printer))
    (put-line-break printer)))
(defmethod pack:begin-diagnostic ((printer terminal-and-log))
  (setf (only-log printer) (not (online printer))))
(defmethod pack:end-diagnostic ((printer terminal-and-log) blank-line)
  (pack:put-fresh-line printer)
  (when blank-line (put-line-break printer))
  (setf (only-log printer) nil))

(defclass run-host (simple-host)
  ((positions :initform '() :accessor positions)
   (shipper :initform nil :accessor host-shipper)))

(defmethod output-offsets ((host run-host))
  (let ((printer (host-printer host)))
    (values (log-offset (terminal printer)) (log-offset (log-file printer)))))

(defmethod open-output ((host run-host) extension)
  (concatenate 'string "oracle" extension))

(defgeneric current-file (host)
  (:documentation "The file LuaTeX names in a warning, or NIL.")
  (:method (host) (declare (ignore host)) nil))

(defmethod report-warning ((host run-host) tag message)
  (let ((printer (host-printer host)))
    (put-line-break printer)
    (put-text printer (format nil "warning  ~@[(file ~a) ~](~a): ~a" (current-file host)
                                tag message))
    (put-line-break printer)))

(defmethod run-stream-whatsit ((host run-host) node)
  (let ((printer (host-printer host)))
    (pack:put-fresh-line printer)
    (put-tokens printer (write-whatsit-tokens node))
    (put-line-break printer)))

(defmethod run-late-lua ((host run-host) node)
  (declare (ignore node))
  (let ((shipper (host-shipper host)))
    (push (list (shipper-h shipper) (shipper-v shipper)
                (shipper-last-h shipper) (shipper-last-v shipper))
          (positions host))))

(defparameter *page-parameters*
  '((:h-offset "hoffset") (:v-offset "voffset") (:page-width "pagewidth")
    (:page-height "pageheight") (:page-right-offset "pagerightoffset")
    (:page-direction "pagedirection") (:tracing-output "tracingoutput")
    (:tracing-online "tracingonline")
    (:glyph-dimensions-mode "glyphdimensionsmode")))

(defun long-text-p (item)
  "Displays cut long token lists short, which is the printer's business."
  (typecase item
    (string (> (length item) 50))
    (cons (some #'long-text-p item))))

(defun random-page ()
  (let ((box (random-box 4)))
    (list (list :h-offset (if (chance 0.5) 0 (random-length -30 30))
                :v-offset (if (chance 0.5) 0 (random-length -30 30))
                :page-width (if (chance 0.7) 0 (random-length 100 400))
                :page-height (if (chance 0.7) 0 (random-length 100 400))
                :page-right-offset (if (chance 0.5) 4736287 (random-length 0 90))
                :page-direction (if (chance 0.9) (third box) (random-direction))
                :tracing-output (if (long-text-p box) 0 (pick 0 0 1))
                :tracing-online (pick 0 0 1)
                :glyph-dimensions-mode (between 0 3))
          (loop for n below 10
                collect (if (chance 0.6) 0 (pick (between -3 3) (between -2147483647 2147483647))))
          box)))

(defun random-run ()
  (cons (pick 1000 1000 2000 1095 333 (between 1 32768))
        (loop repeat (trials "LISPTEX_SHIPOUT_PAGES" "25") collect (random-page))))

(defun simpler-page (page)
  (destructuring-bind (parameters counts box) page
    (append
     (loop for simpler in (simpler-item box) collect (list parameters counts simpler))
     (unless (every #'zerop counts) (list (list parameters (make-list 10 :initial-element 0) box)))
     (loop for (name value) on parameters by #'cddr
           for default = (if (eq name :page-right-offset) 4736287 0)
           unless (= value default)
             collect (list (let ((copy (copy-list parameters)))
                             (setf (getf copy name) default)
                             copy)
                           counts box)))))

(defun simpler-run (run)
  (append (loop for pages in (append (shorter-lists (rest run))
                                     (simpler-elements (rest run) #'simpler-page))
                when pages collect (cons (first run) pages))
          (unless (= (first run) 1000) (list (cons 1000 (rest run))))))

;;; Our side

(defun true-inch (magnification)
  "Assigning \\voffset sets \\pagetopoffset too, by an inch that is magnified from the first page
on."
  (if (= magnification 1000) 4736287 (truncate 4736286720 magnification)))

(defun run-pages (run)
  "The DVI file, the terminal and log texts, the last line and the positions."
  (let* ((printer (make-instance 'terminal-and-log :depth 100 :breadth 1000))
         (host (install-fonts (make-instance 'run-host :printer printer
                                                       :magnification (first run))))
         (packer (pack:make-packer :fonts (host-metrics host)))
         (shipper (setf (host-shipper host) (make-shipper host))))
    (loop for (parameters counts box) in (rest run)
          for inch = 4736287 then (true-inch (first run))
          do (setf (lisptex.shipout:simple-host-parameters host)
                   (list* :page-top-offset (+ inch (getf parameters :v-offset 0)) parameters)
                   (online printer) (plusp (getf parameters :tracing-online)))
             (replace (simple-host-counts host) counts)
             (ship-out shipper (first (realize packer box))))
    (pack:put-fresh-line printer)
    (flet ((text (sink) (get-output-stream-string (log-octets sink))))
      (let ((terminal (text (terminal printer))) (log (text (log-file printer))))
        (finish-shipping shipper)
        (list :dvi (simple-host-output host) :terminal terminal :log log
              :last (text (log-file printer))
              :positions (reverse (positions host)))))))

;;; LuaTeX's side

(defparameter *run-seconds* 60)
(defparameter *run-kilobytes* 2000000)

(defun page-source (page index)
  (destructuring-bind (parameters counts box) page
    (declare (ignore box))
    (with-output-to-string (s)
      (loop for (name value) on parameters by #'cddr
            do (format s "\\~a=~d~a "
                       (second (assoc name *page-parameters*)) value
                       (if (member name '(:page-direction :tracing-output :tracing-online
                                      :glyph-dimensions-mode))
                           "" "sp")))
      (loop for count in counts for n from 0 do (format s "\\count~d=~d " n count))
      (format s "\\directlua{page(~d)}~a~%" index
              (if (evenp index) "\\directlua{tex.shipout(0)}" "\\shipout\\box0 ")))))

(defun run-source (run)
  (with-output-to-string (s)
    (format s "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 \\newlinechar=-1~%")
    (format s "\\directlua{tex.enableprimitives('',tex.extraprimitives()) ~
               dofile('builders.lua')}~%")
    (format s "\\outputmode=0 \\mag=~d \\showboxdepth=100 \\showboxbreadth=1000~%" (first run))
    (loop for (name identifier size) in *font-names*
          do (format s "\\font\\~a=~a at ~dsp~%" identifier name size))
    (format s "\\immediate\\write16{@START}~%")
    (loop for page in (rest run) for index from 1
          do (write-string (page-source page index) s))
    (format s "\\immediate\\write16{@END}~%\\end~%")))

(defparameter *run-lua* "
local out = io.open('positions.txt', 'w')
function P()
  local h, v = pdf.getpos()
  out:write(h, ' ', v, ' ', tex.lastxpos or 0, ' ', tex.lastypos or 0, '\\n')
  out:flush()
end
local chunks = {}
for chunk in io.lines('pages.txt') do chunks[#chunks + 1] = chunk end
function page(i) tex.box[0] = assert(load('return ' .. chunks[i]))() end
")

(defun box-source (box)
  (with-output-to-string (s) (lua-tree (node-tree box) s)))

(defun execute (source directory)
  "Run LuaTeX on SOURCE and return what it wrote on the terminal."
  (write-octet-text source (merge-pathnames "oracle.tex" directory))
  (let ((terminal (merge-pathnames "terminal.txt" directory)))
    (uiop:run-program
     (list "bash" "-c"
           (format nil "ulimit -v ~d; export SOURCE_DATE_EPOCH=1000000000 FORCE_SOURCE_DATE=1 ~
                        TZ=UTC; exec timeout -s KILL ~d ~a --ini --interaction=nonstopmode ~
                        oracle.tex > terminal.txt"
                   *run-kilobytes* *run-seconds* (namestring (luatex-path))))
     :directory directory :output nil :error-output nil :ignore-error-status t)
    (read-octet-text terminal)))

(defun between-markers (text)
  (let* ((start (search (format nil "@START~%") text))
         (end (and start (search (format nil "@END~%") text :start2 start))))
    (and end (subseq text (+ start 7) end))))

(defun last-report (log)
  (let ((start (search "Output written on" log)))
    (and start (subseq log start (1+ (search ")." log :start2 start))))))

(defun read-positions (text)
  (with-input-from-string (s text)
    (loop for number = (read s nil) while number
          collect (list number (read s) (read s) (read s)))))

(defvar *extra-files* '() "Lists (name octets) to put beside the TeX file.")

(defun write-octets (octets path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8))
    (write-sequence octets s)))

(defun reference-run (run)
  (with-scratch (directory)
    (let ((packer (pack:make-packer :fonts (metrics))))
      (flet ((path (name) (merge-pathnames name directory)))
        (loop for (name octets) in *extra-files* do (write-octets octets (path name)))
        (write-octet-text (concatenate 'string *lua-builders* *run-lua*) (path "builders.lua"))
        (write-octet-text (format nil "~{~a~%~}"
                                  (loop for (nil nil box) in (rest run)
                                        collect (box-source (first (realize packer box)))))
                          (path "pages.txt"))
        (let* ((terminal (execute (run-source run) directory))
               (log (read-octet-text (path "oracle.log"))))
          (list :dvi (and (probe-file (path "oracle.dvi")) (read-octets (path "oracle.dvi")))
                :terminal (between-markers terminal)
                :log (between-markers log)
                :last (last-report log)
                :positions (read-positions (read-octet-text (path "positions.txt")))))))))

(defun excerpt (sequence at)
  (and sequence
       (subseq sequence (max 0 (- at 60)) (min (length sequence) (+ at 100)))))

(defun first-difference (ours theirs)
  "The first part of two runs that differs, cut down to the place."
  (loop for (part mine) on ours by #'cddr
        for other = (getf theirs part)
        for at = (if (and (eq part :last) other)
                     (if (eql 0 (search other mine)) nil 0)
                     (mismatch mine other :test #'equal))
        when at return (list part at :ours (excerpt mine at) :luatex (excerpt other at))))

(defun run-difference (run)
  (let ((difference (first-difference (run-pages run) (reference-run run))))
    (when difference (list :case run :difference difference))))

(defun check-runs (make size)
  (agrees (lambda (runs)
            (every-case-right-p #'run-difference runs :seconds (+ *run-seconds* *case-seconds*)))
          (make-instance 'batch-generator :make make :simplify #'simpler-run :size size)))

(p:define-test shipped-pages-agree-with-luatex
  (check-runs #'random-run (trials "LISPTEX_SHIPOUT_RUNS" "12")))

(p:define-test horizontal-writing-agrees-with-luatex
  (let ((*directions* '(0 0 0 1)))
    (check-runs #'random-run (trials "LISPTEX_SHIPOUT_RUNS" "12"))))
