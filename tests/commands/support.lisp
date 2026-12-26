(defpackage #:lisptex.commands.tests
  (:use #:cl #:lisptex.commands)
  (:import-from #:lisptex.eqtb
   #:host #:host-print-token-list #:host-print-font-selector #:host-protected-macro-p
   #:lookup-cs #:eq-type #:equiv #:find-primitive #:primitive-command
   #:primitive-chr
   #:+undefined-cs-cmd+ #:+relax-cmd+ #:+left-brace-cmd+ #:+right-brace-cmd+
   #:+math-shift-cmd+ #:+tab-mark-cmd+ #:+mac-param-cmd+ #:+sup-mark-cmd+ #:+sub-mark-cmd+
   #:+spacer-cmd+ #:+letter-cmd+ #:+other-char-cmd+ #:+char-given-cmd+ #:+math-given-cmd+
   #:+xmath-given-cmd+ #:+assign-int-cmd+ #:+assign-dimen-cmd+ #:+assign-glue-cmd+
   #:+assign-mu-glue-cmd+ #:+assign-toks-cmd+ #:+assign-attr-cmd+ #:+call-cmd+
   #:+lua-call-cmd+ #:+lua-expandable-call-cmd+ #:+set-font-cmd+ #:+data-cmd+
   #:+count-base+ #:+scaled-base+ #:+skip-base+ #:+mu-skip-base+ #:+toks-base+
   #:+attribute-base+)
  (:import-from #:parachute #:define-test #:is #:true #:skip)
  (:import-from #:check-it #:generator #:def-generator #:tuple #:*num-trials* #:*size*))

(in-package #:lisptex.commands.tests)

(defstruct macro (text "") (protected nil))

(defclass test-host (host) ())

(defmethod host-print-token-list ((host test-host) (value macro) limit stream)
  (declare (ignore limit))
  (write-string (macro-text value) stream))

(defmethod host-protected-macro-p ((host test-host) (value macro))
  (macro-protected value))

(defmethod host-print-font-selector ((host test-host) font stream)
  (write-string (case font (0 "nullfont") (t "cmr10")) stream))

(defun fresh-eqtb ()
  (make-primitive-eqtb :host (make-instance 'test-host)))

(defun luatex-available-p ()
  (handler-case (progn (uiop:run-program '("luatex" "--version")) t)
    ((or uiop:subprocess-error file-error simple-error) () nil)))

(defparameter *enable*
  "\\directlua{tex.enableprimitives('',tex.extraprimitives('etex','luatex'))}")

(defun luatex-records (source)
  "Run SOURCE through `luatex --ini' and return the log lines it marked with `@ ',
split at tabs."
  (let ((directory (uiop:ensure-directory-pathname
                    (string-trim '(#\Newline)
                                 (uiop:run-program '("mktemp" "-d") :output :string)))))
    (unwind-protect
         (progn
           (with-open-file (out (merge-pathnames "t.tex" directory)
                                :direction :output :external-format :utf-8)
             (format out "\\catcode`\\{=1 \\catcode`\\}=2 \\def\\space{ }~%~a~%\\immediate\\write-1{.}~%\\end~%" source))
           (uiop:run-program '("env" "max_print_line=100000" "luatex" "--ini"
                               "--interaction=batchmode" "t.tex")
                             :directory directory :ignore-error-status t)
           (loop for line in (uiop:read-file-lines (merge-pathnames "t.log" directory)
                                                   :external-format :utf-8)
                 when (eql 0 (search "@ " line))
                   collect (uiop:split-string (subseq line 2) :separator '(#\Tab))))
      (uiop:delete-directory-tree directory :validate t))))

(defun luatex-only (test)
  (if (luatex-available-p)
      (funcall test)
      (skip "luatex is not on the path" (true nil))))
