(in-package :lisptex.pdfe.tests)

(p:define-test lisptex-pdfe-suite)

(defun source-file (name)
  (uiop:native-namestring
   (asdf:system-relative-pathname "lisptex-pdfe" (concatenate 'string "tests/pdfe/" name))))

(defstruct bench
  "A luatex process and a Lua state with our libraries, which run the same programs."
  process directory state (lines '()) (total 0) (dead 0))

(defvar *bench*)
(defparameter *patience* 10 "Seconds luatex may take for one line.")
(defparameter *kilobytes* 1500000)

(defun scratch-file (name) (concatenate 'string (bench-directory *bench*) name))

;;; The reference

(defun start-reference ()
  (with-open-file (out (scratch-file "case.tex") :direction :output :if-exists :supersede)
    (format out "\\catcode`\\{=1 \\catcode`\\}=2 \\directlua{dofile('~a')}~%\\end~%"
            (source-file "server.lua")))
  (setf (bench-process *bench*)
        (sb-ext:run-program
         "bash" (list "-c" (format nil "ulimit -v ~d; exec luatex --ini --interaction=nonstopmode ~
                                        case.tex" *kilobytes*))
         :search t :wait nil :input :stream :output :stream :error nil
         :directory (bench-directory *bench*) :external-format :latin-1
         :environment (list* (format nil "PDFE_CASE=~a" (source-file "case.lua"))
                             "max_print_line=10000" (sb-ext:posix-environ))))
  (loop for line = (reference-line)
        until (equal line "ready")
        do (unless line (error "luatex did not start"))))

(defun reference-line ()
  (let ((process (bench-process *bench*)))
    (handler-case (sb-ext:with-timeout *patience*
                    (read-line (sb-ext:process-output process) nil))
      (sb-ext:timeout () (sb-ext:process-kill process sb-posix:sigkill) nil))))

(defun stop-reference ()
  (let ((process (bench-process *bench*)))
    (when process
      (when (sb-ext:process-alive-p process) (sb-ext:process-kill process sb-posix:sigkill))
      (sb-ext:process-wait process)
      (sb-ext:process-close process)
      (setf (bench-process *bench*) nil))))

(defun reference-transcript (source)
  "The lines luatex prints, or NIL if it dies or does not stop."
  (unless (bench-process *bench*) (start-reference))
  (let ((input (sb-ext:process-input (bench-process *bench*))))
    (format input "~d~%~a" (length source) source)
    (finish-output input))
  (let ((lines (loop for line = (reference-line)
                     until (equal line "done")
                     unless line do (stop-reference)
                                    (incf (bench-dead *bench*))
                                    (return-from reference-transcript nil)
                     unless (string= line "") collect line)))
    (cons "" lines)))

;;; Our side

(defun note-line (text)
  (dolist (line (uiop:split-string text :separator '(#\Newline)))
    (unless (string= line "") (push line (bench-lines *bench*)))))

(defun start-subject ()
  (let ((state (lua:make-lua-state)))
    (setf (bench-state *bench*) state)
    (pdfe:open-pdfe-library state :warning (lambda (tag text)
                                             (note-line (format nil "warning ~a: ~a" tag text))))
    (lua:lua-load-file state (source-file "case.lua"))
    (lua:lua-push-function state (lambda (state)
                                   (note-line (map 'string #'code-char (lua:lua-to-bytes state 1)))
                                   0))
    (lua:lua-pcall state 1 1)
    (lua:lua-set-global state "tools")
    (lua:lua-eval state "execute = tools.execute")))

(defun subject-transcript (source)
  (setf (bench-lines *bench*) '())
  (handler-case (lua:lua-call-global (bench-state *bench*) "execute" (lua:lua-octets source))
    (lua:lua-condition (condition) (note-line (format nil "stopped: ~a" condition))))
  (cons "" (reverse (bench-lines *bench*))))

;;; Both

(defun without-failed-data (lines)
  "LINES without the data and size of a read in which a filter failed. LuaTeX returns a buffer it
has not written to."
  (loop while lines
        for line = (pop lines)
        collect line
        when (search "decoder error" line)
          do (loop while (and lines (eql 0 (search "warning" (first lines))))
                   collect (pop lines) into more
                   finally (setf lines (append more (without-results lines))))))

(defun without-results (lines)
  (if (and lines (member (first lines) '("readwholestream 2" "readfromstream 2") :test #'string=))
      (cons (first lines) (nthcdr 3 lines))
      lines))

(defun call-with-bench (function)
  (with-scratch (directory)
    (let ((*bench* (make-bench :directory (uiop:native-namestring directory))))
      (unwind-protect (progn (start-subject) (funcall function))
        (stop-reference)
        (lua:close-lua-state (bench-state *bench*))))))

(defmacro with-bench (&body body) `(call-with-bench (lambda () ,@body)))

(defun difference (source)
  "The first difference in what both sides print for the program SOURCE, or NIL. There is none if
luatex dies."
  (incf (bench-total *bench*))
  (let ((theirs (without-failed-data (reference-transcript source))))
    (when theirs
      (let* ((ours (without-failed-data (subject-transcript source))) (at (mismatch theirs ours :test #'string=)))
        (when at
          (list :before (subseq theirs (max 0 (- at 5)) at)
                :luatex (nth at theirs) :ours (nth at ours)))))))

(defun agrees (source)
  (let ((difference (difference source)))
    (when difference (format t "~&~a~%~s~%" source difference))
    (null difference)))
