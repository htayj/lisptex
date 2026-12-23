(in-package #:lisptex.luakpse.tests)

(define-test lisptex-luakpse-suite)

(defun source-file (system name)
  (uiop:native-namestring (asdf:system-relative-pathname system name)))

(defvar *directory*)

(defun in-directory (name)
  (concatenate 'string *directory* "/" name))

(defun write-file (name contents)
  (ensure-directories-exist (in-directory name))
  (with-open-file (stream (in-directory name) :direction :output :if-exists :supersede
                                              :external-format :latin-1)
    (write-string contents stream)))

(defun read-file (name)
  (with-open-file (stream (in-directory name) :external-format :latin-1)
    (let ((contents (make-string (file-length stream))))
      (subseq contents 0 (read-sequence contents stream)))))

(defun call-in-scratch (function)
  (let ((*directory* (sb-posix:mkdtemp
                      (concatenate 'string
                                   (string-right-trim "/" (uiop:native-namestring
                                                           (truename (uiop:temporary-directory))))
                                   "/luakpse-XXXXXX")))
        (home (sb-posix:getcwd)))
    (unwind-protect (funcall function)
      (sb-posix:chdir home)
      (uiop:delete-directory-tree (uiop:parse-native-namestring (in-directory ""))
                                  :validate (lambda (path) (search "luakpse-" (namestring path)))))))

(defmacro with-scratch (&body body)
  `(call-in-scratch (lambda () ,@body)))

(defun reference-transcript (engine source)
  "Run SOURCE in a fresh ENGINE, :TEXLUA or :LUATEX (initex)."
  (write-file "case.source" source)
  (write-file "case.out" "no transcript")
  (let ((environment (list* (format nil "CASE_LIBRARY=~A"
                                    (source-file "lisptex-lualibs" "tests/lualibs/case.lua"))
                            (format nil "CASE_SOURCE=~A" (in-directory "case.source"))
                            (format nil "CASE_DIRECTORY=~A" *directory*)
                            (format nil "CASE_OUTPUT=~A" (in-directory "case.out"))
                            (format nil "RUNNER=~A"
                                    (source-file "lisptex-luakpse" "tests/luakpse/runner.lua"))
                            (sb-ext:posix-environ))))
    (let ((process (sb-ext:run-program
     "sh"
     ;; LuaTeX can loop and allocate without bound on some arguments, so every run is capped.
     (list* "-c" "ulimit -v 2000000; exec timeout -s KILL 60 \"$@\"" "sh"
            (ecase engine
              (:texlua (list "texlua" (source-file "lisptex-luakpse" "tests/luakpse/runner.lua")))
              (:luatex (list "luatex" "--ini" "--shell-escape" "--interaction=batchmode"
                             "\\catcode123=1 \\catcode125=2 \\directlua{dofile(os.env.RUNNER)}\\end"))))
     :search t :directory *directory* :environment environment :output nil :error nil)))
      (let ((transcript (read-file "case.out")))
        (if (string= transcript "no transcript")
            (format nil "no transcript: ~A ~A" (sb-ext:process-status process)
                    (sb-ext:process-exit-code process))
            transcript)))))

(defun restore-environment (environment)
  "kpathsea and os.setenv write the process environment, which reference runs inherit."
  (flet ((name (entry) (subseq entry 0 (position #\= entry))))
    (dolist (entry (sb-ext:posix-environ))
      (sb-posix:unsetenv (name entry)))
    (dolist (entry environment)
      (sb-posix:setenv (name entry) (subseq entry (1+ (position #\= entry))) 1))))

(defun subject-transcript (engine source)
  "Run SOURCE in a fresh lisptex state set up as ENGINE would be."
  (let ((home (sb-posix:getcwd))
        (environment (sb-ext:posix-environ)))
    (sb-posix:chdir *directory*)
    (unwind-protect
         (multiple-value-bind (state libraries)
             (open-state engine)
           (unwind-protect
                (progn
                  (finish-libraries state libraries)
                  (lua-load-file state (source-file "lisptex-lualibs" "tests/lualibs/case.lua"))
                  (lua-pcall state 0 1)
                  (let ((runner (lua-ref state)))
                    (map 'string #'code-char
                         (lua-call-ref state runner (lua-octets source :encoding :latin-1)
                                       *directory*))))
             (close-lua-state state)))
      (restore-environment environment)
      (sb-posix:chdir home))))

(defun open-state (engine)
  (let* ((state (make-lua-state))
         (libraries (open-libraries state)))
    (install-kpse-library state libraries
                          :instance (and (eq engine :luatex) (lisptex.kpse:make-kpse "luatex")))
    (install-lang-library state)
    (values state libraries)))

(defun report-divergence (source reference subject)
  (format t "~&diverges:~%~A~&" source)
  (loop for r in (uiop:split-string reference :separator '(#\Newline))
        for rest = (uiop:split-string subject :separator '(#\Newline)) then (rest rest)
        unless (equal r (first rest))
          do (format t "  reference: ~A~%  lisptex:   ~A~%" r (first rest))
             (return))
  (finish-output))

(defun agree (engine source)
  (let ((reference (reference-transcript engine source))
        (subject (subject-transcript engine source)))
    (or (and (string= reference subject)
             (not (search "cannot load" reference))
             (not (search "no transcript" reference)))
        (values nil reference subject))))

(defparameter *trials* (parse-integer (or (uiop:getenvp "LUAKPSE_TRIALS") "100")))

(defun check-cases (engine generator render &key (trials *trials*) (steps 14))
  "True if ENGINE and lisptex agree on the source RENDER makes of every value of GENERATOR."
  (let ((check-it:*num-trials* trials)
        (check-it:*size* 1000)
        (check-it:*list-size* steps)
        (check-it:*list-size-decay* 1.0)
        (last nil))
    (let ((passed (let ((check-it:*check-it-output* (make-broadcast-stream)))
                    (check-it:check-it
                     generator
                     (lambda (value)
                       (let ((source (funcall render value)))
                         (multiple-value-bind (same reference subject) (agree engine source)
                           (unless same
                             (setf last (list source reference subject)))
                           same)))
                     :shrink-failures t))))
      (when (and (not passed) last)
        (apply #'report-divergence last))
      passed)))

(defun pick (&rest choices)
  "One of CHOICES, shrinking towards the first."
  (let ((choices (coerce choices 'vector)))
    (generator (map (lambda (i) (aref choices i)) (integer 0 (1- (length choices)))))))

(defun one-of (&rest generators)
  (make-instance 'check-it:or-generator :sub-generators generators))

(defun pair-of (first second)
  (make-instance 'check-it:tuple-generator :sub-generators (list first second)))

(defun formatted (control &rest arguments)
  "A generator of CONTROL applied to values of ARGUMENTS."
  (generator (map (lambda (values) (apply #'format nil control values))
                  (make-instance 'check-it:tuple-generator :sub-generators arguments))))

(defun lua-literal (string)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across string
          for code = (char-code char)
          do (cond ((or (< code 32) (> code 126) (find char "\"\\"))
                    (loop for octet across (sb-ext:string-to-octets (string char)
                                                                    :external-format :utf-8)
                          do (format out "\\~3,'0D" octet)))
                   (t (write-char char out))))
    (write-char #\" out)))

(defun literals (&rest strings)
  (apply #'pick (mapcar #'lua-literal strings)))

(defun steps (statements &key (setup ""))
  "Each of STATEMENTS is a Lua expression list, evaluated and recorded in turn."
  (format nil "~A~%~{try(function() local r = pack(~A) return table.unpack(r, 1, r.n) end)~%~}"
          setup statements))

(defparameter *key-listing*
  "local function keys(t)
  local out = {}
  for k, v in next, t do
    out[#out + 1] = k .. ':' .. (type(v) == 'string' and k == '__name' and v or type(v))
  end
  table.sort(out)
  return table.concat(out, ' ')
end
")
