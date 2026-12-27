(in-package #:lisptex.lualibs.tests)

(define-test lisptex-lualibs-suite)

(defun source-file (name)
  (uiop:native-namestring
   (asdf:system-relative-pathname "lisptex-lualibs" (concatenate 'string "tests/lualibs/" name))))

(defstruct bench
  "A texlua process and a lisptex state, each with a scratch directory of the same name length."
  command process state runner reference-directory subject-directory)

(defvar *bench*)

(defun octet-string (octets)
  (map 'string #'code-char octets))

(defun start-reference (command)
  (sb-ext:run-program (first command)
                      (append (rest command)
                              (list (source-file "server.lua") (source-file "case.lua")))
                      :search t :wait nil :input :stream :output :stream :error nil
                      :external-format :latin-1))

(defparameter *case-seconds* 10
  "A reference that takes longer over a case hangs. It is killed, and the case counts as a crash.")

(defun call-with-time-limit (process function)
  (let ((timer (sb-ext:make-timer (lambda () (sb-ext:process-kill process sb-posix:sigkill))
                                  :thread t)))
    (sb-ext:schedule-timer timer *case-seconds*)
    (unwind-protect (funcall function)
      (sb-ext:unschedule-timer timer))))

(defun reference-transcript (source)
  (unless (sb-ext:process-alive-p (bench-process *bench*))
    (setf (bench-process *bench*) (start-reference (bench-command *bench*))))
  (let ((input (sb-ext:process-input (bench-process *bench*)))
        (output (sb-ext:process-output (bench-process *bench*))))
    (format input "~D~%~A~%~A" (length source) (bench-reference-directory *bench*) source)
    (finish-output input)
    (let ((size (call-with-time-limit
                 (bench-process *bench*)
                 (lambda ()
                   (loop for line = (read-line output nil)
                         while line
                         when (and (plusp (length line)) (char= (code-char 1) (char line 0)))
                           return (parse-integer line :start 1))))))
      (if size
          (let ((reply (make-string size)))
            (read-sequence reply output)
            reply)
          (let ((process (sb-ext:process-wait (bench-process *bench*))))
            (sb-ext:process-close process)
            (format nil "texlua died: ~A ~A" (sb-ext:process-status process)
                    (sb-ext:process-exit-code process)))))))

(defun subject-transcript (source)
  (octet-string
   (lua-call-ref (bench-state *bench*) (bench-runner *bench*)
                 (lua-octets source :encoding :latin-1) (bench-subject-directory *bench*))))

(defun native-directory (directory)
  (uiop:parse-native-namestring (concatenate 'string directory "/")))

(defun delete-scratch (directory)
  (when (uiop:directory-exists-p (native-directory directory))
    (sb-ext:delete-directory (native-directory directory) :recursive t)))

(defparameter *empty-directory*
  "local function empty(directory)
  for name in lfs.dir(directory) do
    if name ~= '.' and name ~= '..' then
      local path = directory .. '/' .. name
      if lfs.symlinkattributes(path, 'mode') == 'directory' then
        empty(path)
        assert(lfs.rmdir(path))
      else
        assert(os.remove(path))
      end
    end
  end
end
empty(...)"
  "Generated file names need not be UTF-8, so Lua lists them rather than SBCL.")

(defun clear-directory (directory)
  (unless (uiop:directory-exists-p (native-directory directory))
    (sb-posix:mkdir directory #o755))
  (lua-eval (bench-state *bench*) *empty-directory* :args (list directory)))

(defun call-with-bench (function &key (state-options '()) (reference '("texlua")))
  (let* ((home (sb-posix:getcwd))
         (temporary (string-right-trim "/" (uiop:native-namestring
                                            (truename (uiop:temporary-directory)))))
         (base (sb-posix:mkdtemp (concatenate 'string temporary "/lualibs-XXXXXX"))))
    (multiple-value-bind (state) (apply #'make-luatex-state state-options)
      (let ((*bench* (make-bench :command reference
                                 :process (start-reference reference)
                                 :state state
                                 :reference-directory (concatenate 'string base "/a")
                                 :subject-directory (concatenate 'string base "/b"))))
        (unwind-protect
             (progn
               (lua-load-file state (source-file "case.lua"))
               (lua-pcall state 0 1)
               (setf (bench-runner *bench*) (lua-ref state))
               (funcall function))
          (sb-posix:chdir home)
          (when (sb-ext:process-alive-p (bench-process *bench*))
            (sb-ext:process-kill (bench-process *bench*) sb-posix:sigkill))
          (sb-ext:process-close (bench-process *bench*))
          (clear-directory base)
          (close-lua-state state)
          (delete-scratch base))))))

(defmacro with-bench ((&rest options) &body body)
  `(call-with-bench (lambda () ,@body) ,@options))

(defvar *crashes* nil
  "NIL, or the number of cases left out so far because they crash texlua, and would crash us.")

(defvar *telling* nil
  "NIL, or a cons of a text and the number of cases whose transcript has it.")

(defun compare-source (source &key clear)
  "Run SOURCE on both sides. Return true if they agree, else NIL and the first differing lines."
  (when clear
    (clear-directory (bench-reference-directory *bench*))
    (clear-directory (bench-subject-directory *bench*)))
  (let ((reference (reference-transcript source)))
    (when (and *telling* (search (car *telling*) reference))
      (incf (cdr *telling*)))
    (if (and *crashes* (eql 0 (search "texlua died" reference)))
        (progn
          (format t "~&~A:~%~A~%" reference
                  (subseq source (or (search "try(function() local r" source) 0)))
          (incf *crashes*))
        (let ((subject (subject-transcript source)))
          (if (string= reference subject)
              t
              (values nil reference subject))))))

(defparameter *trials* (parse-integer (or (uiop:getenvp "LUALIBS_TRIALS") "150")))

(defun report-divergence (source reference subject)
  (format t "~&diverges:~%~A~&" source)
  (loop for r in (uiop:split-string reference :separator '(#\Newline))
        for subject-lines = (uiop:split-string subject :separator '(#\Newline))
          then (rest subject-lines)
        unless (equal r (first subject-lines))
          do (format t "  texlua:  ~A~%  lisptex: ~A~%" r (first subject-lines))
             (return))
  (finish-output))

(defun check-calls (generator render &key (trials *trials*) (size 1000) (steps 12) clear)
  "RENDER turns a value of GENERATOR into Lua source. True if texlua and lisptex agree on every one."
  (let ((check-it:*num-trials* trials)
        (check-it:*size* size)
        (check-it:*list-size* steps)
        (check-it:*list-size-decay* 1.0)
        (last nil))
    (clear-directory (bench-reference-directory *bench*))
    (clear-directory (bench-subject-directory *bench*))
    (let ((passed (let ((check-it:*check-it-output* (make-broadcast-stream)))
                    (check-it:check-it generator
                                       (lambda (value)
                                         (let ((source (funcall render value)))
                                           (multiple-value-bind (same reference subject)
                                               (handler-case (compare-source source :clear clear)
                                                 (error (condition)
                                                   (values nil "no error"
                                                           (format nil "~A: ~A" (type-of condition)
                                                                   condition))))
                                             (unless same
                                               (setf last (list source reference subject)))
                                             same)))
                                       :shrink-failures t))))
      (when (and (not passed) last)
        (apply #'report-divergence last))
      passed)))

(defun lua-string-literal (string)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across (if (stringp string) string (octet-string string))
          for code = (char-code char)
          do (if (and (< 31 code 127) (not (find char "\"\\")))
                 (write-char char out)
                 (format out "\\~3,'0D" code)))
    (write-char #\" out)))

(defun lua-expression (value)
  "Render generated data. (:LUA TEXT) is literal source, (:TABLE ...) a sequence."
  (etypecase value
    ((member :none :nil) "nil")
    ((eql :true) "true")
    ((eql :false) "false")
    ((eql :infinity) "(1/0)")
    ((eql :nan) "(0/0)")
    (integer (if (= value (- (expt 2 63))) "math.mininteger" (format nil "(~D)" value)))
    (double-float (multiple-value-bind (mantissa exponent sign) (integer-decode-float value)
                    (format nil "(~:[~;-~]0x~Xp~D)" (minusp sign) mantissa exponent)))
    (string (lua-string-literal value))
    ((cons (eql :lua)) (second value))
    ((cons (eql :table)) (format nil "{~{~A~^, ~}}" (mapcar #'lua-expression (rest value))))
    ((cons (eql :pairs)) (format nil "{~{[~A] = ~A~^, ~}}" (mapcar #'lua-expression (rest value))))
    ((cons string) (lua-call-expression value))))

(defun lua-call-expression (call)
  "CALL is (FUNCTION ARGUMENT...). Trailing :NONE arguments are left out."
  (let ((arguments (reverse (rest call))))
    (loop while (eq (first arguments) :none) do (pop arguments))
    (format nil "~A(~{~A~^, ~})" (first call) (mapcar #'lua-expression (reverse arguments)))))

(defun lua-steps (calls &key (setup ""))
  (format nil "~A~%~{try(function() local r = pack(~A) return table.unpack(r, 1, r.n) end)~%~}"
          setup (mapcar #'lua-call-expression calls)))
