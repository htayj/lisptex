(in-package :lisptex.nodelib.tests)

(define-test lisptex-nodelib-suite)

(defun source-file (name)
  (uiop:native-namestring
   (asdf:system-relative-pathname "lisptex-nodelib" (concatenate 'string "tests/nodelib/" name))))

(defstruct bench
  "A luatex process and a Lua state with the node library, both running case.lua."
  process directory state library start (cases 0) (lines 0) (starts 0) (hangs 0))

(defvar *bench*)

(defparameter *last-number* 40000
  "Both sides start again when node numbers get near the end of the range case.lua knows.")

(defun call-with-scratch (function)
  (let ((directory (sb-posix:mkdtemp
                    (concatenate 'string (string-right-trim "/" (uiop:native-namestring
                                                                 (uiop:temporary-directory)))
                                 "/nodelib-XXXXXX"))))
    (unwind-protect (funcall function (concatenate 'string directory "/"))
      (sb-ext:delete-directory (concatenate 'string directory "/") :recursive t))))

;;; The reference

(defun stop-reference (bench)
  (let ((process (bench-process bench)))
    (when process
      (when (sb-ext:process-alive-p process) (sb-ext:process-kill process sb-posix:sigkill))
      (sb-ext:process-wait process)
      (sb-ext:process-close process)
      (setf (bench-process bench) nil))))

(defparameter *patience* 20 "Seconds luatex may take for one answer.")

(defun read-reference-line (process)
  (handler-case (sb-ext:with-timeout *patience*
                  (read-line (sb-ext:process-output process) nil))
    (sb-ext:timeout ()
      (incf (bench-hangs *bench*))
      (sb-ext:process-kill process sb-posix:sigkill)
      nil)))

(defun start-reference (bench)
  (incf (bench-starts bench))
  (let* ((directory (bench-directory bench)) (file (concatenate 'string directory "case.tex")))
    (with-open-file (out file :direction :output :if-exists :supersede)
      (format out "\\catcode`\\{=1 \\catcode`\\}=2 \\directlua{dofile('~a')}~%\\end~%"
              (source-file "server.lua")))
    (setf (bench-process bench)
          (sb-ext:run-program "luatex" '("--ini" "--interaction=nonstopmode" "case.tex")
                              :search t :wait nil :input :stream :output :stream :error nil
                              :directory directory :external-format :latin-1
                              :environment (list* (concatenate 'string "NODELIB_CASE="
                                                               (source-file "case.lua"))
                                                  (sb-ext:posix-environ))))
    (loop for line = (read-reference-line (bench-process bench))
          until (equal line "ready")
          do (unless line (error "luatex did not start")))))

(defun fatal-line (line)
  "What LuaTeX printed for a fatal error, in the words of case.lua."
  (let ((prefix "! error:  ("))
    (if (eql 0 (search prefix line))
        (let ((end (position #\) line)))
          (format nil "fatal ~a:~a" (subseq line (length prefix) end) (subseq line (+ end 2))))
        (when (eql 0 (search "! Unidentified user defined whatsit" line))
          (format nil "fatal nodes: ~a" (string-right-trim "." (subseq line 2)))))))

(defun hide-numbers (line)
  "Fatal errors name nodes by their numbers, which LuaTeX prints after it left Lua."
  (let ((start (search " node " line)))
    (if (and (eql 0 (search "fatal nodes" line)) start)
        (concatenate 'string (subseq line 0 start) (subseq line (position #\, line)))
        line)))

(defun reference-transcript (source)
  (unless (bench-process *bench*) (start-reference *bench*))
  (let ((process (bench-process *bench*)) (lines '()))
    (format (sb-ext:process-input process) "~d~%~a" (length source) source)
    (finish-output (sb-ext:process-input process))
    (loop
      (let ((line (read-reference-line process)))
        (cond ((null line)
               (sb-ext:process-wait process)
               (push (format nil "luatex died: ~a" (sb-ext:process-exit-code process)) lines)
               (stop-reference *bench*)
               (return))
              ((fatal-line line)
               (push (fatal-line line) lines)
               (stop-reference *bench*)
               (return))
              ((eql 0 (search "done " line))
               (when (> (parse-integer line :start 5) *last-number*) (stop-reference *bench*))
               (return))
              ((string= line ""))
              (t (push line lines)))))
    (nreverse lines)))

;;; The library under test, with an engine that has just what case.lua needs

(defun packed (id list width mode direction)
  (declare (ignore mode))
  (let ((box (nodes:new-node (nodes:node-type-id id))))
    (assert (null list))
    (if (string= id "hlist")
        (setf (nodes:box-width box) width)
        (setf (nodes:box-height box) width))
    (setf (nodes:box-direction box) (max 0 direction))
    (values box 0)))

(defun empty-sizes (first &rest rest)
  (declare (ignore rest))
  (assert (null first))
  (values 0 0 0))

(defun interline-glue (prevdepth height)
  "What LuaTeX does while \\baselineskip, \\lineskip and \\lineskiplimit are 0."
  (let* ((width (- (+ prevdepth height)))
         (glue (nodes:new-node nodes:+glue+ (if (minusp width) 1 2))))
    (unless (minusp width) (setf (nodes:spacing-width glue) width))
    glue))

(defun box-hooks ()
  (let ((boxes (make-hash-table)))
    (list :get-box (lambda (register) (values (gethash register boxes)))
          :set-box (lambda (register box global-p)
                     (declare (ignore global-p))
                     (nodes:flush-node-list (shiftf (gethash register boxes) box))
                     nil))))

(defun install-attribute-registers (state)
  "Attribute registers that new lists get their attributes from, and a Lua function to set them."
  (let ((registers '()))
    (setf nodes:*attribute-source* (lambda () registers))
    (nodes:invalidate-attribute-cache)
    (lua:lua-register-function
     state "set_attribute_register"
     (lambda (state)
       (let ((number (lua:lua-to-integer state 1)) (value (lua:lua-to-integer state 2)))
         (setf registers (remove number registers :key #'car))
         (unless (= value nodes:+unused-attribute+)
           (setf registers (merge 'list (list (cons number value)) registers #'< :key #'car)))
         (nodes:invalidate-attribute-cache)
         0)))))

(defun stop-subject (bench)
  (when (bench-library bench)
    (close-node-library (bench-library bench))
    (setf nodes:*attribute-source* nil)
    (nodes:invalidate-attribute-cache)
    (lua:close-lua-state (bench-state bench))
    (setf (bench-library bench) nil)))

(defun start-subject (bench)
  (let ((state (lua:make-lua-state)))
    (setf (bench-state bench) state
          (bench-library bench)
          (open-node-library
           state :first-number 1000
                 :hooks (list* :fatal-error (lambda (tag message)
                                             (lua:lua-raise (format nil "FATAL ~a: ~a" tag message)))
                              :warning (constantly nil)
                              :family-font (constantly 0)
                              :char-dimensions (lambda (font char)
                                                 (declare (ignore font char))
                                                 (values 0 0 0))
                              :hpack (lambda (&rest arguments) (apply #'packed "hlist" arguments))
                              :vpack (lambda (&rest arguments) (apply #'packed "vlist" arguments))
                              :natural-sizes #'empty-sizes
                              :interline-glue #'interline-glue
                              (box-hooks))))
    (install-attribute-registers state)
    (lua:lua-load-file state (source-file "case.lua"))
    (lua:lua-pcall state 0 1)
    (setf (bench-start bench) (lua:lua-ref state))))

(defun octet-string (octets) (map 'string #'code-char octets))

(defun subject-transcript (source)
  (unless (bench-library *bench*) (start-subject *bench*))
  (let ((state (bench-state *bench*)) (lines '()))
    (lua:lua-push-ref state (bench-start *bench*))
    (lua:lua-push-function state (lambda (state)
                                   (push (octet-string (lua:lua-to-bytes state 1)) lines)
                                   0))
    (lua:lua-pcall state 1 1)
    (let ((finish (lua:lua-ref state)))
      (lua:lua-eval state (lua:lua-octets source :encoding :latin-1) :chunk-name "=case")
      (when (> (lua:lua-call-ref state finish) *last-number*) (stop-subject *bench*)))
    (loop for line in (nreverse lines)
          append (remove "" (uiop:split-string line :separator '(#\Newline)) :test #'string=))))

(defun call-with-bench (function)
  (call-with-scratch
   (lambda (directory)
     (let ((*bench* (make-bench :directory directory)))
       (unwind-protect (funcall function)
         (stop-reference *bench*)
         (stop-subject *bench*))))))

(defmacro with-bench (&body body) `(call-with-bench (lambda () ,@body)))

(defun report-divergence (reference subject)
  "Show the first line that differs and what led there."
  (let* ((position (or (mismatch reference subject :test #'string=) 0))
         (start (max 0 (- position 12))))
    (format t "~&diverges:~%~{    ~a~%~}  luatex:  ~a~%  lisptex: ~a~%"
            (subseq reference start position) (nth position reference) (nth position subject))
    (finish-output)))

(defun transcripts-agree-p (source)
  (let ((reference (reference-transcript source)) (subject (subject-transcript source)))
    (setf reference (mapcar #'hide-numbers reference)
          subject (mapcar #'hide-numbers subject))
    (incf (bench-cases *bench*))
    (incf (bench-lines *bench*) (length reference))
    (values (and (equal reference subject)
                 (notany (lambda (line) (search "BROKEN" line)) reference))
            reference subject)))

(defun agrees (source)
  (multiple-value-bind (same reference subject) (transcripts-agree-p source)
    (unless same (report-divergence reference subject))
    same))
