(in-package #:lisptex.lualibs)

(defconstant +enoent+ 2)
(defconstant +e2big+ 7)
(defconstant +enoexec+ 8)
(defconstant +enomem+ 12)
(defconstant +etxtbsy+ 26)

(defconstant +lc-all+ #+darwin 0 #-darwin 6)
(defconstant +sc-clk-tck+ #+darwin 3 #-darwin 2)
(defconstant +utsname-field+ #+darwin 256 #-darwin 65)
(defconstant +posix-spawn-setsigdef+ 4)
(defconstant +sigpipe+ 13)

(cffi:defcfun ("putenv" %putenv) :int (entry :pointer))
(cffi:defcfun ("unsetenv" %unsetenv) :int (name :pointer))
(cffi:defcfun ("setlocale" %setlocale) :pointer (category :int) (locale :pointer))
(cffi:defcfun ("system" %system) :int (command :pointer))
(cffi:defcfun ("mkdtemp" %mkdtemp) :pointer (template :pointer))
(cffi:defcfun ("strerror" %strerror) :pointer (code :int))
(cffi:defcfun ("times" %times) :long (buffer :pointer))
(cffi:defcfun ("sysconf" %sysconf) :long (name :int))
(cffi:defcfun ("uname" %uname) :int (buffer :pointer))
(cffi:defcfun ("execv" %execv) :int (path :pointer) (arguments :pointer))
(cffi:defcfun ("waitpid" %waitpid) :int (pid :int) (status :pointer) (options :int))
(cffi:defcfun ("ungetc" %ungetc) :int (character :int) (file :pointer))
(cffi:defcfun ("signal" %signal) :pointer (number :int) (handler :pointer))
(cffi:defcfun ("sigemptyset" %sigemptyset) :int (set :pointer))
(cffi:defcfun ("sigaddset" %sigaddset) :int (set :pointer) (number :int))
(cffi:defcfun ("posix_spawnattr_init" %spawnattr-init) :int (attributes :pointer))
(cffi:defcfun ("posix_spawnattr_destroy" %spawnattr-destroy) :int (attributes :pointer))
(cffi:defcfun ("posix_spawnattr_setflags" %spawnattr-setflags) :int
  (attributes :pointer) (flags :short))
(cffi:defcfun ("posix_spawnattr_setsigdefault" %spawnattr-setsigdefault) :int
  (attributes :pointer) (set :pointer))
(cffi:defcfun ("posix_spawn" %posix-spawn) :int
  (pid :pointer) (path :pointer) (actions :pointer) (attributes :pointer)
  (arguments :pointer) (environment :pointer))
(cffi:defcvar ("environ" %environ) :pointer)

(defun allocate-c-string (designator)
  "A malloc'ed NUL-terminated copy of DESIGNATOR's octets."
  (let* ((octets (lua-octets designator))
         (pointer (cffi:foreign-alloc :uint8 :count (1+ (length octets)))))
    (declare (type octets octets))
    (loop for octet across octets
          for i of-type fixnum from 0
          do (setf (cffi:mem-aref pointer :uint8 i) octet))
    (setf (cffi:mem-aref pointer :uint8 (length octets)) 0)
    pointer))

(defun c-string-octets (pointer)
  (let* ((size (loop for i of-type fixnum from 0
                     until (zerop (cffi:mem-aref pointer :uint8 i))
                     finally (return i)))
         (octets (make-array size :element-type '(unsigned-byte 8))))
    (dotimes (i size octets)
      (setf (aref octets i) (cffi:mem-aref pointer :uint8 i)))))

(defun call-with-c-string (function designator)
  (let ((pointer (allocate-c-string designator)))
    (unwind-protect (funcall function pointer)
      (cffi:foreign-free pointer))))

(defmacro with-c-string ((var designator) &body body)
  `(call-with-c-string (lambda (,var) ,@body) ,designator))

(defun call-with-c-vector (function designators)
  "Call FUNCTION with a NULL-terminated char *[] holding DESIGNATORS."
  (let* ((count (length designators))
         (vector (cffi:foreign-alloc :pointer :count (1+ count)
                                              :initial-element (cffi:null-pointer))))
    (unwind-protect
         (progn
           (loop for designator in designators
                 for i from 0
                 do (setf (cffi:mem-aref vector :pointer i) (allocate-c-string designator)))
           (funcall function vector))
      (dotimes (i count)
        (let ((entry (cffi:mem-aref vector :pointer i)))
          (unless (cffi:null-pointer-p entry)
            (cffi:foreign-free entry))))
      (cffi:foreign-free vector))))

(defun error-text (code)
  (c-string-octets (%strerror code)))

(defun environment-entries ()
  (loop for i from 0
        for entry = (cffi:mem-aref %environ :pointer i)
        until (cffi:null-pointer-p entry)
        collect (c-string-octets entry)))

(defun environment-value (name)
  (let ((prefix (concatenate 'octets (lua-octets name) #(61))))
    (loop for entry in (environment-entries)
          when (and (>= (length entry) (length prefix))
                    (not (mismatch prefix entry :end2 (length prefix))))
            return (subseq entry (length prefix)))))

(defun put-environment (entry)
  "Add the octets NAME=VALUE. putenv keeps the string itself, so it is never freed."
  (%putenv (allocate-c-string entry)))

(defun use-c-locale ()
  (with-c-string (locale "C")
    (%setlocale +lc-all+ locale)))

(defun executable-candidates (file)
  "The paths exec_command of loslibext.c tries for FILE, in order."
  (let ((file (lua-octets file)))
    (if (find 47 file)
        (list file)
        (loop with path = (or (environment-value "PATH") (lua-octets "/bin:/usr/bin:."))
              with start = 0
              for end = (position 58 path :start start)
              for directory = (subseq path start end)
              collect (if (or (zerop (length directory))
                              (= 47 (aref directory (1- (length directory)))))
                          (concatenate 'octets directory file)
                          (concatenate 'octets directory #(47) file))
              while end
              do (setf start (1+ end))))))

(defun try-candidates (function file)
  "Call FUNCTION on each candidate until it returns 0 or an errno that stops exec_command's search.
Return the last value."
  (let ((code +enoent+))
    (dolist (path (executable-candidates file) code)
      (setf code (funcall function path))
      (when (member code (list 0 +e2big+ +enoexec+ +enomem+ +etxtbsy+))
        (return code)))))

(defun call-with-default-sigpipe (function)
  "SBCL ignores SIGPIPE, and children would inherit that."
  (let ((previous (%signal +sigpipe+ (cffi:null-pointer))))
    (unwind-protect (funcall function)
      (%signal +sigpipe+ previous))))

(defun run-shell-command (command)
  (call-with-default-sigpipe
   (lambda () (with-c-string (pointer command) (%system pointer)))))

(defun replace-process (file arguments)
  "Exec FILE. Return the errno when that fails."
  (call-with-default-sigpipe
   (lambda ()
     (call-with-c-vector
      (lambda (vector)
        (try-candidates (lambda (path)
                          (with-c-string (pointer path)
                            (%execv pointer vector)
                            (sb-alien:get-errno)))
                        file))
      arguments))))

(defun wait-for-exit (pid)
  "Exit code of PID, or 149 (INVALID_RET_INTR) when a signal ended it."
  (cffi:with-foreign-object (status :int)
    (loop until (= pid (%waitpid pid status 0)))
    (let ((status (cffi:mem-ref status :int)))
      (if (zerop (logand status #x7F))
          (ldb (byte 8 8) status)
          149))))

(defun spawn-process (file arguments environment)
  "Run FILE and return its exit code, or the code loslibext.c reserves for a failed exec."
  (cffi:with-foreign-objects ((pid :int) (attributes :uint64 64) (signals :uint64 32))
    (%spawnattr-init attributes)
    (%sigemptyset signals)
    (%sigaddset signals +sigpipe+)
    (%spawnattr-setsigdefault attributes signals)
    (%spawnattr-setflags attributes +posix-spawn-setsigdef+)
    (unwind-protect
         (flet ((spawn (vector environment)
                  (try-candidates
                   (lambda (path)
                     (with-c-string (pointer path)
                       (%posix-spawn pid pointer (cffi:null-pointer) attributes
                                     vector environment)))
                   file)))
           (let ((code (call-with-c-vector
                        (lambda (vector)
                          (if (eq environment :inherit)
                              (spawn vector %environ)
                              (call-with-c-vector (lambda (entries) (spawn vector entries))
                                                  environment)))
                        arguments)))
             (cond ((zerop code) (wait-for-exit (cffi:mem-ref pid :int)))
                   ((= code +e2big+) 143)
                   ((= code +enoent+) 144)
                   ((= code +enoexec+) 145)
                   ((= code +enomem+) 146)
                   ((= code +etxtbsy+) 147)
                   (t 148))))
      (%spawnattr-destroy attributes))))

(defun spawn-failure-text (code)
  (case code
    (143 (error-text +e2big+))
    (144 (error-text +enoent+))
    (145 (error-text +enoexec+))
    (146 (error-text +enomem+))
    (147 (error-text +etxtbsy+))
    (148 "execution failed")
    (149 "execution interrupted")))

(defun make-temporary-directory (template)
  "Return the directory made from TEMPLATE, or NIL and the error text."
  (with-c-string (pointer template)
    (if (cffi:null-pointer-p (%mkdtemp pointer))
        (values nil (error-text (sb-alien:get-errno)))
        (c-string-octets pointer))))

(defun process-times ()
  (cffi:with-foreign-object (buffer :long 4)
    (%times buffer)
    (let ((ticks (coerce (%sysconf +sc-clk-tck+) 'double-float)))
      (values-list (loop for i below 4
                         collect (/ (cffi:mem-aref buffer :long i) ticks))))))

(defun system-names ()
  (cffi:with-foreign-object (buffer :uint8 (* 8 +utsname-field+))
    (let ((table (make-lua-table)))
      (when (minusp (%uname buffer))
        (return-from system-names nil))
      (loop for name in '("sysname" "nodename" "release" "version" "machine")
            for offset from 0 by +utsname-field+
            do (setf (gethash name table) (c-string-octets (cffi:inc-pointer buffer offset))))
      table)))

(defun wall-clock ()
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (coerce seconds 'double-float) (/ microseconds 1d6))))
