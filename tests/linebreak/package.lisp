(defpackage :lisptex.linebreak.tests
  (:use :common-lisp :lisptex.nodes :lisptex.linebreak)
  (:local-nicknames (:p :parachute) (:c :check-it) (:fonts :lisptex.fonts) (:pack :lisptex.pack)
                    (:arith :lisptex.arith)))
(in-package :lisptex.linebreak.tests)

(defun program-path (name)
  (loop for directory in (uiop:getenv-pathnames "PATH" :ensure-directory t)
        for path = (probe-file (merge-pathnames name directory))
        when path return path))

(defmacro with-scratch ((directory) &body body)
  `(let ((,directory (uiop:ensure-directory-pathname
                      (format nil "~alisptex-linebreak-~36r/"
                              (namestring (uiop:temporary-directory))
                              (random (ash 1 62) (make-random-state t))))))
     (ensure-directories-exist ,directory)
     (unwind-protect (progn ,@body)
       (unless (uiop:getenvp "LISPTEX_KEEP_SCRATCH")
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)))))

(defun write-text (string path)
  (with-open-file (s path :direction :output :if-exists :supersede :external-format :latin-1)
    (write-string string s)))

(defun read-text (path)
  (with-open-file (s path :external-format :latin-1)
    (let ((text (make-string (file-length s))))
      (subseq text 0 (read-sequence text s)))))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence octets s)
      octets)))

(defun kpsewhich (name)
  (let ((path (string-trim '(#\Newline #\Space)
                           (uiop:run-program (list "kpsewhich" name)
                                             :output :string :ignore-error-status t))))
    (and (plusp (length path)) path)))

(defun run-luatex (tex &rest files)
  "Run TEX with FILES (name text ...) beside it, without line wrapping in the log. Returns the
log and the text of out.txt."
  (with-scratch (directory)
    (flet ((path (name) (merge-pathnames name directory)))
      (loop for (name text) on files by #'cddr
            do (write-text text (path name)))
      (write-text (format nil "~a~%\\end~%" tex) (path "oracle.tex"))
      (uiop:run-program (list "env" "max_print_line=100000" "error_line=254"
                              "half_error_line=127"
                              (namestring (program-path "luatex"))
                              "--ini" "--interaction=batchmode" "oracle.tex")
                        :directory directory :output nil :ignore-error-status t)
      (values (read-text (path "oracle.log"))
              (and (probe-file (path "out.txt")) (read-text (path "out.txt")))))))

(defun oracle-available-p ()
  (and (program-path "luatex") (program-path "kpsewhich") (kpsewhich "cmr10.tfm")))

(defun trials (default)
  (let ((factor (parse-integer (or (uiop:getenv "LISPTEX_LINEBREAK_TRIALS") "1"))))
    (* factor default)))

(defun pick (&rest choices)
  (nth (random (length choices)) choices))

(defun chance (probability)
  (< (random 1.0) probability))

(defun between (low high)
  (+ low (random (1+ (- high low)))))

(defun pt (points)
  (round (* points 65536)))
