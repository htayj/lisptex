(require :asdf)
(require :sb-posix)
(require :sb-md5)

(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))))
  (push (merge-pathnames "harness/" root) asdf:*central-registry*)
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (asdf:load-system "lisptex-harness")))

;;; The formats of lisptex. A format file belongs to the binary that dumped it, so the files are
;;; kept in a directory named by the MD5 of that binary and dumped when a selected document needs
;;; one that is not there. LISPTEX_FORMATS then leads lisptex to the directory.

(defpackage :lisptex.corpus-formats (:use :cl))
(in-package :lisptex.corpus-formats)

(defparameter *ini-files*
  '(("luatex" . "luatex.ini") ("luahbtex" . "luatex.ini") ("lualatex" . "lualatex.ini")
    ("lualatex-dev" . "lualatex.ini") ("dvilualatex" . "dvilualatex.ini"))
  "The file INITEX reads for a format, by the name of the format file, as in fmtutil.cnf.")

(defparameter *kept-builds* 3)

(defun cache-root ()
  (uiop:ensure-directory-pathname
   (or (uiop:getenvp "LISPTEX_FORMAT_CACHE")
       (merge-pathnames ".cache/lisptex-formats/" (user-homedir-pathname)))))

(defun build-hash (program)
  "Names the formats of PROGRAM dumped from the trees the environment gives."
  (format nil "~(~{~2,'0X~}~)"
          (coerce (sb-md5:md5sum-string
                   (format nil "~{~2,'0X~}~@[ ~A~]~@[ ~A~]"
                           (coerce (sb-md5:md5sum-file program) 'list)
                           (uiop:getenvp "LISPTEX_FORMAT_TREES")
                           (uiop:getenvp "LISPTEX_FORMAT_EPOCH")))
                  'list)))

(defun prune-builds (root keep)
  (let ((old (nthcdr *kept-builds*
                     (sort (remove (uiop:native-namestring keep) (uiop:subdirectories root)
                                   :key #'uiop:native-namestring :test #'string=)
                           #'> :key (lambda (directory) (or (file-write-date directory) 0))))))
    (dolist (directory old)
      (uiop:delete-directory-tree directory :validate (lambda (path) (uiop:subpathp path root))))))

(defun dump-format (command format directory)
  "Run the subject as INITEX on the ini file of FORMAT and move the format file into DIRECTORY."
  (let* ((file (lisptex.harness::document-format-file format))
         (ini (cdr (assoc file *ini-files* :test #'string=)))
         (work (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp (uiop:native-namestring (merge-pathnames "dump-XXXXXX" directory)))))
         (made (merge-pathnames (format nil "~A.fmt" file) work)))
    (when ini
      (format *error-output* "~&dumping ~A.fmt for lisptex~%" file)
      (finish-output *error-output*)
      (let ((start (get-internal-real-time)))
        (sb-ext:run-program
         "timeout"
         (append (list "600") command
                 (list "--ini" "--interaction=nonstopmode"
                       (format nil "--engine=~A" (lisptex.harness::document-format-engine format))
                       (format nil "--progname=~A" (lisptex.harness::document-format-program format))
                       (format nil "--jobname=~A" file)
                       ini))
         :search t :directory work :input nil :output nil :error nil
         :environment (let ((trees (lisptex.harness::format-dump-environment file)))
                        (append trees (lisptex.harness::run-environment trees))))
        (cond ((uiop:file-exists-p made)
               (rename-file made (merge-pathnames (format nil "~A.fmt" file) directory))
               (format *error-output* "~&~A.fmt: ~,1F s~%" file
                       (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
              (t
               (format *error-output* "~&no ~A.fmt was dumped; the transcript is ~A~A.log~%"
                       file (uiop:native-namestring work) file)))))))

(defun prepare-formats (arguments)
  (let* ((options (lisptex.harness::parse-corpus-arguments arguments))
         (mode (getf options :mode "compare")))
    (when (and (string= mode "compare") (not (getf options :list)))
      (let* ((documents (lisptex.harness::select-documents
                         (lisptex.harness::corpus-documents) (getf options :tags)
                         (getf options :names) (getf options :shard)))
             (formats (remove-duplicates
                       (loop for document in documents
                             for format = (lisptex.harness:find-document-format
                                           (lisptex.harness::document-format document))
                             when (and format
                                       (string= "" (lisptex.harness::document-format-prelude format)))
                               collect format)
                       :key #'lisptex.harness::document-format-file :test #'string=))
             (engine (lisptex.harness:subject-engine (getf options :subject)))
             (program (lisptex.harness::executable-path engine))
             (command (cons program (rest (lisptex.harness:engine-command engine))))
             (root (cache-root))
             (directory (ensure-directories-exist
                         (uiop:ensure-directory-pathname
                          (merge-pathnames (build-hash program) root)))))
        (dolist (format formats)
          (unless (uiop:file-exists-p
                   (merge-pathnames (format nil "~A.fmt" (lisptex.harness::document-format-file format))
                                    directory))
            (dump-format command format directory)))
        (prune-builds root directory)
        (sb-posix:setenv "LISPTEX_FORMATS"
                         (format nil "~A~@[:~A~]" (uiop:native-namestring directory)
                                 (uiop:getenvp "LISPTEX_FORMATS"))
                         1)))))

(let ((arguments (uiop:command-line-arguments)))
  (unless (member "--help" arguments :test #'string=)
    (handler-case (prepare-formats arguments)
      (error (condition)
        (format *error-output* "~&formats of lisptex: ~A~%" condition))))
  (let ((status (lisptex.harness:corpus-main arguments)))
    (finish-output)
    (uiop:quit status)))
