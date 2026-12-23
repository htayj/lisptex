(in-package :lisptex.pdffont-t1.tests)

(defun program-path (name)
  (loop for directory in (uiop:getenv-pathnames "PATH" :ensure-directory t)
        for path = (probe-file (merge-pathnames name directory))
        when path return path))

(defmacro with-scratch ((directory) &body body)
  `(let ((,directory (uiop:ensure-directory-pathname
                      (format nil "~alisptex-pdffont-t1-~36r/"
                              (namestring (uiop:temporary-directory))
                              (random (ash 1 62) (make-random-state t))))))
     (ensure-directories-exist ,directory)
     (unwind-protect (progn ,@body)
       (unless (uiop:getenvp "LISPTEX_KEEP_SCRATCH")
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)))))

(defun write-octets (octets path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :supersede)
    (write-sequence octets s)))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun latin1 (text)
  (map 'octets #'char-code text))

(defun latin1-text (octets)
  (map 'string #'code-char octets))

(defun write-text (text path)
  (write-octets (latin1 text) path))

(defvar *found-files* (make-hash-table :test #'equal))

(defun find-files (names)
  "Look NAMES up with one kpsewhich run and remember the results."
  (let ((new (remove-if (lambda (name) (nth-value 1 (gethash name *found-files*))) names)))
    (dolist (name new) (setf (gethash name *found-files*) nil))
    (loop while new
          do (let ((batch (loop repeat 200 while new collect (pop new))))
               (dolist (line (remove "" (uiop:run-program
                                         (cons (namestring (program-path "kpsewhich")) batch)
                                         :output :lines :ignore-error-status t)
                                     :test #'string=))
                 (setf (gethash (subseq line (1+ (position #\/ line :from-end t))) *found-files*)
                       line))))))

(defun find-file (name)
  (find-files (list name))
  (gethash name *found-files*))

(defun file-octets (name)
  (let ((path (find-file name)))
    (and path (read-octets (uiop:parse-native-namestring path)))))

(defmacro collecting-warnings (&body body)
  "The value of BODY and the texts of the warnings it signalled, oldest first."
  (let ((texts (gensym)))
    `(let ((,texts '()))
       (values (handler-bind ((pdffont-warning
                                (lambda (w)
                                  (push (format nil "~a" w) ,texts)
                                  (muffle-warning w))))
                 ,@body)
               (reverse ,texts)))))

(defun quietly (function)
  (values (collecting-warnings (funcall function))))

(defun subset-descriptor (names &key (file "x.pfb"))
  (let ((descriptor (make-descriptor
                     (make-map-entry :tfm-name "x" :ps-name "X" :file file
                                     :included-p t :subsetted-p t))))
    (dolist (name names descriptor)
      (setf (gethash name (descriptor-glyphs descriptor)) t))))
