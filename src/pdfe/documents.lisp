(in-package :lisptex.pdfe)

(defun push-document (state source)
  (push-object state (make-document source) :document)
  1)

(defpdfe "open"
  (check-string-argument state 1)
  (let* ((name (c-string state 1))
         (path (sb-ext:parse-native-namestring
                (handler-case (lua:lua-text (map 'lua:octets #'char-code name))
                  (error () name))))
         (source (with-pplib-log (library)
                   (handler-case (pdf:pp-load-file path) (file-error () nil) (stream-error () nil)))))
    (cond (source (push-document state source))
          (t (warn-lib library "no valid pdf file '~a'" name) 0))))

(defun check-string-argument (state index)
  (unless (lua:lua-string-p state index)
    (unless (exact-number-p state index)
      (argument-error state index
                      (format nil "string expected, got ~a" (type-error-name state index))))))

(defconstant +longest-stream-name+ 2048)

(defun memory-octets (state)
  "The octets of pdfe.new, as many as its second argument says."
  (unless (exact-string-p state 1)
    (raise "bad <pdfe> argument: string or lightuserdata expected"))
  (let ((octets (lua:lua-to-bytes state 1)) (size (check-int state 2)))
    (when (minusp size) (raise "no room for <pdfe> stream"))
    (coerce (subseq octets 0 (min size (length octets))) 'lua:octets)))

(defpdfe "new"
  (let ((octets (memory-octets state)))
    (cond ((= (lua:lua-get-top state) 2)
           (let ((source (with-pplib-log (library) (pdf:pp-load-octets octets))))
             (cond (source (push-document state source))
                   (t (warn-lib library "no valid pdf mem stream") 0))))
          (t
           (check-string-argument state 3)
           (let ((name (c-string state 3)) (function (library-memory-document library)))
             (when (> (length name) +longest-stream-name+)
               (raise "<pdfe> stream has a too long id"))
             (unless function (raise "pdfe.new: there is no place for documents to include"))
             (push-latin-1 state (funcall function octets name))
             1)))))

(defpdfe "close"
  (let ((document (check-object library state 1 :document)))
    (when document (setf (document-source document) nil))
    0))

(defun status-number (source)
  (ecase (pdf:pp-document-status source) (:none 0) (:done 1) (:fail -1) (:pass -2)))

(defpdfe "unencrypt"
  (let ((source (checked-source library state)))
    (flet ((password (index)
             (and (exact-string-p state index)
                  (coerce (lua:lua-to-bytes state index) 'lua:octets))))
      (cond ((and source (> (lua:lua-get-top state) 1))
             (with-pplib-log (library) (pdf:pp-unlock source (password 2) (password 3)))
             (lua:lua-push-integer state (status-number source)))
            (t (lua:lua-push-integer state -1)))
      1)))

(defmacro define-facts (&body clauses)
  "Functions of a document that push integers: a name and the values."
  `(progn
     ,@(loop for (name . values) in clauses
             collect `(defpdfe ,name
                        (let ((source (checked-source library state)))
                          (cond (source ,@(loop for value in values
                                                collect `(push-int state ,value))
                                        ,(length values))
                                (t 0)))))))

(defun version-digit (source index)
  (let ((version (pdf:pp-document-version source)))
    (if (< index (length version)) (- (char-code (char version index)) 48) -48)))

(defun file-size (source) (length (pdf:pp-document-bytes source)))

(define-facts
  ("getversion" (version-digit source 0) (version-digit source 2))
  ("getstatus" (status-number source))
  ("getsize" (file-size source))
  ("getnofobjects" (pdf:pp-object-count source))
  ("getnofpages" (pdf:pp-page-count source))
  ("getmemoryusage" (+ 70000 (* 160 (pdf:pp-object-count source)) (file-size source)) 60000))

(defun push-pages (state source)
  "A table of the dictionaries of all pages"
  (lua:lua-create-table state (max 0 (wrap-int (min #x7FFFFF (pdf:pp-page-count source)))) 0)
  (loop for ref = (pdf:pp-first-page source) then (pdf:pp-next-page source)
        for i from 1
        while ref
        do (push-dictionary state (pdf:pp-ref-object ref))
           (lua:lua-raw-set-i state -2 i))
  1)

(defmacro define-document-parts (&body clauses)
  "Functions that push a part of a document, and the keys of the document that do the same."
  `(progn
     ,@(loop for (name nil form) in clauses
             collect `(defpdfe ,name
                        (let ((source (checked-source library state)))
                          (if source ,form 0))))
     (defmetamethod :document "__index"
       (let* ((document (object-of-kind state 1 :document))
              (source (and document (document-source document)))
              (key (and source (exact-string-p state 2) (c-string state 2))))
         (cond ((null key) 0)
               ,@(loop for (nil keys form) in clauses
                       collect `((member key ',keys :test #'string=) ,form))
               (t 0))))))

(define-document-parts
  ("getcatalog" ("catalog" "Catalog") (push-dictionary-or-nothing state (pdf:pp-catalog source)))
  ("getinfo" ("info" "Info") (push-dictionary-or-nothing state (pdf:pp-info source)))
  ("gettrailer" ("trailer" "Trailer") (push-dictionary-or-nothing state (pdf:pp-trailer source)))
  ("getpages" ("pages" "Pages") (push-pages state source)))

(defpdfe "getpage"
  (let ((source (checked-source library state)))
    (if (null source)
        0
        (let* ((number (check-int state 2))
               (ref (and (plusp number) (<= number (pdf:pp-page-count source))
                         (pdf:pp-page source number))))
          (push-dictionary-or-nothing state (and ref (pdf:pp-ref-object ref)))))))

(defpdfe "pagestotable"
  (let ((source (checked-source library state)))
    (cond
      ((null source) 0)
      (t
       (lua:lua-new-table state)
       (loop for ref = (pdf:pp-first-page source) then (pdf:pp-next-page source)
             for i from 1
             while ref
             do (lua:lua-create-table state 3 0)
                (push-sized-dictionary state (pdf:pp-ref-object ref))
                (lua:lua-raw-set-i state -3 2)
                (lua:lua-raw-set-i state -2 1)
                (lua:lua-push-integer state (pdf:pp-ref-number ref))
                (lua:lua-raw-set-i state -2 3)
                (lua:lua-raw-set-i state -2 i))
       1))))
