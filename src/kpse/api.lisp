(in-package #:lisptex.kpse)

(defun make-fresh-format-states ()
  (let* ((n (length +formats+))
         (vec (make-array n)))
    (dotimes (i n vec)
      (setf (aref vec i) (make-format-state)))))

(defun populate-env-table (env-spec)
  (let ((ht (make-hash-table :test #'equal)))
    (etypecase env-spec
      (null nil)
      (hash-table
       (maphash (lambda (k v)
                  (setf (gethash (string k) ht)
                        (if v (string v) :unset)))
                env-spec))
      (list
       (dolist (pair env-spec)
         (setf (gethash (string (car pair)) ht)
               (if (cdr pair) (string (cdr pair)) :unset)))))
    ht))

(defun %make-kpse (exe-name progname
                   &key env isolated-env-p cnf-lines engine mode dpi
                        cwd output-directory record-input record-output)
  (declare (type string exe-name))
  (let* ((env-table (populate-env-table env))
         (short-exe (xbasename exe-name))
         (effective-prog (or progname
                             (let ((ext (find-suffix short-exe)))
                               (if (and ext (string-equal ext "exe"))
                                   (remove-suffix short-exe)
                                   short-exe))))
         (path-env (or (let ((v (gethash "PATH" env-table)))
                         (and (stringp v) v))
                       (sb-ext:posix-getenv "PATH")))
         (tl-root (or (let ((v (gethash "LISPTEX_TEXLIVE_ROOT" env-table)))
                        (and (stringp v) v))
                      (unless isolated-env-p
                        (sb-ext:posix-getenv "LISPTEX_TEXLIVE_ROOT")))))
    (multiple-value-bind (selfloc selfdir selfparent selfgrand wrapper-cnf)
        (resolve-self-dirs exe-name
                           :path-env path-env
                           :texlive-root tl-root
                           :cwd cwd)
      (dolist (pair `(("SELFAUTOLOC" . ,selfloc)
                      ("SELFAUTODIR" . ,selfdir)
                      ("SELFAUTOPARENT" . ,selfparent)
                      ("SELFAUTOGRANDPARENT" . ,selfgrand)
                      ("progname" . ,effective-prog)))
        (unless (nth-value 1 (gethash (car pair) env-table))
          (setf (gethash (car pair) env-table) (cdr pair))))
      (when (and (not isolated-env-p)
                 wrapper-cnf
                 (not (nth-value 1 (gethash "TEXMFCNF" env-table)))
                 (null (sb-ext:posix-getenv "TEXMFCNF")))
        (setf (gethash "TEXMFCNF" env-table) wrapper-cnf))
      (cond
        (engine
         (setf (gethash "engine" env-table) (string engine)))
        ((and (not isolated-env-p)
              (not (nth-value 1 (gethash "engine" env-table)))
              (null (sb-ext:posix-getenv "engine")))
         (cond
           ((member short-exe '("luatex" "dviluatex" "texlua" "lisptex")
                    :test #'string=)
            (setf (gethash "engine" env-table) "luatex"))
           ((member short-exe '("luahbtex" "lualatex")
                    :test #'string=)
            (setf (gethash "engine" env-table) "luahbtex")))))
      (when output-directory
        (setf (gethash "TEXMF_OUTPUT_DIRECTORY" env-table) output-directory))
      (let* ((inst (make-kpse-instance
                    :invocation-name exe-name
                    :invocation-short-name short-exe
                    :program-name effective-prog
                    :env env-table
                    :isolated-env-p (not (null isolated-env-p))
                    :format-states (make-fresh-format-states)
                    :cwd cwd
                    :output-directory (or output-directory
                                          (and (not isolated-env-p)
                                               (sb-ext:posix-getenv
                                                "TEXMF_OUTPUT_DIRECTORY")))
                    :record-input record-input
                    :record-output record-output))
             (dbg (kpse-getenv-nonempty inst "KPATHSEA_DEBUG")))
        (when dbg
          (let ((parsed (ignore-errors (parse-integer dbg :junk-allowed t))))
            (when parsed
              (setf (%kpse-debug inst) parsed))))
        (dolist (line cnf-lines)
          (kpse-apply-cnf-line inst line))
        (when (or mode dpi)
          (kpse-init-prog inst
                          (string-upcase effective-prog)
                          (or dpi 600)
                          mode))
        inst))))

(defun split-optional-progname-and-keys (args)
  (if (and args (not (keywordp (first args))))
      (values (first args) (rest args))
      (values nil args)))

(defun make-kpse (exe-name &rest args)
  (multiple-value-bind (progname keys)
      (split-optional-progname-and-keys args)
    (apply #'%make-kpse exe-name progname keys)))

(defun kpse-new (exe-name &rest args)
  (apply #'make-kpse exe-name args))

(defun kpse-reset-program-name (kpse progname)
  (declare (type kpse-instance kpse)
           (type string progname))
  (unless (string= (%kpse-program-name kpse) progname)
    (setf (%kpse-program-name kpse) progname)
    (kpse-putenv kpse "progname" progname)
    (loop for fstate across (%kpse-format-states kpse)
          for idx fixnum from 0
          for fid = (format-info-id (aref +formats+ idx))
          unless (or (eq fid :cnf) (eq fid :ls-r))
            do (setf (format-state-initialized-p fstate) nil
                     (format-state-path fstate) nil
                     (format-state-cnf-path fstate) nil)))
  kpse)

(defun reset-program-name (progname &optional (kpse (require-default-kpse)))
  (kpse-reset-program-name kpse progname))

(defun set-program-name (exe-name &rest args)
  (multiple-value-bind (progname keys)
      (split-optional-progname-and-keys args)
    (if (and *default-kpse* (null keys))
        (kpse-reset-program-name *default-kpse* (or progname exe-name))
        (setf *default-kpse* (apply #'%make-kpse exe-name progname keys))))
  (values))

(defun apply-cnf-line (line &optional (kpse (require-default-kpse)))
  (kpse-apply-cnf-line kpse line))

(defun parse-fallback-resolutions (kpse env-var)
  (declare (type kpse-instance kpse)
           (type string env-var))
  (let* ((raw (or (kpse-getenv-nonempty kpse env-var)
                  (kpse-getenv-nonempty kpse "TEXSIZES")
                  ""))
         (expanded (expand-default raw ""))
         (sizes nil)
         (prev 0))
    (declare (type fixnum prev))
    (dolist (elt (split-path-elements expanded))
      (when (plusp (length elt))
        (let ((s (ignore-errors (parse-integer elt :junk-allowed t))))
          (when (and s (>= s prev))
            (push s sizes)
            (setf prev s)))))
    (nreverse sizes)))

(defun kpse-init-prog (kpse prefix dpi mode &optional fallback)
  (declare (type kpse-instance kpse)
           (type string prefix)
           (type fixnum dpi))
  (let ((font-var (kpse-getenv-nonempty kpse (concatenate 'string prefix "FONTS")))
        (header-var (kpse-getenv-nonempty kpse (concatenate 'string prefix "HEADERS")))
        (makepk-var (kpse-getenv-nonempty kpse (concatenate 'string prefix "MAKEPK")))
        (size-var (concatenate 'string prefix "SIZES"))
        (states (%kpse-format-states kpse)))
    (when makepk-var
      (dolist (fid '(:pk :bitmap-font))
        (let ((st (aref states (format-info-index (find-format-info fid)))))
          (setf (format-state-program st) makepk-var
                (format-state-program-enabled-p st) t))))
    (when font-var
      (dolist (fid '(:pk :gf :bitmap-font :tfm))
        (let ((st (aref states (format-info-index (find-format-info fid)))))
          (setf (format-state-override-path st) font-var
                (format-state-initialized-p st) nil
                (format-state-path st) nil))))
    (when header-var
      (let ((st (aref states (format-info-index (find-format-info :ps-header)))))
        (setf (format-state-override-path st) header-var
              (format-state-initialized-p st) nil
              (format-state-path st) nil)))
    (setf (%kpse-fallback-resolutions kpse) (parse-fallback-resolutions kpse size-var)
          (%kpse-fallback-font kpse) fallback)
    (kpse-putenv kpse "MAKETEX_BASE_DPI" (prin1-to-string dpi))
    (kpse-putenv kpse "MAKETEX_MODE" (if (and mode (plusp (length mode))) mode "/"))
    (dolist (fid '(:pk :gf))
      (let ((st (aref states (format-info-index (find-format-info fid)))))
        (setf (format-state-initialized-p st) nil
              (format-state-path st) nil))))
  (values))

(defun init-prog (prefix dpi mode &optional fallback (kpse (require-default-kpse)))
  (kpse-init-prog kpse prefix dpi mode fallback))

(defun kpse-find-file (kpse filename &rest args)
  (declare (type kpse-instance kpse)
           (type string filename))
  (let ((finfo (find-format-info :tex))
        (mexist 0))
    (loop for arg in (reverse args)
          do (cond
               ((or (eq arg t) (null arg))
                (setf mexist (if arg 1 0)))
               ((integerp arg)
                (setf mexist arg))
               ((or (stringp arg) (symbolp arg) (format-info-p arg))
                (setf finfo (resolve-format arg :allow-extensions-p nil)))))
    (let ((fid (format-info-id finfo))
          (outdir (%kpse-output-directory kpse)))
      (if (member fid '(:pk :gf :bitmap-font) :test #'eq)
          (let ((dpi (if (integerp mexist) (max 0 mexist) 0)))
            (or (and outdir
                     (not (kpse-absolute-p filename nil))
                     (find-glyph kpse
                                 (concatenate 'string
                                              (string-right-trim "/" outdir)
                                              "/" filename)
                                 dpi finfo))
                (find-glyph kpse filename dpi finfo)))
          (let ((must-p (and (integerp mexist) (> mexist 0))))
            (or (and outdir
                     (not (kpse-absolute-p filename nil))
                     (first (find-file-generic
                             kpse
                             (concatenate 'string
                                          (string-right-trim "/" outdir)
                                          "/" filename)
                             finfo must-p nil)))
                (first (find-file-generic kpse filename finfo must-p nil))))))))

(defun find-file (filename &rest args)
  (apply #'kpse-find-file (require-default-kpse) filename args))

(defun normalize-subdir-option (subdir)
  (cond
    ((null subdir) nil)
    ((stringp subdir) (list subdir))
    ((listp subdir) (remove-if-not #'stringp subdir))
    ((hash-table-p subdir)
     (let ((acc nil))
       (maphash (lambda (k v)
                  (declare (ignore k))
                  (when (stringp v) (push v acc)))
                subdir)
       (nreverse acc)))
    (t nil)))

(defun kpse-lookup-list (kpse filename
                         &key format (dpi 600) debug path all
                              (must-exist nil must-exist-supplied-p)
                              (mustexist nil mustexist-supplied-p)
                              mktexpk mktextex mktexmf mktextfm
                              subdir options)
  (declare (type kpse-instance kpse)
           (type string filename)
           (ignore debug mktexpk mktextex mktexmf mktextfm))
  (when options
    (flet ((opt (k1 &optional k2)
             (cond
               ((hash-table-p options)
                (or (gethash k1 options)
                    (and k2 (gethash k2 options))))
               ((and (listp options) (consp (first options)))
                (or (cdr (assoc k1 options :test #'equal))
                    (and k2 (cdr (assoc k2 options :test #'equal)))))
               ((listp options)
                (or (getf options k1)
                    (and k2 (getf options k2)))))))
      (setf format (or format (opt "format" :format))
            dpi (or (opt "dpi" :dpi) dpi)
            path (or path (opt "path" :path))
            all (or all (opt "all" :all))
            subdir (or subdir (opt "subdir" :subdir)))
      (unless (or must-exist-supplied-p mustexist-supplied-p)
        (setf must-exist (opt "mustexist" :mustexist)))))
  (let* ((must-p (not (null (if mustexist-supplied-p mustexist must-exist))))
         (subdirs (normalize-subdir-option subdir))
         (show-all-p (not (null (or all subdirs))))
         (outdir (%kpse-output-directory kpse))
         (raw-matches
           (if path
               (let* ((clean-path (substitute #\: #\; (string path)))
                      (expanded-path (kpse-expand-path kpse clean-path)))
                 (if (and outdir (not (kpse-absolute-p expanded-path nil)))
                     (let ((pref (concatenate 'string
                                              (string-right-trim "/" outdir)
                                              "/" expanded-path)))
                       (if show-all-p
                           (append (all-path-search kpse pref filename)
                                   (all-path-search kpse expanded-path filename))
                           (let ((h (or (path-search kpse pref filename must-p)
                                        (path-search kpse expanded-path filename must-p))))
                             (if h (list h) nil))))
                     (if show-all-p
                         (all-path-search kpse expanded-path filename)
                         (let ((h (path-search kpse expanded-path filename must-p)))
                           (if h (list h) nil)))))
               (let* ((finfo (if format
                                 (resolve-format format :allow-extensions-p t)
                                 (or (guess-format-from-filename
                                      filename :prefer-other-over-fmt-p t)
                                     (find-format-info :tex))))
                      (fid (format-info-id finfo)))
                 (if (member fid '(:pk :gf :bitmap-font) :test #'eq)
                     (let* ((base (remove-suffix filename))
                            ( file-dpi (extract-dpi-from-name filename))
                            (eff-dpi (if (plusp file-dpi) file-dpi dpi))
                            (hit (find-glyph kpse base eff-dpi finfo)))
                       (if hit (list hit) nil))
                     (find-file-generic kpse filename finfo must-p show-all-p))))))
    (if subdirs
        (subdir-filter subdirs raw-matches)
        raw-matches)))

(defun lookup-list (filename &rest keys)
  (apply #'kpse-lookup-list (require-default-kpse) filename keys))

(defun kpse-lookup (kpse filename &rest keys)
  (let ((matches (if (and (= (length keys) 1)
                          (or (hash-table-p (first keys))
                              (and (listp (first keys))
                                   (not (keywordp (first keys))))))
                     (kpse-lookup-list kpse filename :options (first keys))
                     (apply #'kpse-lookup-list kpse filename keys))))
    (if matches
        (values-list matches)
        nil)))

(defun lookup (filename &rest keys)
  (apply #'kpse-lookup (require-default-kpse) filename keys))

(defun expand-var (src &optional (kpse (require-default-kpse)))
  (kpse-var-expand kpse src))

(defun kpse-expand-var (kpse src)
  (kpse-var-expand kpse src))

(defun expand-braces (path &optional (kpse (require-default-kpse)))
  (kpse-expand-braces kpse path))

(defun expand-path (path &optional (kpse (require-default-kpse)))
  (kpse-expand-path kpse path))

(defun var-value (var &optional (kpse (require-default-kpse)))
  (kpse-var-value kpse var))

(defun var-brace-value (var &optional (kpse (require-default-kpse)))
  (kpse-var-brace-value kpse var))

(defun kpse-show-path (kpse &optional (ftype "tex"))
  (declare (type kpse-instance kpse))
  (init-format kpse (resolve-format ftype :allow-extensions-p t)))

(defun show-path (&optional (ftype "tex") (kpse (require-default-kpse)))
  (kpse-show-path kpse ftype))

(defun kpse-readable-file (kpse name)
  (declare (type kpse-instance kpse)
           (type string name))
  (kpse-readable-file-raw kpse name))

(defun readable-file (name &optional (kpse (require-default-kpse)))
  (kpse-readable-file kpse name))

(defun kpse-in-name-ok (kpse fname)
  (name-ok-p kpse fname "openin_any" "a" :reading nil nil))

(defun kpse-in-name-ok-silent (kpse fname)
  (name-ok-p kpse fname "openin_any" "a" :reading t nil))

(defun kpse-in-name-ok-extended (kpse fname)
  (name-ok-p kpse fname "openin_any" "a" :reading nil t))

(defun kpse-in-name-ok-silent-extended (kpse fname)
  (name-ok-p kpse fname "openin_any" "a" :reading t t))

(defun kpse-out-name-ok (kpse fname)
  (name-ok-p kpse fname "openout_any" "p" :writing nil nil))

(defun kpse-out-name-ok-silent (kpse fname)
  (name-ok-p kpse fname "openout_any" "p" :writing t nil))

(defun kpse-out-name-ok-extended (kpse fname)
  (name-ok-p kpse fname "openout_any" "p" :writing nil t))

(defun kpse-out-name-ok-silent-extended (kpse fname)
  (name-ok-p kpse fname "openout_any" "p" :writing t t))

(defun in-name-ok (fname &optional (kpse (require-default-kpse)))
  (kpse-in-name-ok kpse fname))

(defun in-name-ok-silent (fname &optional (kpse (require-default-kpse)))
  (kpse-in-name-ok-silent kpse fname))

(defun in-name-ok-extended (fname &optional (kpse (require-default-kpse)))
  (kpse-in-name-ok-extended kpse fname))

(defun in-name-ok-silent-extended (fname &optional (kpse (require-default-kpse)))
  (kpse-in-name-ok-silent-extended kpse fname))

(defun out-name-ok (fname &optional (kpse (require-default-kpse)))
  (kpse-out-name-ok kpse fname))

(defun out-name-ok-silent (fname &optional (kpse (require-default-kpse)))
  (kpse-out-name-ok-silent kpse fname))

(defun out-name-ok-extended (fname &optional (kpse (require-default-kpse)))
  (kpse-out-name-ok-extended kpse fname))

(defun out-name-ok-silent-extended (fname &optional (kpse (require-default-kpse)))
  (kpse-out-name-ok-silent-extended kpse fname))

(defun default-texmfcnf ()
  +default-texmfcnf+)

(defun version ()
  +kpathsea-version+)

(defun kpse-record-input-file (kpse name)
  (when (and kpse name (%kpse-record-input kpse))
    (funcall (%kpse-record-input kpse) name))
  (values))

(defun record-input-file (name &optional (kpse *default-kpse*))
  (kpse-record-input-file kpse name))

(defun kpse-record-output-file (kpse name)
  (when (and kpse name (%kpse-record-output kpse))
    (funcall (%kpse-record-output kpse) name))
  (values))

(defun record-output-file (name &optional (kpse *default-kpse*))
  (kpse-record-output-file kpse name))

(defun parse-command-token (cmdline)
  (declare (type string cmdline))
  (let* ((len (length cmdline))
         (i 0))
    (declare (type fixnum len i))
    (loop while (and (< i len) (kpse-space-p (char cmdline i)))
          do (incf i))
    (when (= i len)
      (return-from parse-command-token (values nil :empty)))
    (let ((ch (char cmdline i)))
      (cond
        ((or (char= ch #\") (char= ch #\'))
         (let ((end (position ch cmdline :start (1+ i))))
           (if end
               (values (subseq cmdline (1+ i) end) :ok)
               (values nil :bad-quote))))
        (t
         (let ((end i))
           (declare (type fixnum end))
           (loop while (and (< end len) (not (kpse-space-p (char cmdline end))))
                 do (incf end))
           (let ((tok (subseq cmdline i end)))
             (if (or (position #\" cmdline :start end)
                     (let ((sq (position #\' cmdline :start end)))
                       (and sq (null (position #\' cmdline :start (1+ sq))))))
                 (let ((q1 (count #\" cmdline))
                       (q2 (count #\' cmdline)))
                   (if (or (oddp q1) (oddp q2))
                       (values nil :bad-quote)
                       (values tok :ok)))
                 (values tok :ok)))))))))

(defun kpse-check-permission (kpse cmdline)
  (declare (type kpse-instance kpse)
           (type (or null string) cmdline))
  (when (or (null cmdline) (zerop (length cmdline)))
    (return-from kpse-check-permission
      (values nil "no command name given")))
  (let* ((se (or (kpse-var-value kpse "shell_escape") "f"))
         (c0 (if (plusp (length se)) (char se 0) #\f)))
    (cond
      ((or (char= c0 #\t) (char= c0 #\y) (char= c0 #\1))
       (values t cmdline))
      ((char= c0 #\p)
       (multiple-value-bind (prog status)
           (parse-command-token cmdline)
         (cond
           ((eq status :bad-quote)
            (values nil "bad command line quoting"))
           ((null prog)
            (values nil "no command name given"))
           (t
            (let* ((base (xbasename prog))
                   (allowed-raw (or (kpse-var-value kpse "shell_escape_commands") ""))
                   (allowed (remove ""
                                    (mapcar (lambda (s)
                                              (string-trim '(#\Space #\Tab) s))
                                            (split-simple allowed-raw
                                                          (lambda (c) (char= c #\,))))
                                    :test #'string=)))
              (if (and (string= base prog)
                       (member base allowed :test #'string=))
                  (values t cmdline)
                  (values nil "specific command execution disabled")))))))
      (t
       (values nil "all command execution is disabled")))))

(defun check-permission (cmdline &optional (kpse (require-default-kpse)))
  (kpse-check-permission kpse cmdline))

(defun kpse-find-module-aux (kpse module-name fmt)
  (declare (type kpse-instance kpse)
           (type string module-name))
  (let ((slashed (substitute #\/ #\. module-name)))
    (or (kpse-find-file kpse slashed fmt nil)
        (kpse-find-file kpse module-name fmt nil))))

(defun kpse-find-lua-module (kpse module-name)
  (kpse-find-module-aux kpse module-name :lua))

(defun find-lua-module (module-name &optional (kpse (require-default-kpse)))
  (kpse-find-lua-module kpse module-name))

(defun kpse-find-clua-module (kpse module-name)
  (kpse-find-module-aux kpse module-name :clua))

(defun find-clua-module (module-name &optional (kpse (require-default-kpse)))
  (kpse-find-clua-module kpse module-name))
