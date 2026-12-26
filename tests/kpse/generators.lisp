(in-package #:lisptex.kpse.tests)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct ve-lit
    (token "a" :type string))

  (defstruct ve-dollar
    (var "V0" :type string))

  (defstruct ve-brace-var
    (var "V0" :type string))

  (defstruct ve-tilde
    (db-only-p nil :type boolean))

  (defstruct ve-brace
    (sep "," :type string)
    (alts nil :type list))

  (defstruct ve-cat
    (parts nil :type list))

  (defstruct ve-path
    (sep ":" :type string)
    (elements nil :type list))

  (defstruct cnf-assign
    (var "V0" :type string)
    (prog nil)
    (value nil)
    (equals-p t :type boolean)
    (semi-p nil :type boolean)
    (comment nil)
    (split-p nil :type boolean))

  (defstruct cnf-scenario
    (progname "luatex" :type string)
    (files nil :type list)
    (env-bindings nil :type list)
    (home "/home/texuser" :type string)
    (query-var "V0" :type string)
    (query-expr nil))

  (defstruct vfs-dir
    (name "sub" :type string)
    (hidden-p nil :type boolean)
    (files nil :type list)
    (subdirs nil :type list))

  (defstruct vfs-tree-spec
    (root nil)
    (db-only-p nil :type boolean)
    (build-ls-r-p t :type boolean)
    (unindexed-files nil :type list)
    (aliases nil :type list))

  (defstruct vfs-scenario
    (trees nil :type list)
    (recursive-p t :type boolean)
    (target-file "pkg.tex" :type string)
    (must-exist-p nil :type boolean)
    (all-p nil :type boolean)
    (casefold-p nil :type boolean)
    (upcase-query-p nil :type boolean))

  (defstruct tl-oracle-query
    (bucket-idx 0 :type fixnum)
    (file-idx 0 :type fixnum)
    (progname "lualatex" :type string)
    (engine "luatex" :type string)
    (strip-suffix-p nil :type boolean)
    (all-p nil :type boolean)
    (must-exist-p nil :type boolean)
    (use-subdir-p nil :type boolean)))

(def-generator gen-bool ()
  (generator (or nil t)))

(def-generator gen-safe-token ()
  (generator (or "a" "b" "tex" "fonts" "/dir" "sub_1" "cm" "x%y")))

(def-generator gen-var-name ()
  (generator (or "V0" "V1" "V2" "V3" "UNDEF_KPSE_VAR")))

(def-generator pure-brace-tree (depth)
  (if (<= depth 0)
      (generator (struct ve-lit :token (gen-safe-token)))
      (generator
       (or (struct ve-lit :token (gen-safe-token))
           (struct ve-brace
                   :sep (or "," ":")
                   :alts (list (pure-brace-tree (1- depth))
                               :min-length 1 :max-length 3))
           (struct ve-cat
                   :parts (list (pure-brace-tree (1- depth))
                                :min-length 1 :max-length 3))))))

(def-generator dag-expr-tree (min-var-idx depth)
  (let ((var-choices
          (loop for i from min-var-idx to 4
                collect (format nil "V~D" i))))
    (if (<= depth 0)
        (if var-choices
            (generator
             (or (struct ve-lit :token (gen-safe-token))
                 (struct ve-tilde :db-only-p (gen-bool))
                 (struct ve-dollar :var (or "UNDEF_KPSE_VAR" "V4"))
                 (struct ve-brace-var :var (or "UNDEF_KPSE_VAR" "V4" ""))))
            (generator
             (or (struct ve-lit :token (gen-safe-token))
                 (struct ve-tilde :db-only-p (gen-bool))
                 (struct ve-dollar :var "UNDEF_KPSE_VAR")
                 (struct ve-brace-var :var (or "UNDEF_KPSE_VAR" "")))))
        (let ((picked-var (if var-choices
                              (first var-choices)
                              "UNDEF_KPSE_VAR"))
              (last-var (if var-choices
                            (car (last var-choices))
                            "UNDEF_KPSE_VAR")))
          (generator
           (or (struct ve-lit :token (gen-safe-token))
               (struct ve-tilde :db-only-p (gen-bool))
               (struct ve-dollar :var (or picked-var last-var "UNDEF_KPSE_VAR"))
               (struct ve-brace-var :var (or picked-var last-var "UNDEF_KPSE_VAR" ""))
               (struct ve-brace
                       :sep (or "," ":")
                       :alts (list (dag-expr-tree min-var-idx (1- depth))
                                   :min-length 1 :max-length 3))
               (struct ve-cat
                       :parts (list (dag-expr-tree min-var-idx (1- depth))
                                    :min-length 1 :max-length 3))
               (struct ve-path
                       :sep (or ":" ";")
                       :elements (list (dag-expr-tree min-var-idx (1- depth))
                                       :min-length 1 :max-length 3))))))))

(def-generator gen-cnf-assign-for (var-idx)
  (let ((vname (format nil "V~D" var-idx)))
    (generator
     (struct cnf-assign
             :var vname
             :prog (or nil "luatex" "lualatex" "pdftex")
             :value (dag-expr-tree (1+ var-idx) 1)
             :equals-p (gen-bool)
             :semi-p (gen-bool)
             :comment (or nil "% trailing comment" "# hash comment")
             :split-p (gen-bool)))))

(def-generator gen-cnf-file ()
  (generator
   (tuple (gen-cnf-assign-for 0)
          (gen-cnf-assign-for 1)
          (gen-cnf-assign-for 2)
          (gen-cnf-assign-for 3)
          (gen-cnf-assign-for 4))))

(def-generator gen-env-binding ()
  (generator
   (tuple (or "V0" "V1" "V2" "V3" "V4")
          (or nil "luatex" "lualatex")
          (dag-expr-tree 5 1))))

(def-generator gen-cnf-scenario ()
  (generator
   (struct cnf-scenario
           :progname (or "luatex" "lualatex" "pdftex")
           :files (list (gen-cnf-file) :min-length 1 :max-length 3)
           :env-bindings (list (gen-env-binding) :min-length 0 :max-length 3)
           :home (or "/home/texuser" "/opt/tl/" "/")
           :query-var (or "V0" "V1" "V2" "V3" "V4" "UNDEF_KPSE_VAR")
           :query-expr (dag-expr-tree 0 2))))

(def-generator gen-vfs-filename ()
  (generator (or "pkg.tex" "style.sty" "font.tfm" "script.lua" "Readme.TEX" "extra.def")))

(def-generator gen-vfs-dir (depth)
  (if (<= depth 0)
      (generator
       (struct vfs-dir
               :name (or "base" "latex" "luatex" "generic" "cm")
               :hidden-p (or nil nil nil t)
               :files (list (gen-vfs-filename) :min-length 0 :max-length 3)
               :subdirs nil))
      (generator
       (struct vfs-dir
               :name (or "tex" "fonts" "latex" "luatex" "public")
               :hidden-p (or nil nil nil t)
               :files (list (gen-vfs-filename) :min-length 0 :max-length 2)
               :subdirs (list (gen-vfs-dir (1- depth)) :min-length 0 :max-length 2)))))

(def-generator gen-vfs-tree-spec ()
  (generator
   (struct vfs-tree-spec
           :root (gen-vfs-dir 2)
           :db-only-p (gen-bool)
           :build-ls-r-p (gen-bool)
           :unindexed-files (list (or "late.tex" "fresh.sty") :min-length 0 :max-length 2)
           :aliases (list (tuple (or "pkg.tex" "style.sty")
                                 (or "pkg-alias.tex" "short.sty"))
                          :min-length 0 :max-length 2))))

(def-generator gen-vfs-scenario ()
  (generator
   (struct vfs-scenario
           :trees (list (gen-vfs-tree-spec) :min-length 1 :max-length 3)
           :recursive-p (gen-bool)
           :target-file (or "pkg.tex" "style.sty" "late.tex" "pkg-alias.tex" "Readme.TEX")
           :must-exist-p (gen-bool)
           :all-p (gen-bool)
           :casefold-p (gen-bool)
           :upcase-query-p (gen-bool))))

(defun render-var-expr (node)
  (etypecase node
    (string node)
    (null "")
    (ve-lit (ve-lit-token node))
    (ve-dollar (concatenate 'string "$" (ve-dollar-var node)))
    (ve-brace-var (concatenate 'string "${" (ve-brace-var-var node) "}"))
    (ve-tilde (if (ve-tilde-db-only-p node) "!!~/texmf" "~/texmf"))
    (ve-brace
     (with-output-to-string (out)
       (write-char #\{ out)
       (loop for (alt . rest) on (ve-brace-alts node)
             do (write-string (render-var-expr alt) out)
                (when rest
                  (write-string (ve-brace-sep node) out)))
       (write-char #\} out)))
    (ve-cat
     (with-output-to-string (out)
       (dolist (part (ve-cat-parts node))
         (write-string (render-var-expr part) out))))
    (ve-path
     (with-output-to-string (out)
       (loop for (elt . rest) on (ve-path-elements node)
             do (write-string (render-var-expr elt) out)
                (when rest
                  (write-string (ve-path-sep node) out)))))))

(defun eval-pure-brace-list (node)
  (etypecase node
    (ve-lit (list (ve-lit-token node)))
    (ve-brace
     (if (null (ve-brace-alts node))
         (list "")
         (loop for alt in (ve-brace-alts node)
               nconc (eval-pure-brace-list alt))))
    (ve-cat
     (let ((acc (list "")))
       (dolist (part (ve-cat-parts node) acc)
         (let ((more (eval-pure-brace-list part))
               (next nil))
           (dolist (m more)
             (dolist (a acc)
               (push (concatenate 'string a m) next)))
           (setf acc (nreverse next))))))))

(defun render-cnf-assign (stmt)
  (let* ((raw-val (let ((s (render-var-expr (cnf-assign-value stmt))))
                    (if (zerop (length s)) "empty_fallback" s)))
         (val (if (cnf-assign-semi-p stmt)
                  (substitute #\; #\: raw-val)
                  raw-val))
         (val-body (if (and (cnf-assign-split-p stmt) (> (length val) 2))
                       (let ((mid (floor (length val) 2)))
                         (format nil "~A\\~%~A"
                                 (subseq val 0 mid)
                                 (subseq val mid)))
                       val))
         (lhs (if (cnf-assign-prog stmt)
                  (format nil "~A.~A" (cnf-assign-var stmt) (cnf-assign-prog stmt))
                  (cnf-assign-var stmt)))
         (sep (if (and (not (cnf-assign-equals-p stmt))
                       (char/= (char val-body 0) #\.)
                       (char/= (char val-body 0) #\=))
                  " "
                  " = ")))
    (format nil "~A~A~A~@[  ~A~]~%"
            lhs sep val-body (cnf-assign-comment stmt))))

(defun render-cnf-file (stmts)
  (with-output-to-string (out)
    (format out "% synthetic texmf.cnf~%")
    (dolist (s stmts)
      (write-string (render-cnf-assign s) out))))

(defun call-with-temp-dir (fn)
  (let* ((template (format nil "~Alisptex-kpse-XXXXXX"
                           (namestring (uiop:temporary-directory))))
         (dir (sb-posix:mkdtemp template)))
    (unwind-protect
         (funcall fn dir)
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir)
                                  :validate t
                                  :if-does-not-exist :ignore))))

(defmacro with-temp-dir ((var) &body body)
  `(call-with-temp-dir (lambda (,var) ,@body)))

(defun write-string-to-file (path content)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create
                            :external-format :utf-8)
    (write-string content out))
  path)

(defun materialize-vfs-dir (parent-dir vdir)
  (let* ((dir-name (if (vfs-dir-hidden-p vdir)
                       (concatenate 'string "." (vfs-dir-name vdir))
                       (vfs-dir-name vdir)))
         (full-dir (format nil "~A/~A" (string-right-trim "/" parent-dir) dir-name)))
    (ensure-directories-exist (format nil "~A/" full-dir))
    (dolist (fname (remove-duplicates (vfs-dir-files vdir) :test #'string=))
      (write-string-to-file (format nil "~A/~A" full-dir fname) "content"))
    (let ((seen (make-hash-table :test #'equal)))
      (dolist (sub (vfs-dir-subdirs vdir))
        (let ((sub-key (if (vfs-dir-hidden-p sub)
                           (concatenate 'string "." (vfs-dir-name sub))
                           (vfs-dir-name sub))))
          (unless (gethash sub-key seen)
            (setf (gethash sub-key seen) t)
            (materialize-vfs-dir full-dir sub)))))
    full-dir))

(defun build-ls-r-for-root (root-dir)
  (let ((lines (list "% ls-R -- filename database for kpathsea." "")))
    (labels ((walk (rel-dir abs-dir)
               (push (format nil "~A:" rel-dir) lines)
               (let ((entries nil)
                     (subdirs nil)
                     (dp (sb-posix:opendir abs-dir)))
                 (unwind-protect
                      (loop for ent = (sb-posix:readdir dp)
                            until (sb-alien:null-alien ent)
                            for name = (sb-posix:dirent-name ent)
                            unless (or (string= name ".") (string= name ".."))
                              do (push name entries)
                                 (let* ((child-abs (format nil "~A/~A" abs-dir name))
                                        (st (handler-case (sb-posix:stat child-abs)
                                             (sb-posix:syscall-error () nil))))
                                   (when (and st
                                              (sb-posix:s-isdir (sb-posix:stat-mode st))
                                              (char/= (char name 0) #\.))
                                     (push (cons (format nil "~A/~A" rel-dir name)
                                                 child-abs)
                                           subdirs))))
                   (sb-posix:closedir dp))
                 (dolist (e (sort entries #'string<))
                   (push e lines))
                 (push "" lines)
                 (dolist (sd (sort subdirs #'string< :key #'car))
                   (walk (car sd) (cdr sd))))))
      (walk "." (string-right-trim "/" root-dir))
      (write-string-to-file
       (format nil "~A/ls-R" (string-right-trim "/" root-dir))
       (format nil "~{~A~%~}" (nreverse lines))))))

(defparameter *texlive-corpus-cache* nil)

(defun texlive-sample-buckets ()
  (or *texlive-corpus-cache*
      (let* ((kpse (make-kpse "luatex" "lualatex" :engine "luatex"))
             (ls-r-paths (kpse-lookup-list kpse "ls-R" :format "ls-R" :all t))
             (buckets (make-hash-table :test #'equal))
             (specs '(("tex" ".tex" ".sty" ".cls" ".def" ".fd" ".clo")
                      ("tfm" ".tfm")
                      ("vf" ".vf")
                      ("fmt" ".fmt")
                      ("lua" ".lua" ".luatex" ".tlu" ".texlua")
                      ("opentype fonts" ".otf" ".OTF")
                      ("truetype fonts" ".ttf" ".TTF")
                      ("type1 fonts" ".pfa" ".pfb")
                      ("enc files" ".enc")
                      ("map" ".map")
                      ("afm" ".afm")
                      ("bib" ".bib")
                      ("bst" ".bst")
                      ("mf" ".mf")
                      ("mp" ".mp")
                      ("ist" ".ist")
                      ("TeX system sources" ".dtx" ".ins")
                      ("texmfscripts" nil))))
        (dolist (ls-r ls-r-paths)
          (when (and ls-r (probe-file ls-r))
            (let* ((top (subseq ls-r 0 (- (length ls-r) 4)))
                   (entries (parse-ls-r-file ls-r)))
              (declare (ignore top))
              (maphash
               (lambda (basename dirs)
                 (dolist (dir dirs)
                   (cond
                     ((search "/scripts/" dir)
                      (push (cons basename dir) (gethash "texmfscripts" buckets)))
                     (t
                      (dolist (spec specs)
                        (let ((fmt (first spec))
                              (exts (rest spec)))
                          (when (and (not (equal fmt "texmfscripts"))
                                     (some (lambda (ext)
                                             (and ext
                                                  (>= (length basename) (length ext))
                                                  (string= basename ext
                                                           :start1 (- (length basename)
                                                                      (length ext)))))
                                           exts))
                            (when (or (not (equal fmt "tex"))
                                      (search "/tex/" dir))
                              (push (cons basename dir) (gethash fmt buckets))))))))))
               entries))))
        (let ((result nil))
          (dolist (spec specs)
            (let* ((fmt (first spec))
                   (items (coerce (nreverse (gethash fmt buckets)) 'vector)))
              (when (plusp (length items))
                (push (cons fmt items) result))))
          (setf *texlive-corpus-cache* (coerce (nreverse result) 'vector))))))

(def-generator gen-tl-oracle-query ()
  (generator
   (struct tl-oracle-query
           :bucket-idx (integer 0 100)
           :file-idx (integer 0 10000)
           :progname (or "luatex" "lualatex" "pdftex" "kpsewhich")
           :engine (or "luatex" "luahbtex" "/")
           :strip-suffix-p (gen-bool)
           :all-p (gen-bool)
           :must-exist-p (gen-bool)
           :use-subdir-p (gen-bool))))
