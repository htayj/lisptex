(in-package #:lisptex.kpse)

(defparameter +kpathsea-version+ "kpathsea version 6.4.1")

(defparameter +default-texmfcnf+
  "{$SELFAUTOLOC,$SELFAUTOLOC/share/texmf-local/web2c,$SELFAUTOLOC/share/texmf-dist/web2c,$SELFAUTOLOC/share/texmf/web2c,$SELFAUTOLOC/texmf-local/web2c,$SELFAUTOLOC/texmf-dist/web2c,$SELFAUTOLOC/texmf/web2c,$SELFAUTODIR,$SELFAUTODIR/share/texmf-local/web2c,$SELFAUTODIR/share/texmf-dist/web2c,$SELFAUTODIR/share/texmf/web2c,$SELFAUTODIR/texmf-local/web2c,$SELFAUTODIR/texmf-dist/web2c,$SELFAUTODIR/texmf/web2c,$SELFAUTOGRANDPARENT/texmf-local/web2c,$SELFAUTOPARENT,$SELFAUTOPARENT/share/texmf-local/web2c,$SELFAUTOPARENT/share/texmf-dist/web2c,$SELFAUTOPARENT/share/texmf/web2c,$SELFAUTOPARENT/texmf-local/web2c,$SELFAUTOPARENT/texmf-dist/web2c,$SELFAUTOPARENT/texmf/web2c}")

(define-condition kpse-error (simple-error) ())

(defun kpse-fail (control &rest args)
  (error 'kpse-error
         :format-control control
         :format-arguments args))

(defstruct (format-info (:copier nil))
  (index 0 :type fixnum :read-only t)
  (id :tex :type keyword :read-only t)
  (name "" :type string :read-only t)
  (abbreviations nil :type list :read-only t)
  (keyword-aliases nil :type list :read-only t)
  (variables nil :type (or list keyword) :read-only t)
  (suffixes nil :type list :read-only t)
  (alt-suffixes nil :type list :read-only t)
  (suffix-search-only-p nil :type boolean :read-only t)
  (default-path "/nonesuch" :type (or string keyword) :read-only t)
  (binmode-p nil :type boolean :read-only t)
  (program nil :type (or null string) :read-only t))

(defstruct (format-state (:copier nil))
  (initialized-p nil :type boolean)
  (path nil :type (or null string))
  (raw-path nil :type (or null string))
  (path-source nil :type (or null string))
  (cnf-path nil :type (or null string))
  (client-path nil :type (or null string))
  (override-path nil :type (or null string))
  (program nil :type (or null string))
  (program-enabled-p nil :type boolean)
  (program-enable-level 0 :type fixnum)
  (typed-p nil :type boolean))

(defstruct (dir-node (:copier nil))
  (dir "" :type string)
  (moved-p nil :type boolean)
  (next nil :type (or null dir-node)))

(defstruct (dir-list-box (:copier nil))
  (head nil :type (or null dir-node))
  (tail nil :type (or null dir-node)))

(defstruct (kpse-instance
            (:copier nil)
            (:conc-name %kpse-))
  (invocation-name "luatex" :type string)
  (invocation-short-name "luatex" :type string)
  (program-name "luatex" :type string)
  (env (make-hash-table :test #'equal) :type hash-table)
  (isolated-env-p nil :type boolean)
  (cnf-hash nil :type (or null hash-table))
  (doing-cnf-init-p nil :type boolean)
  (followup-search-p nil :type boolean)
  (log-opened-p nil :type boolean)
  (db nil :type (or null hash-table))
  (alias-db nil :type (or null hash-table))
  (db-dir-list nil :type list)
  (db-initialized-p nil :type boolean)
  (fontmap nil :type (or null hash-table))
  (fontmap-initialized-p nil :type boolean)
  (dir-cache (make-hash-table :test #'equal) :type hash-table)
  (link-table (make-hash-table :test #'equal) :type hash-table)
  (expanding-vars nil :type list)
  (format-states #() :type simple-vector)
  (fallback-font nil :type (or null string))
  (fallback-resolutions nil :type list)
  (debug 0 :type fixnum)
  (cwd nil :type (or null string))
  (output-directory nil :type (or null string))
  (record-input nil :type (or null function))
  (record-output nil :type (or null function)))

(defun kpse-program-name (kpse)
  (declare (type kpse-instance kpse))
  (%kpse-program-name kpse))

(defun kpse-invocation-name (kpse)
  (declare (type kpse-instance kpse))
  (%kpse-invocation-name kpse))

(defun kpse-invocation-short-name (kpse)
  (declare (type kpse-instance kpse))
  (%kpse-invocation-short-name kpse))

(defvar *default-kpse* nil)

(defun require-default-kpse ()
  (or *default-kpse*
      (kpse-fail "Please call kpse.set_program_name() before using the library")))
