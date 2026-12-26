(in-package :lisptex.synctex.tests)

(define-test synctex)

(defmacro with-temp-dir ((var) &body body)
  `(let* ((base (string-right-trim
                 "/" (uiop:native-namestring (truename (uiop:temporary-directory)))))
          (,var (sb-posix:mkdtemp (concatenate 'string base "/lisptex-synctex-XXXXXX"))))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree (uiop:ensure-directory-pathname ,var)
                                   :validate t :if-does-not-exist :ignore))))

(defun read-file-latin1 (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      (sb-ext:octets-to-string octets :external-format :latin-1))))

(defun read-gzip-latin1 (path)
  (sb-ext:octets-to-string (sy:read-gzip-octets path) :external-format :latin-1))

(define-test pdf-compressed-sheet-and-records
  :parent synctex
  (with-temp-dir (dir)
    (let* ((host (make-instance 'sy:simple-host
                                :output-mode :pdf
                                :page-height 52166656
                                :job-name "main"
                                :full-log-name "main.log"
                                :current-input-name (concatenate 'string dir "/./main.tex")
                                :work-directory dir
                                :pos-h 4736287
                                :pos-v 47430369))
           (ctx (sy:make-synctex-context host :option 1)))
      (sy:synctex-start-input ctx)
      (is = 1 (sy:host-current-tag host))
      (is = 1 (sy:host-synctex-value host))
      (sy:synctex-sheet ctx 1000)
      (let ((vbox (nd:new-node nd:+vlist+))
            (hbox (nd:new-node nd:+hlist+))
            (void-h (nd:new-node nd:+hlist+))
            (void-v (nd:new-node nd:+vlist+))
            (kern (nd:new-kern 65536 1))
            (glue (nd:new-glue (nd:new-spec)))
            (rule (nd:new-rule))
            (math (nd:new-math 0 0)))
        (setf (nd:box-width vbox) 1000 (nd:box-height vbox) 2000 (nd:box-depth vbox) 300
              (nd:box-width hbox) 4000 (nd:box-height hbox) 500 (nd:box-depth hbox) 100
              (nd:box-width void-h) 10 (nd:box-height void-h) 20 (nd:box-depth void-h) 30
              (nd:box-width void-v) 11 (nd:box-height void-v) 21 (nd:box-depth void-v) 31
              (nd:rule-width rule) 700 (nd:rule-height rule) 800 (nd:rule-depth rule) 0)
        (nd:set-node-synctex vbox 1 10)
        (nd:set-node-synctex hbox 1 11)
        (nd:set-node-synctex void-h 1 12)
        (nd:set-node-synctex void-v 1 13)
        (nd:set-node-synctex kern 1 14)
        (nd:set-node-synctex glue 1 15)
        (nd:set-node-synctex rule 1 16)
        (nd:set-node-synctex math 1 17)
        (sy:synctex-vlist ctx vbox)
        (sy:synctex-hlist ctx hbox)
        (sy:synctex-current ctx)
        (sy:synctex-kern ctx kern hbox)
        (sy:synctex-void-hlist ctx void-h hbox)
        (sy:synctex-void-vlist ctx void-v hbox)
        (sy:synctex-math ctx math hbox)
        (sy:synctex-horizontal-rule-or-glue ctx glue hbox)
        (sy:synctex-horizontal-rule-or-glue ctx rule hbox)
        (sy:synctex-tsilh ctx hbox)
        (sy:synctex-tsilv ctx vbox))
      (incf (sy:host-total-pages host))
      (sy:synctex-teehs ctx)
      (sy:synctex-terminate ctx t)
      (is equal (format nil "SyncTeX written on main.synctex.gz.~%")
          (sy:simple-host-stdout host))
      (is equal "" (sy:simple-host-stderr host))
      (let ((gz-path (concatenate 'string dir "/main.synctex.gz"))
            (busy-path (concatenate 'string dir "/main.synctex(busy)")))
        (true (probe-file gz-path))
        (false (probe-file busy-path))
        (let ((text (read-gzip-latin1 gz-path)))
          (true (search "SyncTeX Version:1" text))
          (true (search "Output:pdf" text))
          (true (search "X Offset:0" text))
          (true (search "{1" text))
          (true (search "[1,10:4736287,4736287:1000,2000,300" text))
          (true (search "(1,11:4736287,4736287:4000,500,100" text))
          (true (search "x1,11:4736287,4736287" text))
          (true (search "k1,14:4736287,4736287:65536" text))
          (true (search "h1,12:4736287,4736287:10,20,30" text))
          (true (search "v1,13:4736287,4736287:11,21,31" text))
          (true (search "$1,17:4736287,4736287" text))
          (true (search "g1,15:4736287,4736287" text))
          (true (search "r1,16:4736287,4736287:700,800,0" text))
          (true (search "}1" text))
          (true (search "Postamble:" text))
          (true (search "Post scriptum:" text)))))))

(define-test dvi-uncompressed-magnification-and-offsets
  :parent synctex
  (with-temp-dir (dir)
    (let* ((host (make-instance 'sy:simple-host
                                :output-mode :dvi
                                :page-height 10000000
                                :job-name "doc"
                                :full-log-name "doc.log"
                                :current-input-name (concatenate 'string dir "/./doc.tex")
                                :work-directory dir
                                :pos-h 4736287
                                :pos-v 5263713))
           (ctx (sy:make-synctex-context host :option -1)))
      (sy:synctex-start-input ctx)
      (is = -1 (sy:host-synctex-value host))
      (sy:synctex-sheet ctx 1200)
      (let ((hbox (nd:new-node nd:+hlist+)))
        (nd:set-node-synctex hbox 1 3)
        (sy:synctex-hlist ctx hbox)
        (sy:synctex-tsilh ctx hbox))
      (incf (sy:host-total-pages host))
      (sy:synctex-teehs ctx)
      (sy:synctex-terminate ctx t)
      (is equal (format nil "SyncTeX written on doc.synctex.~%")
          (sy:simple-host-stdout host))
      (let ((text (read-file-latin1 (concatenate 'string dir "/doc.synctex"))))
        (true (search "Output:dvi" text))
        (true (search "Magnification:1200" text))
        (true (search "X Offset:4736287" text))
        (true (search "Y Offset:4736287" text))
        (true (search "(1,3:0,0:0,0,0" text))))))

(define-test disabled-cli-option-warns-once
  :parent synctex
  (with-temp-dir (dir)
    (let* ((host (make-instance 'sy:simple-host
                                :work-directory dir
                                :current-input-name (concatenate 'string dir "/./main.tex")))
           (ctx (sy:make-synctex-context host :option 0)))
      (sy:synctex-start-input ctx)
      (is = 0 (sy:host-current-tag host))
      (setf (sy:host-synctex-value host) 1)
      (sy:synctex-sheet ctx 1000)
      (sy:synctex-sheet ctx 1000)
      (sy:synctex-terminate ctx t)
      (let ((out (sy:simple-host-stdout host)))
        (true (search "-synctex=0" out))
        (is = 1 (loop with pos = 0
                      for found = (search "-synctex=0" out :start2 pos)
                      while found count t do (setf pos (+ found 10)))))
      (false (probe-file (concatenate 'string dir "/texput.synctex.gz"))))))

(define-test output-directory-and-quoted-names
  :parent synctex
  (with-temp-dir (dir)
    (let ((out-dir (concatenate 'string dir "/sub")))
      (ensure-directories-exist (uiop:ensure-directory-pathname out-dir))
      (let* ((host (make-instance 'sy:simple-host
                                  :job-name "\"my doc\""
                                  :full-log-name "sub/my doc.log"
                                  :output-directory "sub"
                                  :current-input-name (concatenate 'string dir "/./my doc.tex")
                                  :work-directory dir))
             (ctx (sy:make-synctex-context host :option 1)))
        (sy:synctex-start-input ctx)
        (sy:synctex-sheet ctx 1000)
        (let ((hbox (nd:new-node nd:+hlist+)))
          (nd:set-node-synctex hbox 1 1)
          (sy:synctex-hlist ctx hbox)
          (sy:synctex-tsilh ctx hbox))
        (incf (sy:host-total-pages host))
        (sy:synctex-teehs ctx)
        (sy:synctex-terminate ctx t)
        (is equal (format nil "SyncTeX written on \"my doc.synctex.gz\"~%")
            (sy:simple-host-stdout host))
        (true (probe-file (concatenate 'string out-dir "/my doc.synctex.gz")))))))

(define-test lua-synctex-modes-and-forced-fields
  :parent synctex
  (let* ((host (make-instance 'sy:simple-host :current-tag 3 :current-line 17 :synctex-value 0))
         (ctx (sy:make-synctex-context host)))
    (let ((g (nd:new-glyph 1 65))
          (k (nd:new-kern 100 0))
          (gl (nd:new-glue (nd:new-spec))))
      (sy:synctex-tag-glyph ctx g)
      (sy:synctex-tag-new-node ctx k nd:+kern+ 0)
      (sy:synctex-tag-new-node ctx gl nd:+glue+ 0)
      (is = 0 (nd:node-synctex-tag g))
      (is = 0 (nd:node-synctex-tag k))
      (is = 0 (nd:node-synctex-tag gl)))
    (sy:synctex-set-mode ctx 2)
    (sy:synctex-set-line ctx 99)
    (let ((g (nd:new-glyph 1 65))
          (k (nd:new-kern 100 0)))
      (sy:synctex-tag-glyph ctx g)
      (sy:synctex-tag-new-node ctx k nd:+kern+ 0)
      (is = 3 (nd:node-synctex-tag g))
      (is = 99 (nd:node-synctex-line g))
      (is = 3 (nd:node-synctex-tag k))
      (is = 99 (nd:node-synctex-line k)))
    (sy:synctex-force-tag ctx 42)
    (sy:synctex-force-line ctx 77)
    (is = 3 (sy:synctex-get-tag ctx))
    (is = 99 (sy:synctex-get-line ctx))
    (let ((g (nd:new-glyph 1 66)))
      (sy:synctex-tag-glyph ctx g)
      (is = 42 (nd:node-synctex-tag g))
      (is = 77 (nd:node-synctex-line g)))
    (sy:synctex-set-mode ctx 4)
    (let ((g (nd:new-glyph 1 67))
          (gl (nd:new-glue (nd:new-spec))))
      (sy:synctex-tag-glyph ctx g)
      (sy:synctex-tag-new-node ctx gl nd:+glue+ 0)
      (is = 42 (nd:node-synctex-tag g))
      (is = 0 (nd:node-synctex-tag gl)))))

(define-test char-and-unknown-records-and-v-compression
  :parent synctex
  (with-temp-dir (dir)
    (let* ((host (make-instance 'sy:simple-host
                                :output-mode :pdf
                                :page-height 1000
                                :job-name "comp"
                                :full-log-name "comp.log"
                                :current-input-name (concatenate 'string dir "/./comp.tex")
                                :work-directory dir
                                :pos-h 100
                                :pos-v 200))
           (ctx (sy:make-synctex-context host :option -8)))
      (sy:synctex-start-input ctx)
      (is = -7 (sy:host-synctex-value host))
      (sy:synctex-sheet ctx 1000)
      (let ((hbox (nd:new-node nd:+hlist+))
            (g (nd:new-glyph 1 65))
            (pen (nd:new-penalty 50)))
        (nd:set-node-synctex hbox 1 5)
        (sy:synctex-hlist ctx hbox)
        (sy:synctex-char ctx g hbox)
        (sy:synctex-node ctx pen hbox)
        (sy:synctex-tsilh ctx hbox))
      (incf (sy:host-total-pages host))
      (sy:synctex-teehs ctx)
      (sy:synctex-terminate ctx t)
      (let ((text (read-file-latin1 (concatenate 'string dir "/comp.synctex"))))
        (true (search "SyncTeX Version:8" text))
        (true (search "(1,5:100,800:0,0,0" text))
        (true (search "c100,=" text))
        (true (search "?100,=:14,0" text))))))
