(in-package :lisptex.synctex)

(defparameter *synctex-suffix* ".synctex")
(defparameter *synctex-suffix-gz* ".gz")
(defparameter *synctex-suffix-busy* "(busy)")

(defun absolute-path-p (path)
  (and (plusp (length path)) (char= #\/ (char path 0))))

(defun resolve-path (ctx path)
  (let ((work (host-work-directory (ctx-host ctx))))
    (if (or (null work) (absolute-path-p path))
        path
        (concatenate 'string (string-right-trim "/" work) "/" path))))

(declaim (inline no-gz-aux-name-p with-forms-p h-compress-p should-compress-v-p unit-div))

(defun no-gz-aux-name-p (ctx)
  (or (ctx-no-gz-p ctx) (not (zerop (logand (ctx-options ctx) 2)))))

(defun with-forms-p (ctx)
  (not (zerop (logand (ctx-options ctx) 4))))

(defun h-compress-p (ctx)
  (not (zerop (logand (ctx-options ctx) 8))))

(defun should-compress-v-p (ctx)
  (and (h-compress-p ctx) (= (ctx-lastv ctx) (ctx-curv ctx))))

(defun unit-div (ctx value)
  (let ((unit (ctx-unit ctx)))
    (if (= unit 1) value (truncate value unit))))

(defun cur-h (ctx)
  (let* ((host (ctx-host ctx))
         (hh (host-pos-h host)))
    (if (eq (host-output-mode host) :pdf)
        (i32 hh)
        (i32 (- hh +dvi-offset+)))))

(defun cur-v (ctx)
  (let* ((host (ctx-host ctx))
         (vv (i32 (- (host-page-height host) (host-pos-v host)))))
    (if (eq (host-output-mode host) :pdf)
        vv
        (i32 (- vv +dvi-offset+)))))

(defun read-command-line-option (ctx)
  (unless (ctx-option-read-p ctx)
    (let ((host (ctx-host ctx))
          (opt (ctx-option ctx)))
      (cond ((null opt)
             (setf (host-synctex-value host) 0))
            ((zerop opt)
             (setf (ctx-off-p ctx) t
                   (host-synctex-value host) 0))
            (t
             (let ((signed (i32 opt)))
               (cond ((minusp signed)
                      (setf (ctx-no-gz-p ctx) t
                            (ctx-options ctx) (i32 (- signed))))
                     (t
                      (setf (ctx-no-gz-p ctx) nil
                            (ctx-options ctx) signed)))
               (setf (host-synctex-value host) (i32 (logior signed 1)))))))
    (setf (ctx-option-read-p ctx) t))
  (values))

(defun synctex-init-command (ctx)
  (read-command-line-option ctx))

(defun synctex-abort (ctx &optional log-opened-p)
  (declare (ignore log-opened-p))
  (when (ctx-file ctx)
    (close-sync-writer (ctx-file ctx))
    (setf (ctx-file ctx) nil)
    (when (ctx-busy-name ctx)
      (unlink-file (resolve-path ctx (ctx-busy-name ctx)))
      (setf (ctx-busy-name ctx) nil)))
  (setf (ctx-root-name ctx) nil
        (ctx-off-p ctx) t)
  (values))

(defmacro write-pieces (writer &body pieces)
  (let ((total (gensym "TOTAL"))
        (n (gensym "N")))
    `(let ((,total 0))
       (declare (type fixnum ,total))
       ,@(loop for piece in pieces
               collect (cond ((characterp piece)
                              `(if (writer-put-byte ,writer ,(char-code piece))
                                   (incf ,total)
                                   (return-from write-block -1)))
                             ((stringp piece)
                              `(let ((,n (writer-put-ascii ,writer ,piece)))
                                 (if (minusp ,n)
                                     (return-from write-block -1)
                                     (incf ,total ,n))))
                             ((and (consp piece) (eq (car piece) :char))
                              `(if (writer-put-byte ,writer (char-code ,(second piece)))
                                   (incf ,total)
                                   (return-from write-block -1)))
                             ((and (consp piece) (eq (car piece) :utf8))
                              `(let ((,n (writer-put-utf8 ,writer ,(second piece))))
                                 (if (minusp ,n)
                                     (return-from write-block -1)
                                     (incf ,total ,n))))
                             ((and (consp piece) (eq (car piece) :ascii))
                              `(let ((,n (writer-put-ascii ,writer ,(second piece))))
                                 (if (minusp ,n)
                                     (return-from write-block -1)
                                     (incf ,total ,n))))
                             (t
                              `(let ((,n (writer-put-int ,writer ,piece)))
                                 (if (minusp ,n)
                                     (return-from write-block -1)
                                     (incf ,total ,n))))))
       ,total)))

(defmacro emit-record (ctx &body pieces)
  `(block write-block
     (write-pieces (ctx-file ,ctx) ,@pieces)))

(defun record-preamble (ctx)
  (let* ((version (if (> (ctx-options ctx) +synctex-version+)
                      (ctx-options ctx)
                      +synctex-version+))
         (len (emit-record ctx "SyncTeX Version:" version #\Newline)))
    (when (plusp len)
      (setf (ctx-total-length ctx) len)
      (return-from record-preamble t))
    (synctex-abort ctx nil)
    nil))

(defun record-input (ctx tag name)
  (let ((len (emit-record ctx "Input:" tag #\: (:utf8 name) #\Newline)))
    (when (plusp len)
      (incf (ctx-total-length ctx) len)
      (return-from record-input t))
    (synctex-abort ctx nil)
    nil))

(defun record-settings (ctx)
  (unless (ctx-file ctx)
    (return-from record-settings t))
  (let* ((pdf-p (eq (host-output-mode (ctx-host ctx)) :pdf))
         (offset (if pdf-p 0 (unit-div ctx +dvi-offset+)))
         (len (emit-record ctx
                "Output:" (:ascii (if pdf-p "pdf" "dvi")) #\Newline
                "Magnification:" (ctx-magnification ctx) #\Newline
                "Unit:" (ctx-unit ctx) #\Newline
                "X Offset:" offset #\Newline
                "Y Offset:" offset #\Newline)))
    (when (plusp len)
      (incf (ctx-total-length ctx) len)
      (return-from record-settings t))
    (synctex-abort ctx nil)
    nil))

(defun record-content (ctx)
  (let ((len (emit-record ctx "Content:" #\Newline)))
    (when (plusp len)
      (incf (ctx-total-length ctx) len)
      (return-from record-content t))
    (synctex-abort ctx nil)
    nil))

(defun record-anchor (ctx)
  (let ((len (emit-record ctx #\! (ctx-total-length ctx) #\Newline)))
    (when (plusp len)
      (setf (ctx-total-length ctx) len)
      (incf (ctx-count ctx))
      (return-from record-anchor t))
    (synctex-abort ctx nil)
    nil))

(defun record-count (ctx)
  (let ((len (emit-record ctx "Count:" (ctx-count ctx) #\Newline)))
    (when (plusp len)
      (incf (ctx-total-length ctx) len)
      (return-from record-count t))
    (synctex-abort ctx nil)
    nil))

(defun record-postamble (ctx)
  (when (record-anchor ctx)
    (let ((len (emit-record ctx "Postamble:" #\Newline)))
      (when (plusp len)
        (incf (ctx-total-length ctx) len)
        (when (and (record-count ctx) (record-anchor ctx))
          (let ((tail-len (emit-record ctx "Post scriptum:" #\Newline)))
            (when (plusp tail-len)
              (incf (ctx-total-length ctx) tail-len)
              (return-from record-postamble t)))))))
  (synctex-abort ctx nil)
  nil)

(defun record-sheet (ctx sheet)
  (when (record-anchor ctx)
    (let ((len (emit-record ctx #\{ sheet #\Newline)))
      (when (plusp len)
        (incf (ctx-total-length ctx) len)
        (incf (ctx-count ctx))
        (return-from record-sheet t))))
  (synctex-abort ctx nil)
  nil)

(defun record-teehs (ctx sheet)
  (when (record-anchor ctx)
    (let ((len (emit-record ctx #\} sheet #\Newline)))
      (when (plusp len)
        (incf (ctx-total-length ctx) len)
        (incf (ctx-count ctx))
        (return-from record-teehs t))))
  (synctex-abort ctx nil)
  nil)

(defun synctex-dot-open (ctx)
  (let ((host (ctx-host ctx)))
    (when (or (ctx-off-p ctx) (zerop (host-synctex-value host)))
      (return-from synctex-dot-open nil))
    (when (ctx-file ctx)
      (return-from synctex-dot-open (ctx-file ctx)))
    (read-command-line-option ctx)
    (let* ((tmp (or (host-job-name host) ""))
           (len (length tmp)))
      (cond
        ((plusp len)
         (let* ((out-dir (host-output-directory host))
                (use-out (and out-dir (not (absolute-path-p tmp))))
                (quoted (and (char= #\" (char tmp 0))
                             (char= #\" (char tmp (1- len)))))
                (stem (if quoted
                          (if (> len 1) (subseq tmp 1 (1- len)) "")
                          tmp))
                (the-busy-name (concatenate 'string
                                            (if use-out (concatenate 'string out-dir "/") "")
                                            stem *synctex-suffix* *synctex-suffix-busy*)))
           (setf (ctx-output-p ctx) (and use-out t)
                 (ctx-quoted-p ctx) (and quoted t))
           (let ((writer (open-sync-writer (resolve-path ctx the-busy-name)
                                           (not (ctx-no-gz-p ctx)))))
             (when writer
               (setf (ctx-file ctx) writer)
               (if (record-preamble ctx)
                   (progn
                     (when (zerop (ctx-magnification ctx))
                       (setf (ctx-magnification ctx) 1000))
                     (setf (ctx-unit ctx) +synctex-unit-factor+
                           (ctx-busy-name ctx) the-busy-name)
                     (when (ctx-root-name ctx)
                       (record-input ctx 1 (ctx-root-name ctx))
                       (setf (ctx-root-name ctx) nil))
                     (setf (ctx-count ctx) 0)
                     (return-from synctex-dot-open (ctx-file ctx)))
                   (host-write-stdout
                    host
                    (format nil "~%SyncTeX warning: no synchronization, problem with ~A~%"
                            the-busy-name)))))))
        (t
         (host-write-stdout
          host
          (format nil "~%SyncTeX information: no synchronization with keyboard input~%"))))
      (synctex-abort ctx nil)
      nil)))

(defun synctex-prepare-content (ctx)
  (when (ctx-content-ready-p ctx)
    (return-from synctex-prepare-content (ctx-file ctx)))
  (when (and (synctex-dot-open ctx)
             (record-settings ctx)
             (record-content ctx))
    (setf (ctx-content-ready-p ctx) t)
    (return-from synctex-prepare-content (ctx-file ctx)))
  (synctex-abort ctx nil)
  nil)

(defun synctex-start-input (ctx)
  (read-command-line-option ctx)
  (when (ctx-off-p ctx)
    (return-from synctex-start-input (values)))
  (let ((host (ctx-host ctx)))
    (cond ((< (ctx-tag-counter ctx) #xFFFFFFFF)
           (incf (ctx-tag-counter ctx)))
          (t
           (setf (host-current-tag host) 0)
           (return-from synctex-start-input (values))))
    (setf (host-current-tag host) (i32 (ctx-tag-counter ctx)))
    (when (= (ctx-tag-counter ctx) 1)
      (let ((name (or (host-current-input-name host) "")))
        (setf (ctx-root-name ctx) (if (zerop (length name)) "texput" name)))
      (return-from synctex-start-input (values)))
    (when (or (ctx-file ctx) (synctex-dot-open ctx))
      (record-input ctx (host-current-tag host) (or (host-current-input-name host) ""))))
  (values))

(defun strip-last-extension (name)
  (let ((dot (position #\. name :from-end t)))
    (if dot (subseq name 0 dot) name)))

(defun synctex-terminate (ctx log-opened-p)
  (let* ((host (ctx-host ctx))
         (full-log (and log-opened-p (host-full-log-name host))))
    (cond
      ((and log-opened-p full-log)
       (let* ((base (concatenate 'string (strip-last-extension full-log) *synctex-suffix*))
              (real-name base))
         (unless (ctx-no-gz-p ctx)
           (unlink-file (resolve-path ctx base))
           (unless (no-gz-aux-name-p ctx)
             (setf real-name (concatenate 'string base *synctex-suffix-gz*))))
         (let ((err (unlink-file (resolve-path ctx real-name))))
           (when (= err sb-posix:eacces)
             (host-write-stderr
              host
              (format nil "SyncTeX: Can't remove ~A (file is open or read only)~%" real-name))))
         (when (ctx-file ctx)
           (cond
             ((ctx-not-void-p ctx)
              (record-postamble ctx)
              (when (ctx-file ctx)
                (close-sync-writer (ctx-file ctx))
                (setf (ctx-file ctx) nil))
              (cond
                ((and (ctx-busy-name ctx)
                      (rename-file-posix (resolve-path ctx (ctx-busy-name ctx))
                                         (resolve-path ctx real-name)))
                 (let ((display real-name))
                   (when (ctx-output-p ctx)
                     (let* ((out-dir (or (host-output-directory host) ""))
                            (skip (+ (length out-dir) 1)))
                       (when (<= skip (length display))
                         (setf display (subseq display skip)))))
                   (host-write-stdout
                    host
                    (if (ctx-quoted-p ctx)
                        (format nil "SyncTeX written on \"~A\"~%" display)
                        (format nil "SyncTeX written on ~A.~%" display)))))
                (t
                 (when (ctx-busy-name ctx)
                   (host-write-stderr
                    host
                    (format nil "SyncTeX: Can't rename ~A to ~A~%"
                            (ctx-busy-name ctx) real-name))
                   (unlink-file (resolve-path ctx (ctx-busy-name ctx)))))))
             (t
              (close-sync-writer (ctx-file ctx))
              (setf (ctx-file ctx) nil)
              (when (ctx-busy-name ctx)
                (unlink-file (resolve-path ctx (ctx-busy-name ctx)))))))
         (when (or (ctx-no-gz-p ctx) (no-gz-aux-name-p ctx))
           (unlink-file (resolve-path ctx (concatenate 'string real-name *synctex-suffix-gz*))))))
      (t
       (let ((job (host-job-name host)))
         (when job
           (let* ((len (length job))
                  (stem (if (and (plusp len)
                                 (char= #\" (char job 0))
                                 (char= #\" (char job (1- len))))
                            (if (> len 1) (subseq job 1 (1- len)) "")
                            job))
                  (base (concatenate 'string stem *synctex-suffix*)))
             (unlink-file (resolve-path ctx base))
             (unlink-file (resolve-path ctx (concatenate 'string base *synctex-suffix-gz*)))
             (when (ctx-file ctx)
               (close-sync-writer (ctx-file ctx))
               (setf (ctx-file ctx) nil)
               (when (ctx-busy-name ctx)
                 (unlink-file (resolve-path ctx (ctx-busy-name ctx))))))))))
    (setf (ctx-busy-name ctx) nil)
    (synctex-abort ctx nil))
  (values))

(defun warn-disabled-from-cli (ctx)
  (let ((host (ctx-host ctx)))
    (when (and (not (zerop (host-synctex-value host)))
               (not (ctx-warn-p ctx)))
      (setf (ctx-warn-p ctx) t)
      (host-write-stdout
       host
       (format nil "~%SyncTeX warning: Synchronization was disabled from~%~
                    the command line with -synctex=0~%~
                    Changing the value of \\synctex has no effect.")))))

(defun synctex-sheet (ctx mag)
  (when (ctx-off-p ctx)
    (warn-disabled-from-cli ctx)
    (return-from synctex-sheet (values)))
  (let ((host (ctx-host ctx)))
    (when (and (zerop (host-total-pages host)) (plusp mag))
      (setf (ctx-magnification ctx) (i32 mag)))
    (when (synctex-prepare-content ctx)
      (record-sheet ctx (1+ (host-total-pages host)))))
  (values))

(defun synctex-teehs (ctx)
  (unless (or (ctx-off-p ctx) (null (ctx-file ctx)))
    (record-teehs ctx (host-total-pages (ctx-host ctx))))
  (values))

;;; LuaTeX compiles synctex.c without SYNCTEX_SUPPORT_PDF_FORM, so the form hooks are no-ops.
(defun synctex-pdfxform (ctx form)
  (declare (ignore ctx form))
  (values))

(defun synctex-mrofxfdp (ctx)
  (declare (ignore ctx))
  (values))

(defun synctex-pdfrefxform (ctx objnum)
  (declare (ignore ctx objnum))
  (values))

(declaim (inline ignore-box-or-math-p ignore-rule-glue-kern-p context-did-change-p))

(defun ignore-box-or-math-p (ctx)
  (or (ctx-off-p ctx)
      (zerop (host-synctex-value (ctx-host ctx)))
      (null (ctx-file ctx))
      (and (plusp (ctx-form-depth ctx)) (not (with-forms-p ctx)))))

(defun ignore-rule-glue-kern-p (ctx node)
  (or (ctx-off-p ctx)
      (zerop (host-synctex-value (ctx-host ctx)))
      (null (ctx-file ctx))
      (<= (nd:node-synctex-tag node) 0)
      (<= (nd:node-synctex-line node) 0)))

(defun context-did-change-p (ctx node)
  (or (null (ctx-node ctx))
      (/= (nd:node-synctex-tag node) (ctx-tag ctx))
      (/= (nd:node-synctex-line node) (ctx-line ctx))))

(defun finish-record (ctx len)
  (declare (type synctex-context ctx) (type fixnum len))
  (cond ((plusp len)
         (incf (ctx-total-length ctx) len)
         (incf (ctx-count ctx)))
        (t (synctex-abort ctx nil)))
  (values))

(defun record-box-open (ctx prefix node)
  (let* ((tag (nd:node-synctex-tag node))
         (line (nd:node-synctex-line node))
         (h (unit-div ctx (ctx-curh ctx)))
         (wd (unit-div ctx (nd:box-width node)))
         (ht (unit-div ctx (nd:box-height node)))
         (dp (unit-div ctx (nd:box-depth node)))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx (:char prefix) tag #\, line #\: h ",=:" wd #\, ht #\, dp #\Newline)
                  (prog1 (emit-record ctx (:char prefix) tag #\, line #\: h #\,
                                      (unit-div ctx (ctx-curv ctx))
                                      #\: wd #\, ht #\, dp #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun record-node-void-vlist (ctx node)
  (record-box-open ctx #\v node))

(defun record-node-vlist (ctx node)
  (setf (ctx-not-void-p ctx) t)
  (record-box-open ctx #\[ node))

(defun record-node-tsilv (ctx)
  (finish-record ctx (emit-record ctx #\] #\Newline)))

(defun record-node-void-hlist (ctx node)
  (record-box-open ctx #\h node))

(defun record-node-hlist (ctx node)
  (setf (ctx-not-void-p ctx) t)
  (record-box-open ctx #\( node))

(defun record-node-tsilh (ctx)
  (finish-record ctx (emit-record ctx #\) #\Newline)))

(defun record-node-glue (ctx node)
  (let* ((tag (nd:node-synctex-tag node))
         (line (nd:node-synctex-line node))
         (h (unit-div ctx (ctx-curh ctx)))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\g tag #\, line #\: h ",=" #\Newline)
                  (prog1 (emit-record ctx #\g tag #\, line #\: h #\,
                                      (unit-div ctx (ctx-curv ctx)) #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun record-node-kern (ctx node)
  (let* ((tag (nd:node-synctex-tag node))
         (line (nd:node-synctex-line node))
         (h (unit-div ctx (ctx-curh ctx)))
         (wd (unit-div ctx (nd:kern-width node)))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\k tag #\, line #\: h ",=:" wd #\Newline)
                  (prog1 (emit-record ctx #\k tag #\, line #\: h #\,
                                      (unit-div ctx (ctx-curv ctx)) #\: wd #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun record-node-rule (ctx node)
  (let* ((tag (nd:node-synctex-tag node))
         (line (nd:node-synctex-line node))
         (h (unit-div ctx (ctx-curh ctx)))
         (wd (unit-div ctx (nd:rule-width node)))
         (ht (unit-div ctx (nd:rule-height node)))
         (dp (unit-div ctx (nd:rule-depth node)))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\r tag #\, line #\: h ",=:" wd #\, ht #\, dp #\Newline)
                  (prog1 (emit-record ctx #\r tag #\, line #\: h #\,
                                      (unit-div ctx (ctx-curv ctx))
                                      #\: wd #\, ht #\, dp #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun record-node-math (ctx node)
  (let* ((tag (nd:node-synctex-tag node))
         (line (nd:node-synctex-line node))
         (h (unit-div ctx (ctx-curh ctx)))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\$ tag #\, line #\: h ",=" #\Newline)
                  (prog1 (emit-record ctx #\$ tag #\, line #\: h #\,
                                      (unit-div ctx (ctx-curv ctx)) #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun record-node-char (ctx node)
  (declare (ignore node))
  (let* ((h (unit-div ctx (ctx-curh ctx)))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\c h ",=" #\Newline)
                  (prog1 (emit-record ctx #\c h #\, (unit-div ctx (ctx-curv ctx)) #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun record-node-unknown (ctx node)
  (let* ((h (unit-div ctx (ctx-curh ctx)))
         (id (nd:node-id node))
         (sub (nd:node-subtype node))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\? h ",=:" id #\, sub #\Newline)
                  (prog1 (emit-record ctx #\? h #\, (unit-div ctx (ctx-curv ctx))
                                      #\: id #\, sub #\Newline)
                    (setf (ctx-lastv ctx) (ctx-curv ctx))))))
    (finish-record ctx len)))

(defun set-node-context (ctx node)
  (setf (ctx-node ctx) node
        (ctx-tag ctx) (nd:node-synctex-tag node)
        (ctx-line ctx) (nd:node-synctex-line node)
        (ctx-curh ctx) (cur-h ctx)
        (ctx-curv ctx) (cur-v ctx)
        (ctx-recorder ctx) nil))

(defun synctex-vlist (ctx this-box)
  (unless (ignore-box-or-math-p ctx)
    (set-node-context ctx this-box)
    (record-node-vlist ctx this-box))
  (values))

(defun synctex-tsilv (ctx this-box)
  (unless (ignore-box-or-math-p ctx)
    (set-node-context ctx this-box)
    (record-node-tsilv ctx))
  (values))

(defun synctex-void-vlist (ctx node this-box)
  (declare (ignore this-box))
  (unless (ignore-box-or-math-p ctx)
    (set-node-context ctx node)
    (record-node-void-vlist ctx node))
  (values))

(defun synctex-hlist (ctx this-box)
  (unless (ignore-box-or-math-p ctx)
    (set-node-context ctx this-box)
    (record-node-hlist ctx this-box))
  (values))

(defun synctex-tsilh (ctx this-box)
  (unless (ignore-box-or-math-p ctx)
    (set-node-context ctx this-box)
    (record-node-tsilh ctx))
  (values))

(defun synctex-void-hlist (ctx node this-box)
  (declare (ignore this-box))
  (unless (ignore-box-or-math-p ctx)
    (when (ctx-recorder ctx)
      (funcall (ctx-recorder ctx) ctx (ctx-node ctx)))
    (set-node-context ctx node)
    (record-node-void-hlist ctx node))
  (values))

(defun synctex-math (ctx node this-box)
  (declare (ignore this-box))
  (unless (ignore-box-or-math-p ctx)
    (when (and (ctx-recorder ctx) (context-did-change-p ctx node))
      (funcall (ctx-recorder ctx) ctx (ctx-node ctx)))
    (set-node-context ctx node)
    (record-node-math ctx node))
  (values))

(defun synctex-horizontal-rule-or-glue (ctx node this-box)
  (declare (ignore this-box))
  (let ((id (nd:node-id node)))
    (case id
      ((#.nd:+rule+ #.nd:+glue+ #.nd:+kern+)
       (when (ignore-rule-glue-kern-p ctx node)
         (return-from synctex-horizontal-rule-or-glue (values))))
      (t
       (host-write-stdout (ctx-host ctx)
                          (format nil "~%Synchronize ERROR: unknown node type ~D~%" id))))
    (setf (ctx-node ctx) node
          (ctx-curh ctx) (cur-h ctx)
          (ctx-curv ctx) (cur-v ctx)
          (ctx-recorder ctx) nil)
    (case id
      (#.nd:+rule+
       (setf (ctx-tag ctx) (nd:node-synctex-tag node)
             (ctx-line ctx) (nd:node-synctex-line node))
       (record-node-rule ctx node))
      (#.nd:+glue+
       (setf (ctx-tag ctx) (nd:node-synctex-tag node)
             (ctx-line ctx) (nd:node-synctex-line node))
       (record-node-glue ctx node))
      (#.nd:+kern+
       (setf (ctx-tag ctx) (nd:node-synctex-tag node)
             (ctx-line ctx) (nd:node-synctex-line node))
       (record-node-kern ctx node))
      (t
       (host-write-stdout (ctx-host ctx)
                          (format nil "~%Synchronize ERROR: unknown node type ~D~%" id)))))
  (values))

(defun synctex-kern (ctx node this-box)
  (when (ignore-rule-glue-kern-p ctx node)
    (return-from synctex-kern (values)))
  (cond
    ((context-did-change-p ctx node)
     (when (ctx-recorder ctx)
       (funcall (ctx-recorder ctx) ctx (ctx-node ctx)))
     (cond
       ((eq (ctx-node ctx) this-box)
        (setf (ctx-node ctx) node
              (ctx-tag ctx) (nd:node-synctex-tag node)
              (ctx-line ctx) (nd:node-synctex-line node)
              (ctx-recorder ctx) #'record-node-kern))
       (t
        (setf (ctx-node ctx) node
              (ctx-tag ctx) (nd:node-synctex-tag node)
              (ctx-line ctx) (nd:node-synctex-line node)
              (ctx-recorder ctx) nil)
        (record-node-kern ctx node))))
    (t
     (setf (ctx-node ctx) node
           (ctx-tag ctx) (nd:node-synctex-tag node)
           (ctx-line ctx) (nd:node-synctex-line node)
           (ctx-recorder ctx) #'record-node-kern)))
  (values))

(defun synctex-char (ctx node this-box)
  (declare (ignore this-box))
  (when (or (ctx-off-p ctx)
            (zerop (host-synctex-value (ctx-host ctx)))
            (null (ctx-file ctx))
            (> (ctx-count ctx) 2000))
    (return-from synctex-char (values)))
  (when (ctx-recorder ctx)
    (funcall (ctx-recorder ctx) ctx (ctx-node ctx)))
  (setf (ctx-node ctx) node
        (ctx-tag ctx) 0
        (ctx-line ctx) 0
        (ctx-recorder ctx) nil)
  (record-node-char ctx node)
  (values))

(defun synctex-node (ctx node this-box)
  (declare (ignore this-box))
  (unless (or (ctx-off-p ctx)
              (zerop (host-synctex-value (ctx-host ctx)))
              (null (ctx-file ctx)))
    (record-node-unknown ctx node))
  (values))

(defun synctex-current (ctx)
  (when (or (ctx-off-p ctx)
            (zerop (host-synctex-value (ctx-host ctx)))
            (null (ctx-file ctx)))
    (return-from synctex-current (values)))
  (let* ((h (unit-div ctx (cur-h ctx)))
         (v (cur-v ctx))
         (len (if (should-compress-v-p ctx)
                  (emit-record ctx #\x (ctx-tag ctx) #\, (ctx-line ctx) #\: h ",=" #\Newline)
                  (prog1 (emit-record ctx #\x (ctx-tag ctx) #\, (ctx-line ctx) #\:
                                      h #\, (unit-div ctx v) #\Newline)
                    (setf (ctx-lastv ctx) v)))))
    (if (plusp len)
        (incf (ctx-total-length ctx) len)
        (synctex-abort ctx nil)))
  (values))
