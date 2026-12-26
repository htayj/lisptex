(in-package #:lisptex.engine)

(defclass engine-synctex-host (sy:synctex-host) ())

(defmethod sy:host-synctex-value ((host engine-synctex-host))
  (int-par +synctex-code+))

(defmethod (setf sy:host-synctex-value) (value (host engine-synctex-host))
  (setf (int-par +synctex-code+) value)
  (unless (zerop value)
    (enable-synctex-node-hooks))
  value)

(defmethod sy:host-output-mode ((host engine-synctex-host))
  (or (so:shipper-output-mode shipper)
      (if (pdf-output-p) :pdf :dvi)))

(defmethod sy:host-page-height ((host engine-synctex-host))
  (dimen-par +page-height-code+))

(defmethod sy:host-total-pages ((host engine-synctex-host))
  (so:shipper-total-pages shipper))

(defmethod sy:host-current-tag ((host engine-synctex-host))
  (let ((level (top-level)))
    (if level (tk:level-synctex-tag level) 0)))

(defmethod (setf sy:host-current-tag) (value (host engine-synctex-host))
  (let ((level (top-level)))
    (when level
      (setf (tk:level-synctex-tag level) value)))
  value)

(defmethod sy:host-current-line ((host engine-synctex-host))
  (current-line))

(defmethod sy:host-job-name ((host engine-synctex-host))
  job-name)

(defmethod sy:host-full-log-name ((host engine-synctex-host))
  (let ((log (pr:printer-log-name printer))
        (out-dir (job-output-directory job)))
    (when log
      (if out-dir
          (concatenate 'string out-dir "/" log)
          log))))

(defmethod sy:host-output-directory ((host engine-synctex-host))
  (job-output-directory job))

(defmethod sy:host-current-input-name ((host engine-synctex-host))
  (let ((name (or synctex-current-file "")))
    (cond ((and (plusp (length name)) (char= #\/ (char name 0)))
           name)
          (t
           (let ((cwd (string-right-trim
                       "/" (sb-ext:native-namestring
                            (or work-directory (uiop:getcwd))))))
             (concatenate 'string cwd "/" name))))))

(defmethod sy:host-work-directory ((host engine-synctex-host))
  (and work-directory
       (string-right-trim "/" (sb-ext:native-namestring work-directory))))

(defmethod sy:host-pos-h ((host engine-synctex-host))
  (so:shipper-h shipper))

(defmethod sy:host-pos-v ((host engine-synctex-host))
  (so:shipper-v shipper))

(defmethod sy:host-write-stdout ((host engine-synctex-host) text)
  (let ((out (pr:printer-term-out printer)))
    (when out
      (write-sequence (string-octets text) out)
      (finish-output out)))
  (values))

(defmethod sy:host-write-stderr ((host engine-synctex-host) text)
  (write-string text *error-output*)
  (finish-output *error-output*)
  (values))

(defun make-shipper-synctex-hooks (ctx)
  (so:make-synctex-hooks
   :active-p (lambda () (sy:synctex-active-p ctx))
   :sheet (lambda (mag) (sy:synctex-sheet ctx mag))
   :teehs (lambda () (sy:synctex-teehs ctx))
   :hlist (lambda (box) (sy:synctex-hlist ctx box))
   :tsilh (lambda (box) (sy:synctex-tsilh ctx box))
   :vlist (lambda (box) (sy:synctex-vlist ctx box))
   :tsilv (lambda (box) (sy:synctex-tsilv ctx box))
   :void-hlist (lambda (node parent) (sy:synctex-void-hlist ctx node parent))
   :void-vlist (lambda (node parent) (sy:synctex-void-vlist ctx node parent))
   :current (lambda () (sy:synctex-current ctx))
   :math (lambda (node parent) (sy:synctex-math ctx node parent))
   :kern (lambda (node parent) (sy:synctex-kern ctx node parent))
   :rule-or-glue (lambda (node parent) (sy:synctex-horizontal-rule-or-glue ctx node parent))))

(defun initialize-synctex ()
  (setf synctex (sy:make-synctex-context (make-instance 'engine-synctex-host)
                                         :option (job-synctex job))
        synctex-current-file nil)
  (values))

(defun enable-synctex-node-hooks (&optional glyph-p)
  (let ((ctx synctex))
    (when ctx
      (unless nd:*synctex-new-node*
        (setf nd:*synctex-new-node*
              (lambda (node id subtype)
                (sy:synctex-tag-new-node ctx node id subtype))
              nd:*synctex-copy-node*
              (lambda (copy)
                (sy:synctex-tag-copy-node ctx copy))))
      (when (and glyph-p (null nd:*synctex-new-glyph*))
        (setf nd:*synctex-new-glyph*
              (lambda (glyph)
                (sy:synctex-tag-glyph ctx glyph))))
      (when (and shipper (null (so:shipper-synctex shipper)))
        (setf (so:shipper-synctex shipper) (make-shipper-synctex-hooks ctx)))))
  (values))

(defun synctex-init-command ()
  (when synctex
    (sy:synctex-init-command synctex)
    (unless (zerop (int-par +synctex-code+))
      (enable-synctex-node-hooks)))
  (values))

(defun finish-synctex (log-opened-p)
  (when synctex
    (sy:synctex-terminate synctex log-opened-p)
    (when (> (sy:synctex-get-mode synctex) 0)
      (let ((cb (callback-defined "finish_synctex")))
        (when (eq cb :function)
          (run-callback "finish_synctex" '()))
        (return-from finish-synctex (values (not (null cb)) t)))))
  (values))

(defun engine-set-synctex-mode (mode)
  (sy:synctex-set-mode synctex mode)
  (unless (zerop (sy:synctex-get-mode synctex))
    (enable-synctex-node-hooks (> (sy:synctex-get-mode synctex) 1)))
  (values))

(defun engine-get-synctex-mode ()
  (sy:synctex-get-mode synctex))

(defun engine-set-synctex-tag (tag)
  (sy:synctex-set-tag synctex tag))

(defun engine-get-synctex-tag ()
  (sy:synctex-get-tag synctex))

(defun engine-force-synctex-tag (tag)
  (sy:synctex-force-tag synctex tag))

(defun engine-set-synctex-line (line)
  (sy:synctex-set-line synctex line))

(defun engine-get-synctex-line ()
  (sy:synctex-get-line synctex))

(defun engine-force-synctex-line (line)
  (sy:synctex-force-line synctex line))

(defun engine-set-synctex-no-files (flag)
  (sy:synctex-set-no-files synctex flag))
