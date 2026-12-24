(in-package #:lisptex.engine)

;;; Shipping pages out through LISPTEX.SHIPOUT (pdfshipout.c, backend.c, dvigen.c, the whatsit
;;; parts of extensions.c and luastuff.c).

(defclass engine-ship-host (pb:pdf-host)
  ())

(defmethod so:parameter ((host engine-ship-host) name)
  (ecase name
    (:output-mode (int-par +output-mode-code+))
    (:tracing-output (int-par +tracing-output-code+))
    (:tracing-stats (int-par +tracing-stats-code+))
    (:h-offset (dimen-par +h-offset-code+))
    (:v-offset (dimen-par +v-offset-code+))
    (:page-width (dimen-par +page-width-code+))
    (:page-height (dimen-par +page-height-code+))
    (:page-left-offset (dimen-par +page-left-offset-code+))
    (:page-right-offset (dimen-par +page-right-offset-code+))
    (:page-top-offset (dimen-par +page-top-offset-code+))
    (:page-direction (int-par +page-direction-code+))
    (:glyph-dimensions-mode (int-par +glyph-dimensions-code+))
    (:year (int-par +year-code+))
    (:month (int-par +month-code+))
    (:day (int-par +day-code+))
    (:time (int-par +time-code+))
    (:dvi-buffer-size 16384)))

(defmethod so:count-register ((host engine-ship-host) number)
  (tb:count-register eqtb number))

(defmethod so:prepare-magnification ((host engine-ship-host))
  (prepare-mag)
  (int-par +mag-code+))

(defmethod so:host-printer ((host engine-ship-host))
  (current-node-printer))

(defmethod so:output-offsets ((host engine-ship-host))
  (values term-offset file-offset))

(defmethod so:line-length ((host engine-ship-host))
  +max-print-line+)

(defmethod so:update-terminal ((host engine-ship-host))
  (update-terminal))

(defmethod so:hook ((host engine-ship-host) name)
  (let ((lua-name (ecase name
                    (:start-page-number "start_page_number")
                    (:stop-page-number "stop_page_number")
                    (:stop-run "stop_run"))))
    (case (callback-defined lua-name)
      ((nil) nil)
      (:function (lambda () (run-callback lua-name '())))
      (t :disabled))))

(defmethod so:report-shipout-error ((host engine-ship-host) id message help)
  (declare (ignore id))
  (print-err message)
  (apply #'help help)
  (tex-error))

(defun capturing-page-writer ()
  "The page writer of the PDF back end while LuaTeX's selector is new_string there."
  (let ((backend (so:shipper-backend shipper)))
    (when (typep backend 'pb:pdf-backend)
      (let ((writer (pb:pdf-backend-page-writer backend)))
        (and (pp:capturing-output-p writer) writer)))))

(defmethod so:report-warning ((host engine-ship-host) tag message)
  (let ((outer (pr:printer-current-file-name printer))
        (writer (capturing-page-writer)))
    (setf (pr:printer-current-file-name printer) (or pb:*current-file* outer))
    (unwind-protect
         (if writer
             (pp:capture-output writer (pr:with-new-string (printer) (normal-warning tag message)))
             (normal-warning tag message))
      (setf (pr:printer-current-file-name printer) outer))))

(defmethod so:print-error-line ((host engine-ship-host) text)
  (print-err text))

(defmethod so:reset-dead-cycles ((host engine-ship-host))
  (setf dead-cycles 0))

(defmethod so:host-metrics ((host engine-ship-host))
  font-table)

(defmethod so:font-definition ((host engine-ship-host) font)
  (let ((metrics (font-metrics font)))
    (values (font-name-of font) (fn:font-checksum metrics) (fn:font-size metrics)
            (fn:font-design-size metrics))))

(defmethod so:font-used ((host engine-ship-host) font)
  (when (valid-font-p font)
    (fl:mark-font-used font-table font)))

(defmethod so:char-packet ((host engine-ship-host) font char)
  (fl:virtual-packet font-table font char))

(defmethod so:note-missing-glyph ((host engine-ship-host) font char)
  (case (callback-defined "glyph_not_found")
    (:function
     (with-lua-call ()
       (lua:lua-push-ref lua-state lua-callbacks)
       (lua:lua-get-field lua-state -1 "glyph_not_found")
       (incf callback-count)
       (let ((failure (fl:call-glyph-not-found font-table font char)))
         (when failure
           (lua:lua-push-nil lua-state)
           (luatex-error (eq failure :fatal)))))
     (resume-pending-exit))
    (:disabled nil)
    (t (char-warning font char))))

(defmethod so:run-packet-lua ((host engine-ship-host) function font char)
  "luacall_vf"
  (with-lua-call ()
    (multiple-value-bind (arguments code)
        (fl:push-packet-function font-table function font char)
      (cond (arguments (lua-run-pushed arguments))
            ((and (plusp (length code)) (lua-load-chunk code "=[vf command]"))
             (lua-run-pushed 0)))))
  (resume-pending-exit))

(defmethod so:run-stream-whatsit ((host engine-ship-host) node)
  (wrapup-leader node))

(defmethod so:run-late-lua ((host engine-ship-host) node)
  (late-lua node))

(defmethod so:special-octets ((host engine-ship-host) node)
  (let ((tokens (nd:write-whatsit-tokens node)))
    (tokens-to-octets (if (= (nd:node-subtype node) (nd:whatsit-code "late_special"))
                          (expand-macros-in-token-list tokens)
                          tokens))))

(defmethod so:open-output ((host engine-ship-host) extension)
  (unless job-name (open-log-file))
  (let ((name (concatenate 'string job-name extension)))
    (loop
      (let ((stream (open-output-stream name)))
        (when stream
          (close stream)
          (record-output name)
          (return name)))
      (setf cur-area ""
            cur-name job-name
            cur-ext extension)
      (setf name (prompt-file-name "file name for output" extension)))))

(defmethod so:write-output ((host engine-ship-host) octets)
  (let ((stream (open-output-stream (so:shipper-output-name shipper))))
    (when stream
      (write-sequence octets stream)
      (close stream))))

(defmethod so:make-output-backend ((host engine-ship-host) (mode (eql :dvi)))
  (make-instance 'so:dvi-backend))

(defun initialize-shipper ()
  (setf ship-host (make-instance 'engine-ship-host)
        shipper (so:make-shipper ship-host)
        pdf-state (make-pdf-state))
  (when ini
    (setf (backend-integer :major-version) 1
          (backend-integer :minor-version) 0)))

(defun too-many-pages ()
  "dvi_end_page at page 65536: the message is out, and LuaTeX ends the run as it is."
  (let ((backend (so:shipper-backend shipper)))
    (when (typep backend 'so:dvi-backend)
      (lisptex.dvi:end-page (so:dvi-backend-writer backend))))
  (pr:jump-out printer))

(defmacro with-shipout-errors (&body body)
  `(handler-case (progn ,@body)
     (so:shipout-error (condition)
       (let ((kind (so:shipout-error-kind condition))
             (message (so:shipout-error-message condition)))
         (when (and (equal kind "dvi backend") (equal message "total_pages>=65536"))
           (too-many-pages))
         (case kind
           (:confusion (confusion message))
           (:overflow (overflow message 0))
           (t (normal-error (if (stringp kind) kind (string-downcase (symbol-name kind)))
                            message)))))))

(defun ship-out (box)
  "ship_out of a page"
  (cond ((null box))
        (t
         (with-pack-errors
           (current-packer)
           (with-shipout-errors
             (with-backend-errors
               (when (pdf-output-p) (image-context))
               (so:ship-out shipper box)))))))

(defun finish-shipping (fatal)
  "wrapup_backend"
  (apply-font-attributes)
  (with-shipout-errors
    (with-backend-errors
      (so:finish-shipping shipper :fatal fatal)))
  (when (typep (so:shipper-backend shipper) 'pb:pdf-backend)
    (finish-pdf-run fatal)))

;;; Whatsits

(defun new-whatsit (name)
  (tail-append (nd:new-node nd:+whatsit+ (nd:whatsit-code name)))
  cur-tail)

(defun scan-write-stream (check)
  (cond (check (scan-limited-int pr:+last-file-selector+ nil))
        (t (scan-int)
           (cond ((< cur-val 0) (setf cur-val +term-only+))
                 ((> cur-val pr:+last-file-selector+) (setf cur-val +term-and-log+)))))
  cur-val)

(defun write-stream-number (stream)
  "The number the print module wants for the stream field of a node."
  (cond ((= stream +term-only+) -1)
        (t stream)))

(defun wrapup-leader (node)
  "Carry out a \\write, \\openout or \\closeout node."
  (let ((subtype (nd:node-subtype node)))
    (cond
      ((= subtype (nd:whatsit-code "write"))
       (write-out (write-stream-number (nd:write-whatsit-stream node))
                  (nd:write-whatsit-tokens node)))
      ((= subtype (nd:whatsit-code "close"))
       (let ((j (nd:write-whatsit-stream node)))
         (when (<= 0 j pr:+last-file-selector+)
           (pr:close-write-file printer j))))
      (t
       (let ((j (nd:open-whatsit-stream node)))
         (when (<= 0 j pr:+last-file-selector+)
           (setf cur-name (nd:open-whatsit-name node)
                 cur-area (nd:open-whatsit-area node)
                 cur-ext (nd:open-whatsit-extension node))
           (open-write-file j)))))))

(defun do-immediate (node previous)
  "\\immediate: carry NODE out now and take it off the list again."
  (wrapup-leader node)
  (setf (nd:node-next previous) nil
        cur-tail previous)
  (nd:flush-node-list node))

(defun late-lua (node)
  (let ((kind (nd:late-lua-kind node))
        (data (nd:late-lua-data node)))
    (case kind
      (0 (let ((tokens (expand-macros-in-token-list data)))
           (lua-late-call tokens (nd:late-lua-name node) node nil)))
      (2 (lua-function-call data))
      (1 (lua-late-call data (nd:late-lua-name node) node t)))))

(defun lua-late-call (data name node referenced)
  "luacall: the text of a \\latelua node, or the function or string it refers to."
  (with-lua-call ()
    (let* ((state lua-state)
           (octets nil))
      (cond
        (referenced
         (lua:lua-push-raw-ref state data)
         (cond ((eq (lua:lua-type state -1) :function)
                (push-node-value state node)
                (lua-run-pushed 1)
                (return-from lua-late-call))
               (t (setf octets (if (eq (lua:lua-type state -1) :nil)
                                   (make-array 0 :element-type 'octet)
                                   (lua:lua-to-bytes state -1)))
                  (lua:lua-pop state 1))))
        (t (setf octets (tokenlist-to-cstring data t))))
      (when (and (plusp (length octets))
                 (lua-load-chunk octets (lua-chunk-name (or name 0) "=[\\latelua]")))
        (lua-run-pushed 0)))))
