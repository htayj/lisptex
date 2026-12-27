(in-package #:lisptex.engine)

;;; The page builder of LISPTEX.PAGE inside main control (buildpage.c, the page parts of
;;; maincontrol.c). The contribution list is the outermost list of the nest.

(defclass engine-page-host (pg:page-host)
  ((top-skip :initform (nd:new-node nd:+glue-spec+) :reader host-top-skip)
   (split-top-skip :initform (nd:new-node nd:+glue-spec+) :reader host-split-top-skip)
   (insert-skip :initform (nd:new-node nd:+glue-spec+) :reader host-insert-skip)))

(defmethod pg:parameter ((host engine-page-host) name)
  (ecase name
    (:vsize (dimen-par +vsize-code+))
    (:max-depth (dimen-par +max-depth-code+))
    (:split-max-depth (dimen-par +split-max-depth-code+))
    (:tracing-pages (int-par +tracing-pages-code+))
    (:holding-inserts (int-par +holding-inserts-code+))
    (:saving-vdiscards (int-par +saving-vdiscards-code+))
    (:max-dead-cycles (int-par +max-dead-cycles-code+))
    (:output-box (int-par +output-box-code+))
    (:ignore-primitive-error (int-par +ignore-primitive-error-code+))
    (:vbadness (int-par +vbadness-code+))
    (:vfuzz (dimen-par +vfuzz-code+))))

(defmethod (setf pg:parameter) (value (host engine-page-host) name)
  (ecase name
    (:vbadness (setf (tb:eq-word eqtb (+ +int-base+ +vbadness-code+)) value))
    (:vfuzz (setf (tb:eq-word eqtb (+ +dimen-base+ +vfuzz-code+)) value))))

(defmethod pg:glue-parameter ((host engine-page-host) name)
  (ecase name
    (:top-skip (fill-spacing (host-top-skip host) (glue-par +top-skip-code+)))
    (:split-top-skip (fill-spacing (host-split-top-skip host) (glue-par +split-top-skip-code+)))))

(defmethod pg:insert-count ((host engine-page-host) class)
  (tb:count-register eqtb class))

(defmethod pg:insert-dimen ((host engine-page-host) class)
  (tb:dimen-register eqtb class))

(defmethod pg:insert-skip ((host engine-page-host) register)
  (fill-spacing (host-insert-skip host) (tb:skip-register eqtb register)))

(defmethod pg:box-register ((host engine-page-host) number)
  (box-reg number))

(defmethod (setf pg:box-register) (box (host engine-page-host) number)
  (setf (box-reg number) box))

(defmethod pg:define-output-penalty ((host engine-page-host) value)
  (tb:geq-word-define eqtb (+ +int-base+ +output-penalty-code+) value))

(defmethod pg:output-routine-p ((host engine-page-host))
  (and (equiv +output-routine-loc+) t))

(defmethod pg:start-output ((host engine-page-host))
  (push-nest)
  (setf mode (- +vmode+)
        prev-depth +ignore-depth+
        mode-line (- (current-line)))
  (begin-token-list (equiv +output-routine-loc+) +token-output-text+)
  (tb:new-save-level eqtb +output-group+)
  (normal-paragraph)
  (scan-left-brace))

(defmethod pg:ship-out ((host engine-page-host) box)
  (ship-out box))

(defmethod pg:report-page-error ((host engine-page-host) id message help &key ignored)
  (declare (ignore id))
  (cond (ignored (pr:print-ignored-err printer message))
        (t (print-err message)
           (apply #'help help)
           (tex-error))))

(defmethod pg:retain-tokens ((host engine-page-host) tokens)
  (when (and tokens nd:*copy-datum*)
    (funcall nd:*copy-datum* :tokens tokens)))

(defmethod pg:release-tokens ((host engine-page-host) tokens)
  (when (and tokens nd:*release-datum*)
    (funcall nd:*release-datum* :tokens tokens)))

(defmethod pg:contribution-tail-changed ((host engine-page-host) tail)
  (setf (ls-tail (aref nest 0)) tail))

(defun initialize-page-builder ()
  (setf page-host (make-instance 'engine-page-host)
        page-builder (pg:make-page-builder page-host :packer packer :printer node-printer))
  (let ((level (aref nest 0))
        (head (pg:contribution-head page-builder)))
    (nd:flush-node (ls-head level))
    (setf (ls-head level) head
          (ls-tail level) head)))

(defun output-active-p ()
  (pg:output-active-p page-builder))

(defun checked-page-filter (what)
  (unless (output-active-p)
    (page-filter what)))

(defmacro with-page-errors (&body body)
  `(with-pack-errors
     (current-packer)
     (current-node-printer)
     ,@body))

(defun build-page ()
  (with-page-errors
    (pg:build-page page-builder)))

(defun resume-after-output ()
  (let ((level (top-level)))
    (when (or (level-file-p level)
              (< (tk:level-loc level) (tk:level-tend level))
              (and (/= (tk:level-token-type level) +token-output-text+)
                   (/= (tk:level-token-type level) +token-backed-up+)))
      (print-err "Unbalanced output routine")
      (help "Your sneaky output routine has problematic {'s and/or }'s."
            "I can't handle that very well; good luck.")
      (tex-error)
      (loop do (get-token)
            while (let ((level (top-level)))
                    (and (not (level-file-p level))
                         (< (tk:level-loc level) (tk:level-tend level)))))))
  (tk:end-token-list in)
  (end-graf +bottom-level+)
  (tb:unsave eqtb)
  (let ((list (nd:node-next cur-head)))
    (setf (nd:node-next cur-head) nil
          cur-tail cur-head)
    (with-page-errors
      (pg:resume-after-output page-builder list)))
  (pop-nest)
  (page-filter "after_output")
  (build-page))

(defun split-box (n height split-mode)
  "\\vsplit and tex.splitbox"
  (with-page-errors
    (pg:vsplit page-builder n height split-mode)))

(defun mark-tokens (kind class)
  (values (pg:mark-text (pg:builder-marks page-builder) kind class)))

(defun insert-mark-text (chr)
  "\\topmark and its relatives: put the text of the mark into the scanner."
  (multiple-value-bind (many code) (floor chr 5)
    (if (plusp many)
        (scan-mark-num)
        (setf cur-val 0))
    (let ((tokens (mark-tokens (ecase code
                                 (0 :top) (1 :first) (2 :bot) (3 :split-first) (4 :split-bot))
                               cur-val)))
      (when tokens
        (begin-token-list tokens +token-mark-text+)))))

(defun show-current-page ()
  "The part of \\showlists about the page being built."
  (let ((builder page-builder))
    (when (pg:page-list builder)
      (tprint-nl "### current page:")
      (when (output-active-p)
        (tprint " (held over for next output)"))
      (show-box (pg:page-list builder))
      (when (> (pg:page-contents builder) pg:+empty+)
        (tprint-nl "total height ")
        (pg:print-totals builder (current-node-printer))
        (tprint-nl " goal height ")
        (print-scaled (pg:raw-page-dimen builder :goal))
        (loop with head = (pg:page-insert-head builder)
              for r = (nd:node-next head) then (nd:node-next r)
              until (eq r head)
              do (print-ln)
                 (tprint-esc "insert")
                 (let* ((class (nd:node-subtype r))
                        (count (tb:count-register eqtb class))
                        (height (nd:page-insert-height r)))
                   (print-int class)
                   (tprint " adds ")
                   (print-scaled (if (= count 1000)
                                     height
                                     (i32 (* (values (ar:x-over-n height 1000)) count))))
                   (when (nd:split-insert-p r)
                     (let ((n 0))
                       (loop for q = (pg:page-list builder) then (nd:node-next q)
                             do (when (and (= (nd:node-id q) nd:+ins+)
                                           (= (nd:node-subtype q) class))
                                  (incf n))
                             until (or (eq q (nd:split-insert-broken-insert r))
                                       (null (nd:node-next q))))
                       (tprint ", #")
                       (print-int n)
                       (tprint " might split")))))))))
