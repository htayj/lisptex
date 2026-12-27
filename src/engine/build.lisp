(in-package #:lisptex.engine)

;;; Building lists (maincontrol.c, the scanning parts of packaging.c).

(defmacro with-pack-errors (&body body)
  `(handler-case (progn ,@body)
     (pk:pack-error (condition)
       (let* ((text (princ-to-string condition))
              (colon (search ": " text)))
         (normal-error (if colon (subseq text 0 colon) "pack")
                       (if colon (subseq text (+ colon 2)) text))))))

;;; The packer and the shaper read TeX's parameters from their own slots.

(defun current-packer ()
  (let ((p packer))
    (setf (pk:packer-printer p) (current-node-printer)
          (pk:packer-hbadness p) (int-par +hbadness-code+)
          (pk:packer-vbadness p) (int-par +vbadness-code+)
          (pk:packer-hfuzz p) (dimen-par +hfuzz-code+)
          (pk:packer-vfuzz p) (dimen-par +vfuzz-code+)
          (pk:packer-overfull-rule p) (dimen-par +overfull-rule-code+)
          (pk:packer-box-max-depth p) (dimen-par +box-max-depth-code+)
          (pk:packer-adjust-spacing p) (int-par +adjust-spacing-code+)
          (pk:packer-math-surround-mode p) (int-par +math-skip-mode-code+)
          (pk:packer-glyph-dimensions-mode p) (int-par +glyph-dimensions-code+)
          (pk:packer-tracing-lost-chars p) (int-par +tracing-lost-chars-code+)
          (pk:packer-text-direction p) (int-par +text-direction-code+)
          (pk:packer-body-direction p) (int-par +body-direction-code+)
          (pk:packer-line p) (current-line))
    (refresh-packer-hooks p)
    p))

(defun current-shaper ()
  (let ((s shaper))
    (setf (sh:shaper-hyphen-penalty s) (int-par +hyphen-penalty-code+)
          (sh:shaper-ex-hyphen-penalty s) (int-par +ex-hyphen-penalty-code+)
          (sh:shaper-automatic-hyphen-penalty s) (int-par +automatic-hyphen-penalty-code+)
          (sh:shaper-exception-penalty s) (int-par +exception-penalty-code+)
          (sh:shaper-hyphen-penalty-mode s) (int-par +hyphen-penalty-mode-code+)
          (sh:shaper-ex-hyphen-char s) (int-par +ex-hyphen-char-code+)
          (sh:shaper-automatic-hyphen-mode s) (int-par +automatic-hyphen-mode-code+)
          (sh:shaper-compound-hyphen-mode s) (int-par +compound-hyphen-mode-code+)
          (sh:shaper-hyphenation-bounds s) (int-par +hyphenation-bounds-code+)
          (sh:shaper-first-valid-language s) (int-par +first-valid-language-code+)
          (sh:shaper-discretionary-ligature-mode s) (int-par +discretionary-ligature-mode-code+))
    s))

(defun initialize-builder ()
  (initialize-nest)
  (initialize-fonts)
  (setf languages (hy:make-language-table)
        node-printer (make-instance 'node-printer)
        packer (pk:make-packer :fonts font-table)
        shaper (sh:make-shaper
                :find-font (fl:shaper-font font-table)
                :hyphen-char #'font-hyphen-char
                :languages languages)
        adjust-head (nd:make-static-node nd:+temp+)
        pre-adjust-head (nd:make-static-node nd:+temp+))
  (setf (pk:packer-hyphenate packer) #'new-hyphenation
        (pk:packer-ligkern packer) #'new-ligkern)
  (initialize-page-builder)
  (initialize-shipper)
  (nd:reset-node-usage)
  (setf text-dir-ptr (new-dir 0)))

;;; Languages: the hyphenation module keeps its own copy of the \lccode table.

(defun sync-lc-codes ()
  (tb:map-changed-lc-codes (lambda (code value) (hy:set-lc-code code value languages)) eqtb))

(defun language-object (n)
  (sync-lc-codes)
  (hy:get-language n languages (plusp (int-par +saving-hyph-codes-code+))))

(defun engine-abort (message)
  "A failed assertion ends LuaTeX at once."
  (update-terminal)
  (let ((error-output (sb-sys:make-fd-stream 2 :output t :buffering :none)))
    (format error-output "lisptex: assertion failed: ~A~%" message))
  (error 'pr:engine-exit :code 134))

(defmacro with-shape-errors (&body body)
  "A broken exception is a TeX error; one that reaches past the end of the list is where LuaTeX
stops with a failed assertion."
  `(handler-bind ((sh:shape-error
                    (lambda (condition)
                      (let ((restart (find-restart 'continue condition))
                            (message (princ-to-string condition)))
                        (cond (restart
                               (error-with message
                                           "Exception discretionaries should contain three pairs of braced items."
                                           "No intervening spaces are allowed.")
                               (invoke-restart restart))
                              (t (engine-abort message)))))))
     ,@body))

(defun new-hyphenation (head tail)
  (when (and head (nd:node-next head))
    (sync-lc-codes)
    (let ((hook (list-callback "hyphenate")))
      (with-shape-errors
        (sh:new-hyphenation (current-shaper) head tail hook))
      (when (functionp hook)
        (current-packer)))))

(defun new-ligkern (head tail)
  (let ((lig (list-callback "ligaturing"))
        (kern (list-callback "kerning")))
    (prog1
        (with-shape-errors
          (sh:new-ligkern (current-shaper) head tail
                          :ligaturing lig
                          :kerning kern))
      (when (or (functionp lig) (functionp kern))
        (current-packer)))))

;;; Directions

(defun new-dir (direction)
  (let ((node (nd:new-node nd:+dir+)))
    (setf (nd:dir-direction node) direction
          (nd:dir-level node) (cur-level))
    node))

(defun update-text-dir-ptr (value)
  (if (= (nd:dir-level text-dir-ptr) (cur-level))
      (setf (nd:dir-direction text-dir-ptr) value)
      (let ((node (new-dir value)))
        (setf (nd:node-next node) text-dir-ptr
              text-dir-ptr node))))

(defun pop-text-dir-ptr ()
  (when (= (nd:dir-level text-dir-ptr) (cur-level))
    (let ((next (nd:node-next text-dir-ptr)))
      (setf (nd:node-next text-dir-ptr) nil)
      (nd:flush-node text-dir-ptr)
      (setf text-dir-ptr next))))

(defun make-local-par-node (kind)
  (let ((node (nd:make-local-par 0
                                 :direction (int-par +par-direction-code+)
                                 :inter-penalty (int-par +local-inter-line-penalty-code+)
                                 :broken-penalty (int-par +local-broken-penalty-code+)
                                 :left-box (equiv +local-left-box-base+)
                                 :right-box (equiv +local-right-box-base+))))
    (run-insert-local-par node kind)
    node))

(defun fixup-directions ()
  (let ((no-whatsits (int-par +no-local-whatsits-code+))
        (no-dirs (int-par +no-local-dirs-code+))
        (direction (int-par +text-direction-code+)))
    (pop-text-dir-ptr)
    (tb:unsave eqtb)
    (when (= (abs mode) +hmode+)
      (when (/= no-dirs 0)
        (tail-append (new-dir (int-par +text-direction-code+)))
        (setf (nd:dir-direction cur-tail) direction
              (nd:node-subtype cur-tail) +cancel-dir+))
      (when (/= no-whatsits 0)
        (tail-append (make-local-par-node +hmode-par-par-code+))))))

(defun fixup-directions-only ()
  (let ((no-dirs (int-par +no-local-dirs-code+))
        (direction (int-par +text-direction-code+)))
    (pop-text-dir-ptr)
    (when (/= no-dirs 0)
      (tail-append (new-dir (int-par +text-direction-code+)))
      (setf (nd:dir-direction cur-tail) direction
            (nd:node-subtype cur-tail) +cancel-dir+))))

(defun assign-direction (p value)
  "The direction parameters; \\textdir and \\linedir leave nodes in a horizontal list."
  (cond
    ((or (= p (+ +int-base+ +text-direction-code+))
         (= p (+ +int-base+ +line-direction-code+)))
     (let ((check-glue (= p (+ +int-base+ +line-direction-code+))))
       (cond ((= (abs mode) +hmode+)
              (when (> (int-par +no-local-dirs-code+) 0)
                (cond ((and check-glue (nd:glue-p cur-tail))
                       (let ((prev (nd:node-prev cur-tail))
                             (dirn (new-dir (int-par +text-direction-code+))))
                         (setf (nd:node-subtype dirn) +cancel-dir+)
                         (nd:couple-nodes prev dirn)
                         (nd:couple-nodes dirn cur-tail)))
                      (t (tail-append (new-dir (int-par +text-direction-code+)))
                         (setf (nd:node-subtype cur-tail) +cancel-dir+))))
              (update-text-dir-ptr value)
              (tail-append (new-dir value))
              (setf (nd:dir-level cur-tail) (cur-level)))
             (t (update-text-dir-ptr value)))
       (tb:eq-word-define eqtb (+ +int-base+ +text-direction-code+) value)
       (tb:eq-word-define eqtb (+ +int-base+ +no-local-dirs-code+)
                          (1+ (int-par +no-local-dirs-code+)))))
    (t (tb:eq-word-define eqtb p value))))

;;; Characters and spaces

(defun adjust-space-factor ()
  (let ((s (tb:sf-code eqtb cur-chr)))
    (cond ((= s 1000) (setf space-factor 1000))
          ((< s 1000) (when (> s 0) (setf space-factor s)))
          ((< space-factor 1000) (setf space-factor 1000))
          (t (setf space-factor s)))))

(defun run-char ()
  (adjust-space-factor)
  (tail-append (new-char (cur-font) cur-chr)))

(defun run-char-num ()
  (scan-char-num)
  (setf cur-chr cur-val)
  (run-char))

(defun glue-zero-p (glue)
  (and (zerop (glue-width glue)) (zerop (glue-stretch glue)) (zerop (glue-shrink glue))))

(defun font-space-glue ()
  (let ((f (cur-font)))
    (make-glue (font-parameter f 2) (font-parameter f 3) (font-parameter f 4))))

(defun app-space ()
  (let ((q nil))
    (cond ((and (>= space-factor 2000) (not (glue-zero-p (glue-par +xspace-skip-code+))))
           (setf q (param-glue +xspace-skip-code+)))
          (t
           (setf q (glue-node (if (glue-zero-p (glue-par +space-skip-code+))
                                  (font-space-glue)
                                  (glue-par +space-skip-code+))))
           (when (>= space-factor 2000)
             (setf (nd:spacing-width q)
                   (i32 (+ (nd:spacing-width q) (font-parameter (cur-font) 7)))))
           (setf (nd:spacing-stretch q)
                 (values (ar:xn-over-d (nd:spacing-stretch q) space-factor 1000))
                 (nd:spacing-shrink q)
                 (values (ar:xn-over-d (nd:spacing-shrink q) 1000 space-factor))
                 (nd:node-subtype q) (1+ +space-skip-code+))))
    (tail-append q)))

(defun run-app-space ()
  (let ((method (int-par +disable-space-code+)))
    (cond ((= method 1))
          ((= method 2) (tail-append (glue-node *zero-glue*)))
          ((and (= (+ (abs mode) cur-cmd) (+ +hmode+ +spacer-cmd+))
                (/= space-factor 1000))
           (app-space))
          (t
           (let ((p (if (glue-zero-p (glue-par +space-skip-code+))
                        (glue-node (font-space-glue))
                        (param-glue +space-skip-code+))))
             (setf (nd:node-subtype p) (1+ +space-skip-code+))
             (tail-append p))))))

(defun run-boundary ()
  (let ((n (nd:new-node nd:+boundary+ cur-chr)))
    (when (or (eql cur-chr 1) (eql cur-chr 2))
      (scan-int)
      (setf (nd:boundary-value n) cur-val))
    (tail-append n)))

(defun run-char-ghost ()
  (let ((left (eql cur-chr 0)))
    (get-x-token)
    (when (or (= cur-cmd +letter-cmd+) (= cur-cmd +other-char-cmd+)
              (= cur-cmd +char-given-cmd+) (= cur-cmd +char-num-cmd+))
      (let ((p (new-glyph (cur-font) cur-chr)))
        (when p
          (setf (nd:node-subtype p)
                (logior (nd:node-subtype p) 4 (if left 8 16)))
          (tail-append p))))))

;;; Rules, glue, kerns, penalties

(defun scan-rule-spec ()
  (let* ((cmd cur-cmd)
         (empty (or (= cmd +no-vrule-cmd+) (= cmd +no-hrule-cmd+)))
         (vertical (or (= cmd +vrule-cmd+) (= cmd +no-vrule-cmd+)))
         (q (nd:new-rule (if empty 3 0))))
    (cond (vertical
           (setf (nd:rule-width q) 26214
                 (nd:rule-direction q) (int-par +body-direction-code+)))
          (t
           (setf (nd:rule-height q) 26214
                 (nd:rule-depth q) 0
                 (nd:rule-direction q) (int-par +text-direction-code+))))
    (loop
      (cond ((scan-keyword "width") (scan-normal-dimen) (setf (nd:rule-width q) cur-val))
            ((scan-keyword "height") (scan-normal-dimen) (setf (nd:rule-height q) cur-val))
            ((scan-keyword "depth") (scan-normal-dimen) (setf (nd:rule-depth q) cur-val))
            (t (return))))
    q))

(defun run-rule ()
  (tail-append (scan-rule-spec))
  (cond ((= (abs mode) +vmode+) (setf prev-depth +ignore-depth+))
        ((= (abs mode) +hmode+) (setf space-factor 1000))))

(defun append-glue ()
  (let* ((s cur-chr)
         (glue (case s
                 (0 *fil-glue*)
                 (1 *fill-glue*)
                 (2 *ss-glue*)
                 (3 *fil-neg-glue*)
                 (4 (scan-glue +glue-val+) cur-val)
                 (t (scan-glue +mu-val+) cur-val))))
    (tail-append (glue-node glue))
    (when (> s 4)
      (setf (nd:node-subtype cur-tail) +mu-glue+))))

(defun append-kern ()
  (let ((s cur-chr))
    (scan-dimen (eql s +mu-glue+) nil nil)
    (tail-append (nd:new-kern cur-val s))))

(defun append-penalty ()
  (scan-int)
  (tail-append (nd:new-penalty cur-val +user-penalty+))
  (when (= mode +vmode+)
    (checked-page-filter "penalty")
    (build-page)))

;;; Groups

(defun run-left-brace ()
  (begin-group +simple-group+))

(defun run-begin-group ()
  (begin-group +semi-simple-group+))

(defun run-end-group ()
  (if (= (cur-group) +semi-simple-group+)
      (fixup-directions)
      (off-save)))

(defun push-saved (type level value)
  (tb:set-saved-record eqtb 0 type level value)
  (incf (tb:save-ptr eqtb)))

(defun insert-par-token ()
  (back-input)
  (setf cur-tok par-token)
  (back-input)
  (setf (tk:level-token-type (top-level)) +token-inserted+))

(defun extra-right-brace ()
  (let ((group (cur-group)))
    (print-err "Extra }, or forgotten ")
    (cond ((= group +semi-simple-group+) (tprint-esc "endgroup"))
          ((= group +math-shift-group+) (print-char 36))
          (t (tprint-esc "right")))
    (help "I've deleted a group-closing symbol because it seems to be"
          "spurious, as in `$x}$'. But perhaps the } is legitimate and"
          "you forgot something else, as in `\\hbox{$x}'. In such cases"
          "the way to recover is to insert both the forgotten and the"
          "deleted material, e.g., by typing `I$}'.")
    (tex-error)
    (incf (tk:input-align-state in))))

(defun finish-insert-group ()
  (end-graf +insert-group+)
  (let ((q (glue-node (glue-par +split-top-skip-code+)))
        (d (dimen-par +split-max-depth-code+))
        (f (int-par +floating-penalty-code+)))
    (tb:unsave eqtb)
    (decf (tb:save-ptr eqtb))
    (let ((p (pk:vpack (current-packer) (nd:node-next cur-head)))
          (type (tb:saved-type eqtb 0))
          (value (tb:saved-value eqtb 0)))
      (pop-nest)
      (cond ((= type +saved-insert+)
             (tail-append (nd:new-node nd:+ins+ value))
             (setf (nd:ins-height cur-tail) (i32 (+ (nd:box-height p) (nd:box-depth p)))
                   (nd:ins-list cur-tail) (nd:box-list p)
                   (nd:ins-split-top cur-tail) q
                   (nd:ins-depth cur-tail) d
                   (nd:ins-cost cur-tail) f))
            ((= type +saved-adjust+)
             (tail-append (nd:new-node nd:+adjust+ value))
             (setf (nd:adjust-list cur-tail) (nd:box-list p))
             (nd:flush-node q))
            (t (confusion "insert_group")))
      (setf (nd:box-list p) nil)
      (nd:flush-node p)
      (when (= (nest-ptr) 0)
        (checked-page-filter "insert")
        (build-page)))))

(defun handle-right-brace ()
  (let ((group (cur-group))
        (par-context (int-par +partoken-context-code+)))
    (flet ((par-first (limit) (and (> par-context limit) (= mode +hmode+))))
      (cond
        ((= group +simple-group+) (fixup-directions))
        ((= group +bottom-level+)
         (print-err "Too many }'s")
         (help "You've closed more groups than you opened."
               "Such booboos are generally harmless, so keep going.")
         (tex-error))
        ((or (= group +semi-simple-group+) (= group +math-shift-group+)
             (= group +math-left-group+))
         (extra-right-brace))
        ((= group +hbox-group+)
         (when (/= 0 (int-par +fixup-boxes-code+))
           (fixup-directions-only))
         (package-box 0))
        ((= group +adjusted-hbox-group+)
         (setf (pk:packer-adjust-tail packer) adjust-head
               (pk:packer-pre-adjust-tail packer) pre-adjust-head)
         (package-box 0))
        ((= group +vbox-group+)
         (cond ((par-first 0) (insert-par-token))
               (t (end-graf +vbox-group+)
                  (package-box 0))))
        ((= group +vtop-group+)
         (cond ((par-first 0) (insert-par-token))
               (t (end-graf +vtop-group+)
                  (package-box :vtop))))
        ((= group +insert-group+)
         (if (par-first 1)
             (insert-par-token)
             (finish-insert-group)))
        ((= group +output-group+)
         (if (par-first 1)
             (insert-par-token)
             (resume-after-output)))
        ((= group +disc-group+) (build-discretionary))
        ((= group +local-box-group+) (build-local-box))
        ((= group +align-group+)
         (back-input)
         (setf cur-tok (+ +cs-token-flag+ +frozen-cr+))
         (print-err "Missing \\cr inserted")
         (help "I'm guessing that you meant to end an alignment here.")
         (ins-error))
        ((= group +no-align-group+)
         (cond ((par-first 1) (insert-par-token))
               (t (end-graf +no-align-group+)
                  (tb:unsave eqtb)
                  (align-peek))))
        ((= group +vcenter-group+)
         (cond ((par-first 0) (insert-par-token))
               (t (end-graf +vcenter-group+)
                  (finish-vcenter))))
        ((= group +math-choice-group+) (build-choices))
        ((= group +math-group+) (close-math-group))
        (t (confusion "rightbrace"))))))

(defun finish-vcenter ()
  (tb:unsave eqtb)
  (decf (tb:save-ptr eqtb))
  (let ((p (pk:vpack (current-packer) (nd:node-next cur-head)
                     :size (tb:saved-value eqtb 0)
                     :mode (if (= (tb:saved-level eqtb 0) 0) :exactly :additional))))
    (pop-nest)
    (tail-append (math-vcenter-group p))))

;;; Boxes

(defun normal-paragraph ()
  (when (/= (int-par +looseness-code+) 0)
    (tb:eq-word-define eqtb (+ +int-base+ +looseness-code+) 0))
  (when (/= (dimen-par +hang-indent-code+) 0)
    (tb:eq-word-define eqtb (+ +dimen-base+ +hang-indent-code+) 0))
  (when (/= (int-par +hang-after-code+) 1)
    (tb:eq-word-define eqtb (+ +int-base+ +hang-after-code+) 1))
  (when (equiv +par-shape-loc+)
    (tb:eq-define eqtb +par-shape-loc+ +shape-ref-cmd+ nil))
  (when (equiv +inter-line-penalties-loc+)
    (tb:eq-define eqtb +inter-line-penalties-loc+ +shape-ref-cmd+ nil))
  (when (> (int-par +shape-mode-code+) 0)
    (tb:eq-word-define eqtb (+ +int-base+ +shape-mode-code+) 0)))

(defun scan-spec (group)
  (let ((spec-code 1)
        (done nil))
    (loop do (get-x-token)
          while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
    (cond ((= cur-cmd +left-brace-cmd+)
           (setf cur-val 0
                 done t))
          (t (back-input)
             (cond ((scan-keyword "to")
                    (setf spec-code 0)
                    (scan-normal-dimen))
                   ((scan-keyword "spread") (scan-normal-dimen))
                   (t (setf cur-val 0)))))
    (push-saved +saved-boxspec+ spec-code cur-val)
    (tb:new-save-level eqtb group)
    (unless done (scan-left-brace))))

(defun check-dir-value (value)
  (when (or (< value 0) (> value 3))
    (setf cur-val 0)))

(defun scan-full-spec (group spec-direction just-pack)
  (let* ((cache (nd:current-attributes))
         (attr-list cache)
         (attr-done nil)
         (dir-done nil)
         (context (tb:saved-value eqtb 0))
         (spec-code 1)
         (done nil))
    (loop do (get-x-token)
          while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
    (cond
      ((= cur-cmd +left-brace-cmd+)
       (setf cur-val 0
             done t))
      (t
       (back-input)
       (block keywords
         (flet ((continue-scanning ()
                  (loop while (or (= cur-cmd +relax-cmd+) (= cur-cmd +spacer-cmd+))
                        do (get-x-token)
                           (cond ((= cur-cmd +left-brace-cmd+)
                                  (setf cur-val 0
                                        spec-code 1
                                        done t)
                                  (return-from keywords))
                                 ((and (/= cur-cmd +relax-cmd+) (/= cur-cmd +spacer-cmd+))
                                  (back-input)
                                  (return))))))
           (loop
             (cond
               ((scan-keyword "attr")
                (scan-register-num)
                (let ((i cur-val))
                  (scan-optional-equals)
                  (scan-int)
                  (unless attr-done
                    (unless cache
                      (normal-error "nodes" "trying to set an attribute fails, case 1"))
                    (setf attr-list (nd:copy-attributes cache)
                          attr-done t))
                  (setf attr-list (nd:set-list-attribute attr-list i cur-val)))
                (continue-scanning))
               ((and (not dir-done) (scan-keyword "bdir"))
                (scan-int)
                (check-dir-value cur-val)
                (setf spec-direction cur-val
                      dir-done t)
                (continue-scanning))
               ((and (not dir-done) (scan-keyword "dir"))
                (scan-direction)
                (setf spec-direction cur-val
                      dir-done t)
                (continue-scanning))
               ((scan-keyword "to")
                (setf spec-code 0)
                (scan-normal-dimen)
                (return))
               ((scan-keyword "spread")
                (scan-normal-dimen)
                (return))
               (t (setf cur-val 0)
                  (return))))))))
    (tb:set-saved-record eqtb 0 +saved-boxcontext+ 0 context)
    (tb:set-saved-record eqtb 1 +saved-boxspec+ spec-code cur-val)
    (cond ((/= spec-direction -1)
           (tb:set-saved-record eqtb 2 +saved-boxdir+ 0 (cons spec-direction text-dir-ptr))
           (setf text-dir-ptr (new-dir spec-direction)))
          (t (tb:set-saved-record eqtb 2 +saved-boxdir+ 0 (cons spec-direction nil))))
    (tb:set-saved-record eqtb 3 +saved-boxattr+ 0 attr-list)
    (tb:set-saved-record eqtb 4 +saved-boxpack+ 0 just-pack)
    (incf (tb:save-ptr eqtb) 5)
    (tb:new-save-level eqtb group)
    (unless done (scan-left-brace))
    (tb:eq-word-define eqtb (+ +int-base+ +body-direction-code+) spec-direction)
    (tb:eq-word-define eqtb (+ +int-base+ +par-direction-code+) spec-direction)
    (tb:eq-word-define eqtb (+ +int-base+ +text-direction-code+) spec-direction)))

(defun package-box (c)
  (let ((group (cur-group))
        (d (dimen-par +box-max-depth-code+)))
    (tb:unsave eqtb)
    (decf (tb:save-ptr eqtb) 5)
    (let ((context (tb:saved-value eqtb 0))
          (size (tb:saved-value eqtb 1))
          (pack-mode (if (= (tb:saved-level eqtb 1) 0) :exactly :additional))
          (direction (car (tb:saved-value eqtb 2)))
          (saved-dir (cdr (tb:saved-value eqtb 2)))
          (attributes (tb:saved-value eqtb 3))
          (just-pack (tb:saved-value eqtb 4))
          (p (current-packer)))
      (setf (pk:packer-box-max-depth p) d)
      (setf cur-box
            (with-pack-errors
              (cond ((= mode (- +hmode+))
                     (pk:package-hbox p cur-head cur-tail
                                      :size size :mode pack-mode :direction direction
                                      :group group :just-pack just-pack
                                      :attributes attributes))
                    ((eq c :vtop)
                     (pk:package-vtop p cur-head
                                      :size size :mode pack-mode :direction direction
                                      :group group :just-pack just-pack
                                      :attributes attributes))
                    (t
                     (pk:package-vbox p cur-head
                                      :size size :mode pack-mode :direction direction
                                      :group group :just-pack just-pack
                                      :attributes attributes)))))
      (setf last-badness (pk:packer-last-badness p))
      (when saved-dir
        (nd:flush-node-list text-dir-ptr)
        (setf text-dir-ptr saved-dir))
      (setf (nd:node-next cur-head) nil)
      (pop-nest)
      (box-end context))))

(defun append-list (head tail)
  (nd:couple-nodes cur-tail (nd:node-next head))
  (setf cur-tail tail
        (nd:node-next head) nil))

(defun mirrored-box-p (box)
  (declare (ignore box))
  nil)

(defun append-to-vlist (box location)
  (multiple-value-bind (handled result next-depth) (run-append-to-vlist box location prev-depth)
    (cond
      (handled
       (loop while result
             do (let ((next (nd:node-next result)))
                  (nd:couple-nodes cur-tail result)
                  (setf cur-tail result
                        result next)))
       (when next-depth (setf prev-depth next-depth)))
      (t
       (let ((mirrored (mirrored-box-p box)))
         (when (> prev-depth +ignore-depth+)
           (let ((d (i32 (- (glue-width (glue-par +baseline-skip-code+)) prev-depth
                            (if mirrored (nd:box-depth box) (nd:box-height box))))))
             (cond ((< d (dimen-par +line-skip-limit-code+))
                    (tail-append (param-glue +line-skip-code+)))
                   (t (tail-append (param-glue +baseline-skip-code+))
                      (setf (nd:spacing-width cur-tail) d)))))
         (tail-append box)
         (setf prev-depth (if mirrored (nd:box-height box) (nd:box-depth box))))))))

(defun box-end (context)
  (cond
    ((< context +box-flag+)
     (when cur-box
       (setf (nd:box-shift cur-box) context)
       (cond
         ((= (abs mode) +vmode+)
          (let ((pre-tail (pk:packer-pre-adjust-tail packer))
                (tail (pk:packer-adjust-tail packer)))
            (when pre-tail
              (unless (eq pre-adjust-head pre-tail)
                (append-list pre-adjust-head pre-tail))
              (setf (pk:packer-pre-adjust-tail packer) nil))
            (append-to-vlist cur-box "box")
            (when tail
              (unless (eq adjust-head tail)
                (append-list adjust-head tail))
              (setf (pk:packer-adjust-tail packer) nil)))
          (when (> mode 0)
            (checked-page-filter "box")
            (build-page)))
         (t
          (if (= (abs mode) +hmode+)
              (setf space-factor 1000)
              (setf cur-box (new-sub-box cur-box)))
          (tail-append cur-box)))))
    ((< context +ship-out-flag+)
     (if (< context +global-box-flag+)
         (tb:eq-define eqtb (+ +box-base+ (- context +box-flag+)) +box-ref-cmd+ cur-box)
         (tb:geq-define eqtb (+ +box-base+ (- context +global-box-flag+)) +box-ref-cmd+
                        cur-box)))
    ((= context +lua-scan-flag+)
     (decf local-level))
    (cur-box
     (cond
       ((>= context +leader-flag+)
        (loop do (get-x-token)
              while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
        (cond ((or (and (= cur-cmd +hskip-cmd+) (/= (abs mode) +vmode+))
                   (and (= cur-cmd +vskip-cmd+) (= (abs mode) +vmode+)))
               (append-glue)
               (setf (nd:node-subtype cur-tail) (- context (- +leader-flag+ +a-leaders+))
                     (nd:glue-leader cur-tail) cur-box))
              (t
               (print-err "Leaders not followed by proper glue")
               (help "You should say `\\leaders <box or rule><hskip or vskip>'."
                     "I found the <box or rule>, but there's no suitable"
                     "<hskip or vskip>, so I'm ignoring these leaders.")
               (back-error)
               (nd:flush-node-list cur-box))))
       (t
        (when (/= context +ship-out-flag+)
          (normal-error "scanner" "shipout expected"))
        (ship-out cur-box))))))

(defun scan-box (context)
  (loop do (get-x-token)
        while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
  (cond ((= cur-cmd +make-box-cmd+) (begin-box context))
        ((and (>= context +leader-flag+)
              (or (= cur-cmd +hrule-cmd+) (= cur-cmd +vrule-cmd+)
                  (= cur-cmd +no-hrule-cmd+) (= cur-cmd +no-vrule-cmd+)))
         (setf cur-box (scan-rule-spec))
         (box-end context))
        (t
         (print-err "A <box> was supposed to be here")
         (help "I was expecting to see \\hbox or \\vbox or \\copy or \\box or"
               "something like that. So you might find something missing in"
               "your output. But keep trying; you can fix this later.")
         (back-error)
         (when (= context +lua-scan-flag+)
           (setf cur-box nil)
           (box-end context)))))

(defmethod tb:host-destroy ((host environment) command value)
  "eq_destroy for a box: the list a register or a local box held is freed, and with it the
registry references of its literals."
  (when (and (= command +box-ref-cmd+) (nd:node-p value) (not (nd:node-freed value)))
    (nd:flush-node-list value)))

(defun box-reg (n)
  (equiv (+ +box-base+ n)))

(defun (setf box-reg) (value n)
  (setf (equiv (+ +box-base+ n)) value))

(defun you-cant ()
  (print-err "You can't use `")
  (print-cmd-chr cur-cmd cur-chr)
  (tprint "' in ")
  (tprint (mode-name mode)))

(defun last-box ()
  (cond
    ((= (abs mode) +mmode+)
     (you-cant)
     (help "Sorry; this \\lastbox will be void.")
     (tex-error)
     nil)
    ((and (= mode +vmode+) (eq cur-head cur-tail))
     (you-cant)
     (help "Sorry...I usually can't take things from the current page."
           "This \\lastbox will therefore be void.")
     (tex-error)
     nil)
    ((and (not (eq cur-head cur-tail))
          (or (= (nd:node-id cur-tail) nd:+hlist+) (= (nd:node-id cur-tail) nd:+vlist+)))
     (let ((q (nd:node-prev cur-tail))
           (box cur-tail))
       (when (or (null q) (not (eq (nd:node-next q) box)))
         (setf q cur-head)
         (loop until (eq (nd:node-next q) box)
               do (setf q (nd:node-next q))))
       (nd:uncouple-node box)
       (setf (nd:box-shift box) 0
             cur-tail q
             (nd:node-next q) nil)
       box))
    (t nil)))

(defun begin-box (context)
  (let ((code cur-chr))
    (cond
      ((eql code +box-code+)
       (scan-register-num)
       (setf cur-box (box-reg cur-val)
             (box-reg cur-val) nil)
       (box-end context))
      ((eql code +copy-code+)
       (scan-register-num)
       (setf cur-box (nd:copy-node-list (box-reg cur-val)))
       (box-end context))
      ((eql code +last-box-code+)
       (setf cur-box (last-box))
       (box-end context))
      ((eql code +vsplit-code+)
       (scan-register-num)
       (let ((n cur-val)
             (split-mode :exactly))
         (cond ((scan-keyword "upto") (setf split-mode :additional))
               ((not (scan-keyword "to"))
                (print-err "Missing `to' inserted")
                (help "I'm working on `\\vsplit<box number> to <dimen>';"
                      "will look for the <dimen> next.")
                (tex-error)))
         (scan-normal-dimen)
         (setf cur-box (split-box n cur-val split-mode)))
       (box-end context))
      (t
       (let* ((key (prim-key +make-box-cmd+ code))
              (just-pack (and (member key '(:tpack :vpack :hpack)) t))
              (kind (ecase key
                      ((:vtop :tpack) :vtop)
                      ((:vbox :vpack) :vbox)
                      ((:hbox :hpack) :hbox)))
              (spec-direction (cond ((= (abs mode) +vmode+) (int-par +body-direction-code+))
                                    ((= (abs mode) +hmode+) (int-par +text-direction-code+))
                                    (t (int-par +math-direction-code+)))))
         (tb:set-saved-record eqtb 0 +saved-boxcontext+ 0 context)
         (cond ((eq kind :hbox)
                (scan-full-spec (if (and (< context +box-flag+) (= (abs mode) +vmode+))
                                    +adjusted-hbox-group+
                                    +hbox-group+)
                                spec-direction just-pack))
               (t
                (scan-full-spec (if (eq kind :vbox) +vbox-group+ +vtop-group+)
                                spec-direction just-pack)
                (normal-paragraph)))
         (push-nest)
         (tb:eq-word-define eqtb (+ +int-base+ +no-local-dirs-code+) 0)
         (cond ((eq kind :hbox)
                (setf mode (- +hmode+)
                      space-factor 1000)
                (when (equiv +every-hbox-loc+)
                  (begin-token-list (equiv +every-hbox-loc+) +token-every-hbox-text+)))
               (t
                (setf mode (- +vmode+)
                      prev-depth +ignore-depth+)
                (when (equiv +every-vbox-loc+)
                  (begin-token-list (equiv +every-vbox-loc+) +token-every-vbox-text+)))))))))

(defun run-move ()
  (let ((left-or-up (eql cur-chr 0)))
    (scan-normal-dimen)
    (scan-box (if left-or-up cur-val (- cur-val)))))

(defun run-leader-ship ()
  (scan-box (+ (- +leader-flag+ +a-leaders+) cur-chr)))

(defun run-make-box ()
  (begin-box 0))

(defun run-box-dir ()
  (scan-register-num)
  (let ((box (box-reg cur-val)))
    (scan-optional-equals)
    (scan-direction)
    (when box (setf (nd:box-direction box) cur-val))))

(defun run-box-direction ()
  (scan-register-num)
  (let ((box (box-reg cur-val)))
    (scan-optional-equals)
    (scan-int)
    (check-dir-value cur-val)
    (when box (setf (nd:box-direction box) cur-val))))

;;; Paragraph starts and ends

(defun new-graf (indented)
  (when (or (= mode +vmode+) (not (eq cur-head cur-tail)))
    (tail-append (param-glue +par-skip-code+)))
  (setf indented (run-new-graf-callback mode indented))
  (setf prev-graf 0)
  (push-nest)
  (setf mode +hmode+
        space-factor 1000)
  (tail-append (make-local-par-node +new-graf-par-code+))
  (let ((q cur-tail))
    (when indented
      (let ((p (nd:new-null-box (int-par +par-direction-code+))))
        (setf (nd:box-width p) (dimen-par +par-indent-code+)
              (nd:node-subtype p) +indent-list+)
        (tail-append p)))
    (loop for rover = text-dir-ptr then (nd:node-next rover)
          while rover
          do (when (or (nd:node-next rover)
                       (/= (nd:dir-direction rover) (int-par +par-direction-code+)))
               (let ((dir (new-dir (nd:dir-direction rover))))
                 (try-couple-nodes dir (nd:node-next q))
                 (nd:couple-nodes q dir))))
    (setf cur-tail (nd:tail-of-list cur-head)))
  (when (equiv +every-par-loc+)
    (begin-token-list (equiv +every-par-loc+) +token-every-par-text+))
  (when (= (nest-ptr) 1)
    (checked-page-filter "new_graf")
    (build-page)))

(defun indent-in-hmode ()
  (when (> cur-chr 0)
    (let ((p (nd:new-null-box (int-par +text-direction-code+))))
      (setf (nd:box-width p) (dimen-par +par-indent-code+))
      (if (= (abs mode) +hmode+)
          (setf space-factor 1000)
          (setf p (new-sub-box p)))
      (tail-append p))))

(defun run-start-par-vmode ()
  (new-graf (> cur-chr 0)))

(defun run-start-par ()
  (unless (eql cur-chr 2)
    (indent-in-hmode)))

(defun run-new-graf ()
  (cond ((and (= cur-cmd +valign-cmd+) (> (int-par +partoken-context-code+) 0)
              (= mode +hmode+))
         (insert-par-token))
        (t (back-input)
           (new-graf t))))

(defun head-for-vmode ()
  (cond ((< mode 0)
         (cond ((and (/= cur-cmd +hrule-cmd+) (/= cur-cmd +no-hrule-cmd+))
                (off-save))
               (t
                (print-err "You can't use `\\hrule' here except with leaders")
                (help "To put a horizontal rule in an hbox or an alignment,"
                      "you should use \\leaders or \\hrulefill (see The TeXbook).")
                (tex-error))))
        (t (insert-par-token))))

(defun only-dirs-p (node)
  (loop while node
        do (if (or (= (nd:node-id node) nd:+local-par+) (= (nd:node-id node) nd:+dir+))
               (setf node (nd:node-next node))
               (return nil))
        finally (return t)))

(defun end-graf (context)
  (when (= mode +hmode+)
    (cond ((eq cur-head cur-tail) (pop-nest))
          ((only-dirs-p (nd:node-next cur-head))
           (nd:flush-node-list (nd:node-next cur-head))
           (pop-nest))
          (t (line-break nil context)))
    (when dir-save
      (nd:flush-node-list dir-save)
      (setf dir-save nil))
    (normal-paragraph)
    (setf error-count 0)))

(defun run-par-end-vmode ()
  (normal-paragraph)
  (when (> mode 0)
    (checked-page-filter "vmode_par")
    (build-page)))

(defun run-par-end-hmode ()
  (when (< (tk:input-align-state in) 0)
    (off-save))
  (end-graf +bottom-level+)
  (when (= mode +vmode+)
    (checked-page-filter "hmode_par")
    (build-page)))

;;; Insertions, adjustments, marks

(defun begin-insert-or-adjust ()
  (cond ((/= cur-cmd +vadjust-cmd+)
         (scan-register-num)
         (when (= cur-val (int-par +output-box-code+))
           (print-err "You can't \\insert")
           (print-int (int-par +output-box-code+))
           (help "I'm changing to \\insert0; box \\outputbox is special.")
           (tex-error)
           (setf cur-val 0))
         (tb:set-saved-record eqtb 0 +saved-insert+ 0 cur-val))
        ((scan-keyword "pre") (tb:set-saved-record eqtb 0 +saved-adjust+ 0 1))
        (t (tb:set-saved-record eqtb 0 +saved-adjust+ 0 0)))
  (incf (tb:save-ptr eqtb))
  (tb:new-save-level eqtb +insert-group+)
  (scan-left-brace)
  (normal-paragraph)
  (push-nest)
  (setf mode (- +vmode+)
        prev-depth +ignore-depth+))

(defun handle-mark ()
  (cond ((eql cur-chr 1)
         (scan-mark-num)
         (dolist (kind '(:top :first :bot :split-first :split-bot))
           (pg:delete-mark (pg:builder-marks page-builder) kind cur-val)))
        (t
         (let ((class 0))
           (unless (eql cur-chr 0)
             (scan-mark-num)
             (setf class cur-val)
             (when (> class biggest-used-mark)
               (setf biggest-used-mark class)))
           (let ((save-status scanner-status)
                 (save-warning warning-index)
                 (save-def-ref def-ref)
                 (tokens (scan-toks nil t))
                 (p (nd:new-node nd:+mark+)))
             (setf scanner-status save-status
                   warning-index save-warning
                   def-ref save-def-ref)
             (setf (nd:mark-class p) class
                   (nd:mark-tokens p) tokens)
             (tail-append p))))))

;;; Removing and unpacking

(defun delete-last ()
  (cond
    ((and (= mode +vmode+) (eq cur-tail cur-head))
     (when (or (/= cur-chr nd:+glue+) last-glue)
       (you-cant)
       (cond ((= cur-chr nd:+kern+)
              (help "Sorry...I usually can't take things from the current page."
                    "Try `I\\kern-\\lastkern' instead."))
             ((/= cur-chr nd:+glue+)
              (help "Sorry...I usually can't take things from the current page."
                    "Perhaps you can make the output routine do it."))
             (t
              (help "Sorry...I usually can't take things from the current page."
                    "Try `I\\vskip-\\lastskip' instead.")))
       (tex-error)))
    ((and (not (glyph-node-p cur-tail)) (= (nd:node-id cur-tail) cur-chr))
     (let ((q cur-head) (p nil))
       (loop
         (setf p q)
         (when (and (not (glyph-node-p q)) (= (nd:node-id q) nd:+disc+) (eq p cur-tail))
           (return-from delete-last))
         (setf q (nd:node-next p))
         (when (eq q cur-tail) (return)))
       (setf (nd:node-next p) nil)
       (nd:flush-node-list cur-tail)
       (setf cur-tail p)))))

(defun unpackage ()
  (block body
    (cond
      ((> cur-chr +copy-code+)
       (try-couple-nodes cur-tail (if (eql cur-chr +last-box-code+)
                                      (pg:take-page-discards page-builder)
                                      (pg:take-split-discards page-builder))))
      (t
       (let ((c cur-chr))
         (scan-register-num)
         (let ((p (box-reg cur-val)))
           (when (null p) (return-from unpackage))
           (when (or (= (abs mode) +mmode+)
                     (and (= (abs mode) +vmode+) (/= (nd:node-id p) nd:+vlist+))
                     (and (= (abs mode) +hmode+) (/= (nd:node-id p) nd:+hlist+)))
             (print-err "Incompatible list can't be unboxed")
             (help "Sorry, Pandora. (You sneaky devil.)"
                   "I refuse to unbox an \\hbox in vertical mode or vice versa."
                   "And I can't open any boxes in math mode.")
             (tex-error)
             (return-from unpackage))
           (cond ((eql c +copy-code+)
                  (try-couple-nodes cur-tail (nd:copy-node-list (nd:box-list p))))
                 (t
                  (try-couple-nodes cur-tail (nd:box-list p))
                  (setf (box-reg cur-val) nil
                        (nd:box-list p) nil)
                  (nd:flush-node p))))))))
  (loop while (nd:node-next cur-tail)
        do (let ((r (nd:node-next cur-tail)))
             (when (and (not (glyph-node-p r)) (= (nd:node-id r) nd:+margin-kern+))
               (try-couple-nodes cur-tail (nd:node-next r))
               (setf (nd:node-next r) nil)
               (nd:flush-node r))
             (setf cur-tail (nd:node-next cur-tail)))))

;;; Italic corrections, discretionaries, accents

(defun append-italic-correction ()
  (when (and (not (eq cur-tail cur-head)) (glyph-node-p cur-tail))
    (let ((p cur-tail))
      (tail-append (nd:new-kern (char-italic (nd:glyph-font p) (nd:glyph-char p))
                                +italic-kern+)))))

(defun append-local-box (kind)
  (incf (tb:save-ptr eqtb))
  (tb:set-saved-record eqtb -1 +saved-boxtype+ 0 kind)
  (tb:new-save-level eqtb +local-box-group+)
  (scan-left-brace)
  (push-nest)
  (setf mode (- +hmode+)
        space-factor 1000))

(defun run-local-box ()
  (append-local-box cur-chr))

(defun build-local-box ()
  (tb:unsave eqtb)
  (let ((kind (tb:saved-value eqtb -1))
        (p (nd:node-next cur-head)))
    (decf (tb:save-ptr eqtb))
    (setf (nd:node-next cur-head) nil)
    (pop-nest)
    (when p
      (new-ligkern p (nd:tail-of-list p))
      (setf p (run-hpack-filter p 0 :additional +local-box-group+ -1 nil))
      (setf p (pk:hpack (current-packer) p)))
    (tb:eq-define eqtb (if (eql kind 0) +local-left-box-base+ +local-right-box-base+)
                  +box-ref-cmd+ p)
    (when (= (abs mode) +hmode+)
      (tail-append (make-local-par-node +local-box-par-code+)))
    (tb:eq-word-define eqtb (+ +int-base+ +no-local-whatsits-code+)
                       (1+ (int-par +no-local-whatsits-code+)))))

(defun hyphen-glyph-list (c)
  (and (> c 0) (new-char (cur-font) c)))

(defun explicit-disc-penalty ()
  (case (int-par +hyphen-penalty-mode-code+)
    ((1 2 8) (int-par +hyphen-penalty-code+))
    ((4 5 6) (int-par +explicit-hyphen-penalty-code+))
    (t (int-par +ex-hyphen-penalty-code+))))

(defun automatic-disc-penalty ()
  (case (int-par +hyphen-penalty-mode-code+)
    ((1 3 6) (int-par +hyphen-penalty-code+))
    ((4 7 8) (int-par +automatic-hyphen-penalty-code+))
    (t (int-par +ex-hyphen-penalty-code+))))

(defun open-disc-group (part)
  (incf (tb:save-ptr eqtb))
  (tb:set-saved-record eqtb -1 +saved-disc+ 0 part)
  (tb:new-save-level eqtb +disc-group+)
  (scan-left-brace)
  (push-nest)
  (setf mode (- +hmode+)
        space-factor 1000))

(defun append-discretionary ()
  (let ((kind cur-chr)
        (language (int-par +cur-lang-code+)))
    (tail-append (nd:new-disc (int-par +hyphen-penalty-code+) kind))
    (flet ((code (reader)
             (let ((object (language-object language)))
               (if object (funcall reader object) -1))))
      (cond
        ((eql kind 1)
         (let ((pre (hyphen-glyph-list (code #'hy:lang-pre-hyphen-char)))
               (post (hyphen-glyph-list (code #'hy:lang-post-hyphen-char))))
           (when pre (nd:attach-disc-part cur-tail :pre pre))
           (when post (nd:attach-disc-part cur-tail :post post)))
         (setf (nd:disc-penalty cur-tail) (explicit-disc-penalty)))
        ((eql kind 2)
         (let* ((c (code #'hy:lang-pre-exhyphen-char))
                (pre (hyphen-glyph-list (if (<= c 0) (int-par +ex-hyphen-char-code+) c)))
                (post (hyphen-glyph-list (code #'hy:lang-post-exhyphen-char)))
                (replace (hyphen-glyph-list (int-par +ex-hyphen-char-code+))))
           (when pre (nd:attach-disc-part cur-tail :pre pre))
           (when post (nd:attach-disc-part cur-tail :post post))
           (when replace (nd:attach-disc-part cur-tail :replace replace)))
         (setf (nd:disc-penalty cur-tail) (automatic-disc-penalty)))
        (t
         (when (scan-keyword "penalty")
           (scan-int)
           (setf (nd:disc-penalty cur-tail) cur-val))
         (open-disc-group 0))))))

(defun build-discretionary ()
  (tb:unsave eqtb)
  (let ((q cur-head)
        (p (nd:node-next cur-head))
        (n 0))
    (loop while p
          do (when (and (not (glyph-node-p p)) (> (nd:node-id p) nd:+rule+)
                        (/= (nd:node-id p) nd:+kern+))
               (print-err "Improper discretionary list")
               (help "Discretionary lists must contain only boxes and kerns.")
               (tex-error)
               (begin-diagnostic)
               (tprint-nl "The following discretionary sublist has been deleted:")
               (show-box p)
               (end-diagnostic t)
               (nd:flush-node-list p)
               (setf (nd:node-next q) nil)
               (return))
             (setf (nd:node-prev p) q
                   q p
                   p (nd:node-next q))
             (incf n))
    (setf p (nd:node-next cur-head))
    (setf (nd:node-next cur-head) nil)
    (pop-nest)
    (let ((part (tb:saved-value eqtb -1)))
      (case part
        (0 (when (> n 0) (nd:attach-disc-part cur-tail :pre p)))
        (1 (when (> n 0) (nd:attach-disc-part cur-tail :post p)))
        (t
         (cond ((and (> n 0) (= (abs mode) +mmode+))
                (print-err "Illegal math \\discretionary")
                (help "Sorry: The third part of a discretionary break must be"
                      "empty, in math formulas. I had to delete your third part.")
                (nd:flush-node-list p)
                (tex-error))
               ((> n 0) (nd:attach-disc-part cur-tail :replace p)))
         (decf (tb:save-ptr eqtb))
         (return-from build-discretionary)))
      (tb:set-saved-record eqtb -1 +saved-disc+ 0 (1+ part))
      (tb:new-save-level eqtb +disc-group+)
      (scan-left-brace)
      (push-nest)
      (setf mode (- +hmode+)
            space-factor 1000))))

(defun do-assignments ()
  (loop
    (loop do (get-x-token)
          while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
    (when (<= cur-cmd +max-non-prefixed-command-cmd+)
      (return))
    (setf set-box-allowed nil)
    (prefixed-command)
    (setf set-box-allowed t)))

(defun make-accent ()
  (scan-char-num)
  (let* ((f (cur-font))
         (p (new-glyph f cur-val)))
    (when p
      (let ((x (font-parameter f 5))
            (s (/ (float (font-parameter f 1) 1d0) 65536d0))
            (a (char-width f (nd:glyph-char p)))
            (q nil))
        (do-assignments)
        (setf f (cur-font))
        (cond ((or (= cur-cmd +letter-cmd+) (= cur-cmd +other-char-cmd+)
                   (= cur-cmd +char-given-cmd+))
               (setf q (new-glyph f cur-chr)))
              ((= cur-cmd +char-num-cmd+)
               (scan-char-num)
               (setf q (new-glyph f cur-val)))
              (t (back-input)))
        (when q
          (let ((tt (/ (float (font-parameter f 1) 1d0) 65536d0))
                (w (char-width f (nd:glyph-char q)))
                (h (max 0 (char-height f (nd:glyph-char q)))))
            (when (/= h x)
              (setf p (pk:hpack (current-packer) p))
              (setf (nd:box-shift p) (- x h)))
            (let* ((delta (c-round (+ (/ (float (- w a) 1d0) 2d0) (* h tt) (- (* x s)))))
                   (r (nd:new-kern delta +accent-kern+)))
              (tail-append r)
              (tail-append p)
              (tail-append (nd:new-kern (- (- a) delta) +accent-kern+))
              (setf p q))))
        (tail-append p)
        (setf space-factor 1000)))))

(defun c-round (x)
  "C's round on a double: halves go away from zero."
  (if (minusp x)
      (- (floor (+ (- x) 0.5d0)))
      (floor (+ x 0.5d0))))

;;; Errors of main control

(defun insert-dollar-sign ()
  (back-input)
  (setf cur-tok (tok +math-shift-cmd+ #\$))
  (print-err "Missing $ inserted")
  (help "I've inserted a begin-math/end-math symbol since I think"
        "you left one out. Proceed, with fingers crossed.")
  (ins-error))

(defun privileged ()
  (cond ((> mode 0) t)
        (t (report-illegal-case) nil)))

(defun its-all-over ()
  (when (privileged)
    (when (and (null (pg:page-list page-builder)) (eq cur-head cur-tail) (= dead-cycles 0))
      (return-from its-all-over t))
    (back-input)
    (tail-append (nd:new-null-box (int-par +text-direction-code+)))
    (setf (nd:box-width cur-tail) (dimen-par +hsize-code+))
    (tail-append (glue-node *fill-glue*))
    (tail-append (nd:new-penalty (- #o10000000000) +final-penalty+))
    (page-filter "end")
    (build-page))
  nil)

(defun no-align-error ()
  (print-err "Misplaced \\noalign")
  (help "I expect to see \\noalign only after the \\cr of"
        "an alignment. Proceed, and I'll ignore this case.")
  (tex-error))

(defun omit-error ()
  (print-err "Misplaced \\omit")
  (help "I expect to see \\omit only after tab marks or the \\cr of"
        "an alignment. Proceed, and I'll ignore this case.")
  (tex-error))

(defun cs-error ()
  (print-err "Extra \\endcsname")
  (help "I'm ignoring this, since I wasn't doing a \\csname.")
  (tex-error))

