(in-package :lisptex.fontlib)

;;; Fonts from files: dofont.c, and what tfmofm.c and vfovf.c do besides parsing

(defparameter *vf-reasons*
  '(:pre-expected "PRE command expected" :wrong-id-byte "wrong id byte"
    :invalid-character-code "invalid character code"
    :undefined-local-font "undefined local font"
    :special-of-negative-length "special of negative length"
    :more-pops-than-pushes "more POPs than PUSHs in character"
    :improper-dvi-command "improver DVI command"
    :more-pushes-than-pops "more PUSHs than POPs in character packet"
    :post-expected "POST command expected"))

(defun make-parts (variants)
  "Parts of an extensible character from the pairs of FONTS:RECIPE-VARIANTS."
  (loop for (glyph . repeatable) in variants
        collect (math:make-part glyph :extender (if repeatable 1 0))))

(defun metrics-name (name)
  "NAME without directories and the extension of a metric file."
  (let* ((base (subseq name (1+ (or (position #\/ name :from-end t) -1))))
         (stem (- (length base) 4)))
    (if (and (>= stem 0) (member (subseq base stem) '(".tfm" ".ofm") :test #'string=))
        (subseq base 0 stem)
        base)))

(defun load-tfm-font (table name size)
  "read_tfm_info: a texfont, or NIL if there is no such file or it is bad."
  (let ((octets (read-font-data table :metrics name)))
    (and octets
         (handler-case
             (handler-bind ((fonts:font-size-too-large
                              (lambda (condition)
                                (report-oversized-font table)
                                (muffle-warning condition))))
               (fonts:complete-font
                (fonts:load-tfm (coerce octets 'fonts:octets) :name (metrics-name name) :size size)
                #'make-parts))
           (fonts:font-error () nil)))))

(defun load-local-font (table font id name size)
  "vf_def_font: the number and the texfont for a font of the virtual FONT, which has the number ID."
  (let ((level (vf-level table)))
    (cond ((> level 5)
           (font-warning table "vf" "quitting at recurse depth > 5")
           (values id font))
          ((and (> level 1) (> size (* 65536 1024)))
           (font-warning table "vf" "quitting when recursing at size > 65536*1024")
           (values id font))
          (t
           (setf (vf-level table) (1+ level))
           (unwind-protect
                (let ((local (look-up-font table name size)))
                  (when (zerop local) (setf local (load-font table name size)))
                  (when (zerop local) (report-unloadable-font table name size))
                  (values local (if (zerop local) nil (find-texfont table local))))
             (setf (vf-level table) level))))))

(defun load-virtual-packets (table id)
  "do_vf"
  (let ((font (find-texfont table id)))
    (when (= (fonts:texfont-type font) fonts:+unknown-font+)
      (setf (fonts:texfont-type font) fonts:+real-font+)
      (let ((octets (read-font-data table :virtual (fonts:font-name font))))
        (when octets
          (setf (fonts:texfont-type font) fonts:+virtual-font+)
          (handler-case
              (handler-bind ((fonts:vf-warning
                               (lambda (condition)
                                 (font-notice table (fonts:vf-warning-message condition))
                                 (muffle-warning condition))))
                (with-vf-errors (table)
                  (fonts:parse-vf (coerce octets 'fonts:octets) font
                                  (lambda (name area size)
                                    (declare (ignore area))
                                    (load-local-font table font id name size)))))
            (fonts:vf-error (condition)
              (font-warning table "virtual font"
                            (format nil "file '~a', ~a, font will be ignored"
                                    (fonts:font-name font)
                                    (getf *vf-reasons* (fonts:font-error-reason condition)))))))))))

(defun read-metrics (table id name size)
  (let ((font (load-tfm-font table name size)))
    (when font
      (setf (fonts:texfont-hyphen-char font) (default-hyphen-char table)
            (fonts:texfont-skew-char font) (default-skew-char table))
      (install-font table font id)
      id)))

(defun take-callback-result (table id)
  "The number of the font the result of define_font, on the stack top, stands for; second whether
it is the font ID."
  (let* ((state (font-table-state table)) (top (lua:lua-get-top state))
         ;; run_and_save_callback keeps the result in the registry while the font is read; the
         ;; reference numbers LuaTeX hands out later depend on it. A result that is neither a
         ;; table nor a number keeps its reference for good, as in do_define_font.
         (saved (progn (lua:lua-push-value state -1) (lua:lua-raw-ref state))))
    (unwind-protect
         (cond ((lua:lua-table-p state -1)
                (unwind-protect (font-from-lua table state id)
                  (lua:lua-raw-unref state saved))
                (values id t))
               ((lua:lua-number-p state -1)
                (lua:lua-raw-unref state saved)
                (wrap-halfword (values (lua:lua-to-integer state -1))))
               (t 0))
      (lua:lua-set-top state (1- top)))))

(defun load-font (table name size &key (direction -1))
  "do_define_font: the number of a new font from the define_font callback or from a metric file, or 0.
SIZE is as in \\font: scaled points, or minus the `scaled' factor."
  (let ((id (allocate-font table)) (outcome :none))
    (setf outcome (run-define-font-callback table name size id))
    (multiple-value-bind (result own-p)
        (case outcome
          (:none (let ((id (read-metrics table id name size))) (values (or id 0) (and id t))))
          ((:disabled nil) 0)
          (t (take-callback-result table id)))
      (cond ((not own-p) (delete-font table id) result)
            (t
             (let ((font (find-texfont table id)))
               (when (and (dvi-output-p table)
                          (> (length (encode-text (fonts:font-name font))) 255))
                 (fail table "backend" "font name too long for DVI: ~a" (fonts:font-name font)))
               (unless (= (fonts:texfont-type font) fonts:+virtual-font+)
                 (load-virtual-packets table id)
                 (setf (fonts:font-direction font) direction))
               id))))))
