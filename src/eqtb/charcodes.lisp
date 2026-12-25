(in-package #:lisptex.eqtb)

(deftype character-code () '(integer 0 #.+biggest-char+))
(deftype cat-code-table () '(integer 0 #.+cat-code-table-max+))
(deftype hyphenation-language () '(integer 0 #.+hyphenation-language-max+))

(declaim (inline assignment-level))
(defun assignment-level (eqtb globalp)
  (if globalp +level-one+ (%cur-level eqtb)))

(defun cat-code-tree (eqtb table)
  (declare (type eqtb eqtb) (type cat-code-table table))
  (when (> table (%cat-codes-max eqtb))
    (setf (%cat-codes-max eqtb) table))
  (the tree (or (svref (%cat-codes eqtb) table)
                (setf (svref (%cat-codes eqtb) table) (make-tree +other-char-cmd+)))))

(declaim (inline current-cat-code-table))
(defun current-cat-code-table (eqtb)
  (int-par eqtb +cat-code-table-code+))

(defun cat-code (eqtb code &optional (table (current-cat-code-table eqtb)))
  (declare (type eqtb eqtb) (type character-code code) (type cat-code-table table))
  (let ((tree (or (svref (%cat-codes eqtb) table) (cat-code-tree eqtb table))))
    (tree-ref tree code)))

(defun set-cat-code (eqtb code value globalp &optional (table (current-cat-code-table eqtb)))
  (declare (type eqtb eqtb) (type character-code code) (type (integer 0 15) value))
  (tree-set (cat-code-tree eqtb table) code value (assignment-level eqtb globalp)))

(defun valid-cat-code-table-p (eqtb table)
  "True when TABLE has been set up by \\initcatcodetable or \\savecatcodetable."
  (declare (type eqtb eqtb))
  (and (<= 0 table +cat-code-table-max+)
       (= 1 (sbit (%cat-codes-valid eqtb) table))))

(defun install-cat-codes (eqtb table tree)
  (setf (%cat-codes-max eqtb) (max table (%cat-codes-max eqtb))
        (svref (%cat-codes eqtb) table) tree
        (sbit (%cat-codes-valid eqtb) table) 1))

(defun copy-cat-codes (eqtb from to)
  "\\savecatcodetable. Table TO starts afresh: values saved for it by open groups are lost."
  (declare (type eqtb eqtb) (type cat-code-table from to))
  (assert (valid-cat-code-table-p eqtb from) (from))
  (install-cat-codes eqtb to (copy-tree-values (cat-code-tree eqtb from)))
  (values))

(defun initex-cat-codes (eqtb table)
  "\\initcatcodetable: give TABLE the category codes of INITEX."
  (declare (type eqtb eqtb) (type cat-code-table table))
  (let ((tree (make-tree +other-char-cmd+)))
    (loop for (code value) in `((13 ,+car-ret-cmd+) (32 ,+spacer-cmd+) (92 ,+escape-cmd+)
                                (37 ,+comment-cmd+) (127 ,+invalid-char-cmd+) (0 ,+ignore-cmd+)
                                (#xFEFF ,+ignore-cmd+))
          do (tree-set tree code value +level-one+))
    (loop for code from (char-code #\A) to (char-code #\Z)
          do (tree-set tree code +letter-cmd+ +level-one+)
             (tree-set tree (+ code 32) +letter-cmd+ +level-one+))
    (install-cat-codes eqtb table tree)
    (values)))

(macrolet ((define-code (reader writer accessor)
             `(progn
                (defun ,reader (eqtb code)
                  (declare (type eqtb eqtb) (type character-code code))
                  (tree-ref (,accessor eqtb) code))
                (defun ,writer (eqtb code value globalp)
                  (declare (type eqtb eqtb) (type character-code code) (type word value))
                  (tree-set (,accessor eqtb) code value (assignment-level eqtb globalp))))))
  (define-code lc-code store-lc-code %lc-codes)
  (define-code uc-code set-uc-code %uc-codes)
  (define-code sf-code set-sf-code %sf-codes))

(defun note-changed-lc-code (eqtb code)
  (declare (type eqtb eqtb))
  (setf (gethash code (%changed-lc-codes eqtb)) t))

(defun set-lc-code (eqtb code value globalp)
  (note-changed-lc-code eqtb code)
  (store-lc-code eqtb code value globalp))

(defun map-changed-lc-codes (function eqtb)
  "Call FUNCTION on the code and value of every \\lccode that may have changed since the last
call."
  (declare (type eqtb eqtb) (type function function))
  (let ((changed (%changed-lc-codes eqtb)))
    (when (plusp (hash-table-count changed))
      (loop for code being the hash-keys of changed
            do (funcall function code (lc-code eqtb code)))
      (clrhash changed)))
  (values))

(defun hj-code (eqtb language code)
  "The hyphenation code of CODE, or its \\lccode while LANGUAGE has no codes of its own."
  (declare (type eqtb eqtb) (type hyphenation-language language) (type character-code code))
  (tree-ref (gethash language (%hj-codes eqtb) (%lc-codes eqtb)) code))

(defun set-hj-code (eqtb language code value)
  "Hyphenation codes ignore grouping: they are consulted after groups have ended."
  (declare (type eqtb eqtb) (type hyphenation-language language) (type character-code code)
           (type word value))
  (tree-set (or (gethash language (%hj-codes eqtb))
                (setf (gethash language (%hj-codes eqtb)) (make-tree 0)))
            code value +level-one+))

(defun hj-codes-from-lc-codes (eqtb language)
  (declare (type eqtb eqtb) (type hyphenation-language language))
  (setf (gethash language (%hj-codes eqtb)) (copy-tree-values (%lc-codes eqtb)))
  (values))

(defmacro trace-code ((stream eqtb action &key brace-in-text) &body body)
  `(with-diagnostic (,stream ,eqtb)
     ,@(if brace-in-text
           `((tprint-text (concatenate 'string "{" ,action) ,stream))
           `((write-char #\{ ,stream)
             (tprint-text ,action ,stream)))
     (write-char #\Space ,stream)
     ,@body
     (write-char #\} ,stream)))

(defun trace-codes-p (eqtb parameter)
  (> (int-par eqtb parameter) 1))

;;; Codes are packed as in LuaTeX's sa_tree_item, so out-of-range fields truncate the
;;; same way and the two reserved words can be reached by the same assignments.

(defconstant +math-code-default+ #xFFFFFFFF)
(defconstant +math-code-active+ #xFFFFFFFE)

(defun wrap-word (n)
  (declare (type integer n))
  (- (mod (+ n (ash 1 31)) (ash 1 32)) (ash 1 31)))

(defun math-code (eqtb code)
  "Class, family and character of the math code of CODE."
  (declare (type eqtb eqtb) (type character-code code))
  (let ((packed (tree-ref (%math-codes eqtb) code)))
    (declare (type (unsigned-byte 32) packed))
    (cond ((= packed +math-code-default+) (values 0 0 code))
          ((= packed +math-code-active+) (values 8 0 0))
          (t (values (ldb (byte 3 29) packed) (ldb (byte 8 21) packed)
                     (ldb (byte 21 0) packed))))))

(defun math-code-number (eqtb code)
  "The math code of CODE as \\Umathcodenum reports it."
  (multiple-value-bind (class family character) (math-code eqtb code)
    (wrap-word (+ (ash (+ class (* 8 family)) 21) character))))

(defun trace-math-code (eqtb code action)
  (trace-code (stream eqtb action)
    (tprint-esc eqtb "Umathcode" stream)
    (format stream "~D=" code)
    (multiple-value-bind (class family character) (math-code eqtb code)
      (print-math-code class family character stream))))

(defun set-math-code (eqtb code class family character globalp)
  (declare (type eqtb eqtb) (type character-code code) (type (unsigned-byte 32) class family)
           (type (unsigned-byte 32) character))
  (tree-set (%math-codes eqtb) code
            (if (and (= class 8) (zerop family) (zerop character))
                +math-code-active+
                (logior (ash (ldb (byte 3 0) class) 29)
                        (ash (ldb (byte 8 0) family) 21)
                        (ldb (byte 21 0) character)))
            (assignment-level eqtb globalp))
  (when (trace-codes-p eqtb +tracing-assigns-code+)
    (trace-math-code eqtb code "assigning"))
  (values))

(defun del-code (eqtb code)
  "Small family and character, large family and character of the delimiter code of CODE.
The small family is -1 when there is none."
  (declare (type eqtb eqtb) (type character-code code))
  (let ((packed (tree-ref (%del-codes eqtb) code)))
    (declare (type (integer -1 #.(1- (ash 1 58))) packed))
    (if (minusp packed)
        (values -1 0 0 0)
        (values (ldb (byte 8 50) packed) (ldb (byte 21 29) packed)
                (ldb (byte 8 21) packed) (ldb (byte 21 0) packed)))))

(defun del-code-number (eqtb code)
  "The delimiter code of CODE as \\delcode reports it."
  (multiple-value-bind (small-family small large-family large) (del-code eqtb code)
    (if (minusp small-family)
        -1
        (wrap-word (+ (* (+ (* small-family 256) small) 4096) (* large-family 256) large)))))

(defun trace-del-code (eqtb code action)
  (trace-code (stream eqtb action)
    (tprint-esc eqtb "Udelcode" stream)
    (format stream "~D=" code)
    (multiple-value-bind (family character) (del-code eqtb code)
      (cond ((minusp family) (write-string "-1" stream))
            (t (write-char #\" stream)
               (print-hex-digits family 2 stream)
               (print-hex-digits character 6 stream))))))

(defun set-del-code (eqtb code small-family small large-family large globalp)
  (declare (type eqtb eqtb) (type character-code code)
           (type word small-family small large-family large))
  (tree-set (%del-codes eqtb) code
            (logior (ash (ldb (byte 8 0) small-family) 50)
                    (ash (ldb (byte 21 0) small) 29)
                    (ash (ldb (byte 8 0) large-family) 21)
                    (ldb (byte 21 0) large))
            (assignment-level eqtb globalp))
  (when (trace-codes-p eqtb +tracing-assigns-code+)
    (trace-del-code eqtb code "assigning"))
  (values))

(deftype math-family () '(unsigned-byte 8))
(deftype math-size () '(integer 0 2))
(deftype math-style () '(integer 0 #.+cramped-script-script-style+))
(deftype math-parameter () '(integer 0 #.+math-param-inner-inner-spacing+))

(defun family-font (eqtb family size)
  "The font of FAMILY for SIZE: 0 for \\textfont, 1 for \\scriptfont, 2 for \\scriptscriptfont."
  (declare (type eqtb eqtb) (type math-family family) (type math-size size))
  (tree-ref (%family-fonts eqtb) (+ family (* 256 size))))

(defun trace-family-font (eqtb code action)
  (multiple-value-bind (size family) (floor code 256)
    (trace-code (stream eqtb action :brace-in-text t)
      (print-cmd-chr eqtb +def-family-cmd+ size stream)
      (format stream "~D=" family)
      (host-print-font-identifier (eqtb-host eqtb) eqtb (family-font eqtb family size) stream))))

(defun set-family-font (eqtb family size font globalp)
  (declare (type eqtb eqtb) (type math-family family) (type math-size size))
  (let ((code (+ family (* 256 size)))
        (level (assignment-level eqtb globalp)))
    (tree-set (%family-fonts eqtb) code font level)
    (host-math-family-changed (eqtb-host eqtb) eqtb family size font level)
    (when (trace-codes-p eqtb +tracing-assigns-code+)
      (trace-family-font eqtb code "assigning"))
    (values)))

(defun math-param (eqtb parameter style)
  "Spacing parameters hold a mu glue object, or a code up to +THICK-MU-SKIP-CODE+ standing
for the current value of that glue parameter."
  (declare (type eqtb eqtb) (type math-parameter parameter) (type math-style style))
  (tree-ref (%math-params eqtb) (+ parameter (* 256 style))))

(defun trace-math-param (eqtb code action)
  (multiple-value-bind (style parameter) (floor code 256)
    (trace-code (stream eqtb action :brace-in-text t)
      (print-cmd-chr eqtb +set-math-param-cmd+ parameter stream)
      (print-cmd-chr eqtb +math-style-cmd+ style stream)
      (format stream "=~A" (math-param eqtb parameter style)))))

(defun destroy-math-glue (eqtb parameter value)
  (unless (or (< parameter +math-param-ord-ord-spacing+)
              (and (integerp value) (<= value +thick-mu-skip-code+)))
    (host-destroy (eqtb-host eqtb) +glue-ref-cmd+ value)))

(defun set-math-param (eqtb parameter style value globalp)
  (declare (type eqtb eqtb) (type math-parameter parameter) (type math-style style))
  (let ((code (+ parameter (* 256 style)))
        (level (assignment-level eqtb globalp)))
    (when (<= level +level-one+)
      (destroy-math-glue eqtb parameter (math-param eqtb parameter style)))
    (tree-set (%math-params eqtb) code value level)
    (when (trace-codes-p eqtb +tracing-assigns-code+)
      (trace-math-param eqtb code "assigning"))
    (values)))

(defun restore-character-codes (eqtb level)
  "Undo local settings of character codes and math data made at LEVEL."
  (declare (type eqtb eqtb) (type level level))
  (flet ((tracer (function)
           (declare (type function function))
           (when (trace-codes-p eqtb +tracing-restores-code+)
             (lambda (code replaced)
               (declare (ignore replaced))
               (funcall function eqtb code "restoring")))))
    (tree-restore (%math-codes eqtb) level (tracer #'trace-math-code))
    (tree-restore (%del-codes eqtb) level (tracer #'trace-del-code))
    (loop for table from 0 to (%cat-codes-max eqtb)
          for tree = (svref (%cat-codes eqtb) table)
          when tree do (tree-restore tree level))
    (tree-restore (%lc-codes eqtb) level
                  (lambda (code replaced)
                    (declare (ignore replaced))
                    (note-changed-lc-code eqtb code)))
    (tree-restore (%uc-codes eqtb) level)
    (tree-restore (%sf-codes eqtb) level)
    (tree-restore (%family-fonts eqtb) level (tracer #'trace-family-font))
    (let ((trace (tracer #'trace-math-param)))
      (tree-restore (%math-params eqtb) level
                    (lambda (code replaced)
                      (destroy-math-glue eqtb (mod code 256) replaced)
                      (when trace (funcall trace code replaced)))))))
