(in-package #:lisptex.engine)

(define-constants
  +box-flag+ #o10000000000
  +global-box-flag+ (+ #o10000000000 65536)
  +ship-out-flag+ (+ #o10000000000 65536 65536 1)
  +lua-scan-flag+ (+ #o10000000000 65536 65536 2)
  +leader-flag+ (+ #o10000000000 65536 65536 3)
  +a-leaders+ 100
  +mu-glue+ 99
  +cond-math-glue+ 98
  +explicit-kern+ 1 +accent-kern+ 2 +italic-kern+ 3
  +user-penalty+ 0 +line-penalty+ 2 +final-penalty+ 4
  +hbox-list+ 2 +indent-list+ 3
  +cancel-dir+ 1
  +box-code+ 0 +copy-code+ 1 +last-box-code+ 2 +vsplit-code+ 3
  +new-graf-par-code+ 0 +local-box-par-code+ 1 +hmode-par-par-code+ 2 +penalty-par-code+ 3)

(defconstant +ignore-depth+ -65536000)
(defconstant +inf-penalty+ 10000)

(defstruct (list-state (:conc-name ls-))
  (mode +vmode+ :type fixnum)
  (head nil)
  (tail nil)
  (prev-graf 0)
  (mode-line 0)
  (dirs nil)
  (prev-depth +ignore-depth+)
  (space-factor 1000)
  (incompleat-noad nil)
  (math-style -1)
  (math-dir nil)
  (delim nil))

(define-symbol-macro mode (ls-mode cur-list))
(define-symbol-macro cur-head (ls-head cur-list))
(define-symbol-macro cur-tail (ls-tail cur-list))
(define-symbol-macro prev-depth (ls-prev-depth cur-list))
(define-symbol-macro space-factor (ls-space-factor cur-list))
(define-symbol-macro prev-graf (ls-prev-graf cur-list))
(define-symbol-macro mode-line (ls-mode-line cur-list))
(define-symbol-macro dir-save (ls-dirs cur-list))

(defun nest-ptr ()
  (1- (fill-pointer nest)))

(defun initialize-nest ()
  (let ((head (nd:new-node nd:+temp+)))
    (setf (fill-pointer nest) 0
          cur-list (make-list-state :mode +vmode+ :head head :tail head))
    (vector-push-extend cur-list nest)))

(defun push-nest ()
  (let ((ptr (nest-ptr)))
    (when (> ptr max-nest)
      (setf max-nest ptr)
      (when (= ptr nest-size)
        (overflow "semantic nest size" nest-size))))
  (let* ((old cur-list)
         (head (nd:new-node nd:+temp+)))
    (setf cur-list (make-list-state :mode (ls-mode old) :head head :tail head
                                    :mode-line (current-line)
                                    :prev-depth (ls-prev-depth old)
                                    :space-factor (ls-space-factor old)
                                    :incompleat-noad (ls-incompleat-noad old)))
    (vector-push-extend cur-list nest)))

(defun pop-nest ()
  (setf (nd:node-next cur-head) nil)
  (nd:flush-node cur-head)
  (vector-pop nest)
  (setf cur-list (aref nest (nest-ptr))))

(defun enclosing-vertical-list ()
  "The innermost level of the nest that is in vertical mode: where \\prevgraf lives."
  (loop for p downfrom (nest-ptr) to 0
        for level = (aref nest p)
        when (= (abs (ls-mode level)) +vmode+) return level
        finally (return (aref nest 0))))

(defun tail-append (node)
  (nd:couple-nodes cur-tail node)
  (setf cur-tail node))

(defun try-couple-nodes (a b)
  (if b
      (nd:couple-nodes a b)
      (setf (nd:node-next a) nil)))

(defun glyph-node-p (node)
  (nd:glyph-p node))

;;; Glue values of the table of equivalents are GLUE structures; lists hold glue nodes.

(defun fill-spacing (node glue)
  (setf (nd:spacing-width node) (glue-width glue)
        (nd:spacing-stretch node) (glue-stretch glue)
        (nd:spacing-shrink node) (glue-shrink glue)
        (nd:spacing-stretch-order node) (glue-stretch-order glue)
        (nd:spacing-shrink-order node) (glue-shrink-order glue))
  node)

(defun glue-node (glue &optional (subtype 0))
  (fill-spacing (nd:new-node nd:+glue+ subtype) glue))

(defun glue-spec-node (glue)
  (fill-spacing (nd:new-node nd:+glue-spec+) glue))

(defun param-glue (code)
  "new_param_glue"
  (glue-node (glue-par code) (1+ code)))

(defun spacing-glue (node)
  "The glue value of a glue node or glue specification."
  (make-glue (nd:spacing-width node) (nd:spacing-stretch node) (nd:spacing-shrink node)
             (nd:spacing-stretch-order node) (nd:spacing-shrink-order node)))

(defparameter *fil-glue* (make-glue 0 65536 0 2 0))
(defparameter *fill-glue* (make-glue 0 65536 0 3 0))
(defparameter *ss-glue* (make-glue 0 65536 65536 2 2))
(defparameter *fil-neg-glue* (make-glue 0 -65536 0 2 0))

;;; Node displays go through the engine's printer.

(defclass node-printer (nd:printer) ())

(defmethod nd:put-code ((p node-printer) code)
  (print-code code))

(defmethod nd:put-text ((p node-printer) string)
  (tprint string))

(defmethod nd:put-line-break ((p node-printer))
  (print-ln))

(defmethod nd:put-tokens ((p node-printer) tokens)
  (when tokens
    (let ((tokens (if (macro-p tokens) (macro-tokens tokens) tokens)))
      (show-token-list tokens 0 (length tokens) :limit (- max-print-line 10)))))

(defmethod pk:put-fresh-line ((p node-printer))
  (print-nlp))

(defmethod pk:begin-diagnostic ((p node-printer))
  (begin-diagnostic))

(defmethod pk:end-diagnostic ((p node-printer) blank-line)
  (end-diagnostic blank-line))

(defun current-node-printer ()
  (let ((p node-printer))
    (setf (nd:printer-depth p) (int-par +show-box-depth-code+)
          (nd:printer-breadth p) (int-par +show-box-breadth-code+)
          (nd:printer-escape-char p) (int-par +escape-char-code+)
          (nd:printer-tracing-fonts p) (int-par +tracing-fonts-code+))
    p))

(defun show-box (node)
  (nd:show-box (current-node-printer) node))

(defun print-mode (m)
  (tprint (mode-name m)))

(defun show-activities ()
  (tprint-nl "")
  (print-ln)
  (loop for p downfrom (nest-ptr) to 0
        for level = (aref nest p)
        for m = (ls-mode level)
        do (tprint-nl "### ")
           (print-mode m)
           (tprint " entered at line ")
           (print-int (abs (ls-mode-line level)))
           (when (minusp (ls-mode-line level))
             (tprint " (\\output routine)"))
           (when (= p 0)
             (show-current-page)
             (when (nd:node-next (ls-head level))
               (tprint-nl "### recent contributions:")))
           (show-box (nd:node-next (ls-head level)))
           (case (floor (abs m) (1+ +max-command-cmd+))
             (0 (tprint-nl "prevdepth ")
              (if (<= (ls-prev-depth level) +ignore-depth+)
                  (tprint "ignored")
                  (print-scaled (ls-prev-depth level)))
              (when (/= (ls-prev-graf level) 0)
                (tprint ", prevgraf ")
                (print-int (ls-prev-graf level))
                (tprint (if (/= (ls-prev-graf level) 1) " lines" " line"))))
             (1 (tprint-nl "spacefactor ")
              (print-int (ls-space-factor level)))
             (2 (when (ls-incompleat-noad level)
                  (tprint "this will be denominator of:")
                  (show-box (ls-incompleat-noad level)))))))

(defun nest-levels ()
  "The nest as \\showgroups wants it."
  (map 'simple-vector
       (lambda (level)
         (let ((m (ls-mode level)))
           (tb:make-nest-level (cond ((= m +vmode+) :vertical)
                                     ((= m (- +vmode+)) :internal-vertical)
                                     ((= m +hmode+) :horizontal)
                                     ((= m (- +hmode+)) :restricted-horizontal)
                                     ((= m +mmode+) :display-math)
                                     ((= m 0) :vertical)
                                     (t :math))
                               (let ((fence (ls-delim level)))
                                 (and fence (= (nd:node-subtype fence) 1))))))
       nest))

;;; Attribute lists of new nodes come from the attribute registers.

(defun attribute-source ()
  (loop for k from 0 to max-used-attr
        for value = (tb:attribute-register eqtb k)
        when (> value nd:+unused-attribute+)
          collect (cons k value)))

(defmacro with-node-environment (() &body body)
  `(let ((nd:*attribute-source* #'attribute-source))
     (nd:invalidate-attribute-cache)
     ,@body))
