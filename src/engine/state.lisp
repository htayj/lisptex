(in-package #:lisptex.engine)

(deftype octet () '(unsigned-byte 8))
(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defmacro define-constants (&rest rows)
  `(progn ,@(loop for (name value) on rows by #'cddr
                  collect `(defconstant ,name ,value))))

(define-constants
  +int-val+ 0 +attr-val+ 1 +dimen-val+ 2 +glue-val+ 3 +mu-val+ 4 +dir-val+ 5
  +ident-val+ 6 +tok-val+ 7

  +status-normal+ 0 +status-skipping+ 1 +status-defining+ 2 +status-matching+ 3
  +status-aligning+ 4 +status-absorbing+ 5

  +if-char-code+ 0 +if-cat-code+ 1 +if-int-code+ 2 +if-dim-code+ 3 +if-odd-code+ 4
  +if-vmode-code+ 5 +if-hmode-code+ 6 +if-mmode-code+ 7 +if-inner-code+ 8
  +if-void-code+ 9 +if-hbox-code+ 10 +if-vbox-code+ 11 +if-x-code+ 12 +if-eof-code+ 13
  +if-true-code+ 14 +if-false-code+ 15 +if-case-code+ 16 +if-def-code+ 17
  +if-cs-code+ 18 +if-font-char-code+ 19 +if-in-csname-code+ 20 +if-primitive-code+ 21
  +if-abs-num-code+ 22 +if-abs-dim-code+ 23 +if-condition-code+ 24 +unless-code+ 32

  +if-code+ 1 +fi-code+ 2 +else-code+ 3 +or-code+ 4

  +token-parameter+ 0 +token-backed-up+ 3 +token-inserted+ 4 +token-macro+ 5 +token-output-text+ 6
  +token-every-par-text+ 7 +token-every-hbox-text+ 10 +token-every-vbox-text+ 11
  +token-every-job-text+ 12 +token-mark-text+ 14 +token-every-eof-text+ 15
  +token-write-text+ 16 +token-local-text+ 17

  +no-expand-flag+ #x110001 +too-big-char+ #x110000
  +max-char-code+ 15
  +vmode+ 1 +hmode+ 134 +mmode+ 267)

(defmacro tok (cmd char)
  `(+ (ash ,cmd 21) ,(if (characterp char) (char-code char) char)))

(define-constants
  +left-brace-token+ #x200000 +left-brace-limit+ #x400000
  +right-brace-token+ #x400000 +right-brace-limit+ #x600000
  +math-shift-token+ #x600000 +spacer-token+ #x1400000 +letter-token+ #x1600000
  +other-token+ #x1800000 +match-token+ #x1A00000 +end-match-token+ #x1C00000
  +out-param-token+ #xA00000 +space-token+ #x1400020 +cs-token-flag+ #x1FFFFFFF)

(defstruct (glue (:constructor make-glue (&optional (width 0) (stretch 0) (shrink 0)
                                            (stretch-order 0) (shrink-order 0))))
  (width 0 :type integer)
  (stretch 0 :type integer)
  (shrink 0 :type integer)
  (stretch-order 0 :type (integer 0 4))
  (shrink-order 0 :type (integer 0 4)))

(defvar *zero-glue* (make-glue))

(defstruct (macro (:constructor make-macro (tokens body-start protected)))
  (tokens (tk:make-token-list '()) :type tk:token-list)
  (body-start 0 :type fixnum)
  (protected nil :type boolean))

(defstruct (shape (:constructor make-shape (values)))
  (values #() :type simple-vector))

(defstruct (condition-record (:conc-name cond-))
  (limit 0 :type fixnum)
  (cur-if 0 :type fixnum)
  (line 0 :type fixnum))

(defstruct (token-buffer (:constructor make-token-buffer ()))
  (tokens (make-array 32 :element-type '(unsigned-byte 32)) :type tk:token-list)
  (count 0 :type (integer 0 #.(ash most-positive-fixnum -2))))

(defun grow-token-buffer (buffer)
  (declare (type token-buffer buffer))
  (let ((tokens (token-buffer-tokens buffer)))
    (setf (token-buffer-tokens buffer)
          (replace (make-array (* 2 (length tokens)) :element-type '(unsigned-byte 32)) tokens))))

(declaim (inline store-token))
(defun store-token (buffer token)
  (declare (type token-buffer buffer) (type (unsigned-byte 32) token))
  (let ((count (token-buffer-count buffer)))
    (when (= count (length (token-buffer-tokens buffer)))
      (grow-token-buffer buffer))
    (setf (aref (token-buffer-tokens buffer) count) token
          (token-buffer-count buffer) (1+ count))))

(defun store-tokens (buffer tokens &optional (start 0) (stop (length tokens)))
  (declare (type token-buffer buffer) (type tk:token-list tokens)
           (type (integer 0 #.(ash most-positive-fixnum -2)) start stop))
  (let ((end (+ (token-buffer-count buffer) (- stop start))))
    (loop while (< (length (token-buffer-tokens buffer)) end)
          do (grow-token-buffer buffer))
    (replace (token-buffer-tokens buffer) tokens :start1 (token-buffer-count buffer)
                                                 :start2 start :end2 stop)
    (setf (token-buffer-count buffer) end)))

(defun buffer-tokens (buffer &optional (start 0) (end (token-buffer-count buffer)))
  (declare (type token-buffer buffer) (type fixnum start end))
  (let ((result (make-array (- end start) :element-type '(unsigned-byte 32))))
    (replace result (token-buffer-tokens buffer) :start2 start :end2 end)))

(defclass environment (host pr:print-host) ()
  (:documentation "The object the table of equivalents and the tokenizer call back into."))

(defmacro define-engine-state (&rest slots)
  `(progn
     (defstruct (engine (:conc-name e-))
       ,@(loop for (name init . options) in slots
               collect `(,name ,init ,@options)))
     ,@(loop for (name) in slots
             collect `(define-symbol-macro ,name (,(intern (format nil "E-~A" name)) *e*)))))

(defvar *e*)

(defparameter *prim-keys*
  (let ((keys (make-hash-table)))
    (loop for (name command chr) in cm:*primitive-rows*
          when (integerp chr)
            do (setf (gethash (+ (ash command 32) chr) keys)
                     (intern (string-upcase name) :keyword)))
    keys)
  "The primitive names as keywords, by command and character code.")

(define-engine-state
  (eqtb nil)
  (printer nil)
  (in nil)
  (env nil)
  (job nil)
  (cur-cmd 0 :type fixnum)
  (cur-chr 0)
  (cur-cs 0 :type fixnum)
  (cur-tok 0 :type fixnum)
  (cur-val 0)
  (cur-val1 0)
  (cur-val-level 0 :type fixnum)
  (radix 0 :type fixnum)
  (cur-order 0 :type fixnum)
  (scanner-status 0 :type fixnum)
  (warning-index 0 :type fixnum)
  (def-ref nil)
  (match-ref nil)
  (spare-buffer nil :type (or null token-buffer))
  (long-state 0 :type fixnum)
  (cond-stack '() :type list)
  (if-limit 0 :type fixnum)
  (cur-if 0 :type fixnum)
  (if-line 0 :type fixnum)
  (skip-line 0 :type fixnum)
  (if-stack (make-array 64 :initial-element nil :adjustable t))
  (grp-stack (make-array 64 :initial-element 0 :adjustable t))
  (read-file (make-array 17 :initial-element nil))
  (read-open (make-array 17 :initial-element :closed))
  (requested-job-name nil)
  (open-parens 0 :type fixnum)
  (name-in-progress nil)
  (cur-name "")
  (cur-area "")
  (cur-ext "")
  (after-token 0 :type fixnum)
  (is-in-csname 0 :type fixnum)
  (expand-depth-count 0 :type fixnum)
  (max-strings 500000 :type fixnum)
  (strings-free 100 :type fixnum)
  (buf-size 200000 :type fixnum)
  (nest-size 1000 :type fixnum)
  (max-in-open 15 :type fixnum)
  (param-size 20000 :type fixnum)
  (save-size 200000 :type fixnum)
  (stack-size 10000 :type fixnum)
  (dvi-buf-size 16384 :type fixnum)
  (error-line 79 :type fixnum)
  (half-error-line 50 :type fixnum)
  (max-print-line 79 :type fixnum)
  (hash-extra 600000 :type fixnum)
  (pk-dpi 72 :type fixnum)
  (expand-depth 10000 :type fixnum)
  (level-max 0 :type fixnum)
  (level-chr 46 :type fixnum)
  (trace-extra-newline nil :type boolean)
  (terminal-line "")
  (rng nil)
  (random-seed 0)
  (last-badness 0)
  (prim-keys *prim-keys* :type hash-table)
  (pseudo-files '())
  (set-box-allowed t)
  (stdin nil)
  (work-directory nil)
  (output-directory nil)
  (expr-nesting 0 :type fixnum)
  (ini t)
  (banner "")
  (format-name "")
  (stuck-arith-error nil)
  (last-cs-tested 0 :type fixnum)
  (in-open-names '())
  (catcodes nil)
  (shown-mode 0 :type fixnum)
  (par-loc 0 :type fixnum)
  (par-token 0 :type fixnum)
  (year 0) (month 0) (day 0) (minutes 0)
  (lua-state nil)
  (lua-libraries nil)
  (lua-kpse nil)
  (lua-traceback nil)
  (kpse nil)
  (luacstrings 0 :type fixnum)
  (write-spindle '() :type list)
  (lua-active 0 :type fixnum)
  (pending-exit nil)
  (last-lua-error nil)
  (callbacks nil)
  (local-level 0 :type fixnum)
  (skip-token nil)
  (max-used-attr -1 :type fixnum)
  (lua-local-functions nil)
  (lua-callbacks nil)
  (callback-count 0 :type fixnum)
  (saved-callback-count 0 :type fixnum)
  (direct-callback-count 0 :type fixnum)
  (function-callback-count 0 :type fixnum)
  (nest (make-array 16 :adjustable t :fill-pointer 0))
  (max-nest 0 :type fixnum)
  (cur-list nil)
  (font-table nil)
  (packer nil)
  (shaper nil)
  (languages nil)
  (node-printer nil)
  (cur-box nil)
  (cur-alignment nil)
  (math-state nil)
  (text-dir-ptr nil)
  (disc-ptr (make-array 4 :initial-element nil))
  (page-builder nil)
  (page-host nil)
  (shipper nil)
  (ship-host nil)
  (synctex nil)
  (synctex-current-file nil)
  (pdf-state nil)
  (last-line-fill nil)
  (just-box nil)
  (biggest-used-mark 0 :type fixnum)
  (node-library nil)
  (lang-binding nil)
  (adjust-head nil)
  (pre-adjust-head nil))

(declaim (type engine *e*))

(defun take-token-buffer ()
  "An empty buffer: the spare one, if nothing uses it. Its user gives it back in SPARE-BUFFER."
  (let ((buffer (or (shiftf spare-buffer nil) (make-token-buffer))))
    (setf (token-buffer-count buffer) 0)
    buffer))

(define-symbol-macro dead-cycles (pg:dead-cycles page-builder))
(define-symbol-macro insert-penalties (pg:insert-penalties page-builder))
(define-symbol-macro last-glue (pg:last-glue page-builder))
(define-symbol-macro last-penalty (pg:last-penalty page-builder))
(define-symbol-macro last-kern (pg:last-kern page-builder))
(define-symbol-macro last-node-type (pg:last-node-type page-builder))

(define-symbol-macro selector (pr:printer-selector printer))
(define-symbol-macro term-offset (pr:printer-term-offset printer))
(define-symbol-macro file-offset (pr:printer-file-offset printer))
(define-symbol-macro interaction (pr:printer-interaction printer))
(define-symbol-macro history (pr:printer-history printer))
(define-symbol-macro error-count (pr:printer-error-count printer))
(define-symbol-macro deletions-allowed (pr:printer-deletions-allowed printer))
(define-symbol-macro job-name (pr:printer-job-name printer))
(define-symbol-macro log-opened (pr:printer-log-open-p printer))

(defmacro eq-type (location) `(tb:eq-type eqtb ,location))
(defmacro equiv (location) `(tb:equiv eqtb ,location))
(defmacro eq-level (location) `(tb:eq-level eqtb ,location))
(defmacro eq-word (location) `(tb:eq-word eqtb ,location))
(defmacro int-par (code) `(tb:int-par eqtb ,code))
(defmacro dimen-par (code) `(tb:dimen-par eqtb ,code))
(defmacro glue-par (code) `(tb:glue-par eqtb ,code))
(defmacro cur-level () `(tb:cur-level eqtb))
(defmacro cur-group () `(tb:cur-group eqtb))
(defmacro cur-boundary () `(tb:cur-boundary eqtb))

(declaim (inline i32))
(defun i32 (n)
  (- (mod (+ n #x80000000) #x100000000) #x80000000))

(defun prim-key (cmd chr)
  "The primitive name bound to CMD and CHR, as a keyword; NIL if there is none."
  (values (gethash (+ (ash cmd 32) chr) prim-keys)))

(defvar *empty-tokens* (make-array 0 :element-type '(unsigned-byte 32)))

(defun string-octets (string)
  (tk:string-to-octets string))

(defun octets-string (octets)
  (tk:octets-to-string octets))
