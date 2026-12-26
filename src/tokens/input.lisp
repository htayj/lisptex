(in-package #:lisptex.tokens)

(defconstant +state-token-list+ 0)
(defconstant +state-mid-line+ 1)
(defconstant +state-skip-blanks+ 2)
(defconstant +state-new-line+ 3)

(defconstant +token-type-parameter+ 0)
(defconstant +token-type-u-template+ 1)
(defconstant +token-type-v-template+ 2)
(defconstant +token-type-backed-up+ 3)
(defconstant +token-type-inserted+ 4)
(defconstant +token-type-macro+ 5)
(defconstant +token-type-every-eof+ 15)

(defconstant +buffer-padding+ 16)

(defvar +empty-token-list+ (make-array 0 :element-type '(unsigned-byte 32)))

(defstruct (level (:constructor %make-level))
  (state +state-token-list+ :type (integer 0 3))
  (start 0 :type fixnum)
  (loc 0 :type fixnum)
  (limit -1 :type fixnum)
  (source nil)
  (kind :file :type symbol)
  (name nil)
  (line 0 :type fixnum)
  (synctex-tag 0 :type fixnum)
  (catcode-table nil)
  (eof-seen nil :type boolean)
  (tokens +empty-token-list+ :type token-list)
  (tend 0 :type fixnum)
  (token-type +token-type-backed-up+ :type fixnum)
  (param-start 0 :type fixnum)
  (single (make-array 1 :element-type '(unsigned-byte 32)) :type token-list))

(defstruct (input (:constructor %make-input))
  (env nil)
  (buffer (make-array 256 :element-type 'octet :initial-element 0) :type octets)
  (first 0 :type fixnum)
  (levels (make-array 64 :initial-element nil) :type simple-vector)
  (depth 0 :type index)
  (params (make-array 64 :initial-element nil) :type simple-vector)
  (param-count 0 :type index)
  ;; The largest use so far, for the statistics at the end of a run.
  (max-depth 0 :type index)
  (max-params 0 :type index)
  (max-buffer 0 :type index)
  (stack-size 10000 :type fixnum)
  (param-size 20000 :type fixnum)
  (buf-size 200000 :type fixnum)
  (cur-cmd 0 :type fixnum)
  (cur-chr 0 :type fixnum)
  (cur-cs 0 :type fixnum)
  (cur-tok 0 :type fixnum)
  (align-state 1000000 :type fixnum)
  (force-eof nil :type boolean)
  (no-new-cs t :type boolean))

(defun make-input (&optional (env (make-instance 'standalone-env)))
  (%make-input :env env))

(declaim (inline current-level))
(defun current-level (in)
  (declare (type input in))
  (let ((depth (input-depth in)))
    (and (plusp depth) (the level (svref (input-levels in) (1- depth))))))

(defun input-state (in)
  (let ((level (current-level in)))
    (and level (level-state level))))

(defun push-level (in)
  (declare (type input in))
  (let ((levels (input-levels in))
        (depth (input-depth in)))
    (when (> depth (input-max-depth in))
      (setf (input-max-depth in) depth)
      (when (> depth (input-stack-size in))
        (tokenizer-error (input-env in) :input-stack-full (input-stack-size in))))
    (when (= depth (length levels))
      (setf levels (replace (make-array (* 2 depth) :initial-element nil) levels)
            (input-levels in) levels))
    (setf (input-depth in) (1+ depth))
    (let ((parent-tag (if (plusp depth)
                          (level-synctex-tag (the level (svref levels (1- depth))))
                          0))
          (level (or (svref levels depth)
                     (setf (svref levels depth) (%make-level)))))
      (declare (type level level))
      (setf (level-source level) nil
            (level-name level) nil
            (level-synctex-tag level) parent-tag
            (level-catcode-table level) nil
            (level-eof-seen level) nil
            (level-tokens level) +empty-token-list+)
      level)))

(defun pop-level (in)
  (declare (type input in))
  (decf (input-depth in))
  nil)

(declaim (inline note-buffer-use))
(defun note-buffer-use (in last)
  (declare (type input in) (type index last))
  (when (> last (input-max-buffer in))
    (setf (input-max-buffer in) last)))

;; One buffer is shared by all file levels and never cleared, as in LuaTeX:
;; the tokenizer's lookahead past the end of a line sees whatever earlier,
;; longer lines left behind, and parity needs the same leftovers.
(defun firm-up-line (in level octets length end-line-char inhibit-eol sentinel)
  (declare (type input in) (type level level) (type index length))
  (let* ((start (level-start level))
         (last (+ start length))
         (buffer (input-buffer in)))
    (declare (type fixnum start last))
    (when (< (length buffer) (+ last 1 +buffer-padding+))
      (setf buffer (replace (make-array (* 2 (+ last 1 +buffer-padding+))
                                        :element-type 'octet :initial-element 0)
                            buffer)
            (input-buffer in) buffer))
    (when octets
      (replace buffer (the octets octets) :start1 start :end2 length))
    (note-buffer-use in last)
    (when sentinel
      (setf (aref buffer last) 32))
    (loop while (and (> last start) (= 32 (aref buffer (1- last))))
          do (decf last))
    (cond ((or inhibit-eol (< end-line-char 0) (> end-line-char 127))
           (setf (level-limit level) (1- last)))
          (t
           (setf (aref buffer last) end-line-char
                 (level-limit level) last)))
    (setf (input-first in) (1+ (level-limit level))
          (level-loc level) start)))

(defun push-file (in source &key (kind :file) name catcode-table (eager (eq kind :file)) before-read)
  "Start reading lines from SOURCE. KIND is :file, :scantokens, :scantextokens, :lua or :read.
With EAGER, as for \\input, the first line is read at once under the current \\endlinechar, and an empty source counts as one blank line."
  (let ((level (push-level in)))
    (setf (level-state level) +state-new-line+
          (level-source level) source
          (level-kind level) kind
          (level-name level) name
          (level-catcode-table level) catcode-table
          (level-line level) 0
          (level-synctex-tag level) 0
          (level-start level) (input-first in)
          (level-limit level) (input-first in)
          (level-loc level) (1+ (input-first in)))
    (when before-read
      (funcall before-read level))
    (when eager
      (setf (level-line level) 1)
      (multiple-value-bind (octets length) (source-read-line source)
        (firm-up-line in level octets (or length 0) (end-line-char (input-env in)) nil
                      (and octets t))))
    level))

(defun end-file-reading (in)
  (let ((level (current-level in)))
    (source-close (level-source level))
    (setf (input-first in) (level-start level))
    (pop-level in)))

(defun push-token-list (in tokens token-type &key (start 0) (end (length tokens)))
  (declare (type input in) (type token-list tokens))
  (let ((level (push-level in)))
    (setf (level-state level) +state-token-list+
          (level-tokens level) tokens
          (level-start level) 0
          (level-loc level) start
          (level-tend level) end
          (level-token-type level) token-type
          (level-param-start level) (input-param-count in))
    level))

(defun push-parameter (in tokens)
  (declare (type input in))
  (let ((params (input-params in))
        (count (input-param-count in)))
    (when (= count (length params))
      (setf params (replace (make-array (* 2 count) :initial-element nil) params)
            (input-params in) params))
    (setf (svref params count) tokens
          (input-param-count in) (1+ count))))

(defun push-macro (in tokens parameters &key (start 0) (end (length tokens)) name)
  "Begin a macro body whose out_param tokens select from PARAMETERS, a sequence of token lists.
NAME, the control sequence being expanded, becomes the name of the level."
  (declare (type input in))
  (let ((param-start (input-param-count in))
        (level (push-token-list in tokens +token-type-macro+ :start start :end end))
        (count (length parameters)))
    (setf (level-param-start level) param-start
          (level-name level) name)
    (when (plusp count)
      (let ((new-count (+ param-start count)))
        (when (> new-count (input-max-params in))
          (setf (input-max-params in) new-count)
          (when (> new-count (input-param-size in))
            (tokenizer-error (input-env in) :param-stack-full (input-param-size in)))))
      (if (listp parameters)
          (dolist (tokens parameters) (push-parameter in tokens))
          (map nil (lambda (tokens) (push-parameter in tokens)) parameters)))
    level))

(defun input-level (in index)
  "The input level at INDEX, counted from the outermost level 0."
  (declare (type input in))
  (the level (svref (input-levels in) index)))

(defun map-input-levels (function in)
  "Call FUNCTION on every open input level, innermost first."
  (declare (type input in))
  (loop for index from (1- (input-depth in)) downto 0
        do (funcall function (svref (input-levels in) index)))
  (values))

(defun end-token-list (in)
  (declare (type input in))
  (let* ((level (current-level in))
         (type (level-token-type level)))
    (cond ((= type +token-type-macro+)
           (setf (input-param-count in) (level-param-start level)))
          ((= type +token-type-u-template+)
           (if (> (input-align-state in) 500000)
               (setf (input-align-state in) 0)
               (tokenizer-error (input-env in) :interwoven-alignment-preambles))))
    (pop-level in)))

(defun back-input (in &optional (token (input-cur-tok in)))
  (declare (type input in) (type token token))
  (loop for level = (current-level in)
        while (and level
                   (= (level-state level) +state-token-list+)
                   (>= (level-loc level) (level-tend level))
                   (/= (level-token-type level) +token-type-v-template+))
        do (end-token-list in))
  (when (< token +right-brace-limit+)
    (if (< token +left-brace-limit+)
        (decf (input-align-state in))
        (incf (input-align-state in))))
  (let* ((level (push-level in))
         (single (level-single level)))
    (setf (aref single 0) token
          (level-state level) +state-token-list+
          (level-tokens level) single
          (level-start level) 0
          (level-loc level) 0
          (level-tend level) 1
          (level-token-type level) +token-type-backed-up+)
    token))

(defun reinsert-token (in token more-p)
  (declare (type input in) (type token token))
  (cond ((not more-p)
         (back-input in token))
        (t
         (let* ((level (current-level in))
                (tokens (level-tokens level))
                (loc (level-loc level))
                (tend (level-tend level)))
           (declare (type level level) (type token-list tokens) (type fixnum loc tend))
           (cond ((plusp loc)
                  (decf loc)
                  (setf (aref tokens loc) token
                        (level-loc level) loc
                        (level-start level) loc))
                 (t
                  (let* ((count (- tend loc))
                         (new-size (max 4 (* 2 count)))
                         (new-start (- new-size count 1))
                         (new-tokens (make-array new-size :element-type '(unsigned-byte 32))))
                    (replace new-tokens tokens :start1 (1+ new-start) :start2 loc :end2 tend)
                    (setf (aref new-tokens new-start) token
                          (level-tokens level) new-tokens
                          (level-start level) new-start
                          (level-loc level) new-start
                          (level-tend level) new-size))))
           (when (< token +right-brace-limit+)
             (if (< token +left-brace-limit+)
                 (decf (input-align-state in))
                 (incf (input-align-state in))))
           token))))

(defun take-raw-token (in)
  "Next token of the current token-list level with no interpretation, or NIL."
  (let ((level (current-level in)))
    (and level
         (= (level-state level) +state-token-list+)
         (< (level-loc level) (level-tend level))
         (prog1 (aref (level-tokens level) (level-loc level))
           (incf (level-loc level))))))

(defun end-input (in)
  (setf (input-force-eof in) t))

(declaim (inline hex-digit-p hex-value))
(defun hex-digit-p (b)
  (declare (type fixnum b))
  (or (<= 48 b 57) (<= 97 b 102)))

(defun hex-value (b)
  (declare (type fixnum b))
  (if (<= b 57) (- b 48) (- b 87)))

(defmacro hex-code (buffer &rest positions)
  (let ((buf (gensym)))
    `(let ((,buf ,buffer))
       (declare (ignorable ,buf))
       ,(reduce (lambda (acc p) `(+ (ash ,acc 4) (hex-value (aref ,buf ,p))))
                (rest positions)
                :initial-value `(hex-value (aref ,buf ,(first positions)))))))

(defmacro all-hex-p (buffer &rest positions)
  `(and ,@(mapcar (lambda (p) `(hex-digit-p (aref ,buffer ,p))) positions)))

(declaim (inline flip-code))
(defun flip-code (c)
  (declare (type fixnum c))
  (if (< c 64) (+ c 64) (- c 64)))

(defun process-sup-mark (in level chr)
  "LuaTeX's process_sup_mark: the replacement code when CHR starts a ^^ notation at LOC, else NIL."
  (declare (type input in) (type level level) (type fixnum chr) (optimize speed))
  (let ((buf (input-buffer in))
        (loc (level-loc level))
        (limit (level-limit level))
        (env (input-env in)))
    (declare (type octets buf) (type index loc))
    (when (= chr (aref buf loc))
      (when (< loc limit)
        (if (and (= chr (aref buf (+ loc 1))) (= chr (aref buf (+ loc 2))))
            (if (and (= chr (aref buf (+ loc 3))) (= chr (aref buf (+ loc 4))))
                (if (<= (+ loc 10) limit)
                    (if (all-hex-p buf (+ loc 5) (+ loc 6) (+ loc 7) (+ loc 8) (+ loc 9) (+ loc 10))
                        (progn
                          (setf (level-loc level) (+ loc 11))
                          (return-from process-sup-mark
                            (hex-code buf (+ loc 5) (+ loc 6) (+ loc 7) (+ loc 8) (+ loc 9) (+ loc 10))))
                        (tokenizer-error env :six-hex-digits))
                    (tokenizer-error env :six-hex-digits-end-of-input))
                (if (<= (+ loc 6) limit)
                    (if (all-hex-p buf (+ loc 3) (+ loc 4) (+ loc 5) (+ loc 6))
                        (progn
                          (setf (level-loc level) (+ loc 7))
                          (return-from process-sup-mark
                            (hex-code buf (+ loc 3) (+ loc 4) (+ loc 5) (+ loc 6))))
                        (tokenizer-error env :four-hex-digits))
                    (tokenizer-error env :four-hex-digits-end-of-input)))
            (when (and (<= (+ loc 2) limit) (all-hex-p buf (+ loc 1) (+ loc 2)))
              (setf (level-loc level) (+ loc 3))
              (return-from process-sup-mark (hex-code buf (+ loc 1) (+ loc 2))))))
      (let ((c1 (aref buf (+ loc 1))))
        (when (< c1 128)
          (incf loc 2)
          (setf (level-loc level) loc)
          (when (and (hex-digit-p c1) (<= loc limit))
            (let ((c2 (aref buf loc)))
              (when (hex-digit-p c2)
                (setf (level-loc level) (1+ loc))
                (return-from process-sup-mark (+ (ash (hex-value c1) 4) (hex-value c2))))))
          (return-from process-sup-mark (flip-code c1)))))
    nil))

(defun check-expanded-code (in level k chr)
  "LuaTeX's check_expanded_code: rewrites a ^^ notation at K-1 in place and returns true."
  (declare (type input in) (type level level) (type index k) (type fixnum chr) (optimize speed))
  (let ((buf (input-buffer in))
        (limit (level-limit level))
        (env (input-env in))
        (d 1))
    (declare (type octets buf) (type fixnum d limit))
    (when (and (= (aref buf k) chr) (< k limit))
      (if (and (= chr (aref buf (+ k 1))) (= chr (aref buf (+ k 2))))
          (if (and (= chr (aref buf (+ k 3))) (= chr (aref buf (+ k 4))))
              (if (<= (+ k 10) limit)
                  (if (all-hex-p buf (+ k 5) (+ k 6) (+ k 7) (+ k 8) (+ k 9) (+ k 10))
                      (setf d 6
                            chr (hex-code buf (+ k 5) (+ k 6) (+ k 7) (+ k 8) (+ k 9) (+ k 10)))
                      (tokenizer-error env :six-hex-digits))
                  (tokenizer-error env :six-hex-digits-end-of-input))
              (if (<= (+ k 6) limit)
                  (if (all-hex-p buf (+ k 3) (+ k 4) (+ k 5) (+ k 6))
                      (setf d 4
                            chr (hex-code buf (+ k 3) (+ k 4) (+ k 5) (+ k 6)))
                      (tokenizer-error env :four-hex-digits))
                  (tokenizer-error env :four-hex-digits-end-of-input)))
          (let ((c1 (aref buf (+ k 1))))
            (when (< c1 128)
              (if (and (hex-digit-p c1) (<= (+ k 2) limit) (hex-digit-p (aref buf (+ k 2))))
                  (setf d 2
                        chr (+ (ash (hex-value c1) 4) (hex-value (aref buf (+ k 2)))))
                  (setf chr (flip-code c1))))))
      (setf d (if (> d 2) (- (* 2 d) 1) (1+ d)))
      (flet ((put (b)
               (setf (aref buf (- k 1)) (ldb (byte 8 0) b))))
        (cond ((<= chr #x7F) (put chr))
              ((<= chr #x7FF)
               (put (+ #xC0 (floor chr #x40)))
               (incf k) (decf d)
               (put (+ #x80 (mod chr #x40))))
              ((<= chr #xFFFF)
               (put (+ #xE0 (floor chr #x1000)))
               (incf k) (decf d)
               (put (+ #x80 (floor (mod chr #x1000) #x40)))
               (incf k) (decf d)
               (put (+ #x80 (mod chr #x40))))
              (t
               (put (+ #xF0 (floor chr #x40000)))
               (incf k) (decf d)
               (put (+ #x80 (floor (mod chr #x40000) #x1000)))
               (incf k) (decf d)
               (put (+ #x80 (floor (mod chr #x1000) #x40)))
               (incf k) (decf d)
               (put (+ #x80 (mod chr #x40))))))
      (decf limit d)
      (setf (level-limit level) limit)
      (loop for l of-type fixnum from k to limit
            do (setf (aref buf l) (aref buf (+ l d))))
      t)))

(defun line-catcode-table (in level)
  (let ((override (level-catcode-table level))
        (env (input-env in)))
    (cond ((null override)
           (find-catcode-table (env-catcodes env) (current-catcode-table env)))
          ((eq override :detokenized) nil)
          (t (find-catcode-table (env-catcodes env) override)))))

(defmacro level-cat (table chr)
  `(if ,table
       (table-catcode ,table ,chr)
       (if (= ,chr 32) +cat-spacer+ +cat-other+)))

(defmacro decode-at (in buf position)
  `(multiple-value-bind (code invalid) (decode-utf8 ,buf ,position)
     (when invalid (tokenizer-error (input-env ,in) :invalid-utf8))
     (incf ,position (utf8-size code))
     code))

(defun set-cs-meaning (in cs)
  (declare (type input in) (type fixnum cs))
  (setf (input-cur-cs in) cs)
  (multiple-value-bind (cmd chr) (cs-meaning (input-env in) cs)
    (setf (input-cur-cmd in) cmd
          (input-cur-chr in) chr)))

(defun scan-control-sequence (in level table)
  (declare (type input in) (type level level) (optimize speed))
  (let ((state +state-mid-line+)
        (env (input-env in)))
    (if (> (level-loc level) (level-limit level))
        (set-cs-meaning in (null-cs env))
        (loop
          (let* ((buf (input-buffer in))
                 (k (level-loc level))
                 (chr (decode-at in buf k))
                 (cat (level-cat table chr)))
            (declare (type index k) (type fixnum chr cat))
            (block attempt
              (cond ((or (/= cat +cat-letter+) (> k (level-limit level)))
                     (setf state (if (= cat +cat-spacer+) +state-skip-blanks+ +state-mid-line+))
                     (when (and (= cat +cat-sup-mark+) (check-expanded-code in level k chr))
                       (return-from attempt)))
                    (t
                     (setf state +state-skip-blanks+)
                     (loop
                       (setf chr (decode-at in buf k)
                             cat (level-cat table chr))
                       (unless (and (= cat +cat-letter+) (<= k (level-limit level)))
                         (return)))
                     (when (and (= cat +cat-sup-mark+) (check-expanded-code in level k chr))
                       (return-from attempt))
                     (when (/= cat +cat-letter+)
                       (decf k (utf8-size chr)))))
              (set-cs-meaning in (cs-intern env buf (level-loc level) k
                                            (not (input-no-new-cs in))))
              (setf (level-loc level) k)
              (return)))))
    state))

(defun next-line (in level)
  "Returns :ok when a new line is ready, :restart when the level changed, :return when a \\read line ended."
  (declare (type input in) (type level level))
  (let ((env (input-env in))
        (kind (level-kind level)))
    (when (eq kind :read)
      (when (level-source level)
        (multiple-value-bind (octets length) (source-read-line (level-source level))
          (setf (level-source level) nil)
          (when octets
            (firm-up-line in level octets length (end-line-char env) nil t)
            (return-from next-line :ok))))
      (setf (input-cur-cmd in) 0
            (input-cur-chr in) 0)
      (return-from next-line :return))
    (incf (level-line level))
    (unless (input-force-eof in)
      (multiple-value-bind (octets length) (source-read-line (level-source level))
        (cond (octets
               (firm-up-line in level octets length (end-line-char env)
                             (and (member kind '(:scantextokens :lua))
                                  (source-last-line-p (level-source level)))
                             (eq kind :file))
               (when (eq kind :lua)
                 (setf (level-state level) +state-new-line+)))
              ((and (not (level-eof-seen level))
                    (not (eq kind :lua))
                    (every-eof env))
               (setf (level-limit level) (1- (level-start level))
                     (level-eof-seen level) t)
               (unless (eq kind :scantextokens)
                 (let ((tokens (every-eof env)))
                   (push-token-list in tokens +token-type-every-eof+)
                   (every-eof-started env tokens)))
               (return-from next-line :restart))
              (t (setf (input-force-eof in) t)))))
    (when (input-force-eof in)
      (setf (input-force-eof in) nil)
      (end-file-reading in)
      (unless (member kind '(:scantextokens :lua))
        (file-ended env kind))
      (return-from next-line :restart))
    :ok))

(defun get-next-file (in level)
  (declare (type input in) (type level level) (optimize speed))
  (let ((table (line-catcode-table in level))
        (chr 0)
        (cat 0))
    (declare (type fixnum chr cat))
    (macrolet ((deliver (cmd-form chr-form)
                 `(progn (setf (input-cur-cmd in) ,cmd-form
                               (input-cur-chr in) ,chr-form)
                         (return-from get-next-file t))))
      (tagbody
       switch
         (when (> (level-loc level) (level-limit level))
           (unless (eq (level-kind level) :lua)
             (setf (level-state level) +state-new-line+))
           (ecase (next-line in level)
             (:ok (setf table (line-catcode-table in level))
                  (go switch))
             (:return (return-from get-next-file t))
             (:restart (return-from get-next-file nil))))
         (let ((buf (input-buffer in))
               (loc (level-loc level)))
           (declare (type index loc))
           (setf chr (decode-at in buf loc)
                 (level-loc level) loc))
       reswitch
         (setf cat (level-cat table chr))
         (let ((state (level-state level)))
           (case cat
             (#.+cat-ignore+ (go switch))
             (#.+cat-escape+
              (setf (level-state level) (scan-control-sequence in level table))
              (return-from get-next-file t))
             (#.+cat-active+
              (set-cs-meaning in (active-cs (input-env in) chr (not (input-no-new-cs in))))
              (setf (level-state level) +state-mid-line+)
              (return-from get-next-file t))
             (#.+cat-sup-mark+
              (let ((replacement (process-sup-mark in level chr)))
                (when replacement
                  (setf chr replacement)
                  (go reswitch)))
              (setf (level-state level) +state-mid-line+)
              (deliver cat chr))
             (#.+cat-invalid+
              (tokenizer-error (input-env in) :invalid-character chr)
              (return-from get-next-file nil))
             (#.+cat-spacer+
              (unless (= state +state-mid-line+) (go switch))
              (setf (level-state level) +state-skip-blanks+)
              (deliver cat 32))
             (#.+cat-car-ret+
              (setf (level-loc level) (1+ (level-limit level)))
              (cond ((= state +state-mid-line+) (deliver +cat-spacer+ 32))
                    ((= state +state-skip-blanks+) (go switch))
                    (t (set-cs-meaning in (par-cs (input-env in)))
                       (return-from get-next-file t))))
             (#.+cat-comment+
              (setf (level-loc level) (1+ (level-limit level)))
              (go switch))
             (#.+cat-left-brace+
              (setf (level-state level) +state-mid-line+)
              (incf (input-align-state in))
              (deliver cat chr))
             (#.+cat-right-brace+
              (setf (level-state level) +state-mid-line+)
              (decf (input-align-state in))
              (deliver cat chr))
             (t
              (setf (level-state level) +state-mid-line+)
              (deliver cat chr))))))))

(defun get-next-token-list (in level)
  (declare (type input in) (type level level) (optimize speed))
  (let ((token (aref (level-tokens level) (level-loc level))))
    (incf (level-loc level))
    (cond ((>= token +cs-token-flag+)
           (set-cs-meaning in (- token +cs-token-flag+))
           t)
          (t
           (let ((cmd (token-cmd token))
                 (chr (token-chr token)))
             (setf (input-cur-cmd in) cmd
                   (input-cur-chr in) chr)
             (case cmd
               (#.+cat-left-brace+ (incf (input-align-state in)) t)
               (#.+cat-right-brace+ (decf (input-align-state in)) t)
               (#.+out-param-cmd+
                (let ((parameter (svref (input-params in)
                                       (+ (level-param-start level) chr -1))))
                  (push-token-list in parameter +token-type-parameter+))
                nil)
               (t t)))))))

(defun get-next (in)
  "Sets cur-cmd, cur-chr and cur-cs to the next token. Returns NIL when all input is exhausted."
  (declare (type input in) (optimize speed))
  (loop
    (setf (input-cur-cs in) 0)
    (let ((level (current-level in)))
      (cond ((null level) (return nil))
            ((/= (level-state level) +state-token-list+)
             (when (get-next-file in level) (return t)))
            ((>= (level-loc level) (level-tend level))
             (end-token-list in))
            ((get-next-token-list in level) (return t))))))

(defun get-token (in)
  "GET-NEXT with new control sequences allowed; also sets and returns cur-tok, or NIL at end of input."
  (declare (type input in))
  (setf (input-no-new-cs in) nil)
  (let ((found (get-next in)))
    (setf (input-no-new-cs in) t)
    (and found
         (setf (input-cur-tok in)
               (if (zerop (input-cur-cs in))
                   (make-token (input-cur-cmd in) (input-cur-chr in))
                   (cs-token (input-cur-cs in)))))))

(defun collect-tokens (in)
  (loop for token = (get-token in) while token collect token))
