(in-package #:lisptex.hyph)

;;; Codes by character, 0 for none, in pages of 256.

(defconstant +code-pages+ #x1100)
(deftype code-table () '(simple-vector #.+code-pages+))
(deftype code-page () '(simple-array (signed-byte 32) (256)))

(defun make-code-table ()
  (make-array +code-pages+ :initial-element nil))

(declaim (inline code-ref))
(defun code-ref (table cp)
  (declare (type code-table table) (type fixnum cp))
  (if (<= 0 cp #x10FFFF)
      (let ((page (svref table (ash cp -8))))
        (if page (aref (the code-page page) (logand cp 255)) 0))
      0))

(defun (setf code-ref) (value table cp)
  (declare (type code-table table) (type (integer 0 #x10FFFF) cp value))
  (let ((page (or (svref table (ash cp -8))
                  (setf (svref table (ash cp -8))
                        (make-array 256 :element-type '(signed-byte 32) :initial-element 0)))))
    (setf (aref (the code-page page) (logand cp 255)) value)))

(defun copy-code-table (table)
  (declare (type code-table table))
  (map 'simple-vector (lambda (page) (and page (copy-seq (the code-page page)))) table))

(defstruct (language-table (:constructor %make-language-table))
  (languages (make-array +max-tex-languages+ :initial-element nil)
             :type simple-vector)
  (next-id 0 :type fixnum)
  (lccodes (make-code-table) :type code-table))

(defun initialize-initex-lccodes (codes)
  (declare (type code-table codes))
  (fill codes nil)
  (loop for uc of-type fixnum from 65 to 90
        for lc of-type fixnum = (+ uc 32) do
          (setf (code-ref codes uc) lc
                (code-ref codes lc) lc))
  codes)

(defun make-language-table ()
  (let ((tbl (%make-language-table)))
    (initialize-initex-lccodes (language-table-lccodes tbl))
    tbl))

(defvar *language-table* (make-language-table))

(defun reset-language-table (&optional (table *language-table*))
  (declare (type language-table table))
  (fill (language-table-languages table) nil)
  (setf (language-table-next-id table) 0)
  (initialize-initex-lccodes (language-table-lccodes table))
  table)

(defmacro with-language-table ((&optional (table '(make-language-table))) &body body)
  `(let ((*language-table* ,table))
     ,@body))

(defun set-lc-code (cp val &optional (table *language-table*))
  (declare (type fixnum cp val)
           (type language-table table))
  (unless (and (<= 0 cp #x10FFFF) (<= 0 val #x10FFFF))
    (signal-hyph-error "lccode out of Unicode range: ~d -> ~d" cp val))
  (setf (code-ref (language-table-lccodes table) cp) val))

(declaim (ftype (function (fixnum &optional language-table) fixnum) get-lc-code))
(defun get-lc-code (cp &optional (table *language-table*))
  (declare (type fixnum cp)
           (type language-table table))
  (code-ref (language-table-lccodes table) cp))

(defstruct (tex-language (:constructor %make-tex-language))
  (id 0 :type fixnum :read-only t)
  (table *language-table* :type language-table :read-only t)
  (patterns nil :type (or null hyphen-dict))
  (exceptions nil :type (or null hash-table))
  (hjcodes nil :type (or null code-table))
  (pre-hyphen-char 45 :type fixnum)
  (post-hyphen-char 0 :type fixnum)
  (pre-exhyphen-char 0 :type fixnum)
  (post-exhyphen-char 0 :type fixnum)
  (hyphenation-min -1 :type fixnum))

(defun lang-id (lang)
  (declare (type tex-language lang))
  (tex-language-id lang))

(defun lang-pre-hyphen-char (lang)
  (declare (type tex-language lang))
  (tex-language-pre-hyphen-char lang))

(defun (setf lang-pre-hyphen-char) (val lang)
  (declare (type fixnum val)
           (type tex-language lang))
  (setf (tex-language-pre-hyphen-char lang) val))

(defun lang-post-hyphen-char (lang)
  (declare (type tex-language lang))
  (tex-language-post-hyphen-char lang))

(defun (setf lang-post-hyphen-char) (val lang)
  (declare (type fixnum val)
           (type tex-language lang))
  (setf (tex-language-post-hyphen-char lang) val))

(defun lang-pre-exhyphen-char (lang)
  (declare (type tex-language lang))
  (tex-language-pre-exhyphen-char lang))

(defun (setf lang-pre-exhyphen-char) (val lang)
  (declare (type fixnum val)
           (type tex-language lang))
  (setf (tex-language-pre-exhyphen-char lang) val))

(defun lang-post-exhyphen-char (lang)
  (declare (type tex-language lang))
  (tex-language-post-exhyphen-char lang))

(defun (setf lang-post-exhyphen-char) (val lang)
  (declare (type fixnum val)
           (type tex-language lang))
  (setf (tex-language-post-exhyphen-char lang) val))

(defun lang-hyphenation-min (lang)
  (declare (type tex-language lang))
  (tex-language-hyphenation-min lang))

(defun (setf lang-hyphenation-min) (val lang)
  (declare (type fixnum val)
           (type tex-language lang))
  (setf (tex-language-hyphenation-min lang) val))

(defun hj-codes-from-lc-codes (lang)
  (declare (type tex-language lang))
  (setf (tex-language-hjcodes lang)
        (copy-code-table (language-table-lccodes (tex-language-table lang))))
  lang)

(defun new-language (n &optional (table *language-table*) saving-hyph-codes)
  (declare (type integer n)
           (type language-table table))
  (let ((langs (language-table-languages table))
        (limit (1- +max-tex-languages+))
        (slot -1))
    (declare (type fixnum limit slot))
    (cond
      ((>= n 0)
       (when (>= n +max-tex-languages+)
         (return-from new-language nil))
       (setf slot (the fixnum n))
       (when (and (/= slot limit)
                  (<= (language-table-next-id table) slot))
         (setf (language-table-next-id table) (1+ slot))))
      (t
       (let ((cur (language-table-next-id table)))
         (declare (type fixnum cur))
         (loop while (and (< cur +max-tex-languages+)
                          (not (null (svref langs cur)))) do
           (incf cur))
         (when (>= cur limit)
           (return-from new-language nil))
         (setf slot cur
               (language-table-next-id table) (1+ cur)))))
    (when (and (>= slot 0)
               (< slot limit)
               (null (svref langs slot)))
      (let ((lang (%make-tex-language :id slot :table table)))
        (when saving-hyph-codes
          (hj-codes-from-lc-codes lang))
        (setf (svref langs slot) lang)
        lang))))

(defun get-language (n &optional (table *language-table*) saving-hyph-codes)
  (declare (type integer n)
           (type language-table table))
  (when (and (>= n 0) (< n +max-tex-languages+))
    (or (svref (language-table-languages table) n)
        (new-language n table saving-hyph-codes))))

(defun lang-new (&optional id (table *language-table*) saving-hyph-codes)
  (declare (type language-table table))
  (if (null id)
      (or (new-language -1 table saving-hyph-codes)
          (signal-hyph-error "lang.new(): no room for a new language"))
      (progn
        (check-type id integer)
        (or (get-language id table saving-hyph-codes)
            (signal-hyph-error "lang.new(~d): undefined language" id)))))

(defun lang-set-hjcode (lang cp &optional val)
  (declare (type tex-language lang)
           (type fixnum cp))
  (let ((actual (if (null val) cp (the fixnum val))))
    (declare (type fixnum actual))
    (unless (and (<= 0 cp #x10FFFF) (<= 0 actual #x10FFFF))
      (signal-hyph-error "hjcode out of Unicode range: ~d -> ~d" cp actual))
    (setf (code-ref (or (tex-language-hjcodes lang)
                        (setf (tex-language-hjcodes lang) (make-code-table)))
                    cp)
          actual)
    nil))

(declaim (ftype (function (tex-language fixnum) fixnum) lang-get-hjcode))
(defun lang-get-hjcode (lang cp)
  (declare (type tex-language lang)
           (type fixnum cp)
           (optimize (speed 3) (safety 1)))
  (let ((codes (tex-language-hjcodes lang)))
    (if codes
        (code-ref codes cp)
        (get-lc-code cp (tex-language-table lang)))))

(declaim (inline effective-hj-codepoint))
(defun effective-hj-codepoint (lang cp)
  (declare (type tex-language lang)
           (type fixnum cp)
           (optimize (speed 3) (safety 1)))
  (let ((hj (lang-get-hjcode lang cp)))
    (declare (type fixnum hj))
    (if (<= hj 32) cp hj)))

(defun load-patterns (lang pattern-string)
  (declare (type tex-language lang)
           (type string pattern-string))
  (when (plusp (length pattern-string))
    (let ((dict (or (tex-language-patterns lang)
                    (setf (tex-language-patterns lang) (make-hyphen-dict)))))
      (hnj-hyphen-load dict pattern-string)))
  nil)

(defun clear-patterns (lang)
  (declare (type tex-language lang))
  (let ((dict (tex-language-patterns lang)))
    (when dict
      (reset-hyphen-dict dict)))
  nil)

(defun lang-clear-patterns (lang)
  (clear-patterns lang))

(defun lang-patterns (lang &optional (pattern-string nil supplied-p))
  (declare (type tex-language lang))
  (if supplied-p
      (progn
        (check-type pattern-string string)
        (load-patterns lang pattern-string))
      (let ((dict (tex-language-patterns lang)))
        (when dict
          (serialize-patterns dict)))))

(defun exception-token-end (string start)
  (declare (type string string)
           (type fixnum start))
  (let ((len (length string))
        (bytes 0)
        (i start))
    (declare (type fixnum len bytes i))
    (loop while (and (< i len) (not (ascii-space-char-p (char string i)))) do
      (incf bytes (utf8-codepoint-bytes (char-code (char string i))))
      (incf i)
      (when (> bytes +max-word-len+)
        (return-from exception-token-end (values i t))))
    (values i nil)))

(defun clean-hyphenation-token (lang str start end)
  (declare (type tex-language lang)
           (type string str)
           (type fixnum start end))
  (let ((out (make-string (- end start)))
        (out-idx 0)
        (i start))
    (declare (type fixnum out-idx i))
    (flet ((emit (cp)
             (declare (type fixnum cp))
             (setf (schar out out-idx)
                   (code-char (effective-hj-codepoint lang cp)))
             (incf out-idx)))
      (loop while (< i end) do
        (let ((cp (char-code (char str i))))
          (declare (type fixnum cp))
          (incf i)
          (cond
            ((= cp 45))
            ((= cp 61)
             (emit 45))
            ((= cp 123)
             (let ((items 0))
               (declare (type fixnum items))
               (flet ((close-group ()
                        (when (< i end)
                          (incf items)
                          (incf i)))
                      (skip-group ()
                        (loop while (and (< i end) (char/= (char str i) #\})) do
                          (incf i))))
                 (skip-group)
                 (close-group)
                 (skip-group)
                 (close-group)
                 (when (and (< i end) (char= (char str i) #\{))
                   (incf i))
                 (loop while (and (< i end) (char/= (char str i) #\})) do
                   (emit (char-code (char str i)))
                   (incf i))
                 (close-group))
               (unless (= items 3)
                 (signal-hyph-error "exception syntax error"))
               (when (and (<= (+ i 3) end)
                          (char= (char str i) #\[)
                          (<= 48 (char-code (char str (+ i 1))) 57)
                          (char= (char str (+ i 2)) #\]))
                 (incf i 3))))
            (t
             (emit cp))))))
    (subseq out 0 out-idx)))

(defun clean-hyphenation (lang buffer)
  (declare (type tex-language lang)
           (type string buffer))
  (multiple-value-bind (end too-long-p) (exception-token-end buffer 0)
    (when too-long-p
      (signal-hyph-error "exception too long"))
    (clean-hyphenation-token lang buffer 0 end)))

(defun lang-clean (lang buffer)
  (clean-hyphenation lang buffer))

(defvar *exception-table-hook* nil
  "NIL, or a function of a language and :CREATE or :CLEAR, called when the language gets its table
of exceptions or loses it. LuaTeX keeps that table in Lua's registry, so a host that has to hand
out the same registry references takes and releases one here.")

(defun load-hyphenation (lang exceptions-string)
  (declare (type tex-language lang)
           (type string exceptions-string))
  (let ((ht (or (tex-language-exceptions lang)
                (progn
                  (when *exception-table-hook* (funcall *exception-table-hook* lang :create))
                  (setf (tex-language-exceptions lang)
                        (make-hash-table :test #'equal)))))
        (len (length exceptions-string))
        (i 0))
    (declare (type fixnum len i))
    (loop while (< i len) do
      (loop while (and (< i len) (ascii-space-char-p (char exceptions-string i))) do
        (incf i))
      (multiple-value-bind (end too-long-p) (exception-token-end exceptions-string i)
        (when (> end i)
          (restart-case
              (if too-long-p
                  (signal-hyph-error "exception too long")
                  (setf (gethash (clean-hyphenation-token lang exceptions-string i end) ht)
                        (subseq exceptions-string i end)))
            (skip-exception ()
              :report "Skip malformed hyphenation exception."
              nil)))
        (setf i end))))
  nil)

(defun clear-hyphenation (lang)
  (declare (type tex-language lang))
  (when (and (tex-language-exceptions lang) *exception-table-hook*)
    (funcall *exception-table-hook* lang :clear))
  (setf (tex-language-exceptions lang) nil)
  nil)

(defun lang-clear-hyphenation (lang)
  (clear-hyphenation lang))

(defun lang-hyphenation (lang &optional (exceptions-string nil supplied-p))
  (declare (type tex-language lang))
  (if supplied-p
      (progn
        (check-type exceptions-string string)
        (load-hyphenation lang exceptions-string))
      (let ((ht (tex-language-exceptions lang)))
        (when (and ht (plusp (hash-table-count ht)))
          (with-output-to-string (out)
            (maphash (lambda (k v)
                       (declare (ignore k))
                       (write-char #\Space out)
                       (write-string v out))
                     ht))))))

(defstruct hyphen-break
  (position 0 :type fixnum)
  (replace-count 0 :type fixnum)
  (pre '() :type list)
  (post '() :type list)
  (replace '() :type list)
  (penalty 0 :type fixnum))

(defun exception-group (uword index)
  (declare (type simple-string uword)
           (type fixnum index))
  (let ((len (length uword))
        (i (1+ index))
        (codes '()))
    (declare (type fixnum len i))
    (flet ((code (k)
             (if (< k len) (char-code (schar uword k)) 0)))
      (loop while (and (< i len) (/= (code (1+ i)) 125)) do
        (push (code (1+ i)) codes)
        (incf i)))
    (values (nreverse codes) (1+ i))))

(defun apply-exception-replacement (lang word-vec replacement hyphen-penalty exception-penalty)
  "LuaTeX's do_exception for a word that is alone in its list. BREAK-POS counts the characters up to
the place reached. A replacement of exactly the rest of the word moves LuaTeX to the node after the
word, where it no longer notices the end: a further break then follows at the length of the word,
but a hyphen is an error, for which LuaTeX stops with a failed assertion."
  (declare (type tex-language lang)
           (type codepoint-vector word-vec)
           (type string replacement)
           (type fixnum hyphen-penalty exception-penalty))
  (let* ((uword (coerce replacement 'simple-string))
         (len (length uword))
         (word-len (length word-vec))
         (pre-char (tex-language-pre-hyphen-char lang))
         (post-char (tex-language-post-hyphen-char lang))
         (default-pre (if (> pre-char 0) (list pre-char) '()))
         (default-post (if (> post-char 0) (list post-char) '()))
         (breaks '())
         (i 0)
         (break-pos 1)
         (past-end nil))
    (declare (type fixnum len word-len pre-char post-char i break-pos))
    (flet ((peek (offset)
             (let ((at (+ i offset)))
               (if (< at len) (schar uword at) #\Nul)))
           (at-end-p ()
             (and (not past-end) (= break-pos word-len)))
           (add-break (count pre post penalty)
             (push (make-hyphen-break
                    :position break-pos
                    :replace-count count
                    :pre pre
                    :post post
                    :replace (loop for k of-type fixnum from break-pos below (+ break-pos count)
                                   collect (aref word-vec k))
                    :penalty penalty)
                   breaks)))
      (loop while (< i len) do
        (case (peek 1)
          (#\Nul (return))
          (#\-
           (when (at-end-p) (return))
           (when past-end
             (signal-hyph-error "hyphen after the end of the word in the exception ~a" uword))
           (add-break 0 default-pre default-post hyphen-penalty))
          (#\{
           (multiple-value-bind (pre i1) (exception-group uword i)
             (multiple-value-bind (post i2) (exception-group uword i1)
               (multiple-value-bind (replaced i3) (exception-group uword i2)
                 (setf i i3)
                 (when (at-end-p) (return))
                 (let* ((wanted (length replaced))
                        (left (- word-len break-pos))
                        (count (min wanted left))
                        (penalty hyphen-penalty))
                   (declare (type fixnum wanted left count penalty))
                   (when (and (< (+ i 3) len)
                              (char= (peek 1) #\[) (char<= #\0 (peek 2) #\9) (char= (peek 3) #\]))
                     (cond ((> exception-penalty 10000)
                            (setf penalty exception-penalty))
                           ((> exception-penalty 0)
                            (setf penalty (* (digit-char-p (peek 2)) exception-penalty))))
                     (incf i 3))
                   (add-break count pre post penalty)
                   (incf break-pos count)
                   (cond ((or past-end (> wanted left)) (return))
                         ((char= (peek 1) #\{) (decf i))
                         ((= count left) (setf past-end t))
                         (t (incf break-pos))))))))
          (t
           (when past-end (return))
           (incf break-pos)))
        (when (at-end-p) (return))
        (incf i)))
    (let* ((ordered-breaks (nreverse breaks))
           (positions '())
           (last-pos -1))
      (declare (type fixnum last-pos))
      (dolist (b ordered-breaks)
        (let ((p (hyphen-break-position b)))
          (declare (type fixnum p))
          (unless (= p last-pos)
            (push p positions)
            (setf last-pos p))))
      (values (nreverse positions) ordered-breaks))))

(defun hyphenate-word (lang codepoints
                       &key (left-hyphen-min 2)
                            (right-hyphen-min 3)
                            (uc-hyph t)
                            (hyphen-penalty 50)
                            (exception-penalty 0))
  (declare (type tex-language lang)
           (type integer left-hyphen-min right-hyphen-min)
           (type fixnum hyphen-penalty exception-penalty))
  (let* ((word-vec (sequence-to-codepoint-vector codepoints))
         (word-len (length word-vec)))
    (declare (type fixnum word-len))
    (when (or (zerop word-len) (>= word-len +max-word-len+))
      (return-from hyphenate-word (values '() '())))
    (let ((first-cp (aref word-vec 0)))
      (declare (type fixnum first-cp))
      (let ((first-hj (lang-get-hjcode lang first-cp)))
        (declare (type fixnum first-hj))
        (when (and (not uc-hyph) (> first-hj 32) (/= first-hj first-cp))
          (return-from hyphenate-word (values '() '())))))
    (let ((lhmin (normalize-hyphen-min left-hyphen-min))
          (rhmin (normalize-hyphen-min right-hyphen-min))
          (hmin (tex-language-hyphenation-min lang))
          (effective (make-array word-len :element-type 'fixnum)))
      (declare (type fixnum lhmin rhmin hmin))
      (loop for idx of-type fixnum from 0 below word-len
            for wpos of-type fixnum = (1+ idx)
            for cp of-type fixnum = (aref word-vec idx)
            for hj of-type fixnum = (lang-get-hjcode lang cp) do
              (when (and (>= hj 1) (<= hj 32))
                (let ((adj (if (= hj 32) 0 hj)))
                  (declare (type fixnum adj))
                  (when (<= wpos lhmin)
                    (setf lhmin (+ (- lhmin adj) 1))
                    (when (< lhmin 0) (setf lhmin 1)))
                  (when (>= wpos rhmin)
                    (setf rhmin (+ (- rhmin adj) 1))
                    (when (< rhmin 0) (setf rhmin 1)))
                  (setf hmin (+ (- hmin adj) 1))
                  (when (< hmin 0)
                    (setf rhmin 1))))
              (setf (aref effective idx) (if (<= hj 32) cp hj)))
      (when (or (< word-len (+ lhmin rhmin))
                (and (> hmin 0) (< word-len hmin)))
        (return-from hyphenate-word (values '() '())))
      (let ((exc-ht (tex-language-exceptions lang)))
        (when exc-ht
          (let* ((clean-key (codepoints-to-string effective))
                 (replacement (gethash clean-key exc-ht)))
            (when replacement
              (return-from hyphenate-word
                (apply-exception-replacement lang word-vec replacement
                                             hyphen-penalty exception-penalty))))))
      (let ((dict (tex-language-patterns lang)))
        (if (null dict)
            (values '() '())
            (let* ((hyphens (hnj-match-levels dict effective))
                   (start-pos (max 1 lhmin))
                   (end-pos (- word-len rhmin))
                   (pre-char (tex-language-pre-hyphen-char lang))
                   (post-char (tex-language-post-hyphen-char lang))
                   (default-pre (if (> pre-char 0) (list pre-char) '()))
                   (default-post (if (> post-char 0) (list post-char) '()))
                   (positions '())
                   (breaks '()))
              (declare (type fixnum start-pos end-pos pre-char post-char))
              (loop for k of-type fixnum from start-pos to end-pos do
                (when (logbitp 0 (aref hyphens (1+ k)))
                  (push k positions)
                  (push (make-hyphen-break
                         :position k
                         :replace-count 0
                         :pre default-pre
                         :post default-post
                         :replace '()
                         :penalty hyphen-penalty)
                        breaks)))
              (values (nreverse positions) (nreverse breaks))))))))

(defun hyphenate-word-discretionaries (lang codepoints
                                       &key (left-hyphen-min 2)
                                            (right-hyphen-min 3)
                                            (uc-hyph t)
                                            (hyphen-penalty 50)
                                            (exception-penalty 0))
  (nth-value 1
             (hyphenate-word lang codepoints
                             :left-hyphen-min left-hyphen-min
                             :right-hyphen-min right-hyphen-min
                             :uc-hyph uc-hyph
                             :hyphen-penalty hyphen-penalty
                             :exception-penalty exception-penalty)))

(defun apply-hyphenation-breaks (codepoints breaks)
  (let* ((vec (sequence-to-codepoint-vector codepoints))
         (len (length vec))
         (idx 0)
         (out '()))
    (declare (type fixnum len idx))
    (dolist (b breaks)
      (let ((pos (hyphen-break-position b))
            (rep (hyphen-break-replace-count b)))
        (declare (type fixnum pos rep))
        (loop while (< idx pos) do
          (push (aref vec idx) out)
          (incf idx))
        (push b out)
        (incf idx rep)))
    (loop while (< idx len) do
      (push (aref vec idx) out)
      (incf idx))
    (nreverse out)))
