(in-package :lisptex.shape)

(defun language (shaper number)
  (hyph:get-language number (shaper-languages shaper)))

(defun hj-code (shaper language code)
  (if language
      (hyph:lang-get-hjcode language code)
      (hyph:get-lc-code code (shaper-languages shaper))))

(defun hyphen-chars (language)
  "The characters before and after the break of a syllable discretionary."
  (if language
      (values (hyph:lang-pre-hyphen-char language) (hyph:lang-post-hyphen-char language))
      (values -1 -1)))

(defun part-characters (codes parent)
  "Copies of the glyph PARENT showing CODES."
  (let ((head nil) (tail nil))
    (dolist (code codes head)
      (let ((glyph (copy-node parent)))
        (setf (glyph-char glyph) code)
        (if tail (couple tail glyph) (setf head glyph))
        (setf tail glyph)))))

(defun insert-discretionary (after pre post replace penalty)
  "Put a discretionary after the node AFTER, or in its place if AFTER is REPLACE itself."
  (let* ((attributes (node-attr after))
         (disc (new-node +disc+ +syllable-disc+)))
    (setf (disc-penalty disc) penalty)
    (cond ((eq after replace)
           (try-couple disc (vlink after))
           (couple (alink after) disc)
           (setf (alink after) nil
                 (vlink after) nil))
          (t
           (try-couple disc (vlink after))
           (couple after disc)))
    (let ((font (if (glyph-p replace) (glyph-font replace) 0)))
      (dolist (part (list pre post))
        (do-nodes (glyph part)
          (when (zerop (glyph-font glyph))
            (setf (glyph-font glyph) font)))))
    (when attributes
      (dolist (part (list pre post replace disc))
        (loop for node = part then (vlink node)
              while node
              do (assign-attributes node attributes)
              until (eq part disc))))
    (setf (disc-pre disc) pre
          (disc-post disc) post
          (disc-replace disc) replace)
    disc))

(defun style-of (node)
  "The font and language data that LuaTeX reads from NODE. Exceptions such as a-- and characters
that count for several put a break before a node that is no glyph; LuaTeX then finds other fields
at that place. What it finds behind a penalty or in a discretionary is an address; this is 0."
  (typecase node
    (glyph (values (glyph-font node) (glyph-language-data node)))
    (disc (values (disc-penalty node) 0))
    (penalty (values (penalty-amount node) 0))
    (spacing (values (spacing-width node) (spacing-shrink node)))
    (kern (values (kern-width node) (kern-expansion node)))
    (box (values (box-width node) 0))
    (rule (values (rule-width node) 0))
    (ins (values (ins-cost node) 0))
    (dir (values (dir-level node) (dir-reference-h node)))
    (t (values 0 0))))

(defun hyphen-glyph (code like)
  "A character CODE in the style of the node LIKE."
  (let ((glyph (raw-glyph)))
    (setf (node-subtype glyph) +character-bit+
          (glyph-char glyph) code)
    (multiple-value-bind (font language-data) (style-of like)
      (setf (glyph-font glyph) font
            (glyph-language-data glyph) (ldb (byte 32 0) language-data)))
    (assign-attributes glyph (node-attr like))
    glyph))

(defun insert-syllable-discretionary (shaper after pre-char post-char)
  "Put a discretionary after the node AFTER. An exception that goes on past the end of its word can
ask for one at the end of the list, where LuaTeX stops with a failed assertion."
  (unless (vlink after)
    (error 'shape-error :message "a hyphen of an exception lies past the end of the list"))
  (let ((disc (new-node +disc+ +syllable-disc+)))
    (setf (disc-penalty disc) (shaper-hyphen-penalty shaper))
    (couple disc (vlink after))
    (couple after disc)
    (assign-attributes disc (node-attr after))
    (when (plusp pre-char)
      (setf (disc-pre disc) (hyphen-glyph pre-char after)))
    (when (plusp post-char)
      (setf (disc-post disc) (hyphen-glyph post-char (vlink disc))))
    disc))

(defun automatic-penalty (shaper)
  (case (shaper-hyphen-penalty-mode shaper)
    ((1 3 6) (shaper-hyphen-penalty shaper))
    ((4 7 8) (shaper-automatic-hyphen-penalty shaper))
    (t (shaper-ex-hyphen-penalty shaper))))

(defun lone-character (code)
  (let ((glyph (new-node +glyph+)))
    (setf (node-subtype glyph) +character-bit+
          (glyph-char glyph) code)
    glyph))

(defun compound-word-break (shaper hyphen)
  "Turn the explicit HYPHEN into a discretionary that shows it when there is no break."
  (let* ((language (language shaper (glyph-language hyphen)))
         (pre (if language (hyph:lang-pre-exhyphen-char language) -1))
         (post (if language (hyph:lang-post-exhyphen-char language) -1))
         (disc (insert-discretionary
                hyphen
                (lone-character (if (plusp pre) pre (shaper-ex-hyphen-char shaper)))
                (when (plusp post) (lone-character post))
                hyphen
                (shaper-ex-hyphen-penalty shaper))))
    (setf (node-subtype disc) +automatic-disc+
          (disc-penalty disc) (automatic-penalty shaper))
    disc))

(defun flatten-replacement (replace)
  "Put the shown text of each discretionary in the list REPLACE in its place."
  (loop with node = replace
        while node
        do (let ((next (vlink node)))
             (when (disc-p node)
               (let ((shown (disc-replace node)))
                 (setf (vlink (disc-replace-head node)) nil
                       (alink shown) nil)
                 (if (eq node replace)
                     (setf replace shown)
                     (try-couple (alink node) shown))
                 (try-couple shown next)
                 (flush-node node)))
             (setf node next)))
  replace)

(defun cut-replacement (after count)
  "Take COUNT glyphs and discretionaries behind AFTER out of the list."
  (let ((replace (vlink after))
        (last after))
    (loop while (and (plusp count) last)
          do (setf last (vlink last))
             (if (or (glyph-p last) (disc-p last))
                 (decf count)
                 (return)))
    (try-couple after (vlink last))
    (setf (vlink last) nil)
    (flatten-replacement replace)))

(defun broken-exception (number)
  (cerror "Go on with the exception." 'shape-error
          :message (format nil "broken pattern ~d" number)))

(defun apply-exception (shaper word-start end exception)
  "Insert the discretionaries that the string EXCEPTION asks for between WORD-START and END."
  (declare (type string exception))
  (let ((length (length exception))
        (after word-start)
        (i 0))
    (declare (type fixnum i))
    (multiple-value-bind (pre-char post-char)
        (hyphen-chars (language shaper (glyph-language word-start)))
      (labels ((peek (offset)
                 (let ((at (+ i offset)))
                   (if (< at length) (char exception at) #\Nul)))
               (part ()
                 (incf i)
                 (prog1 (loop while (and (< i length) (char/= (peek 1) #\}))
                              collect (char-code (peek 1))
                              do (incf i))
                   (incf i)))
               (check (number)
                 (when (or (= i length) (char/= (peek 1) #\{))
                   (broken-exception number)))
               (penalty ()
                 (cond ((and (< (+ i 3) length)
                             (char= (peek 1) #\[) (char<= #\0 (peek 2) #\9) (char= (peek 3) #\]))
                        (let ((unit (shaper-exception-penalty shaper))
                              (digit (digit-char-p (peek 2))))
                          (incf i 3)
                          (cond ((> unit 10000) unit)
                                ((plusp unit) (* digit unit))
                                (t (shaper-hyphen-penalty shaper)))))
                       (t (shaper-hyphen-penalty shaper)))))
        (loop while (< i length)
              do (case (peek 1)
                   (#\Nul (return))
                   (#\-
                    (when (eq (vlink after) end) (return))
                    (insert-syllable-discretionary shaper after pre-char post-char)
                    (setf after (vlink after)))
                   (#\{
                    (let ((pre (part-characters (part) word-start))
                          (post (progn (check 1) (part-characters (part) word-start)))
                          (count (progn (check 2) (length (part)))))
                      (when (= i length) (broken-exception 3))
                      (when (eq (vlink after) end) (return))
                      (let ((replace (and (plusp count) (cut-replacement after count))))
                        (setf after (vlink (insert-discretionary after pre post replace
                                                                 (penalty)))))
                      (when (char= (peek 1) #\{)
                        (decf i)
                        (setf after (alink after)))))
                   (t (setf after (vlink after))))
                 (when (or (null after) (eq (vlink after) end)) (return))
                 (incf i))))))

(defun insert-pattern-breaks (shaper dictionary word-start codes left right pre-char post-char)
  "Break the word at WORD-START, whose characters are CODES for the patterns, from the glyph
LEFT to the glyph before RIGHT."
  (let ((levels (hyph:hnj-match-levels dictionary (hyph:sequence-to-codepoint-vector codes)))
        (position 2)
        (here word-start))
    (declare (type fixnum position))
    (loop until (eq here left)
          do (incf position)
             (setf here (vlink here)))
    (loop until (eq here right)
          do (when (oddp (aref levels position))
               (setf here (insert-syllable-discretionary shaper here pre-char post-char)))
             (incf position)
             (setf here (vlink here)))))

(defun ex-hyphen-p (shaper node)
  (and (glyph-p node) (= (glyph-char node) (shaper-ex-hyphen-char shaper))))

(defun next-word-start (shaper node)
  "The first character at or after NODE where a word can start."
  (let ((start-ok t)
        (math-level 1)
        (strict (member (shaper-hyphenation-bounds shaper) '(1 3))))
    (declare (type fixnum math-level))
    (loop while node
          do (typecase node
               (boundary
                (when (= (node-subtype node) +word-boundary+) (setf start-ok t)))
               ((or box rule dir whatsit)
                (cond ((= (node-id node) +unset+) (setf start-ok nil))
                      (strict (setf start-ok nil))))
               (glue (setf start-ok t))
               (math
                (loop while (plusp math-level)
                      do (setf node (vlink node))
                         (when (null node) (return-from next-word-start nil))
                         (when (math-p node)
                           (incf math-level (if (zerop (node-subtype node)) 1 -1)))))
               (glyph
                (when (simple-character-p node)
                  (let* ((char (glyph-char node))
                         (number (glyph-language node)))
                    (cond
                      ((= char (shaper-ex-hyphen-char shaper))
                       (let ((next (vlink node)))
                         (cond ((and (zerop (shaper-automatic-hyphen-mode shaper))
                                     (glyph-p next)
                                     (not (ex-hyphen-p shaper next)))
                                (setf node (compound-word-break shaper node)))
                               (t
                                (loop while (ex-hyphen-p shaper next)
                                      do (setf node next
                                               next (vlink node)))
                                (when (null next) (return-from next-word-start nil)))))
                       (setf start-ok nil))
                      ((and start-ok (>= number (shaper-first-valid-language shaper)))
                       (let ((code (hj-code shaper (language shaper number) char)))
                         (when (plusp code)
                           (if (or (plusp (glyph-uc-hyph node)) (= code char) (<= code 32))
                               (return-from next-word-start node)
                               (setf start-ok nil)))))))))
               (t (setf start-ok nil)))
             (setf node (vlink node)))
    nil))

(defun word-end-p (shaper node)
  "Whether a word that stops before NODE is really over there."
  (let ((language (if (glyph-p node) (glyph-language node) 0)))
    (loop while (or (and (simple-character-p node) (= (glyph-language node) language))
                    (and (kern-p node) (= (node-subtype node) +font-kern+)))
          do (setf node (vlink node)))
    (typecase node
      ((or null glue penalty boundary) t)
      (glyph (simple-character-p node))
      (kern (<= +explicit-kern+ (node-subtype node) +italic-kern+))
      ((or box rule dir whatsit ins adjust)
       (and (/= (node-id node) +unset+)
            (not (member (shaper-hyphenation-bounds shaper) '(2 3)))))
      (t nil))))

(defstruct (word (:conc-name word-))
  "The word being collected. CODES, its characters as patterns and exceptions see them, are in
reverse order; LENGTH does not count the hyphens of a compound word."
  (start nil :type (or null glyph))
  (compound-start nil :type (or null glyph))
  (codes '() :type list)
  (length 0 :type fixnum)
  (left-min 0 :type fixnum)
  (right-min 0 :type fixnum)
  (minimum 0 :type fixnum))

(defun shorten-minima (word weight)
  "Account for a character that counts as WEIGHT characters."
  (let ((change (- 1 weight)))
    (with-accessors ((left word-left-min) (right word-right-min) (minimum word-minimum)
                     (length word-length))
        word
      (when (<= length left)
        (incf left change)
        (when (minusp left) (setf left 1)))
      (when (>= length right)
        (incf right change)
        (when (minusp right) (setf right 1)))
      (incf minimum change)
      (when (minusp minimum) (setf right 1)))))

(defun hyphenate-word-nodes (shaper language word end)
  "Insert breaks into WORD, which ends before the node END. False if LuaTeX would leave the
whole list alone from here on."
  (let* ((codes (reverse (word-codes word)))
         (exceptions (hyph:tex-language-exceptions language))
         (exception (and exceptions
                         (gethash (hyph:codepoints-to-string codes) exceptions)))
         (dictionary (hyph:tex-language-patterns language)))
    (cond
      (exception
       (apply-exception shaper (or (word-compound-start word) (word-start word)) end exception))
      ((word-compound-start word))
      (dictionary
       (let ((left (word-start word))
             (right end))
         (loop repeat (1- (word-left-min word))
               do (setf left (vlink left)))
         (when (eq left right)
           (return-from hyphenate-word-nodes nil))
         (when (and left
                    (loop repeat (word-right-min word)
                          do (setf right (alink right))
                          never (or (null right) (eq right left))))
           (multiple-value-bind (pre-char post-char) (hyphen-chars language)
             (insert-pattern-breaks shaper dictionary (word-start word) codes left right
                                    pre-char post-char))))))
    t))

(defun collect-word (shaper word node language number)
  "Add characters from NODE on to WORD. Return the node that stopped it and the reason, one of
:END, :HYPHEN or :TOO-LONG."
  (let ((valid (>= number (shaper-first-valid-language shaper))))
    (loop
      (unless (and (simple-character-p node) (= (glyph-language node) number))
        (return (values node :end)))
      (let* ((char (glyph-char node))
             (code (if valid (hj-code shaper language char) 0)))
        (cond ((= char (shaper-ex-hyphen-char shaper))
               (return (values node :hyphen)))
              ((not (plusp code))
               (return (values node :end))))
        (when (>= (incf (word-length word)) hyph:+max-word-len+)
          (loop while (glyph-p node) do (setf node (vlink node)))
          (return (values node :too-long)))
        (when (<= code 32)
          (shorten-minima word (if (= code 32) 0 code))
          (setf code char))
        (push code (word-codes word))
        (setf node (vlink node))))))

(defun hyphenate-from (shaper node)
  (loop with word = (make-word)
        while node
        do (let* ((number (glyph-language node))
                  (language (language shaper number)))
             (setf (word-start word) node
                   (word-left-min word) (glyph-left-min node)
                   (word-right-min word) (glyph-right-min node)
                   (word-minimum word) (if language (hyph:lang-hyphenation-min language) -1))
             (multiple-value-bind (end reason) (collect-word shaper word node language number)
               (setf node end)
               (let ((compound nil))
                 (ecase reason
                   (:too-long)
                   (:hyphen
                    (let ((next (vlink node)))
                      (cond ((and (<= 0 (shaper-automatic-hyphen-mode shaper) 1)
                                  (simple-character-p next)
                                  (not (ex-hyphen-p shaper next)))
                             (setf node (compound-word-break shaper node))
                             (unless (zerop (shaper-compound-hyphen-mode shaper))
                               (unless (word-compound-start word)
                                 (setf (word-compound-start word) (word-start word)))
                               (push 45 (word-codes word))
                               (setf node next
                                     compound t)))
                            (t
                             (loop while (and (simple-character-p next)
                                              (ex-hyphen-p shaper next))
                                   do (setf node next
                                            next (vlink node)))
                             (when (null next) (setf node nil))))))
                   (:end
                    (when (and (word-end-p shaper node)
                               language
                               (>= number (shaper-first-valid-language shaper))
                               (>= (word-length word)
                                   (+ (word-left-min word) (word-right-min word)))
                               (or (<= (word-minimum word) 0)
                                   (>= (word-length word) (word-minimum word)))
                               (/= 0 (glyph-font (word-start word)))
                               (>= (funcall (shaper-hyphen-char shaper)
                                            (glyph-font (word-start word)))
                                   0))
                      (unless (hyphenate-word-nodes shaper language word node)
                        (return)))))
                 (unless compound
                   (setf word (make-word)
                         node (next-word-start shaper node))))))))

(defun hyphenate (shaper head tail)
  "LuaTeX's hnj_hyphenation: insert discretionaries in the list from HEAD to TAIL. HEAD must have
a node before it, or be no explicit hyphen."
  (when tail
    (with-shaper (shaper)
      (let ((start (next-word-start shaper
                                    (loop for node = head then (vlink node)
                                          while (and node (not (simple-character-p node)))
                                          finally (return node)))))
        (when start
          (let ((rest (vlink tail)))
            (couple tail (new-penalty 0 +word-penalty+))
            (hyphenate-from shaper start)
            (flush-node (vlink tail))
            (setf (vlink tail) rest))))))
  (values))
