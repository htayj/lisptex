(in-package #:lisptex.hyph.tests)

(defparameter *test-alphabet*
  #(97 98 99 100 101 102
    #x00E4 #x00DF #x0159 #x0142 #x0151
    #x03B1 #x0436 #x2019 #x1D400 #x1F600))

(defparameter *test-uppercase-map*
  '((97 . 65)
    (98 . 66)
    (99 . 67)
    (100 . 68)
    (101 . 69)
    (102 . 70)
    (#x00E4 . #x00C4)
    (#x0159 . #x0158)
    (#x0142 . #x0141)
    (#x0151 . #x0150)
    (#x03B1 . #x0391)
    (#x0436 . #x0416)))

(defun alphabet-cp (idx)
  (aref *test-alphabet* (mod idx (length *test-alphabet*))))

(defun uppercase-variant-cp (cp)
  (or (cdr (assoc cp *test-uppercase-map*)) cp))

(defun configure-test-hjcodes (lang)
  (loop for cp across *test-alphabet* do
    (lang-set-hjcode lang cp cp)
    (let ((uc (uppercase-variant-cp cp)))
      (unless (= uc cp)
        (lang-set-hjcode lang uc cp))))
  (lang-set-hjcode lang 45 45)
  lang)

(defun ascii-ws-p (ch)
  (member (char-code ch) '(9 10 11 12 13 32)))

(defun split-ascii-ws (str)
  (let ((tokens '())
        (len (length str))
        (i 0))
    (loop while (< i len) do
      (loop while (and (< i len) (ascii-ws-p (char str i))) do (incf i))
      (let ((start i))
        (loop while (and (< i len) (not (ascii-ws-p (char str i)))) do (incf i))
        (when (> i start)
          (push (subseq str start i) tokens))))
    (nreverse tokens)))

(defun naive-parse-pattern-batches (batches)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (batch batches table)
      (dolist (tok (split-ascii-ws batch))
        (when (< (utf8-byte-length tok) 255)
          (let ((chars '())
                (digits (make-array (1+ (length tok)) :initial-element 0))
                (k 0))
            (loop for ch across tok
                  for cp = (char-code ch) do
                    (if (<= 48 cp 57)
                        (setf (aref digits k) (- cp 48))
                        (progn
                          (push cp chars)
                          (incf k))))
            (when (plusp k)
              (setf (gethash (nreverse chars) table)
                    (subseq digits 0 (1+ k))))))))))

(defun raise-levels (hyphens start levels)
  (loop for level across levels
        for i from start
        do (setf (aref hyphens i) (max (aref hyphens i) level))))

(defun quadratic-levels (patterns text)
  "The levels between the characters of TEXT from every pattern that occurs in it."
  (let ((hyphens (make-array (1+ (length text)) :initial-element 0)))
    (loop for i from 0 below (length text)
          do (loop for j from (1+ i) to (length text)
                   for levels = (gethash (subseq text i j) patterns)
                   when levels do (raise-levels hyphens i levels)))
    hyphens))

(defun starts-pattern-p (text patterns)
  (loop for chars being the hash-keys of patterns
        thereis (eql (mismatch text chars) (if (= (length text) (length chars))
                                               nil
                                               (length text)))))

(defun incremental-levels (batches text)
  "What LuaTeX finds after loading BATCHES one by one. Each load brings an automaton of all patterns
so far, but a character that some earlier load already had at the start of a pattern still leads
into the automaton of that load. MATCHED is what has been read of a pattern, back to front."
  (let ((loads (loop for end from 1 to (length batches)
                     collect (naive-parse-pattern-batches (subseq batches 0 end))))
        (hyphens (make-array (1+ (length text)) :initial-element 0))
        (patterns nil)
        (matched '()))
    (loop for char in text
          for end from 1
          do (loop
               (when (null matched)
                 (setf patterns (find-if (lambda (load) (starts-pattern-p (list char) load)) loads))
                 (when patterns (setf matched (list char)))
                 (return))
               (when (starts-pattern-p (reverse (cons char matched)) patterns)
                 (push char matched)
                 (return))
               (setf matched (loop for shorter on (rest (reverse matched))
                                   when (starts-pattern-p shorter patterns)
                                     return (reverse shorter))))
             (when patterns
               (loop for suffix on (reverse matched)
                     for levels = (gethash suffix patterns)
                     when levels do (raise-levels hyphens (- end (length suffix)) levels))))
    hyphens))

(defun naive-hyphenate (levels batches effective-cps lhmin rhmin hmin &key (uc-hyph t) first-is-uc)
  "Break positions from what the function LEVELS makes of BATCHES and a word between full stops."
  (let* ((lh (normalize-hyphen-min lhmin))
         (rh (normalize-hyphen-min rhmin))
         (n (length effective-cps)))
    (if (or (and (not uc-hyph) first-is-uc)
            (< n (+ lh rh))
            (and (> hmin 0) (< n hmin)))
        '()
        (let ((hyphens (funcall levels batches (append (list 46) effective-cps (list 46)))))
          (loop for k from (max 1 lh) to (- n rh)
                when (oddp (aref hyphens (1+ k)))
                  collect k)))))

(defun naive-quadratic-hyphenate (batches &rest arguments)
  "For patterns loaded at once."
  (apply #'naive-hyphenate
         (lambda (batches text) (quadratic-levels (naive-parse-pattern-batches batches) text))
         batches arguments))

(c:def-generator pattern-segment ()
  (c:generator (c:tuple (integer 0 15) (integer 0 9))))

(c:def-generator pattern-ast ()
  (c:generator
   (c:tuple (boolean)
            (integer 0 9)
            (list (pattern-segment) :min-length 1 :max-length 5)
            (boolean)
            (integer 0 9))))

(c:def-generator pattern-batch-ast ()
  (c:generator (list (pattern-ast) :min-length 1 :max-length 18)))

(c:def-generator word-letter-ast ()
  (c:generator (c:tuple (integer 0 15) (boolean))))

(c:def-generator word-ast ()
  (c:generator (list (word-letter-ast) :min-length 1 :max-length 14)))

(c:def-generator pattern-trial-ast ()
  (c:generator
   (c:tuple (list (pattern-batch-ast) :min-length 1 :max-length 3)
            (word-ast)
            (integer -1 5)
            (integer -1 5)
            (integer -1 8)
            (boolean))))

(defun render-pattern-ast (node)
  (destructuring-bind (left-dot lead-digit segments right-dot right-digit) node
    (with-output-to-string (s)
      (when left-dot (write-char #\. s))
      (when (plusp lead-digit) (format s "~d" lead-digit))
      (dolist (seg segments)
        (destructuring-bind (idx digit) seg
          (write-char (code-char (alphabet-cp idx)) s)
          (when (plusp digit) (format s "~d" digit))))
      (when right-dot
        (write-char #\. s)
        (when (plusp right-digit) (format s "~d" right-digit))))))

(defun render-pattern-batch (batch-ast)
  (with-output-to-string (s)
    (loop for (node . rest) on batch-ast do
      (write-string (render-pattern-ast node) s)
      (when rest (write-char #\Space s)))))

(defun decode-word-ast (word-ast)
  (let ((input-cps '())
        (effective-cps '())
        (first-uc nil))
    (loop for (idx uc-p) in word-ast
          for i from 0
          for base = (alphabet-cp idx)
          for actual = (if uc-p (uppercase-variant-cp base) base) do
            (when (and (= i 0) (/= actual base))
              (setf first-uc t))
            (push actual input-cps)
            (push base effective-cps))
    (values (nreverse input-cps) (nreverse effective-cps) first-uc)))

(defun agrees-with-naive-p (trial)
  (destructuring-bind (batch-asts word-ast lhmin rhmin hmin uc-hyph) trial
    (let ((batches (mapcar #'render-pattern-batch batch-asts))
          (table (make-language-table)))
      (multiple-value-bind (input-cps effective-cps first-uc)
          (decode-word-ast word-ast)
        (let ((lang (lang-new nil table)))
          (configure-test-hjcodes lang)
          (setf (lang-hyphenation-min lang) hmin)
          (dolist (b batches)
            (lang-patterns lang b))
          (let ((actual (hyphenate-word lang input-cps
                                        :left-hyphen-min lhmin
                                        :right-hyphen-min rhmin
                                        :uc-hyph uc-hyph))
                (arguments (list batches effective-cps lhmin rhmin hmin
                                 :uc-hyph uc-hyph :first-is-uc first-uc)))
            (and (equal actual (apply #'naive-hyphenate #'incremental-levels arguments))
                 (or (rest batches)
                     (equal actual (apply #'naive-quadratic-hyphenate arguments))))))))))

(defun serialized-patterns-round-trip-p (trial)
  (destructuring-bind (batch-asts word-ast lhmin rhmin hmin uc-hyph) trial
    (let ((batches (mapcar #'render-pattern-batch batch-asts))
          (table (make-language-table)))
      (multiple-value-bind (input-cps effective-cps first-uc)
          (decode-word-ast word-ast)
        (declare (ignore effective-cps first-uc))
        (let ((l1 (lang-new nil table))
              (l2 (lang-new nil table)))
          (configure-test-hjcodes l1)
          (configure-test-hjcodes l2)
          (setf (lang-hyphenation-min l1) hmin
                (lang-hyphenation-min l2) hmin)
          (let ((l3 (lang-new nil table)))
            (dolist (b batches) (lang-patterns l3 b))
            (lang-patterns l2 (lang-patterns l3))
            (lang-patterns l1 (format nil "~{~a~^ ~}" batches))
            (equal (hyphenate-word l1 input-cps
                                   :left-hyphen-min lhmin
                                   :right-hyphen-min rhmin
                                   :uc-hyph uc-hyph)
                   (hyphenate-word l2 input-cps
                                   :left-hyphen-min lhmin
                                   :right-hyphen-min rhmin
                                   :uc-hyph uc-hyph))))))))

(defun pattern-bounds-respected-p (trial)
  (destructuring-bind (batch-asts word-ast lhmin rhmin hmin uc-hyph) trial
    (let ((batches (mapcar #'render-pattern-batch batch-asts))
          (table (make-language-table)))
      (multiple-value-bind (input-cps effective-cps first-uc)
          (decode-word-ast word-ast)
        (declare (ignore effective-cps first-uc))
        (let ((lang (lang-new nil table))
              (n (length input-cps))
              (lh (normalize-hyphen-min lhmin))
              (rh (normalize-hyphen-min rhmin)))
          (configure-test-hjcodes lang)
          (setf (lang-hyphenation-min lang) hmin)
          (dolist (b batches) (lang-patterns lang b))
          (let ((positions (hyphenate-word lang input-cps
                                           :left-hyphen-min lhmin
                                           :right-hyphen-min rhmin
                                           :uc-hyph uc-hyph)))
            (if (or (<= lhmin 0)
                    (<= rhmin 0)
                    (< n (+ lh rh))
                    (and (> hmin 0) (< n hmin)))
                (null positions)
                (and (every (lambda (pos)
                              (and (<= (max 1 lh) pos (- n rh))
                                   (<= 1 pos (1- n))))
                            positions)
                     (loop for (a b) on positions
                           always (or (null b) (< a b)))))))))))

(c:def-generator short-letter-list ()
  (c:generator (list (integer 0 11) :min-length 0 :max-length 2)))

(c:def-generator exception-step-ast ()
  (c:generator
   (or (c:tuple (integer 0 2) (integer 0 11) (boolean))
       (c:tuple (integer 3 3)
                (short-letter-list)
                (short-letter-list)
                (short-letter-list)
                (integer -1 9)
                (integer 0 11)
                (boolean)))))

(c:def-generator exception-ast ()
  (c:generator
   (c:tuple (integer 0 11)
            (boolean)
            (list (exception-step-ast) :min-length 1 :max-length 6))))

(c:def-generator exception-override-trial-ast ()
  (c:generator
   (c:tuple (pattern-batch-ast)
            (list (exception-ast) :min-length 1 :max-length 4)
            (word-ast)
            (integer 1 3)
            (integer 1 3)
            (integer 0 2)
            (integer 0 200)
            (integer 0 12000))))

(defun decode-exception-ast (exc-ast pre-char post-char hyph-pen exc-pen)
  (destructuring-bind (first-idx first-uc-p steps) exc-ast
    (let* ((first-base (alphabet-cp first-idx))
           (first-actual (if first-uc-p (uppercase-variant-cp first-base) first-base))
           (word-cps (list first-actual))
           (clean-cps (list first-base))
           (breaks '())
           (spec-out (make-string-output-stream)))
      (write-char (code-char first-base) spec-out)
      (dolist (step steps)
        (if (<= (first step) 2)
            (destructuring-bind (kind idx uc-p) step
              (let* ((base (alphabet-cp idx))
                     (actual (if uc-p (uppercase-variant-cp base) base))
                     (pos (length word-cps)))
                (ecase kind
                  (0
                   (write-char (code-char base) spec-out)
                   (push actual word-cps)
                   (push base clean-cps))
                  (1
                   (write-char #\- spec-out)
                   (write-char (code-char base) spec-out)
                   (push (make-hyphen-break
                          :position pos
                          :replace-count 0
                          :pre (if (> pre-char 0) (list pre-char) '())
                          :post (if (> post-char 0) (list post-char) '())
                          :replace '()
                          :penalty hyph-pen)
                         breaks)
                   (push actual word-cps)
                   (push base clean-cps))
                  (2
                   (write-char #\= spec-out)
                   (write-char (code-char base) spec-out)
                   (push 45 word-cps)
                   (push 45 clean-cps)
                   (push actual word-cps)
                   (push base clean-cps)))))
            (destructuring-bind (tag pre-idxs post-idxs rep-idxs pen-digit tail-idx tail-uc-p) step
              (declare (ignore tag))
              (let* ((pos (length word-cps))
                     (pre-cps (mapcar #'alphabet-cp pre-idxs))
                     (post-cps (mapcar #'alphabet-cp post-idxs))
                     (rep-bases (mapcar #'alphabet-cp rep-idxs))
                     (rep-actuals (mapcar (lambda (cp)
                                            (if tail-uc-p (uppercase-variant-cp cp) cp))
                                          rep-bases))
                     (tail-base (alphabet-cp tail-idx))
                     (tail-actual (if tail-uc-p (uppercase-variant-cp tail-base) tail-base))
                     (pen (if (<= 0 pen-digit 9)
                              (if (> exc-pen 0)
                                  (if (> exc-pen 10000) exc-pen (* pen-digit exc-pen))
                                  hyph-pen)
                              hyph-pen)))
                (write-char #\{ spec-out)
                (dolist (cp pre-cps) (write-char (code-char cp) spec-out))
                (write-string "}{" spec-out)
                (dolist (cp post-cps) (write-char (code-char cp) spec-out))
                (write-string "}{" spec-out)
                (dolist (cp rep-bases) (write-char (code-char cp) spec-out))
                (write-char #\} spec-out)
                (when (<= 0 pen-digit 9)
                  (format spec-out "[~d]" pen-digit))
                (write-char (code-char tail-base) spec-out)
                (dolist (cp rep-actuals) (push cp word-cps))
                (dolist (cp rep-bases) (push cp clean-cps))
                (push tail-actual word-cps)
                (push tail-base clean-cps)
                (push (make-hyphen-break
                       :position pos
                       :replace-count (length rep-actuals)
                       :pre pre-cps
                       :post post-cps
                       :replace rep-actuals
                       :penalty pen)
                      breaks)))))
      (values (get-output-stream-string spec-out)
              (nreverse word-cps)
              (nreverse clean-cps)
              (nreverse breaks)))))

(defun exceptions-override-patterns-p (trial)
  (destructuring-bind (pat-batch-ast exc-asts probe-word-ast lhmin rhmin hyph-char-mode hyph-pen exc-pen)
      trial
    (let* ((table (make-language-table))
           (lang (lang-new nil table))
           (pre-char (ecase hyph-char-mode (0 45) (1 0) (2 #x2010)))
           (post-char (ecase hyph-char-mode (0 0) (1 45) (2 #x00B7)))
           (adversarial-odd (with-output-to-string (s)
                              (loop for cp across *test-alphabet* do
                                (format s "1~c1 " (code-char cp)))))
           (batch-str (concatenate 'string adversarial-odd (render-pattern-batch pat-batch-ast)))
           (exc-map (make-hash-table :test #'equal))
           (exc-specs '()))
      (configure-test-hjcodes lang)
      (setf (lang-pre-hyphen-char lang) pre-char
            (lang-post-hyphen-char lang) post-char)
      (lang-patterns lang batch-str)
      (dolist (e-ast exc-asts)
        (multiple-value-bind (spec word-cps clean-cps expected-breaks)
            (decode-exception-ast e-ast pre-char post-char hyph-pen exc-pen)
          (unless (equal (lang-clean lang spec) (codepoints-to-string clean-cps))
            (return-from exceptions-override-patterns-p nil))
          (push spec exc-specs)
          (setf (gethash clean-cps exc-map)
                (list word-cps expected-breaks))))
      (lang-hyphenation lang (format nil "~{~a~^ ~}" (nreverse exc-specs)))
      (maphash
       (lambda (clean-cps entry)
         (declare (ignore clean-cps))
         (destructuring-bind (word-cps expected-breaks) entry
           (let ((n (length word-cps))
                 (lh (normalize-hyphen-min lhmin))
                 (rh (normalize-hyphen-min rhmin)))
             (multiple-value-bind (positions actual-breaks)
                 (hyphenate-word lang word-cps
                                 :left-hyphen-min lhmin
                                 :right-hyphen-min rhmin
                                 :uc-hyph t
                                 :hyphen-penalty hyph-pen
                                 :exception-penalty exc-pen)
               (if (< n (+ lh rh))
                   (unless (and (null positions) (null actual-breaks))
                     (return-from exceptions-override-patterns-p nil))
                   (let ((expected-pos (remove-duplicates
                                        (mapcar #'hyphen-break-position expected-breaks))))
                     (unless (and (equal positions expected-pos)
                                  (equalp actual-breaks expected-breaks))
                       (return-from exceptions-override-patterns-p nil))))))))
       exc-map)
      (multiple-value-bind (probe-input probe-eff first-uc)
          (decode-word-ast probe-word-ast)
        (declare (ignore first-uc))
        (unless (gethash probe-eff exc-map)
          (let ((actual (hyphenate-word lang probe-input
                                        :left-hyphen-min lhmin
                                        :right-hyphen-min rhmin
                                        :uc-hyph t))
                (expected (naive-quadratic-hyphenate (list batch-str) probe-eff
                                                     lhmin rhmin -1 :uc-hyph t)))
            (unless (equal actual expected)
              (return-from exceptions-override-patterns-p nil)))))
      (lang-clear-hyphenation lang)
      (maphash
       (lambda (clean-cps entry)
         (destructuring-bind (word-cps expected-breaks) entry
           (declare (ignore expected-breaks))
           (unless (member 45 clean-cps)
             (let ((actual (hyphenate-word lang word-cps
                                           :left-hyphen-min lhmin
                                           :right-hyphen-min rhmin
                                           :uc-hyph t))
                   (expected (naive-quadratic-hyphenate (list batch-str) clean-cps
                                                        lhmin rhmin -1 :uc-hyph t)))
               (unless (equal actual expected)
                 (return-from exceptions-override-patterns-p nil))))))
       exc-map)
      t)))

(p:define-test hyph-properties)

(p:define-test agrees-with-naive-quadratic-matcher
  :parent hyph-properties
  (let ((c:*num-trials* 1500)
        (c:*list-size* 14))
    (p:true (c:check-it (c:generator (pattern-trial-ast))
                        #'agrees-with-naive-p
                        :regression-file nil))))

(p:define-test pattern-serialization-round-trip
  :parent hyph-properties
  (let ((c:*num-trials* 600)
        (c:*list-size* 12))
    (p:true (c:check-it (c:generator (pattern-trial-ast))
                        #'serialized-patterns-round-trip-p
                        :regression-file nil))))

(p:define-test hyphen-min-bounds-property
  :parent hyph-properties
  (let ((c:*num-trials* 1000)
        (c:*list-size* 14))
    (p:true (c:check-it (c:generator (pattern-trial-ast))
                        #'pattern-bounds-respected-p
                        :regression-file nil))))

(p:define-test exceptions-override-patterns
  :parent hyph-properties
  (let ((c:*num-trials* 1000)
        (c:*list-size* 10))
    (p:true (c:check-it (c:generator (exception-override-trial-ast))
                        #'exceptions-override-patterns-p
                        :regression-file nil))))
