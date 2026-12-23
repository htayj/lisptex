(in-package #:lisptex.hyph.tests)

(defun find-luatex-program ()
  (multiple-value-bind (out err code)
      (uiop:run-program '("which" "luatex")
                        :output '(:string :stripped t)
                        :error-output :string
                        :ignore-error-status t)
    (declare (ignore err))
    (when (and (zerop code) (plusp (length out)))
      out)))

(defun find-hyph-utf8-dir ()
  (let ((root (uiop:getenv "LISPTEX_TEXLIVE_ROOT")))
    (when (and root (plusp (length root)))
      (let ((candidate (merge-pathnames
                        "share/texmf/tex/generic/hyph-utf8/patterns/txt/"
                        (uiop:ensure-directory-pathname root))))
        (when (probe-file (merge-pathnames "hyph-en-us.pat.txt" candidate))
          (return-from find-hyph-utf8-dir candidate)))))
  (multiple-value-bind (out err code)
      (uiop:run-program '("kpsewhich" "hyph-en-us.pat.txt")
                        :output '(:string :stripped t)
                        :error-output :string
                        :ignore-error-status t)
    (declare (ignore err))
    (when (and (zerop code) (plusp (length out)))
      (uiop:pathname-directory-pathname (pathname out)))))

(defun extract-stems-and-alphabet (pat-string hyp-string)
  (let ((alpha-ht (make-hash-table :test #'eql))
        (stems-vec (make-array 256 :adjustable t :fill-pointer 0)))
    (dolist (tok (split-ascii-ws pat-string))
      (let ((stem '()))
        (loop for ch across tok
              for cp = (char-code ch) do
                (unless (or (= cp 46) (<= 48 cp 57) (<= cp 32))
                  (setf (gethash cp alpha-ht) t)
                  (push cp stem)))
        (when stem
          (vector-push-extend (nreverse stem) stems-vec))))
    (when hyp-string
      (dolist (tok (split-ascii-ws hyp-string))
        (loop for ch across tok
              for cp = (char-code ch) do
                (unless (or (= cp 45) (= cp 61) (= cp 123) (= cp 125)
                            (= cp 91) (= cp 93) (<= 48 cp 57) (<= cp 32))
                  (setf (gethash cp alpha-ht) t)))))
    (let ((alpha (make-array (hash-table-count alpha-ht) :fill-pointer 0)))
      (maphash (lambda (cp present)
                 (declare (ignore present))
                 (vector-push cp alpha))
               alpha-ht)
      (sort alpha #'<)
      (values stems-vec alpha))))

(defun next-prng (state)
  (logand #x7FFFFFFF (+ (* state 1103515245) 12345)))

(defun serialize-expected-node-stream (word-cps breaks)
  (with-output-to-string (s)
    (let ((first t))
      (dolist (item (apply-hyphenation-breaks word-cps breaks))
        (unless first (write-char #\; s))
        (setf first nil)
        (if (integerp item)
            (format s "G:~d" item)
            (format s "D:~{~d~^,~}|~{~d~^,~}|~{~d~^,~}|~d"
                    (hyphen-break-pre item)
                    (hyphen-break-post item)
                    (hyphen-break-replace item)
                    (hyphen-break-penalty item)))))))

(defparameter *oracle-temp-counter* 0)

(defun run-luatex-oracle-script (luatex-bin lua-source)
  (let* ((dir (merge-pathnames
               (format nil "lisptex-hyph-oracle-~d-~d/"
                       (sb-unix:unix-getpid)
                       (incf *oracle-temp-counter*))
               (uiop:temporary-directory)))
         (script-path (merge-pathnames "oracle.lua" dir)))
    (ensure-directories-exist script-path)
    (unwind-protect
         (progn
           (with-open-file (out script-path :direction :output
                                            :if-exists :supersede
                                            :external-format :utf-8)
             (write-string lua-source out))
           (multiple-value-bind (stdout stderr code)
               (uiop:run-program
                (list "bash" "-c" "ulimit -v 4000000; exec timeout 60 \"$@\"" "oracle"
                      luatex-bin
                      "--ini"
                      "--interaction=batchmode"
                      "\\catcode123=1 \\catcode125=2 \\directlua{tex.enableprimitives('', tex.extraprimitives()); dofile('oracle.lua'); os.exit(0)}")
                :directory dir
                :output :string
                :error-output :string
                :ignore-error-status t)
             (unless (zerop code)
               (error "LuaTeX oracle failed (exit ~d):~%~a~%~a" code stdout stderr))
             stdout))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun extract-oracle-lines (stdout)
  (let ((results (make-hash-table :test #'eql)))
    (with-input-from-string (in stdout)
      (loop for line = (read-line in nil nil)
            while line do
              (when (and (>= (length line) 4)
                         (string= "RES " line :end2 4))
                (let* ((sp (position #\Space line :start 4))
                       (id (parse-integer line :start 4 :end sp))
                       (payload (subseq line (1+ sp))))
                  (setf (gethash id results)
                        (string-right-trim '(#\Return) payload))))))
    results))

(defun write-lua-oracle-header (out)
  (write-line "local fid = font.define({ name = 'oraclefont', hyphenchar = 45, characters = {} })" out)
  (write-line "tex.exhyphenchar = -1" out)
  (write-line "local function ustr(t)" out)
  (write-line "  local b = {}" out)
  (write-line "  for i = 1, #t do b[i] = utf8.char(t[i]) end" out)
  (write-line "  return table.concat(b)" out)
  (write-line "end" out)
  (write-line "local function gcps(h)" out)
  (write-line "  local t = {}" out)
  (write-line "  while h do t[#t+1] = tostring(h.char); h = h.next end" out)
  (write-line "  return table.concat(t, ',')" out)
  (write-line "end" out)
  (write-line "local function run_word(id, lid, cps, lhmin, rhmin, uchyph, hpen, epen)" out)
  (write-line "  tex.hyphenpenalty = hpen" out)
  (write-line "  tex.exceptionpenalty = epen" out)
  (write-line "  local head, prev = nil, nil" out)
  (write-line "  for i = 1, #cps do" out)
  (write-line "    local g = node.new('glyph', 1)" out)
  (write-line "    g.font = fid; g.char = cps[i]; g.lang = lid" out)
  (write-line "    g.left = lhmin; g.right = rhmin; g.uchyph = uchyph" out)
  (write-line "    if not head then head = g else prev.next = g; g.prev = prev end" out)
  (write-line "    prev = g" out)
  (write-line "  end" out)
  (write-line "  if head then lang.hyphenate(head) end" out)
  (write-line "  local items = {}" out)
  (write-line "  local n = head" out)
  (write-line "  while n do" out)
  (write-line "    if n.id == node.id('glyph') then" out)
  (write-line "      items[#items+1] = 'G:' .. tostring(n.char)" out)
  (write-line "    elseif n.id == node.id('disc') then" out)
  (write-line "      items[#items+1] = string.format('D:%s|%s|%s|%d', gcps(n.pre), gcps(n.post), gcps(n.replace), n.penalty)" out)
  (write-line "    end" out)
  (write-line "    n = n.next" out)
  (write-line "  end" out)
  (write-line "  io.stdout:write('RES ', tostring(id), ' ', table.concat(items, ';'), '\\n')" out)
  (write-line "  if head then node.flush_list(head) end" out)
  (write-line "end" out))

(defun generate-hyph-utf8-cases (lang-codes hyph-dir &key (words-per-lang 250))
  (let ((table (make-language-table))
        (cases '())
        (case-id 0)
        (rng 20261223)
        (lua-buf (make-string-output-stream)))
    (write-lua-oracle-header lua-buf)
    (dolist (code lang-codes)
      (let* ((pat-file (merge-pathnames (format nil "hyph-~a.pat.txt" code) hyph-dir))
             (hyp-file (merge-pathnames (format nil "hyph-~a.hyp.txt" code) hyph-dir))
             (pat-str (uiop:read-file-string pat-file :external-format :utf-8))
             (hyp-str (when (probe-file hyp-file)
                        (uiop:read-file-string hyp-file :external-format :utf-8)))
             (lang (lang-new nil table))
             (lang-idx (position code lang-codes :test #'string=))
             (hmin (ecase (mod lang-idx 4) (0 -1) (1 0) (2 4) (3 6)))
             (pre-ch (ecase (mod lang-idx 3) (0 45) (1 #x2010) (2 0)))
             (post-ch (ecase (mod lang-idx 3) (0 0) (1 0) (2 45))))
        (setf (lang-hyphenation-min lang) hmin
              (lang-pre-hyphen-char lang) pre-ch
              (lang-post-hyphen-char lang) post-ch)
        (multiple-value-bind (stems alpha)
            (extract-stems-and-alphabet pat-str hyp-str)
          (loop for cp across alpha do
            (lang-set-hjcode lang cp cp)
            (let ((uc-ch (char-upcase (code-char cp))))
              (when (and uc-ch
                         (/= (char-code uc-ch) cp)
                         (not (find (char-code uc-ch) alpha)))
                (lang-set-hjcode lang (char-code uc-ch) cp))))
          (let* ((letters (remove-if (lambda (cp) (< cp 65)) alpha))
                 (c0 (aref letters 0))
                 (c1 (aref letters (min 1 (1- (length letters)))))
                 (c2 (aref letters (min 2 (1- (length letters)))))
                 (c3 (aref letters (min 3 (1- (length letters)))))
                 (synthetic-disc-exc
                   (format nil "~c~c{~c-}{-~c}{~c~c}[3]~c~c"
                           (code-char c0) (code-char c1)
                           (code-char c2) (code-char c3)
                           (code-char c2) (code-char c3)
                           (code-char c0) (code-char c1)))
                 (synthetic-disc-word
                   (list c0 c1 c2 c3 c0 c1))
                 (combined-hyp (if hyp-str
                                   (format nil "~a ~a" hyp-str synthetic-disc-exc)
                                   synthetic-disc-exc)))
            (lang-patterns lang pat-str)
            (lang-hyphenation lang combined-hyp)
            (format lua-buf "do~%  local l = lang.new()~%")
            (format lua-buf "  local lid = lang.id(l)~%")
            (format lua-buf "  lang.hyphenationmin(l, ~d)~%" hmin)
            (format lua-buf "  lang.prehyphenchar(l, ~d)~%" pre-ch)
            (format lua-buf "  lang.posthyphenchar(l, ~d)~%" post-ch)
            (loop for cp across alpha do
              (format lua-buf "  lang.sethjcode(l, ~d, ~d)~%" cp cp)
              (let ((uc-ch (char-upcase (code-char cp))))
                (when (and uc-ch
                           (/= (char-code uc-ch) cp)
                           (not (find (char-code uc-ch) alpha)))
                  (format lua-buf "  lang.sethjcode(l, ~d, ~d)~%" (char-code uc-ch) cp))))
            (format lua-buf "  local pf = assert(io.open(~s, 'rb')); local ps = pf:read('*a'); pf:close()~%"
                    (namestring pat-file))
            (format lua-buf "  lang.patterns(l, ps)~%")
            (when (probe-file hyp-file)
              (format lua-buf "  local hf = assert(io.open(~s, 'rb')); local hs = hf:read('*a'); hf:close()~%"
                      (namestring hyp-file))
              (format lua-buf "  lang.hyphenation(l, hs)~%"))
            (format lua-buf "  lang.hyphenation(l, utf8.char(~d,~d,123,~d,45,125,123,45,~d,125,123,~d,~d,125,91,51,93,~d,~d))~%"
                    c0 c1 c2 c3 c2 c3 c0 c1)
            (let ((hyp-words
                    (when hyp-str
                      (coerce (loop for tok in (split-ascii-ws hyp-str)
                                    collect (string-to-codepoints (lang-clean lang tok)))
                              'vector))))
              (dotimes (widx words-per-lang)
                (setf rng (next-prng rng))
                (let* ((word-cps
                         (cond
                           ((= widx 0)
                            synthetic-disc-word)
                           ((and hyp-words (plusp (length hyp-words)) (< (mod rng 10) 2))
                            (aref hyp-words (mod (ash rng -4) (length hyp-words))))
                           (t
                            (setf rng (next-prng rng))
                            (let ((n-stems (+ 1 (mod rng 5)))
                                  (acc '()))
                              (dotimes (s n-stems)
                                (setf rng (next-prng rng))
                                (let ((stem (aref stems (mod rng (length stems)))))
                                  (dolist (cp stem) (push cp acc)))
                                (when (zerop (mod rng 3))
                                  (setf rng (next-prng rng))
                                  (push (aref alpha (mod rng (length alpha))) acc)))
                              (let ((w (nreverse acc)))
                                (when (and w (zerop (mod widx 7)))
                                  (let ((uc (char-upcase (code-char (first w)))))
                                    (when uc
                                      (setf w (cons (char-code uc) (rest w))))))
                                w)))))
                       (lhmin (aref #(2 1 2 3 0) (mod widx 5)))
                       (rhmin (aref #(3 1 2 2 0) (mod (floor widx 5) 5)))
                       (uchyph (if (zerop (mod widx 11)) nil t))
                       (hpen (if (zerop (mod widx 4)) 25 50))
                       (epen (if (zerop (mod widx 3)) 100 0))
                       (id (incf case-id)))
                  (multiple-value-bind (positions breaks)
                      (hyphenate-word lang word-cps
                                      :left-hyphen-min lhmin
                                      :right-hyphen-min rhmin
                                      :uc-hyph uchyph
                                      :hyphen-penalty hpen
                                      :exception-penalty epen)
                    (declare (ignore positions))
                    (let ((expected-stream (serialize-expected-node-stream word-cps breaks)))
                      (push (list id code word-cps lhmin rhmin uchyph expected-stream) cases)
                      (format lua-buf "  run_word(~d, lid, {~{~d~^,~}}, ~d, ~d, ~d, ~d, ~d)~%"
                              id word-cps lhmin rhmin (if uchyph 1 0) hpen epen))))))
            (format lua-buf "end~%")))))
    (values (nreverse cases) (get-output-stream-string lua-buf))))

(p:define-test hyph-oracle)

(defun discover-available-hyph-utf8-langs (hyph-dir)
  (let ((codes '()))
    (dolist (p (sort (directory (merge-pathnames "hyph-*.pat.txt" hyph-dir))
                     #'string< :key #'namestring))
      (let* ((name (file-namestring p))
             (code (subseq name 5 (- (length name) 8))))
        (push code codes)))
    (nreverse codes)))

(p:define-test agrees-with-luatex-on-hyph-utf8-corpus
  :parent hyph-oracle
  (let ((luatex-bin (find-luatex-program))
        (hyph-dir (find-hyph-utf8-dir)))
    (if (not (and luatex-bin hyph-dir))
        (p:skip "luatex or hyph-utf8 not available" (p:true t))
        (let ((langs (discover-available-hyph-utf8-langs hyph-dir)))
          (p:true (>= (length langs) 8))
          (multiple-value-bind (cases lua-script)
              (generate-hyph-utf8-cases langs hyph-dir :words-per-lang 150)
            (let* ((stdout (run-luatex-oracle-script luatex-bin lua-script))
                   (oracle-map (extract-oracle-lines stdout))
                   (mismatches '()))
              (p:is = (length cases) (hash-table-count oracle-map))
              (dolist (c cases)
                (destructuring-bind (id lang-code word-cps lhmin rhmin uchyph expected) c
                  (let ((actual (gethash id oracle-map)))
                    (unless (equal expected actual)
                      (push (list :id id :lang lang-code
                                  :word (codepoints-to-string word-cps)
                                  :lhmin lhmin :rhmin rhmin :uchyph uchyph
                                  :lisptex expected :luatex actual)
                            mismatches)))))
              (p:is equal '() (nreverse mismatches))))))))

(p:define-test agrees-with-luatex-on-generated-discretionaries
  :parent hyph-oracle
  (let ((luatex-bin (find-luatex-program)))
    (if (not luatex-bin)
        (p:skip "luatex not available" (p:true t))
        (let ((trials (let ((c:*list-size* 10))
                        (loop repeat 200
                              collect (c:generate (c:generator (exception-override-trial-ast))))))
              (lua-buf (make-string-output-stream))
              (cases '())
              (case-id 0))
          (write-lua-oracle-header lua-buf)
          (dolist (trial trials)
            (destructuring-bind (pat-batch-ast exc-asts probe-word-ast lhmin rhmin hyph-char-mode hyph-pen exc-pen)
                trial
              (let* ((table (make-language-table))
                     (lang (lang-new nil table))
                     (pre-char (ecase hyph-char-mode (0 45) (1 0) (2 #x2010)))
                     (post-char (ecase hyph-char-mode (0 0) (1 45) (2 #x00B7)))
                     (pat-str (render-pattern-batch pat-batch-ast))
                     (exc-specs '())
                     (exc-words '()))
                (configure-test-hjcodes lang)
                (setf (lang-pre-hyphen-char lang) pre-char
                      (lang-post-hyphen-char lang) post-char)
                (lang-patterns lang pat-str)
                (dolist (e-ast exc-asts)
                  (multiple-value-bind (spec word-cps clean-cps expected-breaks)
                      (decode-exception-ast e-ast pre-char post-char hyph-pen exc-pen)
                    (declare (ignore clean-cps expected-breaks))
                    (push spec exc-specs)
                    (push word-cps exc-words)))
                (let ((exc-str (format nil "~{~a~^ ~}" (nreverse exc-specs))))
                  (lang-hyphenation lang exc-str)
                  (format lua-buf "do~%  local l = lang.new()~%  local lid = lang.id(l)~%")
                  (loop for cp across *test-alphabet* do
                    (format lua-buf "  lang.sethjcode(l, ~d, ~d)~%" cp cp)
                    (let ((uc (uppercase-variant-cp cp)))
                      (unless (= uc cp)
                        (format lua-buf "  lang.sethjcode(l, ~d, ~d)~%" uc cp))))
                  (format lua-buf "  lang.sethjcode(l, 45, 45)~%")
                  (format lua-buf "  lang.prehyphenchar(l, ~d)~%" pre-char)
                  (format lua-buf "  lang.posthyphenchar(l, ~d)~%" post-char)
                  (format lua-buf "  lang.patterns(l, ustr({~{~d~^,~}}))~%"
                          (string-to-codepoints pat-str))
                  (format lua-buf "  lang.hyphenation(l, ustr({~{~d~^,~}}))~%"
                          (string-to-codepoints exc-str))
                  (multiple-value-bind (probe-cps eff first-uc)
                      (decode-word-ast probe-word-ast)
                    (declare (ignore eff first-uc))
                    (dolist (w-cps (cons probe-cps (nreverse exc-words)))
                      (let ((id (incf case-id)))
                        (multiple-value-bind (pos breaks)
                            (hyphenate-word lang w-cps
                                            :left-hyphen-min lhmin
                                            :right-hyphen-min rhmin
                                            :uc-hyph t
                                            :hyphen-penalty hyph-pen
                                            :exception-penalty exc-pen)
                          (declare (ignore pos))
                          (push (list id w-cps (serialize-expected-node-stream w-cps breaks)) cases)
                          (format lua-buf "  run_word(~d, lid, {~{~d~^,~}}, ~d, ~d, 1, ~d, ~d)~%"
                                  id w-cps lhmin rhmin hyph-pen exc-pen)))))
                  (format lua-buf "end~%")))))
          (let* ((stdout (run-luatex-oracle-script luatex-bin (get-output-stream-string lua-buf)))
                 (oracle-map (extract-oracle-lines stdout))
                 (mismatches '()))
            (p:is = (length cases) (hash-table-count oracle-map))
            (dolist (c (nreverse cases))
              (destructuring-bind (id w-cps expected) c
                (let ((actual (gethash id oracle-map)))
                  (unless (equal expected actual)
                    (push (list :id id :word w-cps :lisptex expected :luatex actual)
                          mismatches)))))
            (p:is equal '() (nreverse mismatches)))))))

(defparameter *exception-characters* "abcdéx{}-=[]2")

(defun exception-agreement (luatex-bin parts)
  (let* ((exception (format nil "a~{~a~}b" parts))
         (table (make-language-table))
         (lang (lang-new nil table))
         (script (make-string-output-stream)))
    (loop for ch across *exception-characters*
          do (lang-set-hjcode lang (char-code ch) (char-code ch)))
    (write-lua-oracle-header script)
    (format script "local l = lang.new()~%local lid = lang.id(l)~%")
    (loop for ch across *exception-characters*
          do (format script "lang.sethjcode(l, ~d, ~d)~%" (char-code ch) (char-code ch)))
    (format script "local exc = ustr({~{~d~^,~}})~%" (coerce (string-to-codepoints exception) 'list))
    (format script "lang.hyphenation(l, exc)~%")
    (format script "local clean = lang.clean(l, exc)~%")
    (format script "io.stdout:write('RES 1 ', tostring(clean), '\\n')~%")
    (format script "io.stdout:write('RES 2 ', tostring(lang.hyphenation(l)), '\\n')~%")
    (format script "if clean then local w = {} for _, c in utf8.codes(clean) do w[#w+1] = c end run_word(3, lid, w, 1, 1, 1, 50, 7) end~%")
    (let ((reference (extract-oracle-lines
                      (run-luatex-oracle-script luatex-bin (get-output-stream-string script))))
          (subject (make-hash-table)))
      (handler-bind ((hyph-error (lambda (condition)
                                   (declare (ignore condition))
                                   (invoke-restart 'skip-exception))))
        (lang-hyphenation lang exception))
      (let ((clean (handler-case (lang-clean lang exception)
                     (hyph-error () nil))))
        (setf (gethash 1 subject) (or clean "nil")
              (gethash 2 subject) (or (lang-hyphenation lang) "nil"))
        (when clean
          (let ((word (coerce (string-to-codepoints clean) 'list)))
            (setf (gethash 3 subject)
                  (serialize-expected-node-stream
                   word
                   (handler-case
                       (hyphenate-word-discretionaries
                        lang word :left-hyphen-min 1 :right-hyphen-min 1
                                  :hyphen-penalty 50 :exception-penalty 7)
                     (hyph-error () :signalled)))))))
      (loop for key from 1 to 3
            unless (equal (gethash key reference) (gethash key subject))
              collect (list exception key :lisptex (gethash key subject) :luatex (gethash key reference))))))

(p:define-test exceptions-parse-and-apply-like-luatex
  :parent hyph-oracle
  (let ((luatex-bin (find-luatex-program)))
    (if (not luatex-bin)
        (p:skip "luatex not available" (p:true t))
        (let ((c:*num-trials* 150))
          (p:is equal '()
                (loop for exception in '("x{a}{b}c}é" "x{a}x}c}é" "é{a}{b}é{a}{b}é" "x{a{}{b}cd}é"
                                         "x{a}{b}c}{d}{}c}é" "x{a}{b}c")
                      append (exception-agreement luatex-bin (list exception))))
          (p:true
           (c:check-it
            (c:generator
             (list (or "a" "b" "é" "-" "=" "{" "}" "[2]"
                       (map (lambda (pre post open replace penalty)
                              (format nil "{~{~a~}}~{~a~}}~a~{~a~}}~a" pre post open replace penalty))
                            (list (or "a" "b" "{" "-") :max-length 2)
                            (list (or "c" "d" "{" "=") :max-length 2)
                            (or "{" "")
                            (list (or "a" "c" "{" "-") :max-length 2)
                            (or "" "[2]" "[x]")))
                   :max-length 6))
            (lambda (parts)
              (let ((differences (exception-agreement luatex-bin parts)))
                (when differences
                  (format t "~&~s~%" differences))
                (not differences)))))))))

(defun serialization-agreement (luatex-bin batches)
  (let ((lang (lang-new nil (make-language-table)))
        (script (make-string-output-stream)))
    (write-lua-oracle-header script)
    (format script "local l = lang.new()~%")
    (dolist (batch batches)
      (if (eq batch :clear)
          (progn
            (lang-clear-patterns lang)
            (format script "lang.clear_patterns(l)~%"))
          (let ((text (format nil "~{~a~^ ~}" batch)))
            (lang-patterns lang text)
            (format script "lang.patterns(l, ustr({~{~d~^,~}}))~%"
                    (coerce (string-to-codepoints text) 'list)))))
    (format script "io.stdout:write('RES 1 ', tostring(lang.patterns(l)), '\\n')~%")
    (let ((reference (gethash 1 (extract-oracle-lines
                                 (run-luatex-oracle-script luatex-bin (get-output-stream-string script)))))
          (subject (string-right-trim " " (or (lang-patterns lang) "nil"))))
      (unless (equal (string-right-trim " " reference) subject)
        (list batches :lisptex subject :luatex reference)))))

(p:define-test patterns-serialize-in-luatex-order
  :parent hyph-oracle
  (let ((luatex-bin (find-luatex-program)))
    (if (not luatex-bin)
        (p:skip "luatex not available" (p:true t))
        (let ((c:*num-trials* 100))
          (p:is equal nil
                (serialization-agreement
                 luatex-bin '(("az1" "bj" "c3" "1" "2a" "é3è" ".ab3" "abjzabjzabjz" "αzαzαzαzα")
                              ("a2z" "a3b" "qq1"))))
          (p:true
           (c:check-it
            (c:generator
             (list (or (list (map (lambda (parts) (format nil "~{~a~}" parts))
                                  (list (or "a" "b" "j" "z" "é" "α" "." "1" "3")
                                        :min-length 1 :max-length 12))
                             :min-length 1 :max-length 12)
                       :clear)
                   :min-length 1 :max-length 4))
            (lambda (batches)
              (let ((difference (serialization-agreement luatex-bin batches)))
                (when difference
                  (format t "~&~s~%" difference))
                (not difference)))))))))
