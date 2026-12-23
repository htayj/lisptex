(in-package :lisptex.fonts.tests)

(defun program-path (name)
  (loop for directory in (uiop:getenv-pathnames "PATH" :ensure-directory t)
        for path = (probe-file (merge-pathnames name directory))
        when path return path))

(defmacro with-scratch ((directory) &body body)
  `(let ((,directory (uiop:ensure-directory-pathname
                      (format nil "~alisptex-fonts-~36r/"
                              (namestring (uiop:temporary-directory))
                              (random (ash 1 62) (make-random-state t))))))
     (ensure-directories-exist ,directory)
     (unwind-protect (progn ,@body)
       (unless (uiop:getenvp "LISPTEX_KEEP_SCRATCH")
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)))))

(defun write-octets (octets path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :supersede)
    (write-sequence octets s)))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun write-text (string path)
  (with-open-file (s path :direction :output :if-exists :supersede)
    (write-string string s)))

(defun run-luatex (directory script &optional (body ""))
  (write-text script (merge-pathnames "oracle.lua" directory))
  (write-text (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6 ~
                           \\directlua{dofile(\"oracle.lua\")}~%~a~%\\end~%" body)
              (merge-pathnames "oracle.tex" directory))
  (uiop:run-program (list (namestring (program-path "luatex"))
                          "--ini" "--interaction=batchmode" "oracle.tex")
                    :directory directory :output nil :ignore-error-status t))

(defun read-lines (path)
  (with-open-file (s path)
    (loop for line = (read-line s nil) while line collect line)))

(defun generate-specs (generator count)
  (let ((c:*size* (ash 1 30))
        (c:*list-size* 24))
    (loop repeat count
          collect (progn (c:generate generator) (c:cached-value generator)))))

(defparameter *tfm-dump-lua* "
local out = io.open('out.txt', 'w')
local function key(k)
  if k == 'left_boundary' then return -1 elseif k == 'right_boundary' then return -2 end
  return k
end
local function sorted(t)
  local ks = {}
  for k in pairs(t) do ks[#ks+1] = k end
  table.sort(ks, function(a, b) return key(a) < key(b) end)
  return ks
end
for line in io.lines('cases') do
  local name, size = line:match('(%S+) (%S+)')
  local ok, t = pcall(font.read_tfm, name, tonumber(size))
  if not ok or not t then
    out:write(name, ' fail\\n')
  else
    out:write(name, ' ', t.size, ' ', t.designsize, ' ', t.checksum % 4294967296, '\\n')
    local p = t.parameters
    local names = {'slant','space','space_stretch','space_shrink','x_height','quad','extra_space'}
    local n = 0
    for i, s in ipairs(names) do if p[s] then out:write('p ', i, ' ', p[s], '\\n') end end
    for i = 8, 64 do if p[i] then out:write('p ', i, ' ', p[i], '\\n') end end
    for _, code in ipairs(sorted(t.characters)) do
      local ch = t.characters[code]
      out:write('c ', key(code), ' ', ch.width or 0, ' ', ch.height or 0, ' ', ch.depth or 0, ' ', ch.italic or 0)
      if key(code) ~= -2 then
        if ch.next then out:write(' n ', ch.next) end
        if ch.vert_variants then
          out:write(' v')
          for _, v in ipairs(ch.vert_variants) do out:write(' ', v.glyph, ':', v.extender) end
        end
        if ch.kerns and next(ch.kerns) then
          out:write(' k')
          for _, k in ipairs(sorted(ch.kerns)) do out:write(' ', key(k), ':', ch.kerns[k]) end
        end
        if ch.ligatures and next(ch.ligatures) then
          out:write(' l')
          for _, k in ipairs(sorted(ch.ligatures)) do
            out:write(' ', key(k), ':', ch.ligatures[k].type, ':', ch.ligatures[k].char)
          end
        end
      end
      out:write('\\n')
    end
  end
end
out:close()
")

(defun table-view (entries next-of value-of &key last)
  "The entries as a Lua table holds them: one per key, the first or the LAST one winning."
  (let ((table (make-hash-table)))
    (dolist (entry entries)
      (when (or last (not (gethash (funcall next-of entry) table)))
        (setf (gethash (funcall next-of entry) table) (funcall value-of entry))))
    (sort (loop for k being the hash-keys of table using (hash-value v)
                collect (cons k v))
          #'< :key #'car)))

(defun kern-view (kerns)
  "font_to_lua keeps the first kern per character but, because it looks the boundary up
under the wrong key, the last one for the right boundary."
  (flet ((boundary-p (k) (= (kern-pair-next k) +right-boundary+)))
    (sort (append (table-view (remove-if #'boundary-p kerns) #'kern-pair-next #'kern-pair-amount)
                  (table-view (remove-if-not #'boundary-p kerns)
                              #'kern-pair-next #'kern-pair-amount :last t))
          #'< :key #'car)))

(defun dump-metric (code m)
  (with-output-to-string (s)
    (format s "c ~d ~d ~d ~d ~d" code (metric-width m) (metric-height m)
            (metric-depth m) (metric-italic m))
    (unless (= code +right-boundary+)
      (when (= (metric-tag m) +list-tag+)
        (format s " n ~d" (metric-remainder m)))
      (let ((variants (and (metric-extensible m) (recipe-variants (metric-extensible m)))))
        (when variants
          (format s " v~:{ ~d:~d~}"
                  (mapcar (lambda (v) (list (car v) (if (cdr v) 1 0))) variants))))
      (when (metric-kerns m)
        (format s " k~:{ ~d:~d~}"
                (mapcar (lambda (e) (list (car e) (cdr e)))
                        (kern-view (metric-kerns m)))))
      (when (metric-ligatures m)
        (format s " l~:{ ~d:~d:~d~}"
                (mapcar (lambda (e) (list (car e) (lig-op (cdr e)) (lig-replacement (cdr e))))
                        (table-view (metric-ligatures m) #'lig-next #'identity :last t)))))))

(defun dump-font (name font)
  (if (null font)
      (list (format nil "~a fail" name))
      (append
       (list (format nil "~a ~d ~d ~d" name (font-size font) (font-design-size font)
                     (font-checksum font)))
       (loop for i from 1 below (length (font-params font))
             when (<= i 64) collect (format nil "p ~d ~d" i (font-param font i)))
       (when (font-left-boundary font)
         (list (dump-metric +left-boundary+ (font-left-boundary font))))
       (when (font-right-boundary font)
         (list (dump-metric +right-boundary+ (font-right-boundary font))))
       (mapcar (lambda (code) (dump-metric code (find-char font code)))
               (sort (loop for code being the hash-keys of (font-chars font) collect code) #'<))
       )))

(defun try-load (octets size)
  (handler-case (handler-bind ((font-size-too-large #'muffle-warning))
                  (load-tfm octets :size size))
    (tfm-error () nil)))

(defun canonical (lines)
  "Order the boundary lines ahead of the characters, keeping each font's block together."
  (let ((blocks '()))
    (dolist (line lines)
      (if (or (uiop:string-prefix-p "c " line) (uiop:string-prefix-p "p " line))
          (push line (first blocks))
          (push (list line) blocks)))
    (loop for block in (reverse blocks)
          append (let ((lines (reverse block)))
                   (cons (first lines) (sort (rest lines) #'string<))))))

(defun compare-with-luatex (cases)
  "CASES are (name octets size extension); returns the names whose dumps differ."
  (with-scratch (directory)
    (loop for (name octets nil extension) in cases
          do (write-octets octets (merge-pathnames (format nil "~a.~a" name extension) directory)))
    (write-text (format nil "~:{~a ~d~%~}" (mapcar (lambda (c) (list (first c) (third c))) cases))
                (merge-pathnames "cases" directory))
    (run-luatex directory *tfm-dump-lua*)
    (let ((theirs (canonical (read-lines (merge-pathnames "out.txt" directory))))
          (ours (canonical (loop for (name octets size) in cases
                                 append (dump-font name (try-load octets size))))))
      (if (equal theirs ours)
          '()
          (let ((at (or (mismatch theirs ours :test #'equal) 0)))
            (list :line at
                  :luatex (subseq theirs (min at (length theirs)) (min (+ at 3) (length theirs)))
                  :lisptex (subseq ours (min at (length ours)) (min (+ at 3) (length ours)))
                  :reason (loop for (name octets size) in cases
                                when (member (format nil "~a fail" name) (subseq ours at (min (1+ at) (length ours)))
                                             :test #'equal)
                                  return (handler-case (progn (load-tfm octets :size size) nil)
                                           (tfm-error (e) (list name (font-error-reason e)))))
                  :font (find-if (lambda (line) (char= (char line 0) #\g))
                                 (reverse (subseq ours 0 (min (1+ at) (length ours)))))))))))

(defun size-choice (i)
  (case (mod i 4)
    (0 -1000)
    (1 (- -100 (* 37 (mod i 200))))
    (2 (+ 1 (* 7919 i)))
    (t (+ 8388000 (* 104729 (mod i 1000))))))

(p:define-test luatex-reads-generated-fonts-identically
  (p:is equal '()
        (compare-with-luatex
         (loop for spec in (generate-specs (spec-generator) 600)
               for i from 0
               for file = (build-tfm spec)
               collect (list (format nil "g~d" i) (write-tfm file) (size-choice i)
                             (if (tfm-file-ofm-p file) "ofm" "tfm"))))))

(p:define-test luatex-rejects-the-same-mutated-fonts
  (p:is equal '()
        (compare-with-luatex
         (loop for spec in (generate-specs (spec-generator) 1500)
               for edits in (generate-specs (edits-generator) 1500)
               for i from 0
               for file = (build-tfm spec)
               collect (list (format nil "g~d" i)
                             (mutate (write-tfm file) edits (if (zerop (mod i 5)) i 0))
                             -1000
                             (if (tfm-file-ofm-p file) "ofm" "tfm"))))))

(defparameter *box-dump-lua* "
out = io.open('out.txt', 'w')
function dump(name)
  out:write(name)
  for n in node.traverse(tex.box[0].head) do
    if n.id == node.id('glyph') then out:write(' ', n.char)
    elseif n.id == node.id('kern') then out:write(' k', n.kern) end
  end
  out:write('\\n')
end
")

(defun box-line (name font codes left right)
  (format nil "~a~{ ~a~}" name
          (mapcar (lambda (item)
                    (etypecase item
                      (glyph (glyph-code item))
                      (kern (format nil "k~d" (kern-amount item)))))
                  (apply-lig-kern font codes :left-boundary left :right-boundary right))))

(p:define-test luatex-builds-the-same-ligatures-and-kerns
  (with-scratch (directory)
    (let ((expected '())
          (body (make-string-output-stream)))
      (loop for spec in (generate-specs (spec-generator) 250)
            for i from 0
            for file = (build-tfm spec)
            for font = (load-tfm (write-tfm file))
            for name = (format nil "g~d" i)
            do (write-octets (write-tfm file)
                             (merge-pathnames
                              (format nil "~a.~a" name (if (tfm-file-ofm-p file) "ofm" "tfm"))
                              directory))
               (format body "\\font\\f=~a \\hyphenchar\\f=-1~%" name)
               (loop for choices in (generate-specs (word-generator) 12)
                     for j from 0
                     for codes = (word-codes font choices)
                     for left = (not (logbitp 0 j))
                     for right = (not (logbitp 1 j))
                     for line = (and codes
                                     (handler-case
                                         (box-line (format nil "~a.~d" name j) font codes left right)
                                       (ligature-loop () nil)))
                     when line
                       do (push line expected)
                          (format body "\\setbox0\\hbox{\\f ~:[\\noboundary ~;~]~
                                        ~{\\char~d\\relax ~}~:[\\noboundary ~;~]}~
                                        \\directlua{dump(\"~a.~d\")}~%"
                                  left codes right name j)))
      (run-luatex directory *box-dump-lua* (get-output-stream-string body))
      (let* ((theirs (read-lines (merge-pathnames "out.txt" directory)))
             (ours (reverse expected))
             (at (mismatch theirs ours :test #'equal)))
        (p:true (> (length ours) 1000))
        (p:is equal '()
              (when at
                (list :luatex (nth at theirs) :lisptex (nth at ours))))))))
