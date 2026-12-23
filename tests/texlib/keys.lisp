(in-package :lisptex.texlib.tests)

(defparameter *key-libraries* '("tex" "token" "callback" "status" "texio" "lua"))

(defparameter *key-program*
  (program
   (list
    (format nil "\\directlua{local function keys(name, t) local k = {} for n in pairs(t) do k[rawlen(k) + 1] = tostring(n) end table.sort(k) for _, n in ipairs(k) do texio.write_nl('log', 'KEY '..name..'.'..n) end end ~{keys('~A', ~:*~A) ~}keys('status.list', status.list()) keys('callback.list', callback.list()) local c = token.commands() for i = 0, rawlen(c) do texio.write_nl('log', 'KEY token.commands.'..i..'.'..tostring(c[i])) end for _, name in ipairs({'attribute', 'box', 'catcode', 'count', 'delcode', 'dimen', 'glue', 'lccode', 'lists', 'mathcode', 'muglue', 'muskip', 'nest', 'sfcode', 'skip', 'toks', 'uccode'}) do local m = getmetatable(tex[name]) keys('tex.'..name..'.meta', m or {}) end keys('tex.meta', getmetatable(tex) or {}) keys('status.meta', getmetatable(status) or {})}"
            *key-libraries*))))

(defun key-lines (run)
  (let ((log (cdr (assoc "main.log" (harness:run-files run) :test #'string=))))
    (loop for line in (uiop:split-string (or log "") :separator '(#\Newline))
          when (uiop:string-prefix-p "KEY " line)
            collect (subseq line 4))))

(define-test library-keys
  (if (engines-available-p)
      (let* ((reference (key-lines (harness:run-engine (harness:reference-engine) *key-program*
                                                       :timeout 60)))
             (subject (key-lines (harness:run-engine (harness:subject-engine) *key-program*
                                                     :timeout 60)))
             (missing (set-difference reference subject :test #'string=))
             (extra (set-difference subject reference :test #'string=)))
        (format t "~&KEYS reference=~D subject=~D missing=~D extra=~D~%"
                (length reference) (length subject) (length missing) (length extra))
        (dolist (name (sort (copy-list missing) #'string<))
          (format t "~&KEYS missing ~A~%" name))
        (dolist (name (sort (copy-list extra) #'string<))
          (format t "~&KEYS extra ~A~%" name))
        (true (plusp (length reference)))
        (is equal '() missing)
        (is equal '() extra))
      (skip "luatex or build/lisptex is not available")))
