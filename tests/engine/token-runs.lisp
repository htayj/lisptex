(in-package :lisptex.engine.tests)

;;; The scanners take whole runs of ordinary tokens out of a token list, and have to stop at every
;;; token that means something to them. A program is a list of atoms (i a b): i picks a context out
;;; of token-run-fragments.txt, a and b the pieces at @p and @q. Lua turns the words of the filled
;;; context into one token list and puts it in front of the input:
;;;   !name      a control sequence         [ ] * & _ ^   { } # & space and the active ~
;;;   <n.name>   token.new(n, name)         anything else, its characters

(defparameter *token-run-fragments*
  (read-fragments "tests/engine/token-run-fragments.txt"))

(defparameter *token-run-setup*
  '("\\catcode`\\&=4 \\catcode`\\~=13 "
    "\\def\\delim#1;{(#1)}\\def\\und#1{(#1)}\\def\\two#1;#2{(#1,#2)}\\def\\csend#1\\stop{(#1)}"
    "\\let\\hash=# \\let\\open={ \\let\\close=} \\let\\myamp=& \\let\\mycr=\\cr \\let\\mypar=\\par "
    "\\let\\x=\\relax \\let\\y=\\relax "
    "\\let\\myfi=\\fi \\let\\myelse=\\else \\let\\myor=\\or \\let\\mycase=\\ifcase "
    "\\let\\myif=\\iftrue \\let\\myiff=\\iffalse \\def\\:{\\let\\sp= }\\: "
    "\\protected\\def\\prot{P}\\outer\\def\\out{O}"
    "\\directlua{"
    "local special = {['['] = {123, 1}, [']'] = {125, 2}, ['*'] = {35, 6}, ['&'] = {38, 4},"
    "  ['_'] = {32, 10}, ['^'] = {126, 13}}"
    "function run(text)"
    "  local list = {}"
    "  local function add(t) list[\\string#list + 1] = t end"
    "  for word in text:gmatch('[^ ]+') do"
    "    local code, command = word:match('^<(.-)[.](.-)>$')"
    "    if code then add(token.new(tonumber(code), token.command_id(command)))"
    "    elseif special[word] then add(token.create(table.unpack(special[word])))"
    "    elseif word:sub(1, 1) == '!' and word:len() > 1 then add(token.create(word:sub(2)))"
    "    else for c in word:gmatch('.') do add(token.create(c:byte())) end end"
    "  end"
    "  token.put_next(table.unpack(list))"
    "end}"))

(defun replace-each (text old new)
  (with-output-to-string (out)
    (loop with start = 0
          for found = (search old text :start2 start)
          do (write-string text out :start start :end found)
          while found
          do (write-string new out)
             (setf start (+ found (length old))))))

(defun token-run-piece (sections n)
  "The piece N of SECTIONS, with a plain or a named piece inside it."
  (let ((names (gethash "run-names" *token-run-fragments*))
        (pieces (gethash (pick sections n) *token-run-fragments*)))
    (replace-each (pick pieces (floor n (length sections))) "@i"
                  (if (evenp (floor n 7))
                      "u v"
                      (replace-each (pick names (floor n 11)) "@i" "w")))))

(defun render-token-runs (sections atoms)
  (program
   (append *token-run-setup*
           (list (pick (gethash "run-active" *token-run-fragments*) (second (first atoms))))
           (loop for (i a b) in atoms
                 for context = (pick (gethash "run-contexts" *token-run-fragments*) i)
                 for filled = (replace-each
                               (replace-each context "@p" (token-run-piece sections a))
                               "@q" (token-run-piece sections b))
                 collect (format nil "\\directlua{run[=[~A]=]}\\relax" (string-trim " " filled))))))

(define-family-test token-runs-names (generator (builder-atoms))
  (lambda (atoms) (render-token-runs #("run-names") atoms)))

(define-family-test token-runs-raw (generator (builder-atoms))
  (lambda (atoms) (render-token-runs #("run-raw" "run-names" "run-raw") atoms)))
