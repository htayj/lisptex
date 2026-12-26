(in-package #:lisptex.tokens.tests)

(defparameter *oracle-trials*
  (let ((value (uiop:getenv "LISPTEX_ORACLE_TRIALS")))
    (if value (parse-integer value) 0)))

(defparameter *oracle-driver*
  (format nil "~{~A~%~}"
          '("\\catcode`\\{=1 \\catcode`\\}=2"
            "\\directlua{tex.enableprimitives(\"\", tex.extraprimitives()) dofile(\"setup.lua\")}"
            "\\def\\ENDMARK{}\\everyeof{\\ENDMARK}"
            "\\def\\go{\\directlua{dump()}}"
            "\\endlinechar=\\directlua{tex.sprint(EOL)} \\expandafter\\go\\input case.tex ")))

(defparameter *oracle-dump*
  "function dump()
  local out = io.open(\"tokens.out\", \"wb\")
  for _, p in ipairs(CATS) do tex.setcatcode(p[1], p[2]) end
  for _, n in ipairs(NAMES) do token.set_macro(n, \"\") end
  while true do
    local t = token.get_next()
    local n = t.csname
    if n == \"ENDMARK\" then break end
    if n then
      out:write(\"cs\")
      for i = 1, #n do out:write(\" \", n:byte(i)) end
      out:write(t.active and \" A\" or \"\", \"\\n\")
    else
      out:write(\"tok \", t.tok, \"\\n\")
    end
  end
  out:close()
  os.exit(0)
end
")

(defvar *oracle-directory* nil)

(defun oracle-directory ()
  (or *oracle-directory*
      (setf *oracle-directory*
            (ensure-directories-exist
             (uiop:subpathname (uiop:temporary-directory)
                               (format nil "lisptex-tokens-oracle-~D/" (random 1000000000)))))))

(defun write-octets (path octets)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(defun lua-string (octets)
  (format nil "\"~{\\~3,'0D~}\"" (coerce octets 'list)))

(defun own-cs-names (env tokens)
  (remove-duplicates
   (loop for token in tokens
         for name = (and (cs-token-p token) (cs-name env (token-cs token)))
         when (plusp (length name)) collect name)
   :test #'equalp))

(defun describe-own-token (env token)
  (if (cs-token-p token)
      (let ((name (cs-name env (token-cs token))))
        (cond ((null name) (list :null-cs))
              ((active-cs-name-char name) (cons :active (coerce (subseq name 3) 'list)))
              (t (cons :cs (coerce name 'list)))))
      (list :tok token)))

(defun describe-oracle-line (line)
  (let* ((fields (uiop:split-string line :separator " "))
         (active (equal "A" (car (last fields))))
         (numbers (mapcar #'parse-integer (if active (butlast (rest fields)) (rest fields)))))
    (cond ((equal (first fields) "tok") (list :tok (first numbers)))
          (active (cons :active numbers))
          ((null numbers) (list :undefined))
          ((equal numbers (map 'list #'char-code "\\csname\\endcsname")) (list :null-cs))
          (t (cons :cs numbers)))))

(defun oracle-tokens (overrides end-line-char octets names)
  "Token stream LuaTeX reads from OCTETS under the initex table plus OVERRIDES."
  (let ((directory (oracle-directory)))
    (flet ((path (name) (uiop:subpathname directory name)))
      (uiop:delete-file-if-exists (path "tokens.out"))
      (write-octets (path "case.tex") octets)
      (write-octets (path "driver.tex") (string-to-octets *oracle-driver*))
      (write-octets (path "setup.lua")
                    (string-to-octets
                     (format nil "EOL = ~D~%CATS = {~{{~D,~D}~^,~}}~%NAMES = {~{~A~^,~}}~%~A"
                             end-line-char
                             (loop for (code cat) in (append '((123 12) (125 12)) overrides)
                                   collect code collect cat)
                             (mapcar #'lua-string names)
                             *oracle-dump*)))
      (uiop:run-program (list "luatex" "--ini" "--interaction=batchmode" "driver.tex")
                        :directory directory :ignore-error-status t
                        :output nil :error-output nil)
      (mapcar #'describe-oracle-line (uiop:read-file-lines (path "tokens.out"))))))

;; Names holding a NUL byte cannot be predefined through the Lua token library,
;; so the oracle would report them as undefined; such cases are passed over.
;;
;; LuaTeX keeps every file's lines in one buffer that is never cleared, and
;; its lookahead after ^^ can read past the end of a line. The case file is
;; therefore read in the same surroundings as in the oracle run: after the
;; driver's five lines and the Lua-printed \\endlinechar value.
(defun own-tokens-in-driver-context (overrides end-line-char octets)
  (let* ((in (make-input (make-env '())))
         (env (make-env overrides :end-line-char end-line-char))
         (mark (cs-token (cs-intern env (string-to-octets "ENDMARK") 0 7 t))))
    (push-file in (make-string-source *oracle-driver*))
    (loop until (= 5 (lisptex.tokens::level-line (lisptex.tokens::current-level in)))
          do (get-token in))
    (push-file in (make-pseudo-file (list (string-to-octets (format nil "~D" end-line-char))))
               :kind :lua)
    (loop until (= 1 (input-depth in))
          do (get-token in))
    (setf (lisptex.tokens::input-env in) env
          (every-eof env) (make-token-list (list mark)))
    (push-file in (make-octets-source octets))
    (values (loop for token = (get-token in)
                  until (eql token mark)
                  collect token)
            env)))

(defun agrees-with-oracle (overrides end-line-char octets)
  (multiple-value-bind (tokens env)
      (own-tokens-in-driver-context overrides end-line-char octets)
    (let ((names (own-cs-names env tokens)))
      (or (some (lambda (name) (find 0 name)) names)
          (equal (mapcar (lambda (token) (describe-own-token env token)) tokens)
                 (oracle-tokens overrides end-line-char octets names))))))

(defun oracle-holds (generator test)
  (holds generator test *oracle-trials*))

(define-test oracle
  :parent tokens)

(define-test oracle-pinned-quirks
  :parent oracle
  (if (zerop *oracle-trials*)
      (parachute:skip "set LISPTEX_ORACLE_TRIALS to compare against luatex"
        (true nil))
      (loop for (string eol) in '(("x^^" -1) ("^^^^zz" -1) ("^^5e^é" 13) ("^^5e^^5e" 13)
                                  ("a^^MA" 13) ("\\a^^^^03bbb" 13) ("\\^^41b1" 13)
                                  ("^^^^^^01f600" 13) ("^^^^^^ffffff" 13) ("\\^^é" 13)
                                  ("\\" -1) ("\\" 13) ("x^^" 13) ("x^^" 94) ("\\foo^^" -1)
                                  ("\\^^^^^^10ffffa ^^^^d800" 13))
            do (true (agrees-with-oracle *plain-overrides* eol (string-to-octets string))
                     "~S with endlinechar ~D" string eol))))

(define-test oracle-invalid-utf8
  :parent oracle
  (if (zerop *oracle-trials*)
      (parachute:skip "set LISPTEX_ORACLE_TRIALS to compare against luatex"
        (true nil))
      (loop for bytes in '((#xFF 97 98 99) (#xC0 #x80 97) (#xC3 97 98 99) (#xE2 #x82 97 98 99)
                           (#xF0 #x9F 97 98 99 100) (#xF7 #xBF #xBF #xBF 97) (92 #xFF 97 98 99)
                           (92 97 #xFF 97 98 99) (#xF0 #x80 #x80 #xC1 97) (97 #xFF) (97 #xE2))
            do (true (agrees-with-oracle *plain-overrides* 13 (to-octets bytes))
                     "~S" bytes))))

(define-test oracle-agrees-on-pool-lines
  :parent oracle
  (if (zerop *oracle-trials*)
      (parachute:skip "set LISPTEX_ORACLE_TRIALS to compare against luatex"
        (true nil))
      (true (oracle-holds
             (generator (tuple (table-generator)
                               (list (list (tuple (integer 0 (1- *pool-size*)) (integer 0 4))
                                           :max-length 12)
                                     :max-length 5)
                               (tuple (integer 0 2) (integer 0 (1- *pool-size*)))))
             (lambda (x)
               (destructuring-bind (table-spec line-spec eol-spec) x
                 (agrees-with-oracle
                  (pool-overrides table-spec)
                  (end-line-spec eol-spec)
                  (lines-to-octets
                   (mapcar (lambda (line)
                             (loop for (index form) in line
                                   append (hat-form (pool index) form)))
                           line-spec)))))))))

(define-test oracle-agrees-on-arbitrary-bytes
  :parent oracle
  (if (zerop *oracle-trials*)
      (parachute:skip "set LISPTEX_ORACLE_TRIALS to compare against luatex"
        (true nil))
      (true (oracle-holds
             (generator (tuple (list (tuple (integer 0 (1- (length *byte-pool*))) (integer 0 15))
                                     :max-length 12)
                               (bytes-generator)
                               (integer 0 2)))
             (lambda (x)
               (destructuring-bind (table-spec indices eol-choice) x
                 (agrees-with-oracle
                  (loop for (index cat) in table-spec
                        collect (list (aref *byte-pool* index) cat))
                  (aref #(13 -1 94) eol-choice)
                  (pool-bytes indices))))))))
