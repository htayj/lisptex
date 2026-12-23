(in-package #:lisptex.luakpse.tests)

(defun gen-language ()
  (pick "a" "b" "c"))

(defun gen-character ()
  (pick "45" "0" "97" "65" "61" "233" "913" "32" "1" "2" "31" "-1" "2.5" "3.0" "1114112"
        "4294967341" "'45'" "nil" "{}" "true"))

(defun gen-code ()
  (pick "97" "65" "98" "233" "201" "945" "913" "45" "46" "39" "0" "1" "32" "128512"))

(defparameter *letters* '("a" "b" "c" "d" "e" "A" "é" "α" "-" "1"))

(defun joined (generator &key (max 6) (separator ""))
  (generator (map (lambda (parts)
                    (format nil (concatenate 'string "~{~A~^" separator "~}") parts))
                  (list generator :min-length 1 :max-length max))))

(defun gen-pattern ()
  (generator (map (lambda (head body tail)
                    (concatenate 'string head body tail))
                  (pick "" "." "1" "2")
                  (joined (pick "a" "b" "c" "d" "é" "α" "a1" "b2" "3c" "4" "e5") :max 4)
                  (pick "" "." "1"))))

(defun gen-exception ()
  (joined (pick "a" "b" "c" "d" "é" "α" "A" "-" "=" "a" "b" "{a}{b}{c}" "{-}{}{}" "{}{}{ab}[2]"
                "{f}{}{f}[x]" "'" "{a}{b}c}" "{a}x}c}" "{a}{b}c" "{" "}")
          :max 7))

(defun gen-text (generator)
  (generator (map #'lua-literal (joined generator :max 5 :separator " "))))

(defun gen-word ()
  (generator (map #'lua-literal (joined (apply #'pick "{x}{y}{z}" "=" " " *letters*) :max 8))))

(defun gen-character-property ()
  (pick "prehyphenchar" "posthyphenchar" "preexhyphenchar" "postexhyphenchar" "hyphenationmin"))

(defun gen-lang-step ()
  (one-of
   (formatted "~A:patterns(~A)" (gen-language) (gen-text (gen-pattern)))
   (formatted "~A:patterns()" (gen-language))
   (formatted "~A:patterns(~A)" (gen-language) (pick "''" "nil" "1" "{}" "'a1b\\0c2d'"))
   (formatted "~A:clear_patterns()" (gen-language))
   (formatted "~A:hyphenation(~A)" (gen-language) (gen-text (gen-exception)))
   (formatted "sorted(~A:hyphenation())" (gen-language))
   (formatted "~A:hyphenation(~A)" (gen-language) (pick "''" "nil" "1" "'ab-c\\0d-e'"))
   (formatted "lang.clear_hyphenation(~A)" (gen-language))
   (formatted "~A:~A()" (gen-language) (gen-character-property))
   (formatted "~A:~A(~A)" (gen-language) (gen-character-property) (gen-character))
   (formatted "~A:sethjcode(~A, ~A)" (gen-language) (gen-code) (gen-code))
   (formatted "~A:sethjcode(~A)" (gen-language) (gen-code))
   (formatted "~A:sethjcode(~A, ~A)" (gen-language) (pick "97" "nil" "'a'" "2.5")
              (pick "'x'" "nil" "98" "2.5"))
   (formatted "~A:gethjcode(~A)" (gen-language) (gen-code))
   (formatted "~A:gethjcode(~A)" (gen-language) (pick "'a'" "nil" "2.5" "{}"))
   (formatted "lang.clean(~A)" (gen-word))
   (formatted "lang.clean(~A, ~A)" (gen-language) (gen-word))
   (formatted "~A:id(), tostring(~A):match('^[%a.]+:')" (gen-language) (gen-language))
   (formatted "(function() ~A = lang.new(~A) return ~A:id() end)()"
              (gen-language)
              (pick "" "0" "1" "2" "7" "'3'" "'x'" "nil" "2.5" "-1" "16383" "16384" "4294967297")
              (gen-language))
   (formatted "lang.~A(~A)"
              (pick "id" "patterns" "clear_patterns" "hyphenation" "clear_hyphenation"
                    "prehyphenchar" "hyphenationmin" "sethjcode" "gethjcode" "clean")
              (pick "" "1" "nil" "{}" "io.stdout" "nil, 'a'"))
   (formatted "~A:clean(~A)" (gen-language) (pick "1" "nil" "{}"))))

(defparameter *lang-setup*
  "local a, b, c = lang.new(), lang.new(), lang.new(5)
local function sorted(s)
  if not s then
    return s
  end
  local words = {}
  for word in s:gmatch('%S+') do
    words[#words + 1] = word
  end
  table.sort(words)
  return table.concat(words, ' ')
end")

(define-test prop-lang
  :parent lisptex-luakpse-suite
  (with-scratch
    (true (check-cases :luatex (generator (list (gen-lang-step)))
                       (lambda (calls) (steps calls :setup *lang-setup*))
                       :steps 24))))

(define-test lang-key-sets
  :parent lisptex-luakpse-suite
  (with-scratch
    (let ((source (steps (list "keys(lang)"
                               "(keys(debug.getmetatable(lang.new())):gsub('__gc:function ', ''))"
                               "package.loaded.lang == lang")
                         :setup *key-listing*)))
      (multiple-value-bind (same reference subject) (agree :luatex source)
        (declare (ignore same))
        (is string= reference subject)))))

(define-test lang-hyphenate-is-installed
  :parent lisptex-luakpse-suite
  (let ((state (make-lua-state)))
    (unwind-protect
         (progn
           (open-libraries state)
           (let ((top (lua-get-top state)))
             (install-lang-library state :hyphenate (lambda (state)
                                                      (lua-push-integer state 42)
                                                      1))
             (is = top (lua-get-top state)))
           (lua-load-string state "return lang.hyphenate()")
           (lua-pcall state 0 1)
           (is eql 42 (lua-to-integer state -1)))
      (close-lua-state state))))

(define-test lang-over-long-exception
  :parent lisptex-luakpse-suite
  (with-scratch
    (let ((source (steps (list "a:hyphenation(string.rep('a', 65537) .. 'x-y z-w')"
                               "sorted(a:hyphenation())")
                         :setup *lang-setup*)))
      (multiple-value-bind (same reference subject) (agree :luatex source)
        (declare (ignore same))
        (is string= reference subject)))))
