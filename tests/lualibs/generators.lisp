(in-package #:lisptex.lualibs.tests)

;;; check-it clips every integer range to *SIZE*, so CHECK-CALLS binds that to 1000 and wider
;;; numbers are built from parts.

(defun pick (&rest choices)
  "One of CHOICES, shrinking towards the first."
  (generator (map (lambda (i) (nth i choices)) (integer 0 (1- (length choices))))))

(defun gen-integer (low high)
  (generator (map (lambda (n) (+ low n)) (integer 0 (- high low)))))

(defun gen-small ()
  (generator (integer -4 12)))

(defun gen-wide-integer ()
  (generator (or (integer -300 300)
                 (map (lambda (e d) (+ (ash 1 e) d)) (integer 0 62) (integer -2 2))
                 (map (lambda (e d) (- d (ash 1 e))) (integer 0 62) (integer -2 2)))))

(defun gen-float ()
  (generator (map (lambda (n e) (* (coerce n 'double-float) (expt 2d0 e)))
                  (integer -1000 1000) (integer -30 30))))

(defun gen-number ()
  (generator (or (gen-wide-integer) (gen-float) (pick 0.0d0 -0.0d0 :infinity :nan))))

(defun code-string (&rest codes)
  (map 'string #'code-char codes))

(defun utf8-string (code)
  (octet-string (sb-ext:string-to-octets (string (code-char code)) :external-format :utf-8)))

(defun gen-chunk ()
  (generator
   (or (map (lambda (c) (code-string (+ 32 c))) (integer 0 94))
       (map #'code-string (integer 0 255))
       (map #'code-string (integer 128 255))
       (map #'utf8-string (or (integer 128 1000)
                              (map (lambda (n) (+ #x800 (* n 40))) (integer 0 1000))
                              (map (lambda (n) (+ #x10000 (* n 1000))) (integer 0 1000))))
       (pick " " "  " "," "a" "b" "aa" "abc" "+" "%" "." "
" "0" "12"))))

(defun concatenated (parts)
  (apply #'concatenate 'string parts))

(defun gen-bytes (&optional (max 12))
  (generator (map #'concatenated (list (gen-chunk) :max-length max))))

(defun gen-raw (&optional (max 24))
  (generator (map (lambda (codes) (apply #'code-string codes))
                  (list (integer 0 255) :max-length max))))

(defun without-nul (string)
  (remove (code-char 0) string))

(defun gen-c-bytes (&optional (max 12))
  (generator (map #'without-nul (gen-bytes max))))

(defun gen-word ()
  (generator (map #'concatenated (list (pick "a" "b" "c" "x1" "Z" "é") :min-length 1 :max-length 4))))

(defun gen-junk ()
  "A value of the wrong type for most parameters."
  (pick :nil :none :true :false '(:table) '(:lua "print") 3 2.5d0 "x" "7" "0x10" "1e2" " 5 "
        '(:lua "lpeg.P(1)") '(:lua "coroutine.create(print)")))

(defun mostly (gen)
  (generator (or gen gen gen gen gen gen (gen-junk))))

(defun gen-one-of (&rest generators)
  (make-instance 'check-it:or-generator :sub-generators generators))

(defun gen-call (name &rest arguments)
  ;; check-it shrinks constant lists destructively, so they are hidden inside PICK.
  (make-instance 'check-it:tuple-generator
                 :sub-generators (cons name (mapcar (lambda (argument)
                                                      (if (consp argument) (pick argument) argument))
                                                    arguments))))

(defun gen-steps (&rest calls)
  (generator (list (apply #'gen-one-of calls) :min-length 1)))

(defun gen-class ()
  (pick "%a" "%d" "%s" "%w" "%p" "%l" "%u" "%c" "%x" "%A" "%S" "%W" "." "a" "b" "%." "%%" "[a-c]"
        "[^%s]" "[%w_]" "[é]" " " "," (code-string #xC3) (code-string #xA9)))

(defun gen-pattern ()
  "Lua patterns built from items, so that nearly all of them are well formed."
  (generator
   (map (lambda (anchor items end)
          (concatenate 'string anchor (concatenated items) end))
        (pick "" "^")
        (list (or (map (lambda (class suffix) (concatenate 'string class suffix))
                       (gen-class) (pick "" "*" "+" "-" "?"))
                  (map (lambda (class suffix) (concatenate 'string "(" class suffix ")"))
                       (gen-class) (pick "" "*" "+" "-" "?"))
                  (pick "()" "%b()" "%f[%w]" "%1" "(" "[" "%"))
              :min-length 1 :max-length 4)
        (pick "" "$"))))

(defun gen-text ()
  (generator (map #'concatenated
                  (list (or (pick "a" "b" "abc" " " "," "(" ")" "é" "1" "_" "A" ".")
                            (gen-chunk))
                        :max-length 14))))

(defun gen-format ()
  (generator
   (map (lambda (flags width precision conversion)
          (concatenate 'string "<%" flags width precision conversion ">"))
        (pick "" "-" "+" " " "#" "0" "-0" "+#")
        (pick "" "1" "5" "12" "100")
        (pick "" ".0" ".3" ".12" "." ".100")
        (pick "d" "i" "u" "c" "x" "X" "o" "e" "E" "f" "g" "G" "a" "A" "s" "q" "p" "%" "z"))))

(defun gen-valid-text ()
  ;; On malformed UTF-8, slnunicode's utf8 and grapheme matchers can loop forever.
  (generator (map #'concatenated
                  (list (or (pick "a" "b" "abc" " " "," "(" ")" "é" "1" "_" "A" ".")
                            (map #'utf8-string (or (integer 128 1000) (gen-integer 7680 8190))))
                        :max-length 14))))

;;; string and utf8

(defun gen-string-extension-steps ()
  (flet ((iterator (name)
           (gen-call "drain" (gen-call name (mostly (gen-bytes))))))
    (gen-steps
     (iterator "string.utfvalues") (iterator "string.utfcharacters")
     (iterator "string.characters") (iterator "string.characterpairs")
     (iterator "string.bytes") (iterator "string.bytepairs")
     (gen-call "string.bytetable" (mostly (gen-bytes)))
     (gen-call "string.utfvalue" (mostly (gen-bytes)))
     (gen-call "string.utflength" (mostly (gen-bytes)))
     (gen-call "string.utfcharacter" (gen-code) (gen-code) (mostly (gen-code)))
     (gen-call "('a b'):explode" (gen-junk))
     (gen-explode) (gen-explode) (gen-explode))))

(defun gen-code ()
  (generator (or (gen-wide-integer) (integer 0 1000)
                 (map (lambda (n) (* n 1200)) (integer 0 1000)))))

(defun gen-explode ()
  ;; A NUL in the subject makes LuaTeX read uninitialized memory (strcpy into a malloc'ed block).
  (gen-call "string.explode"
            (mostly (generator (map (lambda (parts) (without-nul (concatenated parts)))
                                    (list (or (pick " " "  " "," "+" "a" "bc") (gen-chunk))))))
            (generator (or :none (pick " " " +" "," ",+" "" "+" "++" "a" "ab" ",," (code-string 0)
                                       (code-string 0 43))
                           (mostly (gen-bytes 2))))))

(defun gen-string-steps ()
  (gen-steps
   (gen-call "string.byte" (mostly (gen-bytes)) (mostly (gen-small)) (mostly (gen-small)))
   (gen-call "string.char" (mostly (generator (integer 0 260))) (mostly (generator (integer 0 255))))
   (gen-call "string.sub" (mostly (gen-bytes)) (mostly (gen-small)) (mostly (gen-small)))
   (gen-call "string.rep" (mostly (gen-bytes 4)) (mostly (gen-small)) (mostly (gen-bytes 2)))
   (gen-call "string.reverse" (mostly (gen-bytes)))
   (gen-call "string.lower" (mostly (gen-bytes)))
   (gen-call "string.upper" (mostly (gen-bytes)))
   (gen-call "string.len" (mostly (gen-bytes)))
   (gen-call "string.find" (gen-text) (gen-pattern) (mostly (gen-small)) (pick :none :true))
   (gen-call "string.match" (gen-text) (gen-pattern) (mostly (gen-small)))
   (gen-call "drain" (gen-call "string.gmatch" (gen-text) (gen-pattern)))
   (gen-call "string.gsub" (gen-text) (gen-pattern)
             (pick "" "<%0>" "%1" "%%" "%2" '(:lua "string.upper") '(:table "x") 5 :nil)
             (mostly (gen-small)))
   (gen-call "string.format" (gen-format) (mostly (gen-number)))
   (gen-call "string.format" (gen-format) (mostly (gen-bytes)))
   (gen-call "string.pack" (pick "i1" ">i4" "<I3" "s1" "z" "d" "j" "!8 b i8" "s" "x" "i17")
             (mostly (generator (or (gen-wide-integer) (gen-bytes)))))
   (gen-call "string.unpack" (pick "i1" ">i4" "<I3" "s1" "z" "d" "j" "B B" "f" "i16")
             (mostly (gen-raw)) (mostly (gen-small)))
   (gen-call "string.packsize" (pick "i1" "!8 b i8" "s" "z" "i4 d" "j"))))

(defun gen-utf8-steps ()
  (gen-steps
   (gen-call "utf8.char" (gen-code) (mostly (gen-code)))
   (gen-call "utf8.codepoint" (mostly (gen-bytes)) (mostly (gen-small)) (mostly (gen-small)))
   (gen-call "utf8.len" (mostly (gen-bytes)) (mostly (gen-small)) (mostly (gen-small)))
   (gen-call "utf8.offset" (mostly (gen-bytes)) (mostly (gen-small)) (mostly (gen-small)))
   (gen-call "drain" (gen-call "utf8.codes" (mostly (gen-bytes))))))

(defun gen-unicode-steps ()
  (flet ((in (mode name) (format nil "unicode.~A.~A" mode name)))
    (apply #'gen-steps
           (loop for mode in '("ascii" "latin1" "utf8" "grapheme")
                 append
                 (list
                  (gen-call (in mode "byte") (gen-bytes) (gen-small) (gen-small))
                  (gen-call (in mode "char") (generator (integer 0 1000)) (mostly (gen-code)))
                  (gen-call (in mode "len") (mostly (gen-bytes)))
                  (gen-call (in mode "lower") (mostly (gen-bytes)))
                  (gen-call (in mode "upper") (mostly (gen-bytes)))
                  (gen-call (in mode "reverse") (mostly (gen-bytes)))
                  (gen-call (in mode "sub") (gen-bytes) (gen-small) (gen-small))
                  (gen-call (in mode "rep") (gen-bytes 3) (generator (integer 0 5)))
                  (gen-call (in mode "find") (gen-valid-text) (gen-pattern) (gen-small) (pick :none :true))
                  (gen-call (in mode "match") (gen-valid-text) (gen-pattern) (mostly (gen-small)))
                  (gen-call "drain" (gen-call (in mode "gmatch") (gen-valid-text) (gen-pattern)))
                  (gen-call "drain" (gen-call (in mode "gfind") (gen-valid-text) (gen-pattern)))
                  (gen-call (in mode "gsub") (gen-valid-text) (gen-pattern)
                            (pick "" "<%0>" "%1" '(:lua "string.upper")) (mostly (gen-small)))
                  (gen-call (in mode "format") (pick "%s" "%q" "%5d" "%c" "%.2s" "%10.3f" "%x")
                            (mostly (generator (or (integer 32 126) (gen-bytes))))))))))

;;; math, bit32, table and the base library

(defun gen-math-steps ()
  (apply #'gen-steps
         (gen-call "ipairs" '(:lua "setmetatable({}, {__ipairs = function() return 7, 8, 9 end})"))
         (gen-call "math.atan" (mostly (gen-number)) (mostly (gen-number)))
         (append
          (loop for name in '("abs" "acos" "asin" "ceil" "cos" "cosh" "deg" "exp" "floor" "frexp"
                              "log" "log10" "modf" "rad" "sin" "sinh" "sqrt" "tan" "tanh"
                              "tointeger" "type")
                collect (gen-call (format nil "math.~A" name) (mostly (gen-number))))
          (loop for name in '("atan2" "fmod" "ldexp" "log" "max" "min" "pow" "ult")
                collect (gen-call (format nil "math.~A" name)
                                  (mostly (gen-number)) (mostly (gen-number)))))))

(defun gen-bit32-steps ()
  (apply #'gen-steps
         (gen-call "bit32.bnot" (mostly (gen-number)))
         (append
          (loop for name in '("band" "bor" "bxor" "btest")
                collect (gen-call (format nil "bit32.~A" name) (mostly (gen-number))
                                  (mostly (gen-number)) (mostly (gen-number))))
          (loop for name in '("arshift" "lrotate" "lshift" "rrotate" "rshift")
                collect (gen-call (format nil "bit32.~A" name) (mostly (gen-number))
                                  (mostly (generator (integer -40 40)))))
          (list (gen-call "bit32.extract" (gen-wide-integer) (gen-small) (mostly (gen-small)))
                (gen-call "bit32.replace" (gen-wide-integer) (gen-wide-integer)
                          (gen-small) (mostly (gen-small)))))))

(defun gen-base-steps ()
  (let ((numbers (generator (map (lambda (l) (cons :table l)) (list (gen-integer 0 50))))))
    (gen-steps
     ;; LuaTeX's ffi library wraps tonumber, which changes its error messages.
     (gen-call "tonumber" (pick "0x1p4" "1e3" " 12 " "0b1" "zz" "7fffffffffffffff" "1e400")
               (generator (or :none (integer 2 36))))
     (gen-call "tostring" (gen-number))
     (gen-call "select" (mostly (gen-small)) 1 "b" :true)
     (gen-call "unpack" numbers (mostly (gen-small)) (mostly (gen-small)))
     (gen-call "table.concat" numbers (mostly (gen-bytes 2)) (mostly (gen-small)) (mostly (gen-small)))
     (gen-call "loadstring" (pick "return 1" "x =" "return ..." "") (mostly (gen-word)))
     (gen-call "load"
               ;; nixpkgs' Lua lacks TeX Live's patch that makes bytes above 127 letters.
               (generator (map (lambda (s) (remove-if (lambda (c) (> (char-code c) 127)) s))
                               (gen-c-bytes))) (mostly (gen-word)) (mostly (pick "t" "b" "bt")))
     (gen-call "rawlen" (mostly (gen-bytes)))
     (gen-call "os.date" (mostly (pick "!%Y-%m-%d %H:%M:%S" "!%c" "!*t" "!%a %b %p" "%Ez" "%"))
               (mostly (generator (map (lambda (n) (* n 1234567)) (integer 0 1000)))))
     (gen-call "os.setlocale" (mostly (pick "C" "xx" "POSIX"))
               (mostly (pick "all" "ctype" "numeric" "bad"))))))

;;; digests and compression

(defun gen-digest-steps ()
  (apply #'gen-steps
         (gen-call "md5.exor" (mostly (gen-raw)) (mostly (gen-raw)))
         (gen-call "md5.exor" "0123" (pick "abcd" (code-string 0 255 1 128) "abc"))
         ;; Without a seed md5.crypt uses the clock.
         (gen-call "md5.crypt" (mostly (gen-raw)) (mostly (gen-raw)) (gen-raw 18))
         (gen-call "md5.decrypt"
                   (gen-call "md5.crypt" (gen-raw) "key" (gen-raw 15)) (pick "key" "other"))
         (loop for name in '("md5.sum" "md5.sumhexa" "md5.sumHEXA"
                             "sha2.digest256" "sha2.digest384" "sha2.digest512")
               collect (gen-call name (mostly (gen-raw)))
               collect (gen-call name (gen-call "string.rep" (gen-raw 5)
                                                (generator (integer 0 200)))))))

(defun gen-compressible ()
  (gen-call "string.rep" (gen-raw 8) (generator (integer 0 1000))))

(defun gen-zlib-steps ()
  (let ((level (mostly (generator (integer -1 9))))
        (window (pick :none 15 -15 31 9 40)))
    (gen-steps
     (gen-call "zlib.version")
     (gen-call "zlib.adler32")
     (gen-call "zlib.crc32")
     (gen-call "zlib.adler32" (mostly (generator (integer 0 1000))) (mostly (gen-raw)))
     (gen-call "zlib.crc32" (mostly (generator (integer 0 1000))) (mostly (gen-raw)))
     (gen-call "zlib.compress" (gen-compressible) level)
     (gen-call "zlib.compress" (gen-raw) level (pick :none 8 7) window
               (pick :none 1 8 9 12) (pick :none 0 1 2 3))
     (gen-call "zlib.decompress" (gen-call "zlib.compress" (gen-compressible) level) window)
     (gen-call "zlib.decompress" (mostly (gen-raw)) window))))

(defun gen-stream-steps ()
  "Operations on z, a stream that some of them replace."
  (gen-steps
   (gen-call "replace" (gen-call "zlib.compressobj" (mostly (generator (integer -1 9)))))
   (gen-call "replace" (gen-call "zlib.decompressobj" (pick :none 15 99)))
   (gen-call "start" (pick "" "x" (code-string #x78) :nil))
   (gen-call "feed" (gen-raw)) (gen-call "feed" (gen-compressible))
   (gen-call "z:compress" (mostly (gen-raw)))
   (gen-call "inflate" (generator (integer 0 40)) (gen-call "zlib.compress" (gen-compressible)))
   (gen-call "z:adler") (gen-call "z:flush") (gen-call "z:reset")
   (gen-call "z:close") (gen-call "tostring" '(:lua "z"))))

(defparameter *stream-setup*
  ;; LuaTeX's z:decompress never returns when input follows the end of the compressed stream.
  "z = zlib.compressobj()
function replace(s) z = s return s end
function feed(s) return z:compress(s) end
function start(s)
  z = zlib.decompressobj()
  return z:decompress(s)
end
function inflate(split, s)
  z = zlib.decompressobj()
  local first = z:decompress(s:sub(1, split))
  return first, s:sub(split + 1) ~= '' and z:decompress(s:sub(split + 1)), z:adler()
end")

(defun gen-gzip-steps ()
  "Operations on g, a gzip file that some of them reopen."
  (gen-steps
   (gen-call "reopen" (pick "a.gz" "b.gz" "missing.gz") (pick "wb" "rb" "wb9" "ab" :none))
   (gen-call "outcome" (gen-call "g:write" (mostly (gen-bytes)) (mostly (gen-number))))
   (gen-call "outcome" (gen-call "g:write" "line one
line two

last"))
   (gen-call "read" (pick :none "*l" "*a" 0 3 1000 "*n" "x") (pick :none "*l" 2))
   (gen-call "drain" (gen-call "g:lines"))
   (gen-call "gzip.lines" "missing.gz")
   (gen-call "seek" (pick :none "set" "cur" "end") (pick :none 0 2 5))
   (gen-call "reopen" "a.gz" (pick "wb" "rb"))
   (gen-call "outcome" (gen-call "g:flush")) (gen-call "close" '(:lua "g.close"))
   (gen-call "close" '(:lua "gzip.close"))
   (gen-call "contents" "a.gz")))

(defparameter *gzip-setup*
  ;; zlib does not set errno, so the message that follows a nil is left over from something else.
  ;; Seeking before the first write makes zlib write uninitialized bytes, so every file starts with
  ;; a write.
  "g = gzip.open('a.gz', 'wb')
g:write('#')
function outcome(result) return result end
local writing = true
function close(how)
  -- LuaTeX frees a file twice when closing it fails, as it can once reading has passed the end.
  if writing then return pcall(how, g) end
end
function seek(...)
  -- zlib 1.3.2 misplaces a second seek on a file opened for writing, depending on a field it never
  -- sets, unless a write comes between.
  local position = g:seek(...)
  return position, writing and outcome(g:write('!'))
end
function read(...)
  -- Reading a file opened for writing corrupts LuaTeX's memory.
  if not writing then return g:read(...) end
end
function reopen(name, mode)
  close(g.close)
  local f, message, code = gzip.open(name, mode)
  if f then
    g, writing = f, mode == 'wb' or mode == 'wb9' or mode == 'ab'
    if writing then f:write('#') end
  end
  return f, message, code
end")

;;; fio and sio

(defparameter *readers*
  '("readcardinal1" "readcardinal2" "readcardinal3" "readcardinal4"
    "readcardinal1le" "readcardinal2le" "readcardinal3le" "readcardinal4le"
    "readinteger1" "readinteger2" "readinteger3" "readinteger4"
    "readinteger1le" "readinteger2le" "readinteger3le" "readinteger4le"
    "readfixed2" "readfixed4" "read2dot14"))

(defun gen-count ()
  (generator (integer 0 12)))

(defun gen-fio-case ()
  "File contents and a sequence of reads from f."
  (generator
   (tuple
    (or (gen-raw 40) (gen-lines))
    (apply #'gen-steps
           (gen-call "fio.readline" (mostly '(:lua "f")))
           (gen-call "fio.readline" '(:lua "f")) (gen-call "fio.readline" '(:lua "f"))
           (gen-call "fio.readbytes" '(:lua "f") (mostly (gen-count)))
           (gen-call "fio.readbytetable" '(:lua "f") (mostly (gen-small)))
           (gen-call "fio.getposition" (mostly '(:lua "f")))
           (gen-call "fio.setposition" '(:lua "f") (mostly (generator (integer -2 45))))
           (gen-call "fio.skipposition" '(:lua "f") (mostly (generator (integer -10 10))))
           (gen-call "fio.readcardinaltable" '(:lua "f") (mostly (gen-count))
                     (mostly (generator (integer 0 5))))
           (gen-call "fio.readintegertable" '(:lua "f") (mostly (gen-count))
                     (mostly (generator (integer 0 5))))
           (gen-call "f:read" (pick "a" "l" "n" 0 4 "L"))
           (gen-call "f:seek" (pick "set" "cur" "end") (gen-small))
           (gen-call "fio.readcardinal2" '(:lua "closed"))
           (loop for name in *readers*
                 collect (gen-call (concatenate 'string "fio." name)
                                   (mostly '(:lua "f"))))))))

(defun gen-lines ()
  (generator (map #'concatenated
                  (list (pick "a" "bc" (code-string 10) (code-string 13) (code-string 13 10)
                              (code-string 0) (code-string 13 13))))))

(defun gen-sio-steps ()
  ;; Position 0 makes LuaTeX read before the start of the string for every width but one byte.
  (let ((position (mostly (gen-integer 1 26))))
    (apply #'gen-steps
           (gen-call "sio.readbytes" (mostly (gen-raw)) position (mostly (gen-count)))
           (gen-call "sio.readbytetable" (mostly (gen-raw)) position (mostly (gen-small)))
           (gen-call "sio.readcardinal1" (gen-raw) (gen-small))
           (gen-call "sio.readcardinaltable" (gen-raw) position (mostly (gen-count))
                     (mostly (generator (integer 0 5))))
           (gen-call "sio.readintegertable" (gen-raw) position (mostly (gen-count))
                     (mostly (generator (integer 0 5))))
           (loop for name in *readers*
                 collect (gen-call (concatenate 'string "sio." name) (mostly (gen-raw)) position)))))

;;; lua, lfs, io and os

(defun gen-lua-steps ()
  (let ((slot (generator (or (integer 0 3) (integer 0 3) (integer 0 3)
                             (pick 65535 65536 -1 -2 "1" 1.0d0 1.5d0 4294967297))))
        (register (generator (or (integer 0 3) (integer 0 3) (pick -1 -2 "1" 1.0d0 1.5d0))))
        (function (pick '(:lua "function(...) return 1, ... end") '(:lua "print")
                        '(:lua "function() error('boom') end") :nil 5 "x")))
    (gen-steps
     (gen-call "lua.setluaname" (mostly slot) (mostly (gen-bytes 3)))
     (gen-call "lua.getluaname" (mostly slot))
     (gen-call "index" '(:lua "lua.name") (mostly slot))
     (gen-call "assign" '(:lua "lua.name") slot (gen-bytes 3))
     (gen-call "lua.setbytecode" register function (pick :none :true :false))
     (gen-call "lua.getbytecode" register)
     (gen-call "index" '(:lua "lua.bytecode") (mostly register))
     (gen-call "assign" '(:lua "lua.bytecode") register function)
     (gen-call "callregister" register (gen-small))
     (gen-call "rawequal" (gen-call "lua.getbytecode" register) (gen-call "lua.getbytecode" register))
     (gen-call "lua.newtable" (mostly (gen-count)) (mostly (gen-count)))
     (gen-call "lua.getstacktop" (gen-junk) (gen-junk))
     (gen-call "lua.getcalllevel") (gen-call "lua.getcodepage")
     (gen-call "rawequal" (gen-call "lua.get_functions_table") (gen-call "lua.get_functions_table")))))

(defparameter *lua-setup*
  "for i = 0, 3 do lua.setbytecode(i, nil) lua.setluaname(i, nil) end
lua.setluaname(65535, nil)
function index(t, k) return t[k] end
function assign(t, k, v) t[k] = v end
function callregister(k, x) return lua.bytecode[k](x) end")

(defun gen-path ()
  (pick "d" "d/e" "f" "d/f" "l" "missing/x" "d/e/g" "./d" "d//e" "" "é"))

(defun gen-lfs-steps ()
  (let ((path (mostly (gen-path))))
    (gen-steps
     (gen-call "lfs.mkdir" path) (gen-call "lfs.mkdirp" path) (gen-call "lfs.rmdir" path)
     (gen-call "write" (gen-path) (gen-bytes))
     (gen-call "os.remove" path)
     (gen-call "os.rename" path path)
     (gen-call "lfs.link" path path (pick :true :true :none))
     (gen-call "lfs.readlink" path)
     (gen-call "lfs.isdir" path) (gen-call "lfs.isfile" path) (gen-call "lfs.shortname" path)
     (gen-call "lfs.touch" path (generator (integer 0 1000)) (mostly (generator (integer 0 1000))))
     (gen-call "lfs.attributes" path
               (pick "mode" "size" "permissions" "nlink" "uid" "bad" "modification2"))
     (gen-call "times" (gen-path))
     (gen-call "keys" (gen-call "lfs.attributes" path))
     (gen-call "keys" (gen-call "lfs.symlinkattributes" path))
     (gen-call "lfs.symlinkattributes" path (pick "mode" "target" "bad"))
     (gen-call "listing" path)
     (gen-call "lfs.currentdir")
     (gen-call "chdir" path)
     (gen-call "lfs.setmode" (mostly '(:lua "io.stdout")) (pick "text" "binary" "x")))))

(defparameter *lfs-setup*
  "local home = lfs.currentdir()
lfs.mkdir('d')
write('f', 'content')
write('d/f', '')
lfs.link('f', 'l', true)
function keys(t, ...)
  if type(t) ~= 'table' then return t, ... end
  local r = {}
  for k, v in pairs(t) do r[k] = type(v) end
  r.mode, r.size, r.target = t.mode, t.mode == 'file' and t.size, t.target
  return r
end
function times(name)
  if lfs.touch(name, 5000, 6000) then
    return lfs.attributes(name, 'access'), lfs.attributes(name, 'modification')
  end
end
function listing(name)
  local r = {}
  for entry in lfs.dir(name) do r[#r + 1] = entry end
  table.sort(r)
  return r
end
function chdir(name)
  local ok, message = lfs.chdir(name)
  local here = lfs.currentdir()
  lfs.chdir(home)
  return ok, message, here
end")

(defun gen-command ()
  "Words, quotes, escapes and spaces after a program that records its arguments."
  (generator (map (lambda (parts) (concatenate 'string "./dump " (concatenated parts)))
                  (list (pick "a" "b" " " "  " "\"" "'" "\\" "\\\\" "\\\"" "\\'" "$x" "*" "é")))))

(defun gen-os-steps ()
  (let ((variable (pick "LUALIBS_A" "LUALIBS_B" "" "LUALIBS_C=x")))
    (gen-steps
     (gen-call "recorded" (gen-call "os.spawn" (gen-command)))
     (gen-call "recorded" (gen-call "os.spawn" (gen-command)))
     (gen-call "recorded"
               (gen-call "os.spawn"
                         (generator (map (lambda (l) (list* :table "./dump" l))
                                         (list (or (gen-c-bytes 3) (gen-junk)) :max-length 4)))))
     (gen-call "recorded"
               (gen-call "os.spawn" '(:table "/bin/sh" "-c" "echo \"$A-$B-${PATH+set}\" > out")
                         (pick :none '(:pairs "A" "1") '(:pairs "A" "é" "B" 5 2 "x") '(:table) 7)))
     (gen-call "os.spawn"
               (pick "no-such-program x" "./missing" "" " " "." "./notexec" "./badformat"
                     '(:table) '(:table :true) '(:pairs 0 "/bin/sh" 1 "zero" 2 "-c" 3 "exit 9")
                     '(:table "sh" "-c" "exit 5") '(:table "sh" "-c" "kill -9 $$")
                     '(:table "sh" "-c" "exit 144") "sh -c 'exit 300'" "sh -c \"exit 2\"" 5 :nil)
               (gen-junk))
     (gen-call "recorded"
               (gen-call "os.spawn" (pick '(:pairs 0 "./dump" 1 "zero" 2 "a")
                                          '(:pairs 0 "no-such-program" 1 "./dump")
                                          '(:pairs 0 7 1 "./dump"))))
     (gen-call "os.exec" (pick "no-such-program x" "./missing" "" '(:table) "./notexec" "./badformat" 5)
               (pick :none :none 1))
     (gen-call "os.execute" (pick :none :nil "exit 3" "true" "kill -9 $$" "exit 256" ""))
     (gen-call "os.setenv" variable (mostly (gen-c-bytes 3)))
     (gen-call "os.setenv" variable (pick :none :nil))
     (gen-call "os.setenv" (gen-junk) (gen-junk))
     (gen-call "os.getenv" (pick "LUALIBS_A" "LUALIBS_B" "LUALIBS_C" "LC_ALL" "LC_CTYPE" "engine"))
     (gen-call "tmpdir" (mostly (pick "abcXXXXXX" "luatex.XXXXXX" "XXXXXX" "XXXXX" "no/XXXXXX" "")))
     (gen-call "popen" (pick "echo hi" "exit 4" "printf 'a\\nb'") (mostly (pick "r" "rw" "")))
     (gen-call "os.uname")
     (gen-call "types" (gen-call "os.times")) (gen-call "types" (gen-call "os.gettimeofday"))
     (gen-call "types" (gen-call "os.socketgettime")) (gen-call "types" '(:lua "os.env"))
     (gen-call "os.sleep" (pick 0 0.001d0 "x" :nil :true) (pick :none 1 1000 "x"))
     (gen-call "os.socketsleep" (pick 0 -1 0.001d0 "x" :none)))))

(defparameter *os-setup*
  "write('dump', '#!/bin/sh\\nprintf \"%s|\" \"$#\" \"$@\" > out\\n')
write('notexec', '#!/bin/sh\\n')
write('badformat', '\\127ELFnot really')
os.execute('chmod +x dump badformat')
function recorded(...)
  local s = contents('out')
  os.remove('out')
  return s, ...
end
function tmpdir(...)
  local name, message = os.tmpdir(...)
  if not name then return name, message end
  local mode = lfs.attributes(name, 'permissions')
  lfs.rmdir(name)
  return #name, name:sub(1, -7), mode
end
function popen(...)
  local f, message, code = os.kpsepopen(...)
  if not f then return f, message, code end
  return f:read('a'), f:close()
end
function types(t)
  if type(t) ~= 'table' then return math.type(t) end
  local r = {}
  for k, v in pairs(t) do r[math.type(v) or type(v)] = true end
  return r
end")

;;; lpeg

(defun gen-lpeg-pattern (depth &optional in-lookahead)
  ;; lpeg 1.0.1 aborts the process on a match-time capture inside #patt, in LuaTeX as well.
  (let ((leaf (generator
               (or (map (lambda (s) (format nil "lpeg.P(~A)" (lua-string-literal s)))
                        (pick "a" "b" "ab" "" "é"))
                   (map (lambda (n) (format nil "lpeg.P(~D)" n)) (integer -2 2))
                   (map (lambda (s) (format nil "lpeg.S(~A)" (lua-string-literal s)))
                        (pick "ab" " ," "" "xyz"))
                   (pick "lpeg.R('az')" "lpeg.R('az', '09')" "lpeg.Cp()" "lpeg.Cc('k', 2)"
                         "lpeg.Carg(1)" "lpeg.P(true)" "lpeg.P(false)" "lpeg.locale().alpha"
                         "lpeg.B(lpeg.P('a'))" "lpeg.P(function(s, i) return i end)")))))
    (if (zerop depth)
        leaf
                (flet ((inner (&optional lookahead)
                 (gen-lpeg-pattern (1- depth) (or in-lookahead lookahead))))
            (generator
             (or leaf
                 (map (lambda (op a b) (format nil "(~A ~A ~A)" a op b))
                      (pick "*" "+" "-") (inner) (inner))
                 (map (lambda (n a) (format nil "(~A)^~D" a n)) (integer -2 2) (inner))
                 (map (lambda (f a) (format nil f a))
                      (pick "lpeg.C(~A)" "lpeg.Ct(~A)" "lpeg.Cs(~A)" "lpeg.Cg(~A)"
                            "lpeg.Cg(~A, 'name')" "-(~A)" "(~A / '<%0>')" "(~A / 1)"
                            "(~A / string.upper)" "(~A / { a = 1 })" "lpeg.Cf(~A, math.max)"
                            (if in-lookahead
                                "lpeg.C(~A)"
                                "lpeg.Cmt(~A, function(s, i, c) return i, c end)")
                            "lpeg.P{ ~A * lpeg.V(1) + lpeg.P(true) }")
                      (inner))
                 (map (lambda (a) (format nil "#(~A)" a)) (inner t))))))))

(defun gen-lpeg-steps ()
  (generator
   (list (map (lambda (pattern subject init)
                (list "lpeg.match" (list :lua pattern) subject init "extra"))
              (gen-lpeg-pattern 3) (gen-text) (pick 1 2 -1 0 100))
         :min-length 1 :max-length 6)))
