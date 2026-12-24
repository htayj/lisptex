(in-package #:lisptex.lualibs.tests)

;;; mime, ltn12, socket (no network), zip and ffi

(defun gen-mime-text ()
  (generator (map #'concatenated
                  (list (or (gen-chunk) (pick "=" "=3D" "=
" "." "
." "
" "YWJj" "Zm9v" "==" "a line that is long enough to need a soft break or two when it is wrapped"))
                        :max-length 10))))

(defun gen-mime-steps ()
  (flet ((text () (mostly (generator (or (gen-mime-text) :nil)))))
    (gen-steps
     (gen-call "mime.b64" (text) (text)) (gen-call "mime.unb64" (text) (text))
     (gen-call "mime.qp" (text) (text) (pick :none "\\n" "=0A")) (gen-call "mime.unqp" (text) (text))
     (gen-call "mime.wrp" (gen-small) (text) (mostly (gen-integer 1 80)))
     (gen-call "mime.qpwrp" (gen-small) (text) (mostly (gen-integer 4 80)))
     (gen-call "mime.eol" (mostly (generator (integer 0 13))) (text) (pick :none "
" "|"))
     (gen-call "mime.dot" (mostly (generator (integer 0 2))) (text))
     (gen-call "through" (gen-call "mime.encode" (pick "base64" "quoted-printable" "zork" :none)
                                   (pick :none "text" "binary"))
               (gen-mime-text))
     (gen-call "through" (gen-call "mime.decode" (pick "base64" "quoted-printable" "zork"))
               (gen-mime-text))
     (gen-call "through" (gen-call "mime.wrap" (pick "text" "base64" "quoted-printable" :none "x")
                                   (pick :none 10 76))
               (gen-mime-text))
     (gen-call "through" (gen-call "mime.normalize" (pick :none "|")) (gen-mime-text))
     (gen-call "through" (gen-call "mime.stuff") (gen-mime-text)))))

(defparameter *mime-setup*
  "function through(filter, text)
  local sink, t = ltn12.sink.table()
  local ok, message = ltn12.pump.all(ltn12.source.chain(ltn12.source.string(text), filter), sink)
  return ok, message, table.concat(t)
end")

(defun gen-ltn12-steps ()
  (flet ((source ()
           (gen-one-of (gen-call "ltn12.source.string" (gen-mime-text))
                       (gen-call "ltn12.source.empty")
                       (gen-call "ltn12.source.error" "broken")
                       (gen-call "ltn12.source.simplify" (gen-call "ltn12.source.string" "abc"))
                       (gen-call "ltn12.source.cat" (gen-call "ltn12.source.string" (gen-bytes))
                                 (gen-call "ltn12.source.string" (gen-bytes)))
                       (gen-call "ltn12.source.rewind" (gen-call "ltn12.source.string" (gen-bytes)))
                       (gen-call "ltn12.source.file" :nil "no file")))
         (filter ()
           (gen-one-of '(:lua "string.upper") '(:lua "mime.stuff()")
                       (gen-call "ltn12.filter.cycle" '(:lua "mime.eol") 0 "
")
                       (gen-call "ltn12.filter.chain" (gen-call "mime.encode" "base64")
                                 (gen-call "mime.wrap" "base64" (generator (integer 4 40))))))
         (sink () (pick "collect()" "ltn12.sink.null()" "ltn12.sink.error('full')"
                        "ltn12.sink.simplify(collect())" "ltn12.sink.file(nil, 'bad')" "nil" "3")))
    (gen-steps
     (gen-call "pump" (source) (generator (map (lambda (text) (list :lua text)) (sink))))
     (gen-call "pump" (gen-call "ltn12.source.chain" (source) (filter)) '(:lua "collect()"))
     (gen-call "pump" (source) (gen-call "ltn12.sink.chain" (filter) '(:lua "collect()")))
     (gen-call "ltn12.pump.step" (source) (gen-junk))
     (gen-call "ltn12.source.simplify" (gen-junk)) (gen-call "ltn12.source.string" (gen-junk)))))

(defparameter *ltn12-setup*
  "local collected
function collect()
  local sink
  sink, collected = ltn12.sink.table()
  return sink
end
function pump(source, sink)
  collected = {}
  local ok, message = ltn12.pump.all(source, sink)
  return ok, message, table.concat(collected, '|')
end")

(defun gen-url ()
  (generator (map #'concatenated
                  (list (pick "http" "://" ":" "//" "/" "host.example" "user" ":pw" "@" ":80" "a" ".."
                              "." "b c" ";p" "?" "q=1" "#" "frag" "%41" "%zz" "[::1]" "é" "&")
                        :max-length 10))))

(defun gen-socket-steps ()
  (gen-steps
   (gen-call "socket.url.parse" (mostly (gen-url)) (pick :none '(:pairs "port" 7)))
   (gen-call "socket.url.build" (gen-call "socket.url.parse" (gen-url)))
   (gen-call "socket.url.absolute" (mostly (gen-url)) (mostly (gen-url)))
   (gen-call "socket.url.escape" (mostly (gen-bytes))) (gen-call "socket.url.unescape" (mostly (gen-url)))
   (gen-call "socket.url.parse_path" (mostly (gen-url)))
   (gen-call "socket.url.build_path" (gen-call "socket.url.parse_path" (gen-url)) (pick :none :true))
   (gen-call "socket.skip" (mostly (gen-small)) "a" "b" "c")
   (gen-call "socket.try" (pick :nil :false 1 "x") "message")
   (gen-call "socket.protect(socket.newtry(print))" (pick :nil 1) (pick "message" '(:table "m")))
   (gen-call "socket.select" '(:table) '(:table) (pick 0 "0" "x" '(:table)))
   (gen-call "socket.sinkt.zork") (gen-call "socket.sink" (pick "zork" "close-when-done") (gen-junk))
   (gen-call "socket.source" (pick "zork" "by-length" "until-closed") (gen-junk) (gen-small))
   (gen-call "socket.choose({ a = print })" (pick "a" "b" :none 3))
   (gen-call "socket.dns.toip" (pick "127.0.0.1" "256.1.1.1x" '(:table) :none))
   (gen-call "new_tcp():settimeout" (gen-junk) (pick :none "b" "t" "zork"))
   (gen-call "new_tcp():setoption" (pick "keepalive" "reuseaddr" "zork" "linger" :none) (gen-junk))
   (gen-call "new_tcp():bind" (pick "127.0.0.1" '(:table) :none) (pick 0 "0" "zork" -1 '(:table)))
   (gen-call "new_tcp():send" (gen-junk)) (gen-call "new_tcp():receive" (gen-junk))
   (gen-call "new_tcp().close" (gen-junk))
   (gen-call "new_udp():setsockname" (pick "127.0.0.1" "*" '(:table)) (pick 0 "zork" '(:table)))
   (gen-call "new_udp():send" (gen-junk))
   (gen-call "socket.headers.canonic.__index" (gen-junk))
   (gen-call "mbox.split_headers" (mostly (gen-mail))) (gen-call "mbox.parse" (mostly (gen-mail)))
   (gen-call "mbox.parse_headers" (mostly (gen-mail))) (gen-call "mbox.split_mbox" (mostly (gen-mail)))
   (gen-call "mbox.parse_from" (mostly (gen-mail)))
   (gen-call "echo" (gen-bytes) (gen-bytes) (pick "*a" "*l" 3 "zork"))))

(defun gen-mail ()
  (generator (map #'concatenated
                  (list (pick "From a@b.c Mon
" "Subject: x
" "To: A B <a@b.c>
" "
" " folded
" "text" "From " ":" "\"q\" <x@y>")
                        :max-length 8))))

(defparameter *socket-setup*
  "local new_sockets = {}
function new_tcp() return socket.tcp() end
function new_udp() return socket.udp() end
function echo(a, b, how)
  local server = assert(socket.bind('127.0.0.1', 0))
  local host, port = server:getsockname()
  local client = assert(socket.connect(host, port))
  local peer = server:accept()
  peer:settimeout(5)
  client:send(a)
  client:send(b)
  client:close()
  local ok, r, e, p = pcall(peer.receive, peer, how)
  peer:close()
  server:close()
  return host, ok, r, e, p
end")

(defun gen-zip-steps ()
  (let ((name (pick "a" "deep/b" "deep/" "empty" "zork" "A" "")))
    (gen-steps
     (gen-call "zip.open" (pick "t.zip" "data" "missing.zip" "t" '(:table) :none))
     (gen-call "zip.type" (generator (or (gen-junk) (pick '(:lua "z") '(:lua "closed") '(:lua "f")))))
     (gen-call "zip.openfile" (pick "t.zip" "t/a" "t/deep/b" "t/zork" "data" '(:table))
               (pick :none "zip" '(:table "zip" "ZIP") '(:table 3) '(:table (:table))))
     (gen-call "listing") (gen-call "reopen" name) (gen-call "z:open" (generator (or name (gen-junk))))
     (gen-call "f:read" (generator (or (pick :none "*a" "*l" 0 3 100 "*n" "x") (gen-junk)))
               (pick :none "*l" 2))
     (gen-call "seek" (pick :none "set" "cur" "end" "x" 3) (pick :none 0 2 5 "x"))
     (gen-call "drain" (gen-call "f:lines"))
     (gen-call "f:close") (gen-call "closed:close") (gen-call "closed:files")
     (gen-call "closed:open" "a") (gen-call "z.files" (gen-junk)) (gen-call "z.open" (gen-junk) "a")
     (gen-call "f.read" '(:lua "z")) (gen-call "described" '(:lua "z")) (gen-call "described" '(:lua "closed"))
     (gen-call "described" '(:lua "f")))))

(defparameter *zip-setup*
  "local text = ('line one\\nline two\\n\\nlast '):rep(9)
local entries = {
  { 'a', text }, { 'deep/', '' }, { 'deep/b', text .. text, true }, { 'empty', '' } }
local local_part, central, offset = '', '', 0
for _, entry in ipairs(entries) do
  local name, contents, deflated = entry[1], entry[2], entry[3]
  local packed = deflated and zlib.compress(contents, 9, 8, -15) or contents
  local shared = ('<I2I2I2I2I2I4I4I4I2I2'):pack(20, 0, deflated and 8 or 0, 0, 33,
    zlib.crc32(zlib.crc32(), contents), #packed, #contents, #name, 0)
  local header = 'PK\\3\\4' .. shared .. name .. packed
  central = central .. 'PK\\1\\2' .. ('<I2'):pack(20) .. shared
    .. ('<I2I2I2I4I4'):pack(0, 0, 0, 0, offset) .. name
  local_part, offset = local_part .. header, offset + #header
end
write('t.zip', local_part .. central .. 'PK\\5\\6'
  .. ('<I2I2I2I2I4I4I2'):pack(0, 0, #entries, #entries, #central, offset, 0))
write('data', 'plain\\ndata\\n')
z, closed = zip.open('t.zip'), zip.open('t.zip')
closed:close()
f = z:open('a')
function reopen(name)
  local new, message = z:open(name)
  f = new or f
  return new, message
end
function seek(...)
  local position = f:seek(...)     -- what follows a nil is an errno left over from something else
  return position
end
function listing()
  local r = {}
  for entry in z:files() do r[#r + 1] = entry end
  return r
end
function described(v) return (tostring(v):gsub('0x%x+', 'ADDRESS')) end")

(defun gen-scalar-type ()
  (pick "int" "char" "unsigned char" "short" "unsigned int" "float" "double" "bool" "int8_t"
        "uint16_t" "int64_t" "uint64_t"))

(defun gen-ctype ()
  (pick "int" "char" "unsigned char" "short" "unsigned short" "unsigned int" "long long"
        "unsigned long long" "float" "double" "bool" "int8_t" "uint16_t" "int64_t" "uint64_t"
        "size_t" "void *" "const char *" "int[3]" "struct pair" "union either" "enum colour"
        "struct zork" "zork" "int (*)(int)" "char[?]" "int[" "" "void"))

(defun gen-ffi-steps ()
  ;; A pointer becomes its address when it is cast to a number, so values are scalars.
  (flet ((value () (gen-one-of (gen-number) (gen-number) (pick "text" "7" '(:table 1 2) :nil :true)
                               (gen-call "ffi.new" (gen-scalar-type) (gen-small)))))
    (gen-steps
     (gen-call "declare" (generator (map (lambda (types) (cons :table types))
                                     (list (gen-ctype) :min-length 1 :max-length 6))))
     (gen-call "ffi.sizeof" (gen-ctype) (pick :none 5)) (gen-call "ffi.alignof" (gen-ctype))
     ;; offsetof crashes texlua for a type without members.
     (gen-call "ffi.offsetof" (pick "struct pair" "union either") (pick "a" "b" "zork" 1))
     (gen-call "described" (gen-call "ffi.typeof" (gen-ctype)))
     (gen-call "described" (gen-call "ffi.new" (gen-ctype) (value)))
     (gen-call "described" (gen-call "ffi.cast" (gen-ctype) (gen-number)))
     (gen-call "number" (gen-call "ffi.cast" (gen-ctype) (gen-number)))
     (gen-call "number" (value) (pick :none 10 16 99 "x"))
     (gen-call "type" (value)) (gen-call "type")
     (gen-call "ffi.istype" (gen-ctype) (gen-one-of (value) (gen-call "ffi.new" (gen-ctype))))
     (gen-call "arithmetic" (gen-call "ffi.new" (pick "int64_t" "uint64_t") (gen-wide-integer))
               (pick "+" "-" "*" "<" "==" "..") (gen-wide-integer))
     (gen-call "ffi.abi" (pick "64bit" "le" "be" "win" "zork" 3))
     (gen-call "ffi.string" (pick "abc" 3 '(:table)) (pick :none 2))
     (gen-call "buffer" (gen-bytes) (generator (integer 0 20)))
     (gen-call "ffi.cdef" (pick "int zork(" "struct { int" "typedef int number_t;" 3 :none "@"))
     (gen-call "tonumber" (gen-call "ffi.C.strlen" (generator (or (gen-c-bytes) (pick 3 '(:table))))))
     (gen-call "ffi.C.no_such_symbol" 1) (gen-call "ffi.C.abs" (gen-integer -300 300))
     (gen-call "ffi.load" "no-such-library") (gen-call "ffi.metatype" (pick "int" "struct zork") '(:table)))))

(defparameter *ffi-setup*
  "if not declared then
  _G.declared = true
  ffi.cdef [[
    struct pair { char a; double b; };
    union either { int a; char b[8]; };
    enum colour { RED, GREEN = 5, BLUE };
    size_t strlen(const char *s);
    int abs(int x);
  ]]
end
function number(v, ...)
  local n = tonumber(v, ...)
  return type(v) == 'cdata' and n and n > 0xFFFFFFFF and 'ADDRESS' or n
end
local names = 0
function declare(types)
  names = names + 1
  local fields = {}
  for i, name in ipairs(types) do fields[i] = name .. ' f' .. i .. ';' end
  local ct = ffi.typeof('struct { ' .. table.concat(fields, ' ') .. ' }')
  local r = { ffi.sizeof(ct), ffi.alignof(ct) }
  for i in ipairs(types) do r[#r + 1] = ffi.offsetof(ct, 'f' .. i) end
  return r
end
function described(v) return type(v), (tostring(v):gsub('0x%x+', 'ADDRESS'):gsub('%d%d%d%d+', 'N')) end
function arithmetic(a, op, b)
  return tostring(load('local a, b = ... return a ' .. op .. ' b')(a, b))
end
function buffer(s, n)
  local b = ffi.new('char[64]')
  ffi.fill(b, 64, 65)
  ffi.copy(b, s, math.min(#s, 63))
  return ffi.string(b, n)
end")

(define-call-property prop-mime (gen-mime-steps) :setup *mime-setup*)
(define-call-property prop-ltn12 (gen-ltn12-steps) :setup *ltn12-setup*)
(define-call-property prop-socket (gen-socket-steps) :setup *socket-setup*)
(define-call-property prop-zip (gen-zip-steps) :setup *zip-setup*)

(define-test prop-ffi
  :parent lisptex-lualibs-suite
  ;; ffi reads whatever address a program gives it.
  (with-bench ()
    (let ((*crashes* 0))
      (true (check-calls (gen-ffi-steps) (lambda (calls) (lua-steps calls :setup *ffi-setup*))))
      (format t "~&ffi: ~D cases crash texlua~%" *crashes*)
      (true (< *crashes* (/ *trials* 5))))))
