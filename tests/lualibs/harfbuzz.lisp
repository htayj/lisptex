(in-package #:lisptex.lualibs.tests)

;;; luaharfbuzz against luahbtex, which has to use the same version of HarfBuzz as we do.

(defparameter *luahbtex* '("luahbtex" "--luaonly"))

(defmacro with-harfbuzz-bench (() &body body)
  `(with-bench (:reference *luahbtex* :state-options '(:engine "luahbtex"))
     (clear-directory (bench-reference-directory *bench*))
     (clear-directory (bench-subject-directory *bench*))
     ,@body))

(defun font-list ()
  "Fonts of the dev shell, or those of LUALIBS_FONTS, separated by colons."
  (let ((given (uiop:getenvp "LUALIBS_FONTS"))
        (bundled (uiop:getenvp "LISPTEX_TEST_FONTS")))
    (cond (given (uiop:split-string given :separator '(#\:)))
          (bundled
           (append (list (kpse-path "lmroman10-regular.otf") (kpse-path "latinmodern-math.otf")
                         (kpse-path "Philokalia-Regular.otf"))
                   (mapcar #'uiop:native-namestring
                           (uiop:directory-files (uiop:ensure-directory-pathname bundled)))))
          (t (error "LISPTEX_TEST_FONTS is not set; run the tests in the dev shell")))))

(define-test harfbuzz-version
  :parent lisptex-lualibs-suite
  (with-harfbuzz-bench ()
    (let ((source "try(function() return luaharfbuzz.version(), luaharfbuzz.shapers() end)"))
      (is string= (reference-transcript source) (subject-transcript source)
          "The reference luahbtex and lualibs.so use different versions of HarfBuzz."))))

(defparameter *script-ranges*
  '((#x20 . #x7E) (#x41 . #x7A) (#xA0 . #x17F) (#x300 . #x345) (#x391 . #x3CE) (#x410 . #x45F)
    (#x5D0 . #x5EA) (#x621 . #x64A) (#x621 . #x64A) (#x64B . #x652) (#x671 . #x6D3)
    (#x905 . #x94D) (#x905 . #x94D) (#x2010 . #x2027) (#x200B . #x200F) (#x3041 . #x3096)
    (#x4E00 . #x4E80) (#xAC00 . #xAC80) (#x1100 . #x1175) (#x2200 . #x22FF) (#xFE00 . #xFE0F)
    (#x1F1E6 . #x1F1FF) (#x1D400 . #x1D4A0)))

(defun utf8-text (codes)
  (octet-string (sb-ext:string-to-octets (map 'string #'code-char codes) :external-format :utf-8)))

(defun gen-run-codes ()
  "Characters of one script, now and then with a ligature or a mark sequence."
  (generator
   (or (map (lambda (range offsets)
              (destructuring-bind (low . high) (nth range *script-ranges*)
                (mapcar (lambda (offset) (+ low (mod offset (- high low -1)))) offsets)))
            (integer 0 (1- (length *script-ranges*)))
            (list (integer 0 300) :min-length 1 :max-length 8))
       (map (lambda (text) (map 'list #'char-code text))
            (pick "ffi" "AVA fl" "1/2" "a b" "الله" "लक्ष्मी" "क्षत्रिय" "محمد" "لا" "é" "नि" "र्क")))))

(defun gen-feature ()
  (generator (map (lambda (sign tag range) (concatenate 'string sign tag range))
                  (pick "" "+" "-")
                  (pick "liga" "kern" "smcp" "onum" "frac" "calt" "init" "medi" "fina" "isol" "rlig"
                        "dlig" "ss01" "mark" "mkmk" "ccmp" "zero" "vert" "salt" "half" "zork")
                  (pick "" "" "[2:4]" "[:3]" "[1]" "=0" "=2" "[3:]=1" "[" " x"))))

(defun gen-shaping ()
  "A list of runs and the settings they are shaped with."
  (generator
   (tuple (integer 0 1000)
          (list (gen-run-codes) :min-length 1 :max-length 3)
          (pick "nil" "nil" "'ltr'" "'rtl'" "'ttb'" "'btt'" "'invalid'")
          (pick "nil" "nil" "'latn'" "'arab'" "'deva'" "'hebr'" "'hang'" "'zork'")
          (pick "nil" "'en'" "'ar'" "'ur'" "'tr'" "'hi'" "'x-hbot-41424344'" "'ro'")
          (list (gen-feature) :max-length 4)
          (list (pick "cluster = 1" "cluster = 2" "cluster = 3" "flags = 1" "flags = 3" "flags = 4"
                      "flags = 8" "flags = 16" "invisible = 3" "replacement = 0x3F" "scale = 1000"
                      "scale = 12345" "codepoints = true" "shapers = {'ot'}" "shapers = {'fallback'}"
                      "shapers = {'zork'}" "offset = 2" "reverse = true" "variation = 'wght=650'"
                      "instance = 2" "names = true")
                :max-length 3))))

(defun render-shaping (fonts)
  (lambda (case)
    (destructuring-bind (font runs direction script language features settings) case
      (format nil "try(function() return dofile(~A).shape(~A, ~A,~%  ~
                   { direction = ~A, script = ~A, language = ~A, features = {~{~A~^, ~}}~{, ~A~} }) end)"
              (lua-string-literal (source-file "harfbuzz.lua"))
              (lua-string-literal (nth (mod font (length fonts)) fonts))
              (lua-string-literal (utf8-text (apply #'append runs)))
              direction script language (mapcar #'lua-string-literal features) settings))))

(define-test prop-harfbuzz-shaping
  :parent lisptex-lualibs-suite
  (let ((fonts (font-list)))
    (is eq nil (remove-if #'uiop:file-exists-p fonts :key #'uiop:parse-native-namestring))
    (with-harfbuzz-bench ()
      (true (check-calls (gen-shaping) (render-shaping fonts))))))

(define-test harfbuzz-faces
  :parent lisptex-lualibs-suite
  (with-harfbuzz-bench ()
    (dolist (font (font-list))
      (let ((source (format nil "try(function() return dofile(~A).face(~A) end)"
                            (lua-string-literal (source-file "harfbuzz.lua"))
                            (lua-string-literal font))))
        (multiple-value-bind (same reference subject) (compare-source source)
          (true same "~A" font)
          (unless same (report-divergence source reference subject)))))))

(defun gen-harfbuzz-api-steps ()
  (let ((tag (pick "latn" "ab" "" "arab" "toolong" '(:table) :none)))
    (gen-steps
     (gen-call "text" (gen-call "hb.Tag.new" tag)) (gen-call "text" (gen-call "hb.Script.new" tag))
     (gen-call "text" (gen-call "hb.Language.new" (pick "en" "de_CH" "x" "" '(:table) :none)))
     (gen-call "directions" (pick "ltr" "RTL" "t" "b" "zork" "" '(:table) :none))
     (gen-call "feature" (gen-feature) (pick "tag" "value" "start" "_end" "end" "zork" 1)
               (gen-one-of (gen-junk) (gen-call "hb.Tag.new" "kern")))
     (gen-call "variation" (pick "wght=650" "wght" "slnt=-3.5" "" "=" '(:table))
               (pick "tag" "value" "zork") (gen-one-of (gen-junk) (gen-call "hb.Tag.new" "wdth")))
     (gen-call "buffer:add_utf8" (gen-junk) (gen-junk) (gen-junk))
     (gen-call "buffer:add_codepoints" (generator (or (gen-junk) (pick '(:table 65 66 #x10FFFF)
                                                                      '(:table "x") '(:table -1))))
               (pick :none 0 1) (pick :none 1 -1))
     (gen-call "buffer:add" (gen-junk) (gen-junk)) (gen-call "buffer:get_length")
     (gen-call "buffer:set_flags" (gen-junk)) (gen-call "buffer:get_flags")
     (gen-call "buffer:set_cluster_level" (pick 0 1 2 3 '(:table))) (gen-call "buffer:get_cluster_level")
     (gen-call "buffer:set_direction" (gen-junk)) (gen-call "buffer:set_script" (gen-junk))
     (gen-call "buffer:set_invisible_glyph" (gen-junk)) (gen-call "buffer:get_invisible_glyph")
     (gen-call "buffer:set_replacement_codepoint" (gen-junk)) (gen-call "buffer:get_replacement_codepoint")
     (gen-call "buffer:pre_allocate" (gen-small)) (gen-call "buffer:reset") (gen-call "buffer:reverse")
     (gen-call "buffer:clear_contents") (gen-call "buffer:guess_segment_properties")
     (gen-call "buffer:get_glyphs") (gen-call "hb.Face.new" (pick "/no/such/font" '(:table) :none))
     (gen-call "hb.Blob.new" (pick '(:table) :none)) (gen-call "blob" (gen-bytes))
     (gen-call "hb.Font.new" (gen-junk)) (gen-call "hb.shape_full" (gen-junk) (gen-junk))
     (gen-call "hb.unicode.script" (gen-one-of (gen-integer 0 1000) (gen-junk))))))

(defparameter *harfbuzz-api-setup*
  "hb = luaharfbuzz
buffer = hb.Buffer.new()
function text(v) return type(v), v and tostring(v) end
function directions(name)
  local d = hb.Direction.new(name)
  return tostring(d), d:is_valid(), d:is_horizontal(), d:is_vertical(), d:is_forward(),
         d:is_backward(), d == hb.Direction.new('ltr')
end
function feature(s, key, value)
  local f = hb.Feature.new(s)
  if not f then return nil end
  local before = f[key]
  f[key] = value
  return tostring(before), tostring(f), tostring(f[key])
end
variation = function(s, key, value)
  local v = hb.Variation.new(s)
  if not v then return nil end
  local before = v[key]
  v[key] = value
  return tostring(before), tostring(v), tostring(v[key])
end
function blob(s)
  local b = hb.Blob.new(s)
  return b:get_length(), b:get_data(), hb.Face.new_from_blob(b)
end")

(define-test prop-harfbuzz-api
  :parent lisptex-lualibs-suite
  (with-harfbuzz-bench ()
    (with-crashes-allowed ("luaharfbuzz functions")
      (true (check-calls (gen-harfbuzz-api-steps)
                         (lambda (calls) (lua-steps calls :setup *harfbuzz-api-setup*)))))))
