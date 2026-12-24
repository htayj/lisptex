(in-package :lisptex.pdfbackend.tests)

;;; Virtual fonts defined in Lua, whose packets use every command. Both sides run the same Lua text:
;;; ours goes through lisptex-fontlib, with an img library that has only img.new.
;;;
;;; A case is (settings images first second items). IMAGES are lists (source . fields) with the
;;; fields of img.new as a plist. FIRST and SECOND are lists of characters, each a list of Lua texts
;;; with commands, for the codes from 65 on in fonts 7 and 8. The packets of font 8 may use font 7.

(defvar *vf-table*)
(defvar *rule-text* nil "What the process_rule callback writes, if there is one.")

(defclass vf-run-host (pdf-run-host)
  ((used :initform '() :accessor used-fonts :documentation "Latest first.")))

(defmethod shipout:font-used ((host vf-run-host) font) (push font (used-fonts host)))

(defmethod backend:tokens-octets ((host vf-run-host) (tokens vector))
  "Nodes made in Lua hold tokens, which are all characters here."
  (map 'vector (lambda (item) (if (> item 255) (tokens:token-chr item) item)) (call-next-method)))

(defmethod shipout:run-packet-lua ((host vf-run-host) function font char)
  (handler-case (fontlib:call-packet-function *vf-table* function font char)
    (lua:lua-condition (condition)
      (error 'shipout:shipout-error :kind "lua" :message (princ-to-string condition)))))

(defmethod backend:draw-user-rule ((host vf-run-host))
  (when *rule-text*
    (lambda (rule width height)
      (declare (ignore rule width height))
      (backend:print-to-page (backend:host-backend host) (st::host-shipper host)
                             (format nil "~a~%" *rule-text*) :direct))))

(defstruct (lua-image (:constructor make-lua-image (fields)))
  "What img.new returned. LuaTeX reads the parameters it needs from the document at that point."
  fields
  image)

(defmethod backend:packet-image ((host vf-run-host) reference)
  (let ((state (fontlib:font-table-state *vf-table*)))
    (lua:lua-push-raw-ref state reference)
    (let ((made (lua:lua-check-userdata state -1 "image.meta")))
      (lua:lua-pop state 1)
      (or (lua-image-image made)
          (setf (lua-image-image made)
                (apply #'image:new-image (backend::images-context (backend:host-backend host))
                       (lua-image-fields made)))))))

(defparameter *image-fields* '(:filename :width :height :depth :transform :page :pagebox :attr))

(defun open-image-library (state)
  (lua:lua-register-metatable state "image.meta")
  (lua:lua-new-table state)
  (lua:lua-push-function
   state
   (lambda (state)
     (let ((fields (loop for name in *image-fields*
                         do (lua:lua-get-field state 1 (string-downcase name))
                         unless (lua:lua-nil-p state -1)
                           append (list name (if (lua:lua-integer-p state -1)
                                                 (lua:lua-to-integer state -1)
                                                 (lua:lua-to-string state -1)))
                         do (lua:lua-pop state 1))))
       (lua:lua-push-userdata state (make-lua-image fields) "image.meta")
       1)))
  (lua:lua-set-field state -2 "new")
  (lua:lua-set-global state "img"))

;;; The Lua text of a case

;;; vf.image wants a reference in Lua's registry, which nothing tells. The first that works is that of
;;; the first image command, which is in character 64 of font 7.

(defparameter *vf-lua* "
local made = {}
function image(i) made[i] = made[i] or img.new(images_of_case[i]) return made[i] end
function place_image()
  for i = 1, 5000 do if pcall(vf.image, i) then return end end
  error('no image')
end
")

(defun vf-image-name (index source)
  (format nil "packet~d.~a" index (second (assoc (first source) *image-kinds*))))

(defun lua-literal (value) (if (stringp value) (format nil "'~a'" value) (princ-to-string value)))

(defun images-lua (images)
  (format nil "images_of_case = {~{ {~{~(~a~)=~a, ~}},~} }~%"
          (loop for (source . fields) in images for i from 1
                collect (loop for (name value) on (list* :filename (vf-image-name i source) fields)
                                by #'cddr
                              append (list name (lua-literal value))))))

(defun node-command (box)
  "The command for the box tree BOX."
  (format nil "{'node', M(~a)}"
          (string-right-trim '(#\Newline)
                             (st::box-source
                              (first (st::realize (pack:make-packer :fonts (st::metrics)) box))))))

(defun virtual-font-lua (name size fonts characters &optional (first-code 65))
  (format nil "{ name = '~a', type = 'virtual', size = ~d, designsize = ~:*~d, parameters = {}, ~
               fonts = {~{ { id = ~d },~} }, characters = {~{~%[~d] = { width = ~d, height = 400000, ~
               depth = 100000, commands = {~{ ~a,~} } },~} } }"
          name size fonts
          (loop for commands in characters for code from first-code
                append (list code (* 1000 (+ 200 code)) commands))))

;;; Running it

(defun call-with-vf-fonts (images fonts-lua function)
  "Call FUNCTION with fonts from 7 on defined by the table constructors FONTS-LUA."
  (let* ((state (lua:make-lua-state))
         (library (nodelib:open-node-library state :first-number 1000 :hooks '(:warning identity)))
         (table (make-instance 'fontlib:font-table :node-library library))
         (prelude (concatenate 'string *vf-lua* (images-lua images)))
         (shipper nil))
    (unwind-protect
         (progn
           (fontlib:open-font-library table state)
           (fontlib:open-vf-library table state (lambda () shipper))
           (open-image-library state)
           (loop for font in (st::loaded-fonts) do (fontlib:allocate-font table))
           (lua:lua-eval state (concatenate 'string
                                            "callback = { register = function() end } pdf = {} "
                                            *lua-builders* *marker-lua* prelude))
           (loop for text in fonts-lua for number from 7
                 do (lua:lua-eval state (format nil "assert(font.define(~a) == ~d)" text number)))
           (let ((*vf-table* table)
                 (*host-class* 'vf-run-host)
                 (*host-made* (lambda (host) (setf shipper (st::host-shipper host))))
                 (*extra-lua* prelude)
                 (*extra-fonts*
                   (loop for text in fonts-lua for number from 7
                         collect (list number (fontlib:find-texfont table number)
                                       (fontlib:font-details table number) text)))
                 (*extra-images* (loop for (source) in images for i from 1
                                       collect (cons (vf-image-name i source) source))))
             (funcall function)))
      (nodelib:close-node-library library)
      (lua:close-lua-state state))))

(defun vf-case-difference (case)
  (destructuring-bind (settings images first second items) case
    (let ((difference
            (call-with-vf-fonts
             images
             ;; The names make these fonts share the objects of fonts 1 and 2.
             (list (virtual-font-lua "cmr10" 655360 '(1 2 5)
                                     (cons (if images '("{'image', image(1)}") '("{'push'}, {'pop'}"))
                                           first)
                                     64)
                   (virtual-font-lua "cmti10" 500000 '(3 7 2) second))
             (lambda () (run-difference (list settings '() (pdf-page items)
                                              (pdf-page (reverse items))))))))
      (when difference (list :case case :difference difference)))))

;;; Generators

(defun random-offset () (if (chance 0.1) 0 (between -400000 700000)))

(defun random-packet-text ()
  "Never empty: LuaTeX reserves no room for the length of an empty literal and writes over the end of
the packet."
  (pick "% x" "1 0 0 rg" "0.5 g" "0 0 10 10 re S"))

(defun random-vf-text () (pick "% x" "1 0 0 rg" "0.5 g" "0 0 10 10 re S" ""))

(defun random-vf-special ()
  (pick "pdf: % x" "pdf:page: % x" "pdf:direct: % x" "PDF:raw: % x" "pdf:text: % x"
        "pdf:origin: % x" "src: x" "other" "pdf:"))

(defun random-statement (images)
  "A statement for a lua command."
  (case (random 11)
    ((0 1) (format nil "vf.char(~d)" (between 97 122)))
    (2 (format nil "vf.right(~d)" (random-offset)))
    (3 (format nil "vf.down(~d)" (random-offset)))
    (4 (format nil "vf.rule(~d, ~d)" (random-offset) (random-offset)))
    (5 (format nil "vf.push() vf.right(~d) vf.char(98) vf.pop()" (random-offset)))
    (6 (format nil "vf.fontid(~d)" (between 1 3)))
    (7 (format nil "vf.special('~a')" (random-vf-special)))
    ((8 9) (format nil "vf.pdf(~@['~a', ~]'~a')"
                   (pick nil "origin" "page" "direct" "raw" "text") (random-vf-text)))
    (10 (if images "place_image()" "vf.nop()"))))

(defun random-node-command ()
  (node-command
   (list :box :h (st::random-direction) 0 0
         (loop repeat (between 0 4)
               collect (case (random 6)
                         ((0 1) (list :glyph (between 1 4) (between 97 122) 0 0 0))
                         (2 (plain-rule (st::random-rule :h)))
                         (3 (list :kern (random-offset) 0))
                         (4 (marker "literal" (random-mode) (random-vf-text)))
                         (5 (marker "color" 0 (between 0 3) (random-color))))))))

(defun random-vf-command (code images)
  "The text of a command, or of some that belong together, for the character CODE."
  (case (random 18)
    ((0 1 2) (format nil "{'char', ~d}" (between 65 90)))
    (3 (format nil "{'font', ~d}" (between 1 3)))
    (4 (if (chance 0.3)
           (format nil "{'slot', 0, ~d}" code)
           (format nil "{'slot', ~d, ~d}" (between 1 3) (between 65 70))))
    (5 (format nil "{'right', ~d}" (random-offset)))
    (6 (format nil "{'down', ~d}" (random-offset)))
    (7 (format nil "{'rule', ~d, ~d}" (random-offset) (random-offset)))
    (8 (format nil "{'push'}, ~a, {'pop'}" (random-vf-command code images)))
    (9 (format nil "{'special', '~a'}" (random-vf-special)))
    (10 (format nil "{'pdf', '~a'}" (random-packet-text)))
    (11 (format nil "{'pdf', '~a', '~a'}" (pick "origin" "page" "direct" "raw" "text" "zork")
                (random-packet-text)))
    (12 (format nil "{'pdf', 'mode', '~a'}"
                (pick "origin" "page" "direct" "raw" "text" "font" "zork")))
    (13 (pick "{'nop'}" "{'comment', 'x'}" "{'scale', 1.5}" "{'scale', 1}"))
    (14 (random-node-command))
    ((15 16) (if images
                 (format nil "{'image', image(~d)}" (between 1 (length images)))
                 "{'nop'}"))
    (17 (format nil "{'lua', function(f, c) vf.fontid(~d) ~{~a ~}end}" (between 1 2)
                (loop repeat (between 0 4) collect (random-statement images))))))

(defun random-vf-image (settings)
  (let ((source (random-image-source (getf settings :minor-version 0))))
    (append (list source :page (between 1 (page-count source)))
            (loop for name in '(:width :height :depth)
                  when (chance 0.4) append (list name (between 100000 3000000)))
            (when (chance 0.5) (list :transform (between 0 7)))
            (when (chance 0.2) (list :attr "/Interpolate true")))))

(defun random-vf-case ()
  (let* ((settings (random-settings))
         (images (loop repeat (random 4) collect (random-vf-image settings))))
    (flet ((characters ()
             (loop for code from 65 to 70
                   collect (loop repeat (between 1 6) collect (random-vf-command code images)))))
      (list settings images (characters) (characters)
            (loop repeat (between 1 3)
                  collect (list :box :h (st::random-direction) 0 0
                                (loop repeat (between 1 4)
                                      collect (list :glyph (pick 1 7 7 8 8) (between 65 70) 0 0
                                                    (if (chance 0.7)
                                                        0
                                                        (between -50000 50000))))))))))

(defun simpler-vf-case (case)
  "Images are known by position and stay."
  (destructuring-bind (settings images first second items) case
    (flet ((simpler (characters) (simpler-elements characters #'shorter-lists)))
      (append (loop for fewer in (shorter-lists items)
                    when fewer collect (list settings images first second fewer))
              (loop for fewer in (simpler-elements items #'st::simpler-item)
                    collect (list settings images first second fewer))
              (loop for fewer in (simpler first) collect (list settings images fewer second items))
              (loop for fewer in (simpler second) collect (list settings images first fewer items))
              (loop for fewer in (without-settings settings)
                    collect (list fewer images first second items))))))

(p:define-test random-virtual-fonts-make-the-same-files
  (let ((*files-compared* 0) (runs (st::trials "LISPTEX_PDFBACKEND_VF_RUNS" "25")))
    (loop with lisptex.nodes.tests::*shrink-seconds* = 30
          repeat runs
          do (agrees (lambda (cases)
                       (loop for case in cases
                             never (let ((difference (vf-case-difference case)))
                                     (when difference (setf *difference* difference)))))
                     (make-instance 'batch-generator :make #'random-vf-case
                                                     :simplify #'simpler-vf-case :size 1)))
    (format t "~&~d files of ~d virtual fonts compared~%" *files-compared* runs)
    (p:true (> *files-compared* (floor runs 2)))))

;;; One command after the other

(defparameter *sample-images*
  (list (list (cons :png (it::make-deterministic-png-spec :width 5 :height 4)))
        (list (cons :png (it::make-deterministic-png-spec :width 6 :height 3 :color-type 6))
              :width 900000)
        (list '(:pdf :pages ((:media (0 0 200 100)) (:media (0 0 100 50)))) :page 2 :transform 5
              :height 700000)))

(defun sample-vf-difference (commands &optional (images *sample-images*))
  (vf-case-difference
   (list '(:compress-level 0 :minor-version 7) images
         (list (list "{'char', 72}" commands "{'char', 73}")) (list (list "{'slot', 2, 65}" commands))
         '((:glyph 7 65 0 0 0) (:glyph 1 66 0 0 0) (:glyph 8 65 0 0 30000)))))

(p:define-test each-packet-command-is-that-of-luatex
  (let ((*files-compared* 0))
    (dolist (commands
             (append
              (loop for i from 1 to 3
                    collect (format nil "{'image', image(~d)}" i)
                    collect (format nil "{'right', 90000}, {'down', -70000}, {'image', image(~d)}, ~
                                         {'image', image(~:*~d)}" i))
              (loop for mode in '("origin" "page" "direct" "raw" "text")
                    collect (format nil "{'pdf', '~a', '% x'}, {'down', 1000}" mode)
                    collect (format nil "{'pdf', 'mode', '~a'}, {'down', 1000}" mode)
                    collect (format nil "{'lua', function() vf.fontid(1) vf.pdf('~a', '% x') ~
                                         vf.down(1000) vf.char(74) end}" mode))
              (list "{'pdf', 'mode', 'font'}" "{'pdf', '% x'}" "{'special', 'pdf: % x'}"
                    "{'special', 'x'}" "{'scale', 2}" "{'scale', 1}, {'push'}, {'scale', 3}, {'pop'}"
                    "{'nop'}, {'comment'}" "{'rule', 200000, 300000}"
                    "{'push'}, {'right', 5000}, {'char', 74}, {'pop'}" "{'slot', 0, 65}"
                    (node-command '(:box :h 0 0 0 ((:glyph 2 74 0 0 0) (:rule 300000 200000 0
                                                                        -1 0 0 0)))))))
      (p:is equal nil (sample-vf-difference commands) "~a" commands))
    (dolist (image *sample-images*)
      (p:is equal nil (sample-vf-difference "{'lua', function() vf.right(90000) place_image() end}"
                                            (list image))))
    (p:is = 35 *files-compared*)))

;;; After raw and text literals the next character needs a new position that only a move off the line
;;; gives. LuaTeX stops with "char (array) mode expected in place_glyph".

(p:define-test packet-commands-that-end-the-run
  (loop for commands in '("{'pop'}" "{'pdf', 'font', '% x'}" "{'pdf', 'raw', '% x'}"
                          "{'pdf', 'mode', 'raw'}" "{'pdf', 'mode', 'text'}"
                          "{'lua', function() vf.fontid(1) vf.pdf('raw', '% x') vf.char(74) end}")
        do (let ((*files-compared* 0))
             (p:is equal nil (sample-vf-difference commands) "~a" commands)
             (p:is = 0 *files-compared*))))

(p:define-test rules-in-packets-do-not-reach-process-rule
  (flet ((box (subtype) `(:box :h 0 0 0 ((:rule 300000 200000 0 -1 ,subtype 0 0)))))
    (let ((*files-compared* 0) (*rule-text* "% rule"))
      (loop for subtype in '(4 5 8)
            do (p:is equal nil
                     (call-with-vf-fonts
                      '()
                      (list (format nil "(function() callback.register('process_rule', ~
                                         function() pdf.print('direct', '~a\\n') end) return ~a end)()"
                                    *rule-text*
                                    (virtual-font-lua "cmr10" 655360 '(1)
                                                      (list (list (node-command (box subtype)))))))
                      (lambda ()
                        (run-difference
                         (list '() '() (pdf-page (list '(:glyph 7 65 0 0 0) (box subtype)))))))))
      (p:is = 3 *files-compared*))))

;;; The first use of a font

(defparameter *used-fonts-tex* "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 \\newlinechar=-1
\\directlua{tex.enableprimitives('',tex.extraprimitives()) dofile('used.lua')}
\\outputmode=1 ~:{\\font\\~*~a=~2:*~a at ~*~dsp ~}
\\directlua{define()}
~a
\\end
")

(defun used-fonts-of-luatex (fonts-lua steps)
  "The fonts that are used after each of STEPS, TeX texts."
  (with-scratch (directory)
    (write-octet-text
     (format nil "local out = io.open('used.txt', 'w')
function define() ~{assert(font.define(~a)) ~}end
function report()
  local used = {}
  for i = 1, font.max() do if font.getcopy(i).used then used[#used + 1] = i end end
  out:write('(', table.concat(used, ' '), ')\\n') out:flush()
end
function show(f, c)
  local n = node.new('glyph') n.font, n.char = f, c
  tex.box[0] = node.hpack(n) tex.shipout(0)
end
" fonts-lua)
     (merge-pathnames "used.lua" directory))
    (let ((terminal (st::execute (format nil *used-fonts-tex* st::*font-names*
                                         (format nil "~{~a\\directlua{report()}~%~}" steps))
                                 directory)))
     (with-open-file (s (merge-pathnames "used.txt" directory))
      (or (loop for used = (read s nil :end) until (eq used :end) collect used) terminal)))))

(p:define-test fonts-are-used-from-their-first-character-on
  (let* ((fonts (list (virtual-font-lua "cmr10" 655360 '(2 3)
                                        '(("{'char', 65}") ("{'slot', 2, 66}") ("{'slot', 0, 67}")
                                          ("{'rule', 9000, 9000}") ("{'font', 1}"))))))
    ;; Font 5 is virtual, its characters are those of font 6. The third character of font 7 is itself.
    (let ((steps '((:show 7 68) (:show 7 69) (:show 7 65) (:show 7 65) (:attributes 4 "/X 1")
                   (:show 7 66) (:show 5 65) (:number 1) (:show 1 65) (:show 7 67)
                   (:characters 4 "a"))))
      (p:is equal
            (used-fonts-of-luatex
             fonts
             (loop for (kind font argument) in steps
                   for name = (second (nth (1- font) st::*font-names*))
                   collect (ecase kind
                             (:show (format nil "\\directlua{show(~d,~d)}" font argument))
                             (:attributes (format nil "\\pdfextension fontattr \\~a{~a}" name argument))
                             (:characters
                              (format nil "\\pdfextension includechars \\~a{~a}" name argument))
                             (:number (format nil "\\immediate\\write16{\\pdffeedback fontobjnum \\~a}"
                                              name)))))
            (call-with-vf-fonts
             '() fonts
             (lambda ()
               (let* ((host (make-host '() '())) (shipper (st::host-shipper host))
                      (backend (backend:host-backend host))
                      (packer (pack:make-packer :fonts (shipout:host-metrics host))))
                 (loop for (kind font argument) in steps
                       do (ecase kind
                            (:show (shipout:ship-out
                                    shipper
                                    (first (st::realize
                                            packer `(:box :h 0 0 0 ((:glyph ,font ,argument 0 0 0)))))))
                            (:attributes (backend:set-font-attributes backend font argument))
                            (:characters (backend:include-characters
                                          backend font (map 'list #'char-code argument)))
                            (:number (backend:font-object-number backend font)))
                       collect (sort (copy-list (used-fonts host)) #'<)))))))))
