(in-package #:lisptex.engine)

;;; The node library in the engine's Lua state, and the callbacks that receive node lists
;;; (luanode.c and the call sites in texlang.c, luafont.c, texnodes.c, packaging.c).

(defparameter *group-code-names*
  #("" "simple" "hbox" "adjusted_hbox" "vbox" "vtop" "align" "no_align" "output" "math" "disc"
    "insert" "vcenter" "math_choice" "semi_simple" "math_shift" "math_left" "local_box"
    "split_off" "split_keep" "preamble" "align_set" "fin_row"))

(defparameter *local-par-mode-names* #("new_graf" "local_box" "hmode_par" "penalty" "math"))
(defparameter *direction-names* #("TLT" "TRT" "LTL" "RTT"))

(defun push-node-value (state node)
  (nl:push-node node-library state node))

(defun lua-node-value (value)
  "The node behind a node userdata that arrived as a Lisp value, or NIL."
  (cond ((nd:node-p value) value)
        ((and node-library (cffi:pointerp value) (not (cffi:null-pointer-p value)))
         (ignore-errors (nl:numbered-node node-library (cffi:mem-ref value :int32))))
        (t nil)))

(defun node-token (node)
  "The token that stands for NODE in what Lua printed."
  (i32-token +node-cmd+ (nl:node-number node-library node)))

(defun stack-node (state index)
  (and (lua:lua-userdata-p state index)
       (ignore-errors (nl:node-argument node-library state index))))

(defun call-list-callback (name tag push-arguments result-count reader)
  "Call the callback NAME. PUSH-ARGUMENTS pushes its arguments and returns their number; READER
sees the results on the stack. Returns true and what READER returned if the call succeeded."
  (let* ((state lua-state)
         (top (lua:lua-get-top state)))
    (unwind-protect
         (progn
           (lua:lua-push-ref state lua-callbacks)
           (lua:lua-get-field state -1 name)
           (when (eq (lua:lua-type state -1) :function)
             (incf callback-count)
             (let ((count (funcall push-arguments state)))
               (incf lua-active)
               (let ((status (lua::%lua-pcall (lua:lua-state-ptr state) count result-count 0)))
                 (decf lua-active)
                 (resume-pending-exit)
                 (cond ((/= status lua:+lua-ok+)
                        (when tag
                          (normal-warning
                           (string-right-trim '(#\Newline) tag)
                           (format nil "error: ~A~:[~;~%~]"
                                   (if (eq (lua:lua-type state -1) :string)
                                       (octets-string (lua:lua-to-bytes state -1))
                                       "")
                                   (char= #\Newline (char tag (1- (length tag))))))
                          (lua:lua-set-top state top))
                        (luatex-error (/= status lua:+lua-errrun+))
                        nil)
                       (t (values t (funcall reader state))))))))
      (when (lua:lua-state-open-p state)
        (lua:lua-set-top state top)))))

(defun list-callback (name)
  "NIL, :DISABLED or a function of the head and tail for the hyphenate, ligaturing and kerning
callbacks."
  (case (callback-defined name)
    ((nil) nil)
    (:function
     (lambda (head tail)
       (call-list-callback name nil
                           (lambda (state)
                             (push-node-value state head)
                             (push-node-value state tail)
                             2)
                           0 (constantly nil))))
    (t :disabled)))

(defun fix-list (head)
  (if (and node-library (plusp (nl:library-fix-node-lists node-library)))
      (nd:fix-node-list head)
      (nd:tail-of-list head)))

(defun run-node-filter (name context head tail)
  "lua_node_filter: the pre_linebreak_filter and post_linebreak_filter callbacks on the list
after HEAD. Returns the new tail."
  (let ((start (and head (nd:node-next head))))
    (when (and start (callback-function-p name))
      (setf (nd:node-prev start) nil)
      (multiple-value-bind (ok result)
          (call-list-callback
           name (format nil "node filter~%")
           (lambda (state)
             (push-node-value state start)
             (lua:lua-push-string state (svref *group-code-names* context))
             2)
           1
           (lambda (state)
             (cond ((lua:lua-boolean-p state -1)
                    (if (lua:lua-to-boolean state -1) :keep :drop))
                   (t (list (stack-node state -1))))))
        (when ok
          (cond ((eq result :drop)
                 (nd:flush-node-list start)
                 (setf (nd:node-next head) nil))
                ((consp result)
                 (try-couple-nodes head (first result))))
          (let ((first (nd:node-next head)))
            (setf tail (if first (fix-list first) head))))))
    tail))

(defun run-linebreak-callback (display temp-head)
  "lua_linebreak_callback: true if the callback returned a list, now linked after the current
tail."
  (let ((start (nd:node-next temp-head)))
    (and start
         (multiple-value-bind (ok result)
             (call-list-callback
              "linebreak_filter" "linebreak"
              (lambda (state)
                (setf (nd:node-prev start) nil)
                (push-node-value state start)
                (lua:lua-push-boolean state (and display t))
                2)
              1
              (lambda (state)
                (and (lua:lua-userdata-p state -1)
                     (list (stack-node state -1)))))
           (when (and ok result)
             (try-couple-nodes cur-tail (first result))
             t)))))

(defun run-append-to-vlist (box location previous-depth)
  "lua_appendtovlist_callback. Returns true if the callback took over, the list to append and
the new \\prevdepth or NIL."
  (if (and box (callback-function-p "append_to_vlist_filter"))
      (multiple-value-bind (ok result)
          (call-list-callback
           "append_to_vlist_filter" "append to vlist"
           (lambda (state)
             (push-node-value state box)
             (lua:lua-push-string state location)
             (lua:lua-push-integer state previous-depth)
             (lua:lua-push-boolean state (and (mirrored-box-p box) t))
             4)
           2
           (lambda (state)
             (list (cond ((lua:lua-userdata-p state -2) (stack-node state -2))
                         ((eq (lua:lua-type state -2) :nil) nil)
                         (t (normal-warning "append to vlist" "error: node or nil expected")
                            nil))
                   (and (eq (lua:lua-type state -1) :number)
                        (let ((n (lua:lua-to-number state -1)))
                          (i32 (floor (+ n 1/2))))))))
        (if ok
            (values t (first result) (second result))
            (values nil nil nil)))
      (values nil nil nil)))

(defun push-pack-arguments (state list group size pack-mode direction attributes)
  (push-node-value state list)
  (lua:lua-push-string state (if (stringp group) group (svref *group-code-names* group)))
  (lua:lua-push-integer state size)
  (lua:lua-push-string state (ecase pack-mode
                               (:exactly "exactly") (:additional "additional")
                               (:cal-expand-ratio "cal_expand_ratio")
                               (:subst-ex-font "subst_ex_font")))
  (list direction attributes))

(defun push-direction-and-attributes (state direction attributes)
  (if (and direction (>= direction 0))
      (lua:lua-push-string state (svref *direction-names* direction))
      (lua:lua-push-nil state))
  (if attributes
      (push-node-value state attributes)
      (lua:lua-push-nil state)))

(defun read-filtered-list (list)
  (lambda (state)
    (cond ((lua:lua-boolean-p state -1)
           (if (lua:lua-to-boolean state -1) :keep :drop))
          (t (let ((result (stack-node state -1)))
               (when result (fix-list result))
               (list result list))))))

(defun run-hpack-filter (list size pack-mode group direction attributes)
  "lua_hpack_filter"
  (if (and list (callback-function-p "hpack_filter"))
      (progn
        (setf (nd:node-prev list) nil)
        (multiple-value-bind (ok result)
            (call-list-callback
             "hpack_filter" (format nil "hpack filter~%")
             (lambda (state)
               (push-pack-arguments state list group size pack-mode direction attributes)
               (push-direction-and-attributes state direction attributes)
               6)
             1 (read-filtered-list list))
          (cond ((not ok) list)
                ((eq result :keep) list)
                ((eq result :drop) (nd:flush-node-list list) nil)
                (t (first result)))))
      list))

(defun pack-filter-hook (name tag vertical)
  (lambda (list group size pack-mode &rest more)
    (let* ((max-depth (and vertical (first more)))
           (direction (if vertical (second more) (first more)))
           (attributes (if vertical (third more) (second more))))
      (multiple-value-bind (ok result)
          (call-list-callback
           name tag
           (lambda (state)
             (push-pack-arguments state list group size pack-mode direction attributes)
             (when vertical (lua:lua-push-integer state max-depth))
             (push-direction-and-attributes state direction attributes)
             (if vertical 7 6))
           1 (read-filtered-list list))
        (cond ((not ok) t)
              ((eq result :keep) t)
              ((eq result :drop) nil)
              (t (first result)))))))

(defun quality-hook (name results)
  (lambda (kind amount box first-line line)
    (multiple-value-bind (ok result)
        (call-list-callback
         name nil
         (lambda (state)
           (lua:lua-push-string state (string-downcase (symbol-name kind)))
           (lua:lua-push-integer state amount)
           (push-node-value state box)
           (lua:lua-push-integer state first-line)
           (lua:lua-push-integer state line)
           5)
         results
         (lambda (state)
           (and (plusp results) (stack-node state -1))))
      (and ok result))))

(defun refresh-packer-hooks (p)
  (flet ((hook (name make)
           (case (callback-defined name)
             ((nil) nil)
             (:function (funcall make))
             (t :disabled))))
    (setf (pk:packer-hpack-filter p)
          (hook "hpack_filter" (lambda () (pack-filter-hook "hpack_filter" (format nil "hpack filter~%") nil)))
          (pk:packer-vpack-filter p)
          (hook "vpack_filter" (lambda () (pack-filter-hook "vpack_filter" "vpack filter" t)))
          (pk:packer-pre-output-filter p)
          (hook "pre_output_filter"
                (lambda () (pack-filter-hook "pre_output_filter" "vpack filter" t)))
          (pk:packer-hpack-quality p)
          (hook "hpack_quality" (lambda () (quality-hook "hpack_quality" 1)))
          (pk:packer-vpack-quality p)
          (hook "vpack_quality" (lambda () (quality-hook "vpack_quality" 0))))))

(defun run-insert-local-par (node kind)
  (when (callback-function-p "insert_local_par")
    (call-list-callback "insert_local_par" nil
                        (lambda (state)
                          (push-node-value state node)
                          (lua:lua-push-string state (svref *local-par-mode-names* kind))
                          2)
                        0 (constantly nil))))

(defun run-new-graf-callback (list-mode indented)
  (if (callback-function-p "new_graf")
      (multiple-value-bind (ok results)
          (run-callback "new_graf" (list list-mode (if indented t :false)) "b")
        (if ok (first results) indented))
      indented))

(defun string-filter (name what)
  "lua_node_filter_s"
  (when (callback-function-p name)
    (call-list-callback name "node filter"
                        (lambda (state)
                          (lua:lua-push-string state what)
                          1)
                        0 (constantly nil))))

(defun page-filter (what)
  (string-filter "buildpage_filter" what))

;;; The library itself

(defun named-box-register (octets)
  (let* ((name (octets-to-name octets 0 (length octets)))
         (cs (if (zerop (length name))
                 +undefined-control-sequence+
                 (tb:lookup-cs eqtb name nil)))
         (cmd (eq-type cs)))
    (if (and (or (= cmd +char-given-cmd+) (= cmd +math-given-cmd+)) (integerp (equiv cs)))
        (equiv cs)
        -1)))

(defun set-box-register (register box globalp)
  (tb:assign eqtb (+ +box-base+ register) +box-ref-cmd+ box
             (or globalp (plusp (int-par +global-defs-code+))))
  nil)

(defun pop-tail-node ()
  (let ((tail cur-tail))
    (and (not (eq tail cur-head))
         (let ((previous (nd:node-prev tail)))
           (when (or (null previous) (not (eq (nd:node-next previous) tail)))
             (setf previous cur-head)
             (loop until (eq (nd:node-next previous) tail)
                   do (setf previous (nd:node-next previous))))
           (setf (nd:node-next previous) nil
                 (nd:node-prev tail) nil
                 cur-tail previous)
           tail))))

(defun guarded-function (function)
  "A raw Lua function that lets the end of the run pass through Lua."
  (lambda (state) (call-guarded function (list state))))

(defun lua-hyphenate (state)
  (let* ((head (or (stack-node state 1)
                   (normal-error "node lib"
                                 (format nil "lua <node> expected, not an object with type ~A"
                                         (string-downcase (symbol-name (lua:lua-type state 1)))))))
         (tail (or (stack-node state 2) (nd:tail-of-list head))))
    (sync-lc-codes)
    (with-shape-errors
      (sh:new-hyphenation (current-shaper) head tail))
    (push-node-value state head)
    (push-node-value state tail)
    (lua:lua-push-boolean state t)
    3))

(defun lua-number-list (state index)
  "The values of the table at INDEX in the order lua_next gives them; NIL for what is no number."
  (let ((values '()))
    (lua:lua-push-nil state)
    (loop while (lua:lua-next state index)
          do (push (and (eq (lua:lua-type state -1) :number) (lua:lua-to-integer state -1)) values)
             (lua:lua-pop state 1))
    (nreverse values)))

(defun lua-par-shape (state index)
  (let ((pairs '()))
    (lua:lua-push-nil state)
    (loop while (lua:lua-next state index)
          do (let ((indent 0) (width 0))
               (when (lua:lua-table-p state -1)
                 (lua:lua-raw-get-i state -1 1)
                 (when (eq (lua:lua-type state -1) :number)
                   (setf indent (floor (+ (lua:lua-to-number state -1) 1/2))))
                 (lua:lua-pop state 1)
                 (lua:lua-raw-get-i state -1 2)
                 (when (eq (lua:lua-type state -1) :number)
                   (setf width (floor (+ (lua:lua-to-number state -1) 1/2))))
                 (lua:lua-pop state 1))
               (push (cons indent width) pairs))
             (lua:lua-pop state 1))
    (and pairs (coerce (nreverse pairs) 'vector))))

(defun lua-linebreak (state)
  "tex.linebreak (tex_run_linebreak of ltexlib.c)"
  (let* ((head (or (stack-node state 1)
                   (normal-error "node lib"
                                 (format nil "lua <node> expected, not an object with type ~A"
                                         (string-downcase (symbol-name (lua:lua-type state 1)))))))
         (second (nd:node-next head))
         (direction (if (and second (= (nd:node-id second) nd:+local-par+))
                        (nd:local-par-direction second)
                        0))
         (final-par-glue (nd:tail-of-list head)))
    (push-nest)
    (unless (and (= (lua:lua-get-top state) 2) (lua:lua-table-p state 2))
      (lua:lua-new-table state))
    (let* ((table (lua:lua-get-top state))
           (par (line-break-parameters nil direction)))
      (macrolet ((with-field ((name) &body body)
                   `(progn (lua:lua-get-field state table ,name)
                           (prog1 (progn ,@body) (lua:lua-pop state 1))))
                 (integers (&rest pairs)
                   `(progn ,@(loop for (name accessor) on pairs by #'cddr
                                   collect `(with-field (,name)
                                              (when (eq (lua:lua-type state -1) :number)
                                                (setf (,accessor par)
                                                      (lua:lua-to-integer state -1)))))))
                 (dimensions (&rest pairs)
                   `(progn ,@(loop for (name accessor) on pairs by #'cddr
                                   collect `(with-field (,name)
                                              (when (eq (lua:lua-type state -1) :number)
                                                (setf (,accessor par)
                                                      (floor (+ (lua:lua-to-number state -1)
                                                                1/2))))))))
                 (penalties (name accessor list-accessor)
                   `(with-field (,name)
                      (case (lua:lua-type state -1)
                        (:number (setf (,accessor par) (lua:lua-to-integer state -1)
                                       (,list-accessor par) nil))
                        (:table (setf (,accessor par) 0
                                      (,list-accessor par)
                                      (let ((values (lua-number-list state (lua:lua-get-top state))))
                                        (and values
                                             (map 'vector (lambda (v) (or v 0)) values))))))))
                 (glue (name accessor)
                   `(with-field (,name)
                      (unless (eq (lua:lua-type state -1) :nil)
                        (setf (,accessor par)
                              (or (stack-node state -1)
                                  (normal-error
                                   "node lib"
                                   (format nil "lua <node> expected, not an object with type ~A"
                                           (string-downcase
                                            (symbol-name (lua:lua-type state -1)))))))))))
        (with-field ("pardir")
          (when (eq (lua:lua-type state -1) :string)
            (setf (lb:parameters-pardir par)
                  (or (position (octets-string (lua:lua-to-bytes state -1)) *direction-names*
                                :test #'string=)
                      0))))
        (with-field ("parshape")
          (when (lua:lua-table-p state -1)
            (setf (lb:parameters-par-shape par) (lua-par-shape state (lua:lua-get-top state)))))
        (integers "pretolerance" lb:parameters-pretolerance
                  "tracingparagraphs" lb:parameters-tracing-paragraphs
                  "tolerance" lb:parameters-tolerance
                  "looseness" lb:parameters-looseness
                  "adjustspacing" lb:parameters-adjust-spacing
                  "adjdemerits" lb:parameters-adj-demerits
                  "protrudechars" lb:parameters-protrude-chars
                  "linepenalty" lb:parameters-line-penalty
                  "lastlinefit" lb:parameters-last-line-fit
                  "doublehyphendemerits" lb:parameters-double-hyphen-demerits
                  "finalhyphendemerits" lb:parameters-final-hyphen-demerits
                  "hangafter" lb:parameters-hang-after
                  "brokenpenalty" lb:parameters-broken-penalty)
        (with-field ("interlinepenalty")
          (case (lua:lua-type state -1)
            (:number (setf (lb:parameters-inter-line-penalty par) (lua:lua-to-integer state -1)))
            (:table (setf (lb:parameters-inter-line-penalty par) 0))))
        (penalties "clubpenalty" lb:parameters-club-penalty lb:parameters-club-penalties)
        (penalties "widowpenalty" lb:parameters-widow-penalty lb:parameters-widow-penalties)
        (dimensions "emergencystretch" lb:parameters-emergency-stretch
                    "hangindent" lb:parameters-hang-indent
                    "hsize" lb:parameters-hsize)
        (glue "leftskip" lb:parameters-left-skip)
        (glue "rightskip" lb:parameters-right-skip))
      (setf (nd:node-prev head) nil)
      (current-packer)
      (let ((result (with-linebreak-errors
                      (lb:line-break head par (make-instance 'nest-builder)
                                     :final-par-glue final-par-glue))))
        (setf prev-graf (lb:result-prev-graf result))
        (push-node-value state (nd:node-next cur-head))
        (lua:lua-new-table state)
        (loop for (name value) in (list (list "demerits" (lb:result-demerits result))
                                        (list "looseness" (lb:result-looseness result))
                                        (list "prevdepth" prev-depth)
                                        (list "prevgraf" prev-graf))
              do (lua:lua-push-integer state value)
                 (lua:lua-set-field state -2 name))
        (pop-nest)
        2))))

(defun install-linebreak-function (state)
  "Give the tex library its linebreak function once both libraries are there."
  (when node-library
    (lua:lua-get-global state "tex")
    (when (lua:lua-table-p state -1)
      (lua:lua-push-function state (guarded-function #'lua-linebreak))
      (lua:lua-set-field state -2 "linebreak"))
    (lua:lua-pop state 1)))

(defun install-node-library (state libraries)
  (declare (ignore libraries))
  (let ((library (nl:open-node-library state :environment env :ini-version-p (and ini t))))
    (setf node-library library)
    (nl:wire-packer library #'current-packer)
    (nl:wire-shaper library (lambda () (sync-lc-codes) (current-shaper)))
    (nl:wire-interline-glue
     library
     (lambda ()
       (values (glue-spec-node (glue-par +baseline-skip-code+))
               (glue-spec-node (glue-par +line-skip-code+))
               (dimen-par +line-skip-limit-code+))))
    (setf (nl:library-hook library :get-box) #'box-reg
          (nl:library-hook library :set-box) #'set-box-register
          (nl:library-hook library :named-box) #'named-box-register
          (nl:library-hook library :append-node)
          (lambda (node)
            (tail-append node)
            (setf cur-tail (nd:tail-of-list node)))
          (nl:library-hook library :pop-tail) #'pop-tail-node
          (nl:library-hook library :fatal-error)
          (lambda (tag message) (call-guarded #'normal-error (list tag message)))
          (nl:library-hook library :warning)
          (lambda (tag message) (normal-warning tag message))
          (nl:library-hook library :mlist-to-hlist) #'lua-mlist-to-hlist
          (nl:library-hook library :family-font) #'lua-family-font
          (nl:library-hook library :make-extensible) #'lua-make-extensible)
    (setf lang-binding
          (lk:install-lang-library
           state
           :language-table languages
           :current-language (lambda () (language-object (int-par +language-code+)))
           :saving-hyph-codes (lambda () (plusp (int-par +saving-hyph-codes-code+)))))
    (lua:lua-get-global state "lang")
    (lua:lua-push-function state (guarded-function #'lua-hyphenate))
    (lua:lua-set-field state -2 "hyphenate")
    (lua:lua-pop state 1)
    (install-linebreak-function state)
    library))

(register-lua-library "node" 'install-node-library)

(defun close-node-library ()
  (when node-library
    (nl:close-node-library node-library)
    (setf node-library nil)))

(defparameter *font-function-frames*
  "local font = ...
local pcall, error, type, next, load = pcall, error, type, next, load
local pack, unpack, find, sub, gsub = table.pack, table.unpack, string.find, string.sub, string.gsub
local getinfo = type(debug) == 'table' and debug.getinfo
local raw = {}
for name, f in next, font do
  if type(f) == 'function' then raw[name] = f end
end
for name in next, raw do
  local inner = load('local raw, pack = ... return function(...) local r = pack(raw.' .. name
    .. '(...)) return r end', '=[texlib font]')(raw, pack)
  font[name] = function(...)
    local ok, r = pcall(inner, ...)
    if ok then return unpack(r, 1, r.n) end
    if type(r) == 'string' then
      local a, b = find(r, '^%[texlib font%]:%d+: ')
      if b then
        r = sub(r, b + 1)
        local info = getinfo and getinfo(1, 'n')
        if info and info.namewhat == 'metamethod' then
          r = gsub(r, \"to '\" .. name .. \"'\", \"to '\" .. info.name .. \"'\", 1)
        end
        error(r, 2)
      end
    end
    error(r, 0)
  end
end
"
  "Each function of the font table gets a frame of its own, so that it has its name in error
messages and tracebacks as a C function of LuaTeX has; the functions of lisptex-lua lose theirs
when they raise an error.")

(defun guard-font-functions (state)
  "Put the functions of the font table behind CALL-GUARDED, so that a fatal error in one of them
ends the run without a Lisp exit through Lua's frames."
  (lua:with-lua-stack-guard (state 0)
    (lua:lua-get-global state "font")
    (loop for (name . function) in fl::*functions*
          do (let ((function function))
               (lua:lua-push-function
                state (guarded-function (lambda (state) (funcall function font-table state))))
               (lua:lua-set-field state -2 name)))
    (lua:lua-load-string state *font-function-frames* :chunk-name "=[texlib font]")
    (lua:lua-push-value state -2)
    (lua:lua-pcall state 1 0)
    (lua:lua-get-field state lua:+lua-registryindex+ "tex.fonts")
    (lua:lua-get-field state -2 "getfont")
    (lua:lua-set-field state -2 "__index")
    (lua:lua-get-field state -2 "setfont")
    (lua:lua-set-field state -2 "__newindex")
    (lua:lua-pop state 2)))

(defun install-font-library (state libraries)
  (declare (ignore libraries))
  (setf (fl:font-table-node-library font-table) node-library)
  (fl:open-font-library font-table state)
  (guard-font-functions state))

(register-lua-library "font" 'install-font-library)

(defun close-font-library ()
  (when (and font-table (fl:font-table-state font-table))
    (fl:close-font-library font-table)))

;;; Small pieces the scanner and the assignments ask for

(defun visible-last-node-type (node)
  (let ((id (nd:node-id node)))
    (cond ((= id nd:+glyph+) (if (nd:ligature-glyph-p node) 7 0))
          ((< id 16) (svref #(1 2 3 4 5 6 -1 8 9 -1 -1 10 11 12 13 14) id))
          ((< id 28) 15)
          (t -1))))

(defun box-dimension (box code)
  (ecase (prim-key +set-box-dimen-cmd+ code)
    (:wd (nd:box-width box))
    (:ht (nd:box-height box))
    (:dp (nd:box-depth box))))

(defun (setf box-dimension) (value box code)
  (ecase (prim-key +set-box-dimen-cmd+ code)
    (:wd (setf (nd:box-width box) value))
    (:ht (setf (nd:box-height box) value))
    (:dp (setf (nd:box-depth box) value))))

(defun hyphenation-text ()
  (let* ((save-status scanner-status)
         (save-warning warning-index)
         (save-def-ref def-ref)
         (tokens (scan-toks nil t)))
    (setf scanner-status save-status
          warning-index save-warning
          def-ref save-def-ref)
    (octets-string (tokenlist-to-cstring tokens t))))

(defmacro skipping-bad-exceptions (&body body)
  `(handler-bind ((hy:hyph-error
                    (lambda (condition)
                      (declare (ignore condition))
                      (let ((restart (find-restart 'hy:skip-exception)))
                        (when restart (invoke-restart restart))))))
     ,@body))

(defun hyphenation-data (m)
  (let ((language (int-par +language-code+)))
    (case m
      (0 (let ((text (hyphenation-text))
               (object (language-object language)))
           (when (and object (plusp (length text)))
             (ignore-errors (skipping-bad-exceptions (hy:load-hyphenation object text))))))
      (1 (let ((text (hyphenation-text))
               (object (language-object language)))
           (when (and object (plusp (length text)))
             (ignore-errors (hy:load-patterns object text)))))
      (7 (scan-int)
       (let ((code cur-val))
         (scan-optional-equals)
         (scan-int)
         (let ((object (language-object language)))
           (when (and object (<= 0 code #x10FFFF) (<= 0 cur-val #x10FFFF))
             (hy:lang-set-hjcode object code cur-val)))))
      (t (scan-optional-equals)
         (scan-int)
         (let ((object (language-object language)))
           (when object
             (ecase m
               (2 (setf (hy:lang-pre-hyphen-char object) cur-val))
               (3 (setf (hy:lang-post-hyphen-char object) cur-val))
               (4 (setf (hy:lang-pre-exhyphen-char object) cur-val))
               (5 (setf (hy:lang-post-exhyphen-char object) cur-val))
               (6 (setf (hy:lang-hyphenation-min object) cur-val)))))))))

(defun get-hyphenation-data (m)
  (let ((language (int-par +language-code+)))
    (when (= m 7) (scan-int))
    (let ((object (language-object language)))
      (cond ((null object) (if (= m 7) 0 -1))
            (t (ecase m
                 (2 (hy:lang-pre-hyphen-char object))
                 (3 (hy:lang-post-hyphen-char object))
                 (4 (hy:lang-pre-exhyphen-char object))
                 (5 (hy:lang-post-exhyphen-char object))
                 (6 (hy:lang-hyphenation-min object))
                 (7 (if (<= 0 cur-val #x10FFFF) (hy:lang-get-hjcode object cur-val) 0))))))))

(defclass stream-node-printer (nd:stream-printer) ())

(defmethod nd:describe-font ((p stream-node-printer) font)
  (nd:describe-font node-printer font))

(defmethod host-print-box ((host environment) value stream)
  (when value
    (nd:show-node-list (make-instance 'stream-node-printer
                                      :stream stream :depth 0 :breadth 1
                                      :escape-char (int-par +escape-char-code+)
                                      :tracing-fonts (int-par +tracing-fonts-code+))
                       value)))
