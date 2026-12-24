(in-package :lisptex.fontlib)

;;; lfontlib.c: the Lua table font

(defvar *functions* '() "Names and functions of the table and the Lua state.")

(defmacro define-lua (name (table state) &body body)
  "A function of the library: it gets the Lua stack as in C, pushes its results and returns their
number."
  `(setf *functions*
         (acons ,name (lambda (,table ,state) (declare (ignorable ,table)) ,@body)
                (remove ,name *functions* :key #'car :test #'string=))))

(defun check-table-argument (state index)
  "luaL_checktype for tables"
  (unless (lua:lua-table-p state index)
    (argument-error state index
                    (format nil "table expected, got ~a" (nodelib:type-error-name state index)))))

(defun top-type (state)
  "The type name in the error for the argument -1. An empty stack shows the function itself."
  (let ((top (lua:lua-get-top state)))
    (if (zerop top) "function" (nodelib:type-error-name state top))))

(defun check-top-table (state)
  (unless (and (plusp (lua:lua-get-top state)) (lua:lua-table-p state -1))
    (argument-error state -1 (format nil "table expected, got ~a" (top-type state)))))

(defun top-font-number (state)
  "luaL_checkinteger of the argument -1"
  (let ((top (lua:lua-get-top state)))
    (if (or (zerop top)
            (not (or (lua:lua-number-p state top)
                     (and (lua:lua-string-p state top)
                          (nth-value 1 (lua:lua-to-number state top))))))
        (argument-error state -1 (format nil "number expected, got ~a" (top-type state)))
        (font-number state -1))))

(defun font-number (state index) (wrap-halfword (check-integer state index)))

(defun string-argument-p (state index)
  (and (lua:lua-string-p state index) (plusp (lua:lua-raw-len state index))
       (/= 0 (aref (lua:lua-to-bytes state index) 0))))

(defun invalid-font () (raise "that integer id is not a valid font"))

(define-lua "read_tfm" (table state)
  (unless (lua:lua-string-p state 1) (raise "expected tfm name as first argument"))
  (unless (lua:lua-number-p state 2) (raise "expected an integer size as second argument"))
  (unless (string-argument-p state 1) (raise "expected tfm name as first argument"))
  (let* ((id (allocate-font table))
         (font (load-tfm-font table (text-at state 1) (with-access (table state) (number-at 2)))))
    (delete-font table id)
    (unless font (raise "font loading failed"))
    (push-font table state font)
    1))

(define-lua "read_vf" (table state)
  (unless (string-argument-p state 1) (raise "expected vf name as first argument"))
  (unless (lua:lua-number-p state 2) (raise "expected an integer size as second argument"))
  (let* ((name (c-octets (lua:lua-to-bytes state 1)))
         (octets (read-font-data table :virtual (decode-text name))))
    (cond (octets
           (push-vf-table table state name octets (with-access (table state) (number-at 2))))
          (t (lua:lua-push-nil state) 1))))

(define-lua "current" (table state)
  (let ((id (if (lua:lua-none-or-nil-p state 1) 0 (font-number state 1))))
    (cond ((<= id 0) (lua:lua-push-integer state (current-font table)) 1)
          ((valid-font-p table id) (setf (current-font table) id) 0)
          (t (raise "expected a valid font id")))))

(define-lua "max" (table state)
  (lua:lua-push-integer state (max-font-id table))
  1)

(defun next-font (table state)
  (let* ((last (wrap-halfword (values (lua:lua-to-integer state 1))))
         (id (loop for id from (1+ (wrap-halfword (values (lua:lua-to-integer state 2)))) to last
                   when (find-texfont table id) return id)))
    (cond (id (lua:lua-push-integer state id)
              (push-font table state (find-texfont table id) :cached t)
              2)
          (t (lua:lua-push-nil state) 1))))

(define-lua "each" (table state)
  (push-library-function state (function-wrapper table) (lambda (state) (next-font table state)))
  (lua:lua-push-integer state (max-font-id table))
  (lua:lua-push-integer state 0)
  3)

(define-lua "frozen" (table state)
  (let* ((id (font-number state 1)) (font (find-texfont table id)))
    (when (zerop id) (raise "expected an integer argument"))
    (if font
        (lua:lua-push-boolean state (or (fonts:texfont-touched font) (fonts:texfont-used font)))
        (lua:lua-push-nil state))
    1))

(define-lua "setfont" (table state)
  (let ((top (lua:lua-get-top state)) (id (font-number state 1)))
    (unless (zerop id)
      (check-table-argument state top)
      (let ((font (find-texfont table id)))
        (cond ((null font) (invalid-font))
              ((or (fonts:texfont-touched font) (fonts:texfont-used font))
               (raise "that font has been accessed already, changing it is forbidden"))
              (t (font-from-lua table state id)))))
    0))

(define-lua "addcharacters" (table state)
  (let ((top (lua:lua-get-top state)) (id (font-number state 1)))
    (unless (zerop id)
      (check-table-argument state top)
      (unless (valid-font-p table id) (invalid-font))
      (characters-from-lua table state id))
    0))

(define-lua "setexpansion" (table state)
  (let* ((id (font-number state 1)) (font (find-texfont table id)))
    (unless (zerop id)
      (unless font (invalid-font))
      (fonts:set-expand-limits font (font-number state 2) (font-number state 3)
                               (font-number state 4)))
    0))

(define-lua "define" (table state)
  (let ((top (lua:lua-get-top state)) (id 0))
    (case top
      (2 (setf id (wrap-halfword (values (lua:lua-to-integer state 1))))
       (unless (and (plusp id) (valid-font-p table id))
         (raise "font creation failed, invalid id passed")))
      (1 (setf id (allocate-font table)))
      (t (raise "font creation failed, no table passed")))
    (check-top-table state)
    (font-from-lua table state id)
    (lua:lua-push-integer state id)
    1))

(define-lua "nextid" (table state)
  (let ((keep (and (= (lua:lua-get-top state) 1) (lua:lua-to-boolean state 1)))
        (id (allocate-font table)))
    (lua:lua-push-integer state id)
    (unless keep (delete-font table id))
    1))

(defun push-font-of-argument (table state cached)
  (let* ((id (top-font-number state)) (font (find-texfont table id)))
    (if (and font (/= id 0))
        (push-font table state font :cached cached)
        (lua:lua-push-nil state))
    1))

(define-lua "getfont" (table state) (push-font-of-argument table state t))
(define-lua "getcopy" (table state) (push-font-of-argument table state nil))

(define-lua "getparameters" (table state)
  (let* ((id (top-font-number state)) (font (find-texfont table id)))
    (cond ((and font (/= id 0)) (push-font-parameters table state font) 1)
          (t 0))))

(define-lua "id" (table state)
  (unless (lua:lua-string-p state 1) (raise "expected font csname string as argument"))
  (lua:lua-push-integer state (or (named-font table (lua:lua-to-bytes state 1)) -1))
  1)

(defun library-function-names () (sort (cons "fonts" (mapcar #'car *functions*)) #'string<))

(defun push-library-function (state wrapper function)
  (declare (type function wrapper))
  (lua:lua-push-function state (funcall wrapper function)))

(defun finish-library (state name)
  "luaL_openlib: the table on the stack top becomes the global NAME and a loaded package."
  (lua:lua-get-field state lua:+lua-registryindex+ "_LOADED")
  (when (lua:lua-table-p state -1)
    (lua:lua-push-value state -2)
    (lua:lua-set-field state -2 name))
  (lua:lua-pop state 1)
  (lua:lua-set-global state name))

(defun open-font-library (table state &key (wrapper #'identity))
  "Install the table font in the Lua STATE, working on the font TABLE. WRAPPER gets every function of
the library, which takes the Lua state and returns the number of its results, and returns the one to
install instead: the place for what must surround calls from Lua."
  (setf (font-table-state table) state
        (function-wrapper table) wrapper
        (key-refs table) (make-key-references state))
  (lua:lua-new-table state)
  (loop for (name . function) in *functions*
        do (let ((function function))
             (push-library-function state wrapper
                                    (lambda (state) (funcall function table state)))
             (lua:lua-set-field state -2 name)))
  (lua:lua-new-table state)
  (lua:lua-new-table state)
  (loop for (key value) in '(("__name" nil) ("__index" "getfont") ("__newindex" "setfont"))
        do (if value (lua:lua-get-field state -3 value) (lua:lua-push-string state "tex.fonts"))
           (lua:lua-set-field state -2 key))
  (lua:lua-push-value state -1)
  (lua:lua-set-field state lua:+lua-registryindex+ "tex.fonts")
  (lua:lua-set-metatable state -2)
  (lua:lua-set-field state -2 "fonts")
  (finish-library state "font")
  table)

(defun close-font-library (table)
  "Forget the Lua state, which is to be closed. Tables saved for font.getfont go with it."
  (setf (font-table-state table) nil
        (key-refs table) nil)
  (loop for id from 0 to (max-font-id table)
        for font = (find-texfont table id)
        when (and font (plusp (fonts:texfont-cache font)))
          do (setf (fonts:texfont-cache font) 0)))

(defun push-packet-function (table reference font char)
  "Prepare what luacall_vf runs for a (:LUA REFERENCE) command. For a function, push it with the font
number and the character, and return the number of these arguments. For a string of Lua code, push
nothing and return NIL and the octets."
  (let ((state (font-table-state table)))
    (lua:lua-push-raw-ref state reference)
    (cond ((lua:lua-function-p state -1)
           (lua:lua-push-integer state font)
           (lua:lua-push-integer state char)
           2)
          (t (multiple-value-prog1
                 (values nil (or (nodelib:octets-argument state -1)
                                 (make-array 0 :element-type '(unsigned-byte 8))))
               (lua:lua-pop state 1))))))

(defun call-packet-function (table reference font char)
  "luacall_vf: run the value of a (:LUA REFERENCE) command, a function of the font number and the
character or a string of Lua code. Errors come out as conditions of lisptex-lua."
  (let ((state (font-table-state table)))
    (lua:with-lua-stack-guard (state 0)
      (multiple-value-bind (arguments code) (push-packet-function table reference font char)
        (cond (arguments (lua:lua-pcall state arguments 0))
              ((plusp (length code))
               (lua:lua-load-bytes state code :chunk-name "=[vf command]")
               (lua:lua-pcall state 0 0)))))))

(defun call-glyph-not-found (table font char)
  "lua_glyph_not_found_callback: call the function on the top of the Lua stack, the callback, with FONT
and CHAR, and pop it. Return NIL, or after an error, which is reported as a warning, :ERROR or :FATAL:
LuaTeX then calls luatex_error without a message."
  (let* ((state (font-table-state table)) (base (1- (lua:lua-get-top state))))
    (lua:lua-push-integer state font)
    (lua:lua-push-integer state char)
    (let ((status (lua:lua-raw-pcall state 2 1)))
      (unwind-protect
           (unless (= status lua:+lua-ok+)
             (let ((octets (nodelib:octets-argument state -1)))
               (font-warning table "glyph not found"
                             (format nil "error: ~a" (if octets (decode-text octets) "(null)"))))
             (if (= status lua:+lua-errrun+) :error :fatal))
        (lua:lua-set-top state base)))))
