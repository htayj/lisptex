(in-package #:lisptex.texlib)

(defparameter *sources*
  (loop for name in '("common" "tex" "token" "callback" "status" "texio" "pdf" "img")
        collect (cons name
                      (uiop:read-file-string
                       (asdf:system-relative-pathname
                        "lisptex-texlib" (format nil "src/texlib/~A.lua" name)))))
  "The Lua chunks of the libraries, read when this file is loaded.")

(defun source (name)
  (cdr (assoc name *sources* :test #'string=)))

(defun flag (value)
  (if value t :false))

(defun truth (value)
  (and value (not (eq value :false))))

(defun name-string (octets)
  "A control sequence name as the table of equivalents keys it."
  (octets-to-name octets 0 (length octets)))

(defun text-octets (object)
  (etypecase object
    (string (string-octets object))
    ((simple-array (unsigned-byte 8) (*)) object)
    (vector (coerce object 'octets))))

(defun string-lookup (octets)
  "string_lookup while no new control sequences are made: an unknown name is undefined."
  (if (zerop (length octets))
      +undefined-control-sequence+
      (tb:lookup-cs eqtb (name-string octets) nil)))

(defun run-library (state libraries name primitives)
  "Run the chunk NAME.lua with lualibs' checkers, PRIMITIVES and the table of common.lua."
  (lua:with-lua-stack-guard (state 0)
    (lua:lua-load-string state (source name) :chunk-name (format nil "=[texlib ~A]" name))
    (lua:lua-push-ref state (ll::libraries-support libraries))
    (push-primitive-table state primitives)
    (lua:lua-load-string state (source "common") :chunk-name "=[texlib common]")
    (lua:lua-pcall state 0 1)
    (lua:lua-pcall state 3 0)))

(defun lenient-lambda-list (lambda-list)
  "Lua passes any number of arguments: the required ones become optional and the rest is dropped."
  (let* ((rest (member '&rest lambda-list))
         (required (ldiff lambda-list rest))
         (ignored (gensym "IGNORED")))
    (values `(&optional ,@required ,@(or rest `(&rest ,ignored)))
            (and (not rest) ignored))))

(defmacro define-primitives (name &body definitions)
  "NAME becomes a function returning an alist of Lua names and functions."
  `(defun ,name ()
     (list ,@(loop for (lua-name lambda-list . body) in definitions
                   collect (multiple-value-bind (lenient ignored)
                               (lenient-lambda-list lambda-list)
                             `(cons ,lua-name
                                    (lambda ,lenient
                                      ,@(and ignored `((declare (ignore ,ignored))))
                                      ,@body)))))))

(defun lua-integer (value)
  "lua_tointeger narrowed to a C int: 0 for what is no integer."
  (cond ((integerp value) (i32 value))
        ((and (floatp value) (= value (ffloor value)) (< (abs value) 1d18)) (i32 (truncate value)))
        (t 0)))
