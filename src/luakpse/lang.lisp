(in-package #:lisptex.luakpse)

(defparameter *lang-source* (source "lisptex-luakpse" "src/luakpse/lang.lua"))

(defstruct (lang-binding (:constructor %make-lang-binding))
  "The `lang' library of one Lua state over one language table."
  (table (error "table") :type lisptex.hyph:language-table)
  (current-language nil :type (or null function))
  (saving-hyph-codes (constantly nil) :type function)
  ;; Language 0 as last handed to Lua, or a detached one: what lang.clean(string) cleans with.
  (zero nil :type (or null lisptex.hyph:tex-language)))

(defun clean-language (binding)
  (cond ((lang-binding-current-language binding)
         (funcall (lang-binding-current-language binding)))
        ((lang-binding-zero binding))
        (t (lisptex.hyph:new-language 0 (lisptex.hyph:make-language-table)))))

(defun int32 (integer)
  (- (ldb (byte 32 0) (+ integer #x80000000)) #x80000000))

(defun unicode-p (integer)
  (<= 0 integer #x10FFFF))

(defmacro skipping-bad-exceptions (&body body)
  `(handler-bind ((lisptex.hyph:hyph-error
                    (lambda (condition)
                      (declare (ignore condition))
                      (let ((restart (find-restart 'lisptex.hyph:skip-exception)))
                        (when restart (invoke-restart restart))))))
     ,@body))

(defun clean (language word)
  (handler-case (values (lisptex.hyph:lang-clean language (text word)))
    (lisptex.hyph:hyph-error () nil)))

(defun lang-primitives (binding)
  (list
   (cons "new"
         (lambda (state)
           (let* ((id (and (= (lua-get-top state) 1) (lua-to-integer state 1)))
                  (table (lang-binding-table binding))
                  (saving (funcall (lang-binding-saving-hyph-codes binding)))
                  (language (if id
                                (lisptex.hyph:get-language id table saving)
                                (lisptex.hyph:new-language -1 table saving))))
             (cond (language
                    (when (zerop (lisptex.hyph:lang-id language))
                      (setf (lang-binding-zero binding) language))
                    (lua-push-userdata state language "luatex.lang"))
                   (t (lua-push-nil state)))
             1)))
   (cons "id" (primitive (lambda (language) (lisptex.hyph:lang-id language))))
   (cons "patterns"
         (primitive (lambda (language)
                      (values (lisptex.hyph:lang-patterns language)))))
   (cons "load_patterns"
         (primitive (lambda (language patterns)
                      (lisptex.hyph:load-patterns language (text patterns))
                      (values))))
   (cons "clear_patterns"
         (primitive (lambda (language)
                      (lisptex.hyph:lang-clear-patterns language)
                      (values))))
   (cons "hyphenation"
         (primitive (lambda (language)
                      (values (lisptex.hyph:lang-hyphenation language)))))
   (cons "load_hyphenation"
         (primitive (lambda (language exceptions)
                      (skipping-bad-exceptions
                        (lisptex.hyph:load-hyphenation language (text exceptions)))
                      (values))))
   (cons "clear_hyphenation"
         (primitive (lambda (language)
                      (lisptex.hyph:lang-clear-hyphenation language)
                      (values))))
   (cons "get_character"
         (primitive (lambda (language which)
                      (ecase which
                        (1 (lisptex.hyph:lang-pre-hyphen-char language))
                        (2 (lisptex.hyph:lang-post-hyphen-char language))
                        (3 (lisptex.hyph:lang-pre-exhyphen-char language))
                        (4 (lisptex.hyph:lang-post-exhyphen-char language))
                        (5 (lisptex.hyph:lang-hyphenation-min language))))))
   (cons "set_character"
         (primitive (lambda (language which value)
                      (let ((value (int32 value)))
                        (ecase which
                          (1 (setf (lisptex.hyph:lang-pre-hyphen-char language) value))
                          (2 (setf (lisptex.hyph:lang-post-hyphen-char language) value))
                          (3 (setf (lisptex.hyph:lang-pre-exhyphen-char language) value))
                          (4 (setf (lisptex.hyph:lang-post-exhyphen-char language) value))
                          (5 (setf (lisptex.hyph:lang-hyphenation-min language) value))))
                      (values))))
   (cons "sethjcode"
         (primitive (lambda (language character code)
                      (when (and (unicode-p character) (unicode-p code))
                        (lisptex.hyph:lang-set-hjcode language character code))
                      (values))))
   (cons "gethjcode"
         (primitive (lambda (language character)
                      (if (unicode-p character)
                          (lisptex.hyph:lang-get-hjcode language character)
                          0))))
   (cons "clean_current"
         (primitive (lambda (word) (clean (clean-language binding) word))))
   (cons "clean"
         (primitive (lambda (language word) (clean language word))))))

(defun lua-language (state index)
  "The language of the `lang' userdata at INDEX."
  (values (lua-check-userdata state index "luatex.lang")))

(defun install-lang-library (state &key (language-table (lisptex.hyph:make-language-table))
                                     current-language
                                     (saving-hyph-codes (constantly nil))
                                     hyphenate)
  "Define the global `lang'. CURRENT-LANGUAGE returns the language of \\language, and
SAVING-HYPH-CODES whether \\savinghyphcodes is positive. HYPHENATE is lang.hyphenate, a raw
function of the state returning its result count; it belongs to the node library."
  (let ((binding (%make-lang-binding :table language-table
                                     :current-language current-language
                                     :saving-hyph-codes saving-hyph-codes)))
    (run-library-chunk state *lang-source* "=[luakpse lang]" "luatex.lang"
                       (lang-primitives binding))
    (when hyphenate
      (with-lua-stack-guard (state 0)
        (lua-get-global state "lang")
        (lua-push-function state hyphenate)
        (lua-set-field state -2 "hyphenate")
        (lua-pop state 1)))
    binding))
