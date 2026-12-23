(in-package #:lisptex.tokens)

(deftype token () '(unsigned-byte 32))
(deftype token-list () '(simple-array (unsigned-byte 32) (*)))

(defconstant +chr-bits+ 21)
(defconstant +chr-limit+ #x200000)
(defconstant +biggest-char+ #x10FFFF)
(defconstant +cs-token-flag+ #x1FFFFFFF)

(defconstant +cat-escape+ 0)
(defconstant +cat-left-brace+ 1)
(defconstant +cat-right-brace+ 2)
(defconstant +cat-math-shift+ 3)
(defconstant +cat-tab-mark+ 4)
(defconstant +cat-car-ret+ 5)
(defconstant +cat-mac-param+ 6)
(defconstant +cat-sup-mark+ 7)
(defconstant +cat-sub-mark+ 8)
(defconstant +cat-ignore+ 9)
(defconstant +cat-spacer+ 10)
(defconstant +cat-letter+ 11)
(defconstant +cat-other+ 12)
(defconstant +cat-active+ 13)
(defconstant +cat-comment+ 14)
(defconstant +cat-invalid+ 15)

(defconstant +out-param-cmd+ 5)
(defconstant +match-cmd+ 13)
(defconstant +end-match-cmd+ 14)

(defconstant +left-brace-limit+ #x400000)
(defconstant +right-brace-limit+ #x600000)
(defconstant +space-token+ #x1400020)
(defconstant +out-param-token+ #xA00000)
(defconstant +match-token+ #x1A00000)
(defconstant +end-match-token+ #x1C00000)

(declaim (inline make-token token-cmd token-chr cs-token cs-token-p token-cs))

;; Addition, not LOGIOR: a |^^^^^^| code above 21 bits carries into the
;; command field exactly as LuaTeX's token_val does.
(defun make-token (cmd chr)
  (declare (type (unsigned-byte 8) cmd) (type (unsigned-byte 24) chr))
  (the token (+ (ash cmd +chr-bits+) chr)))

(defun token-cmd (token)
  (declare (type token token))
  (ash token (- +chr-bits+)))

(defun token-chr (token)
  (declare (type token token))
  (logand token (1- +chr-limit+)))

(defun cs-token (cs)
  (declare (type (unsigned-byte 31) cs))
  (the token (+ +cs-token-flag+ cs)))

(defun cs-token-p (token)
  (declare (type token token))
  (>= token +cs-token-flag+))

(defun token-cs (token)
  (declare (type token token))
  (- token +cs-token-flag+))

(defun make-token-list (tokens)
  (coerce tokens 'token-list))
