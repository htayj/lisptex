(in-package :lisptex.fontlib)

(defparameter *font-types* '("unknown" "virtual" "real"))
(defparameter *directions* '("unknown" "horizontal" "vertical"))
(defparameter *formats* '("unknown" "type1" "type3" "truetype" "opentype"))
(defparameter *embeddings* '("unknown" "no" "subset" "full"))
(defparameter *ligature-types*
  '("=:" "=:|" "|=:" "|=:|" "" "=:|>" "|=:>" "|=:|>" "" "" "" "|=:|>>"))
(defparameter *math-constants* (coerce (math:math-constant-names) 'simple-vector))

(defconstant +truetype+ 3)
(defconstant +opentype+ 4)

(defconstant +set-origin+ 0)
(defparameter *literal-modes* '("origin" "page" "direct" "raw" "text" "font"))
