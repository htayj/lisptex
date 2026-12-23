(in-package :lisptex.shape)

(defconstant +discretionary-disc+ 0)
(defconstant +explicit-disc+ 1)
(defconstant +automatic-disc+ 2)
(defconstant +syllable-disc+ 3)
(defconstant +init-disc+ 4)
(defconstant +select-disc+ 5)

(defconstant +cancel-boundary+ 0)
(defconstant +user-boundary+ 1)
(defconstant +protrusion-boundary+ 2)
(defconstant +word-boundary+ 3)

(defconstant +font-kern+ 0)
(defconstant +explicit-kern+ 1)
(defconstant +accent-kern+ 2)
(defconstant +italic-kern+ 3)

(defconstant +word-penalty+ 3)

(defconstant +character-bit+ 1)
(defconstant +ligature-bit+ 2)
(defconstant +ghost-bit+ 4)
(defconstant +left-bit+ 8)
(defconstant +right-bit+ 16)

(define-condition shape-error (error)
  ((message :initarg :message :reader shape-error-message))
  (:report (lambda (c s) (write-string (shape-error-message c) s))))

(deftype halfword () '(signed-byte 32))

(defstruct shaper
  "The parts of the engine's state that the passes read. FIND-FONT maps a font number to a
LISPTEX.FONTS font or NIL, HYPHEN-CHAR maps it to \\hyphenchar."
  (find-font (constantly nil) :type function)
  (hyphen-char (constantly 45) :type function)
  (languages hyph:*language-table* :type hyph:language-table)
  (hyphen-penalty 0 :type halfword)
  (ex-hyphen-penalty 0 :type halfword)
  (automatic-hyphen-penalty 0 :type halfword)
  (exception-penalty 0 :type halfword)
  (hyphen-penalty-mode 0 :type halfword)
  (ex-hyphen-char 45 :type halfword)
  (automatic-hyphen-mode 0 :type halfword)
  (compound-hyphen-mode 0 :type halfword)
  (hyphenation-bounds 0 :type halfword)
  (first-valid-language 1 :type halfword)
  (discretionary-ligature-mode 0 :type halfword)
  (origin (new-node +glue-spec+) :type node))

;;; LuaTeX's null is the node at address 0, a glue_spec, whose links can be written and read back:
;;; the passes do so when they run off the start of a list or of a discretionary part. ORIGIN is
;;; that node.

(defvar *origin*)
(declaim (type node *origin*))

(defmacro with-shaper ((shaper) &body body)
  `(let ((*origin* (shaper-origin ,shaper)))
     ,@body))

(declaim (inline vlink alink (setf vlink) (setf alink)))
(defun vlink (node) (node-next (or node *origin*)))
(defun alink (node) (node-prev (or node *origin*)))
(defun (setf vlink) (value node) (setf (node-next (or node *origin*)) value))
(defun (setf alink) (value node) (setf (node-prev (or node *origin*)) value))

(defun couple (a b)
  (declare (type node b))
  (setf (vlink a) b
        (alink b) a)
  b)

(defun try-couple (a b)
  (if b (couple a b) (setf (vlink a) nil)))

(defun font-of (shaper number)
  (funcall (shaper-find-font shaper) number))

;;; LuaTeX's right boundary character has a copy of the program of the character that the TFM file
;;; names for it. LISPTEX.FONTS leaves that copy empty.

(defun program-code (font glyph)
  "The character whose lig/kern program applies to GLYPH on the left side."
  (let ((code (glyph-char glyph)))
    (or (and (= code fonts:+right-boundary+) (fonts:font-right-boundary-code font))
        code)))

(declaim (inline simple-character-p))
(defun simple-character-p (node)
  "Whether NODE is a glyph that is neither a ligature nor a ghost and still marked as character."
  (and (glyph-p node)
       (= +character-bit+
          (logand (node-subtype node) (logior +character-bit+ +ligature-bit+ +ghost-bit+)))))
