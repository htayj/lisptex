(in-package :lisptex.fonts)

(defconstant +no-tag+ 0)
(defconstant +lig-tag+ 1)
(defconstant +list-tag+ 2)
(defconstant +ext-tag+ 3)
(defconstant +left-boundary+ -1)
(defconstant +right-boundary+ -2)

(defstruct (recipe (:constructor make-recipe (top mid bot rep)))
  (top 0 :type (unsigned-byte 16))
  (mid 0 :type (unsigned-byte 16))
  (bot 0 :type (unsigned-byte 16))
  (rep 0 :type (unsigned-byte 16)))

(defstruct (lig (:constructor make-lig (next op replacement)))
  (next 0 :type scaled)
  (op 0 :type (integer -64 63))
  (replacement 0 :type scaled))

(defstruct (kern-pair (:constructor make-kern-pair (next amount)))
  (next 0 :type scaled)
  (amount 0 :type scaled))

(defstruct metric
  (width 0 :type scaled)
  (height 0 :type scaled)
  (depth 0 :type scaled)
  (italic 0 :type scaled)
  (tag +no-tag+ :type (unsigned-byte 2))
  (remainder 0 :type scaled)
  (extensible nil :type (or null recipe))
  (ligatures nil :type list)
  (kerns nil :type list))

(defstruct font
  "NAME is NIL only in a font that is still blank or whose Lua table gives it no name."
  (name "" :type (or null string))
  (checksum 0 :type (unsigned-byte 32))
  (design-size 0 :type scaled)
  (size 0 :type scaled)
  (bc 1 :type (unsigned-byte 31))
  (ec 0 :type (unsigned-byte 31))
  (direction 0 :type scaled)
  (chars (make-hash-table) :type hash-table)
  (left-boundary nil :type (or null metric))
  (right-boundary nil :type (or null metric))
  (right-boundary-code nil :type (or null (unsigned-byte 16)))
  (params (make-array 8 :initial-element 0) :type simple-vector)
  (vf nil))

(defun find-char (font code)
  (declare (type font font) (type fixnum code))
  (cond ((= code +left-boundary+) (font-left-boundary font))
        ((= code +right-boundary+) (font-right-boundary font))
        ((<= (font-bc font) code (font-ec font))
         (values (gethash code (font-chars font))))))

(defun char-exists-p (font code)
  (and (find-char font code) t))

(defun font-param (font n)
  "Font dimension N, counted from 1; parameters the font does not have read as zero."
  (let ((params (font-params font)))
    (if (< 0 n (length params)) (svref params n) 0)))

(defun next-larger (font code)
  (let ((m (find-char font code)))
    (when (and m (= (metric-tag m) +list-tag+))
      (metric-remainder m))))

(defun recipe-variants (recipe)
  "LuaTeX's vertical variant list for RECIPE, bottom up, as (glyph . repeatable-p) pairs."
  (let ((top (recipe-top recipe))
        (mid (recipe-mid recipe))
        (bot (recipe-bot recipe))
        (rep (recipe-rep recipe)))
    (if (and (zerop top) (zerop mid) (zerop bot) (plusp rep))
        (list (cons rep nil) (cons rep t))
        (append (unless (zerop bot) (list (cons bot nil)))
                (unless (zerop rep) (list (cons rep t)))
                (unless (zerop mid)
                  (cons (cons mid nil) (unless (zerop rep) (list (cons rep t)))))
                (unless (zerop top) (list (cons top nil)))))))
