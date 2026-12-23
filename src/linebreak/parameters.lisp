(in-package :lisptex.linebreak)

(defstruct parameters
  "What ext_do_line_break receives, and the engine state it reads besides. PAR-SHAPE is a vector
of (indent . width); the penalty arrays are vectors of integers; the skips are glue
specifications or NIL."
  (fonts nil)
  (pardir 0 :type (integer 0 3))
  (pretolerance 0 :type integer)
  (tolerance 0 :type integer)
  (tracing-paragraphs 0 :type integer)
  (printer nil)
  (emergency-stretch 0 :type integer)
  (looseness 0 :type integer)
  (adjust-spacing 0 :type integer)
  (par-shape nil :type (or null vector))
  (adj-demerits 0 :type integer)
  (protrude-chars 0 :type integer)
  (line-penalty 0 :type integer)
  (last-line-fit 0 :type integer)
  (double-hyphen-demerits 0 :type integer)
  (final-hyphen-demerits 0 :type integer)
  (hang-indent 0 :type integer)
  (hsize 0 :type integer)
  (hang-after 0 :type integer)
  (left-skip nil)
  (right-skip nil)
  (inter-line-penalties nil :type (or null vector))
  (inter-line-penalty 0 :type integer)
  (club-penalty 0 :type integer)
  (club-penalties nil :type (or null vector))
  (widow-penalties nil :type (or null vector))
  (widow-penalty 0 :type integer)
  (broken-penalty 0 :type integer)
  (shape-mode 0 :type integer)
  (shape-hsize nil :type (or null integer))
  (math-skip-mode 0 :type integer)
  (break-after-dir-mode 0 :type integer)
  (level 0 :type integer)
  (prev-graf 0 :type integer)
  (last-line-fill nil)
  (directions '() :type list))

(defconstant +exactly+ 0)
(defconstant +additional+ 1)
(defconstant +cal-expand-ratio+ 2)
(defconstant +subst-ex-font+ 3)

(defgeneric pack-line (builder list width mode direction)
  (:documentation "hpack LIST to WIDTH in MODE with adjust_tail and pre_adjust_tail set. Returns
the box, the migrated material and the material migrated by pre-adjustments."))

(defgeneric append-box (builder box)
  (:documentation "append_to_vlist: add BOX to the enclosing vertical list with interline glue."))

(defgeneric append-nodes (builder list)
  (:documentation "Add LIST to the enclosing vertical list as it is."))

(defgeneric break-filter (builder context)
  (:documentation "The place of the buildpage_filter callback; CONTEXT is :PRE-BOX, :PRE-ADJUST,
:BOX or :ADJUST.")
  (:method (builder context) (declare (ignore builder context)) nil))
