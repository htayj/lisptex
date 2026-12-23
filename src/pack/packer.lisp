(in-package :lisptex.pack)

(deftype totals () '(simple-array halfword (5)))

(deftype hook () '(or null (eql :disabled) function symbol))

(defun make-totals ()
  (make-array 5 :element-type 'halfword :initial-element 0))

(define-condition pack-error (error)
  ((message :initarg :message))
  (:report (lambda (c s) (write-string (slot-value c 'message) s)))
  (:documentation "Fatal in LuaTeX."))

(defun pack-error (control &rest arguments)
  (error 'pack-error :message (apply #'format nil control arguments)))

(defstruct packer
  "The parameters, callbacks and global variables of packaging.c. The owner of the equivalents
table sets the parameters before packing."
  (fonts nil)
  (printer nil :type (or null printer))
  (hbadness 0 :type halfword)
  (hfuzz 0 :type halfword)
  (vbadness 0 :type halfword)
  (vfuzz 0 :type halfword)
  (overfull-rule 0 :type halfword)
  (box-max-depth arith:+max-dimen+ :type halfword)
  (adjust-spacing 0 :type halfword)
  (math-surround-mode 0 :type halfword)
  (glyph-dimensions-mode 0 :type halfword)
  (tracing-lost-chars 0 :type halfword)
  (text-direction 0 :type halfword)
  (body-direction 0 :type halfword)
  (line 0 :type halfword)
  (begin-line 0 :type halfword)
  (output-active nil :type boolean)
  (hpack-quality nil :type hook)
  (vpack-quality nil :type hook)
  (hpack-filter nil :type hook)
  (vpack-filter nil :type hook)
  (pre-output-filter nil :type hook)
  (hyphenate nil :type hook)
  (ligkern nil :type hook)
  (append-to-vlist nil :type hook)
  (adjust-tail nil :type (or null node))
  (pre-adjust-tail nil :type (or null node))
  (previous-char nil :type (or null node))
  (expand-ratio 0 :type halfword)
  (leftmost-char nil :type (or null node))
  (rightmost-char nil :type (or null node))
  (last-badness 0 :type halfword)
  (total-stretch (make-totals) :type totals)
  (total-shrink (make-totals) :type totals))

(defun active-hook (hook)
  "HOOK if it is a function. A callback set to false in Lua is :DISABLED."
  (and hook (not (eq hook :disabled)) hook))

(defun pack-mode (code)
  "The mode of LuaTeX's numeric pack types."
  (ecase code (0 :exactly) (1 :additional) (2 :cal-expand-ratio) (3 :subst-ex-font)))

(declaim (inline int32))
(defun int32 (n)
  "C's int arithmetic, which LuaTeX lets overflow here."
  (declare (type (signed-byte 62) n))
  (- (logand (+ n #x80000000) #xffffffff) #x80000000))

(defmacro int+ (&rest terms) `(int32 (+ ,@terms)))
(defmacro int- (&rest terms) `(int32 (- ,@terms)))

(defun clear-totals (packer)
  (fill (packer-total-stretch packer) 0)
  (fill (packer-total-shrink packer) 0))

(defun check-glue-orders (stretch-order shrink-order)
  "LuaTeX counts such glue in the memory next to its totals."
  (dolist (order (list stretch-order shrink-order))
    (unless (<= 0 order 4)
      (pack-error "glue order ~d is not between 0 and 4" order))))

(declaim (inline add-glue-totals))
(defun add-glue-totals (packer glue)
  (declare (type spacing glue))
  (let ((stretch (packer-total-stretch packer)) (stretch-order (spacing-stretch-order glue))
        (shrink (packer-total-shrink packer)) (shrink-order (spacing-shrink-order glue)))
    (unless (and (<= 0 stretch-order 4) (<= 0 shrink-order 4))
      (check-glue-orders stretch-order shrink-order))
    (setf (aref stretch stretch-order) (int+ (aref stretch stretch-order) (spacing-stretch glue))
          (aref shrink shrink-order) (int+ (aref shrink shrink-order) (spacing-shrink glue)))))

(defun highest-order (totals)
  (declare (type totals totals))
  (or (position 0 totals :test #'/= :from-end t) 0))

(defun glue-ratio (excess total)
  (declare (type halfword excess total))
  (coerce (/ (coerce excess 'double-float) (coerce total 'double-float)) 'single-float))

(defconstant +stretching+ 1)
(defconstant +shrinking+ 2)

(defun set-glue (box sign order ratio)
  (setf (box-glue-sign box) sign
        (box-glue-order box) order
        (box-glue-set box) ratio))

(defun distribute-excess (packer box excess)
  "Set the glue of BOX so that it gains EXCESS. Return a kind of bad box (:UNDERFULL, :LOOSE,
:TIGHT or :OVERFULL) and its badness or overshoot, if finite glue decides; NIL otherwise.
An excess of -2^31 stays negative when negated, which LuaTeX calls tight."
  (declare (type halfword excess))
  (if (zerop excess)
      (progn (set-glue box 0 0 0f0) nil)
      (let* ((stretching (plusp excess))
             (totals (if stretching (packer-total-stretch packer) (packer-total-shrink packer)))
             (order (highest-order totals))
             (total (aref totals order))
             (amount (if stretching excess (int- excess)))
             (finite (and (zerop order) (box-list box))))
        (if (zerop total)
            (set-glue box 0 order 0f0)
            (set-glue box (if stretching +stretching+ +shrinking+) order
                      (glue-ratio amount total)))
        (cond ((not finite) nil)
              ((and (not stretching) (< total amount))
               (setf (box-glue-set box) 1f0
                     (packer-last-badness packer) 1000000)
               (values :overfull (int- amount total)))
              (t
               (let ((badness (arith:badness (max 1 amount) (max total 0))))
                 (setf (packer-last-badness packer) badness)
                 (values (cond ((not stretching) :tight) ((> badness 100) :underfull) (t :loose))
                         badness)))))))
