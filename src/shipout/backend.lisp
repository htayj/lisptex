(in-package :lisptex.shipout)

(defclass backend ()
  ()
  (:documentation "The output functions of one output mode. The traversal calls them with the
SHIPPER, whose position is where the thing goes, in upright page coordinates."))

(defgeneric open-document (backend shipper)
  (:documentation "Called once, before WRITE-HEADER, at the first page."))

(defgeneric write-header (backend shipper))

(defgeneric reference-point (backend shipper)
  (:documentation "The position of the DVI origin on the page whose size SHIPPER holds."))

(defgeneric begin-page (backend shipper box))
(defgeneric end-page (backend shipper))

(defgeneric push-list (backend shipper box h v)
  (:documentation "Entering BOX, whose origin is at the position; (H, V) is where its list
starts relative to the box, as needed for running links and threads. The value is given to
POP-LIST."))

(defgeneric pop-list (backend shipper box saved))

(defgeneric place-glyph (backend shipper font char expansion)
  (:documentation "EXPANSION is in thousandths."))

(defgeneric place-rule (backend shipper rule width height)
  (:documentation "The position is the bottom left corner, WIDTH and HEIGHT are positive and
upright. RULE is NIL for the rule of a virtual character."))

(defgeneric place-special (backend shipper node))

(defgeneric place-whatsit (backend shipper node box h v)
  (:documentation "A whatsit of the back end (subtypes above 15) in the list of BOX, at (H, V)
relative to its origin.")
  (:method (backend shipper node box h v)
    (declare (ignore backend shipper node box h v))
    nil))

(defgeneric place-packet-command (backend shipper command)
  (:documentation "A virtual font command other than the placing and moving ones, such as
(:SPECIAL octets).")
  (:method (backend shipper command) (declare (ignore backend shipper command)) nil))

(defgeneric finish-document (backend shipper fatal)
  (:documentation "Finish and write the file, and say so. FATAL is true after a fatal error."))

(defstruct (place (:constructor make-place (&optional (h 0) (v 0) (direction 0))))
  "A position on the page, with the direction of the list being output there."
  (h 0 :type halfword)
  (v 0 :type halfword)
  (direction 0 :type halfword))

(defstruct (packet (:constructor %make-packet))
  "vf_struct: the packet of a virtual character while it is carried out."
  (font 0 :type halfword)
  (char-code 0 :type halfword)
  (expansion 0 :type halfword)
  (scaler nil)
  (reference nil :type (or null place))
  (current 0 :type halfword)
  (base 0 :type halfword)
  (level 0 :type halfword)
  (recursion 0 :type halfword)
  (lua-p nil :type boolean))

(defconstant +packet-stack-size+ 100)

(defstruct (synctex-hooks (:conc-name stx-))
  (active-p (constantly nil) :type function)
  (sheet (constantly nil) :type function)
  (teehs (constantly nil) :type function)
  (hlist (constantly nil) :type function)
  (tsilh (constantly nil) :type function)
  (vlist (constantly nil) :type function)
  (tsilv (constantly nil) :type function)
  (void-hlist (constantly nil) :type function)
  (void-vlist (constantly nil) :type function)
  (current (constantly nil) :type function)
  (math (constantly nil) :type function)
  (kern (constantly nil) :type function)
  (rule-or-glue (constantly nil) :type function))

(defstruct (shipper (:constructor make-shipper (host)))
  "The output state of a run."
  (host nil)
  (backend nil :type (or null backend))
  (synctex nil :type (or null synctex-hooks))
  (output-mode nil :type (member nil :dvi :pdf))
  (header-written nil :type boolean)
  (output-name "" :type string)
  (total-pages 0 :type halfword)
  (max-h 0 :type halfword)
  (max-v 0 :type halfword)
  (true-inch +one-inch+ :type halfword)
  (shipping nil :type (member nil :page :form))
  (doing-leaders nil :type boolean)
  (depth -1 :type halfword)
  (page-width 0 :type halfword)
  (page-height 0 :type halfword)
  (place (make-place) :type place)
  (last-h 0 :type halfword)
  (last-v 0 :type halfword)
  (origin-h 0 :type halfword)
  (origin-v 0 :type halfword)
  (packet nil :type (or null packet))
  (packet-h (make-array (* 2 +packet-stack-size+) :element-type 'halfword :initial-element 0)
   :type (simple-array halfword (*)))
  (packet-v (make-array (* 2 +packet-stack-size+) :element-type 'halfword :initial-element 0)
   :type (simple-array halfword (*))))

(defun shipper-h (shipper) (place-h (shipper-place shipper)))
(defun shipper-v (shipper) (place-v (shipper-place shipper)))
(defun shipper-direction (shipper) (place-direction (shipper-place shipper)))

(declaim (inline active-synctex))
(defun active-synctex (shipper)
  (let ((hooks (shipper-synctex shipper)))
    (and hooks (funcall (stx-active-p hooks)) hooks)))
