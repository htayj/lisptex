(in-package :lisptex.shipout.tests)

;;; Boxes as trees, so that failing cases shrink:
;;;   (:glyph font char x-offset y-offset expansion)   (:kern width expansion)
;;;   (:glue width stretch stretch-order shrink shrink-order)
;;;   (:leaders kind glue rule-or-box)                 (:math surround glue)
;;;   (:rule width height depth direction subtype left right), a dimension NIL is running
;;;   (:box type direction shift extra items), packed EXTRA larger than natural
;;;   (:disc subtype items)   (:text direction items)  (:margin width)
;;;   (:penalty)  (:special text)  (:position)  (:lua)  (:write text)
;;; REALIZE packs them with lisptex-pack. The reference gets the finished nodes, field by field.

(defconstant +pt+ 65536)

(defparameter *font-names*
  '(("cmr10" "fa" 655360) ("cmti10" "fb" 655360) ("cmr10" "fc" 786432) ("cmmi10" "fd" 500000)
    ("ptmr7t" "fe" 655360))
  "File, control sequence and size of the fonts numbered from 1. The last is virtual and loads
font 6.")

(defparameter *raw-font* '("ptmr8r" 655360))

(defun tex-file (name)
  (string-trim '(#\Newline #\Space)
               (uiop:run-program (list "kpsewhich" name) :output :string)))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence octets s)
      octets)))

(defun load-font (name size)
  (fonts:load-tfm (read-octets (tex-file (concatenate 'string name ".tfm"))) :name name :size size))

(defvar *loaded-fonts* nil)

(defun loaded-fonts ()
  (or *loaded-fonts*
      (setf *loaded-fonts*
            (let ((raw (load-font (first *raw-font*) (second *raw-font*)))
                  (fonts (loop for (name nil size) in *font-names* collect (load-font name size))))
              (fonts:parse-vf (read-octets (tex-file "ptmr7t.vf")) (fifth fonts)
                              (lambda (name area size)
                                (declare (ignore name area size))
                                (values 6 raw)))
              (append fonts (list raw))))))

(defun font-of (number) (nth (1- number) (loaded-fonts)))

(defun install-fonts (host)
  (loop for font in (loaded-fonts) for number from 1 do (install-font host number font))
  host)

(defun metrics ()
  (host-metrics (install-fonts (make-instance 'simple-host))))

;;; Generators

(defun random-length (low high)
  (if (chance 0.5) (* +pt+ (between low high)) (between (* +pt+ low) (* +pt+ high))))

(defun random-glue ()
  (list (random-length -3 20)
        (if (chance 0.4) 0 (random-length (if (chance 0.1) -4 0) 9)) (pick 0 0 0 1 2 3 4)
        (if (chance 0.4) 0 (random-length (if (chance 0.1) -4 0) 9)) (pick 0 0 0 1 2 3 4)))

(defparameter *directions* '(0 0 0 0 1 1 2 3) "The directions generated.")
(defparameter *plain* nil "Leave out what the position model does not know.")

(defun random-direction () (apply #'pick *directions*))

(defun random-char ()
  (let ((font (if *plain* (between 1 4) (between 1 6))))
    (values font (if (and (chance 0.03) (not *plain*))
                     300
                     (loop for char = (if (chance 0.5) (between 65 122) (random 256))
                           when (fonts:char-exists-p (font-of font) char) return char)))))

(defun random-glyph ()
  (multiple-value-bind (font char) (random-char)
    (list :glyph font char
          (if (chance 0.1) (random-length -5 5) 0)
          (if (chance 0.1) (random-length -5 5) 0)
          (if (and (chance 0.1) (not *plain*)) (between -50000 50000) 0))))

(defun random-rule (type)
  "A rule for a list of TYPE, or for leaders if that is NIL. Dimensions run only across the list."
  (let ((direction (if (or *plain* (chance 0.7)) -1 (random-direction))))
    (flet ((dimension (runs)
             (if (and runs (= direction -1) (chance 0.4))
                 nil
                 (random-length (if (chance 0.1) -3 0) 12))))
      (list :rule (dimension (not (eq type :h)))
            (dimension (not (eq type :v))) (dimension (not (eq type :v)))
            direction
            (if (and (chance 0.15) (not *plain*)) (pick 3 3 1 2 4 5 6 9 100) 0)
            (if (and (chance 0.1) (not *plain*)) (random-length -3 3) 0)
            (if (and (chance 0.1) (not *plain*)) (random-length -3 3) 0)))))

(defun random-text ()
  (coerce (loop repeat (if (chance 0.05) (between 250 300) (between 0 12))
                collect (if (chance 0.05) (code-char (pick 233 8364)) (code-char (between 97 122))))
          'string))

(defun random-leader (depth)
  (if (or (chance 0.3) (zerop depth))
      (random-rule nil)
      (let ((type (pick :h :v)))
        (list :box type (random-direction) (if (chance 0.3) (random-length -4 4) 0) 0
              (random-items type (1- depth) 3)))))

(defun random-leaders (depth)
  (list :leaders (between 100 103)
        (let ((glue (random-glue))) (cons (random-length -2 60) (rest glue)))
        (random-leader depth)))

(defun random-item (type depth)
  (case (random 24)
    ((0 1) (cons :glue (random-glue)))
    (2 (list :kern (random-length -6 9) (if (and (eq type :h) (chance 0.1)) (between -900 900) 0)))
    ((3 4) (random-rule type))
    ((5 6) (random-leaders depth))
    ((7 8 9 10) (if (plusp depth) (random-box (1- depth)) (random-rule type)))
    (11 (list :special (random-text)))
    (12 '(:position))
    (13 '(:lua))
    (14 (list :write (random-text)))
    (15 '(:penalty))
    (t (if (eq type :v)
           (cons :glue (random-glue))
           (case (random 14)
             (0 (list :math (random-length -2 5) (if (chance 0.5) '(0 0 0 0 0) (random-glue))))
             (1 (list :margin (random-length -2 2)))
             (2 (if *plain*
                    (random-glyph)
                    (list :disc (pick 0 1 3 5) (random-items :h 0 3))))
             (3 (if *plain*
                    (random-glyph)
                    (list :text (random-direction) (random-items :h (max 0 (1- depth)) 4))))
             (t (random-glyph)))))))

(defun random-items (type depth length)
  (loop repeat (random (1+ length)) collect (random-item type depth)))

(defun random-box (depth)
  (let ((type (pick :h :v)))
    (list :box type (random-direction)
          (if (chance 0.3) (random-length -9 9) 0)
          (if (chance 0.3) 0 (random-length -20 60))
          (random-items type depth 7))))

;;; Realization

(defun spacing-node (node glue)
  (destructuring-bind (width stretch stretch-order shrink shrink-order) glue
    (setf (spacing-width node) width
          (spacing-stretch node) stretch (spacing-stretch-order node) stretch-order
          (spacing-shrink node) shrink (spacing-shrink-order node) shrink-order)
    node))

(defun dir-node (direction subtype)
  (let ((node (new-node +dir+ subtype)))
    (setf (dir-direction node) direction)
    node))

(defun whatsit-node (subtype text)
  (let ((node (new-node +whatsit+ subtype)))
    (setf (write-whatsit-tokens node) text)
    (when (= subtype +write-whatsit+) (setf (write-whatsit-stream node) 16))
    node))

(defun realize-rule (item)
  (destructuring-bind (width height depth direction subtype left right) (rest item)
    (let ((node (new-node +rule+ subtype)))
      (setf (rule-width node) (or width +null-flag+)
            (rule-height node) (or height +null-flag+)
            (rule-depth node) (or depth +null-flag+)
            (rule-direction node) direction
            (rule-left node) left
            (rule-right node) right)
      node)))

(defun realize-box (packer item)
  (destructuring-bind (type direction shift extra items) (rest item)
    (let ((box (funcall (if (eq type :h) #'pack:hpack #'pack:vpack) packer
                        (realize-list packer items) :size extra :direction direction)))
      (setf (box-shift box) shift)
      box)))

(defun realize-leader (packer item)
  "A leader box is never tiny, as that would mean very many copies."
  (if (eq (first item) :rule)
      (realize-rule item)
      (let ((box (realize-box packer item)))
        (when (< 0 (+ (box-height box) (box-depth box)) (* 2 +pt+))
          (setf (box-height box) (- (* 2 +pt+) (box-depth box))))
        (when (< 0 (box-width box) (* 2 +pt+)) (setf (box-width box) (* 2 +pt+)))
        box)))

(defun realize (packer item)
  "The nodes of ITEM as a Lisp list."
  (ecase (first item)
    (:glyph
     (destructuring-bind (font char x-offset y-offset expansion) (rest item)
       (let ((node (new-node +glyph+)))
         (setf (glyph-font node) font (glyph-char node) char
               (glyph-x-offset node) x-offset (glyph-y-offset node) y-offset
               (glyph-expansion node) expansion)
         (list node))))
    (:kern (let ((node (new-node +kern+ 1)))
             (setf (kern-width node) (second item) (kern-expansion node) (third item))
             (list node)))
    (:glue (list (spacing-node (new-node +glue+) (rest item))))
    (:leaders
     (destructuring-bind (kind glue leader) (rest item)
       (let ((node (spacing-node (new-node +glue+ kind) glue)))
         (setf (glue-leader node) (realize-leader packer leader))
         (list node))))
    (:math (let ((node (spacing-node (new-node +math+) (third item))))
             (setf (math-surround node) (second item))
             (list node)))
    (:rule (list (realize-rule item)))
    (:box (list (realize-box packer item)))
    (:disc (let ((node (new-node +disc+ (second item))))
             (setf (disc-replace node) (realize-list packer (third item)))
             (list node)))
    (:text (append (list (dir-node (second item) 0))
                   (realize-all packer (third item))
                   (list (dir-node (second item) 1))))
    (:margin (let ((node (new-node +margin-kern+)))
               (setf (margin-kern-width node) (second item)
                     (margin-kern-glyph node) (first (realize packer '(:glyph 1 65 0 0 0))))
               (list node)))
    (:penalty (list (new-penalty 50)))
    (:special (list (whatsit-node +special-whatsit+ (second item))))
    (:write (list (whatsit-node +write-whatsit+ (second item))))
    (:position (list (new-node +whatsit+ +save-pos+)))
    (:lua (let ((node (new-node +whatsit+ +late-lua+)))
            (setf (late-lua-data node) "P()")
            (list node)))))

(defun realize-all (packer items)
  (loop for item in items append (realize packer item)))

(defun realize-list (packer items)
  (let ((nodes (realize-all packer items)))
    (loop for (a b) on nodes when b do (couple-nodes a b))
    (first nodes)))

(defparameter *serialized-fields*
  '(("glyph" "char" "font" "xoffset" "yoffset" "expansion_factor")
    ("kern" "kern" "expansion_factor")
    ("penalty" "penalty")
    ("margin_kern" "width" "glyph")
    ("glue" "width" "stretch" "stretch_order" "shrink" "shrink_order" "leader")
    ("math" "surround" "width" "stretch" "stretch_order" "shrink" "shrink_order")
    ("rule" "width" "height" "depth" "dir" "left" "right")
    ("hlist" "dir" "width" "height" "depth" "shift" "glue_order" "glue_sign" "glue_set" "head")
    ("vlist" "dir" "width" "height" "depth" "shift" "glue_order" "glue_sign" "glue_set" "head")
    ("disc" "replace")
    ("dir" "dir" "level")))

(defun serialized-fields (node type)
  (if (whatsit-p node)
      (case (node-subtype node)
        ((#.+special-whatsit+ #.+late-lua+) '("data"))
        (#.+write-whatsit+ '("stream" "data")))
      (rest (assoc type *serialized-fields* :test #'string=))))

(defun node-tree (node)
  "NODE as the kind of tree the builders of lisptex-nodes/tests take."
  (let ((type (node-type-name (node-id node))))
    (list* type (node-subtype node)
           (loop for field in (serialized-fields node type)
                 for value = (node-field node field)
                 unless (or (null value)
                            (and (rule-p node) (string= field "dir") (eql value -1)))
                   collect (cons (if (string= field "dir") "direction" field)
                                 (if (node-p value) (cons :list (list-trees value)) value))))))

(defun list-trees (head)
  (loop for node = head then (node-next node) while node collect (node-tree node)))

;;; Shrinking

(defun simpler-item (item)
  (flet ((with-items (position)
           (let ((items (nth position item)))
             (loop for simpler in (append (shorter-lists items)
                                          (simpler-elements items #'simpler-item))
                   collect (append (subseq item 0 position) (list simpler)
                                   (nthcdr (1+ position) item)))))
         (with-numbers (start)
           (loop for value in (nthcdr start item)
                 for position from start
                 when (and (integerp value) (/= value 0))
                   append (loop for simpler in (simpler-integers value)
                                collect (append (subseq item 0 position) (list simpler)
                                                (nthcdr (1+ position) item))))))
    (ecase (first item)
      ((:glyph) (with-numbers 3))
      ((:kern) (with-numbers 1))
      (:glue (loop for simpler in (list (list (second item) 0 0 0 0) '(65536 0 0 0 0))
                   unless (equal simpler (rest item)) collect (cons :glue simpler)))
      (:leaders
       (append (list (fourth item))
               (loop for simpler in (simpler-item (fourth item))
                     collect (list :leaders (second item) (third item) simpler))))
      (:rule (unless (equal (nthcdr 4 item) '(-1 0 0 0))
               (list (append (subseq item 0 4) '(-1 0 0 0)))))
      (:box
       (append (with-items 5)
               (loop for (position . values) in '((2 0) (3 0) (4 0))
                     unless (eql (nth position item) 0)
                       append (loop for value in values
                                    collect (append (subseq item 0 position) (list value)
                                                    (nthcdr (1+ position) item))))))
      ((:disc :text) (with-items 2))
      ((:special :write) (unless (string= (second item) "") (list (list (first item) ""))))
      ((:math :margin :penalty :position :lua) '()))))
