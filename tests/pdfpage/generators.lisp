(in-package #:lisptex.pdfpage.tests)

(defun bytes (string)
  (map 'octets #'char-code string))

(defparameter *literals*
  #("" "q 1 0 0 1 3 4 cm Q" "0.5 g" "%x (y) \\" "/Artifact BMC" "0 Tc"))

(defparameter *specials*
  #("pdf:page" "pdf: q Q" "PDF:0.2 g" "pdf:direct:0 Tc" "pdf:page:q Q" "pdf:text:0.3 g"
    "pdf:raw:0 Tw" "pdf:origin:0.1 g" "src:12 file.tex" "SRC:x" "unknown" "" "PDF:text:0.4 g"))

(defparameter *colors*
  #("0 g 0 G" "1 g" "1 0 0 rg 1 0 0 RG" "" "0 1 0 0 k" "0.5 g"))

(defparameter *matrices*
  #("1 0 0 1" "0 1 -1 0" ".5 0 0 .5" "1.5-2+3.25-.5" "1e-1 0 0 1E1 rest" "0x1p-2 0 0 0x.8"
    "1 0 0" "" "1,0,0,1" "0.70710678 0.70710678 -0.70710678 0.70710678" "1 0 0 1e" "-1 0 .3 1."))

(defparameter *color-stacks*
  '((:page "1 0 0 rg" t) (:origin "0 0 1 rg" t) (:text "0.25 g" nil) (:raw "0.75 g" t)
    (:direct "0 g 0 G" t) (:page "" t)))

(c:def-generator distance ()
  (c:generator (c:tuple (integer 0 11) (integer -10000000 10000000))))

(c:def-generator item ()
  (c:generator (c:tuple (integer 0 15) (distance) (distance)
                        (integer 0 1000000) (integer 0 1000000))))

(c:def-generator page-tree ()
  (c:generator (c:tuple (integer 0 4) (list (item) :max-length 24))))

(c:def-generator document-tree ()
  (c:generator (c:tuple (integer 2 6) (list (page-tree) :min-length 1 :max-length 6))))

(c:def-generator text-item ()
  (c:generator (c:tuple (integer 0 0) (distance) (c:tuple (integer 0 7) (integer -300000 300000))
                        (or (integer 0 3) (integer 0 1000000)) (integer 0 1000000))))

(c:def-generator text-document-tree ()
  (c:generator (c:tuple (integer 3 5)
                        (list (c:tuple (integer 1 4) (list (text-item) :max-length 60))
                              :min-length 1 :max-length 4))))

(defun horizontal-distance (raw)
  (destructuring-bind (class n) raw
    (case class
      ((0 1 2) 0)
      ((3 4) (rem n 6))
      ((5 6) (rem n 3000))
      ((7 8) (rem n 200000))
      (9 (rem n 3000000))
      (t (* (rem n 100) 65536)))))

(defun vertical-distance (raw)
  (destructuring-bind (class n) raw
    (case class
      ((0 1 2 3 4 5 6) 0)
      (7 (rem n 6))
      (8 (rem n 2000))
      (9 (rem n 500000))
      (t (* (rem n 60) 65536)))))

(defun pick (vector n)
  (aref vector (mod n (length vector))))

(defstruct plan (digits 4) (pages '()))
(defstruct page-plan (kind :page) (commands '()))

(defparameter *codes* #(65 66 40 41 92 0 32 97 127 200))
(defparameter *expansions* #(0 0 0 0 20 -20 7 -13 300))

(defun item-command (item x y fonts)
  "The command for a generated ITEM at (X, Y), and the width it occupies."
  (destructuring-bind (kind dx dy a b) item
    (declare (ignore dx dy))
    (ecase kind
      ((0 1 2 3 4 5 6 7)
       (let* ((font (pick fonts a))
              (code (pick *codes* b))
              (expansion (if (zerop (mod b 3)) (pick *expansions* (floor b 30)) 0)))
         (values (make-glyph :font font :code code :x x :y y :expansion expansion)
                 (round (* (funcall (page-font-char-width font) code) (+ 1000 expansion)) 1000))))
      ((8 9)
       (flet ((extent (n)
                (case (mod n 5)
                  (0 (- (mod (floor n 5) 5) 1))
                  (1 (+ 65779 (mod (floor n 5) 5)))
                  (2 (mod n 70000))
                  (t (* 7 n)))))
         (make-rule :x x :y y :width (extent a) :height (extent b)
                    :kind (if (= kind 8) :normal :outline)
                    :line-width (if (evenp a) 0 (mod a 90000)))))
      (10 (make-literal :bytes (bytes (pick *literals* b)) :x x :y y
                        :placement (pick #(:origin :page :direct :raw :text) a)))
      (11 (make-literal :bytes (bytes (pick *literals* b)) :x x :y y :lua-p t
                        :placement (pick #(:origin :page :direct :raw :text :font) a)))
      (12 (make-literal :bytes (bytes (pick *specials* a)) :x x :y y :placement :special))
      (13 (let ((action (pick #(:push :pop :set :current :push :pop) a)))
            (make-color-change :stack (mod b (1+ (length *color-stacks*))) :action action
                               :bytes (bytes (if (member action '(:push :set))
                                                 (pick *colors* (floor b 10))
                                                 ""))
                               :x x :y y)))
      (14 (if (< (mod a 5) 3)
              (make-save-state :x x :y y)
              (make-restore-state :x x :y y)))
      (15 (make-matrix-change :bytes (bytes (pick *matrices* a)) :x x :y y)))))

(defun page-commands (items fonts)
  (let ((x 0) (y 0) (depth 0))
    (append
     (loop for item in items
           do (incf x (horizontal-distance (second item)))
              (incf y (vertical-distance (third item)))
              (when (> (abs x) (* 5000 65536)) (setf x 0))
              (when (> (abs y) (* 5000 65536)) (setf y 0))
           collect (multiple-value-bind (command width) (item-command item x y fonts)
                     (incf x (or width 0))
                     (when (save-state-p command) (incf depth))
                     (when (restore-state-p command) (setf depth (max 0 (1- depth))))
                     command))
     (loop repeat depth collect (make-restore-state :x x :y y)))))

(defun tree-plan (tree fonts)
  (destructuring-bind (digits pages) tree
    (make-plan :digits digits
               :pages (loop for (kind items) in pages
                            collect (make-page-plan :kind (if (zerop kind) :form :page)
                                                    :commands (page-commands items fonts))))))
