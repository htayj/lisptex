(in-package :lisptex.math.tests)

;;; Counterexamples the oracle properties found, kept as cases.

(defparameter *pinned-cases*
  '((:mlist (("noad" 2 ("nucleus" :list ("math_char" 0 ("fam" . 0) ("char" . 105)))
              ("sub" :list ("sub_box" 0 ("head" :list ("vlist" 0 ("direction" . 0) ("width" . -3)
                                                       ("height" . 2206269)
                                                       ("depth" . 2172168)))))))
     :style 2 :penalties nil :integers nil :parameters nil
     :families ((0 0 14) (0 1 13) (0 2 17) (1 0 15) (1 1 15) (1 2 12) (2 0 16) (2 1 16)
                (2 2 16) (3 0 14) (3 1 12) (3 2 17)))
    (:mlist (("accent" 2 ("nucleus" :list ("math_char" 0 ("fam" . 3) ("char" . 99)))
              ("top_accent" :list ("math_char" 0 ("fam" . 2) ("char" . 112)))
              ("fraction" . 0)))
     :style 3 :penalties nil :integers nil :parameters nil
     :families ((2 0 17) (2 1 13) (2 2 15)))
    (:mlist (("noad" 5 ("nucleus" :list ("math_char" 0 ("fam" . 3) ("char" . 99))))
             ("noad" 1 ("nucleus" :list ("math_char" 0 ("fam" . 2) ("char" . 45)))
              ("sub" :list ("math_char" 0 ("fam" . 0) ("char" . 108)))))
     :style 3 :penalties nil :integers nil
     :parameters ((:rel-op-spacing 3 :med)) :families nil)
    (:mlist (("noad" 0 ("nucleus" :list ("math_char" 0)))
             ("noad" 1 ("nucleus" :list ("sub_mlist" 0))))
     :style 3 :penalties nil :integers nil
     :parameters ((:ord-op-spacing 3 (16 4 5 2 3))) :families nil))
  "An undefined limit gap that LuaTeX reports once per read; an accent from a font without math
data; a spacing parameter set to a named muskip; one set to glue that ends in fill, after
which TeX looks ahead for another l.")

(defparameter *stale-character-cases*
  '((:mlist (("noad" 0 ("nucleus" :list ("math_char" 0 ("fam" . 3) ("char" . 88)))))
     :style 0 :penalties nil :integers nil :parameters nil :families nil)
    (:mlist (("noad" 2 ("nucleus" :list ("sub_box" 0))
              ("sup" :list ("math_char" 0 ("fam" . 0) ("char" . 49)))
              ("sub" :list ("sub_box" 0))))
     :style 0 :penalties nil :integers nil :parameters nil
     :families ((0 0 11) (0 1 12) (0 2 13))))
  "Limits around an empty box: whether their offset is dropped depends on the font of the last
character LuaTeX fetched, here in the formula before.")

(p:define-test pinned-cases-agree-with-luatex
  (p:true (cases-agree-p *pinned-cases*)))

;;; Properties that need no reference

(defparameter *hlist-types*
  '("hlist" "vlist" "rule" "glyph" "glue" "kern" "penalty" "disc" "whatsit" "mark" "adjust"
    "ins"))

(defun well-formed-p (list)
  "Whether LIST is doubly linked and holds no noads at any depth."
  (let ((previous nil))
    (do-nodes (node list t)
      (unless (and (member (node-type-name (node-id node)) *hlist-types* :test #'string-equal)
                   (or (null previous) (eq (node-prev node) previous))
                   (or (not (member (node-id node) (list +hlist+ +vlist+)))
                       (well-formed-p (box-list node))))
        (return nil))
      (setf previous node))))

(defun converted (case)
  (let ((state (plain-state)))
    (apply-settings state case)
    (setf (math-state-error-hook state) (lambda (message help) (declare (ignore message help))))
    (mlist-to-hlist state (build-value (cons :list (getf case :mlist))) (getf case :style)
                    (getf case :penalties))))

(p:define-test conversions-give-plain-horizontal-lists
  (let ((*random-state* (sb-ext:seed-random-state 11)))
    (p:true (loop repeat 300
                  always (let* ((list (converted (random-case)))
                                (good (well-formed-p list)))
                           (flush-node-list list)
                           good)))))

(p:define-test conversions-are-repeatable
  (let ((*random-state* (sb-ext:seed-random-state 12)))
    (p:true (loop repeat 100
                  always (let ((case (random-case)))
                           (equal (with-fresh-fonts (our-result case))
                                  (with-fresh-fonts (our-result case))))))))

(p:define-test the-last-character-outlives-a-formula
  (p:true (cases-agree-p *stale-character-cases*)))

(defun stuck-font ()
  "A font whose character 1 is built of an extender that adds no length."
  (make-table-font
   :name "stuck" :size 655360
   :characters '((1 :width 300000 :height 400000
                    :vert-variants ((:glyph 2 :advance 200000) (:glyph 3 :extender 1)))
                 (2 :width 300000 :height 200000)
                 (3 :width 300000))))

(p:define-test an-extender-without-length-is-an-error
  (let ((fonts (fresh-font-set)))
    (add-font fonts 30 (stuck-font))
    (let ((state (plain-state :fonts fonts)))
      (p:fail (make-extensible state 30 1 1000000 0 nil nil) 'math-fatal-error)
      (let ((box (make-extensible state 30 1 100000 0 nil nil)))
        (p:is = 200000 (box-height box))
        (flush-node-list box)))))

(p:define-test styles
  (p:is equal '(1 1 3 3 5 5 7 7) (loop for style below 8 collect (cramped-style style)))
  (p:is equal '(5 5 5 5 7 7 7 7) (loop for style below 8 collect (sub-style style)))
  (p:is equal '(4 5 4 5 6 7 6 7) (loop for style below 8 collect (sup-style style)))
  (p:is equal '(2 3 4 5 6 7 6 7) (loop for style below 8 collect (num-style style)))
  (p:is equal '(3 3 5 5 7 7 7 7) (loop for style below 8 collect (denom-style style)))
  (p:is equal '(0 0 0 0 1 1 2 2) (loop for style below 8 collect (style-size style))))

(p:define-test parameter-names
  (p:is string= "quad" (math-parameter-name (math-parameter-code :quad)))
  (p:is = 113 (length (math-parameter-keys)))
  (p:is = 6 (math-constant-code "AxisHeight"))
  (p:is = 0 (math-constant-code "NoSuchConstant")))
