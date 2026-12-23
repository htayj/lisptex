(in-package #:lisptex.eqtb.tests)

;;; The model of TeX's grouping: a stack of immutable maps, one per level. A local
;;; assignment changes the top map, a global one changes every map, and ending a group
;;; pops one. The save stack must be indistinguishable from this.

(defstruct (model (:constructor make-model (maps)))
  maps
  (after-group (list '()))
  (batches '()))

(defun model-ref (model key)
  (cdr (assoc key (first (model-maps model)) :test #'equal)))

(defun map-set (map key value)
  (acons key value (remove key map :key #'car :test #'equal)))

(defun model-set (model key value globalp)
  (setf (model-maps model)
        (if globalp
            (mapcar (lambda (map) (map-set map key value)) (model-maps model))
            (cons (map-set (first (model-maps model)) key value) (rest (model-maps model))))))

(defun model-begin (model)
  (push (first (model-maps model)) (model-maps model))
  (push '() (model-after-group model)))

(defun model-end (model)
  (pop (model-maps model))
  (let ((tokens (pop (model-after-group model))))
    (when tokens
      (push (reverse tokens) (model-batches model)))))

(defun model-global-p (model flag)
  (let ((global-defs (model-ref model '(:int #.+global-defs-code+))))
    (cond ((plusp global-defs) t)
          ((minusp global-defs) nil)
          (t flag))))

;;; Keys name everything observable; each has a reader and a writer on the real table.

(defparameter *keys*
  `((:int ,+global-defs-code+) (:int ,+tolerance-code+) (:int ,+cat-code-table-code+)
    (:count 0) (:count 65535) (:dimen 7) (:attribute 3)
    (:toks 0) (:toks 65535) (:skip 1) (:mu-skip 1) (:box 255)
    (:cs "foo") (:cs "~") (:active 126)
    (:cat 0 65) (:cat 1 65) (:cat 2 65) (:lc #x10FFFF) (:uc 97) (:sf 65)
    (:math 97) (:del 40) (:family 3 1) (:param ,+math-param-quad+ 2)))

(defun cs-location (eqtb key)
  (ecase (first key)
    (:toks (+ +toks-base+ (second key)))
    (:skip (+ +skip-base+ (second key)))
    (:mu-skip (+ +mu-skip-base+ (second key)))
    (:box (+ +box-base+ (second key)))
    (:cs (lookup-cs eqtb (second key) t))
    (:active (lookup-active eqtb (second key) t))))

(defun word-location (key)
  (+ (second key)
     (ecase (first key)
       (:int +int-base+) (:count +count-base+) (:dimen +scaled-base+)
       (:attribute +attribute-base+))))

(defun table-ref (eqtb key)
  (destructuring-bind (kind a &optional b) key
    (ecase kind
      ((:int :count :dimen :attribute) (eq-word eqtb (word-location key)))
      ((:toks :skip :mu-skip :box :cs :active)
       (let ((location (cs-location eqtb key)))
         (list (eq-type eqtb location) (equiv eqtb location))))
      (:cat (cat-code eqtb b a))
      (:lc (lc-code eqtb a))
      (:uc (uc-code eqtb a))
      (:sf (sf-code eqtb a))
      (:math (multiple-value-list (math-code eqtb a)))
      (:del (multiple-value-list (del-code eqtb a)))
      (:family (family-font eqtb a b))
      (:param (math-param eqtb a b)))))

(defun table-command (key n)
  (ecase (first key)
    ((:skip :mu-skip) +glue-ref-cmd+)
    (:box +box-ref-cmd+)
    (:toks +call-cmd+)
    ((:cs :active) (if (evenp n) +call-cmd+ +char-given-cmd+))))

(defun model-value (key n)
  (ecase (first key)
    ((:int :count :dimen :attribute :lc :uc :sf :family :param)
     (if (equal key '(:int #.+cat-code-table-code+)) (mod n 3) (- n 2)))
    (:cat (mod n 16))
    ((:toks :skip :mu-skip :box :cs :active) (list (table-command key n) n))
    (:math (if (zerop n) (list 8 0 0) (list 1 n (* 1000 n))))
    (:del (list n 1 2 n))))

(defun table-set (eqtb key value globalp)
  (destructuring-bind (kind a &optional b) key
    (ecase kind
      ((:int :count :dimen :attribute) (assign-word eqtb (word-location key) value globalp))
      ((:toks :skip :mu-skip :box :cs :active)
       (assign eqtb (cs-location eqtb key) (first value) (second value) globalp))
      (:cat (set-cat-code eqtb b value globalp a))
      (:lc (set-lc-code eqtb a value globalp))
      (:uc (set-uc-code eqtb a value globalp))
      (:sf (set-sf-code eqtb a value globalp))
      (:math (destructuring-bind (class family character) value
               (set-math-code eqtb a class family character globalp)))
      (:del (destructuring-bind (small-family small large-family large) value
              (set-del-code eqtb a small-family small large-family large globalp)))
      (:family (set-family-font eqtb a b value globalp))
      (:param (set-math-param eqtb a b value globalp)))))

;;; Programs are trees, so that every shrunk counterexample still has balanced groups.

(def-generator program ()
  (generator
   (list (or (tuple :assign (integer 0 24) (integer 0 5) (or nil t))
             (tuple :assign (integer 0 24) (integer 0 5) (or nil t))
             (tuple :after-group (integer 0 9))
             (tuple :csname (or "foo" "~" "zork"))
             (tuple :group (integer 1 16) (program)))
         :max-length 8)))

(defun save-state (eqtb)
  (list (save-ptr eqtb) (cur-level eqtb) (cur-group eqtb) (cur-boundary eqtb)
        (current-group-level eqtb) (current-group-type eqtb)))

(defun run-program (program eqtb &key (model nil) (value #'model-value) (step (constantly t)))
  "Run PROGRAM on EQTB, and on MODEL when given. STEP is called after every operation; the
result is false as soon as it returns false or a group fails to restore the save stack."
  (labels ((run (program)
             (loop for operation in program
                   always (and (execute operation) (funcall step))))
           (execute (operation)
             (ecase (first operation)
               (:assign
                (destructuring-bind (index n flag) (rest operation)
                  (let* ((key (nth index *keys*))
                         (new (funcall value key n)))
                    (when model
                      (model-set model key new (model-global-p model flag)))
                    (table-set eqtb key new (resolve-global eqtb flag))))
                t)
               (:after-group
                (when (and model (rest (model-maps model)))
                  (push (second operation) (first (model-after-group model))))
                (save-for-after eqtb (second operation))
                t)
               (:csname
                (let ((key (list :cs (second operation)))
                      (relax (list +relax-cmd+ +too-big-char+)))
                  (when (and model
                             (member (model-ref model key)
                                     (list nil (list +undefined-cs-cmd+ nil))
                                     :test #'equal))
                    (model-set model key relax nil)))
                (make-csname eqtb (second operation))
                t)
               (:group
                (let ((before (save-state eqtb)))
                  (when model (model-begin model))
                  (new-save-level eqtb (second operation))
                  (and (= (current-group-type eqtb) (second operation))
                       (= (current-group-level eqtb) (1+ (fifth before)))
                       (funcall step)
                       (run (third operation))
                       (progn (when model (model-end model))
                              (unsave eqtb)
                              (equal before (save-state eqtb)))))))))
    (run program)))
