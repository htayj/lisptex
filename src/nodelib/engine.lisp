(in-package :lisptex.nodelib)

;;; Functions that need other parts of the engine, reached through the hooks of the library.

(defconstant +ignore-depth+ -65536000)

(defparameter *pack-modes*
  (loop for name in '("exactly" "additional" "cal_expand_ratio" "subst_ex_font")
        collect (define-key name)))
(define-key "global")

(defun optional-direction (state index)
  "A direction as a number or a name, or -1 for other values."
  (cond ((number-p state index) (direction-argument state index))
        ((string-p state index) (direction-name-argument state index))
        (t (lua:lua-push-string state "incorrect 4th argument")
           -1)))

(defun bad-pack-mode () (raise "3rd argument should be either additional or exactly"))

(defun hpack-arguments (state api)
  "Width, mode and direction."
  (let ((width 0) (mode 1) (direction -1))
    (when (> (top state) 1)
      (setf width (to-rounded state 2)))
    (when (> (top state) 2)
      (cond ((string-p state 3)
             (let ((known (position (to-key state 3) *pack-modes*)))
               (cond (known (setf mode known))
                     ((eq api :direct) (bad-pack-mode)))))
            ((number-p state 3) (setf mode (to-halfword state 3)))
            ;; LuaTeX pushes this message without raising it, so that it becomes a 4th argument.
            ((eq api :direct) (lua:lua-push-string state "incorrect 3rd argument")))
      (when (and (eq api :node) (not (<= 0 mode 3))) (raise "wrong mode in hpack")))
    (when (> (top state) 3)
      (setf direction (optional-direction state 4)))
    (values width mode direction)))

(defun vpack-arguments (state)
  (let ((height 0) (mode 1) (direction -1))
    (when (> (top state) 1)
      (setf height (to-rounded state 2)))
    (when (> (top state) 2)
      (cond ((string-p state 3)
             (setf mode (or (position (to-key state 3) *pack-modes* :end 2) (bad-pack-mode)))
             (when (> (top state) 3) (setf direction (optional-direction state 4))))
            ((number-p state 3) (setf mode (to-halfword state 3)))))
    (values height mode direction)))

(defun list-argument (library state index api)
  (if (eq api :node) (check-node library state index) (direct-node library state index)))

(defun push-packed (library state api hook list size mode direction)
  (multiple-value-bind (box badness) (call-hook library hook list size mode direction)
    (results (push-link library state box api) (push-integer state badness))))

(defboth "hpack" (api)
  (let ((list (list-argument library state 1 api)))
    (multiple-value-bind (width mode direction) (hpack-arguments state api)
      (push-packed library state api :hpack list width mode direction))))

(defboth "vpack" (api)
  (let ((list (list-argument library state 1 api)))
    (multiple-value-bind (height mode direction) (vpack-arguments state)
      (push-packed library state api :vpack list height mode direction))))

(defun push-natural-sizes (library state first end set sign order direction)
  (multiple-value-bind (width height depth)
      (call-hook library :natural-sizes first end set sign order direction)
    (results (push-integer state width) (push-integer state height) (push-integer state depth))))

(defboth "dimensions" (api)
  (let ((top (top state)) (set 1f0) (sign 0) (order 0) (index 1) (direction -1) (end nil))
    (when (zerop top)
      (raise "missing argument to 'dimensions' (~:[~;direct ~]node expected)" (eq api :direct)))
    (if (and (eq api :node) (number-p state 1) (< top 4))
        (push-nils 1)
        (progn
          (when (if (eq api :node) (number-p state 1) (> top 3))
            (setf index 4
                  set (to-single state 1)
                  sign (to-halfword state 2)
                  order (to-halfword state 3)))
          (let ((first (list-argument library state index api)))
            (unless (lua:lua-none-or-nil-p state (+ index 1))
              (if (string-p state (+ index 1))
                  (setf direction (direction-name-argument state (+ index 1)))
                  (setf end (list-argument library state (+ index 1) api))))
            (cond ((number-p state (+ index 2))
                   (setf direction (direction-argument state (+ index 2))))
                  ((string-p state (+ index 2))
                   (setf direction (direction-name-argument state (+ index 2)))))
            (push-natural-sizes library state first end set sign order direction))))))

(defboth "rangedimensions" (api)
  (when (< (top state) 2)
    (raise "missing argument to 'rangedimensions' (2 or more ~:[~;direct ~]nodes expected)"
           (eq api :direct)))
  (let ((parent (list-argument library state 1 api))
        (first (list-argument library state 2 api))
        (last (and (> (top state) 2) (list-argument library state 3 api))))
    (unless (box-p parent) (wrong-structure "a list"))
    (push-natural-sizes library state first last (box-glue-set parent) (box-glue-sign parent)
                        (box-glue-order parent) (box-direction parent))))

(defun process-list (library state api hook)
  "Call HOOK with a temporary node before the list, as LuaTeX's ligaturing and kerning do."
  (if (< (top state) 1)
      (results (push-nil state) (push-boolean state nil))
      (let* ((first (required-node library state 1 api))
             (tail (and (> (top state) 1) (list-argument library state 2 api)))
             (previous (node-prev first))
             (head (new-node (node-type-id "nested_list") 1)))
        (couple-nodes head first)
        (setf (nesting-tail head) tail
              tail (call-hook library hook head tail))
        (let ((first (node-next head)))
          (when previous (setf (node-next previous) first))
          (setf (prev-of library first) previous)
          (flush-node head)
          (results (push-link library state first api)
            (if (and (eq api :direct) (eq hook :ligaturing))
                (push-integer state (node-number library tail))
                (push-link library state tail api))
            (push-boolean state t))))))

(defboth "ligaturing" (api) (process-list library state api :ligaturing))
(defboth "kerning" (api) (process-list library state api :kerning))

(defboth "hyphenating" (api)
  (let* ((first (required-node library state 1 api))
         ;; node.direct reads the last node just when the first argument is not a number.
         (last (or (if (eq api :node)
                       (and (lua:lua-userdata-p state 2) (check-node library state 2))
                       (and (not (number-p state 1)) (direct-node library state 2)))
                   (last-node first))))
    (call-hook library :hyphenating first last)
    (results (push-link library state first api) (push-link library state last api)
      (push-boolean state t))))

(defnode "mlist_to_hlist"
  (let ((list (check-node library state 1)) (style (math-style-argument state 2)))
    (when (lua:lua-none-p state 3) (argument-error state 3 "value expected"))
    (let ((head (call-hook library :mlist-to-hlist list (lua:lua-to-boolean state 3) style)))
      (when head (setf (node-prev head) nil))
      (push-node library state head)
      1)))

(defnode "family_font"
  (let ((family (wrap-halfword (check-integer state 1))))
    (push-integer state (call-hook library :family-font family
                                   (if (= (top state) 2) (to-halfword state 2) 0)))
    1))

(defboth "protrusion_skippable" (api)
  (let ((node (list-argument library state 1 api)))
    (if node
        (push-boolean state (and (lisptex.linebreak::cp-skipable-p node) t))
        (push-nil state))
    1))

(defboth "prepend_prevdepth" (api)
  (let* ((node (required-node library state 1 api))
         (list-p (member (node-id node) (list +hlist+ +vlist+))))
    (cond ((if (eq api :node) (not list-p) list-p) (push-nils 1))
          ;; node.direct accepts everything but lists, and then reads fields that are not there.
          ((not list-p) (wrong-structure "a list"))
          (t
           (let* ((depth (to-halfword state 2))
                  (glue (and (> depth +ignore-depth+)
                             (call-hook library :interline-glue depth (box-height node)))))
             (when glue (couple-nodes glue node))
             (results (push-link library state (or glue node) api)
               (push-integer state (box-depth node))))))))

(defnode "make_extensible"
  (let ((top (top state)))
    (if (< top 3)
        (push-nil state)
        (push-list library state
                   (call-hook library :make-extensible
                              (to-halfword state 1) (to-halfword state 2) (to-halfword state 3)
                              (if (>= top 4) (to-halfword state 4) 65536)
                              (and (>= top 5) (lua:lua-to-boolean state 5))
                              (and (>= top 6) (check-node library state 6)))
                   :node))
    1))

;;; Box registers

(defun box-register-argument (library state index function-name)
  (let ((register (cond ((string-p state index)
                         (call-hook library :named-box (lua:lua-to-bytes state index)))
                        ((number-p state index) (to-halfword state index))
                        (t (raise "argument must be a string or a number")))))
    (if (<= 0 register 65535)
        register
        (raise "incorrect index value ~d for tex.~a()" register function-name))))

(defdirect "getbox"
  (push-direct library state
               (call-hook library :get-box (box-register-argument library state -1 "getbox")))
  1)

(defdirect "setbox"
  (let ((global-p (and (= (top state) 3) (eq (to-key state 1) :global)))
        (register (box-register-argument library state -2 "setbox")))
    (unless (and (lua:lua-boolean-p state -1) (lua:lua-to-boolean state -1))
      (let ((box (direct-node library state -1)))
        (unless (or (null box) (<= (node-id box) +vlist+))
          (raise "setbox: incompatible node type (~a)~%"
                 (if (whatsit-p box)
                     (whatsit-name (node-subtype box))
                     (node-type-name (node-id box)))))
        (when (call-hook library :set-box register box global-p) (raise "incorrect value"))))
    0))
