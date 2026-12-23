(in-package :lisptex.shipout)

(defconstant +tlt+ 0)
(defconstant +trt+ 1)
(defconstant +ltl+ 2)
(defconstant +rtt+ 3)

(declaim (inline int32 horizontal-p parallel-p opposite-p half-of))
(defun int32 (n)
  "C's int arithmetic, which LuaTeX lets overflow here."
  (declare (type (signed-byte 62) n))
  (- (logand (+ n #x80000000) #xffffffff) #x80000000))

(defmacro int+ (&rest terms) `(int32 (+ ,@terms)))
(defmacro int- (&rest terms) `(int32 (- ,@terms)))

(defmacro advance (place amount) `(setf ,place (int+ ,place ,amount)))

(defun half-of (n)
  (declare (type halfword n))
  (values (truncate n 2)))

(defun horizontal-p (direction)
  (declare (type halfword direction))
  (< direction 2))

(defun parallel-p (a b) (eq (horizontal-p a) (horizontal-p b)))

(defun opposite-p (a b)
  (declare (type halfword a b))
  (or (and (= a +tlt+) (= b +trt+)) (and (= a +trt+) (= b +tlt+))))

(defun lines-run-along-p (a b)
  "partextdir_eq: the lines of A follow each other in the direction the text of B runs."
  (declare (type halfword a b))
  (or (and (horizontal-p a) (not (horizontal-p b)))
      (and (= a +ltl+) (= b +tlt+))
      (and (= a +rtt+) (= b +trt+))))

(defun move-place (place reference h v)
  "synch_pos_with_cur: PLACE becomes the point (H, V) of a list with its origin at REFERENCE."
  (declare (type place place reference) (type halfword h v))
  (let ((rh (place-h reference)) (rv (place-v reference)))
    (multiple-value-bind (ph pv)
        (case (place-direction place)
          (#.+trt+ (values (int- rh h) (int- rv v)))
          (#.+ltl+ (values (int+ rh v) (int- rv h)))
          (#.+rtt+ (values (int- rh v) (int- rv h)))
          (t (values (int+ rh h) (int- rv v))))
      (setf (place-h place) ph
            (place-v place) pv)
      place)))

(defun known-direction (shipper direction)
  (cond ((<= +tlt+ direction +rtt+) direction)
        (t (report-warning (shipper-host shipper) "pdf backend"
                           (format nil "forcing bad dir ~d to TLT in synch_pos_with_cur"
                                   direction))
           +tlt+)))

(defun glue-ratio-times (ratio amount)
  "vet_glue and float_round; a long list can have more stretch than a dimension holds."
  (declare (type single-float ratio) (type double-float amount))
  (if (< (abs amount) 2147483648d0)
      (arith:vet-glue ratio (truncate amount))
      (let ((product (max -1d9 (min 1d9 (* (coerce ratio 'double-float) amount)))))
        (values (truncate (if (minusp product) (- product 0.5d0) (+ product 0.5d0)))))))

(defstruct (setting (:constructor make-setting (sign order ratio)) (:copier copy-setting))
  "The glue of a list being output: its natural total so far and what that was rounded to."
  (sign 0 :type halfword)
  (order 0 :type halfword)
  (ratio 0f0 :type single-float)
  (total 0d0 :type double-float)
  (rounded 0 :type halfword))

(defun box-setting (box)
  (make-setting (box-glue-sign box) (box-glue-order box) (box-glue-set box)))

(defun set-width (setting glue)
  "The width of GLUE, rounded so that errors do not accumulate over the list."
  (declare (type setting setting) (type spacing glue))
  (let ((before (setting-rounded setting)))
    (flet ((add (amount)
             (incf (setting-total setting) amount)
             (setf (setting-rounded setting)
                   (glue-ratio-times (setting-ratio setting) (setting-total setting)))))
      (case (setting-sign setting)
        (0)
        (1 (when (= (spacing-stretch-order glue) (setting-order setting))
             (add (spacing-stretch glue))))
        (t (when (= (spacing-shrink-order glue) (setting-order setting))
             (add (- (spacing-shrink glue)))))))
    (int+ (int- (spacing-width glue) before) (setting-rounded setting))))

(defun math-kern-p (node)
  (and (math-p node) (glue-zero-p node)))

(defun expanded-width (width expansion)
  (if (zerop expansion)
      width
      (values (arith:ext-xn-over-d width (int+ 1000000 expansion) 1000000))))

(defun kern-advance (kern)
  (int+ (kern-width kern) (kern-expansion kern)))

(defun simple-width (shipper head)
  "simple_advance_width of the list after HEAD."
  (let ((width 0) (metrics (host-metrics (shipper-host shipper))))
    (declare (type halfword width))
    (do-nodes (node (node-next head) width)
      (typecase node
        (glyph (advance width (values (pack:char-dimensions metrics (glyph-font node)
                                                            (glyph-char node)))))
        (box (when (<= (node-id node) +vlist+) (advance width (box-width node))))
        (rule (advance width (rule-width node)))
        (margin-kern (advance width (margin-kern-width node)))
        (kern (advance width (kern-advance node)))
        (disc (when (disc-replace node)
                (advance width (simple-width shipper (disc-replace-head node)))))))))

(defun glyph-total (host glyph)
  "glyph_height plus glyph_depth: unlike the metrics neither is negative, and the vertical offset
changes them as \\glyphdimensionsmode says."
  (multiple-value-bind (width height depth)
      (pack:char-dimensions (host-metrics host) (glyph-font glyph) (glyph-char glyph))
    (declare (ignore width) (type halfword height depth))
    (let ((offset (glyph-y-offset glyph)))
      (multiple-value-bind (raise lower)
          (case (parameter host :glyph-dimensions-mode)
            (0 (values t (plusp offset)))
            (1 (values t t))
            (2 (values (plusp offset) (minusp offset))))
        (int+ (max 0 (if raise (int+ height offset) height))
              (max 0 (if lower (int- depth offset) depth)))))))

(defun width-to-end-direction (shipper start box setting)
  "calculate_width_to_enddir: the node that ends the direction START begins, or START itself, and
the width up to there. SETTING is the glue so far and is not changed."
  (let ((setting (copy-setting setting))
        (metrics (host-metrics (shipper-host shipper)))
        (direction (box-direction box))
        (nesting 1)
        (width 0))
    (declare (type halfword width) (type fixnum nesting))
    (do-nodes (node (node-next start) (values start width))
      (typecase node
        (glyph
         (advance width
                  (if (horizontal-p direction)
                      (expanded-width (values (pack:char-dimensions metrics (glyph-font node)
                                                                    (glyph-char node)))
                                      (glyph-expansion node))
                      (glyph-total (shipper-host shipper) node))))
        (box
         (when (<= (node-id node) +vlist+)
           (advance width (if (parallel-p direction (box-direction node))
                              (box-width node)
                              (int+ (box-depth node) (box-height node))))))
        (rule (advance width (rule-width node)))
        (margin-kern (advance width (margin-kern-width node)))
        (kern (advance width (kern-advance node)))
        ((or glue math)
         (advance width (if (math-kern-p node) (math-surround node) (set-width setting node))))
        (disc (when (disc-replace node)
                (advance width (simple-width shipper (disc-replace-head node)))))
        (dir
         (incf nesting (if (zerop (node-subtype node)) 1 -1))
         (when (zerop nesting) (return (values node width))))))))
