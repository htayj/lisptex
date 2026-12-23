(in-package :lisptex.shipout)

(defconstant +packet-stack-size+ 100)
(defconstant +packet-max-recursion+ 100)

(defmacro with-place ((shipper place) &body body)
  "Run BODY with PLACE as the position of SHIPPER."
  (let ((outer (gensym "OUTER")))
    `(let ((,outer (shipper-place ,shipper)))
       (setf (shipper-place ,shipper) ,place)
       (multiple-value-prog1 (progn ,@body)
         (setf (shipper-place ,shipper) ,outer)))))

(defun expanded-distance (distance expansion)
  (if (or (zerop expansion) (zerop distance))
      distance
      (arith:round-xn-over-d distance (+ 1000 expansion) 1000)))

(defun char-out (shipper font char expansion)
  "Place CHAR, which exists, at the position."
  (let ((packet (char-packet (shipper-host shipper) font char)))
    (if packet
        (packet-out shipper packet font char expansion)
        (place-glyph (shipper-backend shipper) shipper font char expansion))))

(defun packet-out (shipper packet font char expansion)
  "do_vf_packet"
  (let* ((host (shipper-host shipper))
         (metrics (host-metrics host))
         (backend (shipper-backend shipper))
         (scaler (fonts:make-scaler (nth-value 2 (font-definition host font))))
         (reference (shipper-place shipper))
         (place (make-place (place-h reference) (place-v reference) +tlt+))
         (base (incf (shipper-packet-level shipper)))
         (current 0) (h 0) (v 0) (saved '()))
    (declare (type halfword h v))
    (when (= (incf (shipper-packet-recursion shipper)) +packet-max-recursion+)
      (shipout-error :overflow "max level recursion of virtual fonts=~d" +packet-max-recursion+))
    (flet ((scaled (fix)
             (or (fonts:scale-fix (ldb (byte 32 0) fix) scaler)
                 (shipout-error "vf" "vf scaling"))))
      (with-place (shipper place)
        (dolist (command packet)
          (destructuring-bind (operator &optional a b) command
            (case operator
              (:font (setf current a))
              (:push
               (when (= (incf (shipper-packet-level shipper)) +packet-stack-size+)
                 (shipout-error "vf" "packet_stack_level overflow"))
               (push (cons h v) saved))
              (:pop
               (when (= (shipper-packet-level shipper) base)
                 (shipout-error "vf" "packet_stack_level underflow"))
               (decf (shipper-packet-level shipper))
               (destructuring-bind (old-h . old-v) (pop saved)
                 (setf h old-h v old-v)))
              (:char
               (cond ((not (pack:char-known-p metrics current a))
                      (pack:note-lost-char metrics current a))
                     ((and (= a char) (= current font))
                      (place-glyph backend shipper current a expansion))
                     (t (char-out shipper current a expansion)))
               (advance h (expanded-distance (values (pack:char-dimensions metrics current a))
                                             expansion)))
              (:rule
               (let ((height (scaled a)) (width (scaled b)))
                 (when (plusp width) (setf width (expanded-distance width expansion)))
                 (when (and (plusp width) (plusp height))
                   (place-rule backend shipper nil width height))
                 (advance h width)))
              (:right (advance h (expanded-distance (scaled a) expansion)))
              (:down (advance v (scaled a)))
              (:node (hlist-out shipper a))
              (:lua (run-packet-lua host a font char))
              (t (place-packet-command backend shipper command))))
          (move-place place reference h v))))
    (decf (shipper-packet-recursion shipper))
    (setf (shipper-packet-level shipper) (1- base))))

(defun glyph-out (shipper glyph)
  "output_one_char: place GLYPH and return how far the list moves on."
  (let ((metrics (host-metrics (shipper-host shipper)))
        (place (shipper-place shipper))
        (font (glyph-font glyph)) (char (glyph-char glyph))
        (expansion (glyph-expansion glyph)))
    (multiple-value-bind (width height depth) (pack:char-dimensions metrics font char)
      (declare (type halfword width height depth))
      (cond ((not (pack:char-known-p metrics font char))
             (note-missing-glyph (shipper-host shipper) font char))
            (t
             (setf width (values (arith:ext-xn-over-d width (int+ 1000000 expansion) 1000000)))
             (case (place-direction place)
               (#.+trt+ (advance (place-h place) (- width)))
               (#.+ltl+
                (advance (place-v place) (- height))
                (advance (place-h place) (- width)))
               (#.+rtt+
                (advance (place-v place) (- height))
                (advance (place-h place) (- (half-of width)))))
             (char-out shipper font char (values (truncate expansion 1000)))))
      (if (horizontal-p (place-direction place))
          width
          (int+ height depth)))))
