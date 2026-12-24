(in-package :lisptex.shipout)

(defconstant +packet-max-recursion+ 100)

(defmacro with-place ((shipper place) &body body)
  "Run BODY with PLACE as the position of SHIPPER."
  (let ((outer (gensym "OUTER")))
    `(let ((,outer (shipper-place ,shipper)))
       (setf (shipper-place ,shipper) ,place)
       (unwind-protect (progn ,@body)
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

;;; The commands of a packet. LEVEL is the entry of the stack that holds the position. The commands of
;;; the packet itself keep theirs when a Lua command pushes or pops, as in LuaTeX.

(defun update-packet-place (shipper packet level)
  (declare (type halfword level))
  (move-place (shipper-place shipper) (packet-reference packet)
              (aref (shipper-packet-h shipper) level) (aref (shipper-packet-v shipper) level)))

(defun scaled-distance (packet distance)
  "store_scaled_f"
  (or (fonts:scale-fix (ldb (byte 32 0) distance) (packet-scaler packet))
      (shipout-error "vf" "vf scaling")))

(defun packet-char (shipper packet level code expansion self-p)
  "Place CODE of the current font. SELF-P is true if the character of the packet stands for itself."
  (let ((metrics (host-metrics (shipper-host shipper))) (current (packet-current packet)))
    (cond ((not (pack:char-known-p metrics current code))
           (pack:note-lost-char metrics current code))
          ((and self-p (= code (packet-char-code packet)) (= current (packet-font packet)))
           (place-glyph (shipper-backend shipper) shipper current code expansion))
          (t (char-out shipper current code expansion)))
    (advance (aref (shipper-packet-h shipper) level)
             (expanded-distance (values (pack:char-dimensions metrics current code)) expansion))))

(defun packet-rule (shipper level width height)
  (when (and (plusp width) (plusp height))
    (place-rule (shipper-backend shipper) shipper nil width height))
  (advance (aref (shipper-packet-h shipper) level) width))

(defun packet-push (shipper packet level)
  "Copy entry LEVEL to a new one."
  (let ((new (incf (packet-level packet))) (h (shipper-packet-h shipper))
        (v (shipper-packet-v shipper)))
    (when (>= new +packet-stack-size+)
      (shipout-error "vf" "packet_stack_level overflow"))
    (setf (aref h new) (aref h level)
          (aref v new) (aref v level))
    new))

(defun packet-pop (packet)
  (when (= (packet-level packet) (packet-base packet))
    (shipout-error "vf" "packet_stack_level underflow"))
  (decf (packet-level packet)))

(defun make-packet (shipper font char expansion)
  (let* ((outer (shipper-packet shipper))
         (level (if outer (1+ (packet-level outer)) 1))
         (recursion (if outer (1+ (packet-recursion outer)) 1)))
    (when (= recursion +packet-max-recursion+)
      (shipout-error :overflow "max level recursion of virtual fonts=~d" +packet-max-recursion+))
    (setf (aref (shipper-packet-h shipper) level) 0
          (aref (shipper-packet-v shipper) level) 0)
    (%make-packet :font font :char-code char :expansion expansion :reference (shipper-place shipper)
                  :scaler (fonts:make-scaler
                           (nth-value 2 (font-definition (shipper-host shipper) font)))
                  :base level :level level :recursion recursion)))

(defmacro with-packet ((shipper packet) &body body)
  (let ((outer (gensym "OUTER")))
    `(let ((,outer (shipper-packet ,shipper)))
       (setf (shipper-packet ,shipper) ,packet)
       (unwind-protect (progn ,@body)
         (setf (shipper-packet ,shipper) ,outer)))))

(defun packet-out (shipper commands font char expansion)
  "do_vf_packet"
  (let* ((packet (make-packet shipper font char expansion))
         (level (packet-level packet))
         (hs (shipper-packet-h shipper)) (vs (shipper-packet-v shipper))
         (reference (shipper-place shipper)))
    (declare (type halfword level))
    (with-packet (shipper packet)
      (with-place (shipper (make-place (place-h reference) (place-v reference) +tlt+))
        (dolist (command commands)
          (destructuring-bind (operator &optional a b) command
            (case operator
              (:font (setf (packet-current packet) a))
              (:push (setf level (packet-push shipper packet level)))
              (:pop (setf level (packet-pop packet)))
              (:char (packet-char shipper packet level a expansion t))
              (:rule
               (let ((height (scaled-distance packet a)) (width (scaled-distance packet b)))
                 (packet-rule shipper level
                              (if (plusp width) (expanded-distance width expansion) width)
                              height)))
              (:right (advance (aref hs level)
                               (expanded-distance (scaled-distance packet a) expansion)))
              (:down (advance (aref vs level) (scaled-distance packet a)))
              (:node (hlist-out shipper a))
              (:lua
               (setf (packet-lua-p packet) t)
               (unwind-protect (run-packet-lua (shipper-host shipper) a font char)
                 (setf (packet-lua-p packet) nil)))
              (t (place-packet-command (shipper-backend shipper) shipper command))))
          (update-packet-place shipper packet level))))))

;;; What the functions of the Lua table vf do while a lua command runs. LuaTeX divides the expansion
;;; by 1000 once more here, so that only one of 1000 or more still counts.

(defun lua-packet (shipper)
  "The packet whose lua command is running, or NIL."
  (let ((packet (shipper-packet shipper)))
    (and packet (packet-lua-p packet) packet)))

(defun lua-expansion (packet)
  (values (truncate (packet-expansion packet) 1000)))

(defun lua-packet-char (shipper code)
  (let* ((packet (lua-packet shipper)) (level (packet-level packet)))
    (packet-char shipper packet level code (lua-expansion packet) nil)
    (update-packet-place shipper packet level)))

(defun lua-packet-right (shipper distance)
  (let* ((packet (lua-packet shipper)) (level (packet-level packet)))
    (advance (aref (shipper-packet-h shipper) level)
             (scaled-distance packet (expanded-distance distance (lua-expansion packet))))
    (update-packet-place shipper packet level)))

(defun lua-packet-down (shipper distance)
  (let* ((packet (lua-packet shipper)) (level (packet-level packet)))
    (advance (aref (shipper-packet-v shipper) level) (scaled-distance packet distance))
    (update-packet-place shipper packet level)))

(defun lua-packet-rule (shipper width height)
  (let* ((packet (lua-packet shipper)) (level (packet-level packet)))
    (packet-rule shipper level
                 (scaled-distance packet (if (plusp width)
                                             (expanded-distance width (lua-expansion packet))
                                             width))
                 (scaled-distance packet height))
    (update-packet-place shipper packet level)))

(defun lua-packet-push (shipper)
  (let ((packet (lua-packet shipper)))
    (packet-push shipper packet (packet-level packet))))

(defun lua-packet-pop (shipper)
  (let ((packet (lua-packet shipper)))
    (update-packet-place shipper packet (packet-pop packet))))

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
