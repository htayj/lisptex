(in-package #:lisptex.dvi)

(deftype movement-state () '(member :y :z :yz-ok :y-ok :z-ok :fixed))

(defstruct (movement (:constructor make-movement (width location)))
  (width 0 :type s32)
  (location 0 :type fixnum)
  (state :yz-ok :type movement-state))

(defstruct (dvi-writer (:constructor %make-dvi-writer))
  (bytes (make-array 4096 :element-type 'u8 :adjustable t :fill-pointer 0)
   :type (and (vector u8) (not simple-array)))
  (optimization :tex :type (member :tex :none))
  (buffer-size 16384 :type fixnum)
  (next-flush 16384 :type fixnum)
  (gone 0 :type fixnum)
  (numerator 25400000 :type (unsigned-byte 31))
  (denominator 473628672 :type (unsigned-byte 31))
  (magnification 1000 :type (unsigned-byte 31))
  (comment "" :type string)
  (fonts (make-hash-table) :type hash-table)
  (used-fonts (make-hash-table) :type hash-table)
  (current-font nil :type (or null (unsigned-byte 24)))
  (h 0 :type s32)
  (v 0 :type s32)
  (right (make-array 64 :adjustable t :fill-pointer 0) :type (vector t))
  (down (make-array 64 :adjustable t :fill-pointer 0) :type (vector t))
  (levels nil :type list)
  (depth 0 :type fixnum)
  (max-depth 0 :type fixnum)
  (max-v 0 :type s32)
  (max-h 0 :type s32)
  (pages 0 :type fixnum)
  (last-bop -1 :type fixnum)
  (in-page nil :type boolean))

(defun make-dvi-writer (&key (optimization :tex) (buffer-size 16384) (comment "")
                          (magnification 1000) (numerator 25400000)
                          (denominator 473628672) (max-stack-depth 0))
  "OPTIMIZATION :TEX reuses w/x/y/z as TeX82 does; :NONE emits only right/down,
which is what LuaTeX does. BUFFER-SIZE is TeX's dvi_buf_size: movements flushed
out of that window can no longer be rewritten."
  (assert (and (plusp buffer-size) (zerop (mod buffer-size 8))))
  (%make-dvi-writer :optimization optimization :buffer-size buffer-size
                    :next-flush buffer-size :comment comment
                    :magnification magnification :numerator numerator
                    :denominator denominator :max-depth max-stack-depth))

(declaim (inline location))
(defun location (w)
  (fill-pointer (dvi-writer-bytes w)))

(defun out (w byte)
  (declare (type dvi-writer w) (type u8 byte))
  (vector-push-extend byte (dvi-writer-bytes w))
  (when (= (location w) (dvi-writer-next-flush w))
    (let ((half (floor (dvi-writer-buffer-size w) 2)))
      (incf (dvi-writer-gone w) half)
      (incf (dvi-writer-next-flush w) half))))

(defun out-unsigned (w n size)
  (loop for shift from (* 8 (1- size)) downto 0 by 8
        do (out w (ldb (byte 8 shift) n))))

(defun out-four (w n)
  (out-unsigned w n 4))

(defun unsigned-size (n)
  (cond ((< n #x100) 1) ((< n #x10000) 2) ((< n #x1000000) 3) (t 4)))

(defun out-command (w base n)
  "BASE is the one-byte-argument opcode; wider arguments use BASE+1..BASE+3."
  (let ((size (unsigned-size n)))
    (out w (+ base size -1))
    (out-unsigned w n size)))

(defun out-string (w string)
  (loop for c across string
        do (out w (char-code c))))

(defun define-font (w font)
  (setf (gethash (dvi-font-number font) (dvi-writer-fonts w)) font))

(defun out-font-definition (w font)
  (out-command w +fnt-def1+ (dvi-font-number font))
  (out-four w (dvi-font-checksum font))
  (out-four w (dvi-font-scale font))
  (out-four w (dvi-font-design-size font))
  (out w (length (dvi-font-area font)))
  (out w (length (dvi-font-name font)))
  (out-string w (dvi-font-area font))
  (out-string w (dvi-font-name font)))

(defun out-preamble (w)
  (out w +pre+)
  (out w +id-byte+)
  (out-four w (dvi-writer-numerator w))
  (out-four w (dvi-writer-denominator w))
  (out-four w (dvi-writer-magnification w))
  (out w (length (dvi-writer-comment w)))
  (out-string w (dvi-writer-comment w)))

(defun begin-page (w &key (counts (make-list 10 :initial-element 0))
                       (width 0) (height-plus-depth 0))
  (assert (not (dvi-writer-in-page w)))
  (assert (= 10 (length counts)))
  (when (zerop (location w))
    (out-preamble w))
  (let ((bop (location w)))
    (out w +bop+)
    (dolist (c counts)
      (out-four w c))
    (out-four w (dvi-writer-last-bop w))
    (setf (dvi-writer-last-bop w) bop))
  (setf (dvi-writer-in-page w) t
        (dvi-writer-h w) 0
        (dvi-writer-v w) 0
        (dvi-writer-current-font w) nil
        (fill-pointer (dvi-writer-right w)) 0
        (fill-pointer (dvi-writer-down w)) 0
        (dvi-writer-max-h w) (max width (dvi-writer-max-h w))
        (dvi-writer-max-v w) (max height-plus-depth (dvi-writer-max-v w))))

(defun end-page (w)
  (assert (dvi-writer-in-page w))
  (assert (null (dvi-writer-levels w)))
  (out w +eop+)
  (incf (dvi-writer-pages w))
  (setf (dvi-writer-in-page w) nil))

(defun out-movement-literal (w amount base)
  (declare (type s32 amount))
  (let* ((magnitude (abs amount))
         (size (cond ((>= magnitude #x800000) 4)
                     ((>= magnitude #x8000) 3)
                     ((>= magnitude #x80) 2)
                     (t 1))))
    (out w (+ base size -1))
    (out-unsigned w amount size)))

;;; TeX82 sections 607-615.

(defun rewrite (w node base register)
  (let ((at (movement-location node)))
    (unless (< at (dvi-writer-gone w))
      (let ((bytes (dvi-writer-bytes w)))
        (assert (<= base (aref bytes at) (+ base 3)))
        (incf (aref bytes at) (if (eq register :y) 5 10)))
      (setf (movement-state node) register))))

(defun find-reusable (w stack amount base)
  "Returns the index in STACK of an older movement by AMOUNT whose y/w or z/x
register can be reused, rewriting that older opcode if needed; NIL otherwise."
  (declare (type dvi-writer w) (type vector stack) (type s32 amount) (type u8 base))
  (let ((seen nil))
    (declare (type (member nil :y :z) seen))
    (loop for i fixnum from (1- (fill-pointer stack)) downto 0
          for node = (aref stack i)
          for state = (movement-state node)
          do (cond ((/= (movement-width node) amount)
                    (when (member state '(:y :z))
                      (cond ((null seen) (setf seen state))
                            ((not (eq seen state)) (return nil)))))
                   ((and (member state '(:yz-ok :y-ok)) (member seen '(nil :z)))
                    (return (and (rewrite w node base :y) i)))
                   ((or (and (eq state :z-ok) (null seen))
                        (and (eq seen :y) (member state '(:yz-ok :z-ok))))
                    (return (and (rewrite w node base :z) i)))
                   ((and (member state '(:y :z)) (not (eq state seen)))
                    (return i))))))

(defun restrict-between (stack hit register)
  (loop for i fixnum from (1- (fill-pointer stack)) above hit
        for node = (aref stack i)
        do (setf (movement-state node)
                 (case (movement-state node)
                   (:yz-ok (if (eq register :y) :z-ok :y-ok))
                   (:y-ok (if (eq register :y) :fixed :y-ok))
                   (:z-ok (if (eq register :z) :fixed :z-ok))
                   (t (movement-state node))))))

(defun emit-movement (w amount stack base)
  (declare (type dvi-writer w) (type s32 amount) (type vector stack) (type u8 base))
  (if (eq (dvi-writer-optimization w) :none)
      (out-movement-literal w amount base)
      (let ((node (make-movement amount (location w)))
            (hit (find-reusable w stack amount base)))
        (if hit
            (let ((register (movement-state (aref stack hit))))
              (restrict-between stack hit register)
              (setf (movement-state node) register)
              (out w (+ base (if (eq register :y) 4 9))))
            (out-movement-literal w amount base))
        (vector-push-extend node stack))))

(defun synchronize (w x y)
  (declare (type dvi-writer w) (type s32 x y))
  (assert (dvi-writer-in-page w))
  (unless (= x (dvi-writer-h w))
    (emit-movement w (wrap-s32 (- x (dvi-writer-h w))) (dvi-writer-right w) +right1+)
    (setf (dvi-writer-h w) x))
  (unless (= y (dvi-writer-v w))
    (emit-movement w (wrap-s32 (- y (dvi-writer-v w))) (dvi-writer-down w) +down1+)
    (setf (dvi-writer-v w) y)))

(defun move-to (w x y)
  "Emits pending movement without output, as TeX does before entering a box in a vlist."
  (synchronize w x y))

(defun select-font (w number)
  (unless (eql number (dvi-writer-current-font w))
    (unless (gethash number (dvi-writer-used-fonts w))
      (let ((font (or (gethash number (dvi-writer-fonts w))
                      (error "DVI font ~d was never defined." number))))
        (out-font-definition w font)
        (setf (gethash number (dvi-writer-used-fonts w)) t)))
    (if (< number 64)
        (out w (+ +fnt-num-0+ number))
        (out-command w +fnt1+ number))
    (setf (dvi-writer-current-font w) number)))

(defun set-char (w font code x y width &key (advance-p t))
  (declare (type (unsigned-byte 24) font) (type (unsigned-byte 32) code)
           (type s32 x y width))
  (synchronize w x y)
  (select-font w font)
  (cond ((not advance-p) (out-command w +put1+ code))
        ((< code 128) (out w code))
        (t (out-command w +set1+ code)))
  (when advance-p
    (setf (dvi-writer-h w) (wrap-s32 (+ x width)))))

(defun set-rule (w x y width height &key (advance-p t))
  "(X,Y) is the bottom left corner. A rule without positive WIDTH and HEIGHT
produces no output at all, as in TeX."
  (declare (type s32 x y width height))
  (when (and (plusp width) (plusp height))
    (synchronize w x y)
    (out w (if advance-p +set-rule+ +put-rule+))
    (out-four w height)
    (out-four w width)
    (when advance-p
      (setf (dvi-writer-h w) (wrap-s32 (+ x width))))))

(defun put-special (w x y bytes)
  (declare (type s32 x y) (type (vector u8) bytes))
  (synchronize w x y)
  (let ((n (length bytes)))
    (cond ((< n 256)
           (out w +xxx1+)
           (out w n))
          (t
           (out w +xxx4+)
           (out-four w n))))
  (loop for byte across bytes do (out w byte)))

(defun put-raw-octets (w x y octets &key (advance 0))
  "Write OCTETS at (X,Y) as they are, without an opcode, and move ADVANCE to the right. The file
is only valid if a DVI reader understands them there; LuaTeX writes the dimensions of rules that
only take space this way."
  (declare (type s32 x y advance) (type (vector u8) octets))
  (synchronize w x y)
  (loop for octet across octets do (out w octet))
  (setf (dvi-writer-h w) (wrap-s32 (+ x advance))))

(defun push-level (w)
  (assert (dvi-writer-in-page w))
  (let ((depth (incf (dvi-writer-depth w))))
    (setf (dvi-writer-max-depth w) (max depth (dvi-writer-max-depth w))))
  (out w +push-op+)
  (push (list (location w) (dvi-writer-h w) (dvi-writer-v w))
        (dvi-writer-levels w)))

(defun prune-movements (stack location)
  (loop while (and (plusp (fill-pointer stack))
                   (>= (movement-location (aref stack (1- (fill-pointer stack))))
                       location))
        do (vector-pop stack)))

(defun pop-level (w)
  (destructuring-bind (start h v) (pop (dvi-writer-levels w))
    (prune-movements (dvi-writer-right w) start)
    (prune-movements (dvi-writer-down w) start)
    (decf (dvi-writer-depth w))
    (if (and (= start (location w))
             (plusp (mod (location w) (dvi-writer-buffer-size w))))
        (decf (fill-pointer (dvi-writer-bytes w)))
        (out w +pop-op+))
    (setf (dvi-writer-h w) h
          (dvi-writer-v w) v)))

(defun finish-dvi (w)
  "Writes the postamble and returns the file contents; empty if no page was shipped."
  (assert (not (dvi-writer-in-page w)))
  (when (plusp (dvi-writer-pages w))
    (let ((post (location w)))
      (out w +post+)
      (out-four w (dvi-writer-last-bop w))
      (out-four w (dvi-writer-numerator w))
      (out-four w (dvi-writer-denominator w))
      (out-four w (dvi-writer-magnification w))
      (out-four w (dvi-writer-max-v w))
      (out-four w (dvi-writer-max-h w))
      (out-unsigned w (dvi-writer-max-depth w) 2)
      (out-unsigned w (dvi-writer-pages w) 2)
      (dolist (number (sort (loop for k being the hash-keys of (dvi-writer-used-fonts w)
                                  collect k)
                            #'>))
        (out-font-definition w (gethash number (dvi-writer-fonts w))))
      (out w +post-post+)
      (out-four w post)
      (out w +id-byte+)
      (loop repeat (+ 4 (mod (- (location w)) 4))
            do (out w +padding+))))
  (coerce (dvi-writer-bytes w) '(simple-array u8 (*))))

(defun write-command (w command)
  (etypecase command
    (glyph (set-char w (glyph-font command) (glyph-code command)
                     (glyph-x command) (glyph-y command) (glyph-width command)
                     :advance-p (glyph-advance-p command)))
    (rule (set-rule w (rule-x command) (rule-y command)
                    (rule-width command) (rule-height command)
                    :advance-p (rule-advance-p command)))
    (dvi-special (put-special w (dvi-special-x command) (dvi-special-y command)
                          (dvi-special-bytes command)))
    (move (move-to w (move-x command) (move-y command)))
    (push-group (push-level w))
    (pop-group (pop-level w))))

(defun write-dvi (document &key (optimization :tex) (buffer-size 16384))
  (let ((w (make-dvi-writer :optimization optimization
                            :buffer-size buffer-size
                            :comment (document-comment document)
                            :magnification (document-magnification document)
                            :numerator (document-numerator document)
                            :denominator (document-denominator document)
                            :max-stack-depth (document-max-stack-depth document))))
    (dolist (font (document-fonts document))
      (define-font w font))
    (dolist (page (document-pages document))
      (begin-page w :counts (page-counts page)
                    :width (page-width page)
                    :height-plus-depth (page-height-plus-depth page))
      (dolist (command (page-commands page))
        (write-command w command))
      (end-page w))
    (finish-dvi w)))
